use pumpkin_core::asserts::pumpkin_assert_moderate;
use pumpkin_core::asserts::pumpkin_assert_simple;
use pumpkin_core::conflict_resolving::ConflictAnalysisContext;
use pumpkin_core::containers::HashMap;
use pumpkin_core::containers::HashSet;
use pumpkin_core::create_statistics_struct;
use pumpkin_core::predicate;
use pumpkin_core::predicates::Predicate;
use pumpkin_core::predicates::PredicateType;
use pumpkin_core::propagation::ReadDomains;
use pumpkin_core::statistics::Statistic;
use pumpkin_core::statistics::StatisticLogger;
use pumpkin_core::variables::DomainId;

/// A minimiser which iteratively applies rewrite rules based on the semantic meaning of predicates
/// *during* conflict analysis.
///
/// The implementation is heavily inspired by \[1\].
///
/// The implementation is incremental; it relies on the invariant that the rewrite rules ensure that
/// for each variable, the (non-root) nogood contains at most one lower-bound predicate, at most one
/// upper-bound predicate (where an equality predicate counts as both), and distinct not-equals
/// predicates.
///
/// ## Developer Notes
/// - The predicates from the previous decision level should also be added to the
///   [`IterativeMinimiser`]; this is due to the fact that they are not guaranteed to be
///   semantically minimised away.
///
///   Imagine the situation where we have `[x >= v]` from a previous
///   decision level and `[x >= v']` from the current decision level (where `v' > v`). If we then
///   do not process `[x >= v]`, then it would get added to the nogood directly rather than removed
///   due to redundancy. If we now resolve on [`x >= v'`] and the nogood becomes asserting, then
///   there are no other elements over `x` and the predicate from the previous decision level does
///   not get removed.
///
/// # Bibliography
/// \[1\] T. Feydy, A. Schutt, and P. Stuckey, ‘Semantic learning for lazy clause generation’, in
/// TRICS workshop, held alongside CP, 2013.
#[derive(Debug, Clone, Default)]
pub(crate) struct IterativeMinimiser {
    /// Keeps track of the predicates for each [`DomainId`] in the current nogood.
    domains: HashMap<DomainId, IterativeDomain>,
    statistics: IterativeMinimiserStatistics,
}

/// The domain induced by the predicates in the current nogood over a single [`DomainId`].
#[derive(Clone, Debug)]
struct IterativeDomain {
    /// The induced domain of the root-level predicates of the working nogood.
    root_domain: RootDomain,
    /// The lower-bound (or equality) predicate.
    lower_bound: Option<Predicate>,
    /// The upper-bound (or equality) predicate.
    upper_bound: Option<Predicate>,
    /// The right-hand sides of the not-equals predicates.
    not_equals: HashSet<i32>,
    /// The `[x not in [a, b]]` predicates, together with their intervals, sorted by the start of
    /// their interval.
    ///
    /// A `[x not in [a, b]]` predicate removes the disequality predicates for values in `[a, b]`
    /// and the interval predicates which it contains, it is removed by bounds which exclude
    /// `[a, b]`, and it is merged with a bound within `[a, b]` (e.g., `[x >= a] /\ [x not in [a,
    /// b]]` is replaced by `[x >= b + 1]`).
    ///
    /// Since no interval contains another one (the contained one is removed), the intervals are
    /// then also sorted by their end; the queries rely on this to find an interval using binary
    /// search, but they only return intervals which satisfy the query.
    interval_predicates: Vec<IntervalPredicate>,
    /// The `[x in [a, b]]` predicates; these are not used for minimisation.
    in_interval_predicates: Vec<Predicate>,
}

/// An interval predicate in the nogood, together with its interval `[lower_bound, upper_bound]`.
#[derive(Clone, Copy, Debug)]
struct IntervalPredicate {
    predicate: Predicate,
    lower_bound: i32,
    upper_bound: i32,
}

impl IntervalPredicate {
    /// Returns whether `a <= value <= b` for this `[x not in [a, b]]` predicate.
    fn excludes(&self, value: i32) -> bool {
        self.lower_bound <= value && value <= self.upper_bound
    }
}

/// The induced domain of the root-level predicates of the working nogood.
#[derive(Debug, Clone)]
struct RootDomain {
    /// The lower-bound of the initial domain tightened by the root-level predicates.
    root_lower_bound: i32,
    /// The upper-bound of the initial domain tightened by the root-level predicates.
    root_upper_bound: i32,
    /// The holes of the initial domain and the root-level not-equals predicates.
    root_holes: HashSet<i32>,
    /// The root-level predicates which have been applied; only stored when proof-logging is
    /// enabled.
    root_predicates: Vec<Predicate>,
    /// Whether any root-level predicates have been added to the nogood.
    has_root_predicates: bool,
}

impl RootDomain {
    fn new(domain: DomainId, context: &ConflictAnalysisContext) -> Self {
        Self {
            root_lower_bound: context.initial_lower_bound(domain),
            root_upper_bound: context.initial_upper_bound(domain),
            root_holes: context.initial_holes(domain).into_iter().collect(),
            root_predicates: Vec::new(),
            has_root_predicates: false,
        }
    }
}

impl IterativeDomain {
    fn new(domain: DomainId, context: &ConflictAnalysisContext) -> Self {
        Self {
            root_domain: RootDomain::new(domain, context),
            lower_bound: None,
            upper_bound: None,
            not_equals: HashSet::default(),
            interval_predicates: Vec::new(),
            in_interval_predicates: Vec::new(),
        }
    }

    /// Returns whether no predicates have been applied to the induced domain thus far.
    fn is_empty(&self) -> bool {
        self.lower_bound.is_none()
            && self.upper_bound.is_none()
            && self.not_equals.is_empty()
            && self.interval_predicates.is_empty()
            && self.in_interval_predicates.is_empty()
            && !self.root_domain.has_root_predicates
    }

    /// Returns whether `value` is a hole in the induced domain.
    fn is_hole(&self, value: i32) -> bool {
        self.root_domain.root_holes.contains(&value) || self.not_equals.contains(&value)
    }

    /// Returns the lower-bound and upper-bound of the induced domain.
    fn bounds(&self) -> (i32, i32) {
        let mut lower_bound = self
            .lower_bound
            .map_or(self.root_domain.root_lower_bound, |lb| {
                lb.get_right_hand_side()
                    .max(self.root_domain.root_lower_bound)
            });
        while self.is_hole(lower_bound) {
            lower_bound += 1;
        }

        let mut upper_bound = self
            .upper_bound
            .map_or(self.root_domain.root_upper_bound, |ub| {
                ub.get_right_hand_side()
                    .min(self.root_domain.root_upper_bound)
            });
        while self.is_hole(upper_bound) {
            upper_bound -= 1;
        }

        assert!(lower_bound <= upper_bound);
        (lower_bound, upper_bound)
    }

    /// Returns the non-root predicates.
    ///
    /// Note that the domain is not fixed when this is called, so an equality predicate cannot be
    /// present.
    fn non_root_predicates(&self, domain: DomainId) -> Vec<Predicate> {
        self.lower_bound
            .into_iter()
            .chain(self.upper_bound)
            .chain(
                self.not_equals
                    .iter()
                    .map(|&hole| predicate!(domain != hole)),
            )
            .chain(self.not_in_interval_predicates(|_| true))
            .collect()
    }

    /// Returns the `[x not in [a, b]]` predicates for which `filter` holds.
    fn not_in_interval_predicates(
        &self,
        filter: impl Fn(&IntervalPredicate) -> bool,
    ) -> impl Iterator<Item = Predicate> {
        self.interval_predicates
            .iter()
            .filter(move |interval| filter(interval))
            .map(|interval| interval.predicate)
    }

    /// Returns the `[x not in [a, b]]` predicate with `a <= value <= b` which has the largest `b`.
    ///
    /// This is the last interval which starts at or before `value` (see
    /// [`IterativeDomain::interval_predicates`]).
    fn not_in_interval_with_largest_end_containing(&self, value: i32) -> Option<IntervalPredicate> {
        let index = self
            .interval_predicates
            .partition_point(|interval| interval.lower_bound <= value);
        index
            .checked_sub(1)
            .map(|index| self.interval_predicates[index])
            .filter(|interval| interval.excludes(value))
    }

    /// Returns the `[x not in [a, b]]` predicate with `a <= value <= b` which has the smallest `a`.
    ///
    /// This is the first interval which ends at or after `value` (see
    /// [`IterativeDomain::interval_predicates`]).
    fn not_in_interval_with_smallest_start_containing(
        &self,
        value: i32,
    ) -> Option<IntervalPredicate> {
        let index = self
            .interval_predicates
            .partition_point(|interval| interval.upper_bound < value);
        self.interval_predicates
            .get(index)
            .copied()
            .filter(|interval| interval.excludes(value))
    }

    /// Returns whether `value` is excluded by a `[x not in [a, b]]` predicate.
    fn is_excluded_by_interval(&self, value: i32) -> bool {
        self.not_in_interval_with_largest_end_containing(value)
            .is_some()
    }

    /// Returns the non-root lower-bound predicate and the non-root not-equals predicates below
    /// `value`.
    ///
    /// Note that the domain is not fixed when this is called, so an equality predicate cannot be
    /// present.
    fn lower_bound_and_not_equals_below(&self, domain: DomainId, value: i32) -> Vec<Predicate> {
        self.lower_bound
            .into_iter()
            .chain(
                self.not_equals
                    .iter()
                    .filter(|&&hole| hole < value)
                    .map(|&hole| predicate!(domain != hole)),
            )
            .chain(self.not_in_interval_predicates(|interval| interval.upper_bound < value))
            .collect()
    }

    /// Returns the non-root upper-bound predicate and the non-root not-equals predicates above
    /// `value`.
    ///
    /// Note that the domain is not fixed when this is called, so an equality predicate cannot be
    /// present.
    fn upper_bound_and_not_equals_above(&self, domain: DomainId, value: i32) -> Vec<Predicate> {
        self.upper_bound
            .into_iter()
            .chain(
                self.not_equals
                    .iter()
                    .filter(|&&hole| hole > value)
                    .map(|&hole| predicate!(domain != hole)),
            )
            .chain(self.not_in_interval_predicates(|interval| interval.lower_bound > value))
            .collect()
    }
}

create_statistics_struct!(IterativeMinimiserStatistics {
    /// The number of non-redundant predicates encountered.
    num_non_redundant: usize,
    /// The number of redundant predicates encountered.
    num_redundant: usize,
    /// The number of predicates removed by a bound.
    num_removed_by_bound: usize,
    /// The number of predicates removed by a hole.
    num_removed_by_hole: usize,
    /// The number of predicates removed by an equality.
    num_removed_by_equality: usize,
    /// The number of predicates removed because the domain is fixed.
    num_removed_by_fixed_domain: usize,
    /// The number of predicates removed because an equality was created.
    num_removed_by_creating_equality: usize,
    /// The number of times that a bound and a `[x not in [a, b]]` predicate could be merged into
    /// a bound (e.g., `[x >= a] /\ [x not in [a, b]]` into `[x >= b + 1]`).
    num_bounds_merged_with_interval: usize,
});

/// The result of processing a predicate, indicating its redundancy.
#[derive(Debug, Clone)]
pub(crate) enum ProcessingResult {
    /// The predicate to process was redundant.
    Redundant,
    /// The predicate to process was not redundant, and it replaced
    /// [`ProcessingResult::ReplacedPresent::removed`].
    ///
    /// e.g., [x >= 5] can replace [x >= 2].
    ReplacedPresent { removed: Vec<Predicate> },
    /// The predicate to process was replaced with
    /// [`ProcessingResult::PossiblyReplacedWithNew::new_predicate`], it also possibly removed
    /// [`ProcessingResult::PossiblyReplacedWithNew::potentially_removed`] (if it exists), and it
    /// removed [`ProcessingResult::PossiblyReplacedWithNew::removed`].
    ///
    /// Note that it is not always possible to replace with `new_predicate` (since it can lead to
    /// infinite loops), so it is not guaranteed that `new_predicate` is added. The final field is
    /// necessary to ensure that the predicates are correctly removed in case `new_predicate` is
    /// **not** added.
    ///
    /// e.g., if [x >= 5] is in the nogood, and the predicate [x <= 5] is added, then [x >= 5] is
    /// removed and replaced with [x == 5] (and [x <= 5] is not added).
    PossiblyReplacedWithNew {
        potentially_removed: Predicate,
        new_predicate: Predicate,
        removed: Vec<Predicate>,
    },
    /// The predicate was found to be not redundant.
    NotRedundant,
}

impl IterativeMinimiser {
    /// Clears the structures.
    pub(crate) fn clear(&mut self) {
        self.domains.clear();
    }

    pub(crate) fn log_statistics(&self, statistic_logger: StatisticLogger) {
        let statistic_logger = statistic_logger.attach_to_prefix("IterativeMinimiser");
        self.statistics.log(statistic_logger);
    }

    /// Removes the given predicate from the nogood.
    pub(crate) fn remove_predicate(&mut self, predicate: Predicate) {
        let Some(entry) = self.domains.get_mut(&predicate.get_domain()) else {
            return;
        };

        if predicate.is_not_equal_predicate() {
            let _ = entry.not_equals.remove(&predicate.get_right_hand_side());
            return;
        }

        if predicate.get_predicate_type() == PredicateType::NotInInterval {
            entry
                .interval_predicates
                .retain(|interval| interval.predicate != predicate);
            return;
        }
        if predicate.get_predicate_type() == PredicateType::InInterval {
            entry
                .in_interval_predicates
                .retain(|&in_interval| in_interval != predicate);
            return;
        }

        if entry.lower_bound == Some(predicate) {
            entry.lower_bound = None;
        }
        if entry.upper_bound == Some(predicate) {
            entry.upper_bound = None;
        }
    }

    /// Applies the given (non-root) predicate from the nogood.
    pub(crate) fn apply_predicate(
        &mut self,
        predicate: Predicate,
        context: &ConflictAnalysisContext,
    ) {
        let domain = predicate.get_domain();
        let entry = self
            .domains
            .entry(domain)
            .or_insert_with(|| IterativeDomain::new(domain, context));

        match predicate.get_predicate_type() {
            PredicateType::NotInInterval => {
                let (lower_bound, upper_bound) = context.interval_of(predicate);
                let index = entry
                    .interval_predicates
                    .partition_point(|interval| interval.lower_bound < lower_bound);
                entry.interval_predicates.insert(
                    index,
                    IntervalPredicate {
                        predicate,
                        lower_bound,
                        upper_bound,
                    },
                );
                pumpkin_assert_moderate!(
                    entry.interval_predicates.is_sorted_by(|first, second| {
                        first.lower_bound < second.lower_bound
                            && first.upper_bound < second.upper_bound
                    }),
                    "no interval should contain another one: {:?}",
                    entry.interval_predicates
                );
            }
            PredicateType::InInterval => entry.in_interval_predicates.push(predicate),
            PredicateType::LowerBound => {
                pumpkin_assert_simple!(entry.lower_bound.is_none());
                entry.lower_bound = Some(predicate);
            }
            PredicateType::UpperBound => {
                pumpkin_assert_simple!(entry.upper_bound.is_none());
                entry.upper_bound = Some(predicate);
            }
            PredicateType::NotEqual => {
                let newly_inserted = entry.not_equals.insert(predicate.get_right_hand_side());
                pumpkin_assert_simple!(newly_inserted);
            }
            PredicateType::Equal => {
                pumpkin_assert_simple!(entry.lower_bound.is_none() && entry.upper_bound.is_none());
                entry.lower_bound = Some(predicate);
                entry.upper_bound = Some(predicate);
            }
        }
    }

    /// Applies the given root-level predicate from the nogood.
    ///
    /// Root-level predicates are never removed, and are not guaranteed to adhere to the invariant
    /// described in [`IterativeMinimiser`]; they are therefore folded into the root domain.
    pub(crate) fn apply_root_predicate(
        &mut self,
        predicate: Predicate,
        context: &ConflictAnalysisContext,
    ) {
        // An interval predicate which is true at the root is not used to tighten the root domain;
        // like any root-level predicate, it is not part of the nogood.
        if predicate.is_interval_predicate() {
            return;
        }

        let domain = predicate.get_domain();
        let entry = self
            .domains
            .entry(domain)
            .or_insert_with(|| IterativeDomain::new(domain, context));

        entry.root_domain.has_root_predicates = true;
        if context.is_proof_logging_inferences() {
            entry.root_domain.root_predicates.push(predicate);
        }

        let value = predicate.get_right_hand_side();
        match predicate.get_predicate_type() {
            PredicateType::NotInInterval | PredicateType::InInterval => {
                unreachable!("interval predicates are not applied as root-level predicates")
            }
            PredicateType::LowerBound => {
                entry.root_domain.root_lower_bound = entry.root_domain.root_lower_bound.max(value)
            }
            PredicateType::UpperBound => {
                entry.root_domain.root_upper_bound = entry.root_domain.root_upper_bound.min(value)
            }
            PredicateType::NotEqual => {
                let _ = entry.root_domain.root_holes.insert(value);
            }
            PredicateType::Equal => {
                entry.root_domain.root_lower_bound = entry.root_domain.root_lower_bound.max(value);
                entry.root_domain.root_upper_bound = entry.root_domain.root_upper_bound.min(value);
            }
        }
    }

    /// Returns the semantically minimal predicates describing the domain induced by the predicates
    /// over `domain` in the nogood (excluding the root-level predicates).
    ///
    /// The predicates over a variable in the nogood are not guaranteed to be minimal, since a
    /// replacement is not performed if the new predicate would be the next to be resolved upon
    /// (see [`ProcessingResult::PossiblyReplacedWithNew`]); e.g., `[x >= 5] /\ [x != 5]` is
    /// returned as `[x >= 6]`.
    ///
    /// Panics if no predicates over `domain` have been applied.
    pub(crate) fn minimal_predicates<'a>(
        &'a self,
        domain: DomainId,
        context: &mut ConflictAnalysisContext,
    ) -> impl Iterator<Item = Predicate> + use<'a> {
        let entry = &self.domains[&domain];

        Self::log_root_inferences(context, domain, entry);

        let (lower_bound, upper_bound) = entry.bounds();
        let is_fixed = lower_bound == upper_bound;

        // The bounds implied by the root-level predicates do not need to be part of the nogood.
        let root_domain = &entry.root_domain;
        let mut root_lower_bound = root_domain.root_lower_bound;
        while root_domain.root_holes.contains(&root_lower_bound) {
            root_lower_bound += 1;
        }
        let mut root_upper_bound = root_domain.root_upper_bound;
        while root_domain.root_holes.contains(&root_upper_bound) {
            root_upper_bound -= 1;
        }

        // If the domain is fixed, then the minimal form is an equality; otherwise, it consists of
        // the bounds which are tighter than the root-level bounds and the holes in between.
        is_fixed
            .then(|| predicate!(domain == lower_bound))
            .into_iter()
            .chain(
                (!is_fixed && lower_bound > root_lower_bound)
                    .then(|| predicate!(domain >= lower_bound)),
            )
            .chain(
                (!is_fixed && upper_bound < root_upper_bound)
                    .then(|| predicate!(domain <= upper_bound)),
            )
            .chain(
                entry
                    .not_equals
                    .iter()
                    .filter(move |&&hole| lower_bound < hole && hole < upper_bound)
                    .map(move |&hole| predicate!(domain != hole)),
            )
            .chain(
                entry
                    .interval_predicates
                    .iter()
                    .map(|interval| interval.predicate),
            )
            .chain(entry.in_interval_predicates.iter().copied())
    }

    /// Logs the root-level inferences to the proof.
    fn log_root_inferences(
        context: &mut ConflictAnalysisContext<'_>,
        domain: DomainId,
        entry: &IterativeDomain,
    ) {
        // Note that the initial domain and the root-level predicates need to be explained each time
        // since the deduction checker requires the facts to be logged after the inferences which
        // make use of them; this is a no-op when not logging a proof.
        if context.is_proof_logging_inferences() {
            context.explain_initial_domain(domain);
            for &root_predicate in entry.root_domain.root_predicates.iter() {
                context.explain_root_assignment(root_predicate);
            }
        }
    }

    /// Processes the predicate, indicating via [`ProcessingResult`] what can happen to it.
    pub(crate) fn process_predicate(
        &mut self,
        predicate: Predicate,
        context: &mut ConflictAnalysisContext,
    ) -> ProcessingResult {
        if predicate.is_interval_predicate() {
            return self.process_interval_predicate(predicate, context);
        }

        let domain = predicate.get_domain();
        let Some(entry) = self.domains.get(&domain).filter(|entry| !entry.is_empty()) else {
            return ProcessingResult::NotRedundant;
        };

        Self::log_root_inferences(context, domain, entry);

        let (lower_bound, upper_bound) = entry.bounds();

        // If the domain is assigned, then the added predicate is redundant.
        //
        // Encompasses the rules:
        // - [x = v], [x != v'] => [x = v]
        // - [x = v], [x <= v'] => [x = v]
        // - [x = v], [x >= v'] => [x = v]
        if lower_bound == upper_bound {
            self.statistics.num_removed_by_fixed_domain += 1;

            return ProcessingResult::Redundant;
        }

        match predicate.get_predicate_type() {
            PredicateType::NotInInterval | PredicateType::InInterval => {
                unreachable!("interval predicates are not used for minimisation")
            }
            PredicateType::LowerBound => {
                if predicate.get_right_hand_side() == upper_bound {
                    self.statistics.num_removed_by_creating_equality += 1;
                    // [x <= v], [x >= v] => [x = v]
                    let to_remove = entry
                        .lower_bound_and_not_equals_below(domain, predicate.get_right_hand_side());

                    if !to_remove.is_empty() {
                        self.statistics.num_removed_by_bound += 1;
                    }

                    ProcessingResult::PossiblyReplacedWithNew {
                        potentially_removed: predicate!(domain <= upper_bound),
                        new_predicate: predicate!(domain == upper_bound),
                        removed: to_remove,
                    }
                } else if predicate.get_right_hand_side() > lower_bound {
                    if entry.is_hole(predicate.get_right_hand_side()) {
                        // [x >= v], [x != v] => [x <= v + 1]
                        self.statistics.num_removed_by_bound += 1;
                        let to_remove = entry.lower_bound_and_not_equals_below(
                            domain,
                            predicate.get_right_hand_side(),
                        );

                        ProcessingResult::PossiblyReplacedWithNew {
                            potentially_removed: predicate!(
                                domain != predicate.get_right_hand_side()
                            ),
                            new_predicate: predicate!(domain > predicate.get_right_hand_side()),
                            removed: to_remove,
                        }
                    } else if let Some(interval) = entry
                        .not_in_interval_with_largest_end_containing(
                            predicate.get_right_hand_side(),
                        )
                    {
                        // [x >= v], [x not in [a, b]] => [x >= b + 1] where a <= v <= b
                        self.statistics.num_bounds_merged_with_interval += 1;
                        let to_remove = entry.lower_bound_and_not_equals_below(
                            domain,
                            predicate.get_right_hand_side(),
                        );

                        ProcessingResult::PossiblyReplacedWithNew {
                            potentially_removed: interval.predicate,
                            new_predicate: predicate!(domain >= interval.upper_bound + 1),
                            removed: to_remove,
                        }
                    } else {
                        // [x >= v], [x >= v'] => [x >= v'] if v' > v
                        let to_remove = entry.lower_bound_and_not_equals_below(
                            domain,
                            predicate.get_right_hand_side(),
                        );

                        if !to_remove.is_empty() {
                            self.statistics.num_removed_by_bound += 1;
                            ProcessingResult::ReplacedPresent { removed: to_remove }
                        } else {
                            self.statistics.num_non_redundant += 1;
                            ProcessingResult::NotRedundant
                        }
                    }
                } else {
                    self.statistics.num_redundant += 1;
                    // [x >= v], [x >= v'] => [x >= v] if v > v'
                    ProcessingResult::Redundant
                }
            }
            PredicateType::UpperBound => {
                // [x >= v], [x <= v] => [x = v]
                if predicate.get_right_hand_side() == lower_bound {
                    self.statistics.num_removed_by_creating_equality += 1;

                    let to_remove = entry
                        .upper_bound_and_not_equals_above(domain, predicate.get_right_hand_side());

                    if !to_remove.is_empty() {
                        self.statistics.num_removed_by_bound += 1;
                    }

                    ProcessingResult::PossiblyReplacedWithNew {
                        potentially_removed: predicate!(domain >= lower_bound),
                        new_predicate: predicate!(domain == lower_bound),
                        removed: to_remove,
                    }
                } else if predicate.get_right_hand_side() < upper_bound {
                    if entry.is_hole(predicate.get_right_hand_side()) {
                        // [x <= v], [x != v] => [x <= v - 1]
                        self.statistics.num_removed_by_bound += 1;
                        let to_remove = entry.upper_bound_and_not_equals_above(
                            domain,
                            predicate.get_right_hand_side(),
                        );

                        ProcessingResult::PossiblyReplacedWithNew {
                            potentially_removed: predicate!(
                                domain != predicate.get_right_hand_side()
                            ),
                            new_predicate: predicate!(domain < predicate.get_right_hand_side()),
                            removed: to_remove,
                        }
                    } else if let Some(interval) = entry
                        .not_in_interval_with_smallest_start_containing(
                            predicate.get_right_hand_side(),
                        )
                    {
                        // [x <= v], [x not in [a, b]] => [x <= a - 1] where a <= v <= b
                        self.statistics.num_bounds_merged_with_interval += 1;
                        let to_remove = entry.upper_bound_and_not_equals_above(
                            domain,
                            predicate.get_right_hand_side(),
                        );

                        ProcessingResult::PossiblyReplacedWithNew {
                            potentially_removed: interval.predicate,
                            new_predicate: predicate!(domain <= interval.lower_bound - 1),
                            removed: to_remove,
                        }
                    } else {
                        // [x <= v], [x <= v'] => [x <= v'] if v' < v
                        let to_remove = entry.upper_bound_and_not_equals_above(
                            domain,
                            predicate.get_right_hand_side(),
                        );
                        if !to_remove.is_empty() {
                            self.statistics.num_removed_by_bound += 1;
                            ProcessingResult::ReplacedPresent { removed: to_remove }
                        } else {
                            self.statistics.num_non_redundant += 1;
                            ProcessingResult::NotRedundant
                        }
                    }
                } else {
                    self.statistics.num_redundant += 1;
                    // [x <= v], [x <= v'] => [x <= v] if v < v'
                    ProcessingResult::Redundant
                }
            }
            PredicateType::NotEqual => {
                if predicate.get_right_hand_side() == upper_bound {
                    self.statistics.num_removed_by_hole += 1;
                    // [x <= v], [x != v] => [x <= v - 1]
                    ProcessingResult::PossiblyReplacedWithNew {
                        potentially_removed: predicate!(domain <= upper_bound),
                        new_predicate: predicate!(domain < upper_bound),
                        removed: vec![],
                    }
                } else if predicate.get_right_hand_side() > upper_bound {
                    self.statistics.num_redundant += 1;
                    // [x <= v], [x != v'] => [x <= v] where v' > v
                    ProcessingResult::Redundant
                } else if predicate.get_right_hand_side() == lower_bound {
                    self.statistics.num_removed_by_hole += 1;
                    // [x >= v], [x != v] => [x <= v + 1]
                    ProcessingResult::PossiblyReplacedWithNew {
                        potentially_removed: predicate!(domain >= lower_bound),
                        new_predicate: predicate!(domain > lower_bound),
                        removed: vec![],
                    }
                } else if predicate.get_right_hand_side() < lower_bound {
                    self.statistics.num_redundant += 1;
                    // [x >= v], [x != v'] => [x >= v] where v' < v
                    ProcessingResult::Redundant
                } else if entry.is_hole(predicate.get_right_hand_side())
                    || entry.is_excluded_by_interval(predicate.get_right_hand_side())
                {
                    // [x != v], [x != v] => [x != v]
                    // [x not in [a, b]], [x != v] => [x not in [a, b]] where a <= v <= b
                    self.statistics.num_redundant += 1;
                    ProcessingResult::Redundant
                } else {
                    self.statistics.num_non_redundant += 1;
                    ProcessingResult::NotRedundant
                }
            }
            PredicateType::Equal => {
                let removed = entry.non_root_predicates(domain);
                if removed.is_empty() {
                    self.statistics.num_non_redundant += 1;
                    ProcessingResult::NotRedundant
                } else {
                    self.statistics.num_removed_by_equality += 1;
                    // [x ⊗ v], [x = v] => [x = v]
                    ProcessingResult::ReplacedPresent { removed }
                }
            }
        }
    }
}

impl IterativeMinimiser {
    /// Processes an interval predicate (see [`IterativeMinimiser::process_predicate`]).
    ///
    /// A `[x not in [a, b]]` predicate is redundant if every value in `[a, b]` is excluded by the
    /// other predicates over `x`, and otherwise replaces the disequality predicates for values in
    /// `[a, b]` and the `[x not in [c, d]]` predicates with `[c, d]` within `[a, b]`. A
    /// `[x in [a, b]]` predicate is only redundant if it is already present.
    fn process_interval_predicate(
        &mut self,
        predicate: Predicate,
        context: &mut ConflictAnalysisContext,
    ) -> ProcessingResult {
        let domain = predicate.get_domain();
        let Some(entry) = self.domains.get(&domain) else {
            return ProcessingResult::NotRedundant;
        };

        if entry
            .interval_predicates
            .iter()
            .any(|interval| interval.predicate == predicate)
            || entry.in_interval_predicates.contains(&predicate)
        {
            self.statistics.num_redundant += 1;
            return ProcessingResult::Redundant;
        }

        if predicate.get_predicate_type() != PredicateType::NotInInterval || entry.is_empty() {
            return ProcessingResult::NotRedundant;
        }

        Self::log_root_inferences(context, domain, entry);

        let (interval_lower_bound, interval_upper_bound) = context.interval_of(predicate);
        let (lower_bound, upper_bound) = entry.bounds();

        // [x >= v] => [x not in [a, b]] where b < v (and similar for the other predicates)
        //
        // The values of the interval are checked from left to right, skipping the values excluded
        // by an interval predicate at once.
        let mut value = interval_lower_bound.max(lower_bound);
        let is_implied = loop {
            if value > interval_upper_bound || value > upper_bound {
                break true;
            }
            if entry.is_hole(value) {
                value += 1;
            } else if let Some(interval) = entry.not_in_interval_with_largest_end_containing(value)
            {
                if interval.upper_bound >= interval_upper_bound {
                    break true;
                }
                value = interval.upper_bound + 1;
            } else {
                break false;
            }
        };
        if is_implied {
            self.statistics.num_redundant += 1;
            return ProcessingResult::Redundant;
        }

        // [x not in [a, b]], [x != v] => [x not in [a, b]] where a <= v <= b
        // [x not in [a, b]], [x not in [c, d]] => [x not in [a, b]] where a <= c and d <= b
        let removed: Vec<Predicate> = entry
            .not_equals
            .iter()
            .filter(|&&hole| interval_lower_bound <= hole && hole <= interval_upper_bound)
            .map(|&hole| predicate!(domain != hole))
            .chain(entry.not_in_interval_predicates(|interval| {
                interval_lower_bound <= interval.lower_bound
                    && interval.upper_bound <= interval_upper_bound
            }))
            .collect();

        // If a bound lies within the interval, then the bound is moved past the interval; note that
        // `removed` is removed regardless of whether the replacement takes place, so it only
        // contains the predicates implied by the interval predicate itself (the other predicates
        // implied by the new bound are removed when it is added).
        //
        // [x >= v], [x not in [a, b]] => [x >= b + 1] where a <= v <= b
        if let Some(lower_bound_predicate) = entry
            .lower_bound
            .filter(|predicate| predicate.is_lower_bound_predicate())
            .filter(|_| interval_lower_bound <= lower_bound && lower_bound <= interval_upper_bound)
        {
            self.statistics.num_bounds_merged_with_interval += 1;
            return ProcessingResult::PossiblyReplacedWithNew {
                potentially_removed: lower_bound_predicate,
                new_predicate: predicate!(domain >= interval_upper_bound + 1),
                removed,
            };
        }
        // [x <= v], [x not in [a, b]] => [x <= a - 1] where a <= v <= b
        if let Some(upper_bound_predicate) = entry
            .upper_bound
            .filter(|predicate| predicate.is_upper_bound_predicate())
            .filter(|_| interval_lower_bound <= upper_bound && upper_bound <= interval_upper_bound)
        {
            self.statistics.num_bounds_merged_with_interval += 1;
            return ProcessingResult::PossiblyReplacedWithNew {
                potentially_removed: upper_bound_predicate,
                new_predicate: predicate!(domain <= interval_lower_bound - 1),
                removed,
            };
        }

        if removed.is_empty() {
            self.statistics.num_non_redundant += 1;
            ProcessingResult::NotRedundant
        } else {
            self.statistics.num_removed_by_hole += 1;
            ProcessingResult::ReplacedPresent { removed }
        }
    }
}
