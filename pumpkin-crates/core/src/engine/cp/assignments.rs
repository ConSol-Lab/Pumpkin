use crate::basic_types::Trail;
use crate::containers::HashMap;
use crate::containers::KeyedVec;
use crate::engine::cp::reason::ReasonRef;
use crate::engine::notifications::NotificationEngine;
use crate::engine::predicates::predicate::Predicate;
use crate::engine::predicates::predicate::PredicateType;
use crate::engine::variables::DomainGeneratorIterator;
use crate::engine::variables::DomainId;
use crate::predicate;
use crate::pumpkin_assert_eq_moderate;
use crate::pumpkin_assert_eq_simple;
use crate::pumpkin_assert_extreme;
use crate::pumpkin_assert_moderate;
use crate::pumpkin_assert_simple;
use crate::variables::IntegerVariable;

#[derive(Clone, Debug)]
pub struct Assignments {
    pub(crate) trail: Trail<ConstraintProgrammingTrailEntry>,
    /// The current bounds of the domain. This is a quick lookup of the data stored more verbosely
    /// in `domains`.
    bounds: KeyedVec<DomainId, (i32, i32)>,
    domains: KeyedVec<DomainId, IntegerDomain>,
    /// The number of values that have been pruned from the domain.
    pruned_values: u64,
    /// A buffer for the runs of values which are removed by
    /// [`Assignments::remove_range_from_domain`], to avoid allocating a new vector every time.
    runs_buffer: Vec<(i32, i32)>,
    /// The intervals `[a, b]` of the interval predicates (see [`Predicate`]); the identifier of
    /// an interval is its index. An interval does not depend on the domain, so the same
    /// identifier is used for the same interval over different domains.
    intervals: Vec<(i32, i32)>,
    /// Maps an interval to its identifier.
    interval_ids: HashMap<(i32, i32), u32>,
}

impl Default for Assignments {
    fn default() -> Self {
        let mut assignments = Self {
            trail: Default::default(),
            bounds: Default::default(),
            domains: Default::default(),
            pruned_values: 0,
            runs_buffer: Vec::default(),
            intervals: Vec::default(),
            interval_ids: HashMap::default(),
        };

        // As a convention, we allocate a dummy domain_id=0, which represents a 0-1 variable that is
        // assigned to one. We use it to represent predicates that are trivially true.
        let dummy_variable = assignments.grow(1, 1);
        assert_eq!(dummy_variable.id(), 0);

        assignments
    }
}

#[derive(Clone, Copy, Debug)]
pub struct EmptyDomain;

/// Methods concerning interval predicates; see [`Predicate`].
impl Assignments {
    /// Returns the interval predicate `[domain not in [lower_bound, upper_bound]]`; its negation
    /// is `[domain in [lower_bound, upper_bound]]`.
    pub(crate) fn not_in_interval_predicate(
        &mut self,
        domain: DomainId,
        lower_bound: i32,
        upper_bound: i32,
    ) -> Predicate {
        pumpkin_assert_simple!(
            lower_bound < upper_bound,
            "an interval predicate should contain at least two values"
        );

        let interval_id = *self
            .interval_ids
            .entry((lower_bound, upper_bound))
            .or_insert_with(|| {
                self.intervals.push((lower_bound, upper_bound));
                (self.intervals.len() - 1) as u32
            });

        Predicate::new_interval(domain, PredicateType::NotInInterval, interval_id)
    }

    /// Returns the interval `[a, b]` of the provided interval predicate.
    pub(crate) fn interval(&self, predicate: Predicate) -> (i32, i32) {
        self.intervals[predicate.interval_id() as usize]
    }

    /// Rewrites an interval predicate into the predicates over single values which it is
    /// equivalent to; other predicates are returned unchanged.
    ///
    /// - `[x not in [a, b]]` is rewritten to `[x != v]` for all `v` in `[a, b]`
    /// - `[x in [a, b]]` is rewritten to `[x >= a] /\ [x <= b]`
    pub(crate) fn expand_interval_predicate(&self, predicate: Predicate) -> Vec<Predicate> {
        let domain = predicate.get_domain();
        match predicate.get_predicate_type() {
            PredicateType::NotInInterval => {
                let (lower_bound, upper_bound) = self.interval(predicate);
                (lower_bound..=upper_bound)
                    .map(|value| predicate!(domain != value))
                    .collect()
            }
            PredicateType::InInterval => {
                let (lower_bound, upper_bound) = self.interval(predicate);
                vec![
                    predicate!(domain >= lower_bound),
                    predicate!(domain <= upper_bound),
                ]
            }
            _ => vec![predicate],
        }
    }

    /// Determines whether `[domain not in [a, b]]` holds, where `[a, b]` is the interval of the
    /// provided interval predicate; returns `None` if it is not assigned yet.
    fn evaluate_not_in_interval(&self, predicate: Predicate) -> Option<bool> {
        let domain = predicate.get_domain();
        let (lower_bound, upper_bound) = self.interval(predicate);

        if !self.contains_any_in_range(domain, lower_bound, upper_bound) {
            Some(true)
        } else if lower_bound <= self.get_lower_bound(domain)
            && self.get_upper_bound(domain) <= upper_bound
        {
            Some(false)
        } else {
            None
        }
    }
}

impl Assignments {
    #[allow(unused, reason = "Could be used in the future")]
    /// Returns all of the holes in the domain which were created at the provided decision level
    pub(crate) fn get_holes_at_checkpoint(
        &self,
        domain_id: DomainId,
        checkpoint: usize,
    ) -> impl Iterator<Item = i32> + '_ {
        self.domains[domain_id].get_holes_at_checkpoint(checkpoint)
    }

    /// Returns all of the holes in the domain which were created at the current decision level
    pub(crate) fn get_holes_at_current_checkpoint(
        &self,
        domain_id: DomainId,
    ) -> impl Iterator<Item = i32> + '_ {
        self.domains[domain_id].get_holes_from_current_checkpoint(self.get_checkpoint())
    }

    /// Returns all of the holes (currently) in the domain of `var` (including ones which were
    /// created at previous decision levels).
    pub(crate) fn get_holes(&self, domain_id: DomainId) -> impl Iterator<Item = i32> + '_ {
        self.domains[domain_id].get_holes()
    }

    pub(crate) fn new_checkpoint(&mut self) {
        self.trail.new_checkpoint()
    }

    pub(crate) fn find_last_decision(&self) -> Option<Predicate> {
        if self.get_checkpoint() == 0 {
            None
        } else {
            let values_at_current_checkpoint =
                self.trail.values_at_checkpoint(self.get_checkpoint());
            let entry = &values_at_current_checkpoint[0];
            pumpkin_assert_eq_simple!(None, entry.reason);

            Some(entry.predicate)
        }
    }

    pub(crate) fn get_checkpoint(&self) -> usize {
        self.trail.get_checkpoint()
    }

    pub(crate) fn num_domains(&self) -> u32 {
        self.domains.len() as u32
    }

    pub(crate) fn get_domains(&self) -> DomainGeneratorIterator {
        // todo: we use 1 here to prevent the always true literal from ending up in the blocking
        // clause
        DomainGeneratorIterator::new(1, self.num_domains())
    }

    pub(crate) fn num_trail_entries(&self) -> usize {
        self.trail.len()
    }

    pub(crate) fn get_trail_entry(&self, index: usize) -> ConstraintProgrammingTrailEntry {
        self.trail[index].clone()
    }

    /// Returns whether `predicate` was explicitly set to true by the trail entry at
    /// `trail_position` (see [`ConstraintProgrammingTrailEntry::covers`]).
    ///
    /// In addition, an entry which removed a range of values covers every interval predicate
    /// `[x not in [a, b]]` whose interval is contained in that range.
    pub(crate) fn trail_entry_covers(&self, trail_position: usize, predicate: Predicate) -> bool {
        let entry = &self.trail[trail_position];
        if entry.covers(predicate) {
            return true;
        }

        let Some(range_end) = entry.range_end else {
            return false;
        };
        if predicate.get_predicate_type() != PredicateType::NotInInterval
            || predicate.get_domain() != entry.predicate.get_domain()
        {
            return false;
        }
        let (lower_bound, upper_bound) = self.interval(predicate);
        entry.predicate.get_right_hand_side() <= lower_bound && upper_bound <= range_end
    }

    /// Returns the pieces of removed values (see `IntegerDomain::holes`) of `domain_id` which
    /// overlap with `from..=to`, clipped to that range, in increasing order; each piece was
    /// removed by a single trail entry.
    pub(crate) fn removed_pieces_in_range(
        &self,
        domain_id: DomainId,
        from: i32,
        to: i32,
    ) -> impl Iterator<Item = (i32, i32)> + '_ {
        let domain = &self.domains[domain_id];
        let first_index = domain.index_of_first_piece_after(from).saturating_sub(1);
        domain.holes[first_index..]
            .iter()
            .take_while(move |&&(piece_start, _)| piece_start <= to)
            .filter(move |&&(_, piece)| piece.end >= from)
            .map(move |&(piece_start, piece)| (piece_start.max(from), piece.end.min(to)))
    }

    // registers the domain of a new integer variable
    // note that this is an internal method that does _not_ allocate additional information
    // necessary for the solver apart from the domain when creating a new integer variable, use
    // create_new_domain_id in the ConstraintSatisfactionSolver
    pub(crate) fn grow(&mut self, lower_bound: i32, upper_bound: i32) -> DomainId {
        // This is necessary for the metric that maintains relative domain size. It is only updated
        // when values are removed at levels beyond the root, and then it becomes a tricky value to
        // update when a fresh domain needs to be considered.
        pumpkin_assert_simple!(
            self.get_checkpoint() == 0,
            "can only create variables at the root"
        );

        let id = DomainId::new(self.num_domains());

        let lower_bound_position = self.trail.len();
        self.trail.push(ConstraintProgrammingTrailEntry {
            predicate: predicate!(id >= lower_bound),
            old_lower_bound: lower_bound,
            old_upper_bound: upper_bound,
            reason: None,
            range_end: None,
            interval_id: None,
        });
        let upper_bound_position = self.trail.len();
        self.trail.push(ConstraintProgrammingTrailEntry {
            predicate: predicate!(id <= upper_bound),
            old_lower_bound: lower_bound,
            old_upper_bound: upper_bound,
            reason: None,
            range_end: None,
            interval_id: None,
        });

        let _ = self.domains.push(IntegerDomain::new(
            lower_bound,
            lower_bound_position,
            upper_bound,
            upper_bound_position,
            id,
        ));

        let _ = self.bounds.push((lower_bound, upper_bound));

        id
    }

    /// Registers the domain of a new integer variable which can be created at any checkpoint.
    ///
    /// Unlike [`Assignments::grow`], the initial bounds are _not_ placed on the trail; instead
    /// they are recorded at trail position 0, i.e., as if they were present from the start. As a
    /// result, backtracking never removes the domain, and [`Assignments::is_initial_bound`]
    /// treats the bounds as initial bounds.
    pub(crate) fn grow_permanent(&mut self, lower_bound: i32, upper_bound: i32) -> DomainId {
        let id = DomainId::new(self.num_domains());

        let _ = self
            .domains
            .push(IntegerDomain::new(lower_bound, 0, upper_bound, 0, id));
        let _ = self.bounds.push((lower_bound, upper_bound));

        id
    }
    pub fn create_new_integer_variable_sparse(&mut self, mut values: Vec<i32>) -> DomainId {
        assert!(
            !values.is_empty(),
            "cannot create a variable with an empty domain"
        );

        values.sort();
        values.dedup();

        let lower_bound = values[0];
        let upper_bound = values[values.len() - 1];

        let domain_id = self.grow(lower_bound, upper_bound);

        let mut next_idx = 0;
        for value in lower_bound..=upper_bound {
            if value == values[next_idx] {
                next_idx += 1;
            } else {
                let _ = self
                    .remove_value_from_domain(domain_id, value, None)
                    .expect("the domain should not be empty");

                self.domains[domain_id].initial_holes.push(value);
            }
        }
        self.domains[domain_id].initial_bounds_below_trail = self.trail.len() - 1;
        pumpkin_assert_simple!(
            next_idx == values.len(),
            "Expected all values to have been processed"
        );

        self.update_bounds_snapshot(domain_id);

        domain_id
    }

    pub(crate) fn debug_create_empty_clone(&self) -> Self {
        let mut new_assignment = Assignments::default();

        // Skip the dummy variable that is already created in `Assignments::default`.
        for domain_id in self.domains.keys().skip(1) {
            let lower_bound = self.get_initial_lower_bound(domain_id);
            let upper_bound = self.get_initial_upper_bound(domain_id);
            let holes = self.get_initial_holes(domain_id);

            let new_domain_id = new_assignment.grow(lower_bound, upper_bound);
            assert_eq!(new_domain_id, domain_id);

            for hole in holes {
                let changed_domain = new_assignment
                    .remove_value_from_domain(domain_id, hole, None)
                    .expect("initial domain cannot be empty");

                assert!(changed_domain);
            }

            new_assignment.domains[new_domain_id].initial_bounds_below_trail =
                new_assignment.trail.len() - 1;
        }

        new_assignment
    }

    pub(crate) fn is_initial_bound(&self, predicate: Predicate) -> bool {
        let Some(trail_position) = self.get_trail_position(&predicate) else {
            return false;
        };

        self.is_initial_bound_at(predicate, trail_position)
    }

    /// The same as [`Assignments::is_initial_bound`], given that `trail_position` is the trail
    /// position of the (true) `predicate`; this avoids looking up the trail position again.
    pub(crate) fn is_initial_bound_at(&self, predicate: Predicate, trail_position: usize) -> bool {
        trail_position <= self.domains[predicate.get_domain()].initial_bounds_below_trail
    }
}

// methods for getting info about the domains
impl Assignments {
    pub(crate) fn get_lower_bound(&self, domain_id: DomainId) -> i32 {
        let (lower_bound, _) = self.bounds[domain_id];

        pumpkin_assert_eq_moderate!(
            lower_bound,
            self.domains[domain_id].lower_bound(),
            "bounds for {domain_id} out of sync"
        );

        lower_bound
    }

    pub(crate) fn get_lower_bound_at_trail_position(
        &self,
        domain_id: DomainId,
        trail_position: usize,
    ) -> i32 {
        self.domains[domain_id].lower_bound_at_trail_position(trail_position)
    }

    pub(crate) fn get_upper_bound(&self, domain_id: DomainId) -> i32 {
        let (_, upper_bound) = self.bounds[domain_id];

        pumpkin_assert_eq_moderate!(
            upper_bound,
            self.domains[domain_id].upper_bound(),
            "bounds for {domain_id} out of sync"
        );

        upper_bound
    }

    pub(crate) fn get_upper_bound_at_trail_position(
        &self,
        domain_id: DomainId,
        trail_position: usize,
    ) -> i32 {
        self.domains[domain_id].upper_bound_at_trail_position(trail_position)
    }

    pub(crate) fn get_initial_lower_bound(&self, domain_id: DomainId) -> i32 {
        self.domains[domain_id].initial_lower_bound()
    }

    pub(crate) fn get_initial_upper_bound(&self, domain_id: DomainId) -> i32 {
        self.domains[domain_id].initial_upper_bound()
    }

    pub(crate) fn get_initial_holes(&self, domain_id: DomainId) -> Vec<i32> {
        self.domains[domain_id].initial_holes.clone()
    }

    pub(crate) fn get_assigned_value<Var: IntegerVariable>(&self, var: &Var) -> Option<i32> {
        self.is_domain_assigned(var).then(|| var.lower_bound(self))
    }

    pub(crate) fn is_decision_predicate(&self, predicate: &Predicate) -> bool {
        let domain = predicate.get_domain();
        if let Some(trail_position) = self.get_trail_position(predicate)
            && trail_position > self.domains[domain].initial_bounds_below_trail
        {
            self.trail[trail_position].reason.is_none()
                && self.trail[trail_position].predicate == *predicate
        } else {
            false
        }
    }

    pub(crate) fn get_domain_iterator(&self, domain_id: DomainId) -> IntegerDomainIterator<'_> {
        self.domains[domain_id].domain_iterator()
    }

    /// Returns the conjunction of predicates that define the domain.
    /// Root level predicates are ignored.
    pub(crate) fn get_domain_description(&self, domain_id: DomainId) -> Vec<Predicate> {
        let mut predicates = Vec::new();
        let domain = &self.domains[domain_id];

        // If the domain assigned at a nonroot level, this is just one predicate.
        if domain.lower_bound() == domain.upper_bound()
            && domain.lower_bound_checkpoint() > 0
            && domain.checkpoint() > 0
        {
            predicates.push(predicate![domain_id == domain.lower_bound()]);
            return predicates;
        }

        // Add bounds but avoid root assignments.
        if domain.lower_bound_checkpoint() > 0 {
            predicates.push(predicate![domain_id >= domain.lower_bound()]);
        }

        if domain.checkpoint() > 0 {
            predicates.push(predicate![domain_id <= domain.upper_bound()]);
        }

        // Add holes.
        for &(start, piece) in &self.domains[domain_id].holes {
            if piece.update_info.checkpoint == 0 {
                continue;
            }
            // Only record holes that are within the lower and upper bound,
            // that are not root assignments.
            // Since bound values cannot be in the holes,
            // we can use '<' or '>'.
            for hole in start..=piece.end {
                if domain.lower_bound() < hole && hole < domain.upper_bound() {
                    predicates.push(predicate![domain_id != hole]);
                }
            }
        }
        predicates
    }

    pub(crate) fn is_value_in_domain(&self, domain_id: DomainId, value: i32) -> bool {
        let (lower_bound, upper_bound) = self.bounds[domain_id];

        if value < lower_bound || value > upper_bound {
            return false;
        }

        let domain = &self.domains[domain_id];
        domain.contains(value)
    }

    /// Returns whether any of the values `start..=end` (both inclusive) is in the domain of
    /// `domain_id`.
    pub(crate) fn contains_any_in_range(&self, domain_id: DomainId, start: i32, end: i32) -> bool {
        self.domains[domain_id]
            .first_value_in_range(start, end)
            .is_some()
    }

    /// Returns the smallest value in `[start, end]` which is in the domain of `domain_id`, if
    /// there is one.
    pub(crate) fn first_value_in_range(
        &self,
        domain_id: DomainId,
        start: i32,
        end: i32,
    ) -> Option<i32> {
        self.domains[domain_id].first_value_in_range(start, end)
    }

    /// Returns a value in `[start, end]` which was removed by the trail entry with which the last
    /// remaining value of `[start, end]` was removed from the domain of `domain_id`, or `None` if
    /// a value of `[start, end]` is in the domain.
    ///
    /// The value is in the domain again after backtracking to before that trail entry, i.e.,
    /// whenever `[x not in [start, end]]` is no longer true.
    pub(crate) fn value_in_range_removed_last(
        &self,
        domain_id: DomainId,
        start: i32,
        end: i32,
    ) -> Option<i32> {
        let trail_position = self.domains[domain_id]
            .removal_info_of_range(start, end)?
            .trail_position;
        // The values removed by an entry which removes values are exactly the piece(s) which it
        // created; the ranges of a bound can contain values which were removed before (as
        // pieces), and the other values in them were removed by the entry.
        let entry = &self.trail[trail_position];
        let (first_range, second_range) = entry.removed_ranges();
        let value = std::iter::once(first_range).chain(second_range).find_map(
            |(removed_start, removed_end)| {
                let (from, to) = (removed_start.max(start), removed_end.min(end));
                if entry.predicate.is_not_equal_predicate() {
                    (from <= to).then_some(from)
                } else {
                    self.domains[domain_id].first_value_not_in_piece(from, to)
                }
            },
        );
        pumpkin_assert_simple!(
            value.is_some(),
            "the trail entry which removed the last value of [{start}, {end}] removed a value in it"
        );
        value
    }

    pub(crate) fn is_value_in_domain_at_trail_position(
        &self,
        domain_id: DomainId,
        value: i32,
        trail_position: usize,
    ) -> bool {
        self.domains[domain_id].contains_at_trail_position(value, trail_position)
    }

    pub(crate) fn is_domain_assigned<Var: IntegerVariable>(&self, var: &Var) -> bool {
        var.lower_bound(self) == var.upper_bound(self)
    }

    /// Returns the index of the trail entry at which point the given predicate became true.
    /// In case the predicate is not true, then the function returns None.
    /// Note that it is not necessary for the predicate to be explicitly present on the trail,
    /// e.g., if [x >= 10] is explicitly present on the trail but not [x >= 6], then the
    /// trail position for [x >= 10] will be returned for the case [x >= 6].
    pub(crate) fn get_trail_position(&self, predicate: &Predicate) -> Option<usize> {
        self.get_update_info(predicate).map(|u| u.trail_position)
    }

    /// If the predicate is assigned true, returns the decision level and the trail position at
    /// which it became true (using a single lookup). Otherwise returns None.
    pub(crate) fn get_checkpoint_and_trail_position(
        &self,
        predicate: &Predicate,
    ) -> Option<(usize, usize)> {
        self.get_update_info(predicate)
            .map(|u| (u.checkpoint, u.trail_position))
    }

    /// If the predicate is assigned true, returns the decision level of the predicate.
    /// Otherwise returns None.
    pub(crate) fn get_checkpoint_for_predicate(&self, predicate: &Predicate) -> Option<usize> {
        self.get_update_info(predicate).map(|u| u.checkpoint)
    }

    /// Returns the checkpoint and trail position at which the provided [`Predicate`] became true,
    /// or `None` if it is not true.
    fn get_update_info(&self, predicate: &Predicate) -> Option<PairDecisionLevelTrailPosition> {
        let domain = &self.domains[predicate.get_domain()];
        match predicate.get_predicate_type() {
            PredicateType::NotInInterval => {
                let (lower_bound, upper_bound) = self.interval(*predicate);
                domain.removal_info_of_range(lower_bound, upper_bound)
            }
            PredicateType::InInterval => {
                // Both bounds of the interval need to hold, so the predicate became true when the
                // last of them became true.
                let (lower_bound, upper_bound) = self.interval(*predicate);
                let domain_id = predicate.get_domain();
                let lower_bound_info =
                    domain.get_update_info(&predicate!(domain_id >= lower_bound))?;
                let upper_bound_info =
                    domain.get_update_info(&predicate!(domain_id <= upper_bound))?;
                Some(
                    if lower_bound_info.trail_position > upper_bound_info.trail_position {
                        lower_bound_info
                    } else {
                        upper_bound_info
                    },
                )
            }
            _ => domain.get_update_info(predicate),
        }
    }

    pub fn get_domain_descriptions(&self) -> Vec<Predicate> {
        let mut descriptions: Vec<Predicate> = vec![];
        for domain in self.domains.iter().enumerate() {
            let domain_id = DomainId::new(domain.0 as u32);
            descriptions.append(&mut self.get_domain_description(domain_id));
        }
        descriptions
    }
}

// methods to change the domains
impl Assignments {
    fn tighten_lower_bound(
        &mut self,
        domain_id: DomainId,
        new_lower_bound: i32,
        reason: Option<ReasonRef>,
    ) -> Result<bool, EmptyDomain> {
        // No need to do any changes if the new lower bound is weaker.
        if new_lower_bound <= self.get_lower_bound(domain_id) {
            return self.domains[domain_id].verify_consistency();
        }

        let predicate = predicate!(domain_id >= new_lower_bound);

        let old_lower_bound = self.get_lower_bound(domain_id);
        let old_upper_bound = self.get_upper_bound(domain_id);

        // important to record trail position _before_ pushing to the trail
        let trail_position = self.trail.len();

        self.trail.push(ConstraintProgrammingTrailEntry {
            predicate,
            old_lower_bound,
            old_upper_bound,
            reason,
            range_end: None,
            interval_id: None,
        });

        let checkpoint = self.get_checkpoint();
        let domain = &mut self.domains[domain_id];

        let update_took_place = domain.set_lower_bound(new_lower_bound, checkpoint, trail_position);

        self.bounds[domain_id].0 = domain.lower_bound();

        self.pruned_values += domain.lower_bound().abs_diff(old_lower_bound) as u64;

        let _ = domain.verify_consistency()?;

        Ok(update_took_place)
    }

    fn tighten_upper_bound(
        &mut self,
        domain_id: DomainId,
        new_upper_bound: i32,
        reason: Option<ReasonRef>,
    ) -> Result<bool, EmptyDomain> {
        // No need to do any changes if the new upper bound is weaker.
        if new_upper_bound >= self.get_upper_bound(domain_id) {
            return self.domains[domain_id].verify_consistency();
        }

        let predicate = predicate!(domain_id <= new_upper_bound);

        let old_lower_bound = self.get_lower_bound(domain_id);
        let old_upper_bound = self.get_upper_bound(domain_id);

        // important to record trail position _before_ pushing to the trail
        let trail_position = self.trail.len();

        self.trail.push(ConstraintProgrammingTrailEntry {
            predicate,
            old_lower_bound,
            old_upper_bound,
            reason,
            range_end: None,
            interval_id: None,
        });

        let checkpoint = self.get_checkpoint();
        let domain = &mut self.domains[domain_id];

        let update_took_place = domain.set_upper_bound(new_upper_bound, checkpoint, trail_position);

        self.bounds[domain_id].1 = domain.upper_bound();

        self.pruned_values += old_upper_bound.abs_diff(domain.upper_bound()) as u64;

        let _ = domain.verify_consistency()?;

        Ok(update_took_place)
    }

    fn make_assignment(
        &mut self,
        domain_id: DomainId,
        assigned_value: i32,
        reason: Option<ReasonRef>,
    ) -> Result<bool, EmptyDomain> {
        let mut update_took_place = false;

        let predicate = predicate!(domain_id == assigned_value);

        let old_lower_bound = self.get_lower_bound(domain_id);
        let old_upper_bound = self.get_upper_bound(domain_id);

        if old_lower_bound == assigned_value && old_upper_bound == assigned_value {
            return self.domains[domain_id].verify_consistency();
        }

        // important to record trail position _before_ pushing to the trail
        let trail_position = self.trail.len();

        self.trail.push(ConstraintProgrammingTrailEntry {
            predicate,
            old_lower_bound,
            old_upper_bound,
            reason,
            range_end: None,
            interval_id: None,
        });

        let checkpoint = self.get_checkpoint();
        let domain = &mut self.domains[domain_id];

        if old_lower_bound < assigned_value {
            update_took_place |= domain.set_lower_bound(assigned_value, checkpoint, trail_position);
            self.bounds[domain_id].0 = domain.lower_bound();
            self.pruned_values += domain.lower_bound().abs_diff(old_lower_bound) as u64;
        }

        if old_upper_bound > assigned_value {
            update_took_place |= domain.set_upper_bound(assigned_value, checkpoint, trail_position);
            self.bounds[domain_id].1 = domain.upper_bound();
            self.pruned_values += domain.upper_bound().abs_diff(old_upper_bound) as u64;
        }

        let _ = self.domains[domain_id].verify_consistency()?;

        Ok(update_took_place)
    }

    fn remove_value_from_domain(
        &mut self,
        domain_id: DomainId,
        removed_value_from_domain: i32,
        reason: Option<ReasonRef>,
    ) -> Result<bool, EmptyDomain> {
        // No need to do any changes if the value is not present anyway.
        if !self.domains[domain_id].contains(removed_value_from_domain) {
            return self.domains[domain_id].verify_consistency();
        }

        self.remove_run(
            domain_id,
            removed_value_from_domain,
            removed_value_from_domain,
            reason,
        )?;

        Ok(true)
    }

    /// Removes the values `start..=end` from the domain using a single trail entry.
    ///
    /// All of these values should be in the domain.
    fn remove_run(
        &mut self,
        domain_id: DomainId,
        start: i32,
        end: i32,
        reason: Option<ReasonRef>,
    ) -> Result<(), EmptyDomain> {
        pumpkin_assert_moderate!(
            (start..=end).all(|value| self.domains[domain_id].contains(value)),
            "all values of a run should be in the domain"
        );

        let old_lower_bound = self.get_lower_bound(domain_id);
        let old_upper_bound = self.get_upper_bound(domain_id);

        // important to record trail position _before_ pushing to the trail
        let trail_position = self.trail.len();

        self.trail.push(ConstraintProgrammingTrailEntry {
            predicate: predicate!(domain_id != start),
            old_lower_bound,
            old_upper_bound,
            reason,
            range_end: (start != end).then_some(end),
            interval_id: None,
        });

        let checkpoint = self.get_checkpoint();
        let domain = &mut self.domains[domain_id];

        domain.remove_range(start, end, checkpoint, trail_position);

        let changed_lower_bound = domain.lower_bound().abs_diff(old_lower_bound) as u64;
        let changed_upper_bound = old_upper_bound.abs_diff(domain.upper_bound()) as u64;

        if changed_lower_bound + changed_upper_bound > 0 {
            self.pruned_values += changed_upper_bound + changed_lower_bound;
        } else {
            self.pruned_values += end.abs_diff(start) as u64 + 1;
        }

        self.update_bounds_snapshot(domain_id);
        let _ = self.domains[domain_id].verify_consistency()?;

        Ok(())
    }

    /// Removes the values `start..=end` from the domain of `domain_id`.
    ///
    /// Values which are not in the domain are skipped: the remaining values are split into
    /// maximal runs of consecutive values in the domain, and each run is removed using a single
    /// trail entry, all sharing the provided `reason`. For example, if the domain is `[0, 10]`
    /// with the hole `[4, 6]`, then removing `[2, 8]` removes the runs `[2, 3]` and `[7, 8]`.
    ///
    /// If the removal results in an empty domain, then the last removed value is removed using
    /// its own trail entry, such that the last trail entry is a disequality predicate for the last
    /// value in the domain (as is the case when removing a single value).
    ///
    /// Returns whether any value was removed, or [`EmptyDomain`] if the domain became empty.
    pub(crate) fn remove_range_from_domain(
        &mut self,
        domain_id: DomainId,
        start: i32,
        end: i32,
        reason: Option<ReasonRef>,
        notification_engine: &mut NotificationEngine,
    ) -> Result<bool, EmptyDomain> {
        let (lower_bound_before, upper_bound_before) = self.bounds[domain_id];

        let first = start.max(lower_bound_before);
        let last = end.min(upper_bound_before);
        if first > last {
            return self.domains[domain_id].verify_consistency();
        }

        // If all values in the domain are removed, then we remove the upper-bound separately
        // (see the documentation of this method).
        let empties_domain = first == lower_bound_before && last == upper_bound_before;
        let last_of_runs = if empties_domain { last - 1 } else { last };

        // We first determine all of the runs (since the domain cannot be updated while going over
        // its holes), and then remove them.
        let mut runs = std::mem::take(&mut self.runs_buffer);
        runs.clear();
        self.domains[domain_id].runs_in_domain(first, last_of_runs, &mut runs);

        let removal_took_place = !runs.is_empty();
        for &(run_start, run_end) in &runs {
            self.remove_run(domain_id, run_start, run_end, reason)?;
        }
        self.runs_buffer = runs;

        if empties_domain {
            self.remove_run(domain_id, last, last, reason)?;
            unreachable!("removing all values from the domain results in an empty domain");
        }

        if removal_took_place {
            notification_engine.event_occurred(
                lower_bound_before,
                upper_bound_before,
                self.domains[domain_id].lower_bound(),
                self.domains[domain_id].upper_bound(),
                removal_took_place,
                domain_id,
            );
        }

        Ok(removal_took_place)
    }

    /// Apply the given [`Predicate`] to the integer domains.
    ///
    /// In case where the [`Predicate`] is already true, this does nothing and will
    /// return `false`. If the predicate was unassigned and became true, then `true`
    /// is returned. If instead applying the [`Predicate`] leads to an
    /// [`EmptyDomain`], the error variant is returned.
    pub(crate) fn post_predicate(
        &mut self,
        predicate: Predicate,
        reason: Option<ReasonRef>,
        notification_engine: &mut NotificationEngine,
    ) -> Result<bool, EmptyDomain> {
        let (lower_bound_before, upper_bound_before) = self.bounds[predicate.get_domain()];

        let mut removal_took_place = false;

        let domain_id = predicate.get_domain();
        let value = predicate.get_right_hand_side();

        let update_took_place = match predicate.get_predicate_type() {
            PredicateType::NotInInterval => {
                // The values of the interval are removed as a range (which also notifies the
                // notification engine).
                let (lower_bound, upper_bound) = self.interval(predicate);
                let num_trail_entries_before = self.trail.len();
                let result = self.remove_range_from_domain(
                    domain_id,
                    lower_bound,
                    upper_bound,
                    reason,
                    notification_engine,
                );

                // The entries which removed the values are marked as removing them due to the
                // interval predicate.
                for entry in &mut self.trail[num_trail_entries_before..] {
                    entry.interval_id = Some(predicate.interval_id());
                }

                return result;
            }
            PredicateType::InInterval => {
                let (lower_bound, upper_bound) = self.interval(predicate);
                let lower_bound_changed =
                    self.tighten_lower_bound(domain_id, lower_bound, reason)?;
                let upper_bound_changed =
                    self.tighten_upper_bound(domain_id, upper_bound, reason)?;
                lower_bound_changed || upper_bound_changed
            }
            PredicateType::LowerBound => self.tighten_lower_bound(domain_id, value, reason)?,
            PredicateType::UpperBound => self.tighten_upper_bound(domain_id, value, reason)?,
            PredicateType::NotEqual => {
                removal_took_place = self.remove_value_from_domain(domain_id, value, reason)?;
                removal_took_place
            }
            PredicateType::Equal => self.make_assignment(domain_id, value, reason)?,
        };

        if update_took_place {
            notification_engine.event_occurred(
                lower_bound_before,
                upper_bound_before,
                self.domains[predicate.get_domain()].lower_bound(),
                self.domains[predicate.get_domain()].upper_bound(),
                removal_took_place,
                predicate.get_domain(),
            );
        }

        Ok(update_took_place)
    }

    /// Determines whether the provided [`Predicate`] holds in the current state of the
    /// [`Assignments`]. In case the predicate is not assigned yet (neither true nor false),
    /// returns None.
    pub(crate) fn evaluate_predicate(&self, predicate: Predicate) -> Option<bool> {
        let domain_id = predicate.get_domain();
        let value = predicate.get_right_hand_side();

        match predicate.get_predicate_type() {
            PredicateType::NotInInterval => self.evaluate_not_in_interval(predicate),
            PredicateType::InInterval => self.evaluate_not_in_interval(!predicate).map(|v| !v),
            PredicateType::LowerBound => {
                if self.get_lower_bound(domain_id) >= value {
                    Some(true)
                } else if self.get_upper_bound(domain_id) < value {
                    Some(false)
                } else {
                    None
                }
            }
            PredicateType::UpperBound => {
                if self.get_upper_bound(domain_id) <= value {
                    Some(true)
                } else if self.get_lower_bound(domain_id) > value {
                    Some(false)
                } else {
                    None
                }
            }
            PredicateType::NotEqual => {
                if !self.is_value_in_domain(domain_id, value) {
                    Some(true)
                } else if let Some(assigned_value) = self.get_assigned_value(&domain_id) {
                    // Previous branch concluded the value is not in the domain, so if the variable
                    // is assigned, then it is assigned to the not equals value.
                    pumpkin_assert_simple!(assigned_value == value);
                    Some(false)
                } else {
                    None
                }
            }
            PredicateType::Equal => {
                if !self.is_value_in_domain(domain_id, value) {
                    Some(false)
                } else if let Some(assigned_value) = self.get_assigned_value(&domain_id) {
                    pumpkin_assert_moderate!(assigned_value == value);
                    Some(true)
                } else {
                    None
                }
            }
        }
    }

    /// Determines whether the provided [`Predicate`] holds at the provided trail position. In case
    /// the predicate is not assigned yet (neither true nor false), returns None.
    pub(crate) fn evaluate_predicate_at_trail_position(
        &self,
        predicate: Predicate,
        trail_position: usize,
    ) -> Option<bool> {
        let domain_id = predicate.get_domain();
        let value = predicate.get_right_hand_side();

        match predicate.get_predicate_type() {
            PredicateType::NotInInterval | PredicateType::InInterval => {
                // The predicate is true (false) at the trail position if it (its negation) became
                // true at or before the trail position.
                if self
                    .get_trail_position(&predicate)
                    .is_some_and(|position| position <= trail_position)
                {
                    Some(true)
                } else if self
                    .get_trail_position(&!predicate)
                    .is_some_and(|position| position <= trail_position)
                {
                    Some(false)
                } else {
                    None
                }
            }
            PredicateType::LowerBound => {
                if self.get_lower_bound_at_trail_position(domain_id, trail_position) >= value {
                    Some(true)
                } else if self.get_upper_bound_at_trail_position(domain_id, trail_position) < value
                {
                    Some(false)
                } else {
                    None
                }
            }
            PredicateType::UpperBound => {
                if self.get_upper_bound_at_trail_position(domain_id, trail_position) <= value {
                    Some(true)
                } else if self.get_lower_bound_at_trail_position(domain_id, trail_position) > value
                {
                    Some(false)
                } else {
                    None
                }
            }
            PredicateType::NotEqual => {
                if !self.is_value_in_domain_at_trail_position(domain_id, value, trail_position) {
                    Some(true)
                } else if let Some(assigned_value) =
                    self.get_assigned_value_at_trail_position(&domain_id, trail_position)
                {
                    // Previous branch concluded the value is not in the domain, so if the variable
                    // is assigned, then it is assigned to the not equals value.
                    pumpkin_assert_simple!(assigned_value == value);
                    Some(false)
                } else {
                    None
                }
            }
            PredicateType::Equal => {
                if !self.is_value_in_domain_at_trail_position(domain_id, value, trail_position) {
                    Some(false)
                } else if let Some(assigned_value) =
                    self.get_assigned_value_at_trail_position(&domain_id, trail_position)
                {
                    pumpkin_assert_moderate!(assigned_value == value);
                    Some(true)
                } else {
                    None
                }
            }
        }
    }

    pub(crate) fn get_assigned_value_at_trail_position<Var: IntegerVariable>(
        &self,
        var: &Var,
        trail_position: usize,
    ) -> Option<i32> {
        self.is_domain_assigned_at_trail_position(var, trail_position)
            .then(|| var.lower_bound(self))
    }

    pub(crate) fn is_domain_assigned_at_trail_position<Var: IntegerVariable>(
        &self,
        var: &Var,
        trail_position: usize,
    ) -> bool {
        var.lower_bound_at_trail_position(self, trail_position)
            == var.upper_bound_at_trail_position(self, trail_position)
    }

    pub(crate) fn is_predicate_satisfied(&self, predicate: Predicate) -> bool {
        self.evaluate_predicate(predicate)
            .is_some_and(|truth_value| truth_value)
    }

    #[allow(unused, reason = "makes sense to have in this API")]
    pub(crate) fn is_predicate_falsified(&self, predicate: Predicate) -> bool {
        self.evaluate_predicate(predicate)
            .is_some_and(|truth_value| !truth_value)
    }

    /// Synchronises the internal structures of [`Assignments`] based on the fact that
    /// backtracking to `new_checkpoint` is taking place. This method returns the list of
    /// [`DomainId`]s and their values which were fixed (i.e. domain of size one) before
    /// backtracking and are unfixed (i.e. domain of two or more values) after synchronisation.
    pub(crate) fn synchronise(
        &mut self,
        new_checkpoint: usize,
        notification_engine: &mut NotificationEngine,
    ) -> Vec<(DomainId, i32)> {
        let mut unfixed_variables = Vec::new();
        let num_trail_entries_before_synchronisation = self.num_trail_entries();

        pumpkin_assert_simple!(
            new_checkpoint <= self.trail.get_checkpoint(),
            "Expected the new decision level {new_checkpoint} to be less than or equal to the current decision level {}",
            self.trail.get_checkpoint(),
        );

        self.trail
            .synchronise(new_checkpoint)
            .enumerate()
            .for_each(|(index, entry)| {
                // Calculate how many values are re-introduced into the domain.
                let domain_id = entry.predicate.get_domain();
                let lower_bound_before = self.domains[domain_id].lower_bound();
                let upper_bound_before = self.domains[domain_id].upper_bound();

                let trail_index = num_trail_entries_before_synchronisation - index - 1;

                let add_on_upper_bound = entry.old_upper_bound.abs_diff(upper_bound_before) as u64;
                let add_on_lower_bound = entry.old_lower_bound.abs_diff(lower_bound_before) as u64;
                self.pruned_values -= add_on_upper_bound + add_on_lower_bound;

                if add_on_lower_bound + add_on_upper_bound == 0 {
                    self.pruned_values -= entry.num_removed_values();
                }

                let fixed_before =
                    self.domains[domain_id].lower_bound() == self.domains[domain_id].upper_bound();
                self.domains[domain_id].undo_trail_entry(&entry);

                let new_lower_bound = self.domains[domain_id].lower_bound();
                let new_upper_bound = self.domains[domain_id].upper_bound();
                self.bounds[domain_id] = (new_lower_bound, new_upper_bound);

                notification_engine.undo_trail_entry(
                    fixed_before,
                    lower_bound_before,
                    upper_bound_before,
                    new_lower_bound,
                    new_upper_bound,
                    trail_index,
                    entry.predicate,
                );

                if new_lower_bound != new_upper_bound {
                    // Variable used to be fixed but is not after backtracking
                    unfixed_variables.push((domain_id, lower_bound_before));
                }
            });

        // Drain does not remove the events from the internal data structure. Elements are removed
        // lazily, as the iterator gets executed. For this reason we go through the entire iterator.
        notification_engine.clear_events();

        unfixed_variables
    }

    /// todo: This is a temporary hack, not to be used in general.
    pub(crate) fn remove_last_trail_element(&mut self) -> (Predicate, ReasonRef) {
        let entry = self.trail.pop().unwrap();
        let domain_id = entry.predicate.get_domain();
        self.domains[domain_id].undo_trail_entry(&entry);
        self.update_bounds_snapshot(domain_id);

        let reason_ref = entry.reason.unwrap();

        (entry.predicate, reason_ref)
    }

    /// Get the number of values pruned from all the domains.
    pub(crate) fn get_pruned_value_count(&self) -> u64 {
        self.pruned_values
    }

    fn update_bounds_snapshot(&mut self, domain_id: DomainId) {
        self.bounds[domain_id] = (
            self.domains[domain_id].lower_bound(),
            self.domains[domain_id].upper_bound(),
        );
    }
}

impl Assignments {
    #[deprecated]
    pub(crate) fn get_reason_for_predicate_brute_force(&self, predicate: Predicate) -> ReasonRef {
        self.trail
            .iter()
            .find_map(|entry| {
                if entry.covers(predicate) {
                    entry.reason
                } else {
                    None
                }
            })
            .unwrap_or_else(|| panic!("could not find a reason for predicate {predicate}"))
    }
}

#[derive(Clone, Debug)]
pub(crate) struct ConstraintProgrammingTrailEntry {
    pub predicate: Predicate,
    /// Explicitly store the bound before the predicate was applied so that it is easier later on
    ///  to update the bounds when backtracking.
    pub(crate) old_lower_bound: i32,
    pub(crate) old_upper_bound: i32,
    /// Stores the a reference to the reason in the `ReasonStore`, only makes sense if a
    /// propagation  took place, e.g., does _not_ make sense in the case of a decision or if
    /// the update was due  to synchronisation from the propositional trail.
    pub(crate) reason: Option<ReasonRef>,
    /// For a [`PredicateType::NotEqual`] entry which removed several consecutive values at once,
    /// the last removed value (inclusive); the removed values are then `rhs..=range_end`, where
    /// `rhs` is the right-hand side of [`ConstraintProgrammingTrailEntry::predicate`].
    ///
    /// This is `None` for all other entries (including the removal of a single value).
    pub(crate) range_end: Option<i32>,
    /// For the entries which removed values because the interval predicate `[x not in [a, b]]`
    /// was posted, the identifier of the interval `[a, b]` (see [`Predicate`]).
    ///
    /// The entry with which the interval predicate became true is considered to have set it to
    /// true explicitly (see [`ConstraintProgrammingTrailEntry::covers`]), and the values removed
    /// by these entries are explained by the interval predicate (see
    /// `State::get_propagation_reason`).
    pub(crate) interval_id: Option<u32>,
}

impl ConstraintProgrammingTrailEntry {
    /// Returns whether `predicate` was explicitly set to true by this trail entry.
    ///
    /// This is the case if it is the [`ConstraintProgrammingTrailEntry::predicate`], or if it is a
    /// disequality predicate for one of the values removed by this entry.
    pub(crate) fn covers(&self, predicate: Predicate) -> bool {
        if self.predicate == predicate {
            return true;
        }

        if predicate.is_interval_predicate() {
            return predicate.get_predicate_type() == PredicateType::NotInInterval
                && predicate.get_domain() == self.predicate.get_domain()
                && self.interval_id == Some(predicate.interval_id());
        }

        let Some(range_end) = self.range_end else {
            return false;
        };

        predicate.is_not_equal_predicate()
            && predicate.get_domain() == self.predicate.get_domain()
            && (self.predicate.get_right_hand_side()..=range_end)
                .contains(&predicate.get_right_hand_side())
    }

    /// Returns the (at most two) ranges of values which were removed from the domain by this trail
    /// entry, as `(start, end)` pairs which may be empty (`start > end`).
    ///
    /// For a bound, this is the range between the old and the new bound, which can contain values
    /// which were removed before (as holes). When a bound moves past values which were already
    /// removed beyond the new bound, these values are not included.
    pub(crate) fn removed_ranges(&self) -> ((i32, i32), Option<(i32, i32)>) {
        let value = self.predicate.get_right_hand_side();
        match self.predicate.get_predicate_type() {
            PredicateType::LowerBound => ((self.old_lower_bound, value - 1), None),
            PredicateType::UpperBound => ((value + 1, self.old_upper_bound), None),
            PredicateType::Equal => (
                (self.old_lower_bound, value - 1),
                Some((value + 1, self.old_upper_bound)),
            ),
            PredicateType::NotEqual => ((value, self.range_end.unwrap_or(value)), None),
            PredicateType::NotInInterval | PredicateType::InInterval => {
                unreachable!("the predicate of a trail entry is not an interval predicate")
            }
        }
    }

    /// Returns the predicates which were explicitly set to true by this trail entry; this is
    /// [`ConstraintProgrammingTrailEntry::predicate`], or a disequality predicate for every
    /// removed value if this entry removed several values at once.
    pub(crate) fn propagated_predicates(&self) -> impl Iterator<Item = Predicate> + use<> {
        let predicate = self.predicate;
        let domain_id = predicate.get_domain();
        let start = predicate.get_right_hand_side();
        let range_end = self.range_end;

        // Without a range, the iterator yields `predicate` exactly once.
        (start..=range_end.unwrap_or(start)).map(move |value| {
            if range_end.is_some() {
                predicate!(domain_id != value)
            } else {
                predicate
            }
        })
    }

    /// Returns the number of values removed by this entry if it is a disequality entry, and 0
    /// otherwise.
    fn num_removed_values(&self) -> u64 {
        if !self.predicate.is_not_equal_predicate() {
            return 0;
        }

        let start = self.predicate.get_right_hand_side();
        self.range_end.unwrap_or(start).abs_diff(start) as u64 + 1
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct PairDecisionLevelTrailPosition {
    checkpoint: usize,
    trail_position: usize,
}

/// A piece of consecutive values `[start, end]` (both inclusive) which were removed from a domain
/// at the same time; the start of the piece is the key in [`IntegerDomain::holes`].
#[derive(Clone, Copy, Debug)]
struct HolePiece {
    /// The last value of the removed piece (inclusive).
    end: i32,
    update_info: PairDecisionLevelTrailPosition,
}

/// A maximal run of consecutive removed values `[start, end]` (both inclusive), consisting of one
/// or more adjacent pieces of [`IntegerDomain::holes`]; the start of the run is the key in
/// [`IntegerDomain::runs`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct RemovedRun {
    /// The last value of the run (inclusive).
    end: i32,
    /// The decision level and trail position of the latest removal of the pieces in the run.
    latest: PairDecisionLevelTrailPosition,
}

#[derive(Clone, Debug)]
struct BoundUpdateInfo {
    bound: i32,
    checkpoint: usize,
    trail_position: usize,
}

#[derive(Clone, Debug)]
struct HoleUpdateInfo {
    /// The first value of the removed piece (inclusive); this is the key of the piece in
    /// [`IntegerDomain::holes`].
    start: i32,
    /// The last value of the removed piece (inclusive), i.e., the removed values are
    /// `start..=end`.
    end: i32,

    checkpoint: usize,

    triggered_lower_bound_update: bool,
    triggered_upper_bound_update: bool,

    /// The runs (see [`IntegerDomain::runs`]) directly before and after the removed piece which
    /// were merged with it; they are restored when the removal is undone.
    merged_left_run: Option<(i32, RemovedRun)>,
    merged_right_run: Option<(i32, RemovedRun)>,
}

/// This is the CP representation of a domain. It stores the bounds alongside holes in the domain.
/// When the domain is in an empty state, `lower_bound > upper_bound`.
/// The domain tracks all domain changes, so it is possible to query the domain at a given
/// cp trail position, i.e., the domain at some previous point in time.
/// This is needed to support lazy explanations.
#[derive(Clone, Debug)]
struct IntegerDomain {
    id: DomainId,
    /// The 'updates' fields chronologically records the changes to the domain.
    lower_bound_updates: Vec<BoundUpdateInfo>,
    upper_bound_updates: Vec<BoundUpdateInfo>,
    hole_updates: Vec<HoleUpdateInfo>,
    /// Auxiliary data structure to make it easy to check if a value is present or not.
    /// This is done to avoid going through 'hole_updates'.
    ///
    /// Each entry is a piece of consecutive values which were removed by a single removal; it
    /// consists of the first value of the piece and the [`HolePiece`] (containing the last value
    /// of the piece and the decision level and trail position of the removal). The pieces are
    /// disjoint, but pieces are not merged when they are adjacent, so that the time of removal is
    /// known for every value.
    ///
    /// The entries are sorted by their first value, such that the piece containing a value can be
    /// found using binary search.
    holes: Vec<(i32, HolePiece)>,
    /// The maximal runs of consecutive removed values in [`IntegerDomain::holes`] (i.e., adjacent
    /// pieces are merged), sorted by their first value, together with the latest removal of the
    /// pieces in each run.
    ///
    /// The value after a run is never in a piece, so the first value after a value in a piece
    /// which is not in a piece is found using a single binary search.
    runs: Vec<(i32, RemovedRun)>,
    // Records the trail entry at which all of the root bounds are true
    initial_bounds_below_trail: usize,
    /// The holes that exist in the input problem.
    initial_holes: Vec<i32>,
}

impl IntegerDomain {
    fn new(
        lower_bound: i32,
        lower_bound_position: usize,
        upper_bound: i32,
        upper_bound_position: usize,
        id: DomainId,
    ) -> IntegerDomain {
        pumpkin_assert_simple!(lower_bound <= upper_bound, "Cannot create an empty domain.");

        let lower_bound_updates = vec![BoundUpdateInfo {
            bound: lower_bound,
            checkpoint: 0,
            trail_position: lower_bound_position,
        }];

        let upper_bound_updates = vec![BoundUpdateInfo {
            bound: upper_bound,
            checkpoint: 0,
            trail_position: upper_bound_position,
        }];

        IntegerDomain {
            id,
            initial_holes: vec![],
            lower_bound_updates,
            upper_bound_updates,
            hole_updates: vec![],
            holes: Default::default(),
            runs: Default::default(),
            initial_bounds_below_trail: std::cmp::max(lower_bound_position, upper_bound_position),
        }
    }

    fn lower_bound(&self) -> i32 {
        // the last entry contains the current lower bound
        self.lower_bound_updates
            .last()
            .expect("Cannot be empty.")
            .bound
    }

    fn lower_bound_checkpoint(&self) -> usize {
        self.lower_bound_updates
            .last()
            .expect("Cannot be empty.")
            .checkpoint
    }

    fn initial_lower_bound(&self) -> i32 {
        // the first entry is never removed,
        // and contains the bound that was assigned upon creation
        self.lower_bound_updates[0].bound
    }

    fn lower_bound_at_trail_position(&self, trail_position: usize) -> i32 {
        // TODO: could possibly cache old queries, and maybe even first checking large/small trail
        // position values (in case those are commonly used)

        // We find the update with the largest trail position such that it is smaller than or equal
        // to the input trail position
        //
        // Recall that by the nature of the updates, the updates are stored in increasing order of
        // trail position.
        //
        // We find the first index such that `u.trail_position > trail_position` and then we
        // subtract 1 from that
        let index = self
            .lower_bound_updates
            .partition_point(|u| u.trail_position <= trail_position);

        self.lower_bound_updates[index.saturating_sub(1)].bound
    }

    fn upper_bound(&self) -> i32 {
        // the last entry contains the current upper bound
        self.upper_bound_updates
            .last()
            .expect("Cannot be empty.")
            .bound
    }

    fn checkpoint(&self) -> usize {
        self.upper_bound_updates
            .last()
            .expect("Cannot be empty.")
            .checkpoint
    }

    fn initial_upper_bound(&self) -> i32 {
        // the first entry is never removed,
        // and contains the bound that was assigned upon creation
        self.upper_bound_updates[0].bound
    }

    fn upper_bound_at_trail_position(&self, trail_position: usize) -> i32 {
        // TODO: could possibly cache old queries, and maybe even first checking large/small trail
        // position values (in case those are commonly used)

        // We find the update with the largest trail position such that it is smaller than or equal
        // to the input trail position
        //
        // Recall that by the nature of the updates, the updates are stored in increasing order of
        // trail position.
        //
        // We find the first index such that `u.trail_position > trail_position` and then we
        // subtract 1 from that
        let index = self
            .upper_bound_updates
            .partition_point(|u| u.trail_position <= trail_position)
            .saturating_sub(1);

        self.upper_bound_updates[index].bound
    }

    fn domain_iterator(&self) -> IntegerDomainIterator<'_> {
        // Ideally we use into_iter but I did not manage to get it to work,
        // because the iterator takes a lifelines
        // (the iterator takes a reference to the domain).
        // So this will do for now.
        IntegerDomainIterator::new(self)
    }

    /// Returns the index (in [`IntegerDomain::holes`]) of the first piece which starts after
    /// `value`; the piece before it (if any) is the last piece which starts at or before `value`.
    fn index_of_first_piece_after(&self, value: i32) -> usize {
        self.holes
            .partition_point(|&(piece_start, _)| piece_start <= value)
    }

    /// Returns the start and the run of removed values which contains `value`, if any.
    fn run_containing(&self, value: i32) -> Option<(i32, RemovedRun)> {
        let index = self
            .runs
            .partition_point(|&(run_start, _)| run_start <= value)
            .checked_sub(1)?;
        let (run_start, run) = self.runs[index];
        (value <= run.end).then_some((run_start, run))
    }

    /// Returns the latest removal of the pieces which overlap with `from..=to`, all of which
    /// should be removed.
    fn latest_removal_of_pieces(&self, from: i32, to: i32) -> PairDecisionLevelTrailPosition {
        let first_index = self.index_of_first_piece_after(from).saturating_sub(1);
        self.holes[first_index..]
            .iter()
            .take_while(|&&(piece_start, _)| piece_start <= to)
            .filter(|&&(_, piece)| piece.end >= from)
            .map(|&(_, piece)| piece.update_info)
            .max_by_key(|info| info.trail_position)
            .expect("the values should be removed")
    }

    /// Returns whether [`IntegerDomain::runs`] consists of exactly the maximal runs of the pieces
    /// in [`IntegerDomain::holes`], with their latest removals.
    fn runs_match_pieces(&self) -> bool {
        let mut runs: Vec<(i32, RemovedRun)> = vec![];
        for &(piece_start, piece) in &self.holes {
            match runs.last_mut() {
                Some((_, run)) if run.end + 1 == piece_start => {
                    run.end = piece.end;
                    if piece.update_info.trail_position > run.latest.trail_position {
                        run.latest = piece.update_info;
                    }
                }
                _ => runs.push((
                    piece_start,
                    RemovedRun {
                        end: piece.end,
                        latest: piece.update_info,
                    },
                )),
            }
        }
        runs == self.runs
    }

    /// Returns the start and the removed piece which contains `value`, if any.
    fn piece_containing(&self, value: i32) -> Option<(i32, HolePiece)> {
        let index = self.index_of_first_piece_after(value).checked_sub(1)?;
        let (piece_start, piece) = self.holes[index];
        (value <= piece.end).then_some((piece_start, piece))
    }

    /// Returns the checkpoint and trail position at which the last value in `from..=to` was
    /// removed from the domain, or `None` if any of these values is still in the domain.
    ///
    /// A value is either removed explicitly (as part of a hole piece) or by a bound passing it.
    /// The values which are not in a hole piece form gaps between the pieces; such a gap lies
    /// entirely below the lower-bound or above the upper-bound (otherwise it contains a value in
    /// the domain), so its values were removed last when the bound passed the value of the gap
    /// furthest from that bound.
    fn removal_info_of_range(&self, from: i32, to: i32) -> Option<PairDecisionLevelTrailPosition> {
        let mut latest: Option<PairDecisionLevelTrailPosition> = None;
        let mut update_latest = |info: PairDecisionLevelTrailPosition| {
            if latest.is_none_or(|latest| latest.trail_position < info.trail_position) {
                latest = Some(info);
            }
        };

        let mut value = from;
        while value <= to {
            if let Some((run_start, run)) = self.run_containing(value) {
                // If the whole run lies within the range, then its latest removal is known;
                // otherwise, the pieces of the run within the range are considered.
                if run_start == value && run.end <= to {
                    update_latest(run.latest);
                } else {
                    update_latest(self.latest_removal_of_pieces(value, run.end.min(to)));
                }
                value = run.end.saturating_add(1);
                if run.end >= to {
                    break;
                }
                continue;
            }

            // The values `value..=gap_end` are not in a hole piece.
            let gap_end = self
                .runs
                .get(
                    self.runs
                        .partition_point(|&(run_start, _)| run_start <= value),
                )
                .map_or(to, |&(next_run_start, _)| to.min(next_run_start - 1));

            if gap_end < self.lower_bound() {
                update_latest(self.get_update_info(&predicate!(self.id >= gap_end + 1))?);
            } else if value > self.upper_bound() {
                update_latest(self.get_update_info(&predicate!(self.id <= value - 1))?);
            } else {
                return None;
            }

            value = gap_end + 1;
        }

        latest
    }

    /// Returns the smallest value in `from..=to` which is not in a piece of removed values, if
    /// any; note that such a value is not necessarily in the domain (it can be out of bounds).
    fn first_value_not_in_piece(&self, from: i32, to: i32) -> Option<i32> {
        let value = self
            .run_containing(from)
            .map_or(from, |(_, run)| run.end.saturating_add(1));
        (from <= to && value <= to).then_some(value)
    }

    /// Returns the removed piece which contains `value`, if any.
    fn hole_containing(&self, value: i32) -> Option<HolePiece> {
        self.piece_containing(value).map(|(_, piece)| piece)
    }

    fn is_hole(&self, value: i32) -> bool {
        self.hole_containing(value).is_some()
    }

    fn contains(&self, value: i32) -> bool {
        self.lower_bound() <= value && value <= self.upper_bound() && !self.is_hole(value)
    }

    fn contains_at_trail_position(&self, value: i32, trail_position: usize) -> bool {
        // If the value is out of bounds,
        // then we can safety say that the value is not in the domain.
        if self.lower_bound_at_trail_position(trail_position) > value
            || self.upper_bound_at_trail_position(trail_position) < value
        {
            return false;
        }
        // Otherwise we need to check if there is a hole with that specific value.

        // In case the hole is made at the given trail position or earlier,
        // the value is not in the domain.
        if let Some(piece) = self.hole_containing(value)
            && piece.update_info.trail_position <= trail_position
        {
            return false;
        }

        // Since none of the previous checks triggered, the value is in the domain.
        true
    }

    #[cfg(test)]
    fn remove_value(
        &mut self,
        removed_value: i32,
        checkpoint: usize,
        trail_position: usize,
    ) -> bool {
        if !self.contains(removed_value) {
            return false;
        }

        self.remove_range(removed_value, removed_value, checkpoint, trail_position);
        true
    }

    /// Removes the values `start..=end` from the domain as a single piece.
    ///
    /// All of these values should be in the domain.
    fn remove_range(&mut self, start: i32, end: i32, checkpoint: usize, trail_position: usize) {
        pumpkin_assert_moderate!(start <= end);
        pumpkin_assert_moderate!(self.lower_bound() <= start && end <= self.upper_bound());
        pumpkin_assert_moderate!(
            (start..=end).all(|value| !self.is_hole(value)),
            "the removed values should not overlap with a hole"
        );

        self.hole_updates.push(HoleUpdateInfo {
            start,
            end,
            checkpoint,
            triggered_lower_bound_update: false,
            triggered_upper_bound_update: false,
            merged_left_run: None,
            merged_right_run: None,
        });
        // Note that it is important to remove the hole now,
        // because the later if statements may use the holes.
        // The piece is inserted at its sorted position; since it does not overlap with any other
        // piece, all pieces before this position end before `start`.
        let index = self.index_of_first_piece_after(start);
        self.holes.insert(
            index,
            (
                start,
                HolePiece {
                    end,
                    update_info: PairDecisionLevelTrailPosition {
                        checkpoint,
                        trail_position,
                    },
                },
            ),
        );
        self.add_piece_to_runs(start, end, checkpoint, trail_position);

        // Check if removing the values triggers a lower bound update.
        if self.lower_bound() == start {
            let _ = self.set_lower_bound(end + 1, checkpoint, trail_position);
            self.hole_updates
                .last_mut()
                .expect("we just pushed a value, so must be present")
                .triggered_lower_bound_update = true;
        }
        // Check if removing the values triggers an upper bound update.
        if self.upper_bound() == end {
            let _ = self.set_upper_bound(start - 1, checkpoint, trail_position);
            self.hole_updates
                .last_mut()
                .expect("we just pushed a value, so must be present")
                .triggered_upper_bound_update = true;
        }
    }

    /// Adds the piece `start..=end`, which was removed at `trail_position`, to
    /// [`IntegerDomain::runs`], merging it with the adjacent runs; these are recorded in the last
    /// entry of [`IntegerDomain::hole_updates`] so that they can be restored.
    fn add_piece_to_runs(
        &mut self,
        start: i32,
        end: i32,
        checkpoint: usize,
        trail_position: usize,
    ) {
        let index = self
            .runs
            .partition_point(|&(run_start, _)| run_start < start);
        let left = index
            .checked_sub(1)
            .map(|left_index| self.runs[left_index])
            .filter(|&(_, run)| run.end + 1 == start);
        let right = self
            .runs
            .get(index)
            .copied()
            .filter(|&(run_start, _)| run_start == end + 1);

        // The piece is the latest removal, so it is the latest removal of the merged run.
        pumpkin_assert_moderate!(
            left.iter()
                .chain(right.iter())
                .all(|(_, run)| run.latest.trail_position < trail_position)
        );
        let merged = (
            left.map_or(start, |(left_start, _)| left_start),
            RemovedRun {
                end: right.map_or(end, |(_, run)| run.end),
                latest: PairDecisionLevelTrailPosition {
                    checkpoint,
                    trail_position,
                },
            },
        );
        match (left.is_some(), right.is_some()) {
            (true, true) => {
                self.runs[index - 1] = merged;
                let _ = self.runs.remove(index);
            }
            (true, false) => self.runs[index - 1] = merged,
            (false, true) => self.runs[index] = merged,
            (false, false) => self.runs.insert(index, merged),
        }

        let hole_update = self
            .hole_updates
            .last_mut()
            .expect("the removal of the piece is recorded");
        hole_update.merged_left_run = left;
        hole_update.merged_right_run = right;
        pumpkin_assert_extreme!(self.runs_match_pieces());
    }

    /// Undoes [`IntegerDomain::add_piece_to_runs`] for the piece of the provided removal.
    fn remove_piece_from_runs(&mut self, hole_update: &HoleUpdateInfo) {
        let index = self
            .runs
            .partition_point(|&(run_start, _)| run_start <= hole_update.start)
            - 1;
        match (hole_update.merged_left_run, hole_update.merged_right_run) {
            (Some(left), Some(right)) => {
                self.runs[index] = left;
                self.runs.insert(index + 1, right);
            }
            (Some(left), None) => self.runs[index] = left,
            (None, Some(right)) => self.runs[index] = right,
            (None, None) => {
                let _ = self.runs.remove(index);
            }
        }
        pumpkin_assert_extreme!(self.runs_match_pieces());
    }

    /// Returns whether any of the values `from..=to` is in the domain.
    ///
    /// The first value within the bounds is in the domain unless it is in a removed piece; in
    /// that case, we go over the pieces which follow it until we find a gap between two pieces
    /// (or reach the end of the range). Typically, this only requires a single binary search.
    /// Returns the smallest value in `[from, to]` which is in the domain, if there is one.
    fn first_value_in_range(&self, from: i32, to: i32) -> Option<i32> {
        let first = from.max(self.lower_bound());
        let last = to.min(self.upper_bound());
        if first > last {
            return None;
        }

        // The value after a run of removed values is not removed (unless it is out of bounds).
        let value = self
            .run_containing(first)
            .map_or(first, |(_, run)| run.end.saturating_add(1));
        (value <= last).then_some(value)
    }

    /// Adds all maximal runs `[run_start, run_end]` of consecutive values in the domain with
    /// `from <= run_start` and `run_end <= to` to `runs`, in increasing order.
    ///
    /// This goes over the removed pieces which overlap with `from..=to` only once (in order of
    /// their values), rather than looking up the pieces one by one.
    fn runs_in_domain(&self, from: i32, to: i32, runs: &mut Vec<(i32, i32)>) {
        // We start from the piece containing `from` (if there is one), since it determines where
        // the first run starts; otherwise, we start from the first piece after `from`.
        let index_after_from = self.index_of_first_piece_after(from);
        let first_piece_index = match self.piece_containing(from) {
            Some(_) => index_after_from - 1,
            None => index_after_from,
        };

        // The start of the current run; the values in `run_start..` are not part of any piece
        // which we have visited so far.
        let mut run_start = from;
        for &(piece_start, piece) in self.holes[first_piece_index..]
            .iter()
            .take_while(|&&(piece_start, _)| piece_start <= to)
        {
            if piece_start > run_start {
                runs.push((run_start, piece_start - 1));
            }
            run_start = run_start.max(piece.end + 1);
        }

        if run_start <= to {
            runs.push((run_start, to));
        }
    }

    fn debug_is_valid_upper_bound_domain_update(
        &self,
        checkpoint: usize,
        trail_position: usize,
    ) -> bool {
        self.upper_bound_updates.last().unwrap().checkpoint <= checkpoint
            && self.upper_bound_updates.last().unwrap().trail_position < trail_position
    }

    fn set_upper_bound(
        &mut self,
        new_upper_bound: i32,
        checkpoint: usize,
        trail_position: usize,
    ) -> bool {
        pumpkin_assert_moderate!(
            self.debug_is_valid_upper_bound_domain_update(checkpoint, trail_position)
        );

        if new_upper_bound >= self.upper_bound() {
            return false;
        }

        self.upper_bound_updates.push(BoundUpdateInfo {
            bound: new_upper_bound,
            checkpoint,
            trail_position,
        });
        self.update_upper_bound_with_respect_to_holes();

        true
    }

    fn update_upper_bound_with_respect_to_holes(&mut self) {
        // Jump over the run of removed values which contains the upper bound; the value before a
        // run is not removed.
        if self.lower_bound() <= self.upper_bound()
            && let Some((start, _)) = self.run_containing(self.upper_bound())
        {
            self.upper_bound_updates.last_mut().unwrap().bound = start - 1;
        }
    }

    fn debug_is_valid_lower_bound_domain_update(
        &self,
        checkpoint: usize,
        trail_position: usize,
    ) -> bool {
        trail_position == 0
            || self.lower_bound_updates.last().unwrap().checkpoint <= checkpoint
                && self.lower_bound_updates.last().unwrap().trail_position < trail_position
    }

    fn set_lower_bound(
        &mut self,
        new_lower_bound: i32,
        checkpoint: usize,
        trail_position: usize,
    ) -> bool {
        pumpkin_assert_moderate!(
            self.debug_is_valid_lower_bound_domain_update(checkpoint, trail_position)
        );

        if new_lower_bound <= self.lower_bound() {
            return false;
        }

        self.lower_bound_updates.push(BoundUpdateInfo {
            bound: new_lower_bound,
            checkpoint,
            trail_position,
        });
        self.update_lower_bound_with_respect_to_holes();

        true
    }

    fn update_lower_bound_with_respect_to_holes(&mut self) {
        // Jump over the run of removed values which contains the lower bound; the value after a
        // run is not removed.
        if self.lower_bound() <= self.upper_bound()
            && let Some((_, run)) = self.run_containing(self.lower_bound())
        {
            self.lower_bound_updates.last_mut().unwrap().bound = run.end + 1;
        }
    }

    fn debug_bounds_check(&self) -> bool {
        // If the domain is empty, the lower bound will be greater than the upper bound.
        if self.lower_bound() > self.upper_bound() {
            true
        } else {
            self.lower_bound() >= self.initial_lower_bound()
                && self.upper_bound() <= self.initial_upper_bound()
                && !self.is_hole(self.lower_bound())
                && !self.is_hole(self.upper_bound())
        }
    }

    fn verify_consistency(&self) -> Result<bool, EmptyDomain> {
        if self.lower_bound() > self.upper_bound() {
            Err(EmptyDomain)
        } else {
            Ok(false)
        }
    }

    fn undo_trail_entry(&mut self, entry: &ConstraintProgrammingTrailEntry) {
        let domain_id = entry.predicate.get_domain();
        match entry.predicate.get_predicate_type() {
            PredicateType::NotInInterval | PredicateType::InInterval => {
                unreachable!("trail entries do not contain interval predicates")
            }
            PredicateType::LowerBound => {
                pumpkin_assert_moderate!(domain_id == self.id);

                let _ = self.lower_bound_updates.pop();
                pumpkin_assert_moderate!(!self.lower_bound_updates.is_empty());
            }
            PredicateType::UpperBound => {
                pumpkin_assert_moderate!(domain_id == self.id);

                let _ = self.upper_bound_updates.pop();
                pumpkin_assert_moderate!(!self.upper_bound_updates.is_empty());
            }
            PredicateType::NotEqual => {
                pumpkin_assert_moderate!(domain_id == self.id);

                let not_equal_constant = entry.predicate.get_right_hand_side();
                let range_end = entry.range_end.unwrap_or(not_equal_constant);

                let hole_update = self
                    .hole_updates
                    .pop()
                    .expect("Must have record of domain removal.");
                pumpkin_assert_moderate!(
                    hole_update.start == not_equal_constant && hole_update.end == range_end
                );

                let index = self.index_of_first_piece_after(hole_update.start) - 1;
                let (removed_start, removed_piece) = self.holes.remove(index);
                pumpkin_assert_moderate!(
                    removed_start == hole_update.start && removed_piece.end == hole_update.end
                );
                self.remove_piece_from_runs(&hole_update);

                if hole_update.triggered_lower_bound_update {
                    let _ = self.lower_bound_updates.pop();
                    pumpkin_assert_moderate!(!self.lower_bound_updates.is_empty());
                }

                if hole_update.triggered_upper_bound_update {
                    let _ = self.upper_bound_updates.pop();
                    pumpkin_assert_moderate!(!self.upper_bound_updates.is_empty());
                }
            }
            PredicateType::Equal => {
                let lower_bound_update = self.lower_bound_updates.last().unwrap();
                let upper_bound_update = self.upper_bound_updates.last().unwrap();

                if lower_bound_update.trail_position > upper_bound_update.trail_position {
                    let _ = self.lower_bound_updates.pop();
                } else if upper_bound_update.trail_position > lower_bound_update.trail_position {
                    let _ = self.upper_bound_updates.pop();
                } else {
                    let _ = self.lower_bound_updates.pop();
                    let _ = self.upper_bound_updates.pop();
                }
            }
        };

        // these asserts will be removed, for now it is a sanity check
        // later we may remove the old bound from the trail entry since it is not needed
        pumpkin_assert_eq_simple!(self.lower_bound(), entry.old_lower_bound);
        pumpkin_assert_eq_simple!(self.upper_bound(), entry.old_upper_bound);

        pumpkin_assert_moderate!(self.debug_bounds_check());
    }

    fn get_update_info(&self, predicate: &Predicate) -> Option<PairDecisionLevelTrailPosition> {
        // Perhaps the recursion could be done in a cleaner way,
        // e.g., separate functions dependibng on the type of predicate.
        // For the initial version, the current version is okay.
        let value = predicate.get_right_hand_side();

        match predicate.get_predicate_type() {
            PredicateType::NotInInterval | PredicateType::InInterval => {
                unreachable!(
                    "the update info of interval predicates is determined by the assignments"
                )
            }
            PredicateType::LowerBound => {
                // Recall that by the nature of the updates,
                // the updates are stored in increasing order of the lower bound.

                // find the update with smallest lower bound
                // that is greater than or equal to the input lower bound
                let position = self
                    .lower_bound_updates
                    .partition_point(|u| u.bound < value);

                (position < self.lower_bound_updates.len()).then(|| {
                    let u = &self.lower_bound_updates[position];
                    PairDecisionLevelTrailPosition {
                        checkpoint: u.checkpoint,
                        trail_position: u.trail_position,
                    }
                })
            }
            PredicateType::UpperBound => {
                // Recall that by the nature of the updates,
                // the updates are stored in decreasing order of the upper bound.

                // find the update with greatest upper bound
                // that is smaller than or equal to the input upper bound
                let position = self
                    .upper_bound_updates
                    .partition_point(|u| u.bound > value);

                (position < self.upper_bound_updates.len()).then(|| {
                    let u = &self.upper_bound_updates[position];
                    PairDecisionLevelTrailPosition {
                        checkpoint: u.checkpoint,
                        trail_position: u.trail_position,
                    }
                })
            }
            PredicateType::NotEqual => {
                // Check the explictly stored holes.
                // If the value has been removed explicitly,
                // then the stored time is the first time the value was removed.
                if let Some(piece) = self.hole_containing(value) {
                    Some(piece.update_info)
                } else {
                    // Otherwise, check the case when the lower/upper bound surpassed the value.
                    // If this never happened, then report that the predicate is not true.

                    // Note that it cannot be that both the lower bound and upper bound surpassed
                    // the not equals constant, i.e., at most one of the two may happen.
                    // So we can stop as soon as we find one of the two.

                    // Check the lower bound first.
                    if let Some(trail_position) =
                        self.get_update_info(&predicate!(predicate.get_domain() > value))
                    {
                        // The lower bound removed the value from the domain,
                        // report the trail position of the lower bound.
                        Some(trail_position)
                    } else {
                        // The lower bound did not surpass the value,
                        // now check the upper bound.
                        self.get_update_info(&predicate!(predicate.get_domain() < value))
                    }
                }
            }
            PredicateType::Equal => {
                // For equality to hold, both the lower and upper bound predicates must hold.
                // Check lower bound first.
                if let Some(lb_trail_position) =
                    self.get_update_info(&predicate!(predicate.get_domain() >= value))
                {
                    // The lower bound found,
                    // now the check depends on the upper bound.

                    // If both the lower and upper bounds are present,
                    // report the trail position of the bound that was set last.
                    // Otherwise, return that the predicate is not on the trail.
                    self.get_update_info(&predicate!(predicate.get_domain() <= value))
                        .map(|ub_trail_position| {
                            if lb_trail_position.trail_position > ub_trail_position.trail_position {
                                lb_trail_position
                            } else {
                                ub_trail_position
                            }
                        })
                }
                // If the lower bound is never reached,
                // then surely the equality predicate cannot be true.
                else {
                    None
                }
            }
        }
    }

    /// Returns the holes which were created on the provided decision level.
    pub(crate) fn get_holes_at_checkpoint(
        &self,
        checkpoint: usize,
    ) -> impl Iterator<Item = i32> + '_ {
        self.hole_updates
            .iter()
            .filter(move |entry| entry.checkpoint == checkpoint)
            .flat_map(|entry| entry.start..=entry.end)
    }

    /// Returns the holes which were created on the current decision level.
    pub(crate) fn get_holes_from_current_checkpoint(
        &self,
        current_checkpoint: usize,
    ) -> impl Iterator<Item = i32> + '_ {
        self.hole_updates
            .iter()
            .rev()
            .take_while(move |entry| entry.checkpoint == current_checkpoint)
            .flat_map(|entry| entry.start..=entry.end)
    }

    /// Returns all of the holes (currently) in the domain of `var` (including ones which were
    /// created at previous decision levels).
    pub(crate) fn get_holes(&self) -> impl Iterator<Item = i32> + '_ {
        self.holes
            .iter()
            .flat_map(|&(start, piece)| start..=piece.end)
    }
}

#[derive(Debug)]
pub(crate) struct IntegerDomainIterator<'a> {
    domain: &'a IntegerDomain,
    current_value: i32,
}

impl IntegerDomainIterator<'_> {
    fn new(domain: &IntegerDomain) -> IntegerDomainIterator<'_> {
        IntegerDomainIterator {
            domain,
            current_value: domain.lower_bound(),
        }
    }
}

impl Iterator for IntegerDomainIterator<'_> {
    type Item = i32;
    fn next(&mut self) -> Option<i32> {
        // We would not expect to iterate through inconsistent domains,
        // although we support trying to do so. Not sure if this is good a idea?
        if self.domain.verify_consistency().is_err() {
            return None;
        }

        // Note that the current value is never a hole. This is guaranteed by 1) having
        // a consistent domain, 2) the iterator starts with the lower bound,
        // and 3) the while loop after this if statement updates the current value
        // to a non-hole value (if there are any left within the bounds).
        let result = if self.current_value <= self.domain.upper_bound() {
            Some(self.current_value)
        } else {
            None
        };

        self.current_value += 1;
        // If the current value is within the bounds, but is not in the domain,
        // jump over the removed pieces to the next non-hole value.
        while self.current_value <= self.domain.upper_bound()
            && let Some(piece) = self.domain.hole_containing(self.current_value)
        {
            self.current_value = piece.end + 1;
        }
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::engine::notifications::DomainEvent;

    #[test]
    fn interval_predicates_over_the_same_interval_share_the_interval() {
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        let y = assignments.grow(0, 10);

        let x_not_in = assignments.not_in_interval_predicate(x, 3, 6);
        let y_not_in = assignments.not_in_interval_predicate(y, 3, 6);
        let x_not_in_other = assignments.not_in_interval_predicate(x, 3, 7);

        assert_eq!(x_not_in.get_domain(), x);
        assert_eq!(x_not_in.get_predicate_type(), PredicateType::NotInInterval);
        assert_eq!(x_not_in.interval_id(), y_not_in.interval_id());
        assert_ne!(x_not_in, y_not_in);
        assert_ne!(x_not_in.interval_id(), x_not_in_other.interval_id());
        assert_eq!(assignments.interval(x_not_in), (3, 6));
        assert_eq!(assignments.interval(x_not_in_other), (3, 7));
    }

    #[test]
    fn negating_an_interval_predicate_flips_its_type() {
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);
        let in_interval = !not_in;

        assert_eq!(in_interval.get_predicate_type(), PredicateType::InInterval);
        assert_eq!(in_interval.get_domain(), x);
        assert_eq!(assignments.interval(in_interval), (3, 6));
        assert_eq!(!in_interval, not_in);
        assert!(not_in.is_mutually_exclusive_with(in_interval));
        assert!(not_in.implies(not_in));
        assert!(!not_in.implies(predicate!(x != 3)));
        assert!(!predicate!(x != 3).implies(not_in));
    }

    #[test]
    fn interval_predicate_over_the_largest_domain_id_keeps_its_domain() {
        let domain = DomainId::new((1 << 29) - 1);
        let not_in = Predicate::new_interval(domain, PredicateType::NotInInterval, 7);

        assert_eq!(not_in.get_domain(), domain);
        assert_eq!((!not_in).get_domain(), domain);
        assert_eq!(not_in.interval_id(), 7);
    }

    #[test]
    fn interval_predicate_is_evaluated_from_the_domain() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);

        assert_eq!(assignments.evaluate_predicate(not_in), None);
        assert_eq!(assignments.evaluate_predicate(!not_in), None);

        // All values of the interval are removed.
        assignments.new_checkpoint();
        for value in 3..=6 {
            let _ = assignments
                .post_predicate(predicate!(x != value), None, &mut notification_engine)
                .expect("non-empty domain");
        }
        assert_eq!(assignments.evaluate_predicate(not_in), Some(true));
        assert_eq!(assignments.evaluate_predicate(!not_in), Some(false));

        // The domain lies within the interval.
        let _ = assignments.synchronise(0, &mut notification_engine);
        assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x >= 4), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignments
            .post_predicate(predicate!(x <= 6), None, &mut notification_engine)
            .expect("non-empty domain");
        assert_eq!(assignments.evaluate_predicate(not_in), Some(false));
        assert_eq!(assignments.evaluate_predicate(!not_in), Some(true));

        // The domain lies below the interval.
        let _ = assignments.synchronise(0, &mut notification_engine);
        assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x <= 2), None, &mut notification_engine)
            .expect("non-empty domain");
        assert_eq!(assignments.evaluate_predicate(not_in), Some(true));
        assert_eq!(assignments.evaluate_predicate(!not_in), Some(false));
    }

    #[test]
    fn posting_not_in_interval_removes_the_remaining_values_of_the_interval() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);

        assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x != 4), None, &mut notification_engine)
            .expect("non-empty domain");

        assignments.new_checkpoint();
        let changed = assignments
            .post_predicate(not_in, None, &mut notification_engine)
            .expect("non-empty domain");
        assert!(changed);
        assert!((3..=6).all(|value| !assignments.is_value_in_domain(x, value)));
        assert!(assignments.is_value_in_domain(x, 2) && assignments.is_value_in_domain(x, 7));
        assert_eq!(assignments.evaluate_predicate(not_in), Some(true));

        // The predicate became true with the last trail entry, at checkpoint 2.
        assert_eq!(
            assignments.get_trail_position(&not_in),
            Some(assignments.num_trail_entries() - 1)
        );
        assert_eq!(assignments.get_checkpoint_for_predicate(&not_in), Some(2));

        // Posting it again does not change anything.
        let changed = assignments
            .post_predicate(not_in, None, &mut notification_engine)
            .expect("non-empty domain");
        assert!(!changed);
    }

    #[test]
    fn posting_not_in_interval_which_covers_the_domain_empties_the_domain() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let x = assignments.grow(3, 6);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 0, 10);

        assert!(
            assignments
                .post_predicate(not_in, None, &mut notification_engine)
                .is_err()
        );
    }

    #[test]
    fn posting_in_interval_tightens_both_bounds() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let in_interval = !assignments.not_in_interval_predicate(x, 3, 6);

        assignments.new_checkpoint();
        let changed = assignments
            .post_predicate(in_interval, None, &mut notification_engine)
            .expect("non-empty domain");
        assert!(changed);
        assert_eq!(assignments.get_lower_bound(x), 3);
        assert_eq!(assignments.get_upper_bound(x), 6);
        assert_eq!(assignments.evaluate_predicate(in_interval), Some(true));
        assert_eq!(
            assignments.get_trail_position(&in_interval),
            Some(assignments.num_trail_entries() - 1)
        );
    }

    #[test]
    fn not_in_interval_becomes_true_when_its_last_value_is_removed() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);

        // The values 3 and 4 are removed as holes, after which the upper-bound removes 5 and 6.
        assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x != 3), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignments
            .post_predicate(predicate!(x != 4), None, &mut notification_engine)
            .expect("non-empty domain");
        let after_holes = assignments.num_trail_entries() - 1;
        assert_eq!(assignments.get_trail_position(&not_in), None);

        assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x <= 8), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignments
            .post_predicate(predicate!(x <= 4), None, &mut notification_engine)
            .expect("non-empty domain");
        let upper_bound_position = assignments.num_trail_entries() - 1;

        assert_eq!(
            assignments.get_trail_position(&not_in),
            Some(upper_bound_position)
        );
        assert_eq!(assignments.get_checkpoint_for_predicate(&not_in), Some(2));
        assert_eq!(
            assignments.evaluate_predicate_at_trail_position(not_in, after_holes),
            None
        );
        assert_eq!(
            assignments.evaluate_predicate_at_trail_position(not_in, upper_bound_position),
            Some(true)
        );
    }

    #[test]
    fn not_in_interval_becomes_true_when_the_lower_bound_passes_the_interval() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);

        assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x >= 5), None, &mut notification_engine)
            .expect("non-empty domain");
        let first_bound = assignments.num_trail_entries() - 1;
        let _ = assignments
            .post_predicate(predicate!(x >= 8), None, &mut notification_engine)
            .expect("non-empty domain");
        let second_bound = assignments.num_trail_entries() - 1;

        assert_eq!(assignments.get_trail_position(&not_in), Some(second_bound));
        assert_eq!(
            assignments.evaluate_predicate_at_trail_position(not_in, first_bound),
            None
        );
        assert_eq!(
            assignments.evaluate_predicate_at_trail_position(!not_in, second_bound),
            Some(false)
        );
    }

    #[test]
    fn in_interval_is_false_at_a_trail_position_if_not_in_interval_is_true() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        notification_engine.grow();
        let not_in = assignments.not_in_interval_predicate(x, 3, 6);

        assignments.new_checkpoint();
        let _ = assignments
            .post_predicate(predicate!(x >= 4), None, &mut notification_engine)
            .expect("non-empty domain");
        let lower_bound_position = assignments.num_trail_entries() - 1;
        let _ = assignments
            .post_predicate(predicate!(x <= 5), None, &mut notification_engine)
            .expect("non-empty domain");
        let upper_bound_position = assignments.num_trail_entries() - 1;

        assert_eq!(
            assignments.evaluate_predicate_at_trail_position(!not_in, lower_bound_position),
            None
        );
        assert_eq!(
            assignments.evaluate_predicate_at_trail_position(!not_in, upper_bound_position),
            Some(true)
        );
        assert_eq!(
            assignments.evaluate_predicate_at_trail_position(not_in, upper_bound_position),
            Some(false)
        );
    }

    #[test]
    fn interval_predicates_are_expanded_into_predicates_over_single_values() {
        let mut assignments = Assignments::default();
        let x = assignments.grow(0, 10);
        let not_in = assignments.not_in_interval_predicate(x, 3, 5);

        assert_eq!(
            assignments.expand_interval_predicate(not_in),
            vec![predicate!(x != 3), predicate!(x != 4), predicate!(x != 5)]
        );
        assert_eq!(
            assignments.expand_interval_predicate(!not_in),
            vec![predicate!(x >= 3), predicate!(x <= 5)]
        );
        assert_eq!(
            assignments.expand_interval_predicate(predicate!(x >= 2)),
            vec![predicate!(x >= 2)]
        );
    }

    #[test]
    fn jump_in_bound_change_lower_and_upper_bound_event_backtrack() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        assignment.new_checkpoint();

        let _ = assignment
            .post_predicate(predicate!(d1 != 1), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d1 != 5), None, &mut notification_engine)
            .expect("non-empty domain");

        let _ = assignment.synchronise(0, &mut notification_engine);

        let events = notification_engine
            .drain_backtrack_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 3);

        assert_contains_events(&events, d1, [DomainEvent::LowerBound]);
        assert_contains_events(&events, d1, [DomainEvent::UpperBound]);
        assert_contains_events(&events, d1, [DomainEvent::Removal]);
    }

    #[test]
    fn jump_in_bound_change_assign_event_backtrack() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        assignment.new_checkpoint();

        let _ = assignment
            .post_predicate(predicate!(d1 != 2), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d1 != 3), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d1 != 4), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d1 != 5), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d1 != 1), None, &mut notification_engine)
            .expect_err("empty domain");

        let _ = assignment.synchronise(0, &mut notification_engine);

        let events = notification_engine
            .drain_backtrack_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 4);

        assert_contains_events(&events, d1, [DomainEvent::LowerBound]);
        assert_contains_events(&events, d1, [DomainEvent::UpperBound]);
        assert_contains_events(&events, d1, [DomainEvent::Removal]);
        assert_contains_events(&events, d1, [DomainEvent::Assign]);
    }

    #[test]
    fn jump_in_bound_change_upper_bound_event_backtrack() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        assignment.new_checkpoint();

        let _ = assignment
            .post_predicate(predicate!(d1 != 3), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d1 != 4), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d1 != 5), None, &mut notification_engine)
            .expect("non-empty domain");

        let _ = assignment.synchronise(0, &mut notification_engine);

        let events = notification_engine
            .drain_backtrack_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 2);

        assert_contains_events(&events, d1, [DomainEvent::UpperBound]);
        assert_contains_events(&events, d1, [DomainEvent::Removal]);
    }

    #[test]
    fn jump_in_bound_change_lower_bound_event_backtrack() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        assignment.new_checkpoint();

        let _ = assignment
            .remove_value_from_domain(d1, 3, None)
            .expect("non-empty domain");
        let _ = assignment
            .remove_value_from_domain(d1, 2, None)
            .expect("non-empty domain");
        let _ = assignment
            .remove_value_from_domain(d1, 1, None)
            .expect("non-empty domain");

        let _ = assignment.synchronise(0, &mut notification_engine);

        let events = notification_engine
            .drain_backtrack_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 2);

        assert_contains_events(&events, d1, [DomainEvent::LowerBound]);
        assert_contains_events(&events, d1, [DomainEvent::Removal]);
    }

    #[test]
    fn lower_bound_change_lower_bound_event() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        let _ = assignment
            .post_predicate(predicate!(d1 >= 2), None, &mut notification_engine)
            .expect("non-empty domain");

        let events = notification_engine
            .drain_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 1);

        assert_contains_events(&events, d1, [DomainEvent::LowerBound]);
    }

    #[test]
    fn upper_bound_change_triggers_upper_bound_event() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        let _ = assignment
            .post_predicate(predicate!(d1 <= 2), None, &mut notification_engine)
            .expect("non-empty domain");

        let events = notification_engine
            .drain_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 1);
        assert_contains_events(&events, d1, [DomainEvent::UpperBound]);
    }

    #[test]
    fn bounds_change_can_also_trigger_assign_event() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignment = Assignments::default();

        let d1 = assignment.grow(1, 5);
        let d2 = assignment.grow(1, 5);
        notification_engine.grow();
        notification_engine.grow();

        let _ = assignment
            .post_predicate(predicate!(d1 >= 5), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d2 <= 1), None, &mut notification_engine)
            .expect("non-empty domain");

        let events = notification_engine
            .drain_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 4, "expected more than 4 events: {events:?}");

        assert_contains_events(&events, d1, [DomainEvent::LowerBound, DomainEvent::Assign]);
        assert_contains_events(&events, d2, [DomainEvent::UpperBound, DomainEvent::Assign]);
    }

    #[test]
    fn making_assignment_triggers_appropriate_events() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignment = Assignments::default();

        let d1 = assignment.grow(1, 5);
        let d2 = assignment.grow(1, 5);
        let d3 = assignment.grow(1, 5);
        notification_engine.grow();
        notification_engine.grow();
        notification_engine.grow();

        let _ = assignment
            .post_predicate(predicate!(d1 == 1), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d2 == 5), None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .post_predicate(predicate!(d3 == 3), None, &mut notification_engine)
            .expect("non-empty domain");

        let events = notification_engine
            .drain_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 7);

        assert_contains_events(&events, d1, [DomainEvent::Assign, DomainEvent::UpperBound]);
        assert_contains_events(&events, d2, [DomainEvent::Assign, DomainEvent::LowerBound]);
        assert_contains_events(
            &events,
            d3,
            [
                DomainEvent::Assign,
                DomainEvent::LowerBound,
                DomainEvent::UpperBound,
            ],
        );
    }

    #[test]
    fn removal_triggers_removal_event() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        let _ = assignment
            .post_predicate(predicate!(d1 != 2), None, &mut notification_engine)
            .expect("non-empty domain");

        let events = notification_engine
            .drain_domain_events()
            .collect::<Vec<_>>();
        assert_eq!(events.len(), 1);
        assert!(events.contains(&(DomainEvent::Removal, d1)));
    }

    #[test]
    fn value_can_be_removed_from_domains() {
        let mut domain = IntegerDomain::new(1, 0, 5, 1, DomainId::new(0));
        let _ = domain.remove_value(1, 1, 2);

        assert!(domain.contains(2));
        assert!(!domain.contains(1));
    }

    #[test]
    fn removing_the_lower_bound_updates_that_lower_bound() {
        let mut domain = IntegerDomain::new(1, 0, 5, 1, DomainId::new(0));
        let _ = domain.remove_value(1, 1, 1);
        let _ = domain.remove_value(2, 1, 2);

        assert_eq!(3, domain.lower_bound());
    }

    #[test]
    fn removing_the_upper_bound_updates_the_upper_bound() {
        let mut domain = IntegerDomain::new(1, 0, 5, 1, DomainId::new(0));
        let _ = domain.remove_value(4, 0, 1);
        let _ = domain.remove_value(5, 0, 2);

        assert_eq!(3, domain.upper_bound());
    }

    #[test]
    fn an_empty_domain_accepts_removal_operations() {
        let mut domain = IntegerDomain::new(1, 0, 5, 1, DomainId::new(0));
        let _ = domain.remove_value(4, 0, 1);
        let _ = domain.remove_value(1, 0, 2);
        let _ = domain.remove_value(1, 0, 3);
    }

    #[test]
    fn setting_lower_bound_rounds_up_to_nearest_value_in_domain() {
        let mut domain = IntegerDomain::new(1, 0, 5, 1, DomainId::new(0));
        let _ = domain.remove_value(2, 1, 2);
        let _ = domain.remove_value(3, 1, 3);
        let _ = domain.set_lower_bound(2, 1, 4);

        assert_eq!(4, domain.lower_bound());
    }

    #[test]
    fn setting_upper_bound_rounds_down_to_nearest_value_in_domain() {
        let mut domain = IntegerDomain::new(1, 0, 5, 1, DomainId::new(0));
        let _ = domain.remove_value(4, 0, 1);
        let _ = domain.set_upper_bound(4, 0, 2);

        assert_eq!(3, domain.upper_bound());
    }

    #[test]
    fn undo_removal_at_bounds_indexes_into_values_domain_correctly() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignment = Assignments::default();
        let d1 = assignment.grow(1, 5);
        notification_engine.grow();

        assignment.new_checkpoint();

        let _ = assignment
            .post_predicate(predicate!(d1 != 5), None, &mut notification_engine)
            .expect("non-empty domain");

        let _ = assignment.synchronise(0, &mut notification_engine);

        assert_eq!(5, assignment.get_upper_bound(d1));
    }

    fn assert_contains_events(
        slice: &[(DomainEvent, DomainId)],
        domain: DomainId,
        required_events: impl IntoIterator<Item = DomainEvent>,
    ) {
        for event in required_events {
            assert!(slice.contains(&(event, domain)));
        }
    }

    fn get_domain1() -> (DomainId, IntegerDomain) {
        let domain_id = DomainId::new(0);
        let mut domain = IntegerDomain::new(0, 0, 100, 1, domain_id);
        let _ = domain.set_lower_bound(1, 0, 1);
        let _ = domain.set_lower_bound(5, 1, 2);
        let _ = domain.set_lower_bound(10, 2, 10);
        let _ = domain.set_lower_bound(20, 5, 50);
        let _ = domain.set_lower_bound(50, 10, 70);

        (domain_id, domain)
    }

    #[test]
    fn lower_bound_trail_position_inbetween_value() {
        let (domain_id, domain) = get_domain1();

        assert_eq!(
            domain
                .get_update_info(&predicate!(domain_id >= 12))
                .unwrap()
                .trail_position,
            50
        );
    }

    #[test]
    fn lower_bound_trail_position_last_bound() {
        let (domain_id, domain) = get_domain1();

        assert_eq!(
            domain
                .get_update_info(&predicate!(domain_id >= 50))
                .unwrap()
                .trail_position,
            70
        );
    }

    #[test]
    fn lower_bound_trail_position_beyond_value() {
        let (domain_id, domain) = get_domain1();

        assert!(
            domain
                .get_update_info(&predicate!(domain_id >= 101))
                .is_none()
        );
    }

    #[test]
    fn lower_bound_trail_position_trivial() {
        let (domain_id, domain) = get_domain1();

        assert_eq!(
            domain
                .get_update_info(&predicate!(domain_id >= -10))
                .unwrap()
                .trail_position,
            0
        );
    }

    #[test]
    fn lower_bound_trail_position_with_removals() {
        let (domain_id, mut domain) = get_domain1();
        let _ = domain.remove_value(50, 11, 75);
        let _ = domain.remove_value(51, 11, 77);
        let _ = domain.remove_value(52, 11, 80);

        assert_eq!(
            domain
                .get_update_info(&predicate!(domain_id >= 52))
                .unwrap()
                .trail_position,
            77
        );
    }

    #[test]
    fn removal_trail_position() {
        let (domain_id, mut domain) = get_domain1();
        let _ = domain.remove_value(50, 11, 75);
        let _ = domain.remove_value(51, 11, 77);
        let _ = domain.remove_value(52, 11, 80);

        assert_eq!(
            domain
                .get_update_info(&predicate!(domain_id != 50))
                .unwrap()
                .trail_position,
            75
        );
    }

    #[test]
    fn removal_trail_position_after_lower_bound() {
        let (domain_id, mut domain) = get_domain1();
        let _ = domain.remove_value(50, 11, 75);
        let _ = domain.remove_value(51, 11, 77);
        let _ = domain.remove_value(52, 11, 80);
        let _ = domain.set_lower_bound(60, 11, 150);

        assert_eq!(
            domain
                .get_update_info(&predicate!(domain_id != 55))
                .unwrap()
                .trail_position,
            150
        );
    }

    #[test]
    fn lower_bound_change_backtrack() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignment = Assignments::default();
        let domain_id1 = assignment.grow(0, 100);
        let domain_id2 = assignment.grow(0, 50);
        notification_engine.grow();
        notification_engine.grow();

        // decision level 1
        assignment.new_checkpoint();
        let _ = assignment
            .post_predicate(predicate!(domain_id1 >= 2), None, &mut notification_engine)
            .expect("");
        let _ = assignment
            .post_predicate(predicate!(domain_id2 >= 25), None, &mut notification_engine)
            .expect("");

        // decision level 2
        assignment.new_checkpoint();
        let _ = assignment
            .post_predicate(predicate!(domain_id1 >= 5), None, &mut notification_engine)
            .expect("");

        // decision level 3
        assignment.new_checkpoint();
        let _ = assignment
            .post_predicate(predicate!(domain_id1 >= 7), None, &mut notification_engine)
            .expect("");

        assert_eq!(assignment.get_lower_bound(domain_id1), 7);

        let _ = assignment.synchronise(1, &mut notification_engine);

        assert_eq!(assignment.get_lower_bound(domain_id1), 2);
    }

    #[test]
    fn lower_bound_inbetween_updates() {
        let (_, domain) = get_domain1();
        assert_eq!(domain.lower_bound_at_trail_position(25), 10);
    }

    #[test]
    fn lower_bound_beyond_trail_position() {
        let (_, domain) = get_domain1();
        assert_eq!(domain.lower_bound_at_trail_position(1000), 50);
    }

    #[test]
    fn lower_bound_at_update() {
        let (_, domain) = get_domain1();
        assert_eq!(domain.lower_bound_at_trail_position(50), 20);
    }

    #[test]
    fn lower_bound_at_trail_position_after_removals() {
        let (_, mut domain) = get_domain1();
        let _ = domain.remove_value(50, 11, 75);
        let _ = domain.remove_value(51, 11, 77);
        let _ = domain.remove_value(52, 11, 80);

        assert_eq!(domain.lower_bound_at_trail_position(77), 52);
    }

    #[test]
    fn lower_bound_at_trail_position_after_removals_and_bound_update() {
        let (_, mut domain) = get_domain1();
        let _ = domain.remove_value(50, 11, 75);
        let _ = domain.remove_value(51, 11, 77);
        let _ = domain.remove_value(52, 11, 80);
        let _ = domain.set_lower_bound(60, 11, 150);

        assert_eq!(domain.lower_bound_at_trail_position(100), 53);
    }

    #[test]
    fn inconsistent_bound_updates() {
        let domain_id = DomainId::new(0);
        let mut domain = IntegerDomain::new(0, 0, 2, 1, domain_id);
        let _ = domain.set_lower_bound(2, 1, 1);
        let _ = domain.set_upper_bound(1, 1, 2);
        assert!(domain.verify_consistency().is_err());
    }

    #[test]
    fn inconsistent_domain_removals() {
        let domain_id = DomainId::new(0);
        let mut domain = IntegerDomain::new(0, 0, 2, 1, domain_id);
        let _ = domain.remove_value(1, 1, 1);
        let _ = domain.remove_value(2, 1, 2);
        let _ = domain.remove_value(0, 1, 3);
        assert!(domain.verify_consistency().is_err());
    }

    #[test]
    fn domain_iterator_simple() {
        let domain_id = DomainId::new(0);
        let domain = IntegerDomain::new(0, 0, 5, 1, domain_id);
        let mut iter = domain.domain_iterator();
        assert_eq!(iter.next(), Some(0));
        assert_eq!(iter.next(), Some(1));
        assert_eq!(iter.next(), Some(2));
        assert_eq!(iter.next(), Some(3));
        assert_eq!(iter.next(), Some(4));
        assert_eq!(iter.next(), Some(5));
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn domain_iterator_skip_holes() {
        let domain_id = DomainId::new(0);
        let mut domain = IntegerDomain::new(0, 0, 5, 1, domain_id);
        let _ = domain.remove_value(1, 0, 5);
        let _ = domain.remove_value(4, 0, 10);

        let mut iter = domain.domain_iterator();
        assert_eq!(iter.next(), Some(0));
        assert_eq!(iter.next(), Some(2));
        assert_eq!(iter.next(), Some(3));
        assert_eq!(iter.next(), Some(5));
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn domain_iterator_removed_bounds() {
        let domain_id = DomainId::new(0);
        let mut domain = IntegerDomain::new(0, 0, 5, 1, domain_id);
        let _ = domain.remove_value(0, 0, 1);
        let _ = domain.remove_value(5, 0, 10);

        let mut iter = domain.domain_iterator();
        assert_eq!(iter.next(), Some(1));
        assert_eq!(iter.next(), Some(2));
        assert_eq!(iter.next(), Some(3));
        assert_eq!(iter.next(), Some(4));
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn domain_iterator_removed_values_present_beyond_bounds() {
        let domain_id = DomainId::new(0);
        let mut domain = IntegerDomain::new(0, 0, 10, 1, domain_id);
        let _ = domain.remove_value(7, 0, 1);
        let _ = domain.remove_value(9, 0, 5);
        let _ = domain.remove_value(2, 0, 10);
        let _ = domain.set_upper_bound(6, 1, 10);

        let mut iter = domain.domain_iterator();
        assert_eq!(iter.next(), Some(0));
        assert_eq!(iter.next(), Some(1));
        assert_eq!(iter.next(), Some(3));
        assert_eq!(iter.next(), Some(4));
        assert_eq!(iter.next(), Some(5));
        assert_eq!(iter.next(), Some(6));
        assert_eq!(iter.next(), None);
    }

    #[test]
    fn various_tests_evaluate_predicate() {
        let mut notification_engine = NotificationEngine::default();
        let mut assignments = Assignments::default();
        // Create the domain {0, 1, 3, 4, 5, 6}
        let domain_id = assignments.grow(0, 10);
        notification_engine.grow();

        let _ =
            assignments.post_predicate(predicate!(domain_id != 7), None, &mut notification_engine);
        let _ =
            assignments.post_predicate(predicate!(domain_id != 9), None, &mut notification_engine);
        let _ =
            assignments.post_predicate(predicate!(domain_id != 2), None, &mut notification_engine);
        let _ =
            assignments.post_predicate(predicate!(domain_id <= 6), None, &mut notification_engine);

        let lb_predicate = |lower_bound: i32| -> Predicate { predicate!(domain_id >= lower_bound) };
        let ub_predicate = |upper_bound: i32| -> Predicate { predicate!(domain_id <= upper_bound) };
        let eq_predicate =
            |equality_constant: i32| -> Predicate { predicate!(domain_id == equality_constant) };
        let neq_predicate =
            |not_equal_constant: i32| -> Predicate { predicate!(domain_id != not_equal_constant) };

        assert!(
            assignments
                .evaluate_predicate(lb_predicate(0))
                .is_some_and(|x| x)
        );
        assert!(assignments.evaluate_predicate(lb_predicate(1)).is_none());
        assert!(assignments.evaluate_predicate(lb_predicate(2)).is_none());
        assert!(assignments.evaluate_predicate(lb_predicate(3)).is_none());
        assert!(assignments.evaluate_predicate(lb_predicate(4)).is_none());
        assert!(assignments.evaluate_predicate(lb_predicate(5)).is_none());
        assert!(assignments.evaluate_predicate(lb_predicate(6)).is_none());
        assert!(
            assignments
                .evaluate_predicate(lb_predicate(7))
                .is_some_and(|x| !x)
        );
        assert!(
            assignments
                .evaluate_predicate(lb_predicate(8))
                .is_some_and(|x| !x)
        );
        assert!(
            assignments
                .evaluate_predicate(lb_predicate(9))
                .is_some_and(|x| !x)
        );
        assert!(
            assignments
                .evaluate_predicate(lb_predicate(10))
                .is_some_and(|x| !x)
        );

        assert!(assignments.evaluate_predicate(ub_predicate(0)).is_none());
        assert!(assignments.evaluate_predicate(ub_predicate(1)).is_none());
        assert!(assignments.evaluate_predicate(ub_predicate(2)).is_none());
        assert!(assignments.evaluate_predicate(ub_predicate(3)).is_none());
        assert!(assignments.evaluate_predicate(ub_predicate(4)).is_none());
        assert!(assignments.evaluate_predicate(ub_predicate(5)).is_none());
        assert!(
            assignments
                .evaluate_predicate(ub_predicate(6))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(ub_predicate(7))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(ub_predicate(8))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(ub_predicate(9))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(ub_predicate(10))
                .is_some_and(|x| x)
        );

        assert!(assignments.evaluate_predicate(neq_predicate(0)).is_none());
        assert!(assignments.evaluate_predicate(neq_predicate(1)).is_none());
        assert!(
            assignments
                .evaluate_predicate(neq_predicate(2))
                .is_some_and(|x| x)
        );
        assert!(assignments.evaluate_predicate(neq_predicate(3)).is_none());
        assert!(assignments.evaluate_predicate(neq_predicate(4)).is_none());
        assert!(assignments.evaluate_predicate(neq_predicate(5)).is_none());
        assert!(assignments.evaluate_predicate(neq_predicate(6)).is_none());
        assert!(
            assignments
                .evaluate_predicate(neq_predicate(7))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(neq_predicate(8))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(neq_predicate(9))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(neq_predicate(10))
                .is_some_and(|x| x)
        );

        assert!(assignments.evaluate_predicate(eq_predicate(0)).is_none());
        assert!(assignments.evaluate_predicate(eq_predicate(1)).is_none());
        assert!(
            assignments
                .evaluate_predicate(eq_predicate(2))
                .is_some_and(|x| !x)
        );
        assert!(assignments.evaluate_predicate(eq_predicate(3)).is_none());
        assert!(assignments.evaluate_predicate(eq_predicate(4)).is_none());
        assert!(assignments.evaluate_predicate(eq_predicate(5)).is_none());
        assert!(assignments.evaluate_predicate(eq_predicate(6)).is_none());
        assert!(
            assignments
                .evaluate_predicate(eq_predicate(7))
                .is_some_and(|x| !x)
        );
        assert!(
            assignments
                .evaluate_predicate(eq_predicate(8))
                .is_some_and(|x| !x)
        );
        assert!(
            assignments
                .evaluate_predicate(eq_predicate(9))
                .is_some_and(|x| !x)
        );
        assert!(
            assignments
                .evaluate_predicate(eq_predicate(10))
                .is_some_and(|x| !x)
        );

        let _ =
            assignments.post_predicate(predicate!(domain_id >= 6), None, &mut notification_engine);

        assert!(
            assignments
                .evaluate_predicate(neq_predicate(6))
                .is_some_and(|x| !x)
        );
        assert!(
            assignments
                .evaluate_predicate(eq_predicate(6))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(lb_predicate(6))
                .is_some_and(|x| x)
        );
        assert!(
            assignments
                .evaluate_predicate(ub_predicate(6))
                .is_some_and(|x| x)
        );
    }

    #[test]
    fn remove_range_is_split_around_existing_hole() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let x = assignment.grow(0, 10);
        notification_engine.grow();

        assignment.new_checkpoint();
        let removed = assignment
            .remove_range_from_domain(x, 4, 6, None, &mut notification_engine)
            .expect("non-empty domain");
        assert!(removed);
        let hole_position = assignment.num_trail_entries() - 1;

        let removed = assignment
            .remove_range_from_domain(x, 2, 8, None, &mut notification_engine)
            .expect("non-empty domain");
        assert!(removed);

        assert_eq!(
            assignment.get_domain_iterator(x).collect::<Vec<_>>(),
            vec![0, 1, 9, 10]
        );
        assert_eq!(assignment.get_pruned_value_count(), 7);

        // The existing hole is kept, and the range is split into the runs [2, 3] and [7, 8].
        let entries = (hole_position..assignment.num_trail_entries())
            .map(|index| {
                let entry = assignment.get_trail_entry(index);
                (entry.predicate, entry.range_end)
            })
            .collect::<Vec<_>>();
        assert_eq!(
            entries,
            vec![
                (predicate!(x != 4), Some(6)),
                (predicate!(x != 2), Some(3)),
                (predicate!(x != 7), Some(8)),
            ]
        );

        // Each removed value is attributed to the entry which removed it.
        assert_eq!(
            assignment.get_trail_position(&predicate!(x != 5)),
            Some(hole_position)
        );
        assert_eq!(
            assignment.get_trail_position(&predicate!(x != 3)),
            Some(hole_position + 1)
        );
        assert_eq!(
            assignment.get_trail_position(&predicate!(x != 7)),
            Some(hole_position + 2)
        );
        assert!(!assignment.is_value_in_domain_at_trail_position(x, 7, hole_position + 2));
        assert!(assignment.is_value_in_domain_at_trail_position(x, 7, hole_position + 1));

        let _ = assignment.synchronise(0, &mut notification_engine);

        assert_eq!(
            assignment.get_domain_iterator(x).collect::<Vec<_>>(),
            (0..=10).collect::<Vec<_>>()
        );
        assert_eq!(assignment.get_pruned_value_count(), 0);
    }

    #[test]
    fn remove_range_at_bounds_jumps_over_adjacent_holes() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let x = assignment.grow(0, 10);
        notification_engine.grow();

        assignment.new_checkpoint();
        let _ = assignment
            .remove_range_from_domain(x, 3, 4, None, &mut notification_engine)
            .expect("non-empty domain");
        let _ = assignment
            .remove_range_from_domain(x, 6, 7, None, &mut notification_engine)
            .expect("non-empty domain");

        let _ = assignment
            .remove_range_from_domain(x, -5, 2, None, &mut notification_engine)
            .expect("non-empty domain");
        assert_eq!(assignment.get_lower_bound(x), 5);

        let _ = assignment
            .remove_range_from_domain(x, 8, 15, None, &mut notification_engine)
            .expect("non-empty domain");
        assert_eq!(assignment.get_upper_bound(x), 5);

        let _ = assignment.synchronise(0, &mut notification_engine);

        assert_eq!(assignment.get_lower_bound(x), 0);
        assert_eq!(assignment.get_upper_bound(x), 10);
        assert_eq!(assignment.get_domain_iterator(x).count(), 11);
        assert_eq!(assignment.get_pruned_value_count(), 0);
    }

    #[test]
    fn remove_range_of_removed_values_does_nothing() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let x = assignment.grow(0, 10);
        notification_engine.grow();

        assignment.new_checkpoint();
        let _ = assignment
            .remove_range_from_domain(x, 4, 6, None, &mut notification_engine)
            .expect("non-empty domain");
        let num_trail_entries = assignment.num_trail_entries();

        let removed = assignment
            .remove_range_from_domain(x, 4, 6, None, &mut notification_engine)
            .expect("non-empty domain");
        assert!(!removed);
        let removed = assignment
            .remove_range_from_domain(x, 11, 20, None, &mut notification_engine)
            .expect("non-empty domain");
        assert!(!removed);

        assert_eq!(assignment.num_trail_entries(), num_trail_entries);
    }

    #[test]
    fn remove_range_emptying_domain_ends_with_single_value_removal() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let x = assignment.grow(0, 10);
        notification_engine.grow();

        assignment.new_checkpoint();
        let _ = assignment
            .remove_range_from_domain(x, 4, 6, None, &mut notification_engine)
            .expect("non-empty domain");
        let num_trail_entries = assignment.num_trail_entries();

        let result = assignment.remove_range_from_domain(x, -5, 20, None, &mut notification_engine);
        assert!(result.is_err());

        let entries = (num_trail_entries..assignment.num_trail_entries())
            .map(|index| {
                let entry = assignment.get_trail_entry(index);
                (entry.predicate, entry.range_end)
            })
            .collect::<Vec<_>>();
        assert_eq!(
            entries,
            vec![
                (predicate!(x != 0), Some(3)),
                (predicate!(x != 7), Some(9)),
                (predicate!(x != 10), None),
            ]
        );
    }

    #[test]
    fn contains_any_in_range_skips_adjacent_holes() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let x = assignment.grow(0, 10);
        notification_engine.grow();

        assignment.new_checkpoint();
        // The pieces [2, 3] and [4, 6] are adjacent, and [8, 8] is separated from them by 7.
        for (start, end) in [(2, 3), (4, 6), (8, 8)] {
            let _ = assignment
                .remove_range_from_domain(x, start, end, None, &mut notification_engine)
                .expect("non-empty domain");
        }

        assert!(!assignment.contains_any_in_range(x, 2, 6));
        assert!(!assignment.contains_any_in_range(x, 4, 5));
        assert!(assignment.contains_any_in_range(x, 2, 7));
        assert!(assignment.contains_any_in_range(x, 7, 8));
        assert!(!assignment.contains_any_in_range(x, 8, 8));
        assert!(assignment.contains_any_in_range(x, -5, 1));
        assert!(!assignment.contains_any_in_range(x, 11, 20));

        assert_eq!(assignment.first_value_in_range(x, 2, 7), Some(7));
        assert_eq!(assignment.first_value_in_range(x, 3, 10), Some(7));
        assert_eq!(assignment.first_value_in_range(x, 8, 10), Some(9));
        assert_eq!(assignment.first_value_in_range(x, -5, 1), Some(0));
        assert_eq!(assignment.first_value_in_range(x, 2, 6), None);
    }

    /// Adjacent pieces removed in any order form one run, which is split again when the removals
    /// are undone; the latest removal of a run determines when an interval predicate over the
    /// whole run became true.
    #[test]
    fn adjacent_removed_pieces_form_runs_which_are_restored_when_backtracking() {
        let mut notification_engine = NotificationEngine::test_default();
        let mut assignment = Assignments::default();
        let x = assignment.grow(0, 30);
        notification_engine.grow();
        let not_in = assignment.not_in_interval_predicate(x, 10, 24);

        // The pieces [10, 14] and [20, 24] are removed first, then [15, 19] merges them.
        for (start, end) in [(10, 14), (20, 24), (15, 19)] {
            assignment.new_checkpoint();
            let _ = assignment
                .remove_range_from_domain(x, start, end, None, &mut notification_engine)
                .expect("non-empty domain");
            assert!(assignment.domains[x].runs_match_pieces());
        }
        let last_removal = assignment.num_trail_entries() - 1;
        assert_eq!(assignment.domains[x].runs.len(), 1);
        assert_eq!(assignment.first_value_in_range(x, 10, 30), Some(25));
        assert_eq!(assignment.first_value_in_range(x, 10, 24), None);
        assert_eq!(assignment.get_trail_position(&not_in), Some(last_removal));

        // Removing the value before the run lets the lower-bound jump over the whole run.
        assignment.new_checkpoint();
        let _ = assignment
            .post_predicate(predicate!(x >= 10), None, &mut notification_engine)
            .expect("non-empty domain");
        assert_eq!(assignment.get_lower_bound(x), 25);

        for checkpoint in (0..4).rev() {
            let _ = assignment.synchronise(checkpoint, &mut notification_engine);
            assert!(assignment.domains[x].runs_match_pieces());
        }
        assert_eq!(assignment.get_lower_bound(x), 0);
        assert!(assignment.domains[x].runs.is_empty());
        assert_eq!(assignment.first_value_in_range(x, 10, 24), Some(10));
    }
}
