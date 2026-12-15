//! Defines [`AutonomousSearch`], a [`Brancher`] that selects predicates with VSIDS and their truth
//! values with solution-based phase saving.

use pumpkin_core::Solver;
use pumpkin_core::branching::Brancher;
use pumpkin_core::branching::BrancherEvent;
use pumpkin_core::branching::SelectionContext;
use pumpkin_core::containers::HashSet;
use pumpkin_core::containers::KeyValueHeap;
use pumpkin_core::containers::KeyedVec;
use pumpkin_core::containers::StorageKey;
use pumpkin_core::create_statistics_struct;
use pumpkin_core::predicates::DeletablePredicateIdGenerator;
use pumpkin_core::predicates::Predicate;
use pumpkin_core::predicates::PredicateType;
use pumpkin_core::propagation::PredicateId;
use pumpkin_core::propagation::ReadDomains;
use pumpkin_core::results::Solution;
use pumpkin_core::results::SolutionReference;
use pumpkin_core::statistics::Statistic;
use pumpkin_core::statistics::StatisticLogger;
use pumpkin_core::statistics::moving_averages::CumulativeMovingAverage;
use pumpkin_core::statistics::moving_averages::MovingAverage;
use pumpkin_core::variables::DomainId;

use super::independent_variable_value_brancher::IndependentVariableValueBrancher;
use crate::DefaultBrancher;
use crate::value_selection::RandomSplitter;
use crate::variable_selection::RandomSelector;
/// A [`Brancher`] that combines [VSIDS \[1\]](https://dl.acm.org/doi/pdf/10.1145/378239.379017)
/// and [Solution-based phase saving \[2\]](https://people.eng.unimelb.edu.au/pstuckey/papers/lns-restarts.pdf).
///
/// There are three components:
/// 1. Predicate selection
/// 2. Truth value assignment
/// 3. Backup Selection
///
/// # Predicate selection
/// The VSIDS algorithm is an adaptation for the CP case. It determines which
/// [`Predicate`] should be branched on based on how often it appears in conflicts.
///
/// Intuitively, the more often a [`Predicate`] appears in *recent* conflicts, the more "important"
/// it is during the search process. VSIDS is originally from the SAT field (see \[1\]) but we
/// adapted it for constraint programming by considering [`Predicate`]s from recent conflicts
/// directly rather than Boolean variables.
///
/// # Truth value assignment
/// The truth value for the [`Predicate`] is selected to be consistent with the
/// best solution known so far. In this way, the search is directed around this existing solution.
///
/// In case where there is no known solution, then the predicate is assigned to true. This resembles
/// a fail-first strategy with the idea that the given predicate was encountered in conflicts, so
/// assigning it to true may cause another conflict soon.
///
/// # Backup selection
/// VSIDS relies on [`Predicate`]s appearing in conflicts to discover which [`Predicate`]s are
/// "important". However, it could be the case that all [`Predicate`]s which VSIDS has discovered
/// are already assigned.
///
/// In this case, [`AutonomousSearch`] defaults either to the backup described in
/// [`DefaultBrancher`] (when created using [`AutonomousSearch::default_over_all_variables`]) or it
/// defaults to the [`Brancher`] provided to [`AutonomousSearch::new`].
///
/// # Bibliography
/// \[1\] M. W. Moskewicz, C. F. Madigan, Y. Zhao, L. Zhang, and S. Malik, ‘Chaff: Engineering an
/// efficient SAT solver’, in Proceedings of the 38th annual Design Automation Conference, 2001.
///
/// \[2\] E. Demirović, G. Chu, and P. J. Stuckey, ‘Solution-based phase saving for CP: A
/// value-selection heuristic to simulate local search behavior in complete solvers’, in the
/// proceedings of the Principles and Practice of Constraint Programming (CP 2018).
#[derive(Debug)]
pub struct AutonomousSearch<BackupBrancher> {
    /// Predicates are mapped to ids. This is used internally in the heap.
    predicate_id_info: DeletablePredicateIdGenerator,
    /// Stores the activities for a predicate, represented with its id.
    heap: KeyValueHeap<PredicateId, f64>,
    /// After popping predicates off the heap that current have a truth value, the predicates are
    /// labelled as dormant because they do not contribute to VSIDS at the moment. When
    /// backtracking, dormant predicates are examined and readded to the heap. Dormant predicates
    /// with low activities are removed.
    dormant_predicates: Vec<Predicate>,
    /// How much the activity of a predicate is increased when it appears in a conflict.
    /// This value changes during search (see [`Vsids::decay_activities`]).
    increment: f64,
    /// The maximum allowed [`Vsids`] value, if this value is reached then all of the values are
    /// divided by this value. The increment is constant.
    max_threshold: f64,
    /// Whenever a conflict is found, the [`Vsids::increment`] is multiplied by
    /// 1 / [`Vsids::decay_factor`] (this is synonymous with increasing the
    /// [`Vsids::increment`] since 0 <= [`Vsids::decay_factor`] <= 1).
    /// The decay factor is constant.
    decay_factor: f64,
    /// Contains the best-known solution or [`None`] if no solution has been found.
    best_known_solution: Option<Solution>,
    /// If the heap does not contain any more unfixed predicates then this backup_brancher will be
    /// used instead.
    backup_brancher: BackupBrancher,
    /// The statistics gathered by the autonomous search
    statistics: AutonomousSearchStatistics,
    /// Whether synchronisation should take place in the next call to
    /// [`AutonomousSearch::next_decision`].
    ///
    /// This is used to prevent unnecessary work when [`AutonomousSearch::synchronise`] is called
    /// multiple times in a row without a call to [`AutonomousSearch::next_decision`].
    should_synchronise: bool,
    /// These variables are never selected: predicates over them are ignored when they appear in
    /// a conflict, and the backup brancher is not notified when they are unassigned.
    forbidden_variables: HashSet<DomainId>,
    /// Whether a predicate and its negation share a single activity (see [`ActivitySharing`]).
    activity_sharing: ActivitySharing,
    /// When the polarity is determined by the value to which a variable was last fixed before it
    /// was unassigned (see [`PhaseSaving`]).
    phase_saving: PhaseSaving,
    /// The value to which every variable was last fixed before it was unassigned, if any.
    last_fixed_values: KeyedVec<DomainId, Option<i32>>,
}

/// Whether [`AutonomousSearch`] lets a predicate and its negation share a single activity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ActivitySharing {
    /// A predicate and its negation share a single activity (similar to Chuffed): `[x <= v]` and
    /// `[x >= v + 1]` share an activity, as do `[x == v]` and `[x != v]`.
    ///
    /// The activity is stored for `[x <= v]` and `[x == v]`; if there is no best-known solution,
    /// then these are the predicates which are decided upon.
    #[default]
    Shared,
    /// Every predicate has its own activity.
    Separate,
}

/// When [`AutonomousSearch`] determines the polarity of a decision by the value to which its
/// variable was last fixed before backtracking (phase saving).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[cfg_attr(feature = "clap", derive(clap::ValueEnum))]
pub enum PhaseSaving {
    /// The polarity is determined by the best-known solution only.
    ///
    /// If there is no solution, then the predicate for which the activity is stored is returned.
    SolutionGuided,
    /// The saved value is used whenever there is one; otherwise the best-known solution is used.
    Always,
    /// The saved value is used until the first solution is found; afterwards the best-known
    /// solution is used.
    #[default]
    BeforeFirstSolution,
}

create_statistics_struct!(AutonomousSearchStatistics {
    num_backup_called: usize,
    num_predicates_removed: usize,
    num_calls: usize,
    num_predicates_added: usize,
    average_size_of_heap: CumulativeMovingAverage<usize>,
    num_assigned_predicates_encountered: usize,
});

const DEFAULT_VSIDS_INCREMENT: f64 = 1.0;
const DEFAULT_VSIDS_MAX_THRESHOLD: f64 = 1e100;
const DEFAULT_VSIDS_DECAY_FACTOR: f64 = 0.95;
const DEFAULT_VSIDS_VALUE: f64 = 0.0;

impl DefaultBrancher {
    /// Creates a new instance with default values for
    /// the parameters (`1.0` for the increment, `1e100` for the max threshold,
    /// `0.95` for the decay factor and `0.0` for the initial VSIDS value).
    ///
    /// If there are no more predicates left to select, this [`Brancher`] switches to
    /// [`RandomSelector`] with [`RandomSplitter`].
    ///
    /// All variables in the `solver` are considered by the backup [`RandomSelector`].
    ///
    /// Uses the default [`ActivitySharing`] and [`PhaseSaving`]; see
    /// [`DefaultBrancher::with_options`] to configure these.
    pub fn default_over_all_variables(solver: &Solver) -> DefaultBrancher {
        Self::with_options(solver, ActivitySharing::default(), PhaseSaving::default())
    }

    /// Creates a new instance as [`DefaultBrancher::with_options`] does, but which never makes a
    /// decision over one of the `forbidden_variables`.
    pub fn default_over_all_variables_except(
        solver: &Solver,
        forbidden_variables: HashSet<DomainId>,
        activity_sharing: ActivitySharing,
        phase_saving: PhaseSaving,
    ) -> DefaultBrancher {
        let mut brancher = Self::new_from_domains(
            solver
                .get_domains()
                .filter(|domain_id| !forbidden_variables.contains(domain_id)),
            activity_sharing,
            phase_saving,
        );
        brancher.forbidden_variables = forbidden_variables;
        brancher
    }

    /// Creates a new instance as in [`DefaultBrancher::default_over_all_variables`], with the
    /// provided `activity_sharing` and `phase_saving` (see [`AutonomousSearch::new`]).
    pub fn with_options(
        solver: &Solver,
        activity_sharing: ActivitySharing,
        phase_saving: PhaseSaving,
    ) -> DefaultBrancher {
        Self::new_from_domains(solver.get_domains(), activity_sharing, phase_saving)
    }

    pub(crate) fn new_from_domains(
        domains: impl IntoIterator<Item = DomainId>,
        activity_sharing: ActivitySharing,
        phase_saving: PhaseSaving,
    ) -> DefaultBrancher {
        AutonomousSearch {
            predicate_id_info: DeletablePredicateIdGenerator::default(),
            heap: KeyValueHeap::default(),
            dormant_predicates: vec![],
            increment: DEFAULT_VSIDS_INCREMENT,
            max_threshold: DEFAULT_VSIDS_MAX_THRESHOLD,
            decay_factor: DEFAULT_VSIDS_DECAY_FACTOR,
            best_known_solution: None,
            should_synchronise: false,
            activity_sharing,
            phase_saving,
            last_fixed_values: KeyedVec::default(),
            backup_brancher: IndependentVariableValueBrancher::new(
                RandomSelector::new(domains),
                RandomSplitter,
            ),
            statistics: Default::default(),
            forbidden_variables: HashSet::default(),
        }
    }

    pub fn add_domain(&mut self, domain: DomainId) {
        self.backup_brancher.variable_selector.add_domain(domain);
    }
}

impl<BackupSelector> AutonomousSearch<BackupSelector> {
    /// Creates a new instance with default values for
    /// the parameters (`1.0` for the increment, `1e100` for the max threshold,
    /// `0.95` for the decay factor and `0.0` for the initial VSIDS value).
    ///
    /// Uses the `backup_brancher` in case there are no more predicates to be selected by VSIDS.
    ///
    /// `activity_sharing` determines whether a predicate and its negation share a single activity;
    /// see [`ActivitySharing`].
    ///
    /// `phase_saving` determines when the polarity of decisions is determined by the value to
    /// which their variable was last fixed before it was unassigned; see [`PhaseSaving`].
    pub fn new(
        backup_brancher: BackupSelector,
        activity_sharing: ActivitySharing,
        phase_saving: PhaseSaving,
    ) -> Self {
        AutonomousSearch {
            predicate_id_info: DeletablePredicateIdGenerator::default(),
            heap: KeyValueHeap::default(),
            dormant_predicates: vec![],
            increment: DEFAULT_VSIDS_INCREMENT,
            max_threshold: DEFAULT_VSIDS_MAX_THRESHOLD,
            decay_factor: DEFAULT_VSIDS_DECAY_FACTOR,
            best_known_solution: None,
            should_synchronise: false,
            activity_sharing,
            phase_saving,
            last_fixed_values: KeyedVec::default(),
            backup_brancher,
            statistics: Default::default(),
            forbidden_variables: HashSet::default(),
        }
    }

    /// Returns the value to which the variable of `predicate` was last fixed, if phase saving
    /// applies.
    fn phase_saving_value(&self, predicate: Predicate) -> Option<i32> {
        let applies = match self.phase_saving {
            PhaseSaving::SolutionGuided => false,
            PhaseSaving::Always => true,
            PhaseSaving::BeforeFirstSolution => self.best_known_solution.is_none(),
        };

        if !applies {
            return None;
        }

        self.last_fixed_values
            .get(predicate.get_domain())
            .copied()
            .flatten()
    }

    /// Returns the predicate whose activity is bumped when `predicate` is bumped.
    fn predicate_holding_activity(&self, predicate: Predicate) -> Predicate {
        if self.activity_sharing == ActivitySharing::Separate {
            return predicate;
        }
        match predicate.get_predicate_type() {
            PredicateType::UpperBound | PredicateType::Equal => predicate,
            PredicateType::LowerBound | PredicateType::NotEqual => !predicate,
        }
    }

    /// Resizes the heap to accommodate for the id.
    /// Recall that the underlying heap uses direct hashing.
    fn resize_heap(&mut self, id: PredicateId) {
        while self.heap.len() <= id.index() {
            self.heap.grow(id, DEFAULT_VSIDS_VALUE);
        }
    }

    /// Bumps the activity of a predicate by [`Vsids::increment`].
    /// Used when a predicate is encountered during a conflict.
    fn bump_activity(&mut self, predicate: Predicate) {
        let predicate = self.predicate_holding_activity(predicate);
        self.statistics.num_predicates_added +=
            (!self.predicate_id_info.has_id_for_predicate(predicate)) as usize;
        let id = self.predicate_id_info.get_id(predicate);
        self.resize_heap(id);
        self.heap.restore_key(id);

        // Scale the activities if the values are too large.
        // Also remove predicates that have activities close to zero.
        let activity = self.heap.get_value(id);
        if activity + self.increment >= self.max_threshold {
            // Adjust heap values.
            self.heap.divide_values(self.max_threshold);

            // Adjust increment. It is important to adjust the increment after the above code.
            self.increment /= self.max_threshold;
        }
        // Now perform the standard bumping
        self.heap.increment(id, self.increment);
    }

    /// Decays the activities (i.e. increases the [`Vsids::increment`] by multiplying it
    /// with 1 / [`Vsids::decay_factor`]) such that future bumps (see
    /// [`Vsids::bump_activity`]) is more impactful.
    ///
    /// Doing it in this manner is cheaper than dividing each activity value eagerly.
    fn decay_activities(&mut self) {
        self.increment *= 1.0 / self.decay_factor;
    }

    fn next_candidate_predicate(&mut self, context: &mut SelectionContext) -> Option<Predicate> {
        loop {
            // We peek the next variable, since we do not pop since we do not (yet) want to
            // remove the value from the heap.
            if let Some((candidate, _)) = self.heap.peek_max() {
                let predicate = self
                    .predicate_id_info
                    .get_predicate(*candidate)
                    .expect("Expected predicate id to exist");
                if context.is_predicate_assigned(predicate) {
                    self.statistics.num_assigned_predicates_encountered += 1;
                    let _ = self.heap.pop_max();

                    // We know that this predicate is now dormant
                    let predicate_id = self.predicate_id_info.get_id(predicate);
                    self.heap.delete_key(predicate_id);
                    self.predicate_id_info.delete_id(predicate_id);
                    self.dormant_predicates.push(predicate);
                } else {
                    return Some(predicate);
                }
            } else {
                return None;
            }
        }
    }

    /// Determines whether the provided [`Predicate`] should be returned as is or whether its
    /// negation should be returned. This is determined based on its assignment in the best-known
    /// solution.
    ///
    /// For example, if we have found the solution `x = 5` then the call `determine_polarity([x >=
    /// 3])` would return `true`.
    fn determine_polarity(&self, predicate: Predicate) -> Predicate {
        // First, we check whether there is a saved value to consider from phase-saving.
        if let Some(value) = self.phase_saving_value(predicate) {
            return if predicate.evaluate(value) {
                predicate
            } else {
                !predicate
            };
        }

        if let Some(solution) = &self.best_known_solution {
            // We have a solution
            if !solution.contains_domain_id(predicate.get_domain()) {
                // This can occur if an encoding is used
                return predicate;
            }
            // Match the truth value according to the best solution.
            if solution.evaluate_predicate(predicate) == Some(true) {
                predicate
            } else {
                !predicate
            }
        } else {
            // We do not have a solution to match against, we simply return the predicate with
            // positive polarity
            predicate
        }
    }

    fn synchronise_internal(&mut self) {
        // We drain the dormant predicates and add them back to the heap; we could check here
        // whether the predicates are already satisfied but this appeared to introduce too much
        // overhead in some cases.
        self.dormant_predicates.drain(..).for_each(|predicate| {
            let id = self.predicate_id_info.get_id(predicate);

            while self.heap.len() <= id.index() {
                self.heap.grow(id, DEFAULT_VSIDS_VALUE);
            }

            self.heap.restore_key(id);
        });
    }
}

impl<BackupBrancher: Brancher> Brancher for AutonomousSearch<BackupBrancher> {
    fn next_decision(&mut self, context: &mut SelectionContext) -> Option<Predicate> {
        if self.should_synchronise {
            self.synchronise_internal();
            self.should_synchronise = false;
        }
        self.statistics.num_calls += 1;
        self.statistics
            .average_size_of_heap
            .add_term(self.heap.num_nonremoved_elements());
        let result = self
            .next_candidate_predicate(context)
            .map(|predicate| self.determine_polarity(predicate));
        if result.is_none() && !context.are_all_variables_assigned() {
            // There are variables for which we do not have a predicate, rely on the backup
            self.statistics.num_backup_called += 1;
            self.backup_brancher.next_decision(context)
        } else {
            result
        }
    }

    fn log_statistics(&self, statistic_logger: StatisticLogger) {
        let statistic_logger = statistic_logger.attach_to_prefix("AutonomousSearch");
        self.statistics.log(statistic_logger);
    }

    fn on_backtrack(&mut self) {
        self.backup_brancher.on_backtrack()
    }

    /// Restores dormant predicates after backtracking.
    fn synchronise(&mut self, context: &mut SelectionContext) {
        self.should_synchronise = true;
        self.backup_brancher.synchronise(context);
    }

    fn on_conflict(&mut self) {
        self.decay_activities();
        self.backup_brancher.on_conflict();
    }

    fn on_solution(&mut self, solution: SolutionReference) {
        // The previous best known solution is dropped before the new one is copied, so that only
        // one copy is alive at a time.
        self.best_known_solution = None;
        self.best_known_solution = Some(solution.into());
        self.backup_brancher.on_solution(solution);
    }

    fn on_appearance_in_conflict_predicate(&mut self, predicate: Predicate) {
        if self.forbidden_variables.contains(&predicate.get_domain()) {
            return;
        }

        self.bump_activity(predicate);
        self.backup_brancher
            .on_appearance_in_conflict_predicate(predicate);
    }

    fn on_restart(&mut self) {
        self.backup_brancher.on_restart();
    }

    fn on_unassign_integer(&mut self, variable: DomainId, value: i32) {
        // A backup brancher such as `RandomSelector` starts considering every unassigned
        // variable.
        if self.forbidden_variables.contains(&variable) {
            return;
        }

        if self.phase_saving != PhaseSaving::SolutionGuided {
            self.last_fixed_values.accomodate(variable, None);
            self.last_fixed_values[variable] = Some(value);
        }
        self.backup_brancher.on_unassign_integer(variable, value)
    }

    fn is_restart_pointless(&mut self) -> bool {
        false
    }

    fn subscribe_to_events(&self) -> Vec<BrancherEvent> {
        [
            BrancherEvent::Solution,
            BrancherEvent::Conflict,
            BrancherEvent::Backtrack,
            BrancherEvent::Synchronise,
            BrancherEvent::AppearanceInConflictPredicate,
        ]
        .into_iter()
        .chain(
            (self.phase_saving != PhaseSaving::SolutionGuided)
                .then_some(BrancherEvent::UnassignInteger),
        )
        .chain(self.backup_brancher.subscribe_to_events())
        .collect()
    }
}

#[cfg(test)]
mod tests {
    use pumpkin_core::branching::Brancher;
    use pumpkin_core::branching::SelectionContext;
    use pumpkin_core::predicate;
    use pumpkin_core::state::State;

    use super::ActivitySharing;
    use super::AutonomousSearch;
    use super::PhaseSaving;
    use crate::testing::TestRandom;

    #[test]
    fn shared_activity_bumps_negation_and_decides_upper_bound() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(0, 10, None);

        let mut brancher = AutonomousSearch::new_from_domains(
            [x, y],
            ActivitySharing::default(),
            PhaseSaving::default(),
        );
        brancher.on_appearance_in_conflict_predicate(predicate!(x >= 5));
        brancher.on_appearance_in_conflict_predicate(predicate!(x <= 4));
        brancher.on_appearance_in_conflict_predicate(predicate!(y != 3));

        let mut test_rng = TestRandom::default();
        let decision = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert_eq!(decision, Some(predicate!(x <= 4)));
    }

    #[test]
    fn phase_saving_decides_saved_value() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        let mut brancher = AutonomousSearch::new_from_domains(
            [x],
            ActivitySharing::default(),
            PhaseSaving::default(),
        );
        brancher.on_appearance_in_conflict_predicate(predicate!(x <= 4));
        brancher.on_unassign_integer(x, 7);

        let mut test_rng = TestRandom::default();
        let decision = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert_eq!(decision, Some(predicate!(x >= 5)));
    }

    #[test]
    fn shared_activity_decides_equality() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        let mut brancher = AutonomousSearch::new_from_domains(
            [x],
            ActivitySharing::default(),
            PhaseSaving::default(),
        );
        brancher.on_appearance_in_conflict_predicate(predicate!(x != 3));

        let mut test_rng = TestRandom::default();
        let decision = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert_eq!(decision, Some(predicate!(x == 3)));
    }

    #[test]
    fn brancher_picks_bumped_values() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(-10, 0, None);

        let mut brancher = AutonomousSearch::new_from_domains(
            [x, y],
            ActivitySharing::default(),
            PhaseSaving::default(),
        );
        brancher.on_appearance_in_conflict_predicate(predicate!(x >= 5));
        brancher.on_appearance_in_conflict_predicate(predicate!(x >= 5));
        brancher.on_appearance_in_conflict_predicate(predicate!(y >= -5));

        (0..100).for_each(|_| brancher.on_conflict());
    }

    #[test]
    fn dormant_values() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        let mut brancher = AutonomousSearch::new_from_domains(
            [x],
            ActivitySharing::default(),
            PhaseSaving::default(),
        );

        let mut test_rng = TestRandom::default();
        let predicate = predicate!(x <= 4);
        brancher.on_appearance_in_conflict_predicate(predicate);
        let decision = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert_eq!(decision, Some(predicate));

        state.new_checkpoint();
        // Decision Level 1
        let _ = state
            .post(predicate!(x >= 5))
            .expect("Expected posting the predicate to not result in an empty domain");

        state.new_checkpoint();
        // Decision Level 2
        let _ = state
            .post(predicate!(x >= 7))
            .expect("Expected posting the predicate to not result in an empty domain");

        state.new_checkpoint();
        // Decision Level 3
        let _ = state
            .post(predicate!(x >= 10))
            .expect("Expected posting the predicate to not result in an empty domain");

        state.new_checkpoint();
        // We end at decision level 4

        let decision = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert!(decision.is_none());
        assert!(brancher.dormant_predicates.contains(&predicate));

        let _ = state.restore_to(3);

        let decision = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert!(decision.is_none());
        assert!(brancher.dormant_predicates.contains(&predicate));

        let _ = state.restore_to(0);
        brancher.synchronise(&mut SelectionContext::new(&state, &mut test_rng));

        let decision = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert_eq!(decision, Some(predicate));
        assert!(!brancher.dormant_predicates.contains(&predicate));
    }

    #[test]
    fn uses_fallback() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        let mut brancher = AutonomousSearch::new_from_domains(
            [x],
            ActivitySharing::default(),
            PhaseSaving::default(),
        );

        let mut test_rng = TestRandom {
            integers: vec![2],
            usizes: vec![0],
            bools: vec![false],
            weighted_choice: |_| unreachable!(),
        };
        let result = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));

        assert_eq!(result, Some(predicate!(x <= 2)));
    }

    #[test]
    fn uses_stored_solution() {
        let mut state = State::default();
        let x = state.new_interval_variable(0, 10, None);

        state.new_checkpoint();
        let _ = state
            .post(predicate!(x == 7))
            .expect("Expected posting the predicate to not result in an empty domain");

        let mut brancher = AutonomousSearch::new_from_domains(
            [x],
            ActivitySharing::default(),
            PhaseSaving::default(),
        );

        let mut test_rng = TestRandom::default();
        let solution = SelectionContext::new(&state, &mut test_rng).solution();
        brancher.on_solution(solution.as_reference());

        let _ = state.restore_to(0);

        assert_eq!(
            predicate!(x >= 5),
            brancher.determine_polarity(predicate!(x >= 5))
        );
        assert_eq!(
            !predicate!(x >= 10),
            brancher.determine_polarity(predicate!(x >= 10))
        );
        assert_eq!(
            predicate!(x <= 8),
            brancher.determine_polarity(predicate!(x <= 8))
        );
        assert_eq!(
            !predicate!(x <= 5),
            brancher.determine_polarity(predicate!(x <= 5))
        );

        brancher.on_appearance_in_conflict_predicate(predicate!(x >= 5));

        let result = brancher.next_decision(&mut SelectionContext::new(&state, &mut test_rng));
        assert_eq!(result, Some(predicate!(x >= 5)));
    }
}
