use std::cmp::max;
use std::ops::Not;

use bitfield_struct::bitfield;
use log::warn;

use super::LearningOptions;
use super::NogoodId;
use super::NogoodInfo;
use crate::basic_types::PredicateId;
use crate::basic_types::PropositionalConjunction;
use crate::containers::HashSet;
use crate::containers::KeyedVec;
use crate::containers::StorageKey;
use crate::create_statistics_struct;
use crate::engine::Assignments;
use crate::engine::Lbd;
use crate::engine::PropagatorConflict;
use crate::engine::notifications::NotificationEngine;
use crate::engine::predicates::predicate::Predicate;
use crate::engine::reason::Reason;
use crate::engine::reason::ReasonStore;
use crate::predicate;
use crate::predicates::PredicateType;
use crate::proof::InferenceCode;
use crate::propagation::EnqueueDecision;
use crate::propagation::EventsToRegister;
use crate::propagation::ExplanationContext;
use crate::propagation::HasAssignments;
use crate::propagation::LazyExplanation;
use crate::propagation::NotificationContext;
use crate::propagation::Priority;
use crate::propagation::PropagationContext;
use crate::propagation::Propagator;
use crate::propagation::PropagatorConstructor;
use crate::propagation::PropagatorConstructorContext;
use crate::propagation::PropagatorSpec;
use crate::propagation::ReadDomains;
use crate::propagation::RuntimeCheckers;
use crate::propagators::nogoods::PropagationBuffer;
use crate::propagators::nogoods::PropagationMode;
use crate::propagators::nogoods::WatcherProcessingStatus;
use crate::propagators::nogoods::arena_allocator::ArenaAllocator;
use crate::propagators::nogoods::arena_allocator::NogoodIndex;
use crate::propagators::nogoods::semantic_minimiser::SemanticMinimiser;
use crate::pumpkin_assert_eq_simple;
use crate::pumpkin_assert_extreme;
use crate::pumpkin_assert_moderate;
use crate::pumpkin_assert_simple;
use crate::state::Conflict;
use crate::state::PropagatorHandle;
use crate::statistics::Statistic;
use crate::statistics::StatisticLogger;
use crate::statistics::moving_averages::CumulativeMovingAverage;
use crate::statistics::moving_averages::MovingAverage;
use crate::variables::DomainId;

/// A propagator which propagates nogoods (i.e. a list of [`Predicate`]s which cannot all be true
/// at the same time).
///
/// The propagation used is based on the provided [`PropagationMode`].
#[derive(Clone, Debug)]
pub struct NogoodPropagator {
    /// The [`PredicateId`]s of the nogoods.
    nogood_predicates: ArenaAllocator,
    /// The information corresponding to each nogood; including activity, and LBD.
    nogood_info: KeyedVec<NogoodIndex, NogoodInfo>,
    /// The inference codes for the nogoods.
    inference_codes: KeyedVec<NogoodIndex, InferenceCode>,
    /// Stores all learned nogoods.
    learned_nogood_ids: LearnedNogoodIds,
    /// Watch lists for the nogood propagator.
    watch_lists: KeyedVec<PredicateId, Vec<Watcher>>,
    /// Keep track of the events which the propagator has been notified of.
    updated_predicate_ids: Vec<PredicateId>,
    /// A helper for calculating the LBD for the nogoods.
    lbd_helper: Lbd,
    /// The parameters which influence the learning of the propagator and aspects such as clause
    /// management
    parameters: LearningOptions,
    /// The nogoods which have been bumped.
    bumped_nogoods: Vec<NogoodId>,
    /// Used to return lazy reasons
    temp_nogood_reason: Vec<Predicate>,
    /// Describes the domain of the nogood which is propagated by extended nogood propagation.
    domain_description: DomainDescription,
    /// The handle of this instance inside the solver.
    ///
    /// Used during nogood cleanup. A nogood can only be removed if it is not propagated in the
    /// current subtree. To test for that, we compare this handle with the propagator ID of a
    /// proapgated literal to see if this propagator propagated a predicate.
    #[allow(unused, reason = "Will be reintroduced with database management")]
    handle: PropagatorHandle<NogoodPropagator>,
    /// What form of propagation is performed (e.g., unit propagation, or extended nogood
    /// propagation).
    ///
    /// This, among other components, influences how watchers are placed.
    propagation_mode: PropagationMode,
    /// The statistics kept by the [`NogoodPropagator`].
    statistics: NogoodPropagatorStatistics,
    /// A [`SemanticMinimiser`] used for preprocessing nogoods when added to the database.
    semantic_minimiser: SemanticMinimiser,
    /// The priority of the nogood propagator.
    priority: Priority,
    propagation_buffer: PropagationBuffer,
}

create_statistics_struct!(NogoodPropagatorStatistics {
    /// Records the number of unit propagations.
    num_unit_propagations: usize,
    extended_propagation_statistics: ExtendedPropagationStatistics
});

create_statistics_struct!(
    ExtendedPropagationStatistics {
        /// Records the number of calls to the extended nogood propagation algorithm.
        num_extended_propagation_calls: usize,
        /// Records the number of variables propagated by extended nogood propagation.
        num_variables_propagated: usize,
        /// Records the number of lower-bounds propagated by extended nogood propagation.
        num_extended_lower_bound_propagations: usize,
        /// Records the number of upper-bounds propagated by extended nogood propagation.
        num_extended_upper_bound_propagations: usize,
        /// Records the number of disequalities propagated by extended nogood propagation.
        num_extended_disequality_propagations: usize,
        /// Records the number of intervals removed by extended nogood propagation by posting an
        /// interval predicate.
        num_extended_interval_predicate_propagations: usize,
        /// The average number of [`Predicate`]s describing the propagated domain when performing
        /// extended nogood propagation.
        average_num_predicates_describing_domain_when_propagating_extended: CumulativeMovingAverage<usize>
    }
);

/// The information necessary to calculate the explanation for a propagation.
#[bitfield(u64)]
struct LazyNogoodExplanation {
    /// The [`NogoodId`] of the nogood which caused the propagation.
    #[bits(32)]
    nogood_id: NogoodId,
    /// Which kind of propagation is explained; this determines how the explanation is generated.
    #[bits(2)]
    kind: ExplanationKind,
    /// The meaning depends on the [`ExplanationKind`]:
    /// - [`ExplanationKind::ExtendedUnitPropagation`]: the lazy explanation expects the propagated
    ///   atomic constraint at the 0-th index. However, this invariant is not maintained when
    ///   performing extended nogood propagation, so this index is used to indicate the
    ///   [`PredicateId`] of the propagating atomic constraint.
    /// - [`ExplanationKind::IntervalRemoval`]: the [`PredicateId`] of a predicate in the nogood
    ///   over the variable from which the interval is removed.
    #[bits(30)]
    unit_propagation_index: u32,
}

/// The kind of propagation explained by a [`LazyNogoodExplanation`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ExplanationKind {
    /// Unit propagation of the predicate at index 0 of the nogood.
    ///
    /// Note that this should be 0, since the lazy code of a unit propagation is the nogood id.
    UnitPropagation = 0,
    /// Extended nogood propagation which propagates a single predicate (see
    /// [`LazyNogoodExplanation::unit_propagation_index`]).
    ExtendedUnitPropagation = 1,
    /// Extended nogood propagation which propagates a bound or removes a value.
    ExtendedPropagation = 2,
    /// Extended nogood propagation which removes an interval of values by falsifying an interval
    /// literal.
    IntervalRemoval = 3,
}

impl ExplanationKind {
    const fn into_bits(self) -> u8 {
        self as u8
    }

    const fn from_bits(value: u8) -> Self {
        match value {
            0 => ExplanationKind::UnitPropagation,
            1 => ExplanationKind::ExtendedUnitPropagation,
            2 => ExplanationKind::ExtendedPropagation,
            _ => ExplanationKind::IntervalRemoval,
        }
    }
}

/// [`PropagatorConstructor`] for constructing a new instance of the [`NogoodPropagator`] with the
/// provided [`LearningOptions`] and `capacity`.
pub(crate) struct NogoodPropagatorConstructor {
    /// How many [`PredicateId`]s to preallocate to the [`ArenaAllocator`].
    capacity: usize,
    parameters: LearningOptions,
    propagation_mode: PropagationMode,
    priority: Priority,
}

impl NogoodPropagatorConstructor {
    pub(crate) fn new(
        capacity: usize,
        parameters: LearningOptions,
        propagation_mode: PropagationMode,
        priority: Priority,
    ) -> Self {
        Self {
            capacity,
            parameters,
            propagation_mode,
            priority,
        }
    }
}

impl PropagatorConstructor for NogoodPropagatorConstructor {
    type PropagatorImpl = NogoodPropagator;

    fn create(self, context: PropagatorConstructorContext) -> PropagatorSpec<Self::PropagatorImpl> {
        let propagator = NogoodPropagator {
            statistics: NogoodPropagatorStatistics::default(),
            handle: PropagatorHandle::new(context.propagator_id),
            parameters: self.parameters,
            nogood_predicates: ArenaAllocator::new(self.capacity),
            nogood_info: Default::default(),
            inference_codes: Default::default(),
            learned_nogood_ids: Default::default(),
            watch_lists: Default::default(),
            updated_predicate_ids: Default::default(),
            lbd_helper: Default::default(),
            bumped_nogoods: Default::default(),
            temp_nogood_reason: Default::default(),
            domain_description: Default::default(),
            propagation_mode: self.propagation_mode,
            semantic_minimiser: Default::default(),
            priority: self.priority,
            propagation_buffer: Default::default(),
        };

        PropagatorSpec {
            registration: EventsToRegister::empty(),
            checkers: RuntimeCheckers::empty(),
            propagator,
        }
    }
}

/// Watcher for a single nogood.
///
/// A watcher is a combination of a nogood ID and a cached predicate. If the nogood has a predicate
/// that is observed to be `false`, it will be made the cached predicate. That way, whenever the
/// watcher is triggered, the propagator may be able to quickly determine if the nogood can be
/// skipped by looking at the cached predicate.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Watcher {
    pub(crate) nogood_id: NogoodId,
    pub(crate) cached_predicate: PredicateId,
}

/// Keeps track of three tiers of nogoods:
/// - "low" LBD nogoods
/// - "mid" LBD nogoods
/// - "high" LBD nogoods
///
/// In general, the lower the LBD the better the nogood.
///
/// See the [`LearningOptions`] for the paramters which determine what tier to assign each nogood
/// to.
#[derive(Default, Debug, Clone)]
struct LearnedNogoodIds {
    low_lbd: Vec<NogoodId>,
    mid_lbd: Vec<NogoodId>,
    high_lbd: Vec<NogoodId>,
}

impl NogoodPropagator {
    /// Returns whether interval predicates are used (see
    /// [`LearningOptions::interval_predicate_min_run_length`]); only then can learned nogoods
    /// contain interval predicates.
    pub(crate) fn uses_interval_predicates(&self) -> bool {
        self.propagation_mode == PropagationMode::ExtendedNogoodPropagation
            && self.parameters.interval_predicate_min_run_length.is_some()
    }

    /// Replace the watcher at `watcher_to_replace` with `i`.
    ///
    /// Note that this method does not remove any watchers but only adds a watcher to
    /// `watcher_to_replace`.
    fn replace_watcher(
        context: &mut PropagationContext<'_>,
        watcher: Watcher,
        nogood_predicates: &mut [PredicateId],
        i: usize,
        watcher_to_replace: usize,
        watch_lists: &mut KeyedVec<PredicateId, Vec<Watcher>>,
    ) {
        // Replace the current watcher with the new predicate watcher.
        nogood_predicates.swap(watcher_to_replace, i);
        // Add this nogood to the watch list of the new watcher.
        Self::add_watcher(
            context,
            nogood_predicates[watcher_to_replace],
            watcher,
            watch_lists,
        );
    }

    /// Removes the provided `watcher` in the watchlist of `predicate_id`.
    ///
    /// Note that this method removes the watcher by iterating through the watchers of
    /// `predicate_id` and finding the one that matches it nogood id. If the index of the watcher
    /// in the watchlist of `predicate_id` is known, then this method should not be used.
    fn remove_watcher(
        context: &mut PropagationContext<'_>,
        watcher: Watcher,
        predicate_id: PredicateId,
        watch_lists: &mut KeyedVec<PredicateId, Vec<Watcher>>,
    ) {
        let index_in_zeroth_watchlist = watch_lists[predicate_id]
            .iter()
            .position(|other_watcher| other_watcher.nogood_id == watcher.nogood_id)
            .expect("Expected to be able to retrieve watcher");
        let _ = watch_lists[predicate_id].swap_remove(index_in_zeroth_watchlist);

        if watch_lists[predicate_id].is_empty() {
            context.unregister_predicate(predicate_id);
        }
    }
}

impl Propagator for NogoodPropagator {
    fn name(&self) -> &str {
        // It is important to keep this name exactly this.
        // In parts of code for debugging, it looks for this particular name.
        "NogoodPropagator"
    }

    fn priority(&self) -> Priority {
        self.priority
    }

    fn notify_predicate_id_satisfied(
        &mut self,
        _: NotificationContext,
        predicate_id: PredicateId,
    ) -> EnqueueDecision {
        self.updated_predicate_ids.push(predicate_id);
        EnqueueDecision::Enqueue
    }

    fn log_statistics(&self, statistic_logger: StatisticLogger) {
        self.statistics
            .num_unit_propagations
            .log(statistic_logger.clone());

        if self.propagation_mode == PropagationMode::ExtendedNogoodPropagation {
            self.statistics
                .extended_propagation_statistics
                .log(statistic_logger);
        }
    }

    #[allow(
        clippy::filter_map_bool_then,
        reason = "Will run into borrow issues otherwise"
    )]
    fn propagate(&mut self, mut context: PropagationContext) -> Result<(), Conflict> {
        pumpkin_assert_moderate!(self.debug_is_properly_watched());
        pumpkin_assert_moderate!(self.debug_is_properly_registered(&context));

        self.propagation_buffer.propagate_buffer(
            &mut context,
            &mut self.statistics,
            &mut self.domain_description,
        )?;

        // First we perform nogood management to ensure that the database does not grow excessively
        // large with "bad" nogoods
        self.clean_up_learned_nogoods_if_needed(&mut context);

        if self.watch_lists.len() <= context.num_predicate_ids() {
            self.watch_lists
                .resize(context.num_predicate_ids() + 1, Vec::default());
        }
        for predicate_id in self.updated_predicate_ids.drain(..) {
            pumpkin_assert_moderate!(
                {
                    let predicate = context.get_predicate(predicate_id);
                    context.evaluate_predicate(predicate) == Some(true)
                },
                "The predicate {} with id {predicate_id:?} should be satisfied but was not",
                context.get_predicate(predicate_id),
            );
            let mut index = 0;
            while index < self.watch_lists[predicate_id].len() {
                let watcher = self.watch_lists[predicate_id][index];
                // We first check whether the cached predicate might already make the nogood
                // satisfied
                if context.is_predicate_id_falsified(watcher.cached_predicate) {
                    index += 1;
                    continue;
                }

                // We retrieve the index of the last-traversed watcher and the nogood itself.
                //
                // We do it in this convoluted way to avoid borrow issues later.
                let (nogood_index, last_traversed_watcher, nogood_predicates) = {
                    let nogood_id = watcher.nogood_id;
                    let nogood_index = self.nogood_predicates.get_nogood_index(&nogood_id);
                    let nogood_range = self
                        .nogood_predicates
                        .calculate_range_of_nogood_including_last_traversed(nogood_id);

                    self.nogood_predicates.nogoods[nogood_range]
                        .split_first_mut()
                        .map(|(last_traversed, nogood)| {
                            (nogood_index, &mut last_traversed.id, nogood)
                        })
                        .expect("Expected nogood to be at least of length two")
                };

                // Place the watched predicate at position 1 for simplicity.
                if nogood_predicates[0] == predicate_id {
                    nogood_predicates.swap(0, 1);
                }

                pumpkin_assert_moderate!(context.is_predicate_id_satisfied(nogood_predicates[1]));

                // Check the other watched predicate is already falsified, in which case
                // no propagation can take place. Recall that the other watched
                // predicate is at position 0 due to previous code.
                if context.is_predicate_id_falsified(nogood_predicates[0]) {
                    self.watch_lists[predicate_id][index].cached_predicate = nogood_predicates[0];
                    index += 1;
                    continue;
                }

                // We start updating the watchers.
                //
                // Look for another nonsatisfied predicate to replace the watched predicate.
                let mut found_new_watch = false;

                // In the case of extended nogood propagation, we need to track more information.
                //
                // If there is a falsified predicate over the same variable as the 0th
                // predicate, then we need to replace it.
                //
                // Similarly, we need to keep the invariant for lazy unit propagation explanations
                // that the propagated predicate is at the 0th position. Hence, if we are looking
                // for a new predicate over a different variable but find an unassinged predicate
                // over the same variable, then we replace it (this Boolean ensures that we only do
                // that once).
                let mut falsified_zeroth = None;

                // The description of the domain of the 0-th predicate, which is filled in by the
                // extended nogood propagation while looking for a new watcher.
                self.domain_description.reset();

                // We start from the index of the last-traversed watcher and circle around after
                // reaching the end of the nogood to ensure that all possible watcher are
                // considered.
                for i in (*last_traversed_watcher as usize..nogood_predicates.len())
                    .chain(2..*last_traversed_watcher as usize)
                {
                    // We process the watcher based on the analysis mode that we are in
                    match self.propagation_mode.process_potential_watcher(
                        &mut context,
                        nogood_predicates,
                        i,
                        &mut self.domain_description,
                    ) {
                        WatcherProcessingStatus::Continue => continue,
                        WatcherProcessingStatus::FoundNewWatch => {
                            // Found another predicate that can be the watcher.
                            found_new_watch = true;

                            Self::replace_watcher(
                                &mut context,
                                watcher,
                                nogood_predicates,
                                i,
                                1,
                                &mut self.watch_lists,
                            );

                            *last_traversed_watcher = i as u32;

                            // No propagation is taking place, go to the next nogood.
                            break;
                        }
                        WatcherProcessingStatus::FalsifiedZeroth if falsified_zeroth.is_some() => {
                            // The 0-th predicate has already been replaced by a falsified
                            // predicate, so the nogood cannot propagate; replacing it again would
                            // leave the watcher of the original 0-th predicate in place (only the
                            // watcher of the last replaced predicate is removed below).
                            continue;
                        }
                        WatcherProcessingStatus::FalsifiedZeroth => {
                            // We have found a predicate which reasons over the same
                            // variable as the 0-th predicate *and* is falsified
                            //
                            // We swap the two predicates and mark that the current
                            // nogood id should be removed from the watchlist of the 0-th
                            // predicate (before swapping)
                            falsified_zeroth = Some(nogood_predicates[0]);

                            Self::replace_watcher(
                                &mut context,
                                watcher,
                                nogood_predicates,
                                i,
                                0,
                                &mut self.watch_lists,
                            );

                            // Note that we do not break, since we still want to find a new
                            // watcher for the other predicate
                        }
                    }
                }

                if found_new_watch {
                    // We remove the current watcher
                    let _ = self.watch_lists[predicate_id].swap_remove(index);

                    if self.watch_lists[predicate_id].is_empty() {
                        context.unregister_predicate(predicate_id);
                    }
                }
                if let Some(to_remove) = falsified_zeroth {
                    // We have replaced `to_remove` with a predicate that has been
                    // falsified; we now remove this nogood from the watchlist of
                    // `to_remove`
                    Self::remove_watcher(&mut context, watcher, to_remove, &mut self.watch_lists);
                }
                if found_new_watch || falsified_zeroth.is_some() {
                    // We have either found a new watcher, or we have found a falsified
                    // predicate; no propagation can take place in either case, so we
                    // continue
                    pumpkin_assert_moderate!(nogood_predicates.iter().skip(2).all(
                        |predicate_id| {
                            !self.watch_lists[predicate_id]
                                .iter()
                                .any(|other_watcher| watcher.nogood_id == other_watcher.nogood_id)
                        }
                    ),);
                    continue;
                }

                // Now we perform the propagation
                match self.propagation_mode {
                    PropagationMode::ExtendedNogoodPropagation => {
                        // The search for a new watcher has visited all predicates except the
                        // watched ones; hence, we only need to add those to the description.
                        self.domain_description
                            .complete_with_watched_predicates(&mut context, nogood_predicates);
                        Self::propagate_domain_description(
                            &mut context,
                            nogood_predicates,
                            &self.inference_codes[nogood_index],
                            &mut self.statistics,
                            Some(watcher.nogood_id),
                            &self.domain_description,
                            self.parameters.interval_predicate_min_run_length,
                        )?;
                    }
                    PropagationMode::UnitPropagation => {
                        self.propagation_mode.perform_propagation(
                            &mut context,
                            nogood_predicates,
                            &self.inference_codes[nogood_index],
                            watcher.nogood_id,
                            &mut self.statistics,
                            &mut self.domain_description,
                            self.parameters.interval_predicate_min_run_length,
                        )?;
                    }
                }

                index += 1;
            }
        }

        pumpkin_assert_moderate!(self.debug_is_properly_watched());

        Ok(())
    }

    fn synchronise(&mut self, _context: NotificationContext<'_>) {
        self.updated_predicate_ids.clear()
    }

    fn propagate_from_scratch(&self, mut context: PropagationContext) -> Result<(), Conflict> {
        // Very inefficient version!

        // The algorithm goes through every nogood explicitly
        // and computes from scratch.
        for nogood_id in self.nogood_predicates.nogoods_ids() {
            self.debug_propagate_nogood_from_scratch(nogood_id, &mut context)?;
        }
        Ok(())
    }

    /// Returns the slice representing a conjunction of predicates that explain the propagation
    /// encoded by the code, which was given to the solver by the propagator at the time of
    /// propagation.
    ///
    /// In case of the noogood propagator, lazy explanations internally also update information
    /// about the LBD and activity of the nogood, which is used when cleaning up nogoods.
    fn lazy_explanation(
        &mut self,
        code: u64,
        mut context: ExplanationContext,
    ) -> LazyExplanation<'_> {
        let reason = LazyNogoodExplanation::from_bits(code);
        let id = reason.nogood_id();
        self.temp_nogood_reason.clear();

        let result = if reason.kind() != ExplanationKind::UnitPropagation {
            // The lazy explanations explains a propagation using extended nogood propagation.
            let nogood = &self.nogood_predicates.get_nogood(id);
            let info_id = self.nogood_predicates.get_nogood_index(&id);

            // We retrieve the predicate which is being explained.
            let predicate_to_be_explained = context.get_predicate_to_be_explained();
            let rhs = predicate_to_be_explained.get_right_hand_side();
            let propagated_domain = predicate_to_be_explained.get_domain();

            if reason.kind() == ExplanationKind::ExtendedUnitPropagation {
                let propagating_predicate_id =
                    PredicateId::create_from_index(reason.unit_propagation_index() as usize);

                self.temp_nogood_reason.extend(
                    self.nogood_predicates
                        .get_nogood(id)
                        .iter()
                        .filter(|&&predicate_id| predicate_id != propagating_predicate_id)
                        .map(|&predicate_id| context.get_predicate(predicate_id)),
                );
            } else if reason.kind() == ExplanationKind::IntervalRemoval {
                // The interval predicate is posted since the predicates over the other variables
                // are true; as for the `NotEqual` case below, the predicates over the variable from
                // which the interval is removed are not part of the explanation.
                let interval_domain = context
                    .get_predicate(PredicateId::create_from_index(
                        reason.unit_propagation_index() as usize,
                    ))
                    .get_domain();

                self.temp_nogood_reason
                    .extend(nogood.iter().filter_map(|predicate_id| {
                        let predicate = context.get_predicate(*predicate_id);

                        (predicate.get_domain() != interval_domain).then_some(predicate)
                    }));
            } else {
                match predicate_to_be_explained.get_predicate_type() {
                    PredicateType::NotInInterval | PredicateType::InInterval => {
                        unreachable!(
                            "interval predicates are only propagated by (extended) unit propagation and interval removals"
                        )
                    }
                    PredicateType::UpperBound => {
                        self.temp_nogood_reason
                            .extend(nogood.iter().filter_map(|predicate_id| {
                                let predicate = context.get_predicate(*predicate_id);

                                (context.evaluate_predicate_at_trail_position(
                                    predicate,
                                    context.get_trail_position(),
                                ) == Some(true)
                                    && (predicate.get_domain() != propagated_domain
                                        || predicate.is_upper_bound_predicate()
                                        || predicate.is_interval_predicate()
                                        || (predicate.is_not_equal_predicate()
                                            && predicate.get_right_hand_side() > rhs)))
                                    .then_some(predicate)
                            }));
                    }
                    PredicateType::LowerBound => {
                        self.temp_nogood_reason
                            .extend(nogood.iter().filter_map(|predicate_id| {
                                let predicate = context.get_predicate(*predicate_id);

                                (context.evaluate_predicate_at_trail_position(
                                    predicate,
                                    context.get_trail_position(),
                                ) == Some(true)
                                    && (predicate.get_domain() != propagated_domain
                                        || predicate.is_lower_bound_predicate()
                                        || predicate.is_interval_predicate()
                                        || (predicate.is_not_equal_predicate()
                                            && predicate.get_right_hand_side() < rhs)))
                                    .then_some(predicate)
                            }));
                    }
                    PredicateType::NotEqual => {
                        self.temp_nogood_reason
                            .extend(nogood.iter().filter_map(|predicate_id| {
                                let predicate = context.get_predicate(*predicate_id);

                                (predicate.get_domain() != propagated_domain).then_some(predicate)
                            }));
                    }
                    PredicateType::Equal => unreachable!(),
                }
            }

            LazyExplanation {
                predicates: &self.temp_nogood_reason,
                inference_code: self.inference_codes[info_id].clone(),
            }
        } else {
            self.temp_nogood_reason.extend(
                self.nogood_predicates.get_nogood(id)[1..]
                    .iter()
                    .map(|predicate_id| context.get_predicate(*predicate_id)),
            );

            let info_id = self.nogood_predicates.get_nogood_index(&id);

            LazyExplanation {
                predicates: self.temp_nogood_reason.as_slice(),
                inference_code: self.inference_codes[info_id].clone(),
            }
        };

        let info_id = self.nogood_predicates.get_nogood_index(&id);

        // Update the LBD and activity of the nogood, if appropriate.
        //
        // Note that low lbd nogoods are kept permanently, so these are not updated.
        if !self.nogood_info[info_id].block_bumps
            && self.nogood_info[info_id].is_learned
            && self.nogood_info[info_id].lbd > self.parameters.lbd_threshold_low
        {
            self.nogood_info[info_id].block_bumps = true;
            self.bumped_nogoods.push(id);
            // Note that we do not need to take into account the propagated predicate (in
            // position zero), since it will share a decision level with one of
            // the other predicates (if it did not then it should have
            // propagated earlier).
            let current_lbd = self
                .lbd_helper
                .compute_lbd(&self.temp_nogood_reason, &context);

            // The nogood keeps track of the best lbd encountered.
            if current_lbd < self.nogood_info[info_id].lbd {
                self.nogood_info[info_id].lbd = current_lbd;
            }

            // Nogood activity update.
            //
            // Rescale the nogood activity if bumping would lead to a (too) large activity
            // value.
            if self.nogood_info[info_id].activity + self.parameters.activity_bump_increment
                > self.parameters.max_activity
            {
                // Rescale the activity of the "mid" and "high" LBD learned nogoods (recall that
                // "low" LBD nogoods do not have their LBD scaled).
                //
                // TODO: we could consider having separate activity bump values for each tier,
                // so that we can do rescaling only within the same tier.
                // This would lead to less rescaling, and anyway we are (probably) only
                // interested in the relative order of nogoods within a
                // tier.
                self.learned_nogood_ids
                    .high_lbd
                    .iter()
                    .chain(self.learned_nogood_ids.mid_lbd.iter())
                    .for_each(|i| {
                        let i = self.nogood_predicates.get_nogood_index(i);
                        self.nogood_info[i].activity /= self.parameters.max_activity;
                    });
                self.parameters.activity_bump_increment /= self.parameters.max_activity;
            }

            // At this point, it is safe to increase the activity value
            self.nogood_info[info_id].activity += self.parameters.activity_bump_increment;
        }

        result
    }
}

/// Functions for adding nogoods
impl NogoodPropagator {
    /// Propagates a nogood using "extended" reasoning.
    ///
    /// If the nogood only contains unassigned predicates over a single variable, then the nogood
    /// can be seen as a domain description of that variable.
    ///
    /// We assume that the nogood has been semantically minimised beforehand.
    ///
    /// For example, let's say that we have the nogood:
    /// `[x >= 6] /\ [x <= 15] /\ [x != 12] /\ ... -> false`
    /// For this nogood to be satisfied, we can see that [x <= 5] \/ [x >= 16] \/ [x == 12].
    /// Based on this reasoning, we can remove the values {6, 7, 8, 9, 10, 11, 13, 14, 15} from the
    /// domain of `x`.
    #[allow(
        clippy::too_many_arguments,
        reason = "shares the state of the extended nogood propagation"
    )]
    pub(crate) fn extended_nogood_propagation(
        context: &mut PropagationContext,
        nogood: &[PredicateId],
        propagated_domain: DomainId,
        inference_code: &InferenceCode,
        statistics: &mut NogoodPropagatorStatistics,
        nogood_id: Option<NogoodId>,
        domain_description: &mut DomainDescription,
        interval_predicate_min_run_length: Option<usize>,
    ) -> Result<(), Conflict> {
        let is_falsified = get_domain_info(context, nogood, propagated_domain, domain_description);

        if is_falsified {
            statistics
                .extended_propagation_statistics
                .num_extended_propagation_calls += 1;
            // The nogood is already falsified
            return Ok(());
        }

        Self::propagate_domain_description(
            context,
            nogood,
            inference_code,
            statistics,
            nogood_id,
            domain_description,
            interval_predicate_min_run_length,
        )
    }

    /// Performs extended nogood propagation based on the provided [`DomainDescription`] of the
    /// unassigned predicates in the nogood; see [`NogoodPropagator::extended_nogood_propagation`].
    ///
    /// It is assumed that no predicate in the nogood is falsified, that all predicates over other
    /// domains than the described one are satisfied, and that the description is complete.
    #[allow(
        clippy::filter_map_bool_then,
        reason = "Otherwise leads to borrow issues."
    )]
    fn propagate_domain_description(
        context: &mut PropagationContext,
        nogood: &[PredicateId],
        inference_code: &InferenceCode,
        statistics: &mut NogoodPropagatorStatistics,
        nogood_id: Option<NogoodId>,
        domain_description: &DomainDescription,
        interval_predicate_min_run_length: Option<usize>,
    ) -> Result<(), Conflict> {
        statistics
            .extended_propagation_statistics
            .num_extended_propagation_calls += 1;

        let propagated_domain = domain_description
            .domain
            .expect("Expected the described domain to be known");
        let lower_bound = domain_description.lower_bound;
        let upper_bound = domain_description.upper_bound;
        let num_describing_domain = domain_description.num_describing_domain;
        let exceptions = &domain_description.exceptions;

        if num_describing_domain == 0 {
            // We could not find another watcher (i.e., all predicats over other variables are
            // satisfied). However, we could not find a predicate in the nogood which is over
            // `propgating_domain` *and* unsatisfied.
            //
            // This means that there is a conflict which should be reported.
            let reason = nogood
                .iter()
                .filter_map(|predicate_id| {
                    (context.is_predicate_id_satisfied(*predicate_id))
                        .then(|| context.get_predicate(*predicate_id))
                })
                .collect::<PropositionalConjunction>();

            return Err(Conflict::Propagator(PropagatorConflict {
                conjunction: reason,
                inference_code: inference_code.clone(),
            }));
        }

        statistics
            .extended_propagation_statistics
            .average_num_predicates_describing_domain_when_propagating_extended
            .add_term(num_describing_domain);

        // We perform the standard unit propagation if possible
        //
        // TODO: Could use a lazy explanation here
        if num_describing_domain == 1 {
            statistics.num_unit_propagations += 1;

            let last_describing_predicate_id = domain_description
                .last_describing_predicate_id
                .expect("Expected a predicate describing the domain");
            let last_describing_predicate = context.get_predicate(last_describing_predicate_id);

            let reason = if let Some(nogood_id) = nogood_id {
                Reason::DynamicLazy(
                    LazyNogoodExplanation::new()
                        .with_nogood_id(nogood_id)
                        .with_kind(ExplanationKind::ExtendedUnitPropagation)
                        .with_unit_propagation_index(last_describing_predicate_id.id)
                        .into(),
                )
            } else {
                (
                    nogood
                        .iter()
                        .filter_map(|predicate_id| {
                            (context.is_predicate_id_satisfied(*predicate_id))
                                .then(|| context.get_predicate(*predicate_id))
                        })
                        .collect::<PropositionalConjunction>(),
                    inference_code,
                )
                    .into()
            };

            return context
                .post(!last_describing_predicate, reason)
                .map_err(|e| e.into());
        }

        // The unassigned interval predicates over the propagated domain are taken into account as
        // follows: `[x in [a, b]]` restricts the bounds of the described values (like the
        // predicates `[x >= a]` and `[x <= b]`), and `[x not in [a, b]]` excludes the values
        // `[a, b]` (like the predicates `[x != v]` for all `v` in `[a, b]`).
        let mut lower_value = lower_bound.map(|predicate| predicate.get_right_hand_side());
        let mut upper_value = upper_bound.map(|predicate| predicate.get_right_hand_side());
        // The values which are excluded by the predicates, as sorted, non-overlapping ranges.
        let mut excluded: Vec<(i32, i32)> =
            exceptions.iter().map(|&value| (value, value)).collect();
        for &value in &domain_description.equal_values {
            lower_value = Some(lower_value.map_or(value, |bound| bound.max(value)));
            upper_value = Some(upper_value.map_or(value, |bound| bound.min(value)));
        }
        for &interval_predicate in &domain_description.interval_predicates {
            let (interval_lower_bound, interval_upper_bound) =
                context.assignments.interval(interval_predicate);
            match interval_predicate.get_predicate_type() {
                PredicateType::InInterval => {
                    lower_value = Some(lower_value.map_or(interval_lower_bound, |value| {
                        value.max(interval_lower_bound)
                    }));
                    upper_value = Some(upper_value.map_or(interval_upper_bound, |value| {
                        value.min(interval_upper_bound)
                    }));
                }
                PredicateType::NotInInterval => {
                    excluded.push((interval_lower_bound, interval_upper_bound));
                }
                _ => unreachable!("{interval_predicate} is not an interval predicate"),
            }
        }
        if !domain_description.interval_predicates.is_empty() {
            // The excluded values outside of the bounds do not influence the described values
            // (e.g., `[x <= 5] /\ [x not in [7, 9]]` describes the same values as `[x <= 5]`), so
            // the excluded ranges are restricted to the bounds.
            excluded = merge_ranges(excluded)
                .into_iter()
                .filter_map(|(range_start, range_end)| {
                    let range_start =
                        lower_value.map_or(range_start, |value| range_start.max(value));
                    let range_end = upper_value.map_or(range_end, |value| range_end.min(value));
                    (range_start <= range_end).then_some((range_start, range_end))
                })
                .collect();
        }

        // Now we propagate our nogood
        //
        // We store the bound of the lower-bound predicate in `lb` e.g., if we have the
        // predicate [x >= 5], then we store 5
        //
        // If there is no such predicate in the nogood then there must be one or more holes, and we
        // store the minimum value of this.
        //
        // If there are no holes either (which can only be the case with interval predicates),
        // then the described values are all values up to the upper-bound.
        let lb = lower_value.unwrap_or_else(|| {
            excluded
                .first()
                .map_or_else(|| upper_value.unwrap() + 1, |&(range_start, _)| range_start)
        });

        // We store the bound of the upper-bound predicate in `ub`; e.g., if we have the
        // predicate [x <= 10], then we store 10
        //
        // If there is no such predicate in the nogood then there must be one or more holes, and we
        // store the maximum value of this.
        //
        // If there are no holes either (which can only be the case with interval predicates),
        // then the described values are all values from the lower-bound.
        let ub = upper_value.unwrap_or_else(|| {
            excluded
                .last()
                .map_or_else(|| lower_value.unwrap() - 1, |&(_, range_end)| range_end)
        });

        // The described values are empty if the interval predicates are inconsistent with the
        // other predicates; then the nogood cannot be violated.
        if lower_value.is_some() && upper_value.is_some() && lb > ub {
            pumpkin_assert_simple!(!domain_description.interval_predicates.is_empty());
            return Ok(());
        }

        // We keep track of whether propagation took place.
        let mut propagated = false;

        // Now we check whether we can do any bound propagation
        if upper_value.is_none() {
            // Without interval predicates, the nogood is semantically minimal (e.g., a single
            // exception lies above the lower-bound); an excluded interval can overlap with the
            // lower-bound (e.g., `[x >= 5] /\ [x not in [3, 5]]`).
            pumpkin_assert_simple!(
                !domain_description.interval_predicates.is_empty()
                    || excluded.len() > 1
                    || (!excluded.is_empty() && lower_value.is_some() && ub > lower_value.unwrap()),
            );
            // First, if there is no upper-bound predicate ([x <= v]), then we can propagate the
            // upper-bound based on the lower-bound predicate and/or the inequality predicates (note
            // that there must be one or more holes due to semantic minimisation and unit
            // propagation taking place previously).
            //
            // For example, if we have the predicates [x >= 5] /\ [x != 10], then we know that it
            // should either hold that [x <= 4] or [x = 10]. In either case, we know that [x <=
            // 10].
            //
            // Thus, we calculate the new maximum value as either the maximum value of the
            // inequality predicates (note that it can never be the case that there is an inequality
            // predicate with a value lower than the lower-bound predicate due to semantic
            // minimisation).

            if ub < context.upper_bound(&propagated_domain) {
                propagated = true;

                // The reason consists of:
                // 1) All predicates which reason over a different domain than the propagated
                //    predicate (which are all guaranteed to be satisfied)
                // 2) All predicates which reason over the same domain as the propagated predicate,
                //    but are *not* disequality predicates with a right-hand side larger than the
                //    max exception
                //
                //    For example, if we have the nogood [x >= 5] /\ [x != 10] /\ [x != 7] /\ [x !=
                // 15],    where the first two predicates are unassigned but the
                // last two are    satisfied; then the fact that [x != 7] is true,
                // does not matter for    the propagation of [x <= 10] to hold, but
                // [x != 15] is required in the    explanation
                statistics
                    .extended_propagation_statistics
                    .num_extended_upper_bound_propagations += 1;
                let reason = if let Some(nogood_id) = nogood_id {
                    Reason::DynamicLazy(
                        LazyNogoodExplanation::new()
                            .with_nogood_id(nogood_id)
                            .with_kind(ExplanationKind::ExtendedPropagation)
                            .into(),
                    )
                } else {
                    (
                        nogood
                            .iter()
                            .filter_map(|predicate_id| {
                                let predicate = context.get_predicate(*predicate_id);

                                (context.is_predicate_id_satisfied(*predicate_id)
                                    && (predicate.get_domain() != propagated_domain
                                        || predicate.is_upper_bound_predicate()
                                        || predicate.is_interval_predicate()
                                        || (predicate.is_not_equal_predicate()
                                            && predicate.get_right_hand_side() > ub)))
                                    .then_some(predicate)
                            })
                            .collect::<PropositionalConjunction>(),
                        inference_code,
                    )
                        .into()
                };

                let result = context.post(predicate!(propagated_domain <= ub), reason);

                if result.is_err() {
                    statistics
                        .extended_propagation_statistics
                        .num_variables_propagated += 1;
                }
                result?
            }
        }

        if lower_value.is_none() {
            // First, if there is no lower-bound predicate ([x >= v]), then we can propagate the
            // lower-bound based on the upper-bound predicate and/or the inequality predicates (note
            // that there must be one or more holes due to semantic minimisation and unit
            // propagation taking place previously).
            //
            // For example, if we have the predicates [x <= 15] /\ [x != 10], then we know that it
            // should either hold that [x >= 16] or [x = 10]. In either case, we know that [x >= 10]
            //
            // Thus, we calculate the new minimum value as the minimum value of the
            // inequality predicates (note that it can never be the case that there is an inequality
            // predicate with a value higher than the upper-bound predicate due to
            // semantic minimisation).
            if lb > context.lower_bound(&propagated_domain) {
                propagated = true;

                // The reason consists of:
                // 1) All predicates which reason over a different domain than the propagated
                //    predicate (which are all guaranteed to be satisfied)
                // 2) All predicates which reason over the same domain as the propagated predicate,
                //    but are *not* disequality predicates with a right-hand side smaller than the
                //    min exception
                //
                //    For example, if we have the nogood [x <= 15] /\ [x != 7] /\ [x != 10] /\ [x !=
                //    5], where the first two predicates are unassigned but the
                //    last two are satisfied; then the fact that [x != 10] is true,
                //    does not matter for the propagation of [x >= 7] to hold, but
                //    [x != 5] is required in the explanation
                statistics
                    .extended_propagation_statistics
                    .num_extended_lower_bound_propagations += 1;
                let reason = if let Some(nogood_id) = nogood_id {
                    Reason::DynamicLazy(
                        LazyNogoodExplanation::new()
                            .with_nogood_id(nogood_id)
                            .with_kind(ExplanationKind::ExtendedPropagation)
                            .into(),
                    )
                } else {
                    (
                        nogood
                            .iter()
                            .filter_map(|predicate_id| {
                                let predicate = context.get_predicate(*predicate_id);

                                (context.is_predicate_id_satisfied(*predicate_id)
                                    && (predicate.get_domain() != propagated_domain
                                        || predicate.is_lower_bound_predicate()
                                        || predicate.is_interval_predicate()
                                        || (predicate.is_not_equal_predicate()
                                            && predicate.get_right_hand_side() < lb)))
                                    .then_some(predicate)
                            })
                            .collect::<PropositionalConjunction>(),
                        inference_code,
                    )
                        .into()
                };

                let result = context.post(predicate!(propagated_domain >= lb), reason);

                if result.is_err() {
                    statistics
                        .extended_propagation_statistics
                        .num_variables_propagated += 1;
                }
                result?
            }
        }

        // Now we still need to create the holes in the domain which are infeasible.
        //
        // Let's look at some scenarios:
        //
        // We have all three types of predicates; for example, [x >= 5] /\ [x <= 15] /\ [x !=
        // 10]. In this case we should remove all values between [5, 15] with the exception of 10.
        //
        // We have two types of predicates; for example, [x >= 5] /\ [x != 10]. In this case, we
        // have previously propagated [x <= 10] and we need to remove the range [5, 9].
        // Another example is the case where [x >= 5] /\ [x <= 15]. In this case, we have not
        // previously propagated anything and we need to remove the range [5, 15].
        //
        // We only have one type of predicate (necessarily inequalities due to semantic
        // minimisation); for example, [x != 10] /\ [x != 12]. In this case, we have previous
        // propagated [x >= 10] and [x <= 12] and we need to remove 11 from the domain.
        //
        //
        // In all of these scenarios, we need to determine the range over which to iterate by
        // looking at the values which should be removed after updating the bounds (where the new
        // bounds are stored in `min_range` and `max_range`).
        //
        // We do this by traversing the following range:
        // - If the lower-bound was propagated, then we use the new value as the lower-bound of our
        //   range.
        //
        //   If it was not (i.e. because [x <= v] is in the nogood), then we use either the
        //   right-hand side of the lower-bound predicate or the lower-bound of the variable as the
        //   lower-bound of the range to start iterating over.
        // - If the upper-bound was propagated, then we use the new value as the upper-bound of our
        //   range.
        //
        //   If it was not (i.e. because [x >= v] is in the nogood), then we use either the
        //   right-hand side of the upper-bound predicate or the upper-bound of the variable as the
        //   upper-bound of the range to start iterating over.
        //
        //
        // Hence, we remove the values in the range that we have created, while *not* removing the
        // values for which there is an inequality predicate (the exceptions). Every gap between
        // two consecutive exceptions is removed as a single range; the values in a gap which are
        // not in the domain anymore are skipped.
        //
        // Interval predicates are only posted for nogoods which are stored (such that the
        // explanation can be lazy) and outside of the root (where they would not shorten any
        // learned nogood).
        //
        // The gaps of interval predicates should only contain values for which all predicates over
        // `propagated_domain` in the nogood hold (see below); this is not determined for
        // (satisfied) interval predicates over `propagated_domain`, in which case the gaps are
        // removed without posting interval predicates.
        let interval_predicate_min_run_length = interval_predicate_min_run_length.filter(|_| {
            nogood_id.is_some()
                && context.get_checkpoint() > 0
                && !nogood.iter().any(|predicate_id| {
                    let predicate = context.get_predicate(*predicate_id);
                    predicate.get_domain() == propagated_domain && predicate.is_interval_predicate()
                })
        });

        // When interval predicates are posted, the gaps are determined by the nogood rather than
        // the current domain, such that the same gap always leads to the same interval predicate.
        //
        // The explanation of an interval predicate consists of the predicates over the other
        // domains, so a gap should only contain values for which *all* predicates over
        // `propagated_domain` in the nogood hold, including those which are already satisfied
        // (which are not part of the description). The values which are excluded by this are
        // not in the domain, so they would not be removed anyway.
        let all_exceptions: Vec<(i32, i32)>;
        let (excluded, lb, ub) = if interval_predicate_min_run_length.is_some() {
            let (mut gaps_lower_bound, mut gaps_upper_bound) = (lb, ub);
            let mut nogood_exceptions = Vec::new();
            for predicate_id in nogood {
                let predicate = context.get_predicate(*predicate_id);
                if predicate.get_domain() != propagated_domain {
                    continue;
                }
                let rhs = predicate.get_right_hand_side();
                match predicate.get_predicate_type() {
                    PredicateType::NotInInterval | PredicateType::InInterval => {
                        unreachable!(
                            "interval predicates are not used if there are interval predicates over the domain"
                        )
                    }
                    PredicateType::LowerBound => gaps_lower_bound = gaps_lower_bound.max(rhs),
                    PredicateType::UpperBound => gaps_upper_bound = gaps_upper_bound.min(rhs),
                    PredicateType::NotEqual => nogood_exceptions.push(rhs),
                    PredicateType::Equal => {
                        gaps_lower_bound = gaps_lower_bound.max(rhs);
                        gaps_upper_bound = gaps_upper_bound.min(rhs);
                    }
                }
            }
            nogood_exceptions.sort_unstable();
            nogood_exceptions.dedup();
            all_exceptions = nogood_exceptions
                .into_iter()
                .map(|value| (value, value))
                .collect();
            (&all_exceptions[..], gaps_lower_bound, gaps_upper_bound)
        } else {
            (&excluded[..], lb, ub)
        };

        for gap in gaps_between_excluded_ranges(excluded, lb, ub) {
            propagated |= Self::remove_gap(
                context,
                nogood,
                propagated_domain,
                gap,
                domain_description.last_describing_predicate_id,
                inference_code,
                statistics,
                nogood_id,
                interval_predicate_min_run_length,
            )?;
        }

        if propagated {
            statistics
                .extended_propagation_statistics
                .num_variables_propagated += 1;
        }

        Ok(())
    }

    /// Removes the values in `gap` (except for those which are already not in the domain) from
    /// `propagated_domain` as part of extended nogood propagation; returns whether any value was
    /// removed.
    ///
    /// If `interval_predicate_min_run_length` is provided and enough values are removed, then the
    /// gap is removed by posting the interval predicate `[propagated_domain not in gap]` (see
    /// [`LearningOptions::interval_predicate_min_run_length`]). Otherwise the gap is removed as a
    /// single range.
    #[allow(
        clippy::too_many_arguments,
        reason = "shares the state of the extended nogood propagation"
    )]
    fn remove_gap(
        context: &mut PropagationContext,
        nogood: &[PredicateId],
        propagated_domain: DomainId,
        (gap_start, gap_end): (i32, i32),
        last_describing_predicate_id: Option<PredicateId>,
        inference_code: &InferenceCode,
        statistics: &mut NogoodPropagatorStatistics,
        nogood_id: Option<NogoodId>,
        interval_predicate_min_run_length: Option<usize>,
    ) -> Result<bool, Conflict> {
        if let Some(nogood_id) = nogood_id
            && let Some(min_run_length) = interval_predicate_min_run_length
        {
            let num_values_to_remove = (gap_start..=gap_end)
                .filter(|&value| context.contains(&propagated_domain, value))
                .count();
            if num_values_to_remove == 0 {
                return Ok(false);
            }

            if num_values_to_remove >= min_run_length.max(2) {
                statistics
                    .extended_propagation_statistics
                    .num_extended_interval_predicate_propagations += 1;

                let describing_predicate_id = last_describing_predicate_id
                    .expect("Expected a predicate describing the domain");
                let not_in_gap =
                    context.not_in_interval_predicate(propagated_domain, gap_start, gap_end);
                let reason = Reason::DynamicLazy(
                    LazyNogoodExplanation::new()
                        .with_nogood_id(nogood_id)
                        .with_kind(ExplanationKind::IntervalRemoval)
                        .with_unit_propagation_index(describing_predicate_id.id)
                        .into(),
                );

                let result = context.post(not_in_gap, reason);
                if result.is_err() {
                    statistics
                        .extended_propagation_statistics
                        .num_variables_propagated += 1;
                }
                result?;

                return Ok(true);
            }
        }

        // The reason consists of all predicates which reason over a different domain than the
        // propagated predicate (which are all guaranteed to be satisfied)
        let reason = if let Some(nogood_id) = nogood_id {
            Reason::DynamicLazy(
                LazyNogoodExplanation::new()
                    .with_nogood_id(nogood_id)
                    .with_kind(ExplanationKind::ExtendedPropagation)
                    .into(),
            )
        } else {
            (
                nogood
                    .iter()
                    .filter_map(|predicate_id| {
                        let predicate = context.get_predicate(*predicate_id);

                        (predicate.get_domain() != propagated_domain).then_some(predicate)
                    })
                    .collect::<PropositionalConjunction>(),
                inference_code,
            )
                .into()
        };

        let num_trail_entries_before = context.trail_position();
        let result = context.remove_range(&propagated_domain, gap_start, gap_end, reason);
        if result.is_err() {
            statistics
                .extended_propagation_statistics
                .num_variables_propagated += 1;
        }
        result?;

        if context.trail_position() > num_trail_entries_before {
            statistics
                .extended_propagation_statistics
                .num_extended_disequality_propagations += 1;
            return Ok(true);
        }

        Ok(false)
    }

    /// Adds a nogood which has been learned during search.
    ///
    /// The first predicate should be asserting and the second predicate should contain the
    /// predicate with the next highest decision level.
    pub(crate) fn add_asserting_nogood(
        &mut self,
        nogood: Vec<Predicate>,
        inference_code: InferenceCode,
        context: &mut PropagationContext,
    ) {
        // The watchers assume that the predicates in a nogood are distinct.
        pumpkin_assert_moderate!(
            nogood.iter().enumerate().all(|(index, predicate)| {
                !predicate.is_interval_predicate() || !nogood[..index].contains(predicate)
            }),
            "Expected the interval predicates in the learned nogood {nogood:?} to be distinct"
        );

        if self
            .propagation_mode
            .can_be_added_as_permanent(context, &nogood)
        {
            self.add_permanent_nogood(nogood, inference_code, context);

            self.propagation_buffer
                .propagate_buffer(context, &mut self.statistics, &mut self.domain_description)
                .expect("Adding asserting nogood should not lead to conflict");

            return;
        }

        let lbd = self
            .propagation_mode
            .calculate_lbd(context, &nogood, &mut self.lbd_helper);

        let nogood = nogood
            .iter()
            .map(|predicate| context.get_id(*predicate))
            .collect::<Vec<_>>();

        // Add the nogood to the database.
        //
        // Currently we always allocate a fresh ID
        let nogood_id = self.nogood_predicates.insert(nogood);
        let _ = self
            .nogood_info
            .push(NogoodInfo::new_learned_nogood_info(lbd));
        let _ = self.inference_codes.push(inference_code);

        let watcher = Watcher {
            nogood_id,
            cached_predicate: self.nogood_predicates.get_nogood(nogood_id)[0],
        };

        // Now we add two watchers to the first two predicates in the nogood; we are
        // guaranteed that these are different predicates
        NogoodPropagator::add_watcher(
            context,
            self.nogood_predicates.get_nogood(nogood_id)[0],
            watcher,
            &mut self.watch_lists,
        );
        NogoodPropagator::add_watcher(
            context,
            self.nogood_predicates.get_nogood(nogood_id)[1],
            watcher,
            &mut self.watch_lists,
        );

        let inference_code =
            &self.inference_codes[self.nogood_predicates.get_nogood_index(&nogood_id)];

        self.propagation_mode
            .perform_propagation(
                context,
                self.nogood_predicates.get_nogood(nogood_id),
                inference_code,
                nogood_id,
                &mut self.statistics,
                &mut self.domain_description,
                self.parameters.interval_predicate_min_run_length,
            )
            .expect("Asserting nogood cannot fail");

        // We then assign the nogood to the correct tier based on its LBD
        if lbd >= self.parameters.lbd_threshold_high {
            self.learned_nogood_ids.high_lbd.push(nogood_id);
        } else if lbd <= self.parameters.lbd_threshold_low {
            self.learned_nogood_ids.low_lbd.push(nogood_id);
        } else {
            self.learned_nogood_ids.mid_lbd.push(nogood_id);
        }
    }

    /// Adds a nogood to the propagator as a permanent nogood and sets the internal state to be
    /// infeasible if the nogood led to a conflict.
    pub(crate) fn add_nogood(
        &mut self,
        nogood: Vec<Predicate>,
        inference_code: InferenceCode,
        context: &mut PropagationContext,
    ) {
        self.add_permanent_nogood(nogood, inference_code, context)
    }

    /// Adds a nogood which cannot be deleted by clause management.
    fn add_permanent_nogood(
        &mut self,
        mut nogood: Vec<Predicate>,
        inference_code: InferenceCode,
        context: &mut PropagationContext,
    ) {
        pumpkin_assert_simple!(
            context.get_checkpoint() == 0,
            "Only allowed to add nogoods permanently at the root for now."
        );

        // If the nogood is empty then it is automatically satisfied (though it is unusual!)
        if nogood.is_empty() {
            warn!("Adding empty nogood, unusual!");
            return;
        }

        // After preprocessing the nogood may propagate. If that happens, there is no reason for
        // the propagation which breaks the proof logging. Therefore, we keep the original nogood
        // here so we can construct a reason for the propagation later.
        let mut input_nogood = nogood.clone();

        // Then we pre-process the nogood such that (among others) it does not contain duplicates
        Self::preprocess_nogood(&mut nogood, context, &mut self.semantic_minimiser);

        // Unit nogoods are added as root assignments rather than as nogoods.
        if nogood.len() == 1 {
            // Get the reason for the propagation. Note that preprocessing removes literals from
            // `nogood` that are still present in `input_nogood`, so this does not necessarily
            // result in an empty reason.
            input_nogood = input_nogood
                .iter()
                .filter_map(|&p| {
                    // There is a special case we need to consider;
                    //
                    // Imagine we have the following input_nogood: [x = 1] /\ [y != 3] -> false
                    // Now we preprocess this to the nogood: [x <= 1] -> false (since [x >= 1] is
                    // a root-level bound)
                    //
                    // The reason for [x >= 2] should then be [x >= 1] /\ [y != 3] -> false
                    //
                    // Thus we check the following criteria before removal:
                    // 1. The current predicate and the propagating predicate are not the same
                    // 2. The current predicate is an equality predicate
                    // 3. The propagating predicate is either a lower-bound or and upper-bound
                    //    predicate
                    // 4. The right-hand side of the current predicate and the propagating predicate
                    //    are the same
                    // If all of these conditions hold then we need to replace the current
                    // predicate with:
                    // - If the propagating predicate is a lower-bound predicate then it is
                    // replaced with an upper-bound predicate
                    // - If the propagating predicate is an upper-bound predicate then it is
                    // replaced with a lower-bound predicate
                    if p != nogood[0] && nogood[0].implies(p) {
                        // `p` carries no information beyond what `nogood[0]` already asserts,
                        // e.g. a `!=` predicate that got absorbed into a tightened bound during
                        // semantic minimisation (`[x != 1]` becoming `[x >= 2]` when `1` was the
                        // lower bound). Since `nogood[0]` alone implies `p`, `p` is not needed as
                        // part of the reason.
                        None
                    } else if p != nogood[0]
                        && p.is_equality_predicate()
                        && p.get_domain() == nogood[0].get_domain()
                        && (nogood[0].is_lower_bound_predicate()
                            || nogood[0].is_upper_bound_predicate())
                        && p.get_right_hand_side() == nogood[0].get_right_hand_side()
                    {
                        let rhs = p.get_right_hand_side();
                        if nogood[0].is_lower_bound_predicate() {
                            Some(predicate!(p.get_domain() <= rhs))
                        } else if nogood[0].is_upper_bound_predicate() {
                            Some(predicate!(p.get_domain() >= rhs))
                        } else {
                            unreachable!()
                        }
                    } else {
                        // Otherwise, we just check whether they are not the same, if they are not
                        // then keep the predicate
                        (p != nogood[0]).then_some(p)
                    }
                })
                .collect::<Vec<_>>();

            pumpkin_assert_extreme!(
                nogood[0] == Predicate::trivially_false()
                    || input_nogood
                        .iter()
                        .all(|predicate| context.assignments.is_predicate_satisfied(*predicate)),
                "Expected every element in {input_nogood:?} to be satisfied when propagating {:?} with preprocessed nogood {nogood:?}",
                !nogood[0]
            );

            self.propagation_buffer.buffer_unit_propagation(
                (
                    PropositionalConjunction::from(input_nogood),
                    &inference_code,
                )
                    .into(),
                !nogood[0],
            );
        }
        // Standard case, nogood is of size at least two.
        //
        // The preprocessing ensures that all predicates are unassigned.
        else {
            // When checking propagations, the stored nogood is used to construct reasons which are
            // checked against the input nogood. Hence, the predicates of the input nogood which
            // are true at the root (and thus removed by the preprocessing) are added to the
            // preprocessed nogood. Since these predicates are true, they are ignored by the
            // propagation, which therefore sees the same (semantically minimal) nogood as without
            // checking propagations; extended nogood propagation relies on this.
            //
            // The semantic minimiser can also weaken an equality predicate based on the initial
            // domain (e.g., `[y == 1]` becomes `[y >= 1]` if the initial domain of `y` is
            // `{0, 1}`); the half of such an equality which is true at the root (`[y <= 1]`) is
            // added as well.
            #[cfg(feature = "check-propagations")]
            {
                for index in 0..input_nogood.len() {
                    let predicate = input_nogood[index];
                    if predicate.is_equality_predicate() {
                        let domain = predicate.get_domain();
                        let value = predicate.get_right_hand_side();
                        input_nogood.push(predicate!(domain >= value));
                        input_nogood.push(predicate!(domain <= value));
                    }
                }
                input_nogood
                    .retain(|&predicate| context.evaluate_predicate(predicate) == Some(true));
                input_nogood.extend_from_slice(&nogood);
            }

            self.propagation_mode.add_permanent_nogood_non_unit(
                nogood,
                &input_nogood,
                inference_code,
                context,
                &mut self.nogood_predicates,
                &mut self.nogood_info,
                &mut self.inference_codes,
                &mut self.watch_lists,
                &self.statistics,
                &mut self.propagation_buffer,
            )
        }
    }
}

/// Describes the unassigned predicates of a nogood which reason over a single domain; this is the
/// information required by extended nogood propagation.
#[derive(Clone, Debug, Default)]
pub(crate) struct DomainDescription {
    /// The described domain; `None` if no description has been started.
    domain: Option<DomainId>,
    /// The unassigned lower-bound predicate, if present.
    lower_bound: Option<Predicate>,
    /// The unassigned upper-bound predicate, if present.
    upper_bound: Option<Predicate>,
    /// The values of the unassigned disequality predicates; these are strictly increasing once
    /// the description is complete.
    exceptions: Vec<i32>,
    /// The number of unassigned predicates describing the domain.
    num_describing_domain: usize,
    /// The last added unassigned predicate describing the domain.
    last_describing_predicate_id: Option<PredicateId>,
    /// The unassigned interval predicates describing the domain.
    interval_predicates: Vec<Predicate>,
    /// The values of the unassigned equality predicates describing the domain; without interval
    /// predicates, semantic minimisation ensures that such a predicate is the only one describing
    /// the domain.
    equal_values: Vec<i32>,
}

impl DomainDescription {
    /// Marks the description as not started; the remaining fields are only cleared once a new
    /// description is started using [`DomainDescription::start`].
    pub(crate) fn reset(&mut self) {
        self.domain = None;
    }

    /// Returns the described domain, starting an empty description of the domain of
    /// `nogood[0]` if no description has been started.
    pub(crate) fn get_or_start(
        &mut self,
        context: &mut PropagationContext,
        nogood: &[PredicateId],
    ) -> DomainId {
        match self.domain {
            Some(domain) => domain,
            None => {
                let domain = context.get_predicate(nogood[0]).get_domain();
                self.start(domain);
                domain
            }
        }
    }

    /// Starts an empty description of the provided `domain`.
    fn start(&mut self, domain: DomainId) {
        self.domain = Some(domain);
        self.lower_bound = None;
        self.upper_bound = None;
        self.exceptions.clear();
        self.num_describing_domain = 0;
        self.last_describing_predicate_id = None;
        self.interval_predicates.clear();
        self.equal_values.clear();
    }

    /// Adds the provided unassigned predicate over the described domain to the description.
    pub(crate) fn add_unassigned_predicate(
        &mut self,
        predicate_id: PredicateId,
        predicate: Predicate,
    ) {
        pumpkin_assert_moderate!(Some(predicate.get_domain()) == self.domain);

        self.num_describing_domain += 1;
        self.last_describing_predicate_id = Some(predicate_id);
        match predicate.get_predicate_type() {
            PredicateType::NotInInterval | PredicateType::InInterval => {
                self.interval_predicates.push(predicate);
            }
            PredicateType::UpperBound => {
                pumpkin_assert_simple!(self.upper_bound.is_none());
                self.upper_bound = Some(predicate)
            }
            PredicateType::LowerBound => {
                pumpkin_assert_simple!(self.lower_bound.is_none());
                self.lower_bound = Some(predicate)
            }
            PredicateType::NotEqual => self.exceptions.push(predicate.get_right_hand_side()),
            PredicateType::Equal => self.equal_values.push(predicate.get_right_hand_side()),
        }
    }

    /// Completes a description which was created while looking for a new watcher for the watched
    /// predicate at index 1, which is satisfied; all predicates except the watched ones have been
    /// processed, so only the predicate at index 0 still needs to be added.
    fn complete_with_watched_predicates(
        &mut self,
        context: &mut PropagationContext,
        nogood: &[PredicateId],
    ) {
        pumpkin_assert_moderate!(context.is_predicate_id_satisfied(nogood[1]));

        let _ = self.get_or_start(context, nogood);
        if context.evaluate_predicate_id(nogood[0]).is_none() {
            let predicate = context.get_predicate(nogood[0]);
            self.add_unassigned_predicate(nogood[0], predicate);
        }
        self.complete();
    }

    /// Completes the description by sorting the exceptions and removing duplicates.
    fn complete(&mut self) {
        self.exceptions.sort_unstable();
        self.exceptions.dedup();
    }
}

/// Returns the maximal ranges within `[lower_bound, upper_bound]` which do not contain any of the
/// provided `exceptions`, which should be strictly increasing.
///
/// Rather than going over all exceptions, it starts from the first exception in the range.
fn gaps_between_excluded_ranges(
    excluded: &[(i32, i32)],
    lower_bound: i32,
    upper_bound: i32,
) -> impl Iterator<Item = (i32, i32)> + '_ {
    let first_range_index = excluded.partition_point(|&(_, range_end)| range_end < lower_bound);
    let mut gap_start = lower_bound;
    excluded[first_range_index..]
        .iter()
        .take_while(move |&&(range_start, _)| range_start <= upper_bound)
        .map(|&(range_start, range_end)| (range_start - 1, range_end))
        .chain(std::iter::once((upper_bound, upper_bound)))
        .filter_map(move |(gap_end, range_end)| {
            let gap = (gap_start <= gap_end).then_some((gap_start, gap_end));
            // The next gap starts after the excluded range.
            gap_start = gap_start.max(range_end + 1);
            gap
        })
}

/// Sorts the provided ranges (both bounds inclusive) and merges the overlapping and adjacent ones.
fn merge_ranges(mut ranges: Vec<(i32, i32)>) -> Vec<(i32, i32)> {
    ranges.sort_unstable();
    let mut merged: Vec<(i32, i32)> = Vec::with_capacity(ranges.len());
    for (range_start, range_end) in ranges {
        match merged.last_mut() {
            Some(last) if range_start <= last.1.saturating_add(1) => last.1 = last.1.max(range_end),
            _ => merged.push((range_start, range_end)),
        }
    }
    merged
}

/// Fills `domain_description` with the unassigned predicates concerning the provided domain and
/// returns whether any predicate in the nogood is falsified; if this is the case, then the
/// description is incomplete.
fn get_domain_info(
    context: &mut PropagationContext<'_>,
    nogood: &[PredicateId],
    propagated_domain: DomainId,
    domain_description: &mut DomainDescription,
) -> bool {
    domain_description.start(propagated_domain);

    for predicate_id in nogood.iter().copied() {
        // First, we filter out all of the predicates which are currently satisfied; if a
        // predicate is falsified, then no propagation can take place.
        match context.evaluate_predicate_id(predicate_id) {
            Some(true) => continue,
            Some(false) => return true,
            None => {}
        }

        let predicate = context.get_predicate(predicate_id);

        pumpkin_assert_moderate!(
            predicate.get_domain() == propagated_domain,
            "Expected {predicate} to be unassigned with {propagated_domain:?}",
        );

        // Then we filter out all of the predicates which are not concerning the propagated
        // domain id
        if predicate.get_domain() != propagated_domain {
            continue;
        }

        domain_description.add_unassigned_predicate(predicate_id, predicate);
    }

    domain_description.complete();

    false
}

/// Methods concerning the watchers and watch lists
impl NogoodPropagator {
    /// Adds a watcher to the predicate.
    pub(crate) fn add_watcher(
        context: &mut PropagationContext,
        predicate: PredicateId,
        watcher: Watcher,
        watch_lists: &mut KeyedVec<PredicateId, Vec<Watcher>>,
    ) {
        // First we resize the watch list to accommodate the new nogood
        if predicate.id as usize >= watch_lists.len() {
            watch_lists.resize((predicate.id + 1) as usize, Vec::default());
        }

        if watch_lists[predicate].is_empty() {
            let actual_predicate = context.get_predicate(predicate);
            let other_id = context.register_predicate(actual_predicate);
            pumpkin_assert_eq_simple!(predicate, other_id);
        }

        watch_lists[predicate].push(watcher);
    }
}

/// Nogood management
impl NogoodPropagator {
    /// Removes learned nogoods if there are too many learned nogoods based on the three-tiered
    /// clause system from \[1\] and \[2\] (with a sligh change).
    ///
    /// The removal process is as follows:
    /// - Learned nogoods are partitioned into three categories: high-, mid-, and low-LBD nogoods
    ///   where each tier has a predefined limit on the number of nogoods it may store (see
    ///   [`LearningOptions`]).
    /// - If a tier has more nogoods than the limit prescribes, roughly half of the nogoods from the
    ///   tier are removed. High- and mid-tier nogoods remove the least active nogoods, whereas
    ///   low-tier nogoods are removed based on lbd and size.
    ///
    /// Nogoods can move from higher tiers to lower tiers if the LBD drops sufficiently low, but
    /// not the other way around. This is the main difference compared to \[2\].
    ///
    /// # Bibliography
    /// - \[1\] Oh, C. (2016). Improving SAT solvers by exploiting empirical characteristics of
    ///   CDCL. New York University.
    /// - \[2\] Kochemazov, S. (2020). Improving implementation of SAT competitions 2017--2019
    ///   winners. International Conference on Theory and Applications of Satisfiability Testing,
    ///   139–148. Springer.
    fn clean_up_learned_nogoods_if_needed(&mut self, context: &mut PropagationContext) {
        // The clean-up procedure is divided into four stages (for simplicity of implementation).
        //
        // For each tier, if the number of nogoods exceeds the predefined threshold for that tier:
        //  1. Promote nogoods in the "mid"- and "high" LBD tiers that have achieved a sufficiently
        //     low LBD to the next tier.
        //  2. Sort the nogoods according to a criteria.
        //    - Criteria for high- and mid-lbd nogoods: activity (higher activity better)
        //    - Criteria for low-lbd nogoods: LBD, and tie-break on size (lower LBD and size better)
        //  3. Remove the "worst" half of the nogoods, skipping nogoods which are currently
        //     propagating. This only removes the nogood IDs from their respective tier.
        //  4. Finally, after all of the previous stages, remove deleted nogoods from the watchers,
        //     and reclaim their space by compacting the nogood database.
        //
        // Note: in other works, instead of deleting nogoods, they get demoted to the previous tier.
        // The rational for our choice is that demoting many nogoods will likely trigger clean up
        // of the previous tier, and demoted nogoods have low activities, so they would be targets
        // for deletion anyway.
        //
        // TODO: check whether this is the case.

        // We keep track of whether at least one of the nogoods has been removed in the third
        // stage
        //
        // If at least one nogood has been removed then we need to update the watchers as well
        let mut removed_at_least_one_nogood = false;

        // Process high-lbd nogoods.
        if self.learned_nogood_ids.high_lbd.len() > self.parameters.max_num_high_lbd_nogoods {
            self.promote_high_lbd_nogoods();

            // Sort the "high" LBD nogood by activity
            NogoodPropagator::sort_nogoods_by_decreasing_activity(
                &mut self.learned_nogood_ids.high_lbd,
                &self.nogood_info,
                &self.nogood_predicates,
            );

            // Then we remove roughly the worst half of the "high" LBD tier nogood IDs
            removed_at_least_one_nogood |= NogoodPropagator::remove_roughly_worst_half_nogood_ids(
                self.handle,
                &mut self.learned_nogood_ids.high_lbd,
                &mut self.nogood_info,
                &self.nogood_predicates,
                context.assignments,
                context.reason_store,
                context.notification_engine,
                self.propagation_mode,
            );
        }

        // Process mid-lbd nogoods.
        if self.learned_nogood_ids.mid_lbd.len() > self.parameters.max_num_mid_lbd_nogoods {
            self.promote_mid_lbd_nogoods();

            // Sort the "mid" LBD nogood by activity
            NogoodPropagator::sort_nogoods_by_decreasing_activity(
                &mut self.learned_nogood_ids.mid_lbd,
                &self.nogood_info,
                &self.nogood_predicates,
            );

            // Then we remove roughly the worst half of the "mid" LBD tier nogood IDs
            removed_at_least_one_nogood |= NogoodPropagator::remove_roughly_worst_half_nogood_ids(
                self.handle,
                &mut self.learned_nogood_ids.mid_lbd,
                &mut self.nogood_info,
                &self.nogood_predicates,
                context.assignments,
                context.reason_store,
                context.notification_engine,
                self.propagation_mode,
            );
        }

        // Process low-lbd nogoods.
        if self.learned_nogood_ids.low_lbd.len() > self.parameters.max_num_low_lbd_nogoods {
            // Sort the "low" LBD nogood by LBD while tie-breaking based on size
            NogoodPropagator::sort_nogoods_by_increasing_lbd_and_size(
                &mut self.learned_nogood_ids.low_lbd,
                &self.nogood_predicates,
                &self.nogood_info,
            );

            // Then we remove roughly the worst half of the "low" LBD tier nogood IDs
            removed_at_least_one_nogood |= NogoodPropagator::remove_roughly_worst_half_nogood_ids(
                self.handle,
                &mut self.learned_nogood_ids.low_lbd,
                &mut self.nogood_info,
                &self.nogood_predicates,
                context.assignments,
                context.reason_store,
                context.notification_engine,
                self.propagation_mode,
            );
        }

        if removed_at_least_one_nogood {
            self.remove_deleted_nogoods_from_watchers(context);
            self.compact_nogood_database(context.reason_store);
        }
    }

    /// Removes the deleted nogoods from the nogood database and moves the remaining nogoods to the
    /// front of the [`ArenaAllocator`] (similar to the garbage collection of kissat); all
    /// references to the moved nogoods are updated accordingly, including the lazy reasons in the
    /// [`ReasonStore`].
    ///
    /// A deleted nogood which is still the reason for a propagation is kept (but stays deleted),
    /// since its explanation could still be required (e.g., for proof logging); it can be removed
    /// by a later compaction once it is not a reason anymore.
    ///
    /// Assumes that the deleted nogoods have been removed from the watchers and the tiers.
    fn compact_nogood_database(&mut self, reason_store: &mut ReasonStore) {
        let propagator_id = self.handle.propagator_id();

        // First, protect the nogoods which are reasons; these should be kept, even if deleted.
        //
        // Note that the lazy codes of both unit propagation and extended nogood propagation can
        // be interpreted as a `LazyNogoodExplanation`.
        for code in reason_store.lazy_codes(propagator_id) {
            let nogood_id = LazyNogoodExplanation::from_bits(code).nogood_id();
            self.nogood_info[self.nogood_predicates.get_nogood_index(&nogood_id)].is_protected =
                true;
        }

        // We compute the new ids for each nogood.
        //
        // The provided function checks whether the nogood should be kept, based on:
        // 1. Is it deleted?
        // 2. Is it a reason for a propagation?
        let compacted_ids = self
            .nogood_predicates
            .compute_compacted_ids(|nogood_index| {
                let nogood_info = &self.nogood_info[nogood_index];
                !nogood_info.is_deleted || nogood_info.is_protected
            });
        let compacted_id = |nogood_id: NogoodId| {
            compacted_ids[self.nogood_predicates.get_nogood_index(&nogood_id)]
                .expect("Referenced nogoods should be kept")
        };

        // The new ids depend on all kept nogoods, so the reasons can only be updated after
        // computing them. Once a reason is updated, it does not need to be protected anymore.
        reason_store.update_lazy_codes(propagator_id, |code| {
            let reason = LazyNogoodExplanation::from_bits(*code);
            let nogood_index = self.nogood_predicates.get_nogood_index(&reason.nogood_id());
            self.nogood_info[nogood_index].is_protected = false;

            *code = reason
                .with_nogood_id(compacted_id(reason.nogood_id()))
                .into_bits();
        });

        // We update the watchers to use the new ids.
        for watcher in self.watch_lists.iter_mut().flatten() {
            watcher.nogood_id = compacted_id(watcher.nogood_id);
        }

        // We update the nogood ids in the tier to point to the correct nogood.
        for nogood_id in self
            .learned_nogood_ids
            .low_lbd
            .iter_mut()
            .chain(self.learned_nogood_ids.mid_lbd.iter_mut())
            .chain(self.learned_nogood_ids.high_lbd.iter_mut())
        {
            *nogood_id = compacted_id(*nogood_id);
        }

        // A bumped nogood could have been deleted; it then does not need to be unblocked anymore.
        self.bumped_nogoods.retain_mut(|nogood_id| {
            match compacted_ids[self.nogood_predicates.get_nogood_index(nogood_id)] {
                Some(compacted_id) => {
                    *nogood_id = compacted_id;
                    true
                }
                None => false,
            }
        });

        // Next, we compact the nogood predicates
        self.nogood_predicates.compact(&compacted_ids);

        // And finally, we update the retained nogood info and inference codes.
        self.nogood_info
            .retain_keys(|nogood_index| compacted_ids[nogood_index].is_some());
        self.inference_codes
            .retain_keys(|nogood_index| compacted_ids[nogood_index].is_some());
    }

    fn has_a_watched_predicate_falsified_at_root_level(
        nogood: &[PredicateId],
        assignments: &Assignments,
        notification_engine: &NotificationEngine,
    ) -> bool {
        let watcher1 = notification_engine.get_predicate(nogood[0]);
        let watcher2 = notification_engine.get_predicate(nogood[1]);
        assignments.is_predicate_falsified(watcher1)
            && assignments
                .get_checkpoint_for_predicate(&!watcher1)
                .expect("Falsified predicates must have a decision level.")
                == 0
            || assignments.is_predicate_falsified(watcher2)
                && assignments
                    .get_checkpoint_for_predicate(&!watcher2)
                    .expect("Falsified predicates must have a decision level.")
                    == 0
    }

    /// Remove deleted nogoods from watchers.
    ///
    /// As an additional step, it attempts to determine whether certain nogoods are satisfied at
    /// the root level meaning that they can be ignored. Note that not all such cases are detected
    /// by this function.
    ///
    /// Note: the function is implemented as going through all watchers. If we only store few
    /// learned nogoods, but have many permanent nogoods, then this function will be called often
    /// and may be a bottleneck.
    ///
    /// If all of the watchers of a predicate are removed, then the predicate is unregistered (see
    /// [`PropagationContext::unregister_predicate`]), mirroring
    /// [`NogoodPropagator::remove_watcher`].
    fn remove_deleted_nogoods_from_watchers(&mut self, context: &mut PropagationContext) {
        // The idea is to go through the watchers and remove watchers that contain deleted nogoods.
        //
        // On the way, if we detect that a nogood is trivially falsified at the root level, or if
        // its cached predicate is falsified at the root, then it is also deleted and removed from
        // the watchers.

        // While going through the watchers, we maintain a flag that signals if the process below
        // will require another pass. This can happen when the cached predicate is falsified
        // at the root level.
        //
        // Recall that each nogood has two watchers; if we encounter a watcher where the cached
        // predicate is falsified at the root, we mark it as deleted. However, we could have
        // encountered the other watcher (with a different cached predicate) attached to
        // this nogood prior to encountering this watcher with a falsified predicate; to
        // ensure that we delete the other watcher as well, we require another pass.
        //
        // We expect this situation to occur infrequently.
        let mut another_pass_needed = false;

        // We also track if we have deleted a trivial nogood, because afterwards we need to also
        // delete this nogood from its correpsonding tier.
        //
        // As above, we expect to rarely happen, so most of the time, this flag will stay false.
        let mut trivial_nogood_deleted = false;

        // We now go over all of the watchers
        for i in 0..self.watch_lists.len() {
            let index = PredicateId::create_from_index(i);
            let was_watched = !self.watch_lists[index].is_empty();
            let assignments = &*context.assignments;
            let notification_engine = &mut *context.notification_engine;
            self.watch_lists[index].retain(|watcher| {
                let info_index = self.nogood_predicates.get_nogood_index(&watcher.nogood_id);
                // If the nogood has been deleted, do not keep this watcher
                if self.nogood_info[info_index].is_deleted {
                    false
                } else if NogoodPropagator::has_a_watched_predicate_falsified_at_root_level(
                    self.nogood_predicates.get_nogood(watcher.nogood_id),
                    assignments,
                    notification_engine,
                ) {
                    // If the nogood is falsified at the root level, mark the nogood
                    // for deletion, and do not keep this watcher.
                    self.nogood_info[info_index].is_deleted = true;
                    trivial_nogood_deleted = true;
                    false
                }
                // We check whether the cached predicate is falsified at the root level
                else if notification_engine
                    .is_predicate_id_falsified(watcher.cached_predicate, assignments)
                    && assignments
                        .get_checkpoint_for_predicate(
                            &!notification_engine.get_predicate(watcher.cached_predicate),
                        )
                        .expect("Falsified predicates must have a decision level.")
                        == 0
                {
                    // Mark that a nogood has been deleted due to the cached predicate.
                    another_pass_needed = true;
                    trivial_nogood_deleted = true;
                    self.nogood_info[info_index].is_deleted = true;
                    false
                } else {
                    true
                }
            });

            if was_watched && self.watch_lists[index].is_empty() {
                context.unregister_predicate(index);
            }
        }

        // If another pass is needed, then we go over all of the watch lists and ensure that the
        // watchers which have been deleted in the previous step are also removed.
        if another_pass_needed {
            for i in 0..self.watch_lists.len() {
                let index = PredicateId::create_from_index(i);
                let was_watched = !self.watch_lists[index].is_empty();
                self.watch_lists[index].retain(|watcher| {
                    let info_index = self.nogood_predicates.get_nogood_index(&watcher.nogood_id);
                    // If the nogood has been deleted, do not keep this watcher
                    !self.nogood_info[info_index].is_deleted
                });

                if was_watched && self.watch_lists[index].is_empty() {
                    context.unregister_predicate(index);
                }
            }
        }

        // We have deleted a trivial nogood; we need to ensure that it is also removed from the
        // structures to ensure that it does not clutter up the tier.
        if trivial_nogood_deleted {
            self.learned_nogood_ids.high_lbd.retain(|nogood_id| {
                !self.nogood_info[self.nogood_predicates.get_nogood_index(nogood_id)].is_deleted
            });

            self.learned_nogood_ids.mid_lbd.retain(|nogood_id| {
                !self.nogood_info[self.nogood_predicates.get_nogood_index(nogood_id)].is_deleted
            });

            self.learned_nogood_ids.low_lbd.retain(|nogood_id| {
                !self.nogood_info[self.nogood_predicates.get_nogood_index(nogood_id)].is_deleted
            });
        }
    }

    // Attempts to remove the worst half of the provided `nogood_ids` and returns true if at least
    // one nogood has been removed.
    //
    // It is assumed that the provided `nogood_ids` is sorted based on the criterion where
    // `nogood_ids[0]` contains the nogood with the "best" value for the criterion.
    //
    // A nogood is not removed if it is currently propagating at a non-root level.
    // This means that the function may remove some nogoods from the first half if
    // some of the bottom nogoods are currently propagating.
    #[allow(
        clippy::too_many_arguments,
        reason = "Will run into borrow-issues when passing it by itself"
    )]
    fn remove_roughly_worst_half_nogood_ids(
        handle: PropagatorHandle<NogoodPropagator>,
        nogood_ids: &mut Vec<NogoodId>,
        nogood_info: &mut KeyedVec<NogoodIndex, NogoodInfo>,
        nogoods: &ArenaAllocator,
        assignments: &Assignments,
        reason_store: &ReasonStore,
        notification_engine: &mut NotificationEngine,
        propagation_mode: PropagationMode,
    ) -> bool {
        // The removal is done in two phases.
        // 1. Nogoods are deleted in the database, but the IDs are not removed from `nogood_ids`.
        // 2. The corresponding IDs are removed from the `nogood_ids`.
        //
        // Recall that these deleted nogoods are not yet removed from the watch lists.

        // First we calculate how many nogoods to remove (at least one)
        let mut num_nogoods_to_remove = max(nogood_ids.len() / 2, 1);

        // Then we go over all of the nogoods; recall that the "worst" nogood IDs are stored at the
        // end of `nogood_ids` (hence the rev).
        //
        // The aim is to remove half of the nogoods but fewer could be removed if many nogoods are
        // currently propagating.
        for &id in nogood_ids.iter().rev() {
            if num_nogoods_to_remove == 0 {
                // We are done removing nogoods.
                break;
            }

            // Skip nogoods which are propagating at a non-root level.
            if propagation_mode.is_nogood_propagating(
                handle,
                nogoods.get_nogood(id),
                assignments,
                reason_store,
                id,
                notification_engine,
            ) && (matches!(propagation_mode, PropagationMode::ExtendedNogoodPropagation)
                || assignments
                    .get_checkpoint_for_predicate(
                        &!notification_engine.get_predicate(nogoods.get_nogood(id)[0]),
                    )
                    .expect("A propagating predicate must have a decision level.")
                    > 0)
            {
                continue;
            }

            // We can now delete the nogood.
            //
            // It will be kept in the database for now but it will not be used for propagation
            // since its watchers will be removed in the next step.
            nogood_info[nogoods.get_nogood_index(&id)].is_deleted = true;

            num_nogoods_to_remove -= 1;
        }

        // We remove the nogood from the provided `nogood_ids`.
        //
        // Note that this does not remove it from either the nogood database or the watchers!
        let num_nogoods_before_removal = nogood_ids.len();
        nogood_ids.retain(|&id| !nogood_info[nogoods.get_nogood_index(&id)].is_deleted);
        let num_nogoods_after_removal = nogood_ids.len();

        num_nogoods_before_removal != num_nogoods_after_removal
    }

    /// Goes through all of the "high" LBD nogoods and promotes nogoods which have been updated to
    /// either the "low" LBD or "mid" LBD tier.
    fn promote_high_lbd_nogoods(&mut self) {
        self.learned_nogood_ids.high_lbd.retain(|id| {
            let info_index = self.nogood_predicates.get_nogood_index(id);
            if self.nogood_info[info_index].lbd >= self.parameters.lbd_threshold_high {
                // If the LBD is still high, the nogood stays in the high LBD category.
                true
            } else if self.nogood_info[info_index].lbd <= self.parameters.lbd_threshold_low {
                // If the LBD is low then the nogood is moved to the low LBD category
                self.learned_nogood_ids.low_lbd.push(*id);
                false
            } else {
                // Otherwise, if has neither high nor low LBD, the nogood is placed in the mid LBD
                // category
                self.learned_nogood_ids.mid_lbd.push(*id);
                false
            }
        })
    }

    /// Goes through all of the "high" LBD nogoods and promotes nogoods which have been updated to
    /// the "low" LBD tier.
    ///
    /// A "mid" LBD nogood cannot be moved to the high LBD tier.
    fn promote_mid_lbd_nogoods(&mut self) {
        self.learned_nogood_ids.mid_lbd.retain(|id| {
            let info_index = self.nogood_predicates.get_nogood_index(id);
            if self.nogood_info[info_index].lbd > self.parameters.lbd_threshold_low {
                // If the LBD is still mid, the nogood stays in the mid LBD category.
                //
                // Note that we do not move it to the high LBD tier.
                true
            } else {
                // If the LBD is low then the nogood is moved to the low LBD category
                self.learned_nogood_ids.low_lbd.push(*id);
                false
            }
        })
    }

    fn sort_nogoods_by_decreasing_activity(
        nogood_ids: &mut [NogoodId],
        nogood_info: &KeyedVec<NogoodIndex, NogoodInfo>,
        nogood_predicates: &ArenaAllocator,
    ) {
        nogood_ids.sort_unstable_by(|id1, id2| {
            let nogood1 = &nogood_info[nogood_predicates.get_nogood_index(id1)];
            let nogood2 = &nogood_info[nogood_predicates.get_nogood_index(id2)];
            // Notice that nogood2 goes first in the next line (and not nogood1) to ensure that it
            // is sorted decreasingly.
            nogood2.activity.partial_cmp(&nogood1.activity).unwrap()
        });
    }

    /// Sorts the provided nogoods non-decreasingly based on LBD and tie-breaks based on the size
    /// of the nogoods (giving preference to smaller nogoods).
    fn sort_nogoods_by_increasing_lbd_and_size(
        nogood_ids: &mut [NogoodId],
        nogoods: &ArenaAllocator,
        nogood_info: &KeyedVec<NogoodIndex, NogoodInfo>,
    ) {
        nogood_ids.sort_unstable_by(|&id1, &id2| {
            let lbd1 = nogood_info[nogoods.get_nogood_index(&id1)].lbd;
            let lbd2 = nogood_info[nogoods.get_nogood_index(&id2)].lbd;

            if lbd1 != lbd2 {
                // Recall that lower LBD is better.
                lbd1.cmp(&lbd2)
            } else {
                // As a tie-breaker, a smaller nogoods is better.
                //
                // TODO: currently we do not remove true predicates from
                // nogoods, so calling len() might not be accurate.
                let size1 = nogoods.get_nogood(id1).len();
                let size2 = nogoods.get_nogood(id2).len();
                size1.cmp(&size2)
            }
        });
    }

    /// Decays the activity bump increment by
    /// [`LearningOptions::self.parameters.activity_decay_factor`].
    pub(crate) fn decay_nogood_activities(&mut self) {
        self.parameters.activity_bump_increment /= self.parameters.activity_decay_factor;
        for &id in &self.bumped_nogoods {
            let info_id = self.nogood_predicates.get_nogood_index(&id);
            self.nogood_info[info_id].block_bumps = false;
        }
        self.bumped_nogoods.clear();
    }
}

impl NogoodPropagator {
    /// Does simple preprocessing, modifying the input nogood by:
    ///     1. Removing duplicate predicates.
    ///     2. Removing satisfied predicates at the root.
    ///     3. Detecting predicates falsified at the root. In that case, the nogood is preprocessed
    ///        to the empty nogood.
    ///     4. Conflicting predicates?
    fn preprocess_nogood(
        nogood: &mut Vec<Predicate>,
        context: &mut PropagationContext,
        semantic_minimiser: &mut SemanticMinimiser,
    ) {
        pumpkin_assert_simple!(context.get_checkpoint() == 0);
        // The code below is broken down into several parts

        // We opt for semantic minimisation upfront. This way we avoid the possibility of having
        // assigned predicates in the final nogood. This could happen since the root bound can
        // change since the initial time the semantic minimiser recorded it, so it would not know
        // that a previously nonroot bound is now actually a root bound.
        semantic_minimiser.minimise_internal(context.assignments(), nogood);

        // We assume that duplicate predicates have been removed

        // Check if the nogood cannot be violated, i.e., it has a falsified predicate.
        if nogood.is_empty()
            || nogood
                .iter()
                .any(|p| context.evaluate_predicate(*p) == Some(false))
        {
            *nogood = vec![Predicate::trivially_false()];
            return;
        }

        // Remove predicates that are satisfied at the root level.
        nogood.retain(|p| context.evaluate_predicate(*p) != Some(true));

        // If the nogood is violating at the root, the previous retain would leave an empty nogood.
        // Return a violating nogood.
        if nogood.is_empty() {
            *nogood = vec![Predicate::trivially_true()];
        }

        // Done with preprocessing, the result is stored in the input nogood.
    }
}

/// Debug methods
impl NogoodPropagator {
    fn debug_propagate_nogood_from_scratch(
        &self,
        nogood_id: NogoodId,
        context: &mut PropagationContext,
    ) -> Result<(), Conflict> {
        // This is an inefficient implementation for testing purposes
        let nogood = &self.nogood_predicates.get_nogood(nogood_id);
        let info_id = self.nogood_predicates.get_nogood_index(&nogood_id);
        let inference_code = &self.inference_codes[info_id];

        if self.nogood_info[info_id].is_deleted {
            // The nogood has already been deleted, meaning that it could be that the call to
            // `propagate` would not find any propagations using it due to the watchers being
            // deleted
            return Ok(());
        }

        // First we get the number of falsified predicates
        let has_falsified_predicate = nogood.iter().any(|predicate| {
            let predicate = context.get_predicate(*predicate);
            context.evaluate_predicate(predicate) == Some(false)
        });

        // If at least one predicate is false, then the nogood can be skipped
        if has_falsified_predicate {
            return Ok(());
        }

        match self.propagation_mode {
            PropagationMode::ExtendedNogoodPropagation => {
                // We find all of the unasssigned predicates and get their domains
                //
                // If there is a falsified predicate then we do not propagate; also, if
                // the nogood can be unit propagated, then
                // we do not propagate
                let mut is_falsified = false;
                let mut num_unassigned = 0;
                let unassigned_predicate_ids = nogood
                    .iter()
                    .filter_map(|predicate_id| {
                        if context.is_predicate_id_falsified(*predicate_id) {
                            is_falsified = true;
                            None
                        } else if context.is_predicate_id_satisfied(*predicate_id) {
                            None
                        } else {
                            num_unassigned += 1;
                            let predicate = context.get_predicate(*predicate_id);
                            Some(predicate.get_domain())
                        }
                    })
                    .collect::<HashSet<_>>();
                if num_unassigned > 1 && !is_falsified && unassigned_predicate_ids.len() == 1 {
                    NogoodPropagator::extended_nogood_propagation(
                        context,
                        nogood,
                        *unassigned_predicate_ids.iter().next().unwrap(),
                        inference_code,
                        &mut NogoodPropagatorStatistics::default(),
                        Some(nogood_id),
                        &mut DomainDescription::default(),
                        self.parameters.interval_predicate_min_run_length,
                    )?;
                }
            }
            PropagationMode::UnitPropagation => {}
        }

        let num_satisfied_predicates = nogood
            .iter()
            .filter(|predicate| {
                let predicate = context.get_predicate(**predicate);
                context.evaluate_predicate(predicate) == Some(true)
            })
            .count();

        let nogood_len = nogood.len();

        // If all predicates in the nogood are satisfied, there is a conflict.
        if num_satisfied_predicates == nogood_len {
            return Err(PropagatorConflict {
                conjunction: nogood
                    .iter()
                    .map(|predicate_id| context.get_predicate(*predicate_id))
                    .collect::<PropositionalConjunction>(),
                inference_code: inference_code.clone(),
            }
            .into());
        }
        // If all but one predicate are satisfied, then we can propagate.
        //
        // Note that this only makes sense since we know that there are no falsifying predicates at
        // this point.
        else if num_satisfied_predicates == nogood_len - 1 {
            // Note that we negate the remaining unassigned predicate!
            let propagated_predicate = nogood
                .iter()
                .find_map(|predicate_id| {
                    let predicate = context.get_predicate(*predicate_id);

                    context
                        .evaluate_predicate(predicate)
                        .is_none()
                        .then_some(predicate)
                })
                .unwrap()
                .not();

            assert!(
                nogood
                    .iter()
                    .any(|p| context.get_predicate(*p) == propagated_predicate.not())
            );

            // Cannot use lazy explanations when propagating from scratch
            // since the propagated predicate may not be at position zero.
            // but we cannot change the nogood since this function is with nonmutable self.
            //
            // So an eager reason is constructed
            let reason = nogood
                .iter()
                .map(|&p| context.get_predicate(p))
                .filter(|&p| p != !propagated_predicate)
                .collect::<PropositionalConjunction>();

            context.post(propagated_predicate, (reason, inference_code))?;
        }
        Ok(())
    }

    /// Checks for each nogood whether the first two predicates in the nogood are being watched
    /// Checks that each predicate which is watched by a nogood is registered exactly once with the
    /// notification engine, and that the other predicates are not registered.
    fn debug_is_properly_registered(&self, context: &PropagationContext) -> bool {
        let registered_watch_lists = &context.notification_engine.watch_list_predicate_id;
        for index in 0..self.watch_lists.len() {
            let predicate_id = PredicateId::create_from_index(index);
            let num_registrations = if index < registered_watch_lists.len() {
                registered_watch_lists[predicate_id]
                    .iter()
                    .filter(|&&propagator_id| propagator_id == self.handle.propagator_id())
                    .count()
            } else {
                0
            };
            let expected = usize::from(!self.watch_lists[predicate_id].is_empty());
            assert_eq!(
                num_registrations, expected,
                "Expected {predicate_id:?} to be registered {expected} times"
            );
        }
        true
    }

    fn debug_is_properly_watched(&self) -> bool {
        let is_watching = |predicate_id: PredicateId, nogood_id: NogoodId| -> bool {
            self.watch_lists[predicate_id]
                .iter()
                .copied()
                .any(|watcher| watcher.nogood_id == nogood_id)
        };

        for nogood_id in self.nogood_predicates.nogoods_ids() {
            let nogood_predicates = &self.nogood_predicates.get_nogood(nogood_id);

            if self.nogood_info[self.nogood_predicates.get_nogood_index(&nogood_id)].is_deleted {
                // If the clause is deleted then it will have no watchers
                assert!(
                    !is_watching(nogood_predicates[0], nogood_id)
                        && !is_watching(nogood_predicates[1], nogood_id)
                );
                continue;
            }

            if !(is_watching(nogood_predicates[0], nogood_id)
                && is_watching(nogood_predicates[1], nogood_id))
            {
                eprintln!("Nogood id: {}", nogood_id.id);
                eprintln!("Nogood: {nogood_predicates:?}");
                eprintln!(
                    "watching 0: {}",
                    is_watching(nogood_predicates[0], nogood_id)
                );
                eprintln!(
                    "watching 1: {}",
                    is_watching(nogood_predicates[1], nogood_id)
                );
            }

            assert!(
                is_watching(nogood_predicates[0], nogood_id)
                    && is_watching(nogood_predicates[1], nogood_id)
            );
        }
        true
    }
}

#[allow(deprecated, reason = "Will be refactored")]
#[cfg(test)]
mod tests {
    use super::NogoodPropagator;
    use crate::conjunction;
    use crate::containers::StorageKey;
    use crate::engine::constraint_satisfaction_solver::NogoodLabel;
    use crate::engine::test_solver::TestSolver;
    use crate::predicate;
    use crate::proof::ConstraintTag;
    use crate::proof::InferenceCode;
    use crate::propagation::Priority;
    use crate::propagators::nogoods::LearningOptions;
    use crate::propagators::nogoods::NogoodChecker;
    use crate::propagators::nogoods::NogoodPropagatorConstructor;
    use crate::propagators::nogoods::PropagationMode;
    use crate::state::CurrentNogood;
    use crate::state::State;
    use crate::variables::DomainId;

    #[test]
    fn ternary_nogood_propagate() {
        let mut solver = TestSolver::default();
        let inference_code = InferenceCode::unknown_label(ConstraintTag::create_from_index(0));
        let dummy = solver.new_variable(0, 1);
        let a = solver.new_variable(1, 3);
        let b = solver.new_variable(-4, 4);
        let c = solver.new_variable(-10, 20);

        let id = solver.nogood_handle.propagator_id();

        let _ = solver.increase_lower_bound_and_notify(id, dummy.id(), dummy, 1);

        let nogood = conjunction!([a >= 2] & [b >= 1] & [c >= 10]);
        {
            let (nogood_propagator, mut context) = solver
                .state
                .get_propagator_mut_with_context(solver.nogood_handle);
            let nogood_propagator: &mut NogoodPropagator = nogood_propagator.unwrap();

            nogood_propagator.add_nogood(nogood.into(), inference_code, &mut context);
        }

        let _ = solver.increase_lower_bound_and_notify(id, a.id(), a, 3);
        let _ = solver.increase_lower_bound_and_notify(id, b.id(), b, 0);

        solver.propagate_until_fixed_point(id).expect("");

        let _ = solver.increase_lower_bound_and_notify(id, c.id(), c, 15);

        solver.propagate(id).expect("");

        assert_eq!(solver.upper_bound(b), 0);

        let reason_lb = solver.get_reason_int(predicate!(b <= 0));
        assert_eq!(conjunction!([a >= 2] & [c >= 10]), reason_lb);
    }

    #[test]
    fn unsat() {
        let mut solver = TestSolver::default();
        let inference_code = InferenceCode::unknown_label(ConstraintTag::create_from_index(0));
        let a = solver.new_variable(1, 3);
        let b = solver.new_variable(-4, 4);
        let c = solver.new_variable(-10, 20);

        let id = solver.nogood_handle.propagator_id();

        let nogood = conjunction!([a >= 2] & [b >= 1] & [c >= 10]);
        {
            let (nogood_propagator, mut context) = solver
                .state
                .get_propagator_mut_with_context(solver.nogood_handle);
            let nogood_propagator: &mut NogoodPropagator = nogood_propagator.unwrap();

            nogood_propagator.add_nogood(nogood.into(), inference_code, &mut context);
        }

        let _ = solver.increase_lower_bound_and_notify(id, a.id(), a, 3);
        let _ = solver.increase_lower_bound_and_notify(id, b.id(), b, 1);
        let _ = solver.increase_lower_bound_and_notify(id, c.id(), c, 15);

        let result = solver.propagate_until_fixed_point(id);
        assert!(result.is_err());
    }
    /// The first two predicates of the nogood hold at the root. Without `check-propagations` the
    /// nogood is preprocessed and such predicates are removed, so this only fails with
    /// `check-propagations`, under which the input nogood is stored: a watcher on a predicate that
    /// is already true is never notified.
    #[test]
    fn nogood_with_root_satisfied_predicates_propagates() {
        assert_root_satisfied_predicates_do_not_prevent_propagation(
            PropagationMode::UnitPropagation,
        );
    }

    /// As [`nogood_with_root_satisfied_predicates_propagates`], under extended nogood propagation.
    #[test]
    fn nogood_with_root_satisfied_predicates_propagates_under_extended_propagation() {
        assert_root_satisfied_predicates_do_not_prevent_propagation(
            PropagationMode::ExtendedNogoodPropagation,
        );
    }

    fn assert_root_satisfied_predicates_do_not_prevent_propagation(
        propagation_mode: PropagationMode,
    ) {
        let mut state = State::default();
        let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
            0,
            LearningOptions::default(),
            propagation_mode,
            Priority::High,
        ));
        let x1 = state.new_interval_variable(1, 4, None);
        let x2 = state.new_interval_variable(1, 4, None);
        let x3 = state.new_interval_variable(1, 4, None);
        let x4 = state.new_interval_variable(1, 4, None);

        let _ = state
            .post(predicate!(x1 == 4))
            .expect("the value is in the domain");
        let _ = state
            .post(predicate!(x2 == 3))
            .expect("the value is in the domain");
        state
            .propagate_to_fixed_point()
            .expect("no conflict at the root");

        // The predicates that hold at the root come first.
        let nogood = vec![
            predicate!(x1 == 4),
            predicate!(x2 == 3),
            predicate!(x3 == 1),
            predicate!(x4 == 2),
        ];
        let constraint_tag = state.new_constraint_tag();
        let inference_code = state.add_inference_checker(
            constraint_tag,
            NogoodLabel,
            NogoodChecker {
                nogood: nogood.clone().into(),
            },
        );
        let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
        nogood_propagator
            .expect("the handle refers to the nogood propagator")
            .add_nogood(nogood, inference_code, &mut context);
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state
            .post(predicate!(x3 == 1))
            .expect("the value is in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        assert!(!state.contains(x4, 2));
    }

    /// Under extended nogood propagation, a nogood which is the reason of an entry on the trail
    /// should be reported as propagating, also when the watchers have moved a predicate of
    /// another variable to position 0. Otherwise, the database clean-up removes a nogood which
    /// is still a reason.
    ///
    /// Nogood: [x >= 3] /\ [x != 5] /\ [a == 1] /\ [b == 1], x in 0..10.
    /// - Checkpoint 1: a == 1. Checkpoint 2: b == 1; the nogood removes 3, 4, 6, ..., 10 from x.
    /// - Checkpoint 3: x >= 3 (so x == 5). The watchers are updated and [b == 1] moves to position
    ///   0.
    ///
    /// The removals of checkpoint 2 are still on the trail with this nogood as their reason, so
    /// the nogood must be reported as propagating.
    #[test]
    fn nogood_which_is_a_reason_is_reported_as_propagating_under_extended_propagation() {
        let mut state = State::default();
        let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
            0,
            LearningOptions::default(),
            PropagationMode::ExtendedNogoodPropagation,
            Priority::High,
        ));
        let a = state.new_interval_variable(0, 1, None);
        let b = state.new_interval_variable(0, 1, None);
        let x = state.new_interval_variable(0, 10, None);

        let nogood = vec![
            predicate!(x >= 3),
            predicate!(x != 5),
            predicate!(a == 1),
            predicate!(b == 1),
        ];
        let constraint_tag = state.new_constraint_tag();
        let inference_code = state.add_inference_checker(
            constraint_tag,
            NogoodLabel,
            NogoodChecker {
                nogood: nogood.clone().into(),
            },
        );
        {
            let (nogood_propagator, mut context) =
                state.get_propagator_mut_with_context(nogood_handle);
            nogood_propagator
                .expect("the handle refers to the nogood propagator")
                .add_nogood(nogood, inference_code, &mut context);
        }
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state.post(predicate!(a == 1)).expect("in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state.post(predicate!(b == 1)).expect("in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        // The nogood has removed every value of x from 3 on, except 5.
        assert!(!state.contains(x, 3) && !state.contains(x, 4) && !state.contains(x, 6));
        assert!(state.contains(x, 5));
        assert!(is_propagating(&mut state, nogood_handle));

        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 3)).expect("in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        // The removals of checkpoint 2 are still on the trail and the nogood is their reason.
        assert!(
            is_propagating(&mut state, nogood_handle),
            "the nogood is the reason of [x != 3], [x != 4], [x != 6], ... on the trail, \
             but it is reported as not propagating"
        );
    }

    fn is_propagating(
        state: &mut State,
        nogood_handle: crate::state::PropagatorHandle<NogoodPropagator>,
    ) -> bool {
        let (nogood_propagator, context) = state.get_propagator_mut_with_context(nogood_handle);
        let nogood_propagator: &mut NogoodPropagator =
            nogood_propagator.expect("the handle refers to the nogood propagator");
        let id = nogood_propagator
            .nogood_predicates
            .nogoods_ids()
            .next()
            .expect("one nogood was added");
        let stored = nogood_propagator.nogood_predicates.get_nogood(id).to_vec();
        nogood_propagator.propagation_mode.is_nogood_propagating(
            nogood_propagator.handle,
            &stored,
            context.assignments,
            context.reason_store,
            id,
            context.notification_engine,
        )
    }
    /// A nogood added from the model is semantically minimised before it is stored; extended
    /// nogood propagation relies on this. This should also hold when the original nogood is kept
    /// for the proof (with the `check-propagations` feature).
    ///
    /// Nogood: [x >= 3] /\ [x != 3] /\ [y == 1], which is minimised to [x >= 4] /\ [y == 1].
    /// After [y == 1], extended nogood propagation should propagate [x <= 3].
    #[test]
    fn non_minimal_nogood_from_the_model_is_minimised_under_extended_propagation() {
        let mut state = State::default();
        let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
            0,
            LearningOptions::default(),
            PropagationMode::ExtendedNogoodPropagation,
            Priority::High,
        ));
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(0, 1, None);

        let nogood = vec![predicate!(x >= 3), predicate!(x != 3), predicate!(y == 1)];
        let constraint_tag = state.new_constraint_tag();
        let inference_code = state.add_inference_checker(
            constraint_tag,
            NogoodLabel,
            NogoodChecker {
                nogood: nogood.clone().into(),
            },
        );
        let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
        nogood_propagator
            .expect("the handle refers to the nogood propagator")
            .add_nogood(nogood, inference_code, &mut context);
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state
            .post(predicate!(y == 1))
            .expect("the value is in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        assert_eq!(state.upper_bound(x), 3);
        assert!((0..=3).all(|value| state.contains(x, value)));
    }

    /// Adds the nogood `[x >= 2] /\ [x <= 8] /\ [x != 5] /\ [y == 1]` and posts `[y == 1]` at
    /// checkpoint 1, using interval predicates for runs of at least `min_run_length` values.
    ///
    /// Extended nogood propagation then removes the runs `[2, 4]` and `[6, 8]` from `x`.
    fn propagate_nogood_with_runs(min_run_length: usize) -> (State, DomainId, DomainId) {
        let mut state = State::default();
        let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
            0,
            LearningOptions {
                interval_predicate_min_run_length: Some(min_run_length),
                ..Default::default()
            },
            PropagationMode::ExtendedNogoodPropagation,
            Priority::High,
        ));
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(0, 1, None);

        let nogood = vec![
            predicate!(x >= 2),
            predicate!(x <= 8),
            predicate!(x != 5),
            predicate!(y == 1),
        ];
        let constraint_tag = state.new_constraint_tag();
        let inference_code = state.add_inference_checker(
            constraint_tag,
            NogoodLabel,
            NogoodChecker {
                nogood: nogood.clone().into(),
            },
        );
        let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
        nogood_propagator
            .expect("the handle refers to the nogood propagator")
            .add_nogood(nogood, inference_code, &mut context);
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state
            .post(predicate!(y == 1))
            .expect("the value is in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        (state, x, y)
    }

    /// Returns whether the provided interval predicate was posted, i.e., whether it is explicitly
    /// set to true by a trail entry.
    fn is_posted(state: &State, predicate: crate::predicates::Predicate) -> bool {
        state
            .assignments
            .get_trail_position(&predicate)
            .is_some_and(|position| {
                state
                    .assignments
                    .get_trail_entry(position)
                    .covers(predicate)
            })
    }

    #[test]
    fn extended_propagation_removes_runs_with_interval_predicates() {
        let (mut state, x, y) = propagate_nogood_with_runs(2);

        for (lower_bound, upper_bound) in [(2, 4), (6, 8)] {
            let not_in_run =
                state
                    .assignments
                    .not_in_interval_predicate(x, lower_bound, upper_bound);
            assert!(is_posted(&state, not_in_run));

            // The explanation consists of the predicates over the other variables.
            let mut reason = vec![];
            let _ = state.get_propagation_reason(not_in_run, &mut reason, CurrentNogood::empty());
            assert!(!reason.is_empty());
            assert!(reason.iter().all(|predicate| predicate.get_domain() == y));

            // The removed values are explained by the interval predicate.
            let mut reason = vec![];
            let inference_code = state.get_propagation_reason(
                predicate!(x != lower_bound),
                &mut reason,
                CurrentNogood::empty(),
            );
            assert!(inference_code.is_none());
            assert_eq!(reason, vec![not_in_run]);
        }

        assert!(
            (0..=10).all(|value| state.contains(x, value) == [0, 1, 5, 9, 10].contains(&value))
        );
    }

    #[test]
    fn extended_propagation_removes_short_runs_value_by_value() {
        let (state, x, _) = propagate_nogood_with_runs(4);

        assert!(
            state
                .assignments
                .trail
                .iter()
                .all(|entry| entry.interval_id.is_none())
        );
        assert!(
            (0..=10).all(|value| state.contains(x, value) == [0, 1, 5, 9, 10].contains(&value))
        );
    }

    /// An exception which is already true when the nogood propagates should still split the
    /// runs: `[x not in [2, 8]]` would not be explained by the predicates over the other
    /// variables, since the nogood does not exclude `x = 5`.
    #[test]
    fn satisfied_exception_splits_runs() {
        let mut state = State::default();
        let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
            0,
            LearningOptions {
                interval_predicate_min_run_length: Some(2),
                ..Default::default()
            },
            PropagationMode::ExtendedNogoodPropagation,
            Priority::High,
        ));
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(0, 1, None);

        let nogood = vec![
            predicate!(x >= 2),
            predicate!(x <= 8),
            predicate!(x != 5),
            predicate!(y == 1),
        ];
        let constraint_tag = state.new_constraint_tag();
        let inference_code = state.add_inference_checker(
            constraint_tag,
            NogoodLabel,
            NogoodChecker {
                nogood: nogood.clone().into(),
            },
        );
        let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
        nogood_propagator
            .expect("the handle refers to the nogood propagator")
            .add_nogood(nogood, inference_code, &mut context);
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state.post(predicate!(x != 5)).expect("in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state.post(predicate!(y == 1)).expect("in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        for (lower_bound, upper_bound) in [(2, 4), (6, 8)] {
            let not_in_run =
                state
                    .assignments
                    .not_in_interval_predicate(x, lower_bound, upper_bound);
            assert!(is_posted(&state, not_in_run));
        }
        let not_in_both_runs = state.assignments.not_in_interval_predicate(x, 2, 8);
        assert!(!is_posted(&state, not_in_both_runs));
    }

    /// Adds the provided nogood (which can contain interval predicates over `x`) at the root,
    /// makes `[y == 1]` true and returns the remaining domain of `x`.
    fn domain_after_propagating_interval_nogood(
        create_nogood: impl FnOnce(&mut State, DomainId, DomainId) -> Vec<crate::predicates::Predicate>,
    ) -> Vec<i32> {
        let mut state = State::default();
        let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
            0,
            LearningOptions::default(),
            PropagationMode::ExtendedNogoodPropagation,
            Priority::High,
        ));
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(0, 1, None);

        let nogood = create_nogood(&mut state, x, y);
        let constraint_tag = state.new_constraint_tag();
        let inference_code = state.add_inference_checker(
            constraint_tag,
            NogoodLabel,
            NogoodChecker {
                nogood: nogood
                    .iter()
                    .flat_map(|&predicate| state.assignments.expand_interval_predicate(predicate))
                    .collect::<Vec<_>>()
                    .into(),
            },
        );
        let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
        nogood_propagator
            .expect("the handle refers to the nogood propagator")
            .add_nogood(nogood, inference_code, &mut context);
        state.propagate_to_fixed_point().expect("no conflict");

        state.new_checkpoint();
        let _ = state.post(predicate!(y == 1)).expect("in the domain");
        state.propagate_to_fixed_point().expect("no conflict");

        (0..=10).filter(|&value| state.contains(x, value)).collect()
    }

    #[test]
    fn extended_propagation_excludes_not_in_interval_predicates() {
        let domain = domain_after_propagating_interval_nogood(|state, x, y| {
            vec![
                predicate!(y == 1),
                state.assignments.not_in_interval_predicate(x, 3, 5),
                predicate!(x >= 2),
                predicate!(x <= 8),
            ]
        });
        assert_eq!(domain, vec![0, 1, 3, 4, 5, 9, 10]);
    }

    #[test]
    fn extended_propagation_restricts_to_in_interval_predicates() {
        let domain = domain_after_propagating_interval_nogood(|state, x, y| {
            vec![
                predicate!(y == 1),
                !state.assignments.not_in_interval_predicate(x, 3, 6),
                predicate!(x != 4),
            ]
        });
        assert_eq!(domain, vec![0, 1, 2, 4, 7, 8, 9, 10]);
    }

    #[test]
    fn extended_propagation_with_only_not_in_interval_predicates_propagates_bounds() {
        let domain = domain_after_propagating_interval_nogood(|state, x, y| {
            vec![
                predicate!(y == 1),
                state.assignments.not_in_interval_predicate(x, 3, 5),
                state.assignments.not_in_interval_predicate(x, 7, 8),
            ]
        });
        assert_eq!(domain, vec![3, 4, 5, 7, 8]);
    }

    #[test]
    fn extended_propagation_ignores_excluded_intervals_outside_of_the_bounds() {
        let domain = domain_after_propagating_interval_nogood(|state, x, y| {
            vec![
                predicate!(y == 1),
                state.assignments.not_in_interval_predicate(x, 7, 9),
                predicate!(x <= 5),
            ]
        });
        assert_eq!(domain, vec![6, 7, 8, 9, 10]);
    }

    #[test]
    fn extended_propagation_takes_equality_predicates_into_account() {
        let domain = domain_after_propagating_interval_nogood(|state, x, y| {
            vec![
                predicate!(y == 1),
                predicate!(x == 4),
                state.assignments.not_in_interval_predicate(x, 6, 8),
            ]
        });
        assert_eq!(domain, vec![0, 1, 2, 3, 5, 6, 7, 8, 9, 10]);
    }
}
