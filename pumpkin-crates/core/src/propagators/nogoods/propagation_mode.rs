use crate::basic_types::PredicateId;
use crate::containers::HashSet;
use crate::containers::KeyedVec;
use crate::engine::Assignments;
use crate::engine::Lbd;
use crate::engine::Reason;
use crate::engine::notifications::NotificationEngine;
use crate::engine::reason::ReasonStore;
use crate::predicates::Predicate;
use crate::proof::InferenceCode;
use crate::propagation::PropagationContext;
use crate::propagation::ReadDomains;
use crate::propagators::nogoods::DomainDescription;
use crate::propagators::nogoods::NogoodId;
use crate::propagators::nogoods::NogoodInfo;
use crate::propagators::nogoods::NogoodPropagator;
use crate::propagators::nogoods::NogoodPropagatorStatistics;
use crate::propagators::nogoods::PropagationBuffer;
use crate::propagators::nogoods::Watcher;
use crate::propagators::nogoods::arena_allocator::ArenaAllocator;
use crate::propagators::nogoods::arena_allocator::NogoodIndex;
use crate::pumpkin_assert_moderate;
#[cfg(feature = "check-propagations")]
use crate::pumpkin_assert_simple;
use crate::state::PropagationStatusCP;
use crate::state::PropagatorHandle;
use crate::variables::DomainId;

/// The type of propagation performed by the nogood propagator.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum PropagationMode {
    /// Uses the standard unit propagation.
    ///
    /// Unit propagation occurs under the following two conditions:
    ///  - There are no falsified predicates in the nogood.
    ///  - There is only a single unassigned predicate.
    ///
    /// If both of these conditions hold, then the unassigned predicate is propagated to be false.
    #[default]
    UnitPropagation,
    /// Uses the extended nogood propagation algorithm \[1\].
    ///
    /// Extended nogood propagation occurs under the following two conditions:
    ///  - There are no falsified predicates in the nogood.
    ///  - The only unassigned predicates reason over the same variable `x`.
    ///
    /// If both of these conditions hold, then the nogood represents a domain description of `x`.
    /// All of the values which would lead to all predicates in the nogood being false can be
    /// removed.
    ///
    /// Note that this approach subsumes unit propagation.
    ///
    /// # Bibliography
    /// - \[1\] I. Marijnissen, M. Flippo, and E. Demirović, ‘From Literals to Atomic Constraints:
    ///   Generalising Conflict-Driven Clause Learning for Constraint Programming’, in 32nd
    ///   International Conference on Principles and Practice of Constraint Programming (CP 2026),
    ///   2026, vol. 379, p. 42:1-42:21.
    ExtendedNogoodPropagation,
}

impl PropagationMode {
    /// Returns a [`WatcherProcessingStatus`] based on the [`Predicate`] pointed to by `index` in
    /// `nogood_predicates`.
    ///
    /// When using extended nogood propagation, the unassigned predicates over the domain of the
    /// 0-th predicate are added to `domain_description`; it should be reset at the start of the
    /// search for a new watcher. Note that the 0-th predicate is only replaced by a predicate over
    /// the same domain, so the description remains valid.
    pub(crate) fn process_potential_watcher(
        &self,
        context: &mut PropagationContext,
        nogood_predicates: &[PredicateId],
        index: usize,
        domain_description: &mut DomainDescription,
    ) -> WatcherProcessingStatus {
        match self {
            PropagationMode::ExtendedNogoodPropagation => {
                // In the case of CPIP nogoods, we split into cases dependent on the state of the
                // predicate which we are processing and on whether it reasons over the same domain
                // as the predicate for which we are finding a new watcher.
                let value = context.evaluate_predicate_id(nogood_predicates[index]);

                // A satisfied predicate can never be a new watcher, regardless of its domain.
                if value == Some(true) {
                    return WatcherProcessingStatus::Continue;
                }

                let zeroth_domain = domain_description.get_or_start(context, nogood_predicates);
                let predicate = context.get_predicate(nogood_predicates[index]);

                if predicate.get_domain() != zeroth_domain {
                    // If the predicate is unassigned or falsified and does not reason over the
                    // same domain as the 0-th predicate, then we have found a new watch.
                    WatcherProcessingStatus::FoundNewWatch
                } else if value == Some(false) {
                    // Otherwise, we have found a falsified predicate over the same domain, and we
                    // need to update the zero-th predicate with this predicate.
                    WatcherProcessingStatus::FalsifiedZeroth
                } else {
                    // The predicate is unassigned and reasons over the same domain, which is
                    // required in case extended nogood propagation takes place.
                    domain_description
                        .add_unassigned_predicate(nogood_predicates[index], predicate);
                    WatcherProcessingStatus::Continue
                }
            }
            PropagationMode::UnitPropagation => {
                // Standard case, we check whether the atomic constraint is not satisfied and
                // replace it if we have found such a predicate.
                if !context.is_predicate_id_satisfied(nogood_predicates[index]) {
                    WatcherProcessingStatus::FoundNewWatch
                } else {
                    WatcherProcessingStatus::Continue
                }
            }
        }
    }

    /// Computes from scratch whether extended nogood propagation can take place.
    pub fn can_perform_extended_nogood_propagation(
        &self,
        context: &mut PropagationContext,
        nogood_predicates: &[PredicateId],
    ) -> Option<DomainId> {
        // We find all of the unasssigned predicates and get their domains
        //
        // If there is a falsified predicate then we do not propagate; also,
        // if the nogood can be unit
        // propagated, then
        // we do not propagate
        let mut is_falsified = false;
        let mut num_unassigned = 0;
        let mut unassigned_domains = HashSet::new();
        for predicate_id in nogood_predicates.iter() {
            if context.is_predicate_id_falsified(*predicate_id) {
                is_falsified = true;
                break;
            } else if context.is_predicate_id_satisfied(*predicate_id) {
                continue;
            } else {
                num_unassigned += 1;
                let predicate = context.get_predicate(*predicate_id);
                let _ = unassigned_domains.insert(predicate.get_domain());
            }
        }

        (num_unassigned > 1 && !is_falsified && unassigned_domains.len() == 1)
            .then(|| *unassigned_domains.iter().next().unwrap())
    }

    /// Performs unit propagation or extended nogood propagation depending on what types of nogoods
    /// are being learned.
    ///
    /// Note that this method does *not* check whether the propagation conditions have been met.
    #[allow(
        clippy::too_many_arguments,
        reason = "shares the state of the extended nogood propagation"
    )]
    pub(crate) fn perform_propagation(
        &self,
        context: &mut PropagationContext,
        nogood_predicates: &[PredicateId],
        inference_code: &InferenceCode,
        nogood_id: NogoodId,
        statistics: &mut NogoodPropagatorStatistics,
        domain_description: &mut DomainDescription,
        interval_predicate_min_run_length: Option<usize>,
    ) -> PropagationStatusCP {
        match self {
            PropagationMode::ExtendedNogoodPropagation => {
                let propagated_domain = context.get_predicate(nogood_predicates[0]).get_domain();
                NogoodPropagator::extended_nogood_propagation(
                    context,
                    nogood_predicates,
                    propagated_domain,
                    inference_code,
                    statistics,
                    Some(nogood_id),
                    domain_description,
                    interval_predicate_min_run_length,
                )?;
            }
            PropagationMode::UnitPropagation => {
                statistics.num_unit_propagations += 1;

                // There are two scenarios:
                // nogood[0] is unassigned -> propagate the predicate to false
                // nogood[0] is assigned true -> conflict.
                let reason = Reason::DynamicLazy(nogood_id.id as u64);

                let predicate = !context.get_predicate(nogood_predicates[0]);
                let result = context.post(predicate, reason);
                // If the propagation lead to a conflict.
                if let Err(e) = result {
                    return Err(e.into());
                }
            }
        }

        Ok(())
    }

    /// Returns whether the provided `nogood` can be added as a permanent nogood (i.e., whether it
    /// would propagate at the root level).
    pub(crate) fn can_be_added_as_permanent(
        &self,
        context: &PropagationContext,
        nogood: &[Predicate],
    ) -> bool {
        // We treat unit nogoods in a special way by adding it as a permanent nogood at the
        // root-level; this is essentially the same as adding a predicate at the root level
        if nogood.len() == 1 {
            pumpkin_assert_moderate!(
                context.get_checkpoint() == 0,
                "A unit nogood should have backtracked to the root-level"
            );
            return true;
        }
        match self {
            PropagationMode::ExtendedNogoodPropagation => {
                // We maintain the invariant that the first two predicates in a learned clause
                // point to different variables; if this does not hold, then it is a "unit" nogood.
                //
                // Note that this is checked first since the predicates of a "unit" nogood are
                // unassigned after backtracking to the root-level.
                if nogood[0].get_domain() == nogood[1].get_domain() {
                    pumpkin_assert_moderate!(
                        context.get_checkpoint() == 0,
                        "A unit nogood should have backtracked to the root-level"
                    );
                    return true;
                }

                pumpkin_assert_moderate!(
                    context.get_checkpoint_for_predicate(nogood[1]).unwrap()
                        >= nogood
                            .iter()
                            .skip(2)
                            .filter(|predicate| predicate.get_domain() != nogood[0].get_domain())
                            .map(|predicate| context
                                .get_checkpoint_for_predicate(*predicate)
                                .unwrap())
                            .max()
                            .unwrap_or(0),
                );
            }
            PropagationMode::UnitPropagation => {}
        }

        false
    }

    /// Calculates the LBD.
    pub(crate) fn calculate_lbd(
        &self,
        context: &PropagationContext,
        nogood: &[Predicate],
        lbd_helper: &mut Lbd,
    ) -> u32 {
        match self {
            PropagationMode::ExtendedNogoodPropagation => lbd_helper.compute_lbd(
                &nogood
                    .iter()
                    .filter(|predicate| context.evaluate_predicate(**predicate).is_some())
                    .copied()
                    .collect::<Vec<_>>(),
                context,
            ),
            PropagationMode::UnitPropagation => {
                // Skip the zero-th predicate since it is unassigned,
                // but will be assigned at the level of the predicate at index one.
                lbd_helper.compute_lbd(&nogood[1..], context)
            }
        }
    }

    /// Determines whether the nogood (pointed to by `id`) is propagating using the following
    /// reasoning:
    ///
    /// - The predicate at position 0 is falsified; this is one of the conventions of the nogood
    ///   propagator
    /// - The reason for the predicate is the nogood propagator
    pub(crate) fn is_nogood_propagating(
        &self,
        handle: PropagatorHandle<NogoodPropagator>,
        nogood: &[PredicateId],
        assignments: &Assignments,
        reason_store: &ReasonStore,
        id: NogoodId,
        notification_engine: &mut NotificationEngine,
    ) -> bool {
        match self {
            PropagationMode::ExtendedNogoodPropagation => {
                // The nogood can be propagating if all of the predicates which are not true are
                // over a single variable (i.e., the propagated variable).
                //
                // Note that the propagated variable is not necessarily the variable of the
                // predicate at position 0; when a predicate over the propagated variable becomes
                // true, the watchers can be updated such that a predicate over another variable is
                // placed at position 0.
                let mut propagated_domain = None;
                for predicate_id in nogood {
                    if notification_engine.evaluate_predicate_id(*predicate_id, assignments)
                        == Some(true)
                    {
                        continue;
                    }

                    let domain = notification_engine
                        .get_predicate(*predicate_id)
                        .get_domain();
                    if *propagated_domain.get_or_insert(domain) != domain {
                        return false;
                    }
                }
                true
            }
            PropagationMode::UnitPropagation => {
                if notification_engine.is_predicate_id_falsified(nogood[0], assignments) {
                    let trail_position = assignments
                        .get_trail_position(&!notification_engine.get_predicate(nogood[0]))
                        .unwrap();
                    let trail_entry = assignments.get_trail_entry(trail_position);
                    if let Some(reason_ref) = trail_entry.reason {
                        let propagator_id = reason_store.get_propagator(reason_ref);
                        let code = reason_store.get_lazy_code(reason_ref);

                        // We check whether the predicate was propagated by the nogood propagator
                        // first
                        let propagated_by_nogood_propagator =
                            propagator_id == handle.propagator_id();
                        // Then we check whether the lazy reason for the propagation was this
                        // particular nogood
                        let code_matches_id = code.is_none() || *code.unwrap() == id.id as u64;
                        return propagated_by_nogood_propagator && code_matches_id;
                    }
                }
                false
            }
        }
    }

    /// Adds the provided nogood to the nogood database as a permanent nogood (i.e., it cannot be
    /// removed by nogood database management).
    #[allow(
        clippy::too_many_arguments,
        reason = "Cannot take the nogood propagator; could be refactored in the future"
    )]
    #[allow(unused, reason = "Used when using feature flag")]
    pub(crate) fn add_permanent_nogood_non_unit(
        &self,
        nogood: Vec<Predicate>,
        input_nogood: &[Predicate],
        inference_code: InferenceCode,
        context: &mut PropagationContext<'_>,
        nogood_predicates: &mut ArenaAllocator,
        nogood_info: &mut KeyedVec<NogoodIndex, NogoodInfo>,
        inference_codes: &mut KeyedVec<NogoodIndex, InferenceCode>,
        watch_lists: &mut KeyedVec<PredicateId, Vec<Watcher>>,
        statistics: &NogoodPropagatorStatistics,
        propagation_buffer: &mut PropagationBuffer,
    ) {
        #[cfg(feature = "check-propagations")]
        let mut nogood = input_nogood
            .iter()
            .map(|predicate| context.get_id(*predicate))
            .collect::<Vec<_>>();

        #[cfg(not(feature = "check-propagations"))]
        let mut nogood = nogood
            .iter()
            .map(|predicate| context.get_id(*predicate))
            .collect::<Vec<_>>();

        // A watcher is only notified when its predicate becomes true, so the watchers must be
        // placed on predicates which are not yet true. The preprocessed nogood contains no true
        // predicates, but the input nogood can contain predicates which are true at the root.
        // Therefore, we move the first two predicates which are not true to the front.
        #[cfg(feature = "check-propagations")]
        {
            let mut num_watchable = 0;
            for index in 0..nogood.len() {
                if num_watchable == 2 {
                    break;
                }
                if !context.is_predicate_id_satisfied(nogood[index]) {
                    nogood.swap(num_watchable, index);
                    num_watchable += 1;
                }
            }

            pumpkin_assert_simple!(
                !context.is_predicate_id_satisfied(nogood[0])
                    && !context.is_predicate_id_satisfied(nogood[1]),
                "the watched predicates of a nogood should not be true"
            );
        }

        match self {
            PropagationMode::ExtendedNogoodPropagation => {
                // We try to find a predicate with a different domain than the 0-th predicate;
                // this is the invariant that we maintain for the watchers. The predicate should
                // also not be true, which can only happen for the input nogood.
                let other = nogood.iter().position(|&predicate_id| {
                    context.get_predicate(predicate_id).get_domain()
                        != context.get_predicate(nogood[0]).get_domain()
                        && (cfg!(not(feature = "check-propagations"))
                            || !context.is_predicate_id_satisfied(predicate_id))
                });

                let first_domain = context.get_predicate(nogood[0]).get_domain();

                if let Some(position) = other {
                    // If we can find predicate which reasons over a different domain than the
                    // 0th, then we proceed to add watchers
                    nogood.swap(1, position);

                    // Add the nogood to the database.
                    //
                    // Currently we always allocate a fresh ID
                    let nogood_id = nogood_predicates.insert(nogood);
                    let _ = nogood_info.push(NogoodInfo::new_permanent_nogood_info());
                    let _ = inference_codes.push(inference_code);

                    let watcher = Watcher {
                        nogood_id,
                        cached_predicate: nogood_predicates.get_nogood(nogood_id)[0],
                    };

                    NogoodPropagator::add_watcher(
                        context,
                        nogood_predicates.get_nogood(nogood_id)[0],
                        watcher,
                        watch_lists,
                    );

                    NogoodPropagator::add_watcher(
                        context,
                        nogood_predicates.get_nogood(nogood_id)[1],
                        watcher,
                        watch_lists,
                    );
                } else {
                    // Otherwise, we treat it as a "unit" nogood and we perform propagation and
                    // then do not add the nogood to the database.
                    propagation_buffer.buffer_extended_nogood_propagation(nogood, inference_code);
                }
            }
            PropagationMode::UnitPropagation => {
                // Add the nogood to the database.
                //
                // Currently we always allocate a fresh ID
                let nogood_id = nogood_predicates.insert(nogood);
                let _ = nogood_info.push(NogoodInfo::new_permanent_nogood_info());
                let _ = inference_codes.push(inference_code);

                let watcher = Watcher {
                    nogood_id,
                    cached_predicate: nogood_predicates.get_nogood(nogood_id)[0],
                };

                NogoodPropagator::add_watcher(
                    context,
                    nogood_predicates.get_nogood(nogood_id)[0],
                    watcher,
                    watch_lists,
                );
                NogoodPropagator::add_watcher(
                    context,
                    nogood_predicates.get_nogood(nogood_id)[1],
                    watcher,
                    watch_lists,
                );
            }
        }
    }
}

/// The result of [`PropagationMode::process_potential_watcher`] indicating what should happen to
/// the watchers of the nogood.
#[derive(Debug, Clone, Copy)]
pub(crate) enum WatcherProcessingStatus {
    /// No new watcher has been found, we should simply move to the next potential watcher.
    Continue,
    /// A new watcher has been found and it can replace the satisfied watcher.
    FoundNewWatch,
    /// **Only applicable when learning CPIP nogoods** - Indicates that a [`Predicate`] reasoning
    /// over the same variable as the other watcher (i.e., the watcher for which a new watcher
    /// is currently *not* being looked for) has been found which is falsified.
    ///
    /// This return value ensures that the watcher at index 0 is replaced with the currently
    /// processed predicate.
    FalsifiedZeroth,
}
