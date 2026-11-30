use std::cmp::max;
use std::cmp::min;
use std::rc::Rc;

use pumpkin_core::asserts::pumpkin_assert_advanced;
use pumpkin_core::asserts::pumpkin_assert_extreme;
use pumpkin_core::asserts::pumpkin_assert_simple;
use pumpkin_core::predicate;
use pumpkin_core::predicates::Predicate;
use pumpkin_core::predicates::PropositionalConjunction;
use pumpkin_core::proof::InferenceCode;
use pumpkin_core::propagation::Domains;
use pumpkin_core::propagation::PropagationContext;
use pumpkin_core::propagation::ReadDomains;
use pumpkin_core::state::EmptyDomainConflict;
use pumpkin_core::state::PropagatorConflict;
use pumpkin_core::variables::IntegerVariable;

use super::CumulativeExplanationType;
use super::explanations::big_step::create_big_step_conflict_explanation;
use super::explanations::big_step::create_big_step_propagation_explanation;
use super::explanations::create_predicate_propagating_task_lower_bound_propagation;
use super::explanations::create_predicate_propagating_task_upper_bound_propagation;
use super::explanations::naive::create_naive_conflict_explanation;
use super::explanations::naive::create_naive_propagation_explanation;
use super::explanations::pointwise::create_pointwise_conflict_explanation;
use super::explanations::pointwise::create_pointwise_propagation_explanation;
use crate::cumulative::ResourceProfile;
use crate::cumulative::Task;
use crate::propagators::cumulative::time_table::explanations::pointwise;

/// Structure for handling the creation of propagations and their explanations.
pub(crate) struct CumulativePropagationHandler {
    /// The type of explanation which is used
    explanation_type: CumulativeExplanationType,
    inference_code: InferenceCode,
}

fn check_explanation(
    explained_predicate: Predicate,
    explanation: &PropositionalConjunction,
    context: Domains,
) -> bool {
    let all_predicates_hold = explanation.iter().all(|&predicate| {
        context
            .evaluate_predicate(predicate)
            .is_some_and(|value| value)
    });
    if !all_predicates_hold {
        eprintln!(
            "Not all predicates hold in the explanation {explanation:?} -> {explained_predicate:?}"
        )
    }
    let at_least_one_element_from_current_level = explanation.iter().any(|&predicate| {
        context.get_checkpoint_for_predicate(predicate).unwrap() == context.get_checkpoint()
    });
    if !at_least_one_element_from_current_level {
        eprintln!(
            "At least one predicate in the explanation {explanation:?} -> {explained_predicate:?} should be from the current decision level {}\n{:?}",
            context.get_checkpoint(),
            explanation
                .iter()
                .map(|&predicate| context.get_checkpoint_for_predicate(predicate).unwrap())
                .collect::<Vec<_>>()
        )
    }

    all_predicates_hold && at_least_one_element_from_current_level
}

impl CumulativePropagationHandler {
    pub(crate) fn new(
        explanation_type: CumulativeExplanationType,
        inference_code: InferenceCode,
    ) -> Self {
        Self {
            explanation_type,
            inference_code,
        }
    }

    /// Propagates the lower-bound of the `propagating_task` to not conflict with all of the
    /// `profiles` anymore.
    pub(crate) fn propagate_chain_of_lower_bounds_with_explanations<Var>(
        &self,
        context: &mut PropagationContext,
        profiles: &[&ResourceProfile<Var>],
        propagating_task: &Rc<Task<Var>>,
        capacity: i32,
    ) -> Result<(), EmptyDomainConflict>
    where
        Var: IntegerVariable + 'static,
    {
        pumpkin_assert_simple!(!profiles.is_empty());
        match self.explanation_type {
            CumulativeExplanationType::Naive | CumulativeExplanationType::BigStep => {
                let mut full_explanation = PropositionalConjunction::default();

                for profile in profiles {
                    match self.explanation_type {
                        CumulativeExplanationType::Naive => {
                            let explanation = create_naive_propagation_explanation(
                                profile,
                                context.domains(),
                                capacity,
                                propagating_task.resource_usage,
                            );
                            full_explanation =
                                full_explanation.extend_and_remove_duplicates(explanation)
                        }
                        CumulativeExplanationType::BigStep => {
                            let explanation = create_big_step_propagation_explanation(
                                profile,
                                capacity,
                                propagating_task.resource_usage,
                            );
                            full_explanation =
                                full_explanation.extend_and_remove_duplicates(explanation);
                        }
                        CumulativeExplanationType::Pointwise => {
                            unreachable!(
                                "At the moment, we do not store the profile explanation for the pointwise explanation since it consists of multiple explanations"
                            )
                        }
                    }
                }

                full_explanation.push(create_predicate_propagating_task_lower_bound_propagation(
                    self.explanation_type,
                    context.domains(),
                    propagating_task,
                    profiles[0],
                    None,
                ));

                let predicate =
                    predicate![propagating_task.start_variable > profiles[profiles.len() - 1].end];
                pumpkin_assert_extreme!(check_explanation(
                    predicate,
                    &full_explanation,
                    context.domains()
                ));
                context.post(predicate, (full_explanation, &self.inference_code))
            }
            CumulativeExplanationType::Pointwise => {
                pointwise::propagate_lower_bounds_with_pointwise_explanations(
                    context,
                    profiles,
                    propagating_task,
                    &self.inference_code,
                    capacity,
                )
            }
        }
    }

    /// Propagates the upper-bound of the `propagating_task` to not conflict with all of the
    /// `profiles` anymore.
    pub(crate) fn propagate_chain_of_upper_bounds_with_explanations<Var>(
        &self,
        context: &mut PropagationContext,
        profiles: &[&ResourceProfile<Var>],
        propagating_task: &Rc<Task<Var>>,
        capacity: i32,
    ) -> Result<(), EmptyDomainConflict>
    where
        Var: IntegerVariable + 'static,
    {
        pumpkin_assert_simple!(!profiles.is_empty());

        match self.explanation_type {
            CumulativeExplanationType::Naive | CumulativeExplanationType::BigStep => {
                let mut full_explanation = PropositionalConjunction::default();

                for profile in profiles {
                    match self.explanation_type {
                        CumulativeExplanationType::Naive => {
                            let explanation = create_naive_propagation_explanation(
                                profile,
                                context.domains(),
                                capacity,
                                propagating_task.resource_usage,
                            );

                            full_explanation = full_explanation
                                .extend_and_remove_duplicates(explanation.into_iter());
                        }
                        CumulativeExplanationType::BigStep => {
                            let explanation = create_big_step_propagation_explanation(
                                profile,
                                capacity,
                                propagating_task.resource_usage,
                            );
                            full_explanation = full_explanation
                                .extend_and_remove_duplicates(explanation.into_iter());
                        }
                        CumulativeExplanationType::Pointwise => {
                            unreachable!(
                                "At the moment, we do not store the profile explanation for the pointwise explanation since it consists of multiple explanations"
                            )
                        }
                    }
                }

                full_explanation.push(create_predicate_propagating_task_upper_bound_propagation(
                    self.explanation_type,
                    context.domains(),
                    propagating_task,
                    profiles[profiles.len() - 1],
                    None,
                ));

                let predicate = predicate![
                    propagating_task.start_variable
                        <= profiles[0].start - propagating_task.processing_time
                ];
                pumpkin_assert_extreme!(check_explanation(
                    predicate,
                    &full_explanation,
                    context.domains()
                ));
                context.post(predicate, (full_explanation, &self.inference_code))
            }
            CumulativeExplanationType::Pointwise => {
                pointwise::propagate_upper_bounds_with_pointwise_explanations(
                    context,
                    profiles,
                    propagating_task,
                    &self.inference_code,
                    capacity,
                )
            }
        }
    }

    /// Propagates the lower-bound of the `propagating_task` to not conflict with `profile` anymore.
    pub(crate) fn propagate_lower_bound_with_explanations<Var>(
        &self,
        context: &mut PropagationContext,
        profile: &ResourceProfile<Var>,
        propagating_task: &Rc<Task<Var>>,
        capacity: i32,
    ) -> Result<(), EmptyDomainConflict>
    where
        Var: IntegerVariable + 'static,
    {
        pumpkin_assert_advanced!(
            context.lower_bound(&propagating_task.start_variable) < profile.end + 1
        );

        match self.explanation_type {
            CumulativeExplanationType::Naive | CumulativeExplanationType::BigStep => {
                // We use the same procedure for the explanation using naive and bigstep, note that
                // `create_profile_explanation` and
                // `create_predicate_propagating_task_lower_bound_propagation` both use the
                // explanation type to create the explanations.
                let explanation =
                    self.create_profile_explanation(context, profile, capacity, propagating_task);
                let lower_bound_predicate_propagating_task =
                    create_predicate_propagating_task_lower_bound_propagation(
                        self.explanation_type,
                        context.domains(),
                        propagating_task,
                        profile,
                        None,
                    );
                let predicate = predicate![propagating_task.start_variable > profile.end];
                let mut reason = explanation;
                reason.push(lower_bound_predicate_propagating_task);

                pumpkin_assert_extreme!(check_explanation(predicate, &reason, context.domains()));

                context.post(predicate, (reason, &self.inference_code))
            }
            CumulativeExplanationType::Pointwise => {
                pointwise::propagate_lower_bounds_with_pointwise_explanations(
                    context,
                    &[profile],
                    propagating_task,
                    &self.inference_code,
                    capacity,
                )
            }
        }
    }

    /// Propagates the upper-bound of the `propagating_task` to not conflict with `profile` anymore.
    pub(crate) fn propagate_upper_bound_with_explanations<Var>(
        &self,
        context: &mut PropagationContext,
        profile: &ResourceProfile<Var>,
        propagating_task: &Rc<Task<Var>>,
        capacity: i32,
    ) -> Result<(), EmptyDomainConflict>
    where
        Var: IntegerVariable + 'static,
    {
        pumpkin_assert_advanced!(
            context.upper_bound(&propagating_task.start_variable)
                > profile.start - propagating_task.processing_time
        );

        match self.explanation_type {
            CumulativeExplanationType::Naive | CumulativeExplanationType::BigStep => {
                // We use the same procedure for the explanation using naive and bigstep, note that
                // `create_profile_explanation` and
                // `create_predicate_propagating_task_upper_bound_propagation` both use the
                // explanation type to create the explanations.
                let explanation =
                    self.create_profile_explanation(context, profile, capacity, propagating_task);
                let upper_bound_predicate_propagating_task =
                    create_predicate_propagating_task_upper_bound_propagation(
                        self.explanation_type,
                        context.domains(),
                        propagating_task,
                        profile,
                        None,
                    );
                let predicate = predicate![
                    propagating_task.start_variable
                        <= profile.start - propagating_task.processing_time
                ];
                let mut reason = explanation;
                reason.push(upper_bound_predicate_propagating_task);

                pumpkin_assert_extreme!(check_explanation(predicate, &reason, context.domains()));

                context.post(predicate, (reason, &self.inference_code))
            }
            CumulativeExplanationType::Pointwise => {
                pointwise::propagate_upper_bounds_with_pointwise_explanations(
                    context,
                    &[profile],
                    propagating_task,
                    &self.inference_code,
                    capacity,
                )
            }
        }
    }

    /// Propagates a hole in the domain; note that this explanation does not contain any of the
    /// bounds of `propagating_task`.
    pub(crate) fn propagate_holes_in_domain<Var>(
        &self,
        context: &mut PropagationContext,
        profile: &ResourceProfile<Var>,
        propagating_task: &Rc<Task<Var>>,
        capacity: i32,
    ) -> Result<(), EmptyDomainConflict>
    where
        Var: IntegerVariable + 'static,
    {
        // We go through all of the time-points which cause `task` to overlap
        // with the resource profile

        // There are two options for determining the lowest value to remove from
        // the domain:
        // - We remove all time-points from `profile.start - duration + 1` (i.e. the earliest
        //   time-point such that `task` necessarily overlaps with the profile).
        // - It could be the case that the lower-bound is larger than the previous earliest
        //   time-point in which case we simply start from the lower-bound of the task.
        let lower_bound_removed_time_points = max(
            context.lower_bound(&propagating_task.start_variable),
            profile.start - propagating_task.processing_time + 1,
        );

        // There are also two options for determine the highest value to remove
        // from the domain:
        // - We remove all time-points up-and-until the end of the profile (i.e. the latest
        //   time-point which would result in the `task` overlapping with the profile)
        // - It could be the case that the upper-bound is smaller than the previous later time-point
        //   in case we remove all time-points up-and-until the upper-bound of the task.
        let upper_bound_removed_time_points = min(
            context.upper_bound(&propagating_task.start_variable),
            profile.end,
        );

        match self.explanation_type {
            CumulativeExplanationType::Naive | CumulativeExplanationType::BigStep => {
                // We use the same procedure for the explanation using naive and bigstep, note
                // that `create_profile_explanation` uses the explanation type to create the
                // explanations.
                //
                // This explanation does not depend on the removed time-point, so all of the
                // time-points are removed at once using the same explanation.
                //
                // If all of the time-points have already been removed, then we do not need to
                // create the explanation.
                if !context.contains_any_in_range(
                    &propagating_task.start_variable,
                    lower_bound_removed_time_points,
                    upper_bound_removed_time_points,
                ) {
                    return Ok(());
                }

                let explanation =
                    self.create_profile_explanation(context, profile, capacity, propagating_task);
                // The explanation is checked for every time-point which is removed (i.e., which is
                // still in the domain).
                pumpkin_assert_extreme!({
                    let mut explanation_is_valid = true;
                    for time_point in
                        lower_bound_removed_time_points..=upper_bound_removed_time_points
                    {
                        if context.contains(&propagating_task.start_variable, time_point) {
                            explanation_is_valid &= check_explanation(
                                predicate![propagating_task.start_variable != time_point],
                                &explanation,
                                context.domains(),
                            );
                        }
                    }
                    explanation_is_valid
                });
                context.remove_range(
                    &propagating_task.start_variable,
                    lower_bound_removed_time_points,
                    upper_bound_removed_time_points,
                    (explanation, &self.inference_code),
                )?;
            }
            CumulativeExplanationType::Pointwise => {
                // A pointwise explanation explains that `propagating_task` cannot overlap with a
                // single time-point `t` of the profile; this means that it explains the removal
                // of all start times in `[t - processing_time + 1, t]`.
                //
                // We therefore split the time-points to remove into chunks of at most
                // `processing_time` consecutive time-points, which are each removed at once using
                // a single explanation point. Going from left to right, for a chunk starting at
                // `chunk_start`, we pick the latest explanation point which still explains
                // `chunk_start` (i.e., `chunk_start + processing_time - 1`), unless this is after
                // the end of the profile.
                //
                // Note that the explanation point is always in the profile, since
                // `chunk_start >= profile.start - processing_time + 1`.
                pumpkin_assert_simple!(propagating_task.processing_time > 0);

                let mut chunk_start = lower_bound_removed_time_points;
                while chunk_start <= upper_bound_removed_time_points {
                    let explanation_point = min(
                        chunk_start + propagating_task.processing_time - 1,
                        profile.end,
                    );
                    let chunk_end = min(explanation_point, upper_bound_removed_time_points);

                    // If all of the time-points in this chunk have already been removed, then we
                    // do not need to create the explanation.
                    if !context.contains_any_in_range(
                        &propagating_task.start_variable,
                        chunk_start,
                        chunk_end,
                    ) {
                        chunk_start = chunk_end + 1;
                        continue;
                    }

                    let explanation: PropositionalConjunction =
                        create_pointwise_propagation_explanation(
                            explanation_point,
                            profile,
                            capacity,
                            propagating_task.resource_usage,
                        )
                        .collect();
                    // The explanation is checked for every time-point which is removed (i.e.,
                    // which is still in the domain).
                    pumpkin_assert_extreme!({
                        let mut explanation_is_valid = true;
                        for time_point in chunk_start..=chunk_end {
                            if context.contains(&propagating_task.start_variable, time_point) {
                                explanation_is_valid &= check_explanation(
                                    predicate![propagating_task.start_variable != time_point],
                                    &explanation,
                                    context.domains(),
                                );
                            }
                        }
                        explanation_is_valid
                    });
                    context.remove_range(
                        &propagating_task.start_variable,
                        chunk_start,
                        chunk_end,
                        (explanation, &self.inference_code),
                    )?;

                    chunk_start = chunk_end + 1;
                }
            }
        }

        Ok(())
    }

    /// Creates the explanation of why `profile` propagates `propagating_task`; note that this
    /// explanation depends on the resource usage of `propagating_task` and thus cannot be re-used
    /// for other tasks.
    fn create_profile_explanation<Var>(
        &self,
        context: &mut PropagationContext,
        profile: &ResourceProfile<Var>,
        capacity: i32,
        propagating_task: &Rc<Task<Var>>,
    ) -> PropositionalConjunction
    where
        Var: IntegerVariable + 'static,
    {
        match self.explanation_type {
            CumulativeExplanationType::Naive => create_naive_propagation_explanation(
                profile,
                context.domains(),
                capacity,
                propagating_task.resource_usage,
            )
            .collect(),
            CumulativeExplanationType::BigStep => create_big_step_propagation_explanation(
                profile,
                capacity,
                propagating_task.resource_usage,
            )
            .collect(),
            CumulativeExplanationType::Pointwise => {
                unreachable!(
                    "The pointwise explanation consists of multiple explanations and is created separately"
                )
            }
        }
    }
}

/// Creates an explanation of the conflict caused by `conflict_profile` based on the provided
/// `explanation_type`.
pub(crate) fn create_conflict_explanation<Var, Context: ReadDomains>(
    context: Context,
    inference_code: &InferenceCode,
    conflict_profile: &ResourceProfile<Var>,
    explanation_type: CumulativeExplanationType,
    capacity: i32,
) -> PropagatorConflict
where
    Var: IntegerVariable + 'static,
{
    match explanation_type {
        CumulativeExplanationType::Naive => {
            let conjunction =
                create_naive_conflict_explanation(conflict_profile, context, capacity).collect();
            PropagatorConflict {
                conjunction,
                inference_code: inference_code.clone(),
            }
        }
        CumulativeExplanationType::BigStep => {
            let conjunction =
                create_big_step_conflict_explanation(conflict_profile, capacity).collect();
            PropagatorConflict {
                conjunction,
                inference_code: inference_code.clone(),
            }
        }
        CumulativeExplanationType::Pointwise => {
            let conjunction =
                create_pointwise_conflict_explanation(conflict_profile, capacity).collect();
            PropagatorConflict {
                conjunction,
                inference_code: inference_code.clone(),
            }
        }
    }
}

#[cfg(test)]
pub(crate) mod test_propagation_handler {
    use std::rc::Rc;

    use pumpkin_core::containers::StorageKey;
    use pumpkin_core::predicate;
    use pumpkin_core::predicates::Predicate;
    use pumpkin_core::predicates::PropositionalConjunction;
    use pumpkin_core::proof::ConstraintTag;
    use pumpkin_core::proof::InferenceCode;
    use pumpkin_core::propagation::LocalId;
    use pumpkin_core::state::CurrentNogood;
    use pumpkin_core::state::State;
    use pumpkin_core::variables::DomainId;

    use super::CumulativeExplanationType;
    use super::CumulativePropagationHandler;
    use super::create_conflict_explanation;
    use crate::cumulative::ResourceProfile;
    use crate::cumulative::Task;

    pub(crate) struct TestPropagationHandler {
        propagation_handler: CumulativePropagationHandler,
        state: State,
        reason_buffer: Vec<Predicate>,
    }

    impl TestPropagationHandler {
        pub(crate) fn new(explanation_type: CumulativeExplanationType) -> Self {
            let propagation_handler = CumulativePropagationHandler::new(
                explanation_type,
                InferenceCode::unknown_label(ConstraintTag::create_from_index(0)),
            );

            let state = State::default();
            Self {
                propagation_handler,
                state,
                reason_buffer: Default::default(),
            }
        }

        pub(crate) fn set_up_conflict_example(&mut self) -> (PropositionalConjunction, DomainId) {
            let y = self.state.new_interval_variable(15, 16, None);

            let profile_task = Task {
                start_variable: y,
                processing_time: 4,
                resource_usage: 2,
                id: LocalId::from(1),
            };

            let profile = ResourceProfile {
                start: 15,
                end: 17,
                profile_tasks: vec![Rc::new(profile_task)],
                height: 2,
            };

            let reason = create_conflict_explanation(
                self.state.get_domains(),
                &self.propagation_handler.inference_code,
                &profile,
                self.propagation_handler.explanation_type,
                1,
            );

            (reason.conjunction, y)
        }

        pub(crate) fn set_up_example_lower_bound(
            &mut self,
        ) -> (PropositionalConjunction, DomainId, DomainId) {
            let x = self.state.new_interval_variable(11, 20, None);
            let y = self.state.new_interval_variable(15, 16, None);

            let propagating_task = Task {
                start_variable: x,
                processing_time: 6,
                resource_usage: 1,
                id: LocalId::from(0),
            };

            let profile_task = Task {
                start_variable: y,
                processing_time: 4,
                resource_usage: 1,
                id: LocalId::from(1),
            };

            let profile = ResourceProfile {
                start: 16,
                end: 18,
                profile_tasks: vec![Rc::new(profile_task)],
                height: 1,
            };

            let result = self
                .propagation_handler
                .propagate_lower_bound_with_explanations(
                    &mut self.state.get_propagation_context(),
                    &profile,
                    &Rc::new(propagating_task),
                    1,
                );
            assert!(result.is_ok());
            assert_eq!(self.state.lower_bound(x), 19);

            let reason = self.get_reason_for(predicate!(x >= 19));

            (reason, x, y)
        }

        pub(crate) fn set_up_example_sequence_lower_bound(
            &mut self,
        ) -> (PropositionalConjunction, DomainId, DomainId, DomainId) {
            let x = self.state.new_interval_variable(11, 25, None);
            let y = self.state.new_interval_variable(15, 16, None);
            let z = self.state.new_interval_variable(15, 19, None);

            let propagating_task = Task {
                start_variable: x,
                processing_time: 6,
                resource_usage: 1,
                id: LocalId::from(0),
            };

            let profile_task_y = Task {
                start_variable: y,
                processing_time: 4,
                resource_usage: 1,
                id: LocalId::from(1),
            };
            let profile_y = ResourceProfile {
                start: 16,
                end: 18,
                profile_tasks: vec![Rc::new(profile_task_y)],
                height: 1,
            };

            let profile_task_z = Task {
                start_variable: z,
                processing_time: 7,
                resource_usage: 1,
                id: LocalId::from(2),
            };
            let profile_z = ResourceProfile {
                start: 19,
                end: 21,
                profile_tasks: vec![Rc::new(profile_task_z)],
                height: 1,
            };

            let result = self
                .propagation_handler
                .propagate_chain_of_lower_bounds_with_explanations(
                    &mut self.state.get_propagation_context(),
                    &[&profile_y, &profile_z],
                    &Rc::new(propagating_task),
                    1,
                );
            assert!(result.is_ok());
            assert_eq!(self.state.lower_bound(x), 22);

            let reason = self.get_reason_for(predicate!(x >= 22));

            (reason, x, y, z)
        }

        pub(crate) fn set_up_example_upper_bound(
            &mut self,
        ) -> (PropositionalConjunction, DomainId, DomainId) {
            let x = self.state.new_interval_variable(5, 16, None);
            let y = self.state.new_interval_variable(15, 16, None);

            let propagating_task = Task {
                start_variable: x,
                processing_time: 6,
                resource_usage: 1,
                id: LocalId::from(0),
            };

            let profile_task = Task {
                start_variable: y,
                processing_time: 4,
                resource_usage: 1,
                id: LocalId::from(1),
            };

            let profile = ResourceProfile {
                start: 16,
                end: 18,
                profile_tasks: vec![Rc::new(profile_task)],
                height: 1,
            };

            let result = self
                .propagation_handler
                .propagate_upper_bound_with_explanations(
                    &mut self.state.get_propagation_context(),
                    &profile,
                    &Rc::new(propagating_task),
                    1,
                );
            assert!(result.is_ok());
            assert_eq!(self.state.upper_bound(x), 10);

            let reason = self.get_reason_for(predicate!(x <= 10));

            (reason, x, y)
        }

        pub(crate) fn set_up_example_sequence_upper_bound(
            &mut self,
        ) -> (PropositionalConjunction, DomainId, DomainId, DomainId) {
            let x = self.state.new_interval_variable(0, 16, None);
            let y = self.state.new_interval_variable(15, 16, None);
            let z = self.state.new_interval_variable(7, 9, None);

            let propagating_task = Task {
                start_variable: x,
                processing_time: 6,
                resource_usage: 1,
                id: LocalId::from(0),
            };

            let profile_task_y = Task {
                start_variable: y,
                processing_time: 4,
                resource_usage: 1,
                id: LocalId::from(1),
            };
            let profile_y = ResourceProfile {
                start: 16,
                end: 18,
                profile_tasks: vec![Rc::new(profile_task_y)],
                height: 1,
            };

            let profile_task_z = Task {
                start_variable: z,
                processing_time: 6,
                resource_usage: 1,
                id: LocalId::from(2),
            };
            let profile_z = ResourceProfile {
                start: 9,
                end: 12,
                profile_tasks: vec![Rc::new(profile_task_z)],
                height: 1,
            };

            let result = self
                .propagation_handler
                .propagate_chain_of_upper_bounds_with_explanations(
                    &mut self.state.get_propagation_context(),
                    &[&profile_z, &profile_y],
                    &Rc::new(propagating_task),
                    2,
                );
            assert!(result.is_ok());
            assert_eq!(self.state.upper_bound(x), 3);

            let reason = self.get_reason_for(predicate!(x <= 3));

            (reason, x, y, z)
        }

        pub(crate) fn get_reason_for(&mut self, predicate: Predicate) -> PropositionalConjunction {
            let _ = self.state.get_propagation_reason(
                predicate,
                &mut self.reason_buffer,
                CurrentNogood::empty(),
            );

            let result = self.reason_buffer.clone().into();
            self.reason_buffer.clear();
            result
        }
    }
}
