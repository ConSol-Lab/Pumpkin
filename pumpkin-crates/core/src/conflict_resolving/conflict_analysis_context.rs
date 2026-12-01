use std::fmt::Debug;

use crate::Random;
use crate::basic_types::StoredConflictInfo;
use crate::branching::Brancher;
#[cfg(doc)]
use crate::conflict_resolving::ConflictResolver;
use crate::conflict_resolving::LearnedNogood;
use crate::containers::HashMap;
use crate::engine::Assignments;
use crate::engine::ConstraintSatisfactionSolver;
use crate::engine::EmptyDomainConflict;
use crate::engine::RestartStrategy;
use crate::engine::State;
use crate::engine::TrailedValues;
use crate::engine::constraint_satisfaction_solver::CSPSolverState;
use crate::engine::constraint_satisfaction_solver::NogoodLabel;
use crate::engine::predicates::predicate::Predicate;
use crate::engine::predicates::predicate::PredicateType;
use crate::predicate;
use crate::predicates::PropositionalConjunction;
use crate::proof::ConstraintTag;
use crate::proof::InferenceCode;
use crate::proof::ProofLog;
use crate::proof::RootExplanationContext;
use crate::proof::explain_root_assignment;
use crate::propagation::CurrentNogood;
use crate::propagation::ExplanationContext;
use crate::propagation::HasAssignments;
use crate::propagation::ReadDomains;
use crate::propagators::nogoods::NogoodChecker;
use crate::propagators::nogoods::NogoodPropagator;
use crate::pumpkin_assert_eq_simple;
use crate::state::PropagatorHandle;
use crate::variables::DomainId;

/// Used during conflict analysis to provide the necessary information.
///
/// All fields are made public for the time being for simplicity. In the future that may change.
pub struct ConflictAnalysisContext<'a> {
    pub(crate) solver_state: &'a mut CSPSolverState,
    pub(crate) brancher: &'a mut dyn Brancher,

    pub(crate) proof_log: &'a mut ProofLog,

    pub(crate) unit_nogood_inference_codes: &'a mut HashMap<Predicate, InferenceCode>,

    pub(crate) restart_strategy: &'a mut RestartStrategy,
    pub(crate) state: &'a mut State,

    pub(crate) nogood_propagator_handle: PropagatorHandle<NogoodPropagator>,

    pub(crate) rng: &'a mut dyn Random,
}

impl Debug for ConflictAnalysisContext<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct(std::any::type_name::<Self>()).finish()
    }
}

impl ConflictAnalysisContext<'_> {
    pub fn get_state(&self) -> &State {
        self.state
    }

    /// Apply a [`Predicate`] to the [`State`].
    ///
    /// Returns `true` if a change to a domain occured, and `false` if the given [`Predicate`] was
    /// already true.
    ///
    /// If a domain becomes empty due to this operation, an [`EmptyDomainConflict`] error is
    /// returned.
    pub fn post(&mut self, predicate: Predicate) -> Result<bool, EmptyDomainConflict> {
        self.state.post(predicate)
    }

    /// Create a new checkpoint (see [`State::new_checkpoint`]).
    pub fn new_checkpoint(&mut self) {
        self.state.new_checkpoint()
    }

    /// Restore to the given checkpoint.
    ///
    /// If the provided checkpoint is equal to the current checkpoint, this is a no-op. If
    /// the provided checkpoint is larger than the current checkpoint, this method will
    /// panic.
    ///
    /// See [`State::new_checkpoint`] for an example.
    pub fn restore_to(&mut self, checkpoint: usize) {
        ConstraintSatisfactionSolver::backtrack(self.state, checkpoint, self.brancher, self.rng);
    }

    /// Returns a nogood which led to the conflict, excluding predicates from the root decision
    /// level.
    pub fn get_conflict_nogood(&mut self) -> Vec<Predicate> {
        let conflict_nogood = match self.solver_state.get_conflict_info() {
            StoredConflictInfo::Propagator(conflict) => {
                let _ = self.proof_log.log_inference(
                    &mut self.state.constraint_tags,
                    conflict.inference_code,
                    conflict.conjunction.iter().copied(),
                    None,
                    &self.state.variable_names,
                    &self.state.assignments,
                );

                conflict.conjunction
            }
            StoredConflictInfo::EmptyDomain(conflict) => self.compute_conflict_nogood(conflict),
            StoredConflictInfo::InconsistentAssumptions(predicate) => {
                vec![predicate, !predicate].into()
            }
        };

        for &predicate in conflict_nogood.iter() {
            let predicate_dl = self
                .state
                .get_checkpoint_for_predicate(predicate)
                .expect("all predicates in the conflict nogood should be assigned to true");

            if predicate_dl == 0 {
                explain_root_assignment(
                    &mut RootExplanationContext {
                        proof_log: self.proof_log,
                        unit_nogood_inference_codes: self.unit_nogood_inference_codes,
                        state: self.state,
                    },
                    predicate,
                );
            }
        }

        conflict_nogood
            .into_iter()
            .filter(|&p| self.state.get_checkpoint_for_predicate(p).unwrap() > 0)
            .collect()
    }

    /// Get the reason for `predicate` being true, without logging that reason to the proof.
    pub fn get_propagation_reason_without_proof_log(
        &mut self,
        predicate: Predicate,
        current_nogood: CurrentNogood<'_>,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
    ) -> Option<InferenceCode> {
        Self::get_propagation_reason_inner(
            predicate,
            current_nogood,
            &mut ProofLog::default(),
            self.unit_nogood_inference_codes,
            reason_buffer,
            self.state,
        )
    }

    /// Compute the reason for `predicate` being true. The reason will be stored in
    /// `reason_buffer`.
    ///
    /// If `predicate` is not true, or it is a decision, then this function will panic.
    ///
    /// Returns the [`InferenceCode`] if one was attached to this reason.
    pub fn get_propagation_reason(
        &mut self,
        predicate: Predicate,
        current_nogood: CurrentNogood<'_>,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
    ) -> Option<InferenceCode> {
        Self::get_propagation_reason_inner(
            predicate,
            current_nogood,
            self.proof_log,
            self.unit_nogood_inference_codes,
            reason_buffer,
            self.state,
        )
    }

    /// Returns the interval `[a, b]` of the provided interval predicate (`[x not in [a, b]]` or
    /// `[x in [a, b]]`).
    pub fn interval_of(&self, interval_predicate: Predicate) -> (i32, i32) {
        self.state.assignments.interval(interval_predicate)
    }

    /// Replaces predicates in the learned nogood which together exclude a run of consecutive
    /// values of a variable (`[x != v]` and `[x not in [a, b]]`) by a single interval predicate
    /// `[x not in [a, b]]` over that run; this shortens the nogood. Only done when interval
    /// predicates are used by the nogood propagator.
    ///
    /// A predicate `[x != v]` whose value was removed by posting an interval predicate is
    /// considered to exclude all values of that interval, if the interval predicate became true
    /// at the same checkpoint as `[x != v]`; this allows merging values which are not consecutive.
    ///
    /// The interval predicate becomes true at the latest checkpoint of the predicates it
    /// replaces, so the asserting predicate and the backjump checkpoint of the learned nogood
    /// remain the same.
    pub fn replace_values_by_interval_predicates(&mut self, learned_nogood: &mut Vec<Predicate>) {
        let uses_interval_predicates = self
            .state
            .get_propagator(self.nogood_propagator_handle)
            .is_some_and(|nogood_propagator| nogood_propagator.uses_interval_predicates());
        if !uses_interval_predicates {
            return;
        }

        // The excluded intervals of the predicates, as (domain, start, end, index in nogood).
        let mut excluded: Vec<(DomainId, i32, i32, usize)> = learned_nogood
            .iter()
            .enumerate()
            .filter_map(|(index, &predicate)| {
                let domain = predicate.get_domain();
                let (start, end) = match predicate.get_predicate_type() {
                    PredicateType::NotEqual => self
                        .state
                        .interval_predicate_removing(predicate)
                        .filter(|&interval_predicate| {
                            self.state.get_checkpoint_for_predicate(interval_predicate)
                                == self.state.get_checkpoint_for_predicate(predicate)
                        })
                        .map(|interval_predicate| self.interval_of(interval_predicate))
                        .unwrap_or((
                            predicate.get_right_hand_side(),
                            predicate.get_right_hand_side(),
                        )),
                    PredicateType::NotInInterval => self.interval_of(predicate),
                    _ => return None,
                };
                Some((domain, start, end, index))
            })
            .collect();
        if excluded.len() < 2 {
            return;
        }
        excluded.sort_unstable_by_key(|&(domain, start, _, _)| (domain.id(), start));

        let mut indices_to_remove = Vec::new();
        let mut group_start = 0;
        while group_start < excluded.len() {
            // A group consists of the intervals which together form a run of consecutive values.
            let (domain, start, mut end, _) = excluded[group_start];
            let mut group_end = group_start + 1;
            while group_end < excluded.len()
                && excluded[group_end].0 == domain
                && excluded[group_end].1 <= end.saturating_add(1)
            {
                end = end.max(excluded[group_end].2);
                group_end += 1;
            }

            if group_end - group_start >= 2 {
                let interval_predicate = self
                    .state
                    .assignments
                    .not_in_interval_predicate(domain, start, end);
                learned_nogood[excluded[group_start].3] = interval_predicate;
                indices_to_remove.extend(
                    excluded[group_start + 1..group_end]
                        .iter()
                        .map(|&(_, _, _, index)| index),
                );
            }

            group_start = group_end;
        }

        indices_to_remove.sort_unstable();
        for index in indices_to_remove.into_iter().rev() {
            let _ = learned_nogood.swap_remove(index);
        }
    }

    /// The same as [`ConflictAnalysisContext::get_propagation_reason`], given that
    /// `trail_position` is the trail position of the provided [`Predicate`]; this avoids looking
    /// up the trail position again if it is already known.
    pub fn get_propagation_reason_at(
        &mut self,
        predicate: Predicate,
        trail_position: usize,
        current_nogood: CurrentNogood<'_>,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
    ) -> Option<InferenceCode> {
        Self::get_propagation_reason_inner_at(
            predicate,
            trail_position,
            current_nogood,
            self.proof_log,
            self.unit_nogood_inference_codes,
            reason_buffer,
            self.state,
        )
    }

    /// Returns the last decision which was made by the solver (if such a decision exists).
    pub fn find_last_decision(&mut self) -> Option<Predicate> {
        self.state.assignments.find_last_decision()
    }

    pub fn is_proof_logging_inferences(&self) -> bool {
        self.proof_log.is_logging_inferences()
    }
}

/// Methods used for proof logging
impl ConflictAnalysisContext<'_> {
    /// Explains the root assignment of `predicate` in the proof log.
    pub fn explain_root_assignment(&mut self, predicate: Predicate) {
        explain_root_assignment(
            &mut RootExplanationContext {
                proof_log: self.proof_log,
                unit_nogood_inference_codes: self.unit_nogood_inference_codes,
                state: self.state,
            },
            predicate,
        );
    }

    /// Explains the initial domain of the provided [`DomainId`] in the proof.
    pub fn explain_initial_domain(&mut self, domain_id: DomainId) {
        if self.proof_log.is_logging_proof() || cfg!(feature = "check-deductions") {
            self.explain_root_assignment(predicate!(
                domain_id >= self.initial_lower_bound(domain_id)
            ));
            self.explain_root_assignment(predicate!(
                domain_id <= self.initial_upper_bound(domain_id)
            ));

            for hole in self.initial_holes(domain_id) {
                self.explain_root_assignment(predicate!(domain_id != hole));
            }
        }
    }

    /// Log an inference to the proof.
    pub fn log_inference(
        &mut self,
        inference_code: InferenceCode,
        premises: impl IntoIterator<Item = Predicate> + Clone,
        consequent: Option<Predicate>,
    ) {
        let _ = self
            .proof_log
            .log_inference(
                &mut self.state.constraint_tags,
                inference_code,
                premises,
                consequent,
                &self.state.variable_names,
                &self.state.assignments,
            )
            .expect("Failed to write proof log");
    }

    /// Indicate to the proof that the initial domain `predicate` is used in the next
    /// deduction.
    pub fn log_domain_inference(&mut self, predicate: Predicate) {
        let _ = self
            .proof_log
            .log_domain_inference(
                predicate,
                &self.state.variable_names,
                &mut self.state.constraint_tags,
                &self.state.assignments,
            )
            .expect("Failed to write proof log");
    }

    /// Log a deduction (learned nogood) to the proof.
    ///
    /// The inferences and marked propagations are assumed to be recorded in reverse-application
    /// order.
    pub fn log_deduction(
        &mut self,
        premises: impl IntoIterator<Item = Predicate> + Clone,
    ) -> ConstraintTag {
        self.proof_log
            .log_deduction(
                premises,
                &self.state.variable_names,
                &mut self.state.constraint_tags,
                &self.state.assignments,
            )
            .expect("Failed to write proof log")
    }
}

/// Methods used for keeping track of statistics.
impl ConflictAnalysisContext<'_> {
    /// Informs the used [`Brancher`] that the provided `predicate` appeared during conflict
    /// analysis.
    ///
    /// This is used by [`Brancher`]s (e.g. VSIDS-based branchers) to guide the search.
    pub fn predicate_appeared_in_conflict(&mut self, predicate: Predicate) {
        self.brancher.on_appearance_in_conflict_predicate(predicate);
    }
}

impl ConflictAnalysisContext<'_> {
    /// Backtracks the solver and adds the learned nogood to the database, returning the level to
    /// which the solver backtracked.
    pub fn process_learned_nogood(
        &mut self,
        learned_nogood_predicates: Vec<Predicate>,
        lbd: u32,
        uses_cpip: bool,
    ) -> usize {
        // important to notify about the conflict _before_ backtracking removes literals from
        // the trail -> although in the current version this does nothing but notify that a
        // conflict happened
        self.restart_strategy
            .notify_conflict(lbd, self.state.assignments.get_pruned_value_count());

        let learned_nogood =
            LearnedNogood::create_from_vec(learned_nogood_predicates, self, uses_cpip);

        let constraint_tag = self.log_deduction(learned_nogood.predicates.iter().copied());

        let inference_code = if cfg!(feature = "check-propagations") {
            self.state.add_inference_checker(
                constraint_tag,
                NogoodLabel,
                // Checkers do not know the meaning of interval predicates, so these are expanded
                // into the predicates over single values which are equivalent to them.
                NogoodChecker {
                    nogood: learned_nogood
                        .predicates
                        .iter()
                        .flat_map(|&predicate| {
                            self.state.assignments.expand_interval_predicate(predicate)
                        })
                        .collect::<Vec<_>>()
                        .into(),
                },
            )
        } else {
            InferenceCode::new(constraint_tag, NogoodLabel)
        };

        self.restore_to(learned_nogood.backtrack_level);

        if learned_nogood.len() == 1 {
            let _ = self
                .unit_nogood_inference_codes
                .insert(!learned_nogood[0], inference_code.clone());
        }

        #[cfg(feature = "check-propagations")]
        let trail_len_before_nogood = self.state.trail_len();

        let (nogood_propagator, mut propagation_context) = self
            .state
            .get_propagator_mut_with_context(self.nogood_propagator_handle);
        let nogood_propagator =
            nogood_propagator.expect("nogood propagator handle should refer to nogood propagator");

        nogood_propagator.add_asserting_nogood(
            learned_nogood.to_vec(),
            inference_code,
            &mut propagation_context,
        );

        #[cfg(feature = "check-propagations")]
        self.state.check_propagations(trail_len_before_nogood);

        learned_nogood.backtrack_level
    }

    /// Compute the reason for `predicate` being true. The reason will be stored in
    /// `reason_buffer`.
    ///
    /// If `predicate` is not true, or it is a decision, then this function will panic.
    ///
    /// Returns the [`InferenceCode`] if one was attached to this reason.
    pub(crate) fn get_propagation_reason_inner(
        predicate: Predicate,
        current_nogood: CurrentNogood<'_>,
        proof_log: &mut ProofLog,
        unit_nogood_inference_codes: &HashMap<Predicate, InferenceCode>,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
        state: &mut State,
    ) -> Option<InferenceCode> {
        let trail_position = state
            .trail_position(predicate)
            .unwrap_or_else(|| panic!("The predicate {predicate:?} must be true"));

        Self::get_propagation_reason_inner_at(
            predicate,
            trail_position,
            current_nogood,
            proof_log,
            unit_nogood_inference_codes,
            reason_buffer,
            state,
        )
    }

    /// The same as [`ConflictAnalysisContext::get_propagation_reason_inner`], given that
    /// `trail_position` is the trail position of the provided [`Predicate`].
    pub(crate) fn get_propagation_reason_inner_at(
        predicate: Predicate,
        trail_position: usize,
        current_nogood: CurrentNogood<'_>,
        proof_log: &mut ProofLog,
        unit_nogood_inference_codes: &HashMap<Predicate, InferenceCode>,
        reason_buffer: &mut (impl Extend<Predicate> + AsRef<[Predicate]>),
        state: &mut State,
    ) -> Option<InferenceCode> {
        let inference_code = state.get_propagation_reason_at(
            predicate,
            trail_position,
            reason_buffer,
            current_nogood,
        );

        if let Some(ref ic) = inference_code {
            let trail_index = trail_position;
            let trail_entry = state.assignments.get_trail_entry(trail_index);
            let Some(reason_ref) = trail_entry.reason else {
                return inference_code;
            };

            let propagator_id = state.reason_store.get_propagator(reason_ref);

            if state
                .propagators
                .as_propagator_handle::<NogoodPropagator>(propagator_id)
                .is_some()
                && reason_buffer.as_ref().is_empty()
            {
                // This means that a unit nogood was propagated, we indicate that this nogood step
                // was used
                //
                // It could be that the predicate is implied by another unit nogood

                let unit_ic = unit_nogood_inference_codes.get(&predicate).or_else(|| {
                    // It could be the case that we attempt to get the reason for the predicate
                    // [x >= v] but that the corresponding unit nogood idea is the one for the
                    // predicate [x == v]
                    let right_hand_side = predicate.get_right_hand_side();

                    unit_nogood_inference_codes
                        .get(&predicate!(predicate.get_domain() == right_hand_side))
                });

                if let Some(unit_ic) = unit_ic {
                    let _ = proof_log.log_inference(
                        &mut state.constraint_tags,
                        unit_ic.clone(),
                        [],
                        Some(predicate),
                        &state.variable_names,
                        &state.assignments,
                    );
                } else {
                    // Otherwise we log the inference which was used to derive the nogood
                    let _ = proof_log.log_inference(
                        &mut state.constraint_tags,
                        ic.clone(),
                        reason_buffer.as_ref().iter().copied(),
                        Some(predicate),
                        &state.variable_names,
                        &state.assignments,
                    );
                }
            } else {
                // Otherwise we log the inference which was used to derive the nogood
                let _ = proof_log.log_inference(
                    &mut state.constraint_tags,
                    ic.clone(),
                    reason_buffer.as_ref().iter().copied(),
                    Some(predicate),
                    &state.variable_names,
                    &state.assignments,
                );
            }
        }

        inference_code
    }

    fn compute_conflict_nogood(
        &mut self,
        conflict: EmptyDomainConflict,
    ) -> PropositionalConjunction {
        let conflict_domain = conflict.domain();

        // Look up the reason for the bound that changed.
        // The reason for changing the bound cannot be a decision, so we can safely unwrap.
        let mut empty_domain_reason: Vec<Predicate> = vec![];
        let trigger_inference_code = self.state.reason_store.get_or_compute(
            conflict.trigger_reason.expect("in conflict analysis the empty domain conflict is always triggered by a propagation"),
            ExplanationContext::without_working_nogood(
                &self.state.assignments,
                self.state.assignments.num_trail_entries(), // Note that we do not do a
                // `-1` here; the `Assignments` automatically undoes the last trail entry when an
                // empty domain is created meaning that the `-1` has already been applied.
                &mut self.state.notification_engine,
            ),
            &mut self.state.propagators,
            &mut empty_domain_reason,
        );

        // We also need to log this last propagation to the proof log as an inference.
        let _ = self.proof_log.log_inference(
            &mut self.state.constraint_tags,
            trigger_inference_code,
            empty_domain_reason.iter().copied(),
            Some(conflict.trigger_predicate),
            &self.state.variable_names,
            &self.state.assignments,
        );

        let old_lower_bound = self.state.lower_bound(conflict_domain);
        let old_upper_bound = self.state.upper_bound(conflict_domain);

        match conflict.trigger_predicate.get_predicate_type() {
            PredicateType::NotInInterval | PredicateType::InInterval => {
                unreachable!("the trigger predicate is the predicate of a trail entry")
            }
            PredicateType::LowerBound => {
                // The last trail entry was a lower-bound propagation meaning that the empty domain
                // was caused by the upper-bound
                //
                // We lift so that it is the most general upper-bound possible while still causing
                // the empty domain
                empty_domain_reason.push(predicate!(
                    conflict_domain < conflict.trigger_predicate.get_right_hand_side()
                ));
            }
            PredicateType::UpperBound => {
                // The last trail entry was an upper-bound propagation meaning that the empty domain
                // was caused by the lower-bound
                //
                // We lift so that it is the most general lower-bound possible while still causing
                // the empty domain
                empty_domain_reason.push(predicate!(
                    conflict_domain > conflict.trigger_predicate.get_right_hand_side()
                ));
            }
            PredicateType::NotEqual => {
                // The last trail entry was a not equals propagation meaning that the empty domain
                // was due to the domain being assigned to the removed value
                pumpkin_assert_eq_simple!(old_upper_bound, old_lower_bound);

                empty_domain_reason.push(predicate!(conflict_domain == old_lower_bound));
            }
            PredicateType::Equal => {
                // The last trail entry was an equality propagation; we split into three cases.
                if conflict.trigger_predicate.get_right_hand_side() < old_lower_bound {
                    // 1) The assigned value was lower than the lower-bound
                    //
                    // We lift so that it is the most general lower-bound possible while still
                    // causing the empty domain
                    empty_domain_reason.push(predicate!(
                        conflict_domain > conflict.trigger_predicate.get_right_hand_side()
                    ));
                } else if conflict.trigger_predicate.get_right_hand_side() > old_upper_bound {
                    // 2) The assigned value was larger than the upper-bound
                    //
                    // We lift so that it is the most general upper-bound possible while still
                    // causing the empty domain
                    empty_domain_reason.push(predicate!(
                        conflict_domain < conflict.trigger_predicate.get_right_hand_side()
                    ));
                } else {
                    // 3) The assigned value was equal to a hole in the domain
                    empty_domain_reason.push(predicate!(
                        conflict_domain != conflict.trigger_predicate.get_right_hand_side()
                    ))
                }
            }
        }

        empty_domain_reason.into()
    }
}

impl HasAssignments for ConflictAnalysisContext<'_> {
    fn assignments(&self) -> &Assignments {
        &self.state.assignments
    }

    fn trailed_values(&self) -> &TrailedValues {
        &self.state.trailed_values
    }

    fn trailed_values_mut(&mut self) -> &mut TrailedValues {
        &mut self.state.trailed_values
    }
}

#[cfg(test)]
mod tests {
    use crate::Solver;
    use crate::branching::Brancher;
    use crate::branching::BrancherEvent;
    use crate::branching::SelectionContext;
    use crate::engine::ConflictResolverType;
    use crate::engine::SatisfactionSolverOptions;
    use crate::options::LearningOptions;
    use crate::predicate;
    use crate::predicates::Predicate;
    use crate::predicates::PredicateType;

    #[derive(Debug)]
    struct DummyBrancher;

    impl Brancher for DummyBrancher {
        fn next_decision(&mut self, _: &mut SelectionContext) -> Option<Predicate> {
            unreachable!()
        }

        fn subscribe_to_events(&self) -> Vec<BrancherEvent> {
            unreachable!()
        }
    }

    /// Values removed at different checkpoints which form a run of consecutive values are replaced
    /// by one interval predicate over the run, which becomes true at the latest of their
    /// checkpoints; a value which is not part of a run is kept. Without interval predicates, the
    /// nogood is not changed.
    #[test]
    fn runs_of_values_are_replaced_by_interval_predicates() {
        for interval_predicate_min_run_length in [None, Some(2)] {
            let mut solver = Solver::with_options(SatisfactionSolverOptions {
                analysis_mode: ConflictResolverType::ExtendedCPIP,
                learning_options: LearningOptions {
                    interval_predicate_min_run_length,
                    ..Default::default()
                },
                ..Default::default()
            });
            let x = solver.new_bounded_integer(0, 20);
            let _ = solver.propagate_to_fixpoint();
            let mut brancher = DummyBrancher;
            #[allow(deprecated, reason = "test")]
            let mut context = solver.conflict_analysis_context(&mut brancher);

            context.new_checkpoint();
            let _ = context.post(predicate!(x != 3)).unwrap();
            let _ = context.post(predicate!(x != 4)).unwrap();
            context.new_checkpoint();
            let _ = context.post(predicate!(x != 5)).unwrap();
            let _ = context.post(predicate!(x != 10)).unwrap();

            let nogood = vec![
                predicate!(x != 5),
                predicate!(x != 10),
                predicate!(x != 3),
                predicate!(x != 4),
            ];
            let mut learned_nogood = nogood.clone();
            context.replace_values_by_interval_predicates(&mut learned_nogood);

            if interval_predicate_min_run_length.is_none() {
                assert_eq!(learned_nogood, nogood);
                continue;
            }
            assert_eq!(learned_nogood.len(), 2);
            assert!(learned_nogood.contains(&predicate!(x != 10)));
            let interval_predicate = *learned_nogood
                .iter()
                .find(|predicate| predicate.get_predicate_type() == PredicateType::NotInInterval)
                .expect("the run [3, 5] should be replaced by an interval predicate");
            assert_eq!(context.interval_of(interval_predicate), (3, 5));
            assert_eq!(
                context
                    .state
                    .get_checkpoint_for_predicate(interval_predicate),
                Some(2)
            );
        }
    }
}
