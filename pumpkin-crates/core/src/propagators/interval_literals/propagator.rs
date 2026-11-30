//! The propagator which enforces the definitions of the interval literals; see the
//! [module documentation](super).

use bit_set::BitSet;

use super::IntervalDefinition;
use super::IntervalLiterals;
use crate::basic_types::PropositionalConjunction;
use crate::declare_inference_label;
use crate::engine::Assignments;
use crate::predicate;
use crate::proof::InferenceCode;
use crate::propagation::Domains;
use crate::propagation::EnqueueDecision;
use crate::propagation::EventsToRegister;
use crate::propagation::LocalId;
use crate::propagation::NotificationContext;
use crate::propagation::OpaqueDomainEvent;
use crate::propagation::Priority;
use crate::propagation::PropagationContext;
use crate::propagation::Propagator;
use crate::propagation::PropagatorConstructor;
use crate::propagation::PropagatorConstructorContext;
use crate::propagation::PropagatorSpec;
use crate::propagation::ReadDomains;
use crate::propagation::RuntimeCheckers;
use crate::state::PropagationStatusCP;

declare_inference_label!(pub(crate) IntervalLiteralDefinition);

/// The [`LocalId`] with which the events on the interval variable with the provided slot are
/// registered; see [`IntervalLiterals::slot_of`].
pub(super) fn domain_local_id(slot: usize) -> LocalId {
    LocalId::from(2 * slot as u32)
}

/// The [`LocalId`] with which the definition with the provided index registers the events on its
/// literal.
pub(super) fn literal_local_id(index: usize) -> LocalId {
    LocalId::from(2 * index as u32 + 1)
}

/// The variable which a [`LocalId`] of the [`IntervalDefinitionPropagator`] refers to.
enum WatchedVariable {
    /// The interval variable with the provided slot, which is shared by all definitions over it.
    Domain { slot: usize },
    /// The literal of the definition with the provided index.
    Literal { definition: usize },
}

fn decode_local_id(local_id: LocalId) -> WatchedVariable {
    let id = local_id.unpack() as usize;
    if id % 2 == 0 {
        WatchedVariable::Domain { slot: id / 2 }
    } else {
        WatchedVariable::Literal { definition: id / 2 }
    }
}

/// Constructor for the [`IntervalDefinitionPropagator`].
#[derive(Clone, Debug)]
pub(crate) struct IntervalDefinitionPropagatorConstructor {
    pub(crate) inference_code: InferenceCode,
}

impl PropagatorConstructor for IntervalDefinitionPropagatorConstructor {
    type PropagatorImpl = IntervalDefinitionPropagator;

    fn create(self, _: PropagatorConstructorContext) -> PropagatorSpec<Self::PropagatorImpl> {
        PropagatorSpec {
            // Definitions register their own events when they are created.
            registration: EventsToRegister::empty(),
            // The definitions are checked by the state using `IntervalLiterals::expand`.
            checkers: RuntimeCheckers::empty(),
            propagator: IntervalDefinitionPropagator {
                inference_code: self.inference_code,
                pending: Vec::default(),
                is_pending: BitSet::default(),
                definitions_queue: Vec::default(),
                is_in_definitions_queue: BitSet::default(),
                num_known_definitions: 0,
                active_per_slot: Vec::default(),
                position_in_active: Vec::default(),
                slot_of_definition: Vec::default(),
            },
        }
    }
}

/// Enforces all definitions in the [`IntervalLiterals`] registry.
#[derive(Clone, Debug)]
pub(crate) struct IntervalDefinitionPropagator {
    inference_code: InferenceCode,
    /// Definitions which received a domain event since they were last propagated.
    pending: Vec<usize>,
    is_pending: BitSet,
    /// Definitions which are new or of which the assignment of the literal was undone; see the
    /// module documentation.
    definitions_queue: Vec<usize>,
    is_in_definitions_queue: BitSet,
    /// The number of definitions in the registry which the propagator knows about; the other
    /// definitions are discovered by [`IntervalDefinitionPropagator::discover_new_definitions`].
    num_known_definitions: usize,
    /// For every slot, the (known) definitions over the interval variable of which the literal is
    /// unassigned; only these definitions can be affected by events on the interval variable.
    ///
    /// A definition is removed when the event on its assigned literal is received, and added back
    /// when the assignment of its literal is undone. Hence, it can briefly contain definitions of
    /// which the literal is assigned, which is harmless since the event on the literal leads to
    /// the propagation of the definition anyway.
    active_per_slot: Vec<Vec<usize>>,
    /// For every known definition, its position in `active_per_slot` (or [`NOT_ACTIVE`]).
    position_in_active: Vec<usize>,
    /// For every known definition, the slot of its interval variable (see
    /// [`IntervalLiterals::slot_of`]).
    slot_of_definition: Vec<usize>,
}

/// Indicates that a definition is not in `active_per_slot`.
const NOT_ACTIVE: usize = usize::MAX;

impl IntervalDefinitionPropagator {
    fn add_to_pending(&mut self, index: usize) {
        if self.is_pending.insert(index) {
            self.pending.push(index);
        }
    }

    fn add_to_definitions_queue(&mut self, index: usize) {
        if self.is_in_definitions_queue.insert(index) {
            self.definitions_queue.push(index);
        }
    }

    /// Adds the definitions which were added to the registry since the last call; they are added
    /// to the definitions queue, and to the active definitions if their literal is unassigned.
    fn discover_new_definitions(
        &mut self,
        assignments: &Assignments,
        interval_literals: &IntervalLiterals,
    ) {
        for index in self.num_known_definitions..interval_literals.num_definitions() {
            self.add_to_definitions_queue(index);

            self.position_in_active.push(NOT_ACTIVE);
            self.slot_of_definition
                .push(interval_literals.slot_of(index));
            let literal = interval_literals.definition(index).literal;
            if assignments
                .evaluate_predicate(literal.get_true_predicate())
                .is_none()
            {
                self.activate(index);
            }
        }
        self.num_known_definitions = interval_literals.num_definitions();
    }

    fn activate(&mut self, index: usize) {
        if self.position_in_active[index] != NOT_ACTIVE {
            return;
        }
        let slot = self.slot_of_definition[index];
        if slot >= self.active_per_slot.len() {
            self.active_per_slot.resize_with(slot + 1, Vec::new);
        }
        self.position_in_active[index] = self.active_per_slot[slot].len();
        self.active_per_slot[slot].push(index);
    }

    fn deactivate(&mut self, index: usize) {
        let position = self.position_in_active[index];
        if position == NOT_ACTIVE {
            return;
        }
        let slot = self.slot_of_definition[index];
        let _ = self.active_per_slot[slot].swap_remove(position);
        if let Some(&moved) = self.active_per_slot[slot].get(position) {
            self.position_in_active[moved] = position;
        }
        self.position_in_active[index] = NOT_ACTIVE;
    }

    /// Empties the definitions queue, moving the definitions which require propagation to the
    /// pending definitions.
    ///
    /// Returns true if any definition was moved, in which case the propagator should be enqueued.
    pub(crate) fn move_definitions_requiring_propagation_to_pending(
        &mut self,
        assignments: &Assignments,
        interval_literals: &IntervalLiterals,
    ) -> bool {
        self.discover_new_definitions(assignments, interval_literals);

        let mut moved_any = false;
        while let Some(index) = self.definitions_queue.pop() {
            let _ = self.is_in_definitions_queue.remove(index);

            if requires_propagation(assignments, interval_literals.definition(index)) {
                self.add_to_pending(index);
                moved_any = true;
            }
        }

        moved_any
    }
}

impl Propagator for IntervalDefinitionPropagator {
    fn name(&self) -> &str {
        "IntervalDefinition"
    }

    fn priority(&self) -> Priority {
        Priority::High
    }

    fn notify(
        &mut self,
        context: NotificationContext,
        local_id: LocalId,
        _: OpaqueDomainEvent,
    ) -> EnqueueDecision {
        self.discover_new_definitions(context.assignments, context.interval_literals);

        match decode_local_id(local_id) {
            WatchedVariable::Domain { slot } => {
                // The interval variable is registered once for all definitions over it, so we
                // determine which of these definitions require propagation. If the literal of a
                // definition is assigned, then the definition has been (or will be, due to the
                // event on the literal) propagated; afterwards, the events on the interval variable
                // cannot lead to further propagations. Hence, only the active definitions are
                // considered.
                let mut enqueue = false;
                let num_active = self.active_per_slot.get(slot).map_or(0, Vec::len);
                for position in 0..num_active {
                    let index = self.active_per_slot[slot][position];
                    let definition = context.interval_literals.definition(index);

                    if requires_propagation(context.assignments, definition) {
                        self.add_to_pending(index);
                        enqueue = true;
                    }
                }

                if enqueue {
                    EnqueueDecision::Enqueue
                } else {
                    EnqueueDecision::Skip
                }
            }
            WatchedVariable::Literal { definition: index } => {
                let definition = context.interval_literals.definition(index);
                if context.evaluate_literal(definition.literal).is_some() {
                    self.deactivate(index);
                }

                if !requires_propagation(context.assignments, definition) {
                    return EnqueueDecision::Skip;
                }

                self.add_to_pending(index);
                EnqueueDecision::Enqueue
            }
        }
    }

    fn notify_backtrack(&mut self, _: Domains, local_id: LocalId, _: OpaqueDomainEvent) {
        let WatchedVariable::Literal { definition: index } = decode_local_id(local_id) else {
            panic!("only the literals are watched for backtrack events");
        };
        self.add_to_definitions_queue(index);

        // A definition which is not known yet becomes active once it is discovered.
        if index < self.num_known_definitions {
            self.activate(index);
        }
    }

    fn synchronise(&mut self, _: NotificationContext<'_>) {
        // The pending definitions were notified at checkpoints which have been undone; the
        // remaining checkpoints were at a fixed point.
        while let Some(index) = self.pending.pop() {
            let _ = self.is_pending.remove(index);
        }
    }

    fn propagate(&mut self, mut context: PropagationContext) -> PropagationStatusCP {
        while let Some(index) = self.pending.pop() {
            let _ = self.is_pending.remove(index);

            let definition = context.interval_literals.definition(index);
            propagate_definition(&mut context, definition, &self.inference_code)?;
        }

        Ok(())
    }

    fn propagate_from_scratch(&self, mut context: PropagationContext) -> PropagationStatusCP {
        for index in 0..context.interval_literals.num_definitions() {
            let definition = context.interval_literals.definition(index);
            propagate_definition(&mut context, definition, &self.inference_code)?;
        }

        Ok(())
    }
}

/// Returns whether [`propagate_definition`] changes the domains for the provided definition.
///
/// This is the case if the literal is assigned but the domain of the interval variable does not
/// reflect its value yet, or if the literal is unassigned but its value is implied by the domain
/// of the interval variable.
fn requires_propagation(assignments: &Assignments, definition: IntervalDefinition) -> bool {
    let IntervalDefinition {
        domain,
        lower_bound,
        upper_bound,
        literal,
    } = definition;

    let domain_within_interval = || {
        lower_bound <= assignments.get_lower_bound(domain)
            && assignments.get_upper_bound(domain) <= upper_bound
    };
    // Note that this only considers the values within the bounds of the domain.
    let any_value_in_interval =
        || assignments.contains_any_in_range(domain, lower_bound, upper_bound);

    match assignments.evaluate_predicate(literal.get_true_predicate()) {
        Some(true) => !domain_within_interval(),
        Some(false) => any_value_in_interval(),
        None => domain_within_interval() || !any_value_in_interval(),
    }
}

/// Propagates `literal <-> [domain in [lower_bound, upper_bound]]`.
fn propagate_definition(
    context: &mut PropagationContext,
    definition: IntervalDefinition,
    inference_code: &InferenceCode,
) -> PropagationStatusCP {
    let IntervalDefinition {
        domain,
        lower_bound,
        upper_bound,
        literal,
    } = definition;
    let literal_true = literal.get_true_predicate();
    let literal_false = literal.get_false_predicate();

    match context.evaluate_predicate(literal_true) {
        Some(true) => {
            let reason = PropositionalConjunction::from(literal_true);
            context.post(
                predicate!(domain >= lower_bound),
                (reason.clone(), inference_code),
            )?;
            context.post(predicate!(domain <= upper_bound), (reason, inference_code))?;
        }
        Some(false) => {
            // If one side of the interval is cut off by a bound, then the interval can be removed
            // by a single bound update.
            if context.lower_bound(&domain) >= lower_bound {
                let reason = PropositionalConjunction::from(vec![
                    literal_false,
                    predicate!(domain >= lower_bound),
                ]);
                context.post(
                    predicate!(domain >= upper_bound + 1),
                    (reason, inference_code),
                )?;
            } else if context.upper_bound(&domain) <= upper_bound {
                let reason = PropositionalConjunction::from(vec![
                    literal_false,
                    predicate!(domain <= upper_bound),
                ]);
                context.post(
                    predicate!(domain <= lower_bound - 1),
                    (reason, inference_code),
                )?;
            } else {
                // The interval lies strictly within the bounds, so it is removed as a single range
                // (the values which are not in the domain anymore are skipped).
                context.remove_range(
                    &domain,
                    lower_bound,
                    upper_bound,
                    (
                        PropositionalConjunction::from(literal_false),
                        inference_code,
                    ),
                )?;
            }
        }
        None => {
            let domain_lower_bound = context.lower_bound(&domain);
            let domain_upper_bound = context.upper_bound(&domain);

            if domain_lower_bound >= lower_bound && domain_upper_bound <= upper_bound {
                let reason = PropositionalConjunction::from(vec![
                    predicate!(domain >= lower_bound),
                    predicate!(domain <= upper_bound),
                ]);
                context.post(literal_true, (reason, inference_code))?;
            } else if domain_upper_bound < lower_bound {
                let reason = PropositionalConjunction::from(predicate!(domain <= lower_bound - 1));
                context.post(literal_false, (reason, inference_code))?;
            } else if domain_lower_bound > upper_bound {
                let reason = PropositionalConjunction::from(predicate!(domain >= upper_bound + 1));
                context.post(literal_false, (reason, inference_code))?;
            } else if !context.contains_any_in_range(&domain, lower_bound, upper_bound) {
                // The interval lies strictly within the bounds, so every value is a hole.
                let reason = (lower_bound..=upper_bound)
                    .map(|value| predicate!(domain != value))
                    .collect::<PropositionalConjunction>();
                context.post(literal_false, (reason, inference_code))?;
            }
        }
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::engine::notifications::DomainEvent;
    use crate::state::State;

    #[test]
    fn true_literal_restricts_domain_to_interval() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let literal = state.get_propagation_context().interval_literal(x, 3, 6);

        let _ = state.post(literal.get_true_predicate()).unwrap();
        state.propagate_to_fixed_point().unwrap();

        assert_eq!(state.lower_bound(x), 3);
        assert_eq!(state.upper_bound(x), 6);
    }

    #[test]
    fn false_literal_removes_interval() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let literal = state.get_propagation_context().interval_literal(x, 3, 6);

        let _ = state.post(literal.get_false_predicate()).unwrap();
        state.propagate_to_fixed_point().unwrap();

        let domains = state.get_domains();
        assert!((3..=6).all(|value| !domains.contains(&x, value)));
        assert!(domains.contains(&x, 2) && domains.contains(&x, 7));
    }

    #[test]
    fn false_literal_with_interval_at_lower_bound_tightens_lower_bound() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let literal = state.get_propagation_context().interval_literal(x, 3, 6);

        let _ = state.post(predicate!(x >= 3)).unwrap();
        let _ = state.post(literal.get_false_predicate()).unwrap();
        state.propagate_to_fixed_point().unwrap();

        assert_eq!(state.lower_bound(x), 7);
    }

    #[test]
    fn domain_within_interval_sets_literal_to_true() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let literal = state.get_propagation_context().interval_literal(x, 3, 6);

        let _ = state.post(predicate!(x >= 4)).unwrap();
        let _ = state.post(predicate!(x <= 5)).unwrap();
        state.propagate_to_fixed_point().unwrap();

        assert_eq!(state.get_literal_value(literal), Some(true));
    }

    #[test]
    fn removing_all_values_of_interval_sets_literal_to_false() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let literal = state.get_propagation_context().interval_literal(x, 3, 5);

        for value in 3..=5 {
            let _ = state.post(predicate!(x != value)).unwrap();
        }
        state.propagate_to_fixed_point().unwrap();

        assert_eq!(state.get_literal_value(literal), Some(false));
    }

    #[test]
    fn assigning_x_sets_literal() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let literal = state.get_propagation_context().interval_literal(x, 3, 6);
        state.propagate_to_fixed_point().unwrap();

        state.new_checkpoint();
        let _ = state.post(predicate!(x == 4)).unwrap();
        state.propagate_to_fixed_point().unwrap();
        assert_eq!(state.get_literal_value(literal), Some(true));

        let _ = state.restore_to(0);
        state.new_checkpoint();
        let _ = state.post(predicate!(x == 8)).unwrap();
        state.propagate_to_fixed_point().unwrap();
        assert_eq!(state.get_literal_value(literal), Some(false));
    }

    /// The literal is created at checkpoint 2 but is implied from checkpoint 1 onwards. After
    /// backtracking to checkpoint 1 no domain event notifies the definition, so it is propagated
    /// again through the definitions queue.
    #[test]
    fn literal_is_propagated_again_after_backtracking_below_its_creation() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);

        state.propagate_to_fixed_point().unwrap();

        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 3)).unwrap();
        let _ = state.post(predicate!(x <= 6)).unwrap();
        state.propagate_to_fixed_point().unwrap();

        state.new_checkpoint();
        let literal = state.get_propagation_context().interval_literal(x, 3, 8);
        state.propagate_to_fixed_point().unwrap();
        assert_eq!(state.get_literal_value(literal), Some(true));

        let _ = state.restore_to(1);
        assert_eq!(state.get_literal_value(literal), None);
        state.propagate_to_fixed_point().unwrap();
        assert_eq!(state.get_literal_value(literal), Some(true));

        let _ = state.restore_to(0);
        state.propagate_to_fixed_point().unwrap();
        assert_eq!(state.get_literal_value(literal), None);
    }

    #[test]
    fn domain_events_are_skipped_when_they_cannot_propagate() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let literal = state.get_propagation_context().interval_literal(x, 3, 6);
        state.propagate_to_fixed_point().unwrap();

        state.new_checkpoint();
        let _ = state.post(literal.get_false_predicate()).unwrap();
        let handle = state.interval_literals.handle().unwrap();
        let event = OpaqueDomainEvent::from(DomainEvent::Removal);

        // The literal is assigned but its value is not reflected in the domain of `x` yet, so the
        // event on the literal is not skipped.
        let propagator = state.propagators.get_propagator_mut(handle).unwrap();
        let context = NotificationContext::new(
            &mut state.trailed_values,
            &state.assignments,
            &state.interval_literals,
        );
        assert_eq!(
            propagator.notify(context, LocalId::from(1), event),
            EnqueueDecision::Enqueue
        );

        // Once the definition has been propagated, both the events on the literal and on `x` are
        // skipped.
        state.propagate_to_fixed_point().unwrap();
        let propagator = state.propagators.get_propagator_mut(handle).unwrap();
        let mut context = NotificationContext::new(
            &mut state.trailed_values,
            &state.assignments,
            &state.interval_literals,
        );
        assert_eq!(
            propagator.notify(context.reborrow(), LocalId::from(1), event),
            EnqueueDecision::Skip
        );
        assert_eq!(
            propagator.notify(context.reborrow(), LocalId::from(0), event),
            EnqueueDecision::Skip
        );

        // Once the literal is unassigned, events on `x` are only skipped if the domain of `x` does
        // not imply the literal.
        let _ = state.restore_to(0);
        let propagator = state.propagators.get_propagator_mut(handle).unwrap();
        let context = NotificationContext::new(
            &mut state.trailed_values,
            &state.assignments,
            &state.interval_literals,
        );
        assert_eq!(
            propagator.notify(context, LocalId::from(0), event),
            EnqueueDecision::Skip
        );
    }

    #[test]
    fn domain_events_are_not_skipped_when_domain_implies_unassigned_literal() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let _ = state.get_propagation_context().interval_literal(x, 3, 6);
        state.propagate_to_fixed_point().unwrap();
        let handle = state.interval_literals.handle().unwrap();
        let event = OpaqueDomainEvent::from(DomainEvent::Removal);

        // The domain lies within the interval, so the literal is implied to be true.
        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 3)).unwrap();
        let _ = state.post(predicate!(x <= 6)).unwrap();
        let propagator = state.propagators.get_propagator_mut(handle).unwrap();
        let context = NotificationContext::new(
            &mut state.trailed_values,
            &state.assignments,
            &state.interval_literals,
        );
        assert_eq!(
            propagator.notify(context, LocalId::from(0), event),
            EnqueueDecision::Enqueue
        );

        // All values of the interval are holes, so the literal is implied to be false.
        let _ = state.restore_to(0);
        state.new_checkpoint();
        for value in 3..=6 {
            let _ = state.post(predicate!(x != value)).unwrap();
        }
        let propagator = state.propagators.get_propagator_mut(handle).unwrap();
        let context = NotificationContext::new(
            &mut state.trailed_values,
            &state.assignments,
            &state.interval_literals,
        );
        assert_eq!(
            propagator.notify(context, LocalId::from(0), event),
            EnqueueDecision::Enqueue
        );
    }

    #[test]
    fn domain_event_only_enqueues_the_definitions_which_require_propagation() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let _ = state.get_propagation_context().interval_literal(x, 3, 6);
        let _ = state.get_propagation_context().interval_literal(x, 5, 9);
        state.propagate_to_fixed_point().unwrap();
        let handle = state.interval_literals.handle().unwrap();
        let event = OpaqueDomainEvent::from(DomainEvent::UpperBound);

        // The domain lies within [3, 6], which implies the first literal but not the second (the
        // values 5 and 6 are in both the domain and [5, 9]).
        state.new_checkpoint();
        let _ = state.post(predicate!(x >= 3)).unwrap();
        let _ = state.post(predicate!(x <= 6)).unwrap();
        let propagator = state.propagators.get_propagator_mut(handle).unwrap();
        let context = NotificationContext::new(
            &mut state.trailed_values,
            &state.assignments,
            &state.interval_literals,
        );
        assert_eq!(
            propagator.notify(context, LocalId::from(0), event),
            EnqueueDecision::Enqueue
        );
        assert_eq!(propagator.pending, vec![0]);
    }

    #[test]
    fn assigned_literals_are_inactive_until_their_assignment_is_undone() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let first = state.get_propagation_context().interval_literal(x, 3, 6);
        let _ = state.get_propagation_context().interval_literal(x, 5, 9);
        state.propagate_to_fixed_point().unwrap();
        let handle = state.interval_literals.handle().unwrap();

        let active = |state: &State| {
            let mut active = state.get_propagator(handle).unwrap().active_per_slot[0].clone();
            active.sort();
            active
        };
        assert_eq!(active(&state), vec![0, 1]);

        state.new_checkpoint();
        let _ = state.post(first.get_false_predicate()).unwrap();
        state.propagate_to_fixed_point().unwrap();
        assert_eq!(active(&state), vec![1]);

        let _ = state.restore_to(0);
        assert_eq!(active(&state), vec![0, 1]);
    }
}
