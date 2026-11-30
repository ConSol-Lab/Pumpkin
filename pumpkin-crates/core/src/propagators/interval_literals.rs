//! Extension literals of the form `l <-> [x in [a, b]]` which can be created during search.
//!
//! The [`IntervalLiterals`] registry (owned by the [`State`]) maps intervals to their literals and
//! stores the definitions. A single [`IntervalDefinitionPropagator`] enforces all definitions; it
//! does not capture any state at construction, which makes it safe to add definitions at any
//! checkpoint.
//!
//! A definition can miss a propagation when its literal was created at checkpoint `k` and the
//! solver backtracks to a checkpoint below `k`: at that point the domain of `x` can already imply
//! the value of the literal, without any event notifying the propagator. To deal with this, the
//! propagator keeps a separate definitions queue, containing newly created definitions and
//! definitions of which the assignment of the literal was undone. At every fixed point, the
//! definitions in this queue which have an unassigned literal are moved to the regular
//! propagation queue (see [`State::propagate_to_fixed_point`]).

use bit_set::BitSet;

use crate::basic_types::PropositionalConjunction;
use crate::containers::HashMap;
use crate::declare_inference_label;
use crate::engine::Assignments;
use crate::engine::notifications::DomainEvents;
use crate::engine::notifications::NotificationEngine;
use crate::predicate;
use crate::predicates::Predicate;
use crate::predicates::PredicateType;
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
use crate::propagation::PropagatorVarId;
use crate::propagation::ReadDomains;
use crate::propagation::RuntimeCheckers;
use crate::pumpkin_assert_simple;
use crate::state::PropagationStatusCP;
use crate::state::PropagatorHandle;
#[cfg(doc)]
use crate::state::State;
use crate::variables::DomainId;
use crate::variables::Literal;

declare_inference_label!(pub(crate) IntervalLiteralDefinition);

/// The definition `literal <-> [domain in [lower_bound, upper_bound]]`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct IntervalDefinition {
    pub(crate) domain: DomainId,
    pub(crate) lower_bound: i32,
    pub(crate) upper_bound: i32,
    pub(crate) literal: Literal,
}

/// Registry of the interval literals; see the module documentation.
#[derive(Clone, Debug, Default)]
pub(crate) struct IntervalLiterals {
    /// The propagator enforcing the definitions; interval literals can only be created once it
    /// has been added.
    handle: Option<PropagatorHandle<IntervalDefinitionPropagator>>,
    /// The inference code used by the [`IntervalDefinitionPropagator`].
    inference_code: Option<InferenceCode>,
    /// Maps `(domain, lower_bound, upper_bound)` to the corresponding literal.
    literals: HashMap<(DomainId, i32, i32), Literal>,
    /// The definitions; the index of a definition is used as its [`LocalId`].
    definitions: Vec<IntervalDefinition>,
    /// Maps the domain of an interval literal to the index of its definition.
    definition_of_literal: HashMap<DomainId, usize>,
}

impl IntervalLiterals {
    pub(crate) fn handle(&self) -> Option<PropagatorHandle<IntervalDefinitionPropagator>> {
        self.handle
    }

    #[allow(unused, reason = "Used when checking propagations")]
    pub(crate) fn inference_code(&self) -> Option<&InferenceCode> {
        self.inference_code.as_ref()
    }

    pub(crate) fn num_definitions(&self) -> usize {
        self.definitions.len()
    }

    pub(crate) fn definition(&self, index: usize) -> IntervalDefinition {
        self.definitions[index]
    }

    /// Returns the definition of the provided literal domain, if it is an interval literal.
    #[allow(unused, reason = "Used when checking propagations")]
    pub(crate) fn definition_of(&self, literal_domain: DomainId) -> Option<IntervalDefinition> {
        self.definition_of_literal
            .get(&literal_domain)
            .map(|&index| self.definitions[index])
    }

    /// Returns the literal `[domain in [lower_bound, upper_bound]]`, creating it (and attaching
    /// its definition) if it does not exist yet.
    ///
    /// Can be called at any checkpoint.
    pub(crate) fn get_or_create(
        &mut self,
        domain: DomainId,
        lower_bound: i32,
        upper_bound: i32,
        assignments: &mut Assignments,
        notification_engine: &mut NotificationEngine,
    ) -> Literal {
        pumpkin_assert_simple!(
            lower_bound < upper_bound,
            "an interval literal should contain at least two values"
        );

        if let Some(&literal) = self.literals.get(&(domain, lower_bound, upper_bound)) {
            return literal;
        }

        let handle = self
            .handle
            .expect("the interval definition propagator should be added before creating literals");

        let literal_domain = assignments.grow_permanent(0, 1);
        notification_engine.grow();
        let literal = Literal::new(literal_domain);

        let index = self.definitions.len();
        let propagator_var = PropagatorVarId {
            propagator: handle.propagator_id(),
            variable: LocalId::from(index as u32),
        };
        notification_engine.register(domain, DomainEvents::ANY_INT.events(), propagator_var);
        notification_engine.register(
            literal_domain,
            DomainEvents::ASSIGN.events(),
            propagator_var,
        );
        notification_engine.watch_all_backtrack(
            literal_domain,
            DomainEvents::ASSIGN.events(),
            propagator_var,
        );

        self.definitions.push(IntervalDefinition {
            domain,
            lower_bound,
            upper_bound,
            literal,
        });
        let _ = self
            .literals
            .insert((domain, lower_bound, upper_bound), literal);
        let _ = self.definition_of_literal.insert(literal_domain, index);

        literal
    }

    /// Rewrites a predicate over an interval literal into the predicates over the interval
    /// variable which it implies; other predicates are returned unchanged.
    ///
    /// - `l` is rewritten to `[x >= a] /\ [x <= b]`
    /// - `!l` is rewritten to `[x != v]` for all `v` in `[a, b]`
    #[allow(unused, reason = "Used when checking propagations")]
    pub(crate) fn expand(&self, predicate: Predicate) -> Vec<Predicate> {
        let Some(definition) = self.definition_of(predicate.get_domain()) else {
            return vec![predicate];
        };
        let IntervalDefinition {
            domain,
            lower_bound,
            upper_bound,
            ..
        } = definition;

        // The literal is a 0-1 variable, so we determine which value the predicate fixes it to.
        let rhs = predicate.get_right_hand_side();
        let literal_value = match predicate.get_predicate_type() {
            PredicateType::LowerBound => (rhs >= 1).then_some(true),
            PredicateType::UpperBound => (rhs <= 0).then_some(false),
            PredicateType::Equal => Some(rhs >= 1),
            PredicateType::NotEqual => Some(rhs <= 0),
        };

        match literal_value {
            Some(true) => vec![
                predicate,
                predicate!(domain >= lower_bound),
                predicate!(domain <= upper_bound),
            ],
            Some(false) => std::iter::once(predicate)
                .chain((lower_bound..=upper_bound).map(|value| predicate!(domain != value)))
                .collect(),
            None => vec![predicate],
        }
    }

    /// Sets the propagator which enforces the definitions.
    pub(crate) fn set_propagator(
        &mut self,
        handle: PropagatorHandle<IntervalDefinitionPropagator>,
        inference_code: InferenceCode,
    ) {
        self.handle = Some(handle);
        self.inference_code = Some(inference_code);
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
    /// The number of definitions in the registry which have been added to the definitions queue.
    num_known_definitions: usize,
}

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

    /// Empties the definitions queue, moving the definitions which have an unassigned literal to
    /// the pending definitions.
    ///
    /// Returns true if any definition was moved, in which case the propagator should be enqueued.
    pub(crate) fn move_unassigned_definitions_to_pending(
        &mut self,
        assignments: &Assignments,
        interval_literals: &IntervalLiterals,
    ) -> bool {
        for index in self.num_known_definitions..interval_literals.num_definitions() {
            self.add_to_definitions_queue(index);
        }
        self.num_known_definitions = interval_literals.num_definitions();

        let mut moved_any = false;
        while let Some(index) = self.definitions_queue.pop() {
            let _ = self.is_in_definitions_queue.remove(index);

            let literal = interval_literals.definition(index).literal;
            if !assignments.is_domain_assigned(&literal.get_integer_variable()) {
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
        _: NotificationContext,
        local_id: LocalId,
        _: OpaqueDomainEvent,
    ) -> EnqueueDecision {
        self.add_to_pending(local_id.unpack() as usize);
        EnqueueDecision::Enqueue
    }

    fn notify_backtrack(&mut self, _: Domains, local_id: LocalId, _: OpaqueDomainEvent) {
        self.add_to_definitions_queue(local_id.unpack() as usize);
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
                for value in lower_bound..=upper_bound {
                    if context.contains(&domain, value) {
                        context.post(
                            predicate!(domain != value),
                            (
                                PropositionalConjunction::from(literal_false),
                                inference_code,
                            ),
                        )?;
                    }
                }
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
            } else if (lower_bound..=upper_bound).all(|value| !context.contains(&domain, value)) {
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
    use crate::predicate;
    use crate::propagation::ReadDomains;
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
    fn same_interval_gives_same_literal() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);

        let first = state.get_propagation_context().interval_literal(x, 3, 6);
        let second = state.get_propagation_context().interval_literal(x, 3, 6);

        assert_eq!(first, second);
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
}
