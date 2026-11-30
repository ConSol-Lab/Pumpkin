//! The definitions of the interval literals and the registry which maps intervals to their
//! literals; see the [module documentation](super).

use super::IntervalDefinitionPropagator;
use super::domain_local_id;
use super::literal_local_id;
use crate::containers::HashMap;
use crate::containers::KeyedVec;
use crate::engine::Assignments;
use crate::engine::notifications::DomainEvent;
use crate::engine::notifications::DomainEvents;
use crate::engine::notifications::NotificationEngine;
use crate::predicate;
use crate::predicates::Predicate;
use crate::predicates::PredicateType;
#[cfg(doc)]
use crate::propagation::LocalId;
use crate::propagation::PropagatorVarId;
use crate::pumpkin_assert_simple;
use crate::state::PropagatorHandle;
use crate::variables::DomainId;
use crate::variables::Literal;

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
    /// Maps `(domain, lower_bound, upper_bound)` to the corresponding literal.
    literals: HashMap<(DomainId, i32, i32), Literal>,
    /// The definitions; the index of a definition determines its [`LocalId`]s (see the module
    /// documentation).
    definitions: Vec<IntervalDefinition>,
    /// Maps the domain of an interval literal to the index of its definition.
    definition_of_literal: HashMap<DomainId, usize>,
    /// Maps each interval variable to its slot (if it has one); the interval variable is
    /// registered for events once, using the slot (rather than once for every definition over
    /// it). It only grows up to the largest interval variable which has a definition.
    slot_of_domain: KeyedVec<DomainId, Option<usize>>,
    /// For every slot, the indices of the definitions over the corresponding interval variable.
    definitions_per_slot: Vec<Vec<usize>>,
    /// For every definition, the slot of its interval variable.
    slot_of_definition: Vec<usize>,
}

impl IntervalLiterals {
    pub(crate) fn handle(&self) -> Option<PropagatorHandle<IntervalDefinitionPropagator>> {
        self.handle
    }

    pub(crate) fn num_definitions(&self) -> usize {
        self.definitions.len()
    }

    pub(crate) fn definition(&self, index: usize) -> IntervalDefinition {
        self.definitions[index]
    }

    /// Returns the indices of the definitions over the interval variable with the provided slot.
    #[cfg(test)]
    pub(crate) fn definitions_over(&self, slot: usize) -> &[usize] {
        &self.definitions_per_slot[slot]
    }

    /// Returns the slot of the interval variable of the definition with the provided index.
    pub(crate) fn slot_of(&self, index: usize) -> usize {
        self.slot_of_definition[index]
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

        // The interval variable is only registered for the first definition over it.
        self.slot_of_domain.accomodate(domain, None);
        let slot = match self.slot_of_domain[domain] {
            Some(slot) => slot,
            None => {
                let slot = self.definitions_per_slot.len();
                self.definitions_per_slot.push(Vec::new());
                self.slot_of_domain[domain] = Some(slot);

                let domain_var = PropagatorVarId {
                    propagator: handle.propagator_id(),
                    variable: domain_local_id(slot),
                };
                // An assignment of the interval variable always coincides with a lower-bound or
                // upper-bound event, so the definitions do not need to be notified of it
                // separately.
                notification_engine.register(
                    domain,
                    DomainEvents::BOUNDS.events() | DomainEvent::Removal,
                    domain_var,
                );

                slot
            }
        };
        self.definitions_per_slot[slot].push(index);
        self.slot_of_definition.push(slot);

        let literal_var = PropagatorVarId {
            propagator: handle.propagator_id(),
            variable: literal_local_id(index),
        };
        notification_engine.register(literal_domain, DomainEvents::ASSIGN.events(), literal_var);
        notification_engine.watch_all_backtrack(
            literal_domain,
            DomainEvents::ASSIGN.events(),
            literal_var,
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
            PredicateType::NotInInterval | PredicateType::InInterval => {
                unreachable!(
                    "interval literals are 0-1 domains, over which there are no interval predicates"
                )
            }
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
    ) {
        self.handle = Some(handle);
    }
}

#[cfg(test)]
mod tests {
    use crate::state::State;

    #[test]
    fn same_interval_gives_same_literal() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);

        let first = state.get_propagation_context().interval_literal(x, 3, 6);
        let second = state.get_propagation_context().interval_literal(x, 3, 6);

        assert_eq!(first, second);
    }

    #[test]
    fn definitions_over_the_same_variable_share_a_slot() {
        let mut state = State::default();
        state.add_interval_definition_propagator();
        let x = state.new_interval_variable(0, 10, None);
        let y = state.new_interval_variable(0, 10, None);

        let _ = state.get_propagation_context().interval_literal(x, 1, 3);
        let _ = state.get_propagation_context().interval_literal(y, 1, 3);
        let _ = state.get_propagation_context().interval_literal(x, 5, 8);

        assert_eq!(state.interval_literals.definitions_over(0), &[0, 2]);
        assert_eq!(state.interval_literals.definitions_over(1), &[1]);
    }
}
