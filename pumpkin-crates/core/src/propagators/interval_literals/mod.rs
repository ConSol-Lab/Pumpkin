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
//! definitions in this queue which require propagation are moved to the regular propagation queue
//! (see [`State::propagate_to_fixed_point`]).
//!
//! In general, a definition is only enqueued if propagating it would change the domains (see
//! `requires_propagation`). For example, assigning the literal of a definition (which can be done
//! by the propagator itself) leads to an event on the literal, but nothing needs to be propagated
//! if the domain of `x` already reflects the value of the literal.
//!
//! Once the literal of a definition is assigned and the definition has been propagated, events on
//! `x` cannot lead to further propagations of the definition; hence, these events are ignored
//! (see [`IntervalDefinitionPropagator::notify`]).
//!
//! Many definitions can be over the same `x`. Rather than registering `x` once for every
//! definition (which would lead to one notification per definition for every event on `x`), `x`
//! is registered once, and the propagator determines which definitions over `x` are affected by
//! an event (see [`IntervalLiterals::slot_of`]). To distinguish the events on `x` from those on the
//! literals, `x` is registered with the [`LocalId`] `2 * s`, where `s` is the slot of `x`, and the
//! literal of the definition with index `i` with the [`LocalId`] `2 * i + 1`.
//!
//! Since events on `x` cannot affect definitions of which the literal is assigned, the propagator
//! keeps track of the definitions over every `x` of which the literal is unassigned, and only
//! considers these definitions for an event on `x`.

mod definitions;
mod propagator;

pub(crate) use definitions::*;
pub(crate) use propagator::*;

#[cfg(doc)]
use crate::propagation::LocalId;
#[cfg(doc)]
use crate::propagation::Propagator;
#[cfg(doc)]
use crate::state::State;
