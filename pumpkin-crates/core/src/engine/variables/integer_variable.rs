use std::fmt::Debug;

use enumset::EnumSet;
use pumpkin_checking::CheckerVariable;

use super::TransformableVariable;
use crate::engine::Assignments;
use crate::engine::notifications::DomainEvent;
use crate::engine::notifications::OpaqueDomainEvent;
use crate::engine::notifications::Watchers;
use crate::engine::predicates::predicate_constructor::PredicateConstructor;
use crate::engine::variables::DomainId;
use crate::predicates::Predicate;
use crate::propagation::EventTarget;

/// A trait specifying the required behaviour of an integer variable such as retrieving a
/// lower-bound ([`IntegerVariable::lower_bound`]).
pub trait IntegerVariable:
    Clone
    + PredicateConstructor<Value = i32>
    + TransformableVariable<Self::AffineView>
    + Debug
    + CheckerVariable<Predicate>
    + EventTarget
{
    type AffineView: IntegerVariable;

    /// Get the lower bound of the variable.
    fn lower_bound(&self, assignment: &Assignments) -> i32;

    /// Get the lower bound of the variable at the given trail position.
    fn lower_bound_at_trail_position(&self, assignment: &Assignments, trail_position: usize)
    -> i32;

    /// Get the upper bound of the variable.
    fn upper_bound(&self, assignment: &Assignments) -> i32;

    /// Get the upper bound of the variable at the given trail position.
    fn upper_bound_at_trail_position(&self, assignment: &Assignments, trail_position: usize)
    -> i32;

    /// Determine whether the value is in the domain of this variable.
    fn contains(&self, assignment: &Assignments, value: i32) -> bool;

    /// Determine whether the value is in the domain of this variable at the given trail position.
    fn contains_at_trail_position(
        &self,
        assignment: &Assignments,
        value: i32,
        trail_position: usize,
    ) -> bool;

    /// Iterate over the values of the domain.
    fn iterate_domain(&self, assignment: &Assignments) -> impl Iterator<Item = i32>;

    /// Remove the watcher on this variable.
    fn unwatch_all(&self, watchers: &mut Watchers<'_>);

    fn watch_all_backtrack(&self, watchers: &mut Watchers<'_>, events: EnumSet<DomainEvent>);

    /// Decode a domain event for this variable.
    fn unpack_event(&self, event: OpaqueDomainEvent) -> DomainEvent;

    /// Returns all of the holes in the domain which were created at the current decision level
    fn get_holes_at_current_checkpoint(
        &self,
        assignments: &Assignments,
    ) -> impl Iterator<Item = i32>;

    /// Returns all of the holes in the domain
    fn get_holes(&self, assignments: &Assignments) -> impl Iterator<Item = i32>;

    /// Returns which values of the underlying domain of this variable correspond to the values
    /// `start..=end` of this variable; see [`RangeOfUnderlyingDomain`].
    ///
    /// For example:
    /// - For the domain `x`, `start = 2`, and `end = 5`, this returns `Domain(x, 2, 5)`.
    /// - For `y = 2x + 1`, `start = 4`, and `end = 9`, this returns `Domain(x, 2, 4)`.
    /// - For `y = -x`, `start = -8`, and `end = -5`, this returns `Domain(x, 5, 8)`.
    /// - For `y = 2x`, `start = 3`, and `end = 3`, this returns `Empty`.
    /// - For the constant `4`, `start = 2`, and `end = 5`, this returns `Constant(4)`.
    fn range_of_underlying_domain(&self, start: i32, end: i32) -> RangeOfUnderlyingDomain;
}

/// The values of the underlying domain of an [`IntegerVariable`] which correspond to a range of
/// values `start..=end` of the variable (see [`IntegerVariable::range_of_underlying_domain`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RangeOfUnderlyingDomain {
    /// The values `start..=end` of the variable correspond to the (non-empty) range
    /// `range_start..=range_end` of the domain `domain_id`.
    Domain {
        domain_id: DomainId,
        range_start: i32,
        range_end: i32,
    },
    /// The variable is the constant `value`, which is in `start..=end`.
    Constant(i32),
    /// No value of the variable can be in `start..=end`.
    Empty,
}
