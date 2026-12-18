use std::cmp::Ordering;

use enumset::EnumSet;
use pumpkin_checking::CheckerVariable;
use pumpkin_checking::IntExt;

use super::TransformableVariable;
use crate::engine::Assignments;
use crate::engine::notifications::DomainEvent;
use crate::engine::notifications::OpaqueDomainEvent;
use crate::engine::notifications::Watchers;
use crate::engine::predicates::predicate::Predicate;
use crate::engine::predicates::predicate_constructor::PredicateConstructor;
use crate::engine::variables::DomainId;
use crate::engine::variables::IntegerVariable;
use crate::engine::variables::RangeOfUnderlyingDomain;
use crate::math::num_ext::NumExt;
use crate::propagation::EventDispatcher;
use crate::propagation::EventTarget;
use crate::propagation::LocalId;

/// Models the constraint `y = ax + b`, by expressing the domain of `y` as a transformation of the
/// domain of `x`.
#[derive(Clone, Copy, Hash, Eq, PartialEq)]
pub struct AffineView<Inner> {
    pub(crate) inner: Inner,
    pub(crate) scale: i32,
    pub(crate) offset: i32,
}

impl<Inner> AffineView<Inner> {
    pub fn new(inner: Inner, scale: i32, offset: i32) -> Self {
        assert_ne!(scale, 0, "Multiplication by zero is not invertable");
        AffineView {
            inner,
            scale,
            offset,
        }
    }

    pub fn inner(&self) -> &Inner {
        &self.inner
    }

    /// Apply the inverse transformation of this view on a value, to go from the value in the domain
    /// of `self` to a value in the domain of `self.inner`.
    fn invert(&self, value: i32, rounding: Rounding) -> i32 {
        let inverted_translation = value - self.offset;

        match rounding {
            Rounding::Up => <i32 as NumExt>::div_ceil(inverted_translation, self.scale),
            Rounding::Down => <i32 as NumExt>::div_floor(inverted_translation, self.scale),
        }
    }

    fn map(&self, value: i32) -> i32 {
        self.scale * value + self.offset
    }
}

impl<Inner: EventTarget> EventTarget for AffineView<Inner> {
    fn register(
        &self,
        registration: &mut impl EventDispatcher,
        mut events: EnumSet<DomainEvent>,
        local_id: LocalId,
    ) {
        let bound = DomainEvent::LowerBound | DomainEvent::UpperBound;
        let intersection = events.intersection(bound);
        if intersection.len() == 1 && self.scale.is_negative() {
            events = events.symmetric_difference(bound);
        }
        self.inner.register(registration, events, local_id);
    }
}

impl<Var: IntegerVariable> CheckerVariable<Predicate> for AffineView<Var> {
    fn does_atomic_constrain_self(&self, atomic: &Predicate) -> bool {
        self.inner.does_atomic_constrain_self(atomic)
    }

    fn atomic_less_than(&self, value: i32) -> Predicate {
        use crate::predicate;

        predicate![self <= value]
    }

    fn atomic_greater_than(&self, value: i32) -> Predicate {
        use crate::predicate;

        predicate![self >= value]
    }

    fn atomic_equal(&self, value: i32) -> Predicate {
        use crate::predicate;

        predicate![self == value]
    }

    fn atomic_not_equal(&self, value: i32) -> Predicate {
        use crate::predicate;

        predicate![self != value]
    }

    fn induced_lower_bound(
        &self,
        variable_state: &pumpkin_checking::VariableState<Predicate>,
    ) -> IntExt {
        if self.scale.is_positive() {
            match self.inner.induced_lower_bound(variable_state) {
                IntExt::Int(value) => IntExt::Int(self.map(value)),
                bound => bound,
            }
        } else {
            match self.inner.induced_upper_bound(variable_state) {
                IntExt::Int(value) => IntExt::Int(self.map(value)),
                IntExt::NegativeInf => IntExt::PositiveInf,
                IntExt::PositiveInf => IntExt::NegativeInf,
            }
        }
    }

    fn induced_upper_bound(
        &self,
        variable_state: &pumpkin_checking::VariableState<Predicate>,
    ) -> IntExt {
        if self.scale.is_positive() {
            match self.inner.induced_upper_bound(variable_state) {
                IntExt::Int(value) => IntExt::Int(self.map(value)),
                bound => bound,
            }
        } else {
            match self.inner.induced_lower_bound(variable_state) {
                IntExt::Int(value) => IntExt::Int(self.map(value)),
                IntExt::NegativeInf => IntExt::PositiveInf,
                IntExt::PositiveInf => IntExt::NegativeInf,
            }
        }
    }

    fn induced_fixed_value(
        &self,
        variable_state: &pumpkin_checking::VariableState<Predicate>,
    ) -> Option<i32> {
        self.inner
            .induced_fixed_value(variable_state)
            .map(|value| self.map(value))
    }

    fn induced_domain_contains(
        &self,
        variable_state: &pumpkin_checking::VariableState<Predicate>,
        value: i32,
    ) -> bool {
        let translated_value = value - self.offset;

        // If the translated value does not divide by scale, then the original value is not in the
        // domain of this affine view.
        if translated_value % self.scale != 0 {
            return false;
        }

        let unscaled_value = translated_value / self.scale;

        self.inner
            .induced_domain_contains(variable_state, unscaled_value)
    }

    fn induced_holes<'this, 'state>(
        &'this self,
        variable_state: &'state pumpkin_checking::VariableState<Predicate>,
    ) -> impl Iterator<Item = i32> + 'state
    where
        'this: 'state,
    {
        // With a scale other than 1 or -1, every value between the bounds that is not of the form
        // `scale * x + offset` is a hole as well; e.g., if `x \in [1, 3]` then the domain of `2x`
        // is `{2, 4, 6}` and its holes are `{3, 5}`. These are disjoint from the mapped holes of
        // the inner variable, which are all of that form. Without finite bounds they cannot be
        // listed.
        let unrepresentable_values = match (
            self.scale.abs() == 1,
            self.induced_lower_bound(variable_state),
            self.induced_upper_bound(variable_state),
        ) {
            (false, IntExt::Int(lower_bound), IntExt::Int(upper_bound)) => {
                lower_bound + 1..upper_bound
            }
            _ => 0..0,
        };

        self.inner
            .induced_holes(variable_state)
            .map(|value| self.map(value))
            .chain(unrepresentable_values.filter(|&value| (value - self.offset) % self.scale != 0))
    }

    fn iter_induced_domain<'this, 'state>(
        &'this self,
        variable_state: &'state pumpkin_checking::VariableState<Predicate>,
    ) -> Option<impl Iterator<Item = i32> + 'state>
    where
        'this: 'state,
    {
        self.inner
            .iter_induced_domain(variable_state)
            .map(|iter| iter.map(|value| self.map(value)))
    }
}

impl<View> IntegerVariable for AffineView<View>
where
    View: IntegerVariable,
{
    type AffineView = Self;

    fn lower_bound(&self, assignment: &Assignments) -> i32 {
        if self.scale < 0 {
            self.map(self.inner.upper_bound(assignment))
        } else {
            self.map(self.inner.lower_bound(assignment))
        }
    }

    fn lower_bound_at_trail_position(
        &self,
        assignment: &Assignments,
        trail_position: usize,
    ) -> i32 {
        if self.scale < 0 {
            self.map(
                self.inner
                    .upper_bound_at_trail_position(assignment, trail_position),
            )
        } else {
            self.map(
                self.inner
                    .lower_bound_at_trail_position(assignment, trail_position),
            )
        }
    }

    fn upper_bound(&self, assignment: &Assignments) -> i32 {
        if self.scale < 0 {
            self.map(self.inner.lower_bound(assignment))
        } else {
            self.map(self.inner.upper_bound(assignment))
        }
    }

    fn upper_bound_at_trail_position(
        &self,
        assignment: &Assignments,
        trail_position: usize,
    ) -> i32 {
        if self.scale < 0 {
            self.map(
                self.inner
                    .lower_bound_at_trail_position(assignment, trail_position),
            )
        } else {
            self.map(
                self.inner
                    .upper_bound_at_trail_position(assignment, trail_position),
            )
        }
    }

    fn contains(&self, assignment: &Assignments, value: i32) -> bool {
        if (value - self.offset) % self.scale == 0 {
            let inverted = self.invert(value, Rounding::Up);
            self.inner.contains(assignment, inverted)
        } else {
            false
        }
    }

    fn contains_at_trail_position(
        &self,
        assignment: &Assignments,
        value: i32,
        trail_position: usize,
    ) -> bool {
        if (value - self.offset) % self.scale == 0 {
            let inverted = self.invert(value, Rounding::Up);
            self.inner
                .contains_at_trail_position(assignment, inverted, trail_position)
        } else {
            false
        }
    }

    fn iterate_domain(&self, assignment: &Assignments) -> impl Iterator<Item = i32> {
        self.inner
            .iterate_domain(assignment)
            .map(|value| self.map(value))
    }

    fn unwatch_all(&self, watchers: &mut Watchers<'_>) {
        self.inner.unwatch_all(watchers);
    }

    fn watch_all_backtrack(&self, watchers: &mut Watchers<'_>, mut events: EnumSet<DomainEvent>) {
        let bound = DomainEvent::LowerBound | DomainEvent::UpperBound;
        let intersection = events.intersection(bound);
        if intersection.len() == 1 && self.scale.is_negative() {
            events = events.symmetric_difference(bound);
        }
        self.inner.watch_all_backtrack(watchers, events);
    }

    fn unpack_event(&self, event: OpaqueDomainEvent) -> DomainEvent {
        if self.scale.is_negative() {
            match self.inner.unpack_event(event) {
                DomainEvent::LowerBound => DomainEvent::UpperBound,
                DomainEvent::UpperBound => DomainEvent::LowerBound,
                event => event,
            }
        } else {
            self.inner.unpack_event(event)
        }
    }

    fn get_holes_at_current_checkpoint(
        &self,
        assignments: &Assignments,
    ) -> impl Iterator<Item = i32> {
        // The values which are not of the form `scale * x + offset` are holes at every decision
        // level, so they are not created at the current one; only the holes of `inner` are.
        self.inner
            .get_holes_at_current_checkpoint(assignments)
            .map(|value| self.map(value))
    }

    fn get_holes(&self, assignments: &Assignments) -> impl Iterator<Item = i32> {
        // With a scale other than 1 or -1, every value between the bounds that is not of the form
        // `scale * x + offset` is a hole as well; e.g., if `x \in [1, 3]` then the domain of `2x`
        // is `{2, 4, 6}` and its holes are `{3, 5}`. These are disjoint from the mapped holes of
        // the inner variable, which are all of that form.
        let unrepresentable_values = if self.scale.abs() == 1 {
            0..0
        } else {
            self.lower_bound(assignments) + 1..self.upper_bound(assignments)
        };

        self.inner
            .get_holes(assignments)
            .map(|value| self.map(value))
            .chain(unrepresentable_values.filter(|&value| (value - self.offset) % self.scale != 0))
    }

    fn range_of_underlying_domain(&self, start: i32, end: i32) -> RangeOfUnderlyingDomain {
        // The values of `inner` which are mapped into `start..=end`; the rounding is inwards, and
        // a negative scale swaps the order of the range (as for the bound predicates).
        let (inner_start, inner_end) = if self.scale < 0 {
            (
                self.invert(end, Rounding::Up),
                self.invert(start, Rounding::Down),
            )
        } else {
            (
                self.invert(start, Rounding::Up),
                self.invert(end, Rounding::Down),
            )
        };

        match self
            .inner
            .range_of_underlying_domain(inner_start, inner_end)
        {
            // The value of a constant is mapped to the value of this view.
            RangeOfUnderlyingDomain::Constant(value) => {
                RangeOfUnderlyingDomain::Constant(self.map(value))
            }
            range => range,
        }
    }
}

impl<View> TransformableVariable<AffineView<View>> for AffineView<View>
where
    View: IntegerVariable,
{
    fn scaled(&self, scale: i32) -> AffineView<View> {
        let mut result = self.clone();
        result.scale *= scale;
        result.offset *= scale;
        result
    }

    fn offset(&self, offset: i32) -> AffineView<View> {
        let mut result = self.clone();
        result.offset += offset;
        result
    }
}

impl<Var: std::fmt::Debug> std::fmt::Debug for AffineView<Var> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.scale == -1 {
            write!(f, "-")?;
        } else if self.scale != 1 {
            write!(f, "{} * ", self.scale)?;
        }

        write!(f, "({:?})", self.inner)?;

        match self.offset.cmp(&0) {
            Ordering::Less => write!(f, " - {}", -self.offset)?,
            Ordering::Equal => {}
            Ordering::Greater => write!(f, " + {}", self.offset)?,
        }

        Ok(())
    }
}

impl<Var: PredicateConstructor<Value = i32>> PredicateConstructor for AffineView<Var> {
    type Value = Var::Value;

    fn lower_bound_predicate(&self, bound: Self::Value) -> Predicate {
        if self.scale < 0 {
            let inverted_bound = self.invert(bound, Rounding::Down);
            self.inner.upper_bound_predicate(inverted_bound)
        } else {
            let inverted_bound = self.invert(bound, Rounding::Up);
            self.inner.lower_bound_predicate(inverted_bound)
        }
    }

    fn upper_bound_predicate(&self, bound: Self::Value) -> Predicate {
        if self.scale < 0 {
            let inverted_bound = self.invert(bound, Rounding::Up);
            self.inner.lower_bound_predicate(inverted_bound)
        } else {
            let inverted_bound = self.invert(bound, Rounding::Down);
            self.inner.upper_bound_predicate(inverted_bound)
        }
    }

    fn equality_predicate(&self, bound: Self::Value) -> Predicate {
        if (bound - self.offset) % self.scale == 0 {
            let inverted_bound = self.invert(bound, Rounding::Up);
            self.inner.equality_predicate(inverted_bound)
        } else {
            Predicate::trivially_false()
        }
    }

    fn disequality_predicate(&self, bound: Self::Value) -> Predicate {
        if (bound - self.offset) % self.scale == 0 {
            let inverted_bound = self.invert(bound, Rounding::Up);
            self.inner.disequality_predicate(inverted_bound)
        } else {
            Predicate::trivially_true()
        }
    }
}

impl From<DomainId> for AffineView<DomainId> {
    fn from(value: DomainId) -> Self {
        AffineView::new(value, 1, 0)
    }
}

enum Rounding {
    Up,
    Down,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::predicate;

    #[test]
    fn range_of_underlying_domain_maps_range_back_to_inner_domain() {
        let x = DomainId::new(0);
        let range_of_x = |start, end| RangeOfUnderlyingDomain::Domain {
            domain_id: x,
            start,
            end,
        };

        assert_eq!(
            x.scaled(2).offset(1).range_of_underlying_domain(4, 9),
            range_of_x(2, 4)
        );
        assert_eq!(
            x.scaled(-1).range_of_underlying_domain(-8, -5),
            range_of_x(5, 8)
        );
        assert_eq!(
            x.scaled(-3).offset(1).range_of_underlying_domain(-7, 5),
            range_of_x(-1, 2)
        );
        // No multiple of 2 is in [3, 3].
        assert_eq!(
            x.scaled(2).range_of_underlying_domain(3, 3),
            RangeOfUnderlyingDomain::Empty
        );

        // The value of a constant is returned if it is in the range.
        assert_eq!(
            4.range_of_underlying_domain(2, 5),
            RangeOfUnderlyingDomain::Constant(4)
        );
        assert_eq!(
            4.range_of_underlying_domain(5, 8),
            RangeOfUnderlyingDomain::Empty
        );
        // The value of a view over a constant is mapped to the value of the view.
        assert_eq!(
            AffineView::new(4, -2, 1).range_of_underlying_domain(-8, 0),
            RangeOfUnderlyingDomain::Constant(-7)
        );
    }

    #[test]
    fn scaling_an_affine_view() {
        let view = AffineView::new(DomainId::new(0), 3, 4);
        assert_eq!(3, view.scale);
        assert_eq!(4, view.offset);
        let scaled_view = view.scaled(6);
        assert_eq!(18, scaled_view.scale);
        assert_eq!(24, scaled_view.offset);
    }

    #[test]
    fn offsetting_an_affine_view() {
        let view = AffineView::new(DomainId::new(0), 3, 4);
        assert_eq!(3, view.scale);
        assert_eq!(4, view.offset);
        let scaled_view = view.offset(6);
        assert_eq!(3, scaled_view.scale);
        assert_eq!(10, scaled_view.offset);
    }

    #[test]
    fn affine_view_obtaining_a_bound_should_round_optimistically_in_inner_domain() {
        let domain = DomainId::new(0);
        let view = AffineView::new(domain, 2, 0);

        assert_eq!(predicate!(domain >= 1), predicate!(view >= 1));
        assert_eq!(predicate!(domain >= -1), predicate!(view >= -3));
        assert_eq!(predicate!(domain <= 0), predicate!(view <= 1));
        assert_eq!(predicate!(domain <= -3), predicate!(view <= -5));
    }

    #[test]
    fn test_negated_variable_has_bounds_rounded_correctly() {
        let domain = DomainId::new(0);
        let view = AffineView::new(domain, -2, 0);

        assert_eq!(predicate!(view <= -3), predicate!(domain >= 2));
        assert_eq!(predicate!(view >= 5), predicate!(domain <= -3));
    }

    #[test]
    fn the_holes_of_a_scaled_view_are_the_values_it_skips() {
        let mut state = crate::state::State::default();
        let domain = state.new_interval_variable(0, 3, None);
        let view = domain.scaled(2).offset(1);

        let domains = pumpkin_checking::VariableState::prepare_for_conflict_check(
            [
                predicate!(domain >= 0),
                predicate!(domain <= 3),
                predicate!(domain != 1),
            ],
            None,
        )
        .expect("the predicates are consistent");

        // The view takes the values 1, 5 and 7.
        let mut holes = view.induced_holes(&domains).collect::<Vec<_>>();
        holes.sort();
        assert_eq!(holes, vec![2, 3, 4, 6]);
    }

    #[test]
    fn get_holes_of_a_scaled_view_includes_unrepresentable_values() {
        let mut state = crate::state::State::default();
        let domain = state.new_interval_variable(0, 3, None);
        let _ = state
            .post(predicate!(domain != 1))
            .expect("non-empty domain");
        let view = domain.scaled(2).offset(1);

        // The view takes the values 1, 5 and 7.
        let mut holes = view.get_holes(&state.assignments).collect::<Vec<_>>();
        holes.sort();
        assert_eq!(holes, vec![2, 3, 4, 6]);
    }

    #[test]
    fn get_holes_of_a_negatively_scaled_view_includes_unrepresentable_values() {
        let mut state = crate::state::State::default();
        let domain = state.new_interval_variable(0, 3, None);
        let _ = state
            .post(predicate!(domain != 1))
            .expect("non-empty domain");
        let view = domain.scaled(-2).offset(1);

        // The view takes the values -5, -3 and 1.
        let mut holes = view.get_holes(&state.assignments).collect::<Vec<_>>();
        holes.sort();
        assert_eq!(holes, vec![-4, -2, -1, 0]);
    }

    #[test]
    fn get_holes_of_a_scaled_view_over_negative_values_includes_unrepresentable_values() {
        let mut state = crate::state::State::default();
        let domain = state.new_interval_variable(-2, 1, None);
        let view = domain.scaled(3).offset(-1);

        // The view takes the values -7, -4, -1 and 2.
        let mut holes = view.get_holes(&state.assignments).collect::<Vec<_>>();
        holes.sort();
        assert_eq!(holes, vec![-6, -5, -3, -2, 0, 1]);
    }

    #[test]
    fn get_holes_of_a_negated_view_are_the_negated_holes() {
        let mut state = crate::state::State::default();
        let domain = state.new_interval_variable(0, 3, None);
        let _ = state
            .post(predicate!(domain != 1))
            .expect("non-empty domain");
        let view = domain.scaled(-1).offset(2);

        // The view takes the values -1, 0 and 2.
        assert_eq!(
            view.get_holes(&state.assignments).collect::<Vec<_>>(),
            vec![1]
        );
    }

    #[test]
    fn the_holes_of_a_negatively_scaled_view_are_the_values_it_skips() {
        let mut state = crate::state::State::default();
        let domain = state.new_interval_variable(0, 3, None);
        let view = domain.scaled(-2).offset(1);

        let domains = pumpkin_checking::VariableState::prepare_for_conflict_check(
            [
                predicate!(domain >= 0),
                predicate!(domain <= 3),
                predicate!(domain != 1),
            ],
            None,
        )
        .expect("the predicates are consistent");

        // The view takes the values -5, -3 and 1.
        let mut holes = view.induced_holes(&domains).collect::<Vec<_>>();
        holes.sort();
        assert_eq!(holes, vec![-4, -2, -1, 0]);
    }
}
