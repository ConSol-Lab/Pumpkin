use super::BinaryEqualsChecker;
use crate::AtomicConstraint;
use crate::CheckerVariable;
use crate::ConflictChecker;
use crate::IntExt;

impl<Lhs, Rhs, Atomic> ConflictChecker<Atomic> for BinaryEqualsChecker<Lhs, Rhs>
where
    Atomic: AtomicConstraint,
    Lhs: CheckerVariable<Atomic>,
    Rhs: CheckerVariable<Atomic>,
{
    fn check(
        &self,
        mut state: crate::VariableState<Atomic>,
        _: &[Atomic],
        _: Option<&Atomic>,
    ) -> bool {
        // We apply the domain of each variable to the other. If the state remains consistent, then
        // the step is unsound!
        //
        // Both directions are needed since the domain of one of the variables can be unbounded
        // (and thus have no holes which can be listed) while its holes are implied by the other
        // variable; e.g., `[a == 3]` with `b = 2x` and no premises.
        let consistent = apply_domain(&mut state, &self.rhs, &self.lhs)
            && apply_domain(&mut state, &self.lhs, &self.rhs);

        !consistent
    }
}

/// Applies the domain of `from` to `to` in `state`, returning whether `state` is still consistent.
fn apply_domain<Atomic: AtomicConstraint>(
    state: &mut crate::VariableState<Atomic>,
    from: &impl CheckerVariable<Atomic>,
    to: &impl CheckerVariable<Atomic>,
) -> bool {
    let mut consistent = true;

    if let IntExt::Int(value) = from.induced_upper_bound(state) {
        consistent &= state.apply(&to.atomic_less_than(value));
    }

    if let IntExt::Int(value) = from.induced_lower_bound(state) {
        consistent &= state.apply(&to.atomic_greater_than(value));
    }

    for value in from.induced_holes(state).collect::<Vec<_>>() {
        consistent &= state.apply(&to.atomic_not_equal(value));
    }

    consistent
}
