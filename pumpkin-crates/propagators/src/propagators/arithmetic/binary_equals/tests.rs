use pumpkin_core::propagation::ConstraintDescription;
use pumpkin_core::propagation::SolutionCheck;
use pumpkin_core::state::State;
use pumpkin_core::variables::TransformableVariable;

use super::BinaryEqualsDescription;
use crate::StateExt;
use crate::fixed_domains;
use crate::propagators::arithmetic::BinaryEqualsPropagatorArgs;

#[test]
fn test_propagation_of_bounds() {
    let mut state = State::default();
    let a = state.new_interval_variable(0, 5, None);
    let b = state.new_interval_variable(3, 7, None);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    state.propagate_to_fixed_point().expect("no conflict");

    state.assert_bounds(a, 3, 5);
    state.assert_bounds(b, 3, 5);
}

#[test]
fn checker_handles_scaled_view() {
    let mut state = State::default();
    let a = state.new_interval_variable(1, 7, None);
    let x = state.new_interval_variable(0, 5, None);
    let b = x.scaled(2);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    state.propagate_to_fixed_point().expect("no conflict");

    state.assert_bounds(a, 2, 6);
    state.assert_bounds(x, 1, 3);

    // `b = 2x` cannot take odd values, so neither can `a`.
    assert!(!state.contains(a, 3));
    assert!(!state.contains(a, 5));
}

#[test]
fn negatively_scaled_view_as_lhs() {
    let mut state = State::default();
    let x = state.new_interval_variable(0, 5, None);
    let a = x.scaled(-2);
    let b = state.new_interval_variable(-7, -1, None);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    state.propagate_to_fixed_point().expect("no conflict");

    state.assert_bounds(x, 1, 3);
    let b_domain = (-7..=-1)
        .filter(|&value| state.contains(b, value))
        .collect::<Vec<_>>();
    assert_eq!(b_domain, vec![-6, -4, -2]);
}

#[test]
fn negatively_scaled_and_offset_view_as_rhs() {
    let mut state = State::default();
    let a = state.new_interval_variable(-10, 10, None);
    let x = state.new_interval_variable(0, 3, None);
    let b = x.scaled(-3).offset(2);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    state.propagate_to_fixed_point().expect("no conflict");

    state.assert_bounds(x, 0, 3);
    let a_domain = (-10..=10)
        .filter(|&value| state.contains(a, value))
        .collect::<Vec<_>>();
    assert_eq!(a_domain, vec![-7, -4, -1, 2]);
}

#[test]
fn negated_view_propagates_holes() {
    let mut state = State::default();
    let x = state.new_sparse_variable(vec![1, 3, 4], None);
    let a = x.scaled(-1);
    let b = state.new_interval_variable(-5, 0, None);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    state.propagate_to_fixed_point().expect("no conflict");

    let b_domain = (-5..=0)
        .filter(|&value| state.contains(b, value))
        .collect::<Vec<_>>();
    assert_eq!(b_domain, vec![-4, -3, -1]);
}

#[test]
fn two_scaled_views_only_keep_common_multiples() {
    let mut state = State::default();
    let x = state.new_interval_variable(-6, 6, None);
    let y = state.new_interval_variable(-4, 4, None);
    let a = x.scaled(2);
    let b = y.scaled(-3);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    state.propagate_to_fixed_point().expect("no conflict");

    // `2x == -3y` only holds for multiples of 6.
    let x_domain = (-6..=6)
        .filter(|&value| state.contains(x, value))
        .collect::<Vec<_>>();
    assert_eq!(x_domain, vec![-6, -3, 0, 3, 6]);
    let y_domain = (-4..=4)
        .filter(|&value| state.contains(y, value))
        .collect::<Vec<_>>();
    assert_eq!(y_domain, vec![-4, -2, 0, 2, 4]);
}

#[test]
fn test_propagation_of_holes() {
    let mut state = State::default();
    let a = state.new_sparse_variable(vec![2, 4, 6, 9], None);
    let b = state.new_sparse_variable(vec![3, 4, 7, 9], None);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    state.propagate_to_fixed_point().expect("no conflict");

    state.assert_bounds(a, 4, 9);
    state.assert_bounds(b, 4, 9);

    for i in 5..=8 {
        assert!(!state.contains(a, i));
        assert!(!state.contains(b, i));
    }
}

#[allow(deprecated, reason = "Uses TestSolver for EnqueueDecision assertions")]
#[test]
fn test_propagation_of_holes_incremental() {
    use pumpkin_core::TestSolver;
    use pumpkin_core::propagation::EnqueueDecision;

    let mut solver = TestSolver::default();
    let a = solver.new_variable(2, 9);
    let b = solver.new_variable(3, 9);
    let constraint_tag = solver.new_constraint_tag();

    let propagator = solver
        .new_propagator(BinaryEqualsPropagatorArgs {
            constraint_description: BinaryEqualsDescription { a, b },
            constraint_tag,
        })
        .expect("Expected result to be okay");

    solver.assert_bounds(a, 3, 9);
    solver.assert_bounds(b, 3, 9);

    let should_enqueue = solver.remove_and_notify(propagator, a, 5);
    assert_eq!(should_enqueue, EnqueueDecision::Enqueue);

    let should_enqueue = solver.remove_and_notify(propagator, a, 6);
    assert_eq!(should_enqueue, EnqueueDecision::Enqueue);

    let should_enqueue = solver.remove_and_notify(propagator, b, 4);
    assert_eq!(should_enqueue, EnqueueDecision::Enqueue);

    let result = solver.propagate(propagator);
    assert!(result.is_ok());

    assert!(!solver.contains(b, 5));
    assert!(!solver.contains(b, 6));
    assert!(!solver.contains(a, 4));
}

#[test]
fn test_conflict() {
    let mut state = State::default();
    let a = state.new_interval_variable(0, 5, None);
    let b = state.new_interval_variable(6, 9, None);
    let constraint_tag = state.new_constraint_tag();

    let _ = state.add_propagator(BinaryEqualsPropagatorArgs {
        constraint_description: BinaryEqualsDescription { a, b },
        constraint_tag,
    });
    let _ = state
        .propagate_to_fixed_point()
        .expect_err("expected conflict");
}

#[test]
fn binary_equality_compares_the_values() {
    let (variables, domains) = fixed_domains(&[2, 2, 3]);

    assert_eq!(
        BinaryEqualsDescription {
            a: variables[0],
            b: variables[1],
        }
        .check_solution(&domains),
        SolutionCheck::ConstraintSatisfied
    );
    assert_eq!(
        BinaryEqualsDescription {
            a: variables[0],
            b: variables[2],
        }
        .check_solution(&domains),
        SolutionCheck::ConstraintViolated
    );
}
