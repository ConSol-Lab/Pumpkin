#![allow(deprecated, reason = "Will be refactored")]

use pumpkin_checking::checkers::NogoodChecker;

use super::NogoodPropagator;
use crate::conjunction;
use crate::containers::StorageKey;
use crate::engine::constraint_satisfaction_solver::NogoodLabel;
use crate::engine::test_solver::TestSolver;
use crate::predicate;
use crate::proof::ConstraintTag;
use crate::proof::InferenceCode;
use crate::propagation::Priority;
use crate::propagators::nogoods::LearningOptions;
use crate::propagators::nogoods::NogoodPropagatorConstructor;
use crate::propagators::nogoods::PropagationMode;
use crate::state::State;

#[test]
fn ternary_nogood_propagate() {
    let mut solver = TestSolver::default();
    let inference_code = InferenceCode::unknown_label(ConstraintTag::create_from_index(0));
    let dummy = solver.new_variable(0, 1);
    let a = solver.new_variable(1, 3);
    let b = solver.new_variable(-4, 4);
    let c = solver.new_variable(-10, 20);

    let id = solver.nogood_handle.propagator_id();

    let _ = solver.increase_lower_bound_and_notify(id, dummy.id(), dummy, 1);

    let nogood = conjunction!([a >= 2] & [b >= 1] & [c >= 10]);
    {
        let (nogood_propagator, mut context) = solver
            .state
            .get_propagator_mut_with_context(solver.nogood_handle);
        let nogood_propagator: &mut NogoodPropagator = nogood_propagator.unwrap();

        nogood_propagator.add_nogood(nogood.into(), inference_code, &mut context);
    }

    let _ = solver.increase_lower_bound_and_notify(id, a.id(), a, 3);
    let _ = solver.increase_lower_bound_and_notify(id, b.id(), b, 0);

    solver.propagate_until_fixed_point(id).expect("");

    let _ = solver.increase_lower_bound_and_notify(id, c.id(), c, 15);

    solver.propagate(id).expect("");

    assert_eq!(solver.upper_bound(b), 0);

    let reason_lb = solver.get_reason_int(predicate!(b <= 0));
    assert_eq!(conjunction!([a >= 2] & [c >= 10]), reason_lb);
}

#[test]
fn unsat() {
    let mut solver = TestSolver::default();
    let inference_code = InferenceCode::unknown_label(ConstraintTag::create_from_index(0));
    let a = solver.new_variable(1, 3);
    let b = solver.new_variable(-4, 4);
    let c = solver.new_variable(-10, 20);

    let id = solver.nogood_handle.propagator_id();

    let nogood = conjunction!([a >= 2] & [b >= 1] & [c >= 10]);
    {
        let (nogood_propagator, mut context) = solver
            .state
            .get_propagator_mut_with_context(solver.nogood_handle);
        let nogood_propagator: &mut NogoodPropagator = nogood_propagator.unwrap();

        nogood_propagator.add_nogood(nogood.into(), inference_code, &mut context);
    }

    let _ = solver.increase_lower_bound_and_notify(id, a.id(), a, 3);
    let _ = solver.increase_lower_bound_and_notify(id, b.id(), b, 1);
    let _ = solver.increase_lower_bound_and_notify(id, c.id(), c, 15);

    let result = solver.propagate_until_fixed_point(id);
    assert!(result.is_err());
}

/// The first two predicates of the nogood hold at the root. Without `check-propagations` the
/// nogood is preprocessed and such predicates are removed, so this only fails with
/// `check-propagations`, under which the input nogood is stored: a watcher on a predicate that
/// is already true is never notified.
#[test]
fn nogood_with_root_satisfied_predicates_propagates() {
    assert_root_satisfied_predicates_do_not_prevent_propagation(PropagationMode::UnitPropagation);
}

/// As [`nogood_with_root_satisfied_predicates_propagates`], under extended nogood propagation.
#[test]
fn nogood_with_root_satisfied_predicates_propagates_under_extended_propagation() {
    assert_root_satisfied_predicates_do_not_prevent_propagation(
        PropagationMode::ExtendedNogoodPropagation,
    );
}

fn assert_root_satisfied_predicates_do_not_prevent_propagation(propagation_mode: PropagationMode) {
    let mut state = State::default();
    let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
        0,
        LearningOptions::default(),
        propagation_mode,
        Priority::High,
    ));
    let x1 = state.new_interval_variable(1, 4, None);
    let x2 = state.new_interval_variable(1, 4, None);
    let x3 = state.new_interval_variable(1, 4, None);
    let x4 = state.new_interval_variable(1, 4, None);

    let _ = state
        .post(predicate!(x1 == 4))
        .expect("the value is in the domain");
    let _ = state
        .post(predicate!(x2 == 3))
        .expect("the value is in the domain");
    state
        .propagate_to_fixed_point()
        .expect("no conflict at the root");

    // The predicates that hold at the root come first.
    let nogood = vec![
        predicate!(x1 == 4),
        predicate!(x2 == 3),
        predicate!(x3 == 1),
        predicate!(x4 == 2),
    ];
    let constraint_tag = state.new_constraint_tag();
    let inference_code = state.add_conflict_checker(
        constraint_tag,
        NogoodLabel,
        NogoodChecker {
            nogood: nogood.clone().into(),
        },
    );
    let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
    nogood_propagator
        .expect("the handle refers to the nogood propagator")
        .add_nogood(nogood, inference_code, &mut context);
    state.propagate_to_fixed_point().expect("no conflict");

    state.new_checkpoint();
    let _ = state
        .post(predicate!(x3 == 1))
        .expect("the value is in the domain");
    state.propagate_to_fixed_point().expect("no conflict");

    assert!(!state.contains(x4, 2));
}

/// Under extended nogood propagation, a nogood which is the reason of an entry on the trail
/// should be reported as propagating, also when the watchers have moved a predicate of
/// another variable to position 0. Otherwise, the database clean-up removes a nogood which
/// is still a reason.
///
/// Nogood: [x >= 3] /\ [x != 5] /\ [a == 1] /\ [b == 1], x in 0..10.
/// - Checkpoint 1: a == 1. Checkpoint 2: b == 1; the nogood removes 3, 4, 6, ..., 10 from x.
/// - Checkpoint 3: x >= 3 (so x == 5). The watchers are updated and [b == 1] moves to position 0.
///
/// The removals of checkpoint 2 are still on the trail with this nogood as their reason, so
/// the nogood must be reported as propagating.
#[test]
fn nogood_which_is_a_reason_is_reported_as_propagating_under_extended_propagation() {
    let mut state = State::default();
    let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
        0,
        LearningOptions::default(),
        PropagationMode::ExtendedNogoodPropagation,
        Priority::High,
    ));
    let a = state.new_interval_variable(0, 1, None);
    let b = state.new_interval_variable(0, 1, None);
    let x = state.new_interval_variable(0, 10, None);

    let nogood = vec![
        predicate!(x >= 3),
        predicate!(x != 5),
        predicate!(a == 1),
        predicate!(b == 1),
    ];
    let constraint_tag = state.new_constraint_tag();
    let inference_code = state.add_conflict_checker(
        constraint_tag,
        NogoodLabel,
        NogoodChecker {
            nogood: nogood.clone().into(),
        },
    );
    {
        let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
        nogood_propagator
            .expect("the handle refers to the nogood propagator")
            .add_nogood(nogood, inference_code, &mut context);
    }
    state.propagate_to_fixed_point().expect("no conflict");

    state.new_checkpoint();
    let _ = state.post(predicate!(a == 1)).expect("in the domain");
    state.propagate_to_fixed_point().expect("no conflict");

    state.new_checkpoint();
    let _ = state.post(predicate!(b == 1)).expect("in the domain");
    state.propagate_to_fixed_point().expect("no conflict");

    // The nogood has removed every value of x from 3 on, except 5.
    assert!(!state.contains(x, 3) && !state.contains(x, 4) && !state.contains(x, 6));
    assert!(state.contains(x, 5));
    assert!(is_propagating(&mut state, nogood_handle));

    state.new_checkpoint();
    let _ = state.post(predicate!(x >= 3)).expect("in the domain");
    state.propagate_to_fixed_point().expect("no conflict");

    // The removals of checkpoint 2 are still on the trail and the nogood is their reason.
    assert!(
        is_propagating(&mut state, nogood_handle),
        "the nogood is the reason of [x != 3], [x != 4], [x != 6], ... on the trail, \
         but it is reported as not propagating"
    );
}

fn is_propagating(
    state: &mut State,
    nogood_handle: crate::state::PropagatorHandle<NogoodPropagator>,
) -> bool {
    let (nogood_propagator, context) = state.get_propagator_mut_with_context(nogood_handle);
    let nogood_propagator: &mut NogoodPropagator =
        nogood_propagator.expect("the handle refers to the nogood propagator");
    let id = nogood_propagator
        .nogood_predicates
        .nogoods_ids()
        .next()
        .expect("one nogood was added");
    let stored = nogood_propagator.nogood_predicates.get_nogood(id).to_vec();
    nogood_propagator.propagation_mode.is_nogood_propagating(
        nogood_propagator.handle,
        &stored,
        context.assignments,
        context.reason_store,
        id,
        context.notification_engine,
    )
}
/// A nogood added from the model is semantically minimised before it is stored; extended
/// nogood propagation relies on this. This should also hold when the original nogood is kept
/// for the proof (with the `check-propagations` feature).
///
/// Nogood: [x >= 3] /\ [x != 3] /\ [y == 1], which is minimised to [x >= 4] /\ [y == 1].
/// After [y == 1], extended nogood propagation should propagate [x <= 3].
#[test]
fn non_minimal_nogood_from_the_model_is_minimised_under_extended_propagation() {
    let mut state = State::default();
    let nogood_handle = state.add_propagator(NogoodPropagatorConstructor::new(
        0,
        LearningOptions::default(),
        PropagationMode::ExtendedNogoodPropagation,
        Priority::High,
    ));
    let x = state.new_interval_variable(0, 10, None);
    let y = state.new_interval_variable(0, 1, None);

    let nogood = vec![predicate!(x >= 3), predicate!(x != 3), predicate!(y == 1)];
    let constraint_tag = state.new_constraint_tag();
    let inference_code = state.add_conflict_checker(
        constraint_tag,
        NogoodLabel,
        NogoodChecker {
            nogood: nogood.clone().into(),
        },
    );
    let (nogood_propagator, mut context) = state.get_propagator_mut_with_context(nogood_handle);
    nogood_propagator
        .expect("the handle refers to the nogood propagator")
        .add_nogood(nogood, inference_code, &mut context);
    state.propagate_to_fixed_point().expect("no conflict");

    state.new_checkpoint();
    let _ = state
        .post(predicate!(y == 1))
        .expect("the value is in the domain");
    state.propagate_to_fixed_point().expect("no conflict");

    assert_eq!(state.upper_bound(x), 3);
    assert!((0..=3).all(|value| state.contains(x, value)));
}
