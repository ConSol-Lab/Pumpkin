mod ast;
mod compiler;
pub(crate) mod error;
mod instance;
mod parser;

use std::fs::File;
use std::io::Read;
use std::ops::ControlFlow;
use std::path::Path;
use std::time::Duration;
use std::time::Instant;

use log::info;
use pumpkin_branching::branching::alternating::AlternatingBrancher;
use pumpkin_branching::branching::alternating::every_x_restarts::EveryXRestarts;
use pumpkin_branching::branching::alternating::until_solution::UntilSolution;
use pumpkin_branching::branching::autonomous_search::ActivitySharing;
use pumpkin_branching::branching::autonomous_search::PhaseSaving;
use pumpkin_branching::branching::dynamic_brancher::DynamicBrancher;
use pumpkin_branching::branching::forbidden_variables_brancher::ForbiddenVariablesBrancher;
use pumpkin_conflict_resolvers::resolvers::NoLearningResolver;
use pumpkin_conflict_resolvers::resolvers::ResolutionResolver;
use pumpkin_core::conflict_resolving::ConflictResolver;
use pumpkin_core::containers::HashSet;
use pumpkin_core::statistics::log_statistic;
use pumpkin_propagators::cumulative::options::CumulativeOptions;
use pumpkin_solver::Solver;
use pumpkin_solver::core::branching::Brancher;
#[cfg(doc)]
use pumpkin_solver::core::constraints::cumulative;
use pumpkin_solver::core::optimisation::OptimisationDirection;
use pumpkin_solver::core::optimisation::OptimisationStrategy;
use pumpkin_solver::core::optimisation::linear_sat_unsat::LinearSatUnsat;
use pumpkin_solver::core::optimisation::linear_unsat_sat::LinearUnsatSat;
use pumpkin_solver::core::results::OptimisationResult;
use pumpkin_solver::core::results::ProblemSolution;
use pumpkin_solver::core::results::SatisfactionResult;
use pumpkin_solver::core::results::SolutionReference;
use pumpkin_solver::core::results::solution_iterator::IteratedSolution;
use pumpkin_solver::core::termination::Combinator;
use pumpkin_solver::core::termination::SolutionLimit;
use pumpkin_solver::core::termination::TerminationCondition;
use pumpkin_solver::core::termination::TimeBudget;
use pumpkin_solver::core::variables::DomainId;

use self::instance::FlatZincInstance;
use self::instance::Output;
use crate::ProofType;
use crate::flatzinc::error::FlatZincError;
use crate::os_signal_termination::OsSignal;

const MSG_UNKNOWN: &str = "=====UNKNOWN=====";
const MSG_UNSATISFIABLE: &str = "=====UNSATISFIABLE=====";

/// The minimum value of an unbounded integer.
///
/// This can be overridden by setting specific bounds under this threshold but this should be done
/// with care since it might lead to overflow/underflow!
pub(crate) const MIN_INTEGER_VALUE: i32 = -500_000_000;
/// The maximum value of an unbounded integer.
///
/// This can be overridden by setting specific bounds over this threshold but this should be done
/// with care since it might lead to overflow/underflow!
pub(crate) const MAX_INTEGER_VALUE: i32 = 500_000_000;

#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct FlatZincOptions {
    /// If `true`, the solver will not strictly keep to the search annotations in the flatzinc.
    pub(crate) free_search: bool,

    /// Whether the default search lets a predicate and its negation share their activity.
    pub(crate) vsids_activity_sharing: ActivitySharing,

    /// Determines when the default search uses the value to which a variable was last fixed as
    /// the polarity of its decisions.
    pub(crate) vsids_phase_saving: PhaseSaving,

    /// For satisfaction problems, print all solutions. For optimisation problems, this instructs
    /// the solver to print intermediate solutions.
    pub(crate) all_solutions: bool,

    /// For optimisation problems, print intermediate solutions. Has no effect on satisfaction
    /// problems.
    pub(crate) intermediate_solutions: bool,

    /// If set, the solver stops after reporting this many solutions. For optimisation problems,
    /// this means that this many intermediate solutions are reported.
    pub(crate) num_solutions: Option<u64>,

    /// Options used for the cumulative constraint (see [`cumulative`]).
    pub(crate) cumulative_options: CumulativeOptions,

    /// Determines which type of search is performed by the solver
    pub(crate) optimisation_strategy: OptimisationStrategy,

    /// The type of proof that is logged. This influences which preprocessing steps we can do.
    pub(crate) proof_type: Option<ProofType>,

    /// Indicates that the solver should perform verbose logging
    pub(crate) verbose: bool,

    /// The solver never branches on the variables annotated with `is_defined_var`, and no learned
    /// nogood contains them.
    pub(crate) eliminate_defined_variables: bool,
}

/// A [`ConflictResolver`] that can be instructed to learn no nogood over the given variables.
pub(crate) trait ForbidVariablesInNogoods {
    fn forbid_variables_in_nogoods(&mut self, forbidden_variables: HashSet<DomainId>);
}

impl ForbidVariablesInNogoods for ResolutionResolver {
    fn forbid_variables_in_nogoods(&mut self, forbidden_variables: HashSet<DomainId>) {
        self.set_forbidden_variables(forbidden_variables);
    }
}

impl ForbidVariablesInNogoods for NoLearningResolver {
    /// This resolver learns no nogoods; it only negates decisions, which are never over forbidden
    /// variables.
    fn forbid_variables_in_nogoods(&mut self, _: HashSet<DomainId>) {}
}

impl FlatZincOptions {
    /// Returns `true` if all solutions of a satisfaction problem should be reported.
    fn report_all_solutions(&self) -> bool {
        self.all_solutions || self.num_solutions.is_some()
    }

    /// Returns `true` if intermediate solutions of an optimisation problem should be reported.
    fn report_intermediate_solutions(&self) -> bool {
        self.all_solutions || self.intermediate_solutions || self.num_solutions.is_some()
    }
}

fn log_statistics(
    solver: &Solver,
    brancher: &impl Brancher,
    resolver: &impl ConflictResolver,
    verbose: bool,
    init_time: Duration,
    objective_value: Option<i64>,
) {
    log_statistic("initTime", init_time.as_secs_f64());
    if let Some(objective) = objective_value {
        solver.log_statistics_with_objective(brancher, resolver, objective, verbose);
    } else {
        solver.log_statistics(brancher, resolver, verbose);
    }
}

#[allow(clippy::too_many_arguments, reason = "Should be refactored")]
fn solution_callback(
    brancher: &impl Brancher,
    resolver: &impl ConflictResolver,
    instance_objective_function: Option<DomainId>,
    options_all_solutions: bool,
    outputs: &[Output],
    solver: &Solver,
    solution: SolutionReference,
    verbose: bool,
    init_time: Duration,
) {
    if options_all_solutions || instance_objective_function.is_none() {
        if let Some(objective) = instance_objective_function {
            log_statistic("initTime", init_time.as_secs_f64());
            solver.log_statistics_with_objective(
                brancher,
                resolver,
                solution.get_integer_value(objective) as i64,
                verbose,
            );
        } else {
            solver.log_statistics(brancher, resolver, verbose)
        }
        print_solution_from_solver(solution, outputs);
    }
}

pub(crate) fn solve<R: ConflictResolver + ForbidVariablesInNogoods>(
    mut solver: Solver,
    instance: impl AsRef<Path>,
    time_limit: Option<Duration>,
    options: FlatZincOptions,
    mut resolver: R,
) -> Result<(), FlatZincError> {
    let init_start_time = Instant::now();

    let instance = File::open(instance)?;

    let mut termination = Combinator::new(
        Combinator::new(
            OsSignal::install(),
            time_limit.map(TimeBudget::starting_now),
        ),
        options.num_solutions.map(SolutionLimit::new),
    );

    let instance = parse_and_compile(&mut solver, instance, options)?;
    let outputs = instance.outputs.clone();

    let init_time = init_start_time.elapsed();

    let forbidden_variables = instance.forbidden_variables.clone();

    let mut brancher = if options.free_search {
        // The free search flag is active
        if instance.objective_function.is_some() {
            // If there is an objective, then we use the provided search until the first solution,
            // and then we switch to default search
            DynamicBrancher::new(vec![Box::new(
                AlternatingBrancher::new_with_forbidden_variables(
                    &solver,
                    instance.search.expect("Expected a search to be defined"),
                    UntilSolution::new(EveryXRestarts::new(1)),
                    forbidden_variables.clone(),
                    options.vsids_activity_sharing,
                    options.vsids_phase_saving,
                ),
            )])
        } else {
            // If there is no objective, then we alternate between the provided strategy and the
            // default search every restart
            DynamicBrancher::new(vec![Box::new(
                AlternatingBrancher::new_with_forbidden_variables(
                    &solver,
                    instance.search.expect("Expected a search to be defined"),
                    EveryXRestarts::new(1),
                    forbidden_variables.clone(),
                    options.vsids_activity_sharing,
                    options.vsids_phase_saving,
                ),
            )])
        }
    } else {
        instance.search.expect("Expected a search to be defined")
    };

    if !forbidden_variables.is_empty() {
        info!(
            "Forbidding {} defined variables in decisions and learned nogoods",
            forbidden_variables.len()
        );
        brancher = DynamicBrancher::new(vec![Box::new(ForbiddenVariablesBrancher::new(
            brancher,
            forbidden_variables.clone(),
        ))]);
        resolver.forbid_variables_in_nogoods(forbidden_variables);
    }

    let (direction, objective): (OptimisationDirection, DomainId) =
        match instance.objective_function {
            Some(objective) => objective.into(),
            None => {
                satisfy(
                    options,
                    &mut solver,
                    brancher,
                    termination,
                    outputs,
                    init_time,
                    resolver,
                );
                return Ok(());
            }
        };

    let callback = |solver: &Solver,
                    solution: SolutionReference<'_>,
                    brancher: &DynamicBrancher,
                    resolver: &R|
     -> ControlFlow<()> {
        solution_callback(
            brancher,
            resolver,
            Some(objective),
            options.report_intermediate_solutions(),
            &outputs,
            solver,
            solution,
            options.verbose,
            init_time,
        );

        ControlFlow::Continue(())
    };

    let result = match options.optimisation_strategy {
        OptimisationStrategy::LinearSatUnsat => solver.optimise(
            &mut brancher,
            &mut termination,
            &mut resolver,
            LinearSatUnsat::new(direction, objective, callback),
        ),
        OptimisationStrategy::LinearUnsatSat => solver.optimise(
            &mut brancher,
            &mut termination,
            &mut resolver,
            LinearUnsatSat::new(direction, objective, callback),
        ),
    };

    match result {
        OptimisationResult::Stopped(_, _) => {
            unreachable!("the callback will never return ControlFlow::Break")
        }
        OptimisationResult::Optimal(optimal_solution) => {
            let objective_value = optimal_solution.get_integer_value(objective) as i64;
            if !options.report_intermediate_solutions() {
                log_statistics(
                    &solver,
                    &brancher,
                    &resolver,
                    options.verbose,
                    init_time,
                    Some(objective_value),
                );
                print_solution_from_solver(optimal_solution.as_reference(), &instance.outputs)
            }
            println!("==========");
            log_statistics(
                &solver,
                &brancher,
                &resolver,
                options.verbose,
                init_time,
                Some(objective_value),
            );
        }
        OptimisationResult::Satisfiable(solution) => {
            // Solutions are printed in the callback.
            let objective_value = solution.get_integer_value(objective) as i64;
            log_statistics(
                &solver,
                &brancher,
                &resolver,
                options.verbose,
                init_time,
                Some(objective_value),
            );
        }
        OptimisationResult::Unsatisfiable => {
            println!("{MSG_UNSATISFIABLE}");
            log_statistics(
                &solver,
                &brancher,
                &resolver,
                options.verbose,
                init_time,
                None,
            );
        }
        OptimisationResult::Unknown => {
            println!("{MSG_UNKNOWN}");
            log_statistics(
                &solver,
                &brancher,
                &resolver,
                options.verbose,
                init_time,
                None,
            );
        }
    };

    Ok(())
}

fn satisfy(
    options: FlatZincOptions,
    solver: &mut Solver,
    mut brancher: impl Brancher,
    mut termination: impl TerminationCondition,
    outputs: Vec<Output>,
    init_time: Duration,
    mut resolver: impl ConflictResolver,
) {
    if options.report_all_solutions() {
        let mut solution_iterator =
            solver.get_solution_iterator(&mut brancher, &mut termination, &mut resolver);
        let mut has_found_solution = false;
        loop {
            match solution_iterator.next_solution() {
                IteratedSolution::Solution(solution, solver, brancher, resolver) => {
                    has_found_solution = true;
                    solution_callback(
                        brancher,
                        resolver,
                        None,
                        true,
                        &outputs,
                        solver,
                        solution.as_reference(),
                        options.verbose,
                        init_time,
                    );
                }
                IteratedSolution::Finished => {
                    assert!(has_found_solution);
                    println!("==========");
                    log_statistics(
                        solver,
                        &brancher,
                        &resolver,
                        options.verbose,
                        init_time,
                        None,
                    );
                    break;
                }
                IteratedSolution::Unknown => {
                    if !has_found_solution {
                        println!("{MSG_UNKNOWN}");
                    }
                    log_statistics(
                        solver,
                        &brancher,
                        &resolver,
                        options.verbose,
                        init_time,
                        None,
                    );
                    break;
                }
                IteratedSolution::Unsatisfiable => {
                    assert!(!has_found_solution);
                    println!("{MSG_UNSATISFIABLE}");
                    log_statistics(
                        solver,
                        &brancher,
                        &resolver,
                        options.verbose,
                        init_time,
                        None,
                    );
                    break;
                }
            }
        }
    } else {
        match solver.satisfy(&mut brancher, &mut termination, &mut resolver) {
            SatisfactionResult::Satisfiable(satisfiable) => solution_callback(
                satisfiable.brancher(),
                satisfiable.conflict_resolver(),
                None,
                false,
                &outputs,
                satisfiable.solver(),
                satisfiable.solution(),
                options.verbose,
                init_time,
            ),
            SatisfactionResult::Unsatisfiable(solver, brancher, resolver) => {
                println!("{MSG_UNSATISFIABLE}");
                log_statistics(solver, brancher, resolver, options.verbose, init_time, None);
            }
            SatisfactionResult::Unknown(solver, brancher, resolver) => {
                println!("{MSG_UNKNOWN}");
                log_statistics(solver, brancher, resolver, options.verbose, init_time, None);
            }
        }
    }
}

fn parse_and_compile(
    solver: &mut Solver,
    instance: impl Read,
    options: FlatZincOptions,
) -> Result<FlatZincInstance, FlatZincError> {
    let ast = parser::parse(instance)?;
    compiler::compile(ast, solver, options)
}

/// Prints the current solution.
fn print_solution_from_solver(solution: SolutionReference, outputs: &[Output]) {
    for output_specification in outputs {
        match output_specification {
            Output::Bool(output) => {
                output.print_value(|literal| solution.get_literal_value(*literal))
            }

            Output::Int(output) => {
                output.print_value(|domain_id| solution.get_integer_value(*domain_id))
            }

            Output::ArrayOfBool(output) => {
                output.print_value(|literal| solution.get_literal_value(*literal))
            }

            Output::ArrayOfInt(output) => {
                output.print_value(|domain_id| solution.get_integer_value(*domain_id))
            }
        }
    }

    println!("----------");
}

#[cfg(test)]
mod tests {
    use super::*;

    // TODO: The following tests rely on observing the interal state of the solver. This is not good
    // design, and these tests should be re-done.
    //
    // #[test]
    // fn single_bool_gets_compiled_to_literal() {
    //     let model = r#"
    //         var bool: SomeVar;
    //         solve satisfy;
    //     "#;

    //     let mut solver = ConstraintSatisfactionSolver::default();

    //     let starting_variables = solver
    //         .get_propositional_assignments()
    //         .num_propositional_variables();

    //     let _ =
    //         parse_and_compile(&mut solver, model.as_bytes()).expect("compilation should
    // succeed");

    //     let final_variables = solver
    //         .get_propositional_assignments()
    //         .num_propositional_variables();

    //     assert_eq!(1, final_variables - starting_variables);
    // }

    // #[test]
    // fn output_annotation_is_interpreted_on_bools() {
    //     let model = r#"
    //         var bool: SomeVar ::output_var;
    //         solve satisfy;
    //     "#;

    //     let mut solver = ConstraintSatisfactionSolver::default();

    //     let instance =
    //         parse_and_compile(&mut solver, model.as_bytes()).expect("compilation should
    // succeed");

    //     let literal = Literal::new(
    //         PropositionalVariable::new(
    //             solver
    //                 .get_propositional_assignments()
    //                 .num_propositional_variables()
    //                 - 1,
    //         ),
    //         true,
    //     );

    //     let outputs = instance.outputs().collect::<Vec<_>>();
    //     assert_eq!(1, outputs.len());

    //     let output = outputs[0].clone();
    //     assert_eq!(output, Output::bool("SomeVar".into(), literal));
    // }

    // #[test]
    // fn equivalent_bools_refer_to_the_same_literal() {
    //     let model = r#"
    //         var bool: SomeVar;
    //         var bool: OtherVar = SomeVar;
    //         solve satisfy;
    //     "#;

    //     let mut solver = ConstraintSatisfactionSolver::default();

    //     let starting_variables = solver
    //         .get_propositional_assignments()
    //         .num_propositional_variables();

    //     let _ =
    //         parse_and_compile(&mut solver, model.as_bytes()).expect("compilation should
    // succeed");

    //     let final_variables = solver
    //         .get_propositional_assignments()
    //         .num_propositional_variables();

    //     assert_eq!(1, final_variables - starting_variables);
    // }

    // #[test]
    // fn bool_equivalent_to_true_uses_builtin_true_literal() {
    //     let model = r#"
    //         var bool: SomeVar = true;
    //         solve satisfy;
    //     "#;

    //     let mut solver = ConstraintSatisfactionSolver::default();

    //     let starting_variables = solver
    //         .get_propositional_assignments()
    //         .num_propositional_variables();

    //     let _ =
    //         parse_and_compile(&mut solver, model.as_bytes()).expect("compilation should
    // succeed");

    //     let final_variables = solver
    //         .get_propositional_assignments()
    //         .num_propositional_variables();

    //     assert_eq!(0, final_variables - starting_variables);
    // }

    // #[test]
    // fn single_variable_gets_compiled_to_domain_id() {
    //     let instance = "var 1..5: SomeVar;\nsolve satisfy;";
    //     let mut solver = ConstraintSatisfactionSolver::default();

    //     let _ = parse_and_compile(&mut solver, instance.as_bytes())
    //         .expect("compilation should succeed");

    //     let domains = solver
    //         .get_integer_assignments()
    //         .get_domains()
    //         .collect::<Vec<DomainId>>();

    //     assert_eq!(1, domains.len());

    //     let domain = domains[0];
    //     assert_eq!(1, solver.get_integer_assignments().get_lower_bound(domain));
    //     assert_eq!(5, solver.get_integer_assignments().get_upper_bound(domain));
    // }

    // #[test]
    // fn equal_integer_variables_use_one_domain_id() {
    //     let instance = r#"
    //          var 1..10: SomeVar;
    //          var 0..11: OtherVar = SomeVar;
    //          solve satisfy;
    //      "#;
    //     let mut solver = ConstraintSatisfactionSolver::default();

    //     let _ = parse_and_compile(&mut solver, instance.as_bytes())
    //         .expect("compilation should succeed");

    //     let domains = solver
    //         .get_integer_assignments()
    //         .get_domains()
    //         .collect::<Vec<DomainId>>();

    //     assert_eq!(1, domains.len());

    //     let domain = domains[0];
    //     assert_eq!(1, solver.get_integer_assignments().get_lower_bound(domain));
    //     assert_eq!(10, solver.get_integer_assignments().get_upper_bound(domain));
    // }

    // #[test]
    // fn var_equal_to_constant_reuse_domain_id() {
    //     let instance = r#"
    //          var 1..10: SomeVar = 5;
    //          var 0..11: OtherVar = 5;
    //          solve satisfy;
    //      "#;
    //     let mut solver = ConstraintSatisfactionSolver::default();

    //     let _ = parse_and_compile(&mut solver, instance.as_bytes())
    //         .expect("compilation should succeed");

    //     let domains = solver
    //         .get_integer_assignments()
    //         .get_domains()
    //         .collect::<Vec<DomainId>>();

    //     assert_eq!(1, domains.len());

    //     let domain = domains[0];
    //     assert_eq!(5, solver.get_integer_assignments().get_lower_bound(domain));
    //     assert_eq!(5, solver.get_integer_assignments().get_upper_bound(domain));
    // }

    #[test]
    fn array_1d_of_boolean_variables() {
        let instance = r#"
            var bool: x1;
            var bool: x2;
            array [1..2] of var bool: xs :: output_array([1..2]) = [x1,x2];
            solve satisfy;
        "#;
        let mut solver = Solver::default();

        let instance =
            parse_and_compile(&mut solver, instance.as_bytes(), FlatZincOptions::default())
                .expect("compilation should succeed");

        let outputs = instance.outputs().collect::<Vec<_>>();
        assert_eq!(1, outputs.len());

        assert!(matches!(outputs[0], Output::ArrayOfBool(_)));
    }

    #[test]
    fn array_2d_of_boolean_variables() {
        let instance = r#"
            var bool: x1;
            var bool: x2;
            var bool: x3;
            var bool: x4;
            array [1..4] of var bool: xs :: output_array([1..2, 1..2]) = [x1,x2,x3,x4];
            solve satisfy;
        "#;
        let mut solver = Solver::default();

        let instance =
            parse_and_compile(&mut solver, instance.as_bytes(), FlatZincOptions::default())
                .expect("compilation should succeed");

        let outputs = instance.outputs().collect::<Vec<_>>();
        assert_eq!(1, outputs.len());
    }

    #[test]
    fn array_1d_of_integer_variables() {
        let instance = r#"
            var 1..10: x1;
            var 1..10: x2;
            array [1..2] of var int: xs :: output_array([1..2]) = [x1,x2];
            solve satisfy;
        "#;
        let mut solver = Solver::default();

        let instance =
            parse_and_compile(&mut solver, instance.as_bytes(), FlatZincOptions::default())
                .expect("compilation should succeed");

        let outputs = instance.outputs().collect::<Vec<_>>();
        assert_eq!(1, outputs.len());

        assert!(matches!(outputs[0], Output::ArrayOfInt(_)));
    }

    #[test]
    fn array_2d_of_integer_variables() {
        let instance = r#"
            var 1..10: x1;
            var 1..10: x2;
            var 1..10: x3;
            var 1..10: x4;
            array [1..4] of var 1..10: xs :: output_array([1..2, 1..2]) = [x1,x2,x3,x4];
            solve satisfy;
        "#;
        let mut solver = Solver::default();

        let instance =
            parse_and_compile(&mut solver, instance.as_bytes(), FlatZincOptions::default())
                .expect("compilation should succeed");

        let outputs = instance.outputs().collect::<Vec<_>>();
        assert_eq!(1, outputs.len());
    }
}
