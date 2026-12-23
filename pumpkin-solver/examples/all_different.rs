use std::path::PathBuf;

use clap::Parser;
use pumpkin_branching::DefaultBrancher;
use pumpkin_conflict_resolvers::resolvers::ResolutionResolver;
use pumpkin_core::predicate;
use pumpkin_solver::Solver;
use pumpkin_solver::core::options::SolverOptions;
use pumpkin_solver::core::proof::ProofLog;
use pumpkin_solver::core::results::SatisfactionResult;
use pumpkin_solver::core::termination::Indefinite;

#[derive(Parser)]
struct Cli {
    /// The location of the proof.
    ///
    /// If a location is given, the full proof will be logged there.
    #[arg(short, long)]
    proof: Option<PathBuf>,
}

fn main() {
    let Cli { proof: proof_path } = Cli::parse();

    let Ok(proof_log) = proof_path
        .as_ref()
        .map(|path| ProofLog::cp(path, true))
        .transpose()
        .map(|proof| proof.unwrap_or_default())
    else {
        eprintln!(
            "Failed to create proof file at {}",
            proof_path.unwrap().display()
        );
        return;
    };

    let mut solver = Solver::with_options(SolverOptions {
        proof_log,
        ..Default::default()
    });

    // Create the constraint tags for the three all_different constraints.
    let c1_tag = solver.new_constraint_tag();
    let c2_tag = solver.new_constraint_tag();
    let c3_tag = solver.new_constraint_tag();

    let x = solver.new_named_bounded_integer(1, 2, "x");
    let y = solver.new_named_bounded_integer(1, 2, "y");

    dbg!(&x);
    dbg!(&y);

    solver
        .add_constraint(pumpkin_constraints::all_different([x, y], c1_tag))
        .post();

    println!("START");
    solver
        .add_constraint(pumpkin_constraints::clause([predicate!(x == 1)], c2_tag))
        .post();

    solver
        .add_constraint(pumpkin_constraints::clause([predicate!(y == 1)], c3_tag))
        .post();
    println!("END");

    let mut brancher = DefaultBrancher::default_over_all_variables(&solver);
    let mut resolver = ResolutionResolver::default();

    match solver.satisfy(&mut brancher, &mut Indefinite, &mut resolver) {
        SatisfactionResult::Satisfiable(_) => {
            println!("satisfiable")
        }
        SatisfactionResult::Unsatisfiable(_, _, _) => {
            println!("unsatisfiable.");
        }
        SatisfactionResult::Unknown(_, _, _) => {
            println!("Timeout.");
        }
    };
}
