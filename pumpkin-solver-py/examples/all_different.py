from argparse import ArgumentParser
from pathlib import Path

from pumpkin_solver import Comparator, Model, Predicate, SatisfactionResult, constraints


def main(proof: Path | None):
    model = Model(proof=proof)

    variables = [model.new_integer_variable(1, 2, name=f"q{i}") for i in range(2)]

    model.add_constraint(constraints.AllDifferent(variables, model.new_constraint_tag()))
    model.add_constraint(constraints.Clause([Predicate(variables[0], Comparator.Equal, 1)], model.new_constraint_tag()))
    model.add_constraint(constraints.Clause([Predicate(variables[1], Comparator.Equal, 1)], model.new_constraint_tag()))

    status = model.satisfy()
    match status:
        case SatisfactionResult.Satisfiable(_):
            print(f"SATISFIABLE")

        case SatisfactionResult.Unsatisfiable():
            print(f"UNSATISFIABLE")

        case SatisfactionResult.Unknown():
            print("Timeout.")


if __name__ == "__main__":
    arg_parser = ArgumentParser()

    arg_parser.add_argument("--proof", type=Path, help="The proof file.", default=None)

    args = arg_parser.parse_args()

    main(args.proof)
