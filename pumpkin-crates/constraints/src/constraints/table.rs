//! Defines the [`table`] and [`negative_table`] constraints.
//!
//! A table constraint restricts a tuple of variables to the rows of a table, and a negative table
//! excludes those rows.
//! Both are decomposed into clauses.
//! The table introduces a row selector for every row, which is a literal that is true when the
//! variables take the values of that row.

use std::collections::BTreeMap;
use std::iter::once;

use pumpkin_core::Solver;
use pumpkin_core::constraints::Constraint;
use pumpkin_core::constraints::NegatableConstraint;
use pumpkin_core::containers::HashSet;
use pumpkin_core::predicate;
use pumpkin_core::predicates::Predicate;
use pumpkin_core::proof::ConstraintTag;
use pumpkin_core::variables::IntegerVariable;
use pumpkin_core::variables::Literal;

/// Create the [table](https://sofdem.github.io/gccat/gccat/Cin_relation.html#uid22830) [`NegatableConstraint`].
///
/// A table constraint constrains a tuple of variables to have pre-defined values. For example:
/// ```ignore
/// (x1, x2, x3) in {(1, 3, 5), (3, 1, 4)}
/// ```
/// This has two solutions.
/// Either the first tuple of values is assigned to the variables, or the second.
/// The set of value tuples is the 'table'.
///
/// In the XCSP3 specification, this is the "positive table"
/// (<https://www.xcsp.org/specifications/constraints/generic/extension/>).
pub fn table<Var: IntegerVariable + 'static>(
    xs: impl IntoIterator<Item = Var>,
    table: Vec<Vec<i32>>,
    constraint_tag: ConstraintTag,
) -> impl NegatableConstraint {
    Table {
        xs: xs.into_iter().collect(),
        table,
        constraint_tag,
    }
}

/// Create the negative [table](https://sofdem.github.io/gccat/gccat/Cin_relation.html#uid22830) [`NegatableConstraint`].
///
/// A negative table excludes every assignment in which the variables take the values of one of the
/// tuples. For example:
/// ```ignore
/// (x1, x2, x3) not in {(1, 3, 5), (3, 1, 4)}
/// ```
/// Neither tuple is a solution.
///
/// In the XCSP3 specification, this is the "negative table"
/// (<https://www.xcsp.org/specifications/constraints/generic/extension/>).
pub fn negative_table<Var: IntegerVariable + 'static>(
    xs: impl IntoIterator<Item = Var>,
    table: Vec<Vec<i32>>,
    constraint_tag: ConstraintTag,
) -> impl NegatableConstraint {
    NegativeTable {
        xs: xs.into_iter().collect(),
        table,
        constraint_tag,
    }
}

struct Table<Var> {
    xs: Vec<Var>,
    table: Vec<Vec<i32>>,
    constraint_tag: ConstraintTag,
}

impl<Var: IntegerVariable> Table<Var> {
    /// Posts the decomposition of the table, implied by `reification_literal` if it is given.
    ///
    /// - The rows that cannot be selected are removed (see [`Self::remove_unselectable_rows`]).
    /// - Every remaining row gets a row selector.
    /// - Every column links its variable to the row selectors (see [`Self::encode_column`]).
    /// - At least one row selector is true.
    fn encode(mut self, solver: &mut Solver, reification_literal: Option<Literal>) {
        // First, we remove the rows that can never be selected,
        // and give every remaining row a row selector.
        let exclusions_by_column = self.remove_unselectable_rows(solver);
        let row_selectors: Vec<_> = self.table.iter().map(|_| solver.new_literal()).collect();

        // Next, we link the variable of every column to the row selectors.
        for (column, column_exclusions) in exclusions_by_column.iter().enumerate() {
            self.encode_column(
                solver,
                column,
                &row_selectors,
                column_exclusions,
                reification_literal,
            );
        }

        // At least one of the remaining rows is selected.
        let poster = solver.add_constraint(crate::constraints::clause(
            row_selectors,
            self.constraint_tag,
        ));
        match reification_literal {
            Some(literal) => poster.implied_by(literal),
            None => poster.post(),
        }
    }

    /// Removes the rows that cannot be selected, so that they get no row selector and no clauses.
    ///
    /// - A row with a value outside the domain of its variable is removed. Its exclusion is the
    ///   predicate that assigns its first such value, which does not hold. For example, the
    ///   exclusion of the row `[3, 20]` over `[x1, x2]` is `[x1 == 3]` when `x1` is at most 2.
    /// - A row equal to an earlier row is removed.
    ///
    /// Returns, for every column, the exclusions of the rows removed because of a domain, grouped
    /// by their value in that column.
    fn remove_unselectable_rows(&mut self, solver: &Solver) -> Vec<BTreeMap<i32, Vec<Predicate>>> {
        let mut exclusions_by_column = vec![BTreeMap::<i32, Vec<Predicate>>::new(); self.xs.len()];
        let mut kept_rows: HashSet<Vec<i32>> = HashSet::default();

        self.table.retain(|row| {
            // A row whose values are all in the domains is kept, unless it equals an earlier row.
            let Some(exclusion) = self
                .xs
                .iter()
                .zip(row)
                .find(|&(x, &value)| !solver.contains(x, value))
                .map(|(x, &value)| predicate![x == value])
            else {
                return kept_rows.insert(row.clone());
            };

            // Otherwise, the row is removed,
            // and its exclusion is recorded under its value in every column.
            for (column_exclusions, &value) in exclusions_by_column.iter_mut().zip(row) {
                column_exclusions.entry(value).or_default().push(exclusion);
            }
            false
        });

        exclusions_by_column
    }

    /// Posts the clauses that link the variable of `column` to the row selectors.
    ///
    /// A row supports a value if it has that value in `column`.
    /// - If all rows support the same value, then the variable takes that value.
    /// - A value that only removed rows support is removed from the domain.
    /// - A selected row assigns its value to the variable.
    /// - A value is only assigned when one of the rows that support it is selected.
    ///
    /// The first two clauses also contain the `column_exclusions` of the removed rows they rely on.
    /// These exclusions do not hold, so they do not change what the clauses propagate.
    /// This is necessary for the proof logging.
    fn encode_column(
        &self,
        solver: &mut Solver,
        column: usize,
        row_selectors: &[Literal],
        column_exclusions: &BTreeMap<i32, Vec<Predicate>>,
        reification_literal: Option<Literal>,
    ) {
        let variable = &self.xs[column];

        // First, we group the row selectors by the value of their row in `column`.
        // The row selectors of a value are its supports.
        let mut selectors_by_value: BTreeMap<i32, Vec<Literal>> = BTreeMap::new();
        for (row, &row_selector) in self.table.iter().zip(row_selectors) {
            selectors_by_value
                .entry(row[column])
                .or_default()
                .push(row_selector);
        }

        // Next, we look at whether only a single value is supported.
        // If this is the case, then the variable is assigned that value.
        if selectors_by_value.len() == 1
            && let Some((&value, _)) = selectors_by_value.first_key_value()
        {
            let other_exclusions = column_exclusions
                .iter()
                .filter(|&(&removed_value, _)| removed_value != value)
                .flat_map(|(_, exclusions)| exclusions.iter().copied());

            self.add_clause_implied_by(
                solver,
                once(predicate![variable == value]).chain(other_exclusions),
                reification_literal,
            );
            return;
        }

        // Every value that the removed rows have in `column`, but no remaining row has,
        // is removed from the domain of the variable.
        // The variable cannot take such a value, since no row selector assigns it.
        // A value that is already outside the domain needs no clause.
        //
        // The clause also contains the exclusions of the removed rows with that value,
        // so that it follows from the table alone.
        //
        // For example, take the rows `[1, 10]` and `[3, 20]` over `[x1, x2]`,
        // after another constraint propagated `x1 <= 2`.
        // For `x2` and the value 20, the clause is `[x2 != 20] \/ [x1 == 3]`.
        // Since `[x1 == 3]` does not hold, `add_clause` removes it and posts `[x2 != 20]`.
        for (&value, exclusions) in column_exclusions {
            if !selectors_by_value.contains_key(&value) && solver.contains(variable, value) {
                self.add_clause_implied_by(
                    solver,
                    once(predicate![variable != value]).chain(exclusions.iter().copied()),
                    reification_literal,
                );
            }
        }

        // Finally, we link every supported value to its row selectors in both directions.
        for (value, selectors) in selectors_by_value {
            let assignment = predicate![variable == value];

            // A selected row assigns its value to the variable.
            for selector in &selectors {
                self.add_clause_implied_by(
                    solver,
                    [selector.get_false_predicate(), assignment],
                    reification_literal,
                );
            }

            // The value is only assigned when one of the rows that support it is selected.
            let selected = selectors
                .iter()
                .map(|selector| selector.get_true_predicate());
            self.add_clause_implied_by(
                solver,
                once(!assignment).chain(selected),
                reification_literal,
            );
        }
    }

    /// Adds the clause of `predicates`, extended with the negation of `reification_literal` if it
    /// is given.
    fn add_clause_implied_by(
        &self,
        solver: &mut Solver,
        predicates: impl IntoIterator<Item = Predicate>,
        reification_literal: Option<Literal>,
    ) {
        let negated_reification = reification_literal.map(|literal| literal.get_false_predicate());
        solver.add_clause(
            predicates.into_iter().chain(negated_reification),
            self.constraint_tag,
        );
    }
}

impl<Var: IntegerVariable> Constraint for Table<Var> {
    fn post(self, solver: &mut Solver) {
        self.encode(solver, None)
    }

    fn implied_by(self, solver: &mut Solver, reification_literal: Literal) {
        self.encode(solver, Some(reification_literal))
    }
}

impl<Var: IntegerVariable + 'static> NegatableConstraint for Table<Var> {
    type NegatedConstraint = NegativeTable<Var>;

    fn negation(&self) -> Self::NegatedConstraint {
        let xs = self.xs.clone();
        let table = self.table.clone();
        let constraint_tag = self.constraint_tag;

        NegativeTable {
            xs,
            table,
            constraint_tag,
        }
    }
}

struct NegativeTable<Var> {
    xs: Vec<Var>,
    table: Vec<Vec<i32>>,
    constraint_tag: ConstraintTag,
}

impl<Var: IntegerVariable> Constraint for NegativeTable<Var> {
    fn post(self, solver: &mut Solver) {
        // Every row is excluded by a clause,
        // which states that one of the variables differs from its value in the row.
        for row in self.table {
            let clause: Vec<_> = self
                .xs
                .iter()
                .zip(row)
                .map(|(x, value)| predicate![x != value])
                .collect();

            solver.add_clause(clause, self.constraint_tag);
        }
    }

    fn implied_by(self, solver: &mut Solver, reification_literal: Literal) {
        // As in `post`, but each clause only holds when `reification_literal` is true.
        for row in self.table {
            let clause: Vec<_> = self
                .xs
                .iter()
                .zip(row)
                .map(|(x, value)| predicate![x != value])
                .chain(once(reification_literal.get_false_predicate()))
                .collect();

            solver.add_clause(clause, self.constraint_tag);
        }
    }
}

impl<Var: IntegerVariable + 'static> NegatableConstraint for NegativeTable<Var> {
    type NegatedConstraint = Table<Var>;

    fn negation(&self) -> Self::NegatedConstraint {
        let xs = self.xs.clone();
        let table = self.table.clone();
        let constraint_tag = self.constraint_tag;

        Table {
            xs,
            table,
            constraint_tag,
        }
    }
}

#[cfg(test)]
mod tests {
    use pumpkin_core::results::CSPSolverExecutionFlag;

    use super::*;

    #[test]
    fn eliminating_all_supporting_rows_prunes_the_value() {
        let mut solver = Solver::default();

        let constraint_tag = solver.new_constraint_tag();
        let x1 = solver.new_named_bounded_integer(1, 2, "x1");
        let x2 = solver.new_named_sparse_integer([10, 20, 30], "x2");

        // Rows 3 and 4 are the only rows that support `x2 == 30` and `x1 == 2`.
        // Fixing `x1 == 1` excludes both of them,
        // which in turn removes `30` from the domain of `x2`.
        let rows = vec![vec![1, 10], vec![1, 20], vec![2, 30], vec![2, 30]];
        table(vec![x1, x2], rows, constraint_tag).post(&mut solver);

        let result = solver.propagate_to_fixpoint();
        assert_eq!(result, CSPSolverExecutionFlag::Feasible);

        solver.add_clause([predicate![x1 == 1]], constraint_tag);

        let result = solver.propagate_to_fixpoint();
        assert_eq!(result, CSPSolverExecutionFlag::Feasible);

        assert_eq!(solver.upper_bound(&x2), 20);
    }

    #[test]
    fn rows_that_can_never_be_selected_are_not_encoded() {
        let mut solver = Solver::default();

        let constraint_tag = solver.new_constraint_tag();
        let x1 = solver.new_named_bounded_integer(1, 2, "x1");
        let x2 = solver.new_named_sparse_integer([10, 20, 30], "x2");

        // Row 2 is a duplicate of row 1.
        // Rows 3 and 4 contain a value outside the domain of `x1` and of `x2`.
        // Only rows 1 and 5 remain.
        let rows = vec![
            vec![1, 10],
            vec![1, 10],
            vec![3, 20],
            vec![2, 40],
            vec![2, 30],
        ];
        let num_domains_before = solver.get_domains().count();
        table(vec![x1, x2], rows, constraint_tag).post(&mut solver);
        assert_eq!(solver.get_domains().count(), num_domains_before + 2);

        let result = solver.propagate_to_fixpoint();
        assert_eq!(result, CSPSolverExecutionFlag::Feasible);
        assert!(!solver.contains(&x2, 20));
    }

    #[test]
    fn column_with_a_single_remaining_value_is_fixed_when_reification_holds() {
        let mut solver = Solver::default();

        let constraint_tag = solver.new_constraint_tag();
        let reification_literal = solver.new_literal();
        let x1 = solver.new_named_bounded_integer(1, 2, "x1");
        let x2 = solver.new_named_sparse_integer([10, 20, 30], "x2");

        // After removing the row with `x1 == 3`, every row has `x2 == 10`.
        let rows = vec![vec![1, 10], vec![2, 10], vec![3, 20]];
        table(vec![x1, x2], rows, constraint_tag).implied_by(&mut solver, reification_literal);

        let result = solver.propagate_to_fixpoint();
        assert_eq!(result, CSPSolverExecutionFlag::Feasible);
        assert_eq!(solver.upper_bound(&x2), 30);

        solver.add_clause([reification_literal.get_true_predicate()], constraint_tag);

        let result = solver.propagate_to_fixpoint();
        assert_eq!(result, CSPSolverExecutionFlag::Feasible);
        assert_eq!(solver.lower_bound(&x2), 10);
        assert_eq!(solver.upper_bound(&x2), 10);
    }

    #[test]
    fn table_without_selectable_rows_is_infeasible() {
        let mut solver = Solver::default();

        let constraint_tag = solver.new_constraint_tag();
        let x1 = solver.new_named_bounded_integer(1, 2, "x1");

        table(vec![x1], vec![vec![3], vec![4]], constraint_tag).post(&mut solver);

        assert!(solver.is_inconsistent());
    }
}
