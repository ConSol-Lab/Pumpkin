//! Reads a FlatZinc file into a [`FlatZincAst`] with [`parse`].
//!
//! The `flatzinc` crate parses each line as one statement.

use std::io::BufRead;
use std::io::BufReader;
use std::io::Read;
use std::str::FromStr;

use log::info;

use super::FlatZincError;
use super::ast::FlatZincAst;
use super::ast::FlatZincAstBuilder;
use super::ast::SingleVarDecl;
use super::ast::VarArrayDecl;
use crate::flatzinc::MAX_INTEGER_VALUE;
use crate::flatzinc::MIN_INTEGER_VALUE;

pub(crate) fn parse(source: impl Read) -> Result<FlatZincAst, FlatZincError> {
    let reader = BufReader::new(source);

    let mut ast_builder = FlatZincAst::builder();

    for line in reader.lines() {
        let mut line = line?;

        // When MiniZinc compiles a FlatZinc file again, it adds a `bool2int` call around the
        // Boolean variables of an `int_search`.
        // The `flatzinc` crate rejects a call inside an annotation, while Pumpkin can search over
        // the Boolean variables directly.
        if line.trim_start().starts_with("solve") {
            line = strip_bool2int(&line);
        }

        match flatzinc::statements::Stmt::from_str(&line) {
            Ok(stmt) => match stmt {
                // Pumpkin needs neither comments nor predicate declarations.
                flatzinc::Stmt::Comment(_) | flatzinc::Stmt::Predicate(_) => {}

                flatzinc::Stmt::Parameter(decl) => ast_builder.add_parameter_decl(decl),
                flatzinc::Stmt::Variable(decl) => parse_var_decl(&mut ast_builder, decl)?,
                flatzinc::Stmt::Constraint(constraint) => ast_builder.add_constraint(constraint),
                flatzinc::Stmt::SolveItem(solve_item) => ast_builder.set_solve_item(solve_item),
            },
            Err(msg) => {
                return Err(FlatZincError::SyntaxError(msg.into()));
            }
        }
    }

    ast_builder.build()
}

/// Replaces every `bool2int(<argument>)` in `line` by `<argument>`, including calls nested in an
/// argument.
///
/// A call without a closing parenthesis is left in place, for the parser to reject.
fn strip_bool2int(line: &str) -> String {
    const BOOL2INT_CALL_START: &str = "bool2int(";

    // `stripped_line` holds the part of `line` that has been processed, with its calls removed.
    // `remaining_line` holds the part that has not been processed yet.
    let mut stripped_line = String::new();
    let mut remaining_line = line;

    // Each iteration removes the first call in `remaining_line`.
    // For `x, bool2int(f(b)), y`, `before_call` is `x, `, `argument` is `f(b)` and `after_call` is
    // `, y`.
    while let Some((before_call, argument_and_after)) =
        remaining_line.split_once(BOOL2INT_CALL_START)
    {
        // Without a closing parenthesis, the call stays in the text copied after the loop.
        let Some(argument_length) = closing_parenthesis_index(argument_and_after) else {
            break;
        };
        let argument = &argument_and_after[..argument_length];
        let after_call = &argument_and_after[argument_length + 1..];

        // Copy the text before the call and the argument, which drops `bool2int(` and its `)`.
        // The argument may itself contain calls, so they are stripped as well.
        stripped_line.push_str(before_call);
        stripped_line.push_str(&strip_bool2int(argument));
        remaining_line = after_call;
    }

    // Copy the text after the last call.
    stripped_line.push_str(remaining_line);
    stripped_line
}

/// Returns the index of the `)` that closes a parenthesis opened just before `text`, if `text`
/// contains it.
///
/// For `f(b)), y` it is the second `)`, at index 4.
fn closing_parenthesis_index(text: &str) -> Option<usize> {
    // The number of parentheses opened in `text` and not yet closed.
    let mut open_parentheses = 0;

    for (index, character) in text.char_indices() {
        match character {
            '(' => open_parentheses += 1,
            ')' if open_parentheses == 0 => return Some(index),
            ')' => open_parentheses -= 1,
            _ => {}
        }
    }

    None
}

fn parse_var_decl(
    ast: &mut FlatZincAstBuilder,
    decl: flatzinc::VarDeclItem,
) -> Result<(), FlatZincError> {
    match decl {
        flatzinc::VarDeclItem::Bool { id, expr, annos } => {
            ast.add_variable_decl(SingleVarDecl::Bool { id, expr, annos });
            Ok(())
        }

        flatzinc::VarDeclItem::IntInRange {
            id,
            lb,
            ub,
            expr,
            annos,
        } => {
            ast.add_variable_decl(SingleVarDecl::IntInRange {
                id,
                lb,
                ub,
                expr,
                annos,
            });
            Ok(())
        }

        flatzinc::VarDeclItem::IntInSet {
            id,
            set,
            expr: _,
            annos,
        } => {
            ast.add_variable_decl(SingleVarDecl::IntInSet { id, set, annos });
            Ok(())
        }

        flatzinc::VarDeclItem::ArrayOfBool {
            ix: _,
            id,
            annos,
            array_expr,
        } => {
            ast.add_variable_array(VarArrayDecl::Bool {
                id,
                annos,
                array_expr,
            });

            Ok(())
        }

        flatzinc::VarDeclItem::ArrayOfInt {
            ix: _,
            id,
            annos,
            array_expr,
        } => {
            ast.add_variable_array(VarArrayDecl::Int {
                id,
                annos,
                array_expr,
            });
            Ok(())
        }
        flatzinc::VarDeclItem::ArrayOfIntInRange {
            ix: _,
            id,
            annos,
            array_expr,
            ..
        } => {
            ast.add_variable_array(VarArrayDecl::Int {
                id,
                annos,
                array_expr,
            });
            Ok(())
        }

        flatzinc::VarDeclItem::ArrayOfIntInSet {
            ix: _,
            id,
            annos,
            array_expr,
            set: _,
        } => {
            ast.add_variable_array(VarArrayDecl::Int {
                id,
                annos,
                array_expr,
            });
            Ok(())
        }

        flatzinc::VarDeclItem::Int { id, expr, annos } => {
            info!(
                "Unbounded integer detected in the model, defaulting to minimum value {MIN_INTEGER_VALUE} and maximum value {MAX_INTEGER_VALUE}. If this is insufficient then consider setting the bounds manually"
            );
            ast.add_variable_decl(SingleVarDecl::IntInRange {
                id,
                lb: MIN_INTEGER_VALUE as i128,
                ub: MAX_INTEGER_VALUE as i128,
                expr,
                annos,
            });
            Ok(())
        }

        flatzinc::VarDeclItem::Float { .. }
        | flatzinc::VarDeclItem::BoundedFloat { .. }
        | flatzinc::VarDeclItem::ArrayOfFloat { .. }
        | flatzinc::VarDeclItem::ArrayOfBoundedFloat { .. } => {
            Err(FlatZincError::UnsupportedVariable("float".into()))
        }

        flatzinc::VarDeclItem::SetOfInt { .. }
        | flatzinc::VarDeclItem::SubSetOfIntSet { .. }
        | flatzinc::VarDeclItem::SubSetOfIntRange { .. }
        | flatzinc::VarDeclItem::ArrayOfSet { .. }
        | flatzinc::VarDeclItem::ArrayOfSubSetOfIntRange { .. }
        | flatzinc::VarDeclItem::ArrayOfSubSetOfIntSet { .. } => {
            Err(FlatZincError::UnsupportedVariable("set".into()))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bool2int_in_search_annotation_is_stripped() {
        let line = "solve :: seq_search([int_search(x,first_fail,indomain_min,complete),\
                    int_search(bool2int(b),first_fail,indomain_min,complete),\
                    int_search(bool2int([c,d]),input_order,indomain_max)]) minimize o;";

        assert_eq!(
            strip_bool2int(line),
            "solve :: seq_search([int_search(x,first_fail,indomain_min,complete),\
             int_search(b,first_fail,indomain_min,complete),\
             int_search([c,d],input_order,indomain_max)]) minimize o;"
        );
    }

    #[test]
    fn nested_bool2int_is_stripped_up_to_its_closing_parenthesis() {
        assert_eq!(
            strip_bool2int("solve :: f(bool2int(g(bool2int(b))), bool2int(c)) satisfy;"),
            "solve :: f(g(b), c) satisfy;"
        );
    }

    #[test]
    fn unclosed_bool2int_is_left_in_place() {
        assert_eq!(
            strip_bool2int("solve :: f(bool2int(b satisfy;"),
            "solve :: f(bool2int(b satisfy;"
        );
    }
}
