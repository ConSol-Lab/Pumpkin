//! This compiler pass reserves constraint tags for all the constraints in the model. This is
//! necessary because adding a constraint can cause inferences to be introduced in the proof.
//! However, we assume that the first n constraint tags are the flatzinc constraints. Therefore,
//! the root-level inferences would throw off that mapping.
//!
//! The constraints are moved from the AST into the [`CompilationContext`], together with their
//! tags, so that only one copy of them is kept during the compilation.

use super::context::CompilationContext;
use crate::flatzinc::ast::FlatZincAst;
use crate::flatzinc::error::FlatZincError;

pub(crate) fn run(
    ast: &mut FlatZincAst,
    context: &mut CompilationContext,
) -> Result<(), FlatZincError> {
    for decl in std::mem::take(&mut ast.constraint_decls) {
        let tag = context.solver.new_constraint_tag();
        context.constraints.push((tag, decl));
    }

    Ok(())
}
