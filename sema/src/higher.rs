// ast->ir pass

use crate::{ir::Context, ty};
use text::ast;

pub fn pass(to: &mut Context<ty::InferType>, from: &[ast::Toplevel]) {
    _ = to;
    _ = from;
    todo!("uh oh")
}
