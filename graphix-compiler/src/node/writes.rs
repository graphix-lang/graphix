//! Free variable and connect reference walk over a lambda's defaults and body.

use crate::{
    BindId,
    env::Env,
    expr::{self, Expr, ModPath, seq},
};
use poolshark::local::LPooled;

/// Outer bindings referenced (`Ref` or `Connect`) by a lambda's default
/// expressions and body, respecting all inner lexical bindings, shadowing,
/// modules, traits, and block-wide `use` statements.
pub(crate) fn free_binds(
    env: &Env,
    scope: &ModPath,
    argspec: &[expr::Arg],
    body: &Expr,
    replace: bool,
) -> LPooled<Vec<BindId>> {
    seq::free_binds(env, scope, argspec, body, replace)
}

#[cfg(test)]
#[path = "writes_test.rs"]
mod test;
