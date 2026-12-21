//! AST-to-AST lowering of `fresh e { .. }` (`design/fresh_blocks.md`): a
//! block that starts over at each fire of its event and runs live
//! between. It is a call of the block as a function of the event,
//! `(|#frv| { .. })(e)`, marked [`ExprKind::Fresh`]: the call holds no
//! instance until its argument first fires, and builds a new one, born,
//! at each fire.

use super::{Parts, let_pat, r#ref, refuse_rec};
use crate::{
    expr::{
        ApplyExpr, Arg, ArgKind, Expr, ExprKind, LambdaBody, LambdaExpr, Name,
        SeqTrigger, StructurePattern, WrittenAt,
    },
    typ::Type,
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use poolshark::local::LPooled;
use triomphe::Arc;

/// The prefix of the parameter that takes a block's event, `#frv<id>`.
const EVENT: &str = "#frv";

pub(super) fn desugar(seq: &Parts) -> Result<Expr> {
    let pos = seq.spec.pos;
    let Some(trigger) = seq.trigger else { bail!("BUG: a fresh block with no event") };
    let event = format_compact!("{EVENT}{}", seq.spec.id.inner());
    let mut body: LPooled<Vec<Expr>> = LPooled::take();
    if let SeqTrigger::Bind(b) = trigger {
        refuse_rec(seq.spec, b)?;
        body.push(let_pat(
            pos,
            b.mutable,
            b.pattern.clone(),
            b.typ.clone(),
            r#ref(pos, &event),
        ))
    }
    body.extend(seq.body.iter().cloned());
    let block = ExprKind::Block { exprs: Arc::from_iter(body.drain(..)) }.to_expr(pos);
    let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: Default::default(),
        below: Default::default(),
        args: Arc::from_iter([Arg {
            comments: Default::default(),
            kind: ArgKind::Positional,
            pattern: StructurePattern::Bind(Name::from(event.as_str())),
            constraint: None,
            pos: WrittenAt(pos),
        }]),
        vargs: None,
        rtype: None,
        constraints: Arc::from(Vec::<(ArcStr, Type)>::new()),
        throws: None,
        body: LambdaBody::Expr(block),
    }))
    .to_expr(pos);
    let call = ExprKind::Apply(ApplyExpr {
        args: Arc::from_iter([(None, trigger.expr().clone())]),
        function: Arc::new(lambda),
    })
    .to_expr(pos);
    Ok(ExprKind::Fresh(Arc::new(call)).to_expr(pos))
}

#[cfg(test)]
#[path = "fresh_test.rs"]
mod test;
