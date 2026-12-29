use crate::{
    CFlag, CompileCtx, Node, Scope,
    env::{KeptView, Lexical},
    expr::{Expr, ExprId},
    node::{
        compiler::compile,
        lambda::{DefOrigin, InstanceTypes, LambdaDef},
    },
    typ::{FnType, Type, bounds, tvar::Level},
    wrap,
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;

/// How a bind site propagates kept trait impls into the default's lexical env.
#[derive(Clone, Copy)]
pub(super) enum KeptImpls<'a> {
    /// Static/check path: propagate `ctx.env`'s currently visible kept impls.
    Current,
    /// Dynamic-bind path: propagate the call site's saved `KeptView`.
    Saved(Option<&'a KeptView>),
}

impl KeptImpls<'_> {
    pub(super) fn apply(self, ctx: &CompileCtx, env: &mut Lexical) {
        match self {
            KeptImpls::Current => ctx.env.name_kept_impls(env),
            KeptImpls::Saved(Some(kept)) => kept.name_in(env),
            KeptImpls::Saved(None) => (),
        }
    }
}

// CR claude for claude: [bug/medium] A labeled default `#d = *r` of a lambda in an `on`
// block is not read when the call is made. `on k { let f = |#d = *r, x: i64| d + x;
// f(live(j)) }` gives 12 at the second call, a stale `d` beside the new `x`; ee2c0d2c3,
// `*r` in the body, and the same call through a wrapper lambda all give 22.
// (rev1228g-18) marks the default `ON_ARM_DEREF`, but it is compiled here under the
// caller's clocks only. Give it the clock of the call it is evaluated for. `on_twin`
// samples such a default on the event's pulse alone, the same mistake, so it cannot see
// this. probe:
// design/review-2026-12-26/repro/rev1229-09-default-not-read-at-the-call.gx
// (rev1229-09)
/// Compile and type-check an omitted labeled default of `f` at bind time,
/// in `f`'s lexical environment under the site's dynamic error handlers.
#[allow(clippy::too_many_arguments)]
pub(super) fn checked_default(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    f: &LambdaDef,
    name: &ArcStr,
    expr: &Expr,
    site: Option<&FnType>,
    kept: KeptImpls<'_>,
) -> Result<Node> {
    let pass = CFlag::CheckOnly
        | CFlag::FusionDisabled
        | CFlag::ExpandSeq
        | CFlag::WarningsAreErrors;
    let lex_ctx = CFlag::SeqStep | CFlag::InArm | CFlag::RunEvent | CFlag::Dispatch;
    let mut default_flags = match &f.origin {
        DefOrigin::Source { flags: def_flags, .. } => {
            (*def_flags & !(pass | lex_ctx)) | (flags & pass)
        }
        DefOrigin::Runtime(_) => flags & !(lex_ctx | CFlag::ReplaceImports),
    };
    default_flags.remove(CFlag::WarnUnhandled);
    let restored = f.restore_captures(&mut ctx.env);
    let mut env = f.env.called_in(&scope.load);
    kept.apply(ctx, &mut env);
    let dynamic = match f.scope.dynamic.on_scope() {
        Some(os) if !scope.dynamic.has_on_scope(os) => scope.dynamic.without_on(),
        _ => scope.dynamic.clone(),
    };
    let local_scope =
        Scope { dynamic, lexical: f.scope.lexical.clone(), load: env.load.clone() };
    let compiled = bounds::scoped(|| {
        let zmark = crate::ZonkMark::begin(ctx);
        let out = ctx.with_restored(env, |ctx| {
            let mut types = InstanceTypes::of_default(ctx, f, name, expr.id, site)?;
            let mut node = f.in_signature(ctx, Some(types.clone()), |ctx| {
                compile(ctx, default_flags, expr.clone(), &local_scope, top_id)
            })?;
            let res = node.typecheck0_instance(ctx, &mut types);
            Ok::<_, anyhow::Error>((node, res))
        });
        if let Some(restored) = restored {
            restored.forget(&mut ctx.env)
        }
        let (mut node, res) = match out {
            Ok(pair) => pair,
            Err(e) => {
                bounds::freeze_err(&e);
                zmark.discard(ctx);
                return Err(e);
            }
        };
        let label = |ft: &FnType| -> Option<Type> {
            ft.args.iter().find(|a| a.label() == Some(name)).map(|a| a.typ.clone())
        };
        let typ = node.typ();
        let res = res.and_then(|()| match site.and_then(|s| label(s)) {
            Some(t) => {
                let (rt, rtyp) =
                    (t.resolve_tvars().normalize(), typ.resolve_tvars().normalize());
                let decided = !rt.has_unbound() && !rtyp.has_unbound();
                let fits = || {
                    bounds::fits(&ctx.env, &rtyp, &rt, Level::TOP).is_ok() || {
                        let dem = typ.resolve_tvars_demanded_bottom().normalize();
                        dem != rtyp
                            && bounds::fits(&ctx.env, &dem, &rt, Level::TOP).is_ok()
                    }
                };
                match decided && !rt.contains(&ctx.env, &rtyp)? && !fits() {
                    true => bail!(
                        "type mismatch {rt} does not contain {rtyp}: the default of #{name} \
                         is passed where the call leaves #{name} out"
                    ),
                    false => Ok(()),
                }
            }
            None => Ok(()),
        });
        match wrap!(node, res) {
            Ok(()) => {
                let mut memo = crate::typ::ZonkMemo::input_end();
                node.zonk(&mut memo);
                let _binds = zmark.zonk(ctx, &mut memo);
                #[cfg(debug_assertions)]
                for id in _binds.iter() {
                    if let Some(b) = ctx.env.by_id.get(id)
                        && let Some(tv) = b.typ.first_tvar()
                    {
                        panic!(
                            "BUG: defaults.rs left TVar {tv:?} on bind `{}` ({id:?}) at {}: {:?} (default #{name} of {})",
                            b.name, b.pos, b.typ, f.scope.lexical
                        );
                    }
                }
                Ok(node)
            }
            Err(e) => {
                bounds::freeze_err(&e);
                zmark.discard(ctx);
                ctx.discard(node);
                Err(e)
            }
        }
    });
    compiled
}
