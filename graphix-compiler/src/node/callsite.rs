use super::{
    NOP, Nop, WakeBit,
    bind::Ref,
    collection::CollectionIntrinsic,
    compiler::compile,
    error::{RaiseProbe, join_raised},
    lambda::{
        BuiltInLambda, DefKind, DefOrigin, GXLambda, InstanceTypes, Lambda, LambdaDef,
        same_parameters,
    },
    pattern::StructPatternNode,
    solving,
    wake::{FreshFrame, TrackedFires},
};
use crate::{
    Apply, ApplyView, BindId, BindMode, CFlag, CompileCtx, DefAssertionKind, ExecCtx,
    FnArgIdentity, Gc, GcSlice, LambdaId, LambdaInstanceId, Node, NodeView, Notify, Refs,
    ResolvingLambda, Scope, StaticHold, Tag, TagValue, Update, View, analysis, bailat,
    branch::timed,
    cost::{ForkSite, Meter},
    dbgenv,
    effects::RecursionKind,
    env::{Env, KeptView, Lexical, LoadToken, TraitMethodRef},
    explain::{self, Because, Explain, Note, Reached},
    expr::{ApplyExpr, At, Expr, ExprId, ExprKind, Told},
    fusion::{
        self,
        emit::{
            BodyCx, Called, CompiledExpr, emit_builtin_call_node, emit_lambda_call_node,
        },
        lowering::MarshalArg,
        share::{self, SlotShare},
    },
    image::{
        self, ImageBuf,
        nodes::{
            NodeTag, decode_node, decode_nodes, encode_nodes, opt_node_decode,
            opt_node_encode, put_tag,
        },
    },
    perfdbg,
    profile::{self, Phase},
    prune::BoundaryRef,
    seek::BoundBy,
    stack::ensure_sufficient,
    typ::{
        FnArgKind, FnArgType, FnType, TVar, Type,
        bounds::{self, Use},
        tvar::{
            AtLevel, BoundAt, InTask, Judgment, Level, RigidGate, StandingEnds,
            current_level, new_task,
        },
    },
    wrap,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Context, Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use indexmap::{IndexMap, map::Entry as ArgEntry};
use log::warn;
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    collections::hash_map::Entry,
    fmt::{self, Write as _},
    hash::{BuildHasher, Hash, Hasher},
    mem,
    sync::{
        OnceLock,
        atomic::{AtomicBool, Ordering::Relaxed},
    },
};
use triomphe::Arc as TArc;

/// Reject a direct call to a sync variadic builtin with no positional
/// arguments (`str::concat()`, `and()`): the node has no data inputs and
/// can never fire. Only a `Ref` to a binding that names the builtin is
/// checkable.
fn reject_dead_variadic_call(
    ctx: &CompileCtx,
    scope: &Scope,
    f: &Expr,
    args: &TArc<[(Option<ArcStr>, Expr)]>,
) -> Result<()> {
    let path = match &f.kind {
        ExprKind::Ref { name } => name,
        _ => return Ok(()),
    };
    if args.iter().any(|(label, _)| label.is_none()) {
        return Ok(());
    }
    let Some((_, bind)) = ctx.env.lookup_bind(&scope.lexical, path).ok().flatten() else {
        return Ok(());
    };
    let Some(info) = ctx.builtin_bindings.get(&bind.id) else {
        return Ok(());
    };
    if info.typ.vargs.is_none()
        || info.typ.args.iter().any(|a| a.is_positional())
        || !ctx.builtin_effect(info.name.as_str()).kind().is_sync()
    {
        return Ok(());
    }
    bail!(
        "calling `{path}` with no positional arguments can never produce \
         a value: a sync variadic builtin with no data inputs never fires. \
         Pass it at least one argument, or use never() to express a value \
         that never arrives"
    )
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, netidx_derive::Pack)]
pub(crate) enum ArgKey {
    Positional(usize),
    Named(ArcStr),
}

impl ArgKey {
    fn keyed<'a>(
        labels: impl Iterator<Item = Option<&'a ArcStr>>,
    ) -> impl Iterator<Item = ArgKey> {
        let mut positional = 0;
        labels.map(move |label| match label {
            Some(name) => ArgKey::Named(name.clone()),
            None => {
                positional += 1;
                ArgKey::Positional(positional - 1)
            }
        })
    }

    /// Each formal's key in signature order: a labeled parameter by
    /// name, the k-th positional one as `Positional(k)`.
    pub(crate) fn of_formals(args: &[FnArgType]) -> impl Iterator<Item = ArgKey> + '_ {
        Self::keyed(args.iter().map(|a| a.label()))
    }

    /// Each written argument's key in source order.
    pub(crate) fn of_written(
        args: &[(Option<ArcStr>, Expr)],
    ) -> impl Iterator<Item = ArgKey> + '_ {
        Self::keyed(args.iter().map(|(label, _)| label.as_ref()))
    }

    /// The variadic keys of a signature with `positional` positional
    /// formals.
    fn variadic(positional: usize) -> impl Iterator<Item = ArgKey> {
        (positional..).map(ArgKey::Positional)
    }
}

impl fmt::Display for ArgKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ArgKey::Positional(k) => write!(f, "positional argument {k}"),
            ArgKey::Named(name) => write!(f, "#{name}"),
        }
    }
}

/// What an instance registers for its body's check: its fn-typed formals
/// bound to the lambdas its arguments are, and keyed by definition and
/// position (`CompileCtx::instance_fn_params`), with what each key held.
#[derive(Default)]
struct FnParams {
    binds: LPooled<Vec<BindId>>,
    formals: SmallVec<[((ExprId, u32), Option<BindId>); 4]>,
    args: SmallVec<[BindId; 4]>,
    /// The arguments' bindings the instance binds statically, which the
    /// site holds ([`CallSite::hold_static`]).
    held: SmallVec<[BindId; 2]>,
}

thread_local! {
    static DEFERRED_TAIL_LOOPS: RefCell<Vec<SmallVec<[analysis::TailLoops; 2]>>> =
        const { RefCell::new(Vec::new()) };
}

struct DeferredTailLoopsFrame;

impl DeferredTailLoopsFrame {
    fn enter() -> Self {
        DEFERRED_TAIL_LOOPS.with(|s| s.borrow_mut().push(SmallVec::new()));
        Self
    }

    fn finish(self) -> SmallVec<[analysis::TailLoops; 2]> {
        let out = DEFERRED_TAIL_LOOPS.with(|s| s.borrow_mut().pop().unwrap_or_default());
        mem::forget(self);
        out
    }
}

impl Drop for DeferredTailLoopsFrame {
    fn drop(&mut self) {
        DEFERRED_TAIL_LOOPS.with(|s| {
            let _ = s.borrow_mut().pop();
        });
    }
}

fn record_deferred_tail_loops(due: analysis::TailLoops) {
    DEFERRED_TAIL_LOOPS.with(|s| {
        if let Some(frame) = s.borrow_mut().last_mut() {
            frame.push(due);
        }
    });
}

fn fn_def_fingerprint(
    def: &LambdaDef,
    ctx: &CompileCtx,
    stack: &mut SmallVec<[LambdaId; 4]>,
) -> u64 {
    ensure_sufficient(|| {
        let mut h = ahash::RandomState::with_seeds(0, 0, 0, 0).build_hasher();
        def.source.hash(&mut h);
        def.captured_ids(&mut |id| {
            let mut hash_def = |cap_def: &LambdaDef| {
                if let Some(pos) = stack.iter().position(|x| *x == cap_def.id) {
                    1u8.hash(&mut h);
                    pos.hash(&mut h);
                } else {
                    stack.push(cap_def.id);
                    let sub = fn_def_fingerprint(cap_def, ctx, stack);
                    stack.pop();
                    2u8.hash(&mut h);
                    sub.hash(&mut h);
                }
            };
            if !ctx.rebinds(id)
                && let Some(cap_def) = ctx
                    .bind_to_lambda
                    .get(&id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
            {
                hash_def(cap_def);
            } else if let Some(lid) = ctx.fn_forward_resolutions.get(&id).copied() {
                if let Some(cap_def) =
                    ctx.lambda_defs.get(&lid).and_then(|v| v.downcast_ref::<LambdaDef>())
                {
                    hash_def(cap_def);
                } else {
                    3u8.hash(&mut h);
                    lid.hash(&mut h);
                }
            } else if ctx.env.by_id.get(&id).is_some_and(|b| b.typ.is_function(&ctx.env))
            {
                4u8.hash(&mut h);
                id.hash(&mut h);
            }
        });
        h.finish()
    })
}

/// The call's argument nodes, keyed for signature lookups and iterating
/// in source order: the written arguments, then the defaults a bind
/// added. A forked update merges its parts in that order.
pub(crate) type ArgMap = IndexMap<ArgKey, Arg, ahash::RandomState>;

#[derive(Debug)]
pub(crate) struct Arg {
    pub id: BindId,
    pub node: Option<Node>,
    pub stage: ArgStage,
    /// The argument's expression, which a reference to it shows.
    pub spec: TArc<Expr>,
}

impl Arg {
    pub(crate) fn new(
        id: BindId,
        node: Option<Node>,
        stage: ArgStage,
        spec: TArc<Expr>,
    ) -> Self {
        Arg { id, node, stage, spec }
    }
}

/// Where an argument came from and, for a default the call omits, how
/// far the bind has taken it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ArgStage {
    /// Written at the call.
    Given,
    /// An omitted default's placeholder before any bind (`fill_omitted`).
    Placeholder,
    /// A default a bind compiled and has not run (`prepare_bind`).
    Compiled,
    /// A default every update runs: a static bind's from the first
    /// update, another bind's once `prime_bound` ran it.
    Running,
}

impl ArgStage {
    pub(crate) fn is_default(self) -> bool {
        self != ArgStage::Given
    }

    /// Whether an update runs the argument.
    fn runs(self) -> bool {
        matches!(self, ArgStage::Given | ArgStage::Running)
    }
}

/// Where a site judges a default. At the check, the default compiles in
/// its definition's environment, where a variable of an enclosing
/// definition whose check has closed is that definition's scheme, of which
/// the callee is one instance: the judgment takes a copy of it rather than
/// deciding it. At the bind, the environment is the instance's, and the
/// default takes its types from its definition's check
/// ([`InstanceTypes::of_default`]), as an instance's body does.
#[derive(Clone, Copy)]
enum Judge {
    /// The functions the default holds have their own defaults judged at
    /// the label ([`check_hidden_defaults`]), whose cells they narrow so.
    Check(Narrowing),
    Bind,
}

/// How an omitted default meets its formal at a call: given the formal
/// and the default's type, it checks the default as the call's widening
/// checks a written argument; the note names the bindings to annotate
/// where the default is undecided ([`undecided_binds`]).
type Join<'a> =
    dyn FnMut(&Env, &ArcStr, &Type, &Type, Option<CompactString>) -> Result<()> + 'a;

/// A labeled default of `f` compiled in `f`'s environment, where its
/// names are, and judged in the site's, where the site's types are:
/// against the site's view of the label, which the default narrows and
/// the instance runs with; where the site hides the label, against `f`'s
/// own parameter, and then against the label of `value`, the function as
/// the site holds it, which it narrows.
#[derive(Clone, Copy)]
enum KeptImpls<'a> {
    /// Static/check path: propagate `ctx.env`'s currently visible kept impls.
    Current,
    /// Dynamic-bind path: propagate the call site's saved `KeptView`.
    Saved(Option<&'a KeptView>),
}

impl KeptImpls<'_> {
    fn apply(self, ctx: &CompileCtx, env: &mut Lexical) {
        match self {
            KeptImpls::Current => ctx.env.name_kept_impls(env),
            KeptImpls::Saved(Some(kept)) => kept.name_in(env),
            KeptImpls::Saved(None) => (),
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn checked_default(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    f: &LambdaDef,
    name: &ArcStr,
    expr: &Expr,
    site: Option<&FnType>,
    value: Option<&FnType>,
    kept: KeptImpls<'_>,
    judge: Judge,
    join: Option<&mut Join<'_>>,
) -> Result<Node> {
    // XCR gemini for gemini: [bug/critical] `checked_default` initializes
    // `default_flags` from the call site's `flags` and only overrides `BindBuiltins |
    // NoBuiltins` from `f.origin`, leaking call-site context flags (`SeqStep`, `InArm`,
    // `RunEvent`, `Dispatch`, `ReplaceImports`) into the callee's labeled default
    // expression. When a function whose default contains a `select` is called inside a
    // `seq` step, the default's `Select` is compiled as seq-world (`View::Birth` on
    // first arm entry plus `TrackedFires`), violating lexical seq boundaries and
    // diverging between the interpreter and the JIT (which fuses the un-lowered default
    // as bind-driven). Derive `default_flags` from `def_flags` (preserving only
    // session/pass flags like `CheckOnly`, `FusionDisabled`, `ExpandSeq` and stripping
    // `WarnUnhandled`), and strip `SeqStep | InArm | RunEvent | Dispatch` in the
    // fallback path. probe:
    // design/review-2026-12-12/repro/c-callsite-default-seqstep-div.gx (c-callsite-02)
    // 2026-12-14 gemini: checked_default compiles defaults under f.env lexical
    // semantics without inheriting caller seq step view; pin
    // lang::cr_w2b::c_callsite_02_default_select_inside_seq_step_keeps_lexical_semantics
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
    // XCR gemini for gemini: [bug/high] `checked_default` restores bare `f.env.clone()`
    // with `local_scope.load = f.env.load.clone()`, and
    // `CallSite::typecheck_static_defaults` likewise restores bare `def.env.clone()`,
    // omitting both `f.env.called_in(&scope.load)` and kept impls (`name_kept_impls` /
    // `KeptView::name_in`) that `LambdaDef::instantiate` applies. When a dynamic module
    // calls a host function with an omitted labeled default, closures or trait calls
    // compiled from the default fail to see the caller load's private trait impls
    // (failing elaboration via `InstanceTypes::of_default`'s `.unwrap_or_default()` or
    // failing runtime bind with `binding the callee failed`, while an identical body
    // closure succeeds) and fail to inherit the caller's `LoadToken` (surviving dynamic
    // module reload instead of retiring). Construct `env =
    // f.env.called_in(&scope.load)`, propagate kept impls into `env`, and set
    // `local_scope.load = env.load.clone()` in both `checked_default` and
    // `CallSite::typecheck_static_defaults`. probe:
    // design/review-2026-12-12/repro/t-env-b-default-with-restored-load.sh
    // (c-callsite-08)
    // 2026-12-14 gemini: checked_default restores f.env.called_in(&scope.load) for
    // load-private impl visibility and dynamic reload retirement; pins
    // lang::cr_w2b::c_callsite_08_*
    let mut env = f.env.called_in(&scope.load);
    kept.apply(ctx, &mut env);
    let local_scope = Scope {
        dynamic: scope.dynamic.clone(),
        lexical: f.scope.lexical.clone(),
        load: env.load.clone(),
    };
    let compiled = ctx.with_restored(env, |ctx| {
        let types = match judge {
            Judge::Bind => Some(InstanceTypes::of_default(ctx, f, name, expr.id, site)?),
            Judge::Check(_) => None,
        };
        // a check outside the definition reads its scheme, whose cells it
        // may not decide: it compiles among generic cells, and the copy
        // below is what it judges
        let _level = (matches!(judge, Judge::Check(_)) && !ctx.rec_defs.contains(&f.id))
            .then(|| AtLevel::enter(Level::GENERIC));
        let mut node = f.in_signature(ctx, types.clone(), |ctx| {
            compile(ctx, default_flags, expr.clone(), &local_scope, top_id)
        })?;
        super::bind::name_value(&mut node, true);
        let res = match types {
            Some(mut types) => node.typecheck0_instance(ctx, &mut types),
            None => node.typecheck0(ctx),
        };
        Ok::<_, anyhow::Error>((node, res))
    });
    if let Some(restored) = restored {
        restored.forget(&mut ctx.env)
    }
    let (node, res) = compiled?;
    let label = |ft: &FnType| -> Option<Type> {
        ft.args.iter().find(|a| a.label() == Some(name)).map(|a| a.typ.clone())
    };
    let copy = match judge {
        Judge::Check(_) if node.typ().has_unbound() => {
            Some(bounds::instantiate(node.typ(), current_level()))
        }
        Judge::Check(_) | Judge::Bind => None,
    };
    let typ = copy.as_ref().unwrap_or(node.typ());
    let hidden = |ctx: &mut CompileCtx, t: &Type| match judge {
        Judge::Check(narrowing) => {
            check_hidden_defaults(ctx, flags, scope, top_id, t, typ, narrowing)
        }
        Judge::Bind => Ok(()),
    };
    // the check judged the default where the site was checked, and the
    // instance's types are its scheme's: nothing is left to relate
    let judged = matches!(judge, Judge::Bind);
    let res = res.and_then(|()| match site.and_then(|s| label(s)) {
        // what is left is to see that the instance was given what the
        // site was checked with, both decided by now
        Some(t) if judged => {
            let (rt, rtyp) =
                (t.resolve_tvars().normalize(), typ.resolve_tvars().normalize());
            let decided = !rt.has_unbound() && !rtyp.has_unbound();
            let fits = || {
                bounds::fits(&ctx.env, &rtyp, &rt, Level::TOP, false).is_ok() || {
                    let dem = typ.resolve_tvars_demanded_bottom().normalize();
                    dem != rtyp
                        && bounds::fits(&ctx.env, &dem, &rt, Level::TOP, false).is_ok()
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
        None if judged => Ok(()),
        Some(t) => {
            match join {
                Some(join) => {
                    let undecided = typ
                        .has_free_in_data()
                        .then(|| undecided_binds(ctx, &node, "at this call"))
                        .flatten();
                    join(&ctx.env, name, &t, typ, undecided)
                }
                None => t.check_contains(&ctx.env, typ),
            }?;
            hidden(ctx, &t)
        }
        // the default is held as a written argument is, in the signature
        // the call sees it in
        None => {
            let mut gates: LPooled<Vec<RigidGate>> = LPooled::take();
            let inst = callee_instance(ctx, f, name, site, &mut gates);
            let own = label(&inst);
            let held = value.and_then(|sig| label(sig));
            if let Some(t) = &own {
                t.check_contains(&ctx.env, typ)?;
                hidden(ctx, t)?;
            }
            match &held {
                None => Ok(()),
                Some(t) => {
                    t.check_contains(&ctx.env, typ)?;
                    // a label that is one constraint in both signatures
                    // reads the same to the walk above, which judged it
                    match &own {
                        Some(own) if !own.has_unbound() && own == t => Ok(()),
                        Some(own) if own.one_constraint(&ctx.env, t) => Ok(()),
                        Some(_) | None => hidden(ctx, t),
                    }
                }
            }
        }
    });
    match wrap!(node, res) {
        Ok(()) => Ok(node),
        Err(e) => {
            ctx.discard(node);
            Err(e)
        }
    }
}

/// The labeled defaults of the lambdas `value` may hold that `formal`
/// hides or makes optional, each judged at `formal`'s view.
fn judge_hidden_defaults(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    formal: &FnType,
    value: &FnType,
    narrowing: Narrowing,
) -> Result<()> {
    let def = value.lambda_ids.own().and_then(|id| ctx.lambda_defs.get(&id).cloned());
    let mut bound =
        |env: &Env,
         _: &ArcStr,
         label: &Type,
         default: &Type,
         _: Option<CompactString>| { label.check_contains(env, default) };
    for def in def.iter() {
        let Some(f) = def.downcast_ref::<LambdaDef>() else { continue };
        for (a, spec) in f.typ.args.iter().zip(f.argspec.iter()) {
            let (Some(name), Some(expr)) = (a.label(), spec.kind.default()) else {
                continue;
            };
            let required = formal.args.iter().find(|fa| fa.label() == Some(name));
            if required.is_some_and(|fa| !fa.kind.has_default()) {
                continue;
            }
            // a default whose value holds its own function reaches itself:
            // the judgment in progress is the one it gets
            if !ctx.enter_default(f.id, name) {
                continue;
            }
            let (probe, covered) = RaiseProbe::open(ctx, scope);
            let node = checked_default(
                ctx,
                flags,
                &covered,
                top_id,
                f,
                name,
                expr,
                Some(formal),
                Some(value),
                KeptImpls::Current,
                Judge::Check(match narrowing {
                    Narrowing::Constructed => Narrowing::Constructed,
                    Narrowing::Site | Narrowing::Written | Narrowing::Copy => {
                        Narrowing::Site
                    }
                }),
                match narrowing {
                    Narrowing::Constructed => Some(&mut bound),
                    Narrowing::Site | Narrowing::Written | Narrowing::Copy => None,
                },
            );
            ctx.leave_default(f.id, name);
            let raised = probe.raised(ctx);
            probe.close(ctx);
            let node = node?;
            ctx.discard(node);
            if raised != Type::Bottom {
                formal
                    .throws
                    .check_contains(&ctx.env, &raised)
                    .map_err(|_| {
                        anyhow!(
                            "this default raises {raised}, which the function type it is \
                             called through does not declare: write `throws {raised}` in it",
                            raised = raised.resolve_tvars()
                        )
                    })
                .at(expr)?;
            }
        }
    }
    Ok(())
}

/// Whose cells a hidden default's judgment may narrow.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Narrowing {
    /// A call's formals: the site's own instantiation, which a default
    /// narrows.
    Site,
    /// An abstract constructor's representation: the construction's own
    /// parameters, which a default bounds from below, so the declaration
    /// that takes the value may still widen them.
    Constructed,
    /// The type of a binding something writes (its annotation, a `<-`
    /// target, a reference's referent): one type for every reader,
    /// which a default narrows.
    Written,
    /// A declaration nothing writes (an annotation, a return type) or a
    /// generic binding's copy. A function of it that names the value's
    /// definitions is judged on a copy, which binds nothing of the
    /// declaration: a call through it judges them again. One that names
    /// none (a typedef's body writes it) is judged as it stands, since
    /// no call will.
    Copy,
}

impl Narrowing {
    /// What a default refused as the declaration stands is told, where
    /// the declaration's function holds an open cell.
    fn note(self) -> Option<&'static str> {
        match self {
            Narrowing::Site | Narrowing::Constructed => None,
            Narrowing::Written => Some(
                "a binding something writes holds one function type for every \
                 reader, so this default must fit its type as it is written: write \
                 the default's type in the binding's type",
            ),
            Narrowing::Copy => Some(
                "a function read through a typedef's function type is not known \
                 where it is called, so this default must fit the declared type as \
                 it is written: write the default's type in the declared type",
            ),
        }
    }
}

/// What a hidden-default walk carries.
struct HiddenWalk {
    narrowing: Narrowing,
    /// The pairs of shared nodes walked already, each held for the walk
    /// so an address stays its node's.
    visited: LPooled<AHashMap<(usize, usize), (Type, Type)>>,
    /// The value-side typedef applications already expanded against a
    /// declared type, keyed by the value typedef's definition key.
    visited_refs:
        LPooled<IntMap<crate::typ::TypeDefId, SmallVec<[(Type, GcSlice<Type>); 1]>>>,
    /// The copies [`Narrowing::Copy`] made of a declaration's cells, by
    /// the cell's address.
    copies: LPooled<AHashMap<usize, TVar>>,
    ends: StandingEnds,
}

/// [`judge_hidden_defaults`] wherever `declared` and `value` both give a
/// function at one place: a struct field, a tuple, variant, array, list,
/// map or reference part, what a function returns, through typedefs, and
/// in a union each member the value fits.
/// What a call's formal, a `let`'s annotation, a `<-` target, a declared
/// return type and an abstract constructor's representation hold.
pub(crate) fn check_hidden_defaults(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    declared: &Type,
    value: &Type,
    narrowing: Narrowing,
) -> Result<()> {
    if !may_hold_fn(declared, &mut LPooled::take())
        || !holds_defaulted(ctx, value, &mut LPooled::take())
    {
        return Ok(());
    }
    let walk = &mut HiddenWalk {
        narrowing,
        visited: LPooled::take(),
        visited_refs: LPooled::take(),
        copies: LPooled::take(),
        ends: StandingEnds::default(),
    };
    hidden_defaults_at(ctx, flags, scope, top_id, declared, value, walk)
}

/// Whether a reader of `formal` finds every definition `value` may be:
/// what holding `value` linked onto a function the declaration keeps.
fn names_definitions(formal: &FnType, value: &FnType) -> bool {
    value.lambda_ids.own().is_none_or(|id| formal.lambda_ids.own() == Some(id))
}

/// Whether a function may stand somewhere in `t`, through bindings; a
/// typedef may expand to one. Each shared node is asked once (`seen`).
pub(crate) fn may_hold_fn(t: &Type, seen: &mut AHashSet<usize>) -> bool {
    ensure_sufficient(|| match t {
        _ if t.shared_identity().is_some_and(|n| !seen.insert(n)) => false,
        Type::Fn(_) | Type::Ref(_) => true,
        Type::TVar(tv) => tv
            .ground_holds(Judgment::MayHoldFn, |b| (may_hold_fn(b, seen), true))
            .unwrap_or_else(|| tv.binding().is_some_and(|b| may_hold_fn(&b, seen))),
        t => {
            let mut any = false;
            t.for_each_child(&mut |c| any = any || may_hold_fn(c, seen));
            any
        }
    })
}

/// Whether a function whose definition has a labeled default stands in
/// `t` as a part or as what a function of it returns, through bindings:
/// what [`hidden_defaults_at`] can judge. Each shared node is asked once
/// (`seen`).
fn holds_defaulted(ctx: &CompileCtx, t: &Type, seen: &mut AHashSet<usize>) -> bool {
    ensure_sufficient(|| match t {
        _ if t.shared_identity().is_some_and(|n| !seen.insert(n)) => false,
        Type::Fn(ft) => {
            let defaulted = ft.lambda_ids.own().iter().any(|id| {
                ctx.lambda_defs
                    .get(id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
                    .is_some_and(|f| f.argspec.iter().any(|a| a.kind.default().is_some()))
            });
            defaulted || holds_defaulted(ctx, &ft.rtype, seen)
        }
        Type::TVar(tv) => tv.binding().is_some_and(|b| holds_defaulted(ctx, &b, seen)),
        // a typedef's body is a written type, whose functions were judged
        // where they entered it: only its parameters hold the value's own
        t => {
            let mut any = false;
            t.for_each_child(&mut |c| any = any || holds_defaulted(ctx, c, seen));
            any
        }
    })
}

/// The named types expanded on one unfolding chain, keyed by definition
/// key with the parameter lists already seen.
type Expanded = IntMap<crate::typ::TypeDefId, SmallVec<[GcSlice<Type>; 1]>>;

fn same_type_strict(a: &Type, b: &Type, ends: &mut StandingEnds) -> bool {
    a.walks_as_one_of(std::slice::from_ref(b), ends)
}

fn same_params_strict(a: &[Type], b: &[Type], ends: &mut StandingEnds) -> bool {
    a.len() == b.len()
        && a.iter().zip(b.iter()).all(|(p0, p1)| same_type_strict(p0, p1, ends))
}

fn first_expansion(
    seen: &mut Expanded,
    def: crate::typ::TypeDefId,
    params: &GcSlice<Type>,
    ends: &mut StandingEnds,
) -> bool {
    let applied = seen.entry(def).or_default();
    if applied.iter().any(|ps| same_params_strict(ps, params, ends)) {
        return false;
    }
    applied.push(params.clone());
    true
}

/// Walk `declared` and `value` in lockstep, judging hidden defaults where
/// both give a function; a type that shares a part is walked once per part
/// ([`HiddenWalk::visited`]), and a recursive value typedef once per
/// declared type ([`HiddenWalk::visited_refs`]).
#[allow(clippy::too_many_arguments)]
fn hidden_defaults_at(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    declared: &Type,
    value: &Type,
    walk: &mut HiddenWalk,
) -> Result<()> {
    let Some(v) = value.deref_cloned() else { return Ok(()) };
    if let Type::Ref(tr) = &v {
        if !holds_defaulted(ctx, &v, &mut LPooled::take()) {
            return Ok(());
        }
        let Some((def, next)) = v.lookup_ref_probe(&ctx.env) else { return Ok(()) };
        let Some(d) = declared.deref_cloned() else { return Ok(()) };
        let seen = walk.visited_refs.entry(def).or_default();
        if seen.iter().any(|(sd, sp)| {
            same_type_strict(sd, &d, &mut walk.ends)
                && same_params_strict(sp, &tr.params, &mut walk.ends)
        }) {
            return Ok(());
        }
        seen.push((d, tr.params.clone()));
        return ensure_sufficient(|| {
            hidden_defaults_at(ctx, flags, scope, top_id, declared, &next, walk)
        });
    }
    let Some(d) = opened(&ctx.env, declared, &mut LPooled::take(), &mut walk.ends) else {
        return Ok(());
    };
    if let (Some(a), Some(b)) = (d.shared_identity(), v.shared_identity()) {
        match walk.visited.entry((a, b)) {
            Entry::Occupied(_) => return Ok(()),
            Entry::Vacant(e) => e.insert((d.clone(), v.clone())),
        };
    }
    let at = |ctx: &mut CompileCtx, walk: &mut HiddenWalk, d: &Type, v: &Type| {
        hidden_defaults_at(ctx, flags, scope, top_id, d, v, walk)
    };
    ensure_sufficient(|| match (&d, &v) {
        (Type::Fn(formal), Type::Fn(fv)) => {
            let judge = |ctx: &mut CompileCtx, formal: &FnType| {
                judge_hidden_defaults(
                    ctx,
                    flags,
                    scope,
                    top_id,
                    formal,
                    fv,
                    walk.narrowing,
                )
            };
            match walk.narrowing {
                Narrowing::Copy if names_definitions(formal, fv) => {
                    judge(ctx, &formal.reset_tvars_with(&mut walk.copies))
                }
                narrowing => match narrowing.note() {
                    Some(note) if formal.has_unbound() => {
                        judge(ctx, formal).map_err(|e| Told::over(e, note))
                    }
                    Some(_) | None => judge(ctx, formal),
                },
            }?;
            at(ctx, walk, &formal.rtype, &fv.rtype)
        }
        (Type::Set(_), _) | (_, Type::Set(_)) => {
            let mut formals: LPooled<Vec<Type>> = LPooled::take();
            let mut seen: LPooled<Expanded> = LPooled::take();
            union_members(&d, &mut formals, &mut |m| {
                opened(&ctx.env, m, &mut seen, &mut walk.ends)
            });
            let mut values: LPooled<Vec<Type>> = LPooled::take();
            union_members(&v, &mut values, &mut |m| m.deref_cloned());
            values.iter().try_for_each(|v| {
                if let Type::Ref(_) = v {
                    return at(ctx, walk, &d, v);
                }
                let holders: LPooled<Vec<&Type>> =
                    formals.iter().filter(|d| d.takes_constructor_of(v)).collect();
                match &holders[..] {
                    [] => Ok(()),
                    [only] => at(ctx, walk, only, v),
                    many => {
                        many.iter().try_for_each(|d| match d.contains(&ctx.env, v)? {
                            true => at(ctx, walk, d, v),
                            false => Ok(()),
                        })
                    }
                }
            })
        }
        (Type::Struct(df), Type::Struct(vf)) => df.iter().try_for_each(|(n, dt, _)| {
            match vf.iter().find(|(m, _, _)| m == n) {
                Some((_, vt, _)) => at(ctx, walk, dt, vt),
                None => Ok(()),
            }
        }),
        (Type::Tuple(a), Type::Tuple(b))
        | (Type::Variant(_, a, _), Type::Variant(_, b, _))
            if a.len() == b.len() =>
        {
            a.iter().zip(b.iter()).try_for_each(|(d, v)| at(ctx, walk, d, v))
        }
        (Type::Array(d), Type::Array(v))
        | (Type::List(d), Type::List(v))
        | (Type::Error(d), Type::Error(v))
        | (Type::ByRef(_, d), Type::ByRef(_, v)) => at(ctx, walk, d, v),
        (Type::Map(d), Type::Map(v)) => {
            at(ctx, walk, &d.key, &v.key)?;
            at(ctx, walk, &d.value, &v.value)
        }
        _ => Ok(()),
    })
}

/// `t` through its cells and typedefs, probed: a resolution cell another
/// module's check may fill is left as it is. `None` where a cell is open,
/// a typedef does not resolve or its expansion cycles through `seen`.
fn opened(
    env: &Env,
    t: &Type,
    seen: &mut Expanded,
    ends: &mut StandingEnds,
) -> Option<Type> {
    let mut t = t.deref_cloned()?;
    while let Type::Ref(tr) = &t {
        let (def, next) = t.lookup_ref_probe(env)?;
        if !first_expansion(seen, def, &tr.params, ends) {
            return None;
        }
        t = next.deref_cloned()?;
    }
    Some(t)
}

/// The members of the union `t`, nested unions flattened, each through
/// `open`; a member `open` refuses is left out.
fn union_members(
    t: &Type,
    out: &mut LPooled<Vec<Type>>,
    open: &mut impl FnMut(&Type) -> Option<Type>,
) {
    match t {
        Type::Set(ts) => {
            for m in ts.iter() {
                if let Some(m) = open(m) {
                    union_members(&m, out, open)
                }
            }
        }
        t => out.push(t.clone()),
    }
}

fn compile_apply_args(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    spec: &Expr,
    args: &TArc<[(Option<ArcStr>, Expr)]>,
) -> Result<ArgMap> {
    let mut res = ArgMap::with_capacity_and_hasher(args.len(), Default::default());
    for ((_, expr), key) in args.iter().zip(ArgKey::of_written(args)) {
        let arg_spec = ctx.shared_spec(expr.clone());
        let node = Some(compile(ctx, flags, expr.clone(), scope, top_id)?);
        match res.entry(key) {
            ArgEntry::Occupied(e) => bailat!(spec, "duplicate argument {}", e.key()),
            ArgEntry::Vacant(e) => {
                e.insert(Arg::new(BindId::new(), node, ArgStage::Given, arg_spec));
            }
        }
    }
    Ok(res)
}

#[cfg(test)]
thread_local! {
    static WALK_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// A step of an escape walk, counted under test.
#[inline(always)]
fn walk_step() {
    #[cfg(test)]
    WALK_STEPS.with(|n| n.set(n.get() + 1));
}

/// Fit a site's arguments to its signature: a placeholder for each
/// defaulted label it omits; a missing or unknown label, or a wrong
/// positional count, is refused.
fn fill_omitted(args: &mut ArgMap, ftype: &FnType) -> Result<()> {
    for arg in ftype.args.iter() {
        if let FnArgKind::Labeled { name, default } = &arg.kind {
            match args.entry(ArgKey::Named(name.clone())) {
                ArgEntry::Occupied(_) => (),
                ArgEntry::Vacant(e) if default.is_some() => {
                    let nop = Nop::new(arg.typ.clone());
                    e.insert(Arg::new(
                        BindId::new(),
                        Some(nop),
                        ArgStage::Placeholder,
                        NOP.clone(),
                    ));
                }
                ArgEntry::Vacant(_) => {
                    bail!("missing required argument {name}: the function is {ftype}")
                }
            }
        }
    }
    for key in args.keys() {
        if let ArgKey::Named(name) = key
            && !ftype.args.iter().any(|a| a.label() == Some(name))
        {
            bail!("unknown labeled argument {name}: the function is {ftype}")
        }
    }
    let required = ftype.args.iter().filter(|a| a.is_positional()).count();
    let provided = args.keys().filter(|k| matches!(k, ArgKey::Positional(_))).count();
    if provided < required {
        bail!(
            "missing required argument: expected {required} positional, received \
             {provided}: the function is {ftype}"
        )
    }
    if provided > required && ftype.vargs.is_none() {
        bail!(
            "too many positional arguments, expected {required}, received {provided}: \
             the function is {ftype}"
        )
    }
    Ok(())
}

/// `f`'s signature as a call through `site` instantiates it to pass the
/// parameter `name`: a fresh instance whose other parameters take the
/// arguments of a copy of the site's, and whose result and throws fit
/// the copy's, so a variable the site fixes through another parameter,
/// its result or its throws fixes `name`'s.
fn callee_instance(
    ctx: &CompileCtx,
    f: &LambdaDef,
    name: &ArcStr,
    site: Option<&FnType>,
    gates: &mut LPooled<Vec<RigidGate>>,
) -> FnType {
    let inst = f.typ.instantiate(current_level());
    if let Some(site) = site {
        // each argument the site passes fits the callee's parameter for it;
        // a site's own quantifiers stand for any type, so they are held
        // rigid while `gates` lives
        let site = site.replace_tvars(&Default::default());
        site.each_quantifier(|_, tv| gates.push(tv.open_rigid()));
        let keys =
            |args: &[FnArgType]| ArgKey::of_formals(args).collect::<SmallVec<[_; 4]>>();
        let (site_keys, inst_keys) = (keys(&site.args), keys(&inst.args));
        for (sa, k) in site.args.iter().zip(site_keys.iter()) {
            if sa.label() == Some(name) {
                continue;
            }
            if let Some(i) = inst_keys.iter().position(|ik| ik == k) {
                let _ = inst.args[i].typ.contains(&ctx.env, &sa.typ);
            }
        }
        let _ = site.rtype.contains(&ctx.env, &inst.rtype);
        let _ = site.throws.contains(&ctx.env, &inst.throws);
    }
    inst
}

/// A walk of the cells under a type, following bindings and an open
/// cell's lower bounds and constraints (what it will bind to holds the
/// one and is held by the other), each cell and shared node once.
#[derive(Default)]
struct Reach {
    seen: LPooled<AHashSet<usize>>,
}

impl Reach {
    /// Walk `t`, handing `f` each cell until it answers stop, entering no
    /// function type `cut` refuses; whether `f` stopped it.
    fn go(
        &mut self,
        t: &Type,
        cut: &mut impl FnMut(&Type) -> bool,
        f: &mut impl FnMut(&TVar) -> bool,
    ) -> bool {
        walk_step();
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !self.seen.insert(tv.cell_addr()) {
                    return false;
                }
                if f(tv) {
                    return true;
                }
                match tv.binding() {
                    Some(b) => self.go(&b, cut, f),
                    None => {
                        let (lower, cons) = (tv.cell_lower(), tv.cell_above());
                        lower.iter().chain(cons.iter()).any(|t| self.go(t, cut, f))
                    }
                }
            }
            t if t.shared_identity().is_some_and(|n| !self.seen.insert(n)) => false,
            Type::Fn(_) if cut(t) => false,
            t => {
                let mut stop = false;
                t.for_each_child(&mut |c| stop = stop || self.go(c, cut, f));
                stop
            }
        })
    }
}

/// A node [`Free`] met: on the walk's path at a depth, or answered.
enum Met {
    OnPath(usize),
    Answered(Option<Ans>),
}

/// The asked cells free under a node: one, by its number, or two or more,
/// a set of [`Free::sets`] by its id.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Ans {
    One(u32),
    Many(u32),
}

/// The cells [`Free`] is asked of, by address, each with its number.
type Asked = LPooled<AHashMap<usize, u32>>;

/// Runs interned by content: equal runs share one id.
struct Interned<T> {
    data: LPooled<Vec<T>>,
    spans: LPooled<Vec<(u32, u32)>>,
    by_hash: LPooled<IntMap<u64, SmallVec<[u32; 1]>>>,
}

const RUN_HASH: ahash::RandomState = ahash::RandomState::with_seeds(1, 2, 3, 4);

impl<T: Copy + Eq + std::hash::Hash> Interned<T> {
    fn new() -> Self {
        Self { data: LPooled::take(), spans: LPooled::take(), by_hash: LPooled::take() }
    }

    fn get(&self, id: u32) -> &[T] {
        let (s, e) = self.spans[id as usize];
        &self.data[s as usize..e as usize]
    }

    /// The id of the run `data` holds from `at`, and whether it is new; a
    /// run equal to an earlier one is taken off `data`.
    fn seal(&mut self, at: usize) -> (u32, bool) {
        let Self { data, spans, by_hash } = self;
        for _ in at..data.len() {
            walk_step();
        }
        let ids = by_hash.entry(RUN_HASH.hash_one(&data[at..])).or_default();
        for id in ids.iter() {
            let (s, e) = spans[*id as usize];
            for _ in s..e {
                walk_step();
            }
            if data[s as usize..e as usize] == data[at..] {
                data.truncate(at);
                return (*id, false);
            }
        }
        let id = spans.len() as u32;
        spans.push((at as u32, data.len() as u32));
        ids.push(id);
        (id, true)
    }
}

/// The asked cells, each by its number, free under a type walked as
/// [`Reach`] walks it: under a cell, itself if asked and those under what
/// it reaches; under a function type, its children's less the cells it
/// quantifies. A node is answered once, except one on a cycle back to a
/// node still on the walk's path: its answer misses what the cycle reaches
/// there, so it is answered again where it is met again. Answers are
/// interned, so a node whose children answer alike shares their answer,
/// and a join of the same answers is made once.
struct Free<'a> {
    asked: &'a AHashMap<usize, u32>,
    nodes: LPooled<AHashMap<usize, Met>>,
    /// The answers of two or more cells: their numbers, sorted.
    sets: Interned<u32>,
    /// Every join of answers made by a node that binds no asked cell: the
    /// answers, sorted; `joined` holds what each one answered.
    joins: Interned<Ans>,
    joined: LPooled<Vec<Option<Ans>>>,
    /// The answers of the children of the nodes in progress, each node's
    /// the tail it pushed.
    stack: LPooled<Vec<Ans>>,
    depth: usize,
}

impl<'a> Free<'a> {
    fn new(asked: &'a AHashMap<usize, u32>) -> Self {
        Self {
            asked,
            nodes: LPooled::take(),
            sets: Interned::new(),
            joins: Interned::new(),
            joined: LPooled::take(),
            stack: LPooled::take(),
            depth: 0,
        }
    }

    /// The asked cells free under `t`, in order; `met` is handed each asked
    /// cell, with its number, as the walk meets it. A walk of another type
    /// takes what this one answered.
    fn free(&mut self, t: &Type, met: &mut impl FnMut(u32, &TVar)) -> LPooled<Vec<u32>> {
        let mut free: LPooled<Vec<u32>> = LPooled::take();
        match self.go(t, met).1 {
            None => (),
            Some(Ans::One(i)) => free.push(i),
            Some(Ans::Many(k)) => free.extend_from_slice(self.sets.get(k)),
        }
        free
    }

    /// What is free under `t`, none for nothing; the shallowest depth on the
    /// path a cycle from `t` returned to, `usize::MAX` for none.
    fn go(&mut self, t: &Type, met: &mut impl FnMut(u32, &TVar)) -> (usize, Option<Ans>) {
        walk_step();
        ensure_sufficient(|| {
            let key = t.shared_identity();
            if let Some(k) = key {
                match self.nodes.get(&k) {
                    Some(Met::Answered(a)) => return (usize::MAX, *a),
                    Some(Met::OnPath(d)) => return (*d, None),
                    None => {
                        self.nodes.insert(k, Met::OnPath(self.depth));
                    }
                }
            }
            let (depth, start) = (self.depth, self.stack.len());
            self.depth += 1;
            let mut back = usize::MAX;
            let mut own: SmallVec<[u32; 2]> = SmallVec::new();
            let mut child = |walk: &mut Self, (b, ans): (usize, Option<Ans>)| {
                back = back.min(b);
                if let Some(a) = ans
                    && walk.stack[start..].last() != Some(&a)
                {
                    walk_step();
                    walk.stack.push(a)
                }
            };
            match t {
                Type::TVar(tv) => {
                    if let Some(i) = self.number(tv) {
                        met(i, tv);
                        child(self, (usize::MAX, Some(Ans::One(i))))
                    }
                    match tv.binding() {
                        Some(b) => {
                            let r = self.go(&b, met);
                            child(self, r)
                        }
                        None => {
                            let (lower, cons) = (tv.cell_lower(), tv.cell_above());
                            for t in lower.iter().chain(cons.iter()) {
                                let r = self.go(t, met);
                                child(self, r)
                            }
                        }
                    }
                }
                t => {
                    t.for_each_child(&mut |c| {
                        let r = self.go(c, met);
                        child(self, r)
                    });
                    if let Type::Fn(ft) = t {
                        ft.each_quantifier(|_, q| own.extend(self.number(q)));
                        own.sort_unstable()
                    }
                }
            }
            self.depth -= 1;
            let held = match self.stack.len() - start {
                0 => None,
                1 if own.is_empty() => self.stack.pop(),
                _ => self.join(start, &own),
            };
            if let Some(k) = key {
                match back >= depth {
                    true => {
                        self.nodes.insert(k, Met::Answered(held));
                        back = usize::MAX;
                    }
                    false => {
                        self.nodes.remove(&k);
                    }
                }
            }
            (back, held)
        })
    }

    /// `tv`'s number, if it is asked.
    fn number(&self, tv: &TVar) -> Option<u32> {
        walk_step();
        self.asked.get(&tv.cell_addr()).copied()
    }

    /// The answer of a node whose children answered `stack[start..]`,
    /// taken off the stack, less the cells it binds, `bound`, sorted.
    fn join(&mut self, start: usize, bound: &[u32]) -> Option<Ans> {
        let parts = &mut self.stack[start..];
        let mut n = parts.len();
        if n > 1 {
            for _ in 0..n {
                walk_step();
            }
            parts.sort_unstable();
            n = 1;
            for at in 1..parts.len() {
                if parts[n - 1] != parts[at] {
                    parts[n] = parts[at];
                    n += 1
                }
            }
        }
        let parts = &parts[..n];
        let r = match (parts, bound) {
            ([], _) => None,
            ([a], []) => Some(*a),
            (parts, []) => {
                let at = self.joins.data.len();
                self.joins.data.extend_from_slice(parts);
                match self.joins.seal(at) {
                    (k, false) => self.joined[k as usize],
                    (_, true) => {
                        let r = union(&mut self.sets, parts, &[]);
                        self.joined.push(r);
                        r
                    }
                }
            }
            (parts, bound) => union(&mut self.sets, parts, bound),
        };
        self.stack.truncate(start);
        r
    }
}

/// The union of the answers `parts` less the cells in `bound`, both
/// sorted; none for nothing.
fn union(sets: &mut Interned<u32>, parts: &[Ans], bound: &[u32]) -> Option<Ans> {
    let at = sets.data.len();
    for p in parts {
        match *p {
            Ans::One(i) => {
                walk_step();
                sets.data.push(i)
            }
            Ans::Many(k) => {
                let (s, e) = sets.spans[k as usize];
                for _ in s..e {
                    walk_step();
                }
                sets.data.extend_from_within(s as usize..e as usize)
            }
        }
    }
    if parts.len() > 1 {
        sets.data[at..].sort_unstable()
    }
    let (mut kept, mut b) = (at, 0);
    for i in at..sets.data.len() {
        let c = sets.data[i];
        while bound.get(b).is_some_and(|q| *q < c) {
            walk_step();
            b += 1
        }
        walk_step();
        if (kept == at || sets.data[kept - 1] != c) && bound.get(b) != Some(&c) {
            sets.data[kept] = c;
            kept += 1
        }
    }
    sets.data.truncate(kept);
    match kept - at {
        0 => None,
        1 => sets.data.pop().map(Ans::One),
        _ => Some(Ans::Many(sets.seal(at).0)),
    }
}

/// The first of the `quantified` cells (name, cell address) that a
/// variable of `value`'s environment reaches, with that variable: a
/// cell at the top level or another definition's, never one the
/// lambdas `value` holds own nor a quantifier under a function type in
/// `value` that binds it. Such a value is not general in that cell.
pub(crate) fn carried_out(
    quantified: &[(ArcStr, usize)],
    value: &Type,
) -> Option<(ArcStr, TVar)> {
    let own: SmallVec<[LambdaId; 2]> = match value.deref_cloned() {
        Some(Type::Fn(ref aft)) => aft.lambda_ids.own().into_iter().collect(),
        _ => SmallVec::new(),
    };
    let is_foreign = |tv: &TVar| match tv.level() {
        Level::Top => true,
        Level::Def { owner, .. } => !own.contains(&owner),
        Level::Generic | Level::Written => false,
    };
    // a foreign cell some function type in `value` quantifies is asked of
    // [`Free`]; any other is free
    let mut foreign: SmallVec<[TVar; 4]> = SmallVec::new();
    let mut index: Asked = LPooled::take();
    let mut note = |fnt: &Type| {
        if let Type::Fn(ft) = fnt {
            ft.each_quantifier(|_, tv| {
                if is_foreign(tv) {
                    let next = index.len() as u32;
                    index.entry(tv.cell_addr()).or_insert(next);
                }
            })
        }
        false
    };
    Reach::default().go(value, &mut note, &mut |tv| {
        if is_foreign(tv) {
            foreign.push(tv.clone())
        }
        false
    });
    if !index.is_empty() {
        let free = Free::new(&index).free(value, &mut |_, _| ());
        foreign.retain(|tv| {
            index.get(&tv.cell_addr()).is_none_or(|i| free.binary_search(i).is_ok())
        });
    }
    // what an earlier variable's walk met reaches none of the cells
    let mut reach = Reach::default();
    foreign.into_iter().find_map(|tv| {
        let mut reached = None;
        reach.go(&Type::TVar(tv.clone()), &mut |_| false, &mut |c| {
            reached = quantified.iter().find(|(_, a)| *a == c.cell_addr());
            reached.is_some()
        });
        reached.map(|(q, _)| (q.clone(), tv))
    })
}

/// The bindings `n` reads whose types are undecided `at` the place that
/// needs them, to annotate.
fn undecided_binds(ctx: &CompileCtx, n: &Node, at: &str) -> Option<CompactString> {
    let mut refs = Refs::without_callees();
    n.refs(&mut refs);
    let mut binds: SmallVec<[_; 2]> = SmallVec::new();
    refs.with_external_refs(|id| {
        if let Some(b) = ctx.env.by_id.get(&id)
            && !crate::is_lowered(&b.name)
            && !b.typ.with_deref(|t| matches!(t, Some(Type::Fn(_))))
            && b.typ.has_free()
        {
            binds.push(b)
        }
    });
    binds.sort_by_key(|b| b.id);
    match &*binds {
        [] => None,
        [b] => Some(format_compact!(
            "`{}` is undecided {at}; annotate `{}` ({})",
            b.name,
            b.name,
            BoundAt(b, None)
        )),
        binds => {
            let mut names = CompactString::new("");
            for (i, b) in binds.iter().enumerate() {
                let sep = if i == 0 { "" } else { ", " };
                write!(names, "{sep}`{}` ({})", b.name, BoundAt(b, None)).unwrap();
            }
            write!(names, " are undecided {at}; annotate them").unwrap();
            Some(names)
        }
    }
}

/// A `Ref` to `arg`'s id, typed and placed by its node, else by `typ`.
fn arg_ref(ctx: &mut CompileCtx, top_id: ExprId, arg: &Arg, typ: &Type) -> Node {
    let (typ, spec) = match &arg.node {
        Some(n) => (n.typ().clone(), arg.spec.clone()),
        None => (typ.clone(), NOP.clone()),
    };
    Ref::new(ctx, arg.id, typ, top_id, spec)
}

/// What a [`CallSite`] knows about its callee.
#[derive(Debug)]
pub(crate) enum Callee {
    /// No callee bound yet. `fnode` is re-evaluated every cycle; the
    /// first cycle it yields a `LambdaDef`, `update()` binds.
    DynamicUnbound,
    /// Bound to a callee that may change cycle-to-cycle; `def` is kept
    /// for the per-cycle identity check against `fnode.update()`.
    DynamicBound { def: Value, apply: Box<dyn Apply> },
    /// `def`'s instance, built before the first dispatch
    /// ([`CallSite::prebind`]); the first dispatch runs its compiled
    /// defaults ([`CallSite::prime_bound`]) and binds it.
    Prebound { def: Value, apply: Box<dyn Apply> },
    /// Binding `def` failed: the call is bottom until `fnode` yields
    /// another definition.
    Failed(Value),
    /// Pre-bound at compile time by [`CallSite::try_static_resolve`]; the
    /// per-cycle identity check is skipped (`fnode.update()` still runs
    /// for effects). `first_update` marks the next update as the
    /// instance's first dispatch: it keeps every quiet production for the
    /// bind to stand (`QuietAtRoot::Stand`) and enters the body
    /// (`ExecCtx::enter_body`), a birth only inside an enclosing birth or
    /// for a seq step's due call (`step_due`).
    Static { apply: Box<dyn Apply>, first_update: bool },
    /// A statically bound instance the image holds in its heap, decoded
    /// by the first dispatch; `refs` is the body's summary until then,
    /// whose reads the site holds registered while it is imaged.
    Imaged {
        instance: LambdaInstanceId,
        first_update: bool,
        refs: ImagedRefs,
        /// The reader its reads stand for, and whether they are
        /// registered: not while the instance around it decodes at its
        /// own first dispatch, which dispatches this site too unless it
        /// leaves it unreached (`CallSite::hold_imaged`).
        reader: crate::prune::Reader,
        held: bool,
    },
}

/// Watches the dynamic module load a bound callee belongs to so the
/// site wakes and tears down when that load retires.
#[derive(Debug)]
struct LoadWatch {
    load: TArc<LoadToken>,
    reader: crate::prune::Reader,
}

/// The reads of an imaged instance's whole tree, flattened from the
/// image's table when first asked.
#[derive(Debug)]
pub(crate) struct ImagedRefs {
    table: TArc<InstanceRefsTable>,
    flat: OnceLock<RefsSummary>,
}

impl ImagedRefs {
    fn flat(&self, instance: LambdaInstanceId) -> &RefsSummary {
        self.flat.get_or_init(|| {
            let mut refed: LPooled<IntSet<BindId>> = LPooled::take();
            let mut bound: LPooled<IntSet<BindId>> = LPooled::take();
            self.reach(instance, &mut |r| {
                refed.extend(r.own.refed.iter().copied());
                bound.extend(r.own.bound.iter().copied());
            });
            RefsSummary::of_sets(&refed, &bound)
        })
    }

    /// Each instance of `instance`'s tree, once.
    fn reach(&self, instance: LambdaInstanceId, f: &mut dyn FnMut(&InstanceRefs)) {
        let mut seen: LPooled<IntSet<LambdaInstanceId>> = LPooled::take();
        let mut stack: LPooled<Vec<LambdaInstanceId>> = LPooled::take();
        stack.push(instance);
        while let Some(i) = stack.pop() {
            if !seen.insert(i) {
                continue;
            }
            let Some(r) = self.table.get(&i) else { continue };
            f(r);
            stack.extend(r.callees.iter().copied());
        }
    }
}

/// What a heap instance's own nodes read and bind statically, and its
/// callees by instance.
#[derive(Debug, Clone, netidx_derive::Pack)]
pub(crate) struct InstanceRefs {
    own: RefsSummary,
    callees: Vec<LambdaInstanceId>,
    holds: Vec<(BindId, TArc<Expr>)>,
}

pub(crate) type InstanceRefsTable = AHashMap<LambdaInstanceId, InstanceRefs>;

/// An imaged site's reads for registration, each sorted.
#[derive(Debug, Clone, netidx_derive::Pack)]
pub(crate) struct RefsSummary {
    refed: Vec<BindId>,
    bound: Vec<BindId>,
}

/// The definition and instance a site resolved to at compile time, and
/// the instance's resolved type. A self-call site (resolved while its
/// definition's instance with the same identity was elaborating) names
/// that enclosing instance and stays dynamically bound: at runtime it
/// binds an instance per activation.
#[derive(Debug, Clone, netidx_derive::Pack)]
pub(crate) struct StaticCallTarget {
    pub definition: LambdaId,
    pub instance: LambdaInstanceId,
    pub ftype: Gc<FnType>,
}

impl Callee {
    fn to_static(apply: Box<dyn Apply>, first_update: bool) -> Self {
        Callee::Static { apply, first_update }
    }

    fn apply(&self) -> Option<&dyn Apply> {
        match self {
            Callee::DynamicUnbound | Callee::Failed(_) | Callee::Imaged { .. } => None,
            Callee::DynamicBound { apply, .. }
            | Callee::Prebound { apply, .. }
            | Callee::Static { apply, .. } => Some(&**apply),
        }
    }

    /// Whether the callee is a builtin whose result its arguments alone
    /// decide ([`crate::Effect::Stateless`]).
    fn stateless(&self, ctx: &ExecCtx<'_>) -> bool {
        match self.apply().map(|f| f.view()) {
            Some(ApplyView::BuiltIn(name)) => {
                matches!(ctx.builtin_effect(name), crate::Effect::Stateless(_))
            }
            _ => false,
        }
    }

    pub(crate) fn apply_mut(&mut self) -> Option<&mut (dyn Apply + 'static)> {
        match self {
            Callee::DynamicUnbound | Callee::Failed(_) | Callee::Imaged { .. } => None,
            Callee::DynamicBound { apply, .. }
            | Callee::Prebound { apply, .. }
            | Callee::Static { apply, .. } => Some(&mut **apply),
        }
    }

    /// Reset to `DynamicUnbound`, returning the bound apply for deletion;
    /// an imaged instance has nothing to delete and stays imaged.
    fn take_apply(&mut self) -> Option<Box<dyn Apply>> {
        if matches!(self, Callee::Imaged { .. }) {
            return None;
        }
        match mem::replace(self, Callee::DynamicUnbound) {
            Callee::DynamicUnbound | Callee::Failed(_) | Callee::Imaged { .. } => None,
            Callee::DynamicBound { apply, .. }
            | Callee::Prebound { apply, .. }
            | Callee::Static { apply, .. } => Some(apply),
        }
    }
}

#[derive(Debug)]
pub struct CallSite {
    pub(super) slept: WakeBit,
    pub(super) spec: TArc<Expr>,
    pub(super) ftype: Option<Gc<FnType>>,
    pub(super) rtype: Type,
    pub(crate) fnode: Node,
    pub(crate) args: ArgMap,
    pub(super) arg_refs: Vec<Node>,
    pub(crate) callee: Callee,
    pub(crate) static_target: Option<StaticCallTarget>,
    pub(crate) recursive_edge: AtomicBool,
    pub(super) flags: BitFlags<CFlag>,
    pub(super) scope: Scope,
    pub(super) top_id: ExprId,
    pub(super) resident: TagValue,
    /// A collection slot's share of its prototype's kernels, taken by
    /// the instance it binds.
    pub(crate) share: Option<SlotShare>,
    /// The bound callee's function went bottom and its instance sleeps.
    absent: Option<Box<Absent>>,
    /// A seq step issued this call and has not yet received an answer: a
    /// fresh bind (whether the function was bottom at issue or replaced while
    /// pending) receives the step's birth and fresh frame.
    step_due: bool,
    kind: SiteKind,
    /// The imaged instance decoded at this update's dispatch: the sites
    /// its first update leaves imaged are held after it.
    decoded: bool,
    pub(crate) fork: ForkSite,
    /// The bindings this call bound statically, its function's and its
    /// fn-typed arguments', and, for an imaged callee, its whole tree's.
    static_holds: SmallVec<[StaticHold; 1]>,
    /// Fn-typed argument bindings held by the current dynamic bind, released
    /// when the bind is cleared or replaced.
    bind_holds: SmallVec<[StaticHold; 1]>,
    /// The dynamic module loads the bound callee depends on and the
    /// readers registered on their retirement variables, if any.
    load_watch: Option<Box<SmallVec<[LoadWatch; 1]>>>,
    /// What the view this site was checked in names of the kept impls:
    /// the instance a run-time bind builds dispatches to them as a static
    /// call's does.
    kept: Option<Box<KeptView>>,
    /// Under a check by bounds, the copy of a generic binding's scheme
    /// the site's function, a read of it, took: the check fixes it, and
    /// the static instance is built at it.
    copies: Option<TArc<AHashMap<usize, TVar>>>,
    /// Cached sorted external (`refed - bound`) refs of a bound lambda
    /// callee, populated lazily during `wake` ref walks and cleared when
    /// the callee binds, sleeps in a deselected arm, or learns new refs.
    callee_refs: OnceLock<Box<[BindId]>>,
}

/// What a call site is beside a call.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum SiteKind {
    #[default]
    Call,
    /// A `fresh` block's call (`design/fresh_blocks.md`): it holds no
    /// instance until its argument first fires, and builds a new one,
    /// born, at each fire.
    Fresh,
    /// The `core::once(e)` a seq's `await(e)` is (`design/seq_blocks.md`):
    /// its machine owes it no fire of `e` from before the run it is in.
    Await,
}

impl SiteKind {
    fn image(self) -> u8 {
        match self {
            SiteKind::Call => 0,
            SiteKind::Fresh => 1,
            SiteKind::Await => 2,
        }
    }

    fn of_image(tag: u8) -> Result<Self, PackError> {
        match tag {
            0 => Ok(SiteKind::Call),
            1 => Ok(SiteKind::Fresh),
            2 => Ok(SiteKind::Await),
            _ => Err(PackError::UnknownTag),
        }
    }
}

/// The registered builtin a site calls by name: its function is a
/// binding the index resolves to a builtin's definition, or one bound to
/// the builtin directly.
pub(crate) fn static_builtin<'a>(
    ctx: &'a CompileCtx,
    cs: &CallSite,
) -> Option<&'a ArcStr> {
    let NodeView::Ref(r) = cs.fnode().view() else { return None };
    if ctx.rebinds(r.id) {
        return None;
    }
    if let Some(d) = ctx
        .bind_to_lambda
        .get(&r.id)
        .and_then(|v| v.downcast_ref::<super::lambda::LambdaDef>())
    {
        return d.builtin_name();
    }
    ctx.builtin_binding(r.id).map(|i| &i.name)
}

impl CallSite {
    /// An unbound site over compiled parts; `ftype` is `None` until
    /// `typecheck0` instantiates it.
    pub(crate) fn unbound(
        spec: TArc<Expr>,
        ftype: Option<FnType>,
        rtype: Type,
        fnode: Node,
        args: ArgMap,
        scope: Scope,
        flags: BitFlags<CFlag>,
        top_id: ExprId,
    ) -> Self {
        Self {
            slept: WakeBit::default(),
            spec,
            ftype: ftype.map(Gc::new),
            rtype,
            fnode,
            args,
            arg_refs: Vec::new(),
            callee: Callee::DynamicUnbound,
            static_target: None,
            recursive_edge: AtomicBool::new(false),
            flags,
            scope,
            top_id,
            resident: TagValue::phantom(),
            share: None,
            absent: None,
            step_due: false,
            kind: SiteKind::Call,
            load_watch: None,
            kept: None,
            copies: None,
            decoded: false,
            fork: ForkSite::default(),
            static_holds: SmallVec::new(),
            bind_holds: SmallVec::new(),
            callee_refs: OnceLock::new(),
        }
    }

    fn set_callee(&mut self, callee: Callee) {
        self.callee = callee;
        self.callee_refs.take();
    }

    /// Whether this is a `fresh` block's call.
    pub(crate) fn is_fresh(&self) -> bool {
        self.kind == SiteKind::Fresh
    }

    /// Whether this is a seq's `await`.
    pub(crate) fn is_await(&self) -> bool {
        self.kind == SiteKind::Await
    }

    /// Whether any dynamic module load the bound callee depends on has retired.
    pub(crate) fn is_retired(&self) -> bool {
        self.load_watch.as_ref().is_some_and(|ws| ws.iter().any(|w| w.load.is_retired()))
    }

    fn note_kept_view(&mut self, ctx: &CompileCtx) {
        if self.kept.is_none() {
            self.kept = ctx.env.kept_view().map(Box::new)
        }
    }

    /// Hold `id`, a binding this call binds statically.
    pub(super) fn hold_static(&mut self, ctx: &CompileCtx, id: BindId) {
        if !self.static_holds.iter().any(|h| h.id == id) {
            self.static_holds.push(ctx.hold_static(id, &self.spec))
        }
    }

    /// Hold `id`, a fn-typed argument binding held by the active dynamic bind.
    fn hold_bind(&mut self, ctx: &CompileCtx, id: BindId) {
        if !self.bind_holds.iter().any(|h| h.id == id) {
            self.bind_holds.push(ctx.hold_static(id, &self.spec))
        }
    }

    /// The function type at this call site with the site's tvars unified
    /// in. `None` before typecheck, or if this site errored first.
    pub fn ftype(&self) -> Option<&FnType> {
        self.ftype.as_deref()
    }

    /// The detached, resolved function type owned by a statically-bound
    /// callee instance.
    pub fn resolved_ftype(&self) -> Option<&FnType> {
        self.static_target.as_ref().map(|target| &*target.ftype)
    }

    pub(crate) fn static_target(&self) -> Option<&StaticCallTarget> {
        self.static_target.as_ref()
    }

    /// Whether this is a self-call: its target is an instance that was
    /// still checking where the call resolved, which it shares, holding
    /// none of its own.
    pub(crate) fn shares_instance(&self) -> bool {
        self.static_target.is_some() && matches!(self.callee, Callee::DynamicUnbound)
    }

    /// Where this call runs a collection whose callback is the bare name
    /// of a recursion still checking here (`array::map(xs, t)` in `t`):
    /// the collection's prototype call, a self-call of that recursion,
    /// and the binding this call names it by.
    pub(crate) fn recursion_callback(&self) -> Option<(&CallSite, BindId)> {
        let Some(ApplyView::Lambda(g)) = self.resolved_apply() else { return None };
        let (call, name) = self.loop_callback(g)?;
        call.shares_instance().then_some((call, name))
    }

    /// Where this call shares `g`, a collection's instance whose
    /// callback is the recursion this call names bare (`array::map(xs,
    /// k)` in `k`, run by `array::map(ys, k)`): `g`'s prototype call,
    /// which holds the recursion's instance, and the binding this call
    /// names it by.
    pub(crate) fn shared_loop_callback<'a>(
        &'a self,
        g: &'a GXLambda,
    ) -> Option<(&'a CallSite, BindId)> {
        let target = self.static_target.as_ref()?;
        if !self.shares_instance() || target.instance != g.instance_id() {
            return None;
        }
        let (call, name) = self.loop_callback(g)?;
        matches!(call.resolved_apply(), Some(ApplyView::Lambda(_)))
            .then_some((call, name))
    }

    /// The prototype call of the loop of `g`, a collection-bodied
    /// instance, and the binding this call passes for the formal that
    /// call makes its call through.
    fn loop_callback<'a>(&'a self, g: &'a GXLambda) -> Option<(&'a CallSite, BindId)> {
        let prototype = match g.body().view() {
            NodeView::MapQ(m) => &m.prototype,
            NodeView::FoldQ(f) => &f.prototype,
            _ => return None,
        };
        let NodeView::CallSite(call) = prototype.view() else { return None };
        let NodeView::Ref(formal) = call.fnode().view() else { return None };
        let key =
            ArgKey::of_formals(&g.typ().args).zip(g.args()).find_map(|(key, pat)| {
                (pat.single_bind_id() == Some(formal.id)).then_some(key)
            })?;
        match self.arg(&key)?.view() {
            NodeView::Ref(r) => Some((call, r.id)),
            _ => None,
        }
    }

    /// Whether this site's callee was bound at compile time and no rebind
    /// replaces it.
    pub(crate) fn bound_statically(&self) -> bool {
        matches!(self.callee, Callee::Static { .. })
    }

    pub(crate) fn is_recursive_edge(&self) -> bool {
        self.recursive_edge.load(Relaxed)
    }

    pub(crate) fn set_recursive_edge(&self, recursive: bool) {
        self.recursive_edge.store(recursive, Relaxed)
    }

    /// Source-order argument list. Pair with `args()` to recover the
    /// runtime sub-Node per arg.
    pub fn spec_args(&self) -> &TArc<[(Option<ArcStr>, Expr)]> {
        match &self.spec.kind {
            ExprKind::Apply(a) => &a.args,
            _ => unreachable!("CallSite spec must be ExprKind::Apply"),
        }
    }

    /// Look up a positional argument's compiled sub-Node.
    pub fn arg_positional(&self, idx: usize) -> Option<&Node> {
        self.arg(&ArgKey::Positional(idx))
    }

    /// Every argument the call wrote, compiled.
    pub(crate) fn arg_nodes(&self) -> impl Iterator<Item = &Node> {
        self.args.values().filter_map(|a| a.node.as_ref())
    }

    /// The order the node-walk updates `nodes`, some of this call's
    /// argument nodes in another order: their indices by each one's place
    /// among the arguments, the written ones then the defaults a bind
    /// added; a node that is no argument goes last. It is the order their
    /// raises reach a handler.
    pub(crate) fn update_order(&self, nodes: &[Option<&Node>]) -> SmallVec<[usize; 12]> {
        let rank = |n: Option<&Node>| {
            n.and_then(|n| self.arg_nodes().position(|a| std::ptr::eq(a, n)))
                .unwrap_or(usize::MAX)
        };
        let mut order: SmallVec<[usize; 12]> = (0..nodes.len()).collect();
        order.sort_by_key(|i| rank(nodes[*i]));
        order
    }

    /// Look up a labeled argument's compiled sub-Node.
    pub fn arg_named(&self, name: &ArcStr) -> Option<&Node> {
        self.arg(&ArgKey::Named(name.clone()))
    }

    fn arg(&self, key: &ArgKey) -> Option<&Node> {
        self.args.get(key).and_then(|a| a.node.as_ref())
    }

    /// The function expression's compiled Node.
    pub fn fnode(&self) -> &Node {
        &self.fnode
    }

    /// View the [`Apply`] this CallSite is bound to; `None` until a
    /// runtime bind or `try_static_resolve` has populated `self.callee`.
    pub fn resolved_apply(&self) -> Option<ApplyView<'_>> {
        self.callee.apply().map(|a| a.view())
    }

    /// The call `spec` compiled: its function and arguments, unbound.
    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: TArc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &TArc<[(Option<ArcStr>, Expr)]>,
        f: &TArc<Expr>,
    ) -> Result<Node> {
        let mut f = f;
        while let ExprKind::ExplicitParens(inner) = &f.kind {
            f = inner;
        }
        reject_dead_variadic_call(ctx, scope, f, args).at(&spec)?;
        // a call's function is compiled as written: a trait method named
        // here is the dispatcher itself, never its eta-expansion
        let mut fnode = match &f.kind {
            ExprKind::Ref { name } => Ref::compile(ctx, f.clone(), scope, top_id, name)?,
            _ => compile(ctx, flags, (**f).clone(), scope, top_id)?,
        };
        // a call by name reads its callee's scheme, which the call copies
        super::bind::name_value(&mut fnode, false);
        let args = compile_apply_args(ctx, flags, scope, top_id, &spec, args)?;
        let rtype = ctx.instance_node_type(spec.id).unwrap_or_else(Type::empty_tvar);
        let site =
            Self::unbound(spec, None, rtype, fnode, args, scope.clone(), flags, top_id);
        Ok(Node::new(CallNode::Call(site)))
    }

    /// The call a lowering marks: a `fresh` block's `(|event| body)(event)`,
    /// an `await`'s `core::once(e)`.
    pub(crate) fn compile_marked(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        top_id: ExprId,
        call: &TArc<Expr>,
        kind: SiteKind,
    ) -> Result<Node> {
        let ExprKind::Apply(ApplyExpr { args, function }) = &call.kind else {
            bail!("BUG: a marked call is no call")
        };
        let mut node =
            Self::compile(ctx, flags, call.clone(), scope, top_id, args, function)?;
        match node.downcast_mut::<CallNode>().and_then(CallNode::call_mut) {
            Some(site) => site.kind = kind,
            None => bail!("BUG: a marked call is no call site"),
        }
        Ok(node)
    }

    fn clear_prepared_bind(&mut self, ctx: &mut CompileCtx) {
        if let Some(watches) = self.load_watch.take() {
            for watch in watches.into_iter() {
                ctx.discard_reader(watch.load.reload_var(), watch.reader);
            }
        }
        self.callee_refs.take();
        self.bind_holds.clear();
        if let Some(apply) = self.callee.take_apply() {
            ctx.discard_apply(apply);
        }
        // the arguments change: whether they may fork is decided again
        self.fork = ForkSite::default();
        for n in self.arg_refs.drain(..) {
            ctx.discard(n);
        }
        self.args.retain(|_, arg| {
            if arg.stage.is_default() {
                ctx.discard_stored(arg.id);
                if let Some(n) = arg.node.take() {
                    ctx.discard(n);
                }
                false
            } else {
                true
            }
        });
    }

    /// Build the site's argument references for `f`, compiling the
    /// defaults it omits.
    fn prepare_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        flags: BitFlags<CFlag>,
        f: &LambdaDef,
        kept: KeptImpls<'_>,
    ) -> Result<()> {
        let mut flags = flags;
        flags.remove(CFlag::WarnUnhandled);
        self.clear_prepared_bind(ctx);
        let formals = f.typ.args.iter().zip(f.argspec.iter());
        for ((farg, argspec), key) in formals.zip(ArgKey::of_formals(&f.typ.args)) {
            if let Some(arg) = self.args.get(&key) {
                let r = arg_ref(ctx, self.top_id, arg, &farg.typ);
                self.arg_refs.push(r);
                continue;
            }
            let ArgKey::Named(name) = &key else { bail!("missing required {key}") };
            if !farg.kind.has_default() {
                bail!("BUG: in bind missing required argument {name}")
            }
            let Some(expr) = argspec.kind.default() else {
                bail!("expected default value")
            };
            let default_node = self.checked_default(
                ctx,
                flags,
                scope,
                f,
                name,
                expr,
                self.ftype.as_deref(),
                kept,
                Judge::Bind,
                None,
            )?;
            let typ = default_node.typ().clone();
            let id = BindId::new();
            let spec = TArc::new(default_node.spec().clone());
            self.arg_refs.push(Ref::new(ctx, id, typ, self.top_id, spec.clone()));
            self.args
                .insert(key, Arg::new(id, Some(default_node), ArgStage::Compiled, spec));
        }
        if f.typ.vargs.is_some() {
            let positional = f.typ.args.iter().filter(|a| a.is_positional()).count();
            for key in ArgKey::variadic(positional) {
                let Some(arg) = self.args.get(&key) else { break };
                let r = arg_ref(ctx, self.top_id, arg, &Type::Bottom);
                self.arg_refs.push(r);
            }
        }
        Ok(())
    }

    /// `f`'s default for the labeled argument `name` as this site sees
    /// it: compiled in `f`'s environment under the site's handlers, and
    /// checked against the site's view of the parameter, else, where the
    /// site's fn type hides the label, `f`'s own parameter as that type
    /// instantiates it; `join` meets it with the site's view of the
    /// parameter, else it is checked against it.
    #[allow(clippy::too_many_arguments)]
    fn checked_default(
        &self,
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        f: &LambdaDef,
        name: &ArcStr,
        expr: &Expr,
        site: Option<&FnType>,
        kept: KeptImpls<'_>,
        judge: Judge,
        join: Option<&mut Join<'_>>,
    ) -> Result<Node> {
        let entered = ctx.enter_default(f.id, name);
        let node = checked_default(
            ctx,
            flags,
            scope,
            self.top_id,
            f,
            name,
            expr,
            site,
            None,
            kept,
            judge,
            join,
        );
        if entered {
            ctx.leave_default(f.id, name)
        }
        node
    }

    /// The signature this site's instance of `f` runs with where the
    /// site's `view` lists other parameters than `f`'s (`None`: the view):
    /// a call's copy of `f`'s fitted to it, each label the view hides
    /// holding the default this site compiled for it and the defaults of
    /// the functions that default holds.
    fn instance_signature(
        &self,
        ctx: &mut CompileCtx,
        view: &FnType,
        f: &LambdaDef,
    ) -> Result<Option<FnType>> {
        // an argument that is no value says nothing of its parameter: the
        // definition's own type for it stands, which a collection's
        // callback is built from
        let silent = view.args.iter().any(|a| matches!(a.typ, Type::Bottom));
        if same_parameters(view, &f.typ) && !silent {
            return Ok(None);
        }
        let fitted = super::lambda::fit_callee(ctx, view, &f.typ)?;
        let mut flags = self.flags;
        flags.remove(CFlag::WarnUnhandled);
        for farg in fitted.args.iter() {
            let Some(name) = farg.label() else { continue };
            if view.args.iter().any(|a| a.label() == Some(name)) {
                continue;
            }
            if let Some(node) = self
                .args
                .get(&ArgKey::Named(name.clone()))
                .filter(|a| a.stage.is_default())
                .and_then(|a| a.node.as_ref())
            {
                wrap!(node, farg.typ.check_contains(&ctx.env, node.typ()))?;
            }
        }
        Ok(Some(fitted))
    }

    fn init_prepared_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        f: &LambdaDef,
        mode: BindMode<'_>,
    ) -> Result<Box<dyn Apply>> {
        f.instantiate(scope, ctx, &mut self.arg_refs, mode, self.top_id)
    }

    /// The instance of `f` a run-time bind dispatches.
    fn setup_dynamic_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        flags: BitFlags<CFlag>,
        f: &LambdaDef,
    ) -> Result<(Box<dyn Apply>, FnParams)> {
        let kept = self.kept.clone();
        self.prepare_bind(ctx, scope, flags, f, KeptImpls::Saved(kept.as_deref()))?;
        let context =
            |spec: &Expr| format_compact!("a run-time bind at {spec} did not type");
        // a site its check never typed sees the callee as a call would
        let view = match &self.ftype {
            Some(ft) => {
                let view = ft.resolve_tvars();
                self.instance_signature(ctx, &view, f)
                    .with_context(|| context(&self.spec))?
                    .unwrap_or(view)
            }
            None => f.typ.instantiate(current_level()),
        };
        let mode = BindMode::Dynamic(&view, self.kept.as_deref());
        let mut apply = f
            .instantiate(scope, ctx, &mut self.arg_refs, mode, self.top_id)
            .with_context(|| context(&self.spec))?;
        let params = self.register_fn_params(ctx, &*apply, &apply.typ(), f.source);
        if let Err(e) = apply.typecheck0(ctx, &mut self.arg_refs) {
            Self::unregister_fn_params(ctx, params, false);
            ctx.discard_apply(apply);
            return Err(e.context(context(&self.spec)));
        }
        params.held.iter().for_each(|id| self.hold_bind(ctx, *id));
        Ok((apply, params))
    }

    /// Elaborate the omitted defaults in `env`, their definition's.
    fn typecheck_static_defaults(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
        kept: KeptImpls<'_>,
    ) -> Result<()> {
        let mut env = def.env.called_in(&self.scope.load);
        kept.apply(ctx, &mut env);
        ctx.with_restored(env, |ctx| {
            for (key, arg) in self.args.iter_mut() {
                if arg.stage.is_default()
                    && let Some(node) = arg.node.as_mut()
                {
                    let label = match key {
                        ArgKey::Named(name) => Some(name),
                        _ => None,
                    };
                    let entered = label.filter(|l| ctx.enter_default(def.id, l));
                    let res = wrap!(node, node.typecheck1(ctx));
                    if let Some(l) = entered {
                        ctx.leave_default(def.id, l)
                    }
                    res?;
                }
            }
            Ok(())
        })
    }

    fn instance_ftype(&self) -> Option<FnType> {
        self.callee.apply().map(|apply| apply.typ().resolve_tvars())
    }

    /// Re-read the bound instance's resolved ftype into `static_target`.
    /// `None` when no apply is bound.
    fn refresh_static_ftype(&mut self) -> Option<FnType> {
        let ftype = self.instance_ftype()?;
        if let Some(target) = &mut self.static_target {
            target.ftype = Gc::new(ftype.clone());
        }
        Some(ftype)
    }

    /// The resolution half of `typecheck1`, run under the caller's cell
    /// protection so it unwinds on every error path.
    fn typecheck1_resolve(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        if let Some(lowered) = self.try_static_resolve(ctx)? {
            return Ok(Some(lowered));
        }
        self.refresh_static_ftype();
        Ok(None)
    }

    fn setup_static_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        flags: BitFlags<CFlag>,
        f: &LambdaDef,
    ) -> Result<(Box<dyn Apply>, FnType)> {
        let _profile = profile::phase(Phase::StaticBind);
        self.prepare_bind(ctx, scope, flags, f, KeptImpls::Current)?;
        if self.ftype.is_none() {
            bail!("statically resolving an untyped call site: {}", self.spec)
        }
        let site_ftype = self.ftype.as_ref().unwrap().resolve_tvars();
        let (instance_ftype, fitted) =
            match self.instance_signature(ctx, &site_ftype, f)? {
                Some(fitted) => (fitted.resolve_tvars(), true),
                None => (site_ftype, false),
            };
        // a call through a read of a generic binding is an instance of the
        // copy the read took, as the check fixed it
        let copies = self.copies.clone().filter(|_| !fitted);
        let apply = self.init_prepared_bind(
            ctx,
            scope,
            f,
            BindMode::Static { instance: &instance_ftype, copies: copies.as_ref() },
        )?;
        let instance_ftype = apply.typ().as_ref().clone();

        Ok((apply, instance_ftype))
    }

    fn bind(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        fv: Value,
        f: &LambdaDef,
        set: &mut Published,
    ) -> Result<()> {
        f.pin_captures(ctx.control.lives());
        // the previous binding leaves in a batch of its own, so the build's
        // holds only what it made: a failed build registers nothing it
        // recorded, and its deletes cancel only its own pending refs
        self.clear_prepared_bind(ctx);
        ctx.apply_deferred();
        let saved = crate::Saved::take_runtime(ctx);
        match self.build_bound(ctx, fv, f) {
            Ok(()) => {
                ctx.control.rebuilt();
                ctx.apply_deferred();
            }
            Err(e) => {
                saved.rollback(ctx, |ctx| {
                    self.clear_prepared_bind(ctx);
                    ctx.drop_deferred();
                });
                return Err(e);
            }
        }
        self.prime_bound(ctx, set);
        Ok(())
    }

    /// Build this site's instance of the slot callee its function is the
    /// constant of, in the compile task `ctx`, ahead of its first
    /// dispatch. A no-op for any other site.
    pub(crate) fn prebind(&mut self, ctx: &mut CompileCtx) {
        let NodeView::Constant(c) = self.fnode.view() else { return };
        let fv = c.value.clone();
        self.prebind_value(ctx, fv);
    }

    /// Build this site's instance of the callee `fv` ahead of its first
    /// dispatch, leaving it [`Callee::Prebound`].
    pub(crate) fn prebind_value(&mut self, ctx: &mut CompileCtx, fv: Value) {
        if self.is_fresh() || !matches!(self.callee, Callee::DynamicUnbound) {
            return;
        }
        let Some(f) = fv.downcast_ref::<LambdaDef>() else { return };
        if !ctx.lambda_defs.contains_key(&f.id) {
            return;
        }
        let saved = crate::Saved::take_runtime(ctx);
        let prev_refs = mem::take(&mut ctx.pending_refs);
        let prev_discarded = mem::take(&mut ctx.discarded);
        match self.build_bound(ctx, fv.clone(), f) {
            Ok(()) => {
                let mut new_refs = mem::replace(&mut ctx.pending_refs, prev_refs);
                if new_refs.len() > ctx.pending_refs.len() {
                    mem::swap(&mut new_refs, &mut ctx.pending_refs);
                }
                for (k, n) in new_refs {
                    *ctx.pending_refs.entry(k).or_default() += n;
                }
                let new_discarded = mem::replace(&mut ctx.discarded, prev_discarded);
                ctx.discarded.extend(new_discarded);
                let Callee::DynamicBound { apply, .. } =
                    mem::replace(&mut self.callee, Callee::DynamicUnbound)
                else {
                    unreachable!("a built callee is bound")
                };
                self.set_callee(Callee::Prebound { def: fv, apply })
            }
            Err(e) => {
                let msg =
                    format_compact!("{}: binding the callee failed: {e:#}", self.spec);
                super::error::report_failure!(&msg);
                self.clear_prepared_bind(ctx);
                ctx.pending_refs = prev_refs;
                ctx.discarded = prev_discarded;
                saved.restore(ctx);
                self.set_callee(Callee::Failed(fv));
            }
        }
    }

    /// The `LambdaDef` value this site is bound or prebound to, if any.
    pub(crate) fn bound_def(&self) -> Option<&Value> {
        match &self.callee {
            Callee::DynamicBound { def, .. } | Callee::Prebound { def, .. } => Some(def),
            _ => None,
        }
    }

    /// Build, check and analyze this site's instance of `f` (the value
    /// `fv`) as a run-time bind, a compile task of its own, leaving it
    /// `DynamicBound`.
    fn build_bound(
        &mut self,
        ctx: &mut CompileCtx,
        fv: Value,
        f: &LambdaDef,
    ) -> Result<()> {
        let _bind_span = perfdbg::span(&perfdbg::BIND_NS);
        if perfdbg::enabled() {
            perfdbg::BIND_CALLS.fetch_add(1, Relaxed);
        }
        if f.env.load.is_retired() {
            bail!("callee belongs to a retired dynamic module load");
        }
        crate::with_attribute_frame(ctx, |ctx| -> Result<()> {
            let (scope, flags) = (self.scope.clone(), self.flags);
            // The lazy-bound body's typecheck defers settles no statement
            // boundary will drain.
            let tail_loops = super::as_runtime_bind(ctx, |ctx| {
                let setup_span = perfdbg::span(&perfdbg::SETUP_NS);
                let (apply, params) = self.setup_dynamic_bind(ctx, &scope, flags, f)?;
                drop(setup_span);
                let res = self.elaborate_bound(ctx, fv, f, apply);
                Self::unregister_fn_params(ctx, params, res.is_ok());
                res
            })?;
            if !ctx.fusion.disabled() {
                let recorded = ctx.fusion.stats.failed.len();
                let fused = self.fuse_bound(ctx, f, tail_loops);
                ctx.fusion.keep_new_failures(recorded);
                fused?;
            }
            Ok(())
        })?;
        if !f.env.load.is_empty() {
            let mut watches = SmallVec::new();
            for load in f.env.load.tokens() {
                let reader = ctx.late_reader(self.top_id);
                ctx.record_reader(load.reload_var(), reader.clone());
                watches.push(LoadWatch { load: load.clone(), reader });
            }
            self.load_watch = Some(Box::new(watches));
        }
        Ok(())
    }

    /// Fuse this site's compiled omitted defaults and its bound apply, in
    /// the same order for a collection prototype and its slots.
    pub(crate) fn fuse_defaults_and_apply(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        fusion::fuse_parts(
            self.args
                .values_mut()
                .filter(|a| a.stage.is_default())
                .filter_map(|a| a.node.as_mut()),
            ctx,
        )?;
        if let Some(apply) = self.callee.apply_mut() {
            apply.fuse(ctx)?;
        }
        Ok(())
    }

    /// Fuse the instance of `f` [`Self::build_bound`] just built, and
    /// check the assertions the bind reaches.
    fn fuse_bound(
        &mut self,
        ctx: &mut CompileCtx,
        f: &LambdaDef,
        tail_loops: analysis::TailLoops,
    ) -> Result<()> {
        let asserted = !ctx.attr_census.lock().is_empty()
            || tail_loops.checking()
            || ctx.def_assertions.lock().iter().any(|a| {
                matches!(
                    a.kind,
                    DefAssertionKind::TailRecursive | DefAssertionKind::TailLoop
                )
            });
        let frame = DeferredTailLoopsFrame::enter();
        if let Some(share) = self.share.clone() {
            if self.callee.apply().is_some() {
                share::fuse_slot(ctx, &share, self.top_id, |ctx| {
                    self.fuse_defaults_and_apply(ctx)
                })?;
            }
        } else if ctx.fusion.available() {
            if self.args.values().any(|a| a.stage.is_default() && a.node.is_some()) {
                fusion::fuse_bound_defaults(
                    ctx,
                    self.top_id,
                    f,
                    self.args
                        .values_mut()
                        .filter(|a| a.stage.is_default())
                        .filter_map(|a| a.node.as_mut()),
                )?;
            }
            if let Some(apply) = self.callee.apply_mut() {
                fusion::fuse_instance(ctx, self.top_id, f, apply, asserted)?;
            }
        }
        let deferred_tail_loops = frame.finish();
        crate::check_attribute_census(ctx)?;
        if ctx.fusion.available()
            && let Some(ApplyView::Lambda(g)) = self.resolved_apply()
        {
            analysis::check_bound_tail_loops(tail_loops, &self.spec, g, ctx);
            for due in deferred_tail_loops {
                let defaults = self
                    .args
                    .values()
                    .filter(|a| a.stage.is_default())
                    .filter_map(|a| a.node.as_ref());
                analysis::check_bound_tail_loops_in(due, &self.spec, g, defaults, ctx);
            }
        }
        Ok(())
    }

    /// Elaborate and analyze `apply`, this site's run-time instance of
    /// `f` (the value `fv`), checked with its fn-typed formals registered,
    /// leaving it `DynamicBound`: the `#[tail_recursive]`s its analysis
    /// passed.
    fn elaborate_bound(
        &mut self,
        ctx: &mut CompileCtx,
        fv: Value,
        f: &LambdaDef,
        apply: Box<dyn Apply>,
    ) -> Result<analysis::TailLoops> {
        // its defaults are elaborated as a static bind's are: trait
        // dispatch resolves in typecheck1
        let kept = self.kept.clone();
        if let Err(e) =
            self.typecheck_static_defaults(ctx, f, KeptImpls::Saved(kept.as_deref()))
        {
            ctx.discard_apply(apply);
            return Err(e);
        }
        // A def whose defining Lambda node was deleted has no
        // `lambda_defs` entry; restore it for this elaboration only.
        let restored_def = !ctx.lambda_defs.contains_key(&f.id);
        if restored_def {
            ctx.lambda_defs.insert(f.id, fv.clone());
        }
        self.set_callee(Callee::DynamicBound { def: fv, apply });
        // The lazy-bound body postdates the program-wide typecheck1 and
        // analysis passes: resolve its call sites and analyze it here.
        let identity = self.fn_arg_identity(ctx);
        let mut tail_loops = analysis::TailLoops::default();
        if let Some(apply) = self.callee.apply_mut()
            && let ApplyView::Lambda(g) = apply.view()
        {
            let instance = g.instance_id();
            let instance_ftype = apply.typ();
            // A recursive lazy bind: its body stays lazy once the same
            // `(def, identity, param types)` is active or past the reentry cap.
            let already_active = !matches!(
                ctx.resolving(f.id, &identity, Some(instance_ftype.as_ref())),
                crate::ResolvingMatch::None
            );
            ctx.push_resolving(
                f.id,
                ResolvingLambda {
                    instance,
                    ftype: instance_ftype.as_ref().clone(),
                    identity,
                },
            );
            let elaborated = match already_active {
                true => Ok(()),
                false => {
                    let _tc1_span = perfdbg::span(&perfdbg::TC1_NS);
                    apply.typecheck1(ctx, &mut [], &instance_ftype)
                }
            };
            ctx.pop_resolving(f.id, instance);
            if let Err(e) = elaborated {
                if restored_def {
                    ctx.lambda_defs.remove(&f.id);
                }
                if let Callee::DynamicBound { def, apply } =
                    mem::replace(&mut self.callee, Callee::DynamicUnbound)
                {
                    ctx.discard_apply(apply);
                    self.set_callee(Callee::Failed(def));
                }
                return Err(e.context(format!(
                    "a run-time bind at {} did not elaborate",
                    self.spec
                )));
            }
            if let ApplyView::Lambda(g) = apply.view() {
                let _an_span = perfdbg::span(&perfdbg::ANALYZE_NS);
                let self_bind = match self.fnode.view() {
                    NodeView::Ref(r) => Some(r.id),
                    _ => None,
                };
                tail_loops = analysis::analyze_bound_callee(g, self_bind, ctx);
            }
        }
        if restored_def {
            ctx.lambda_defs.remove(&f.id);
        }
        Ok(tail_loops)
    }

    /// Run a fresh bind's compiled defaults for the first time through
    /// `ExecCtx::enter_body` (or under `View::Birth` and a fresh frame when
    /// re-issuing a pending seq step), standing quiet productions so the
    /// callee sees their values.
    fn prime_bound(&mut self, ctx: &mut ExecCtx<'_>, set: &mut Published) {
        let birth = self.step_due;
        let run = |ctx: &mut ExecCtx<'_>| {
            for arg in self.args.values_mut() {
                if arg.stage == ArgStage::Compiled
                    && let Some(node) = &mut arg.node
                {
                    arg.stage = ArgStage::Running;
                    let tv = if birth && !super::wake::in_fresh_frame(ctx) {
                        let frame = FreshFrame::open(ctx, |r| node.refs(r));
                        let tv = node.update(ctx).clone();
                        frame.close(ctx);
                        tv
                    } else {
                        node.update(ctx).clone()
                    };
                    let feeds = Feeds::Id(arg.id);
                    if publish_production(ctx, feeds, &tv, QuietAtRoot::Stand) {
                        set.push(arg.id);
                    }
                }
            }
        };
        if birth {
            ctx.under(View::Birth, run);
        } else {
            ctx.enter_body(run);
        }
    }

    /// Pre-bind this CallSite to a statically known `LambdaDef` at compile
    /// time, replacing the lazy bind `update()` would run. Idempotent.
    pub fn resolve_static(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
    ) -> Result<()> {
        if matches!(self.callee, Callee::Static { .. }) || self.static_target.is_some() {
            return Ok(());
        }
        // a site its own omitted default's elaboration reaches stays
        // dynamic: elaborating it would elaborate that default again
        let labels = self.omitted_labels(def);
        if labels.iter().any(|l| ctx.default_in_check(def.id, l)) {
            return Ok(());
        }
        self.resolve_static_entered(ctx, def)
    }

    /// [`Self::resolve_static`] outside the checks of its omitted
    /// defaults.
    fn resolve_static_entered(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
    ) -> Result<()> {
        // A site reached while an instantiation with the same fn-arg
        // identity and parameter types is resolving is a self-call and
        // shares that instance; distinct parameter types bind statically up
        // to the reentry depth cap, falling back to a lazy dynamic edge past
        // the cap.
        let identity = self.fn_arg_identity(ctx);
        match ctx.resolving(def.id, &identity, self.ftype.as_deref()) {
            crate::ResolvingMatch::Same(active) => {
                let scope = self.scope.clone();
                self.prepare_bind(ctx, &scope, self.flags, def, KeptImpls::Current)?;
                self.typecheck_static_defaults(ctx, def, KeptImpls::Current)?;
                if self.ftype.is_none() {
                    bail!("statically resolving an untyped call site: {}", self.spec)
                }
                self.static_target = Some(StaticCallTarget {
                    definition: def.id,
                    instance: active.instance,
                    ftype: Gc::new(active.ftype.resolve_tvars()),
                });
                return Ok(());
            }
            crate::ResolvingMatch::DepthCap => return Ok(()),
            crate::ResolvingMatch::None => (),
        }
        let p = profile::phase(Phase::TaskFork);
        let mut task = ctx.fork();
        drop(p);
        let res = self.bind_instance(&mut task, def, identity);
        let _p = profile::phase(Phase::TaskJoin);
        ctx.join(task);
        res
    }

    /// The labels of `def` with a default this site does not pass.
    pub(crate) fn omitted_labels(&self, def: &LambdaDef) -> SmallVec<[ArcStr; 2]> {
        def.typ
            .args
            .iter()
            .zip(def.argspec.iter())
            .filter_map(|(farg, spec)| {
                let name = farg.label()?;
                spec.kind.default()?;
                match self.args.get(&ArgKey::Named(name.clone())) {
                    Some(a) if !a.stage.is_default() => None,
                    _ => Some(name.clone()),
                }
            })
            .collect()
    }

    /// Build and check this site's instance of `def`, whose fn-arg
    /// identity is `identity`, in the compile task `ctx`.
    fn bind_instance(
        &mut self,
        ctx: &mut CompileCtx,
        def: &LambdaDef,
        identity: FnArgIdentity,
    ) -> Result<()> {
        let scope = self.scope.clone();
        let context =
            |spec: &Expr| format_compact!("in the instance of {spec} at this call site");
        let (apply, instance_ftype) = self
            .setup_static_bind(ctx, &scope, self.flags, def)
            .with_context(|| context(&self.spec))?;
        let instance = match apply.view() {
            ApplyView::Lambda(g) => Some(g.instance_id()),
            ApplyView::BuiltIn(_) | ApplyView::Opaque => None,
        };
        if let Some(instance) = instance {
            self.static_target = Some(StaticCallTarget {
                definition: def.id,
                instance,
                ftype: Gc::new(instance_ftype.clone()),
            });
        }
        self.set_callee(Callee::to_static(apply, true));
        // a static bind's defaults run from its first update
        for arg in self.args.values_mut() {
            if arg.stage == ArgStage::Compiled {
                arg.stage = ArgStage::Running;
            }
        }
        // Fn-typed args are registered under the instance's param
        // BindIds for the whole body typecheck (`register_fn_params`).
        let param_binds = {
            let apply = self.callee.apply().expect("static callee must have an apply");
            self.register_fn_params(ctx, apply, &instance_ftype, def.source)
        };
        param_binds.held.iter().for_each(|id| self.hold_static(ctx, *id));
        if let Some(instance) = instance {
            ctx.push_resolving(
                def.id,
                ResolvingLambda {
                    instance,
                    ftype: instance_ftype.clone(),
                    identity: identity.clone(),
                },
            );
        }
        let typecheck0 = {
            let (callee, arg_refs) = (&mut self.callee, &mut self.arg_refs);
            callee
                .apply_mut()
                .expect("static callee must have an apply")
                .typecheck0(ctx, arg_refs)
        }
        .with_context(|| context(&self.spec));
        let resolved_ftype =
            self.refresh_static_ftype().expect("static callee must have an apply");
        let res = typecheck0
            .and_then(|()| self.typecheck_static_defaults(ctx, def, KeptImpls::Current))
            .and_then(|()| {
                self.callee
                    .apply_mut()
                    .expect("static callee must have an apply")
                    .typecheck1(ctx, &mut [], &resolved_ftype)
                    .with_context(|| {
                        format!("in the instance of {} at this call site", self.spec)
                    })
            });
        self.refresh_static_ftype().expect("static callee must have an apply");
        if res.is_ok() {
            if let Callee::Static { apply, .. } = &self.callee {
                if let ApplyView::Lambda(g) = apply.view() {
                    profile::instance_signature(g.instance_id(), g.typ(), || {
                        Some(
                            ahash::RandomState::with_seeds(0, 0, 0, 0)
                                .hash_one(&identity),
                        )
                    });
                }
            }
        }
        Self::unregister_fn_params(ctx, param_binds, res.is_ok());
        if let Some(instance) = instance {
            ctx.pop_resolving(def.id, instance);
        }
        res
    }

    /// Pre-bind this site when its function expression resolves to one
    /// known `LambdaDef` (a `Ref` to a non-`<-`-target lambda binding, or a
    /// lambda literal), or dispatch a trait method by its self type.
    /// No-op for dynamic call sites.
    fn try_static_resolve(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        if self.is_fresh() || matches!(self.callee, Callee::Static { .. }) {
            return Ok(None);
        }
        let (target, static_ref_id): (Option<Value>, Option<BindId>) =
            match self.fnode.view() {
                NodeView::Ref(r) => {
                    if dbgenv::gxdbg_resolve() {
                        eprintln!(
                            "RESOLVE {} id={:?} unstable={} b2l={}",
                            self.spec,
                            r.id,
                            ctx.rebinds(r.id),
                            ctx.bind_to_lambda.contains_key(&r.id),
                        );
                    }
                    if ctx.rebinds(r.id) {
                        (None, None)
                    } else {
                        let id = r.id;
                        (ctx.bind_to_lambda.get(&id).cloned(), Some(id))
                    }
                }
                NodeView::Lambda(l) => (Some(l.def_value().clone()), None),
                // an embedder's callable calls the lambda value it was given
                NodeView::Constant(c) => (Some(c.value.clone()), None),
                _ => (None, None),
            };
        let fv = match target {
            Some(fv) => fv,
            None => {
                if let NodeView::Ref(r) = self.fnode.view()
                    && let Some(tm) = ctx.env.trait_methods.get(&r.id).copied()
                {
                    return self.resolve_trait_call(ctx, tm);
                }
                return Ok(None);
            }
        };
        let Some(def) = fv.downcast_ref::<LambdaDef>() else {
            return Ok(None);
        };
        if def.is_collection()
            && super::in_runtime_bind()
            && self.can_defer_collection(ctx)
        {
            return Ok(None);
        }
        if let Some(id) = static_ref_id {
            self.hold_static(ctx, id);
        }
        self.resolve_static(ctx, def).map(|()| None)
    }

    /// Whether this static collection call is independent of the enclosing
    /// bind's transient resolution state (`fn_param_args` and
    /// `resolving_lambdas`), so leaving it unbound until fusion or first
    /// dispatch produces the same static resolution if fusion later needs it.
    fn can_defer_collection(&self, ctx: &CompileCtx) -> bool {
        let transient_bind = |id: BindId| {
            ctx.fn_param_args.contains_key(&id)
                || ctx
                    .bind_to_lambda
                    .get(&id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
                    .is_some_and(|d| {
                        ctx.is_resolving_def(d.id)
                            || *d.recursion.lock() != RecursionKind::NotRecursive
                    })
        };
        fn check_def(
            ctx: &CompileCtx,
            def: &LambdaDef,
            transient_bind: &impl Fn(BindId) -> bool,
            seen_defs: &mut IntSet<LambdaId>,
            depends: &mut bool,
        ) {
            if *depends || !seen_defs.insert(def.id) {
                return;
            }
            ensure_sufficient(|| {
                def.captured_ids(&mut |id| {
                    if *depends {
                        return;
                    }
                    if transient_bind(id) {
                        *depends = true;
                    } else if !ctx.rebinds(id)
                        && let Some(cap_def) = ctx
                            .bind_to_lambda
                            .get(&id)
                            .and_then(|v| v.downcast_ref::<LambdaDef>())
                    {
                        check_def(ctx, cap_def, transient_bind, seen_defs, depends);
                    }
                });
            });
        }
        let mut depends = false;
        let mut seen_defs: LPooled<IntSet<LambdaId>> = LPooled::take();
        let mut check = |node: &Node, depends: &mut bool| {
            fusion::for_each_node(node, &mut |n| {
                if *depends {
                    return;
                }
                match n.view() {
                    // XCR gemini for gemini: [bug/high] `CallSite::can_defer_collection`
                    // checks direct `NodeView::Ref` hits against `transient_bind` and
                    // one level of `captured_ids` on inline `NodeView::Lambda`
                    // literals, missing `NodeView::Ref` bindings to local `LambdaDef`s
                    // in `ctx.bind_to_lambda` and transitive captures across nested
                    // lambdas. When a run-time-bound HOF passes a local helper such as
                    // `let h = |x| g(x)` to `array::map(arr, h)`,
                    // `can_defer_collection` falsely defers the collection past
                    // `unregister_fn_params` (and `pop_resolving`), so `g` loses static
                    // resolution when `resolve_deferred_collection` later runs during
                    // `fuse_bound`, failing `#[native]` under JIT (`interp != jit`)
                    // while static calls succeed. Transitively walk
                    // `LambdaDef::captured_ids` (with a visited `LambdaId` set) for
                    // both `NodeView::Lambda` and non-rebound `NodeView::Ref` entries
                    // present in `ctx.bind_to_lambda`. probe:
                    // design/review-2026-12-12/repro/c-callsite-can-defer-collection-capture.gx
                    // (c-callsite-04)
                    // 2026-12-14 gemini: CallSite::can_defer_collection transitively walks
                    // LambdaDef::captured_ids for Lambda and non-rebound Ref bindings; pin
                    // lang::cr_w2b::c_callsite_04_deferred_collection_checks_ref_captured_fn_param
                    NodeView::Ref(r) => {
                        if transient_bind(r.id) {
                            *depends = true;
                        } else if !ctx.rebinds(r.id)
                            && let Some(d) = ctx
                                .bind_to_lambda
                                .get(&r.id)
                                .and_then(|v| v.downcast_ref::<LambdaDef>())
                        {
                            check_def(ctx, d, &transient_bind, &mut seen_defs, depends);
                        }
                    }
                    NodeView::Lambda(l) => {
                        if let Some(d) = l.def_value().downcast_ref::<LambdaDef>() {
                            check_def(ctx, d, &transient_bind, &mut seen_defs, depends);
                        }
                    }
                    _ => (),
                }
            });
        };
        check(&self.fnode, &mut depends);
        if !depends {
            for arg in self.args.values() {
                if let Some(n) = &arg.node {
                    check(n, &mut depends);
                    if depends {
                        break;
                    }
                }
            }
        }
        !depends
    }

    /// The `LambdaDef` value of a collection call that
    /// [`Self::try_static_resolve`] deferred during a run-time bind, if this
    /// site is still unbound and its function resolves to one.
    pub(crate) fn deferred_collection(&self, ctx: &CompileCtx) -> Option<Value> {
        if self.is_fresh() || !matches!(self.callee, Callee::DynamicUnbound) {
            return None;
        }
        let fv = match self.fnode.view() {
            NodeView::Ref(r) if !ctx.rebinds(r.id) => {
                ctx.bind_to_lambda.get(&r.id)?.clone()
            }
            NodeView::Lambda(l) => l.def_value().clone(),
            NodeView::Constant(c) => c.value.clone(),
            _ => return None,
        };
        fv.downcast_ref::<LambdaDef>().is_some_and(LambdaDef::is_collection).then_some(fv)
    }

    /// The active dynamic catch handler and owning top-level expression for
    /// this call site, when inside a `catch` scope.
    pub(crate) fn raise_handler(&self) -> Option<(crate::ErrorHandler, ExprId)> {
        self.scope.dynamic.handler().map(|h| (h, self.top_id))
    }

    /// Statically resolve a deferred collection call so fusion can inspect
    /// and inline its loop.
    pub(crate) fn resolve_deferred_collection(
        &mut self,
        ctx: &mut CompileCtx,
    ) -> Result<()> {
        let Some(fv) = self.deferred_collection(ctx) else {
            return Ok(());
        };
        let Some(def) = fv.downcast_ref::<LambdaDef>() else {
            return Ok(());
        };
        if let NodeView::Ref(r) = self.fnode.view() {
            let id = r.id;
            self.hold_static(ctx, id);
        }
        let names = ctx.pending_names.len();
        let _task = InTask::enter(new_task());
        let _level = AtLevel::enter(Level::TOP);
        // XCR gemini for gemini: [bug/high] `CallSite::resolve_deferred_collection` is
        // invoked from `materialize_deferred_collections` during `fuse_bound` after
        // `elaborate_bound` has already run `analysis::analyze_bound_callee`, and it
        // never analyzes the `GXLambda` (`MapQ`/`FoldQ` and its prototype callback)
        // that `resolve_static` just built. Because `mark_recursion`, `infer_effects`,
        // `check_def_assertions`, `plan_machines`, and `plan_forks` never run on the
        // materialized collection, any `let rec` inside the callback lacks `self_call`
        // and fails `#[native]` fusion under JIT (`interp != jit`), and
        // `#[tail_recursive]` violations inside the callback go unchecked under JIT on
        // empty collections. Run `analysis::analyze_bound_callee` on the newly resolved
        // `GXLambda` here and check any returned `TailLoops`. probe:
        // design/review-2026-12-12/repro/c-callsite-defer-collection-analysis.gx
        // (c-callsite-03)
        // 2026-12-14 gemini: CallSite::resolve_deferred_collection analyzes let rec
        // callbacks; pin
        // lang::cr_w2b::c_callsite_03_deferred_collection_analyzes_let_rec_callback
        let res = self.resolve_static(ctx, def);
        ctx.pending_names.truncate(names);
        res?;
        if let Some(ApplyView::Lambda(g)) = self.resolved_apply() {
            let self_bind = match self.fnode.view() {
                NodeView::Ref(r) => Some(r.id),
                _ => None,
            };
            let due = analysis::analyze_bound_callee(g, self_bind, ctx);
            if due.checking() {
                record_deferred_tail_loops(due);
            }
        }
        Ok(())
    }

    /// This site's instantiation identity ([`FnArgIdentity`]): per
    /// written argument, the source lambda it resolves to (a literal is
    /// its own source; a `Ref` goes through `bind_to_lambda`; a `<-`
    /// target is dynamic). A default is the definition's, not the site's,
    /// so it is left out wherever the bind has got to.
    fn fn_arg_identity(&self, ctx: &CompileCtx) -> FnArgIdentity {
        // XCR gemini for gemini: [bug/critical] `CallSite::fn_arg_identity` identifies
        // each statically known function argument solely by its syntactic lambda
        // `ExprId` (`def.source`), ignoring the static function bindings captured by
        // that closure. When a higher-order combinator builds a wrapper closure over a
        // callback parameter and is re-entered inside its callback with a different
        // inner callback, both wrapper closures share `def.source`, so
        // `CompileCtx::resolving` falsely returns `ResolvingMatch::Same` and
        // `resolve_static_entered` points the inner call's `static_target` at the outer
        // instance. Downstream `analysis::own_access` then follows that bogus
        // `static_target` and omits the inner callback's reads and writes, causing
        // parallel evaluation to drop sibling write conflicts (serial vs parallel
        // divergence), `seq`/`seqq` to misplan `same` instead of `next`, and
        // `mark_recursion` to falsely reject non-recursive `#[native]` code. Include a
        // structural fingerprint of each passed closure's captured static-function
        // resolutions in `FnArgIdentity` (or refuse `ResolvingMatch::Same` when
        // captured function bindings differ). probe:
        // design/review-2026-12-12/repro/c-lambda-fn-arg-identity-collision.gx
        // (c-lambda-02)
        // 2026-12-14 gemini: CallSite::fn_arg_identity distinguishes captured callbacks
        // and caps wrapper recursion cleanly; pins lang::cr_w2b::c_lambda_02_*
        let def_id = |def: &LambdaDef| -> (ExprId, u64) {
            let mut stack: SmallVec<[LambdaId; 4]> = SmallVec::from_iter([def.id]);
            (def.source, fn_def_fingerprint(def, ctx, &mut stack))
        };
        let mut identity: FnArgIdentity = self
            .args
            .iter()
            .filter(|(_, arg)| !arg.stage.is_default())
            .filter_map(|(key, arg)| {
                let source = arg.node.as_ref().and_then(|node| match node.view() {
                    _ if let Some(l) = lambda_literal(node) => {
                        l.def_value().downcast_ref::<LambdaDef>().map(def_id)
                    }
                    NodeView::Ref(r) if !ctx.rebinds(r.id) => ctx
                        .bind_to_lambda
                        .get(&r.id)
                        .and_then(|fv| fv.downcast_ref::<LambdaDef>())
                        .map(def_id),
                    _ => None,
                });
                source.map(|s| (key.clone(), Some(s)))
            })
            .collect();
        identity.sort_unstable_by(|(a, _), (b, _)| a.cmp(b));
        identity
    }

    /// Register this site's statically known fn-typed args under the
    /// param BindIds of `apply`, its instance of `source`. Held for the whole
    /// body typecheck so calls to and captures of a fn parameter resolve
    /// in one pass. An arg that is an enclosing instance's formal, whose
    /// check has ended, passes on only the definition forwarded to it
    /// (`fn_forward_resolutions`, which the instance's delete drops): the
    /// analysis judges the calls through it by that definition, and they
    /// stay dynamic.
    fn register_fn_params(
        &self,
        ctx: &mut CompileCtx,
        apply: &dyn Apply,
        ftype: &FnType,
        source: ExprId,
    ) -> FnParams {
        let mut params = FnParams::default();
        let ApplyView::Lambda(g) = apply.view() else {
            return params;
        };
        let formals =
            ftype.args.iter().zip(g.args()).zip(ArgKey::of_formals(&ftype.args));
        for (i, ((farg, pat), key)) in formals.enumerate() {
            let Some(id) = pat.single_bind_id() else { continue };
            let k = (source, i as u32);
            params.formals.push((k, ctx.instance_fn_params.insert(k, id)));
            if !farg.typ.is_function(&ctx.env) {
                continue;
            }
            if ctx.rebinds(id) {
                continue;
            }
            let param_binds = &mut params.binds;
            let Some(arg) = self.args.get(&key) else { continue };
            ctx.fn_param_args.insert(id, arg.spec.clone());
            params.args.push(id);
            let Some(arg_node) = self.arg(&key) else { continue };
            match arg_node.view() {
                _ if let Some(l) = lambda_literal(arg_node) => {
                    let fv = l.def_value().clone();
                    if let Some(def) = fv.downcast_ref::<LambdaDef>() {
                        ctx.fn_forward_resolutions.insert(id, def.id);
                    }
                    ctx.bind_to_lambda.insert(id, fv);
                    param_binds.push(id);
                }
                NodeView::Ref(r) => {
                    if ctx.rebinds(r.id) {
                        continue;
                    }
                    if let Some(fv) = ctx.bind_to_lambda.get(&r.id).cloned() {
                        params.held.push(r.id);
                        if let Some(def) = fv.downcast_ref::<LambdaDef>() {
                            ctx.fn_forward_resolutions.insert(id, def.id);
                        }
                        ctx.bind_to_lambda.insert(id, fv);
                        param_binds.push(id);
                    } else if let Some(lid) =
                        ctx.fn_forward_resolutions.get(&r.id).copied()
                    {
                        ctx.fn_forward_resolutions.insert(id, lid);
                    }
                }
                _ => {}
            }
        }
        params
    }

    // XCR gemini for gemini: [bug/high] Removing non-rebound fn-typed formals from
    // `ctx.bind_to_lambda` in `CallSite::unregister_fn_params` breaks parity between a
    // collection's compile-time prototype and its run-time slots. During an enclosing
    // HOF's elaboration, `MapQ`/`FoldQ` builds and fuses its prototype while the fn
    // parameter is still in `bind_to_lambda` (passing `#[native]` under `--expand`),
    // then every run-time slot sees the parameter as dynamic, causing `share::reuse` to
    // reject the prototype kernel and `#[native]` to fail at run time (`interp != jit`
    // divergence; adding `let g1 = g` works around it). Needs a design decision on
    // whether to retain non-rebound fn-param resolutions in `bind_to_lambda` until
    // `GXLambda::delete` (matching `fn_forward_resolutions` and `let g1 = g`) or
    // exclude transient fn-param entries when elaborating collection prototypes so
    // `--expand` and run-time slots agree. probe:
    // design/review-2026-12-12/repro/x-xcr-fusion-core-slot-fn-param-native-divergence.gx
    // (x-xcr-fusion-core-02)
    // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — retain non-rebound fn-param
    // entries in ctx.bind_to_lambda for the lifetime of the GXLambda instance (matching
    // fn_forward_resolutions and let g1 = g, cleaned up on GXLambda::delete so nothing
    // leaks, with the same bottom/rebound safety guards as let aliases) so collection
    // prototypes and runtime slots agree and fuse.
    // 2026-12-14 gemini: Retain non-rebound fn-typed formals in ctx.bind_to_lambda until
    // GXLambda::delete per Eric ruling; pin
    // lang::cr_w2b::x_xcr_fusion_core_02_hof_collection_slot_fuses_native
    /// Undo [`Self::register_fn_params`]; on success (`keep_binds`), non-rebound
    /// fn-param entries stay in `bind_to_lambda` until `GXLambda::delete`, while
    /// `fn_forward_resolutions` stays for the kernel cache fingerprint.
    fn unregister_fn_params(
        ctx: &mut CompileCtx,
        mut params: FnParams,
        keep_binds: bool,
    ) {
        if !keep_binds {
            for id in params.binds.drain(..) {
                ctx.bind_to_lambda.remove(&id);
            }
        } else {
            params.binds.clear();
        }
        for id in params.args.drain(..) {
            ctx.fn_param_args.remove(&id);
        }
        for (k, prev) in params.formals.drain(..).rev() {
            match prev {
                Some(id) => ctx.instance_fn_params.insert(k, id),
                None => ctx.instance_fn_params.remove(&k),
            };
        }
    }

    /// Take this call's argument nodes in source order under synthesized
    /// names (`#a<i>`, or `#s` for the argument at `self_key`). Returns the
    /// `(name, node)` pairs and the `(label, name)` list a synthesized
    /// call spells them with.
    pub(super) fn take_operands(
        &mut self,
        self_key: Option<&ArgKey>,
    ) -> Result<(LPooled<Vec<(ArcStr, Node)>>, LPooled<Vec<(Option<ArcStr>, ArcStr)>>)>
    {
        let ExprKind::Apply(ApplyExpr { args, .. }) = &self.spec.kind else {
            bail!("call site without an apply spec: {}", self.spec)
        };
        let mut operands: LPooled<Vec<(ArcStr, Node)>> = LPooled::take();
        let mut names: LPooled<Vec<(Option<ArcStr>, ArcStr)>> = LPooled::take();
        for (i, ((label, _), key)) in
            args.iter().zip(ArgKey::of_written(args)).enumerate()
        {
            let name: ArcStr = if Some(&key) == self_key {
                literal!("#s")
            } else {
                format_compact!("#a{i}").as_str().into()
            };
            let Some(node) = self.args.get_mut(&key).and_then(|a| a.node.take()) else {
                bail!("call site argument {i} has no node: {}", self.spec)
            };
            operands.push((name.clone(), node));
            names.push((label.clone(), name));
        }
        Ok((operands, names))
    }

    /// `node` as this call's lowering, which stands for it from now on
    /// ([`CallNode`]): the function node and any remaining argument
    /// nodes are discarded.
    pub(super) fn lowering(&mut self, ctx: &mut CompileCtx, node: Node) -> Result<Node> {
        wrap!(node, self.rtype.check_contains(&ctx.env, node.typ()))?;
        for arg in self.args.values_mut() {
            if let Some(n) = arg.node.take() {
                ctx.discard(n);
            }
        }
        for n in self.arg_refs.drain(..) {
            ctx.discard(n);
        }
        let old = mem::replace(&mut self.fnode, Node::new(Nop { typ: Type::Bottom }));
        ctx.discard(old);
        Ok(node)
    }

    /// Re-point this call's function node at binding `bind`.
    pub(super) fn retarget(&mut self, ctx: &mut CompileCtx, bind: BindId) {
        let typ = ctx
            .env
            .by_id
            .get(&bind)
            .map(|b| b.typ.clone())
            .unwrap_or_else(Type::empty_tvar);
        let fspec = match &self.spec.kind {
            ExprKind::Apply(a) => (*a.function).clone(),
            _ => (*self.spec).clone(),
        };
        let fnode = Ref::new(ctx, bind, typ, self.top_id, fspec);
        let old = mem::replace(&mut self.fnode, fnode);
        ctx.discard(old);
    }
}

impl CallSite {
    fn update_call(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let woke = self.slept.take();
        let reborn = woke && ctx.event.born();
        // XCR gemini for gemini: [bug/high] On step rebirth (`reborn = woke &&
        // ctx.event.born()`), `CallSite::update_call` calls `f.reborn(ctx)` on the
        // existing callee without tearing down a `fresh` call site back to
        // `Callee::DynamicUnbound`. When a `seq` step containing `fresh k { .. }` or
        // `fresh let x = ev { .. }` runs a second time without its event firing (`renew
        // == false`), the site keeps Run 1's `Callee::DynamicBound` instance, bypassing
        // the `fresh && !renew && matches!(self.callee, Callee::DynamicUnbound)` guard
        // and running Run 1's activation under `View::Step` — spuriously completing the
        // step with Run 1's stale `x` or firing constants, stateful builtins, and `?`
        // raises even while the event is bottom. When `reborn && self.is_fresh()`, tear
        // down and discard the prior run's bound callee (clearing `self.absent` and
        // resetting `self.callee` to `Callee::DynamicUnbound`) so the new `seq` run
        // waits for a fresh trigger fire. probe:
        // design/review-2026-12-12/repro/x-sleep-wake-fresh-in-seq-rebirth.gx
        // (x-sleep-wake-04)
        // 2026-12-14 gemini: Tear down fresh CallSite back to Callee::DynamicUnbound on
        // reborn; pin
        // lang::cr_w2b::x_sleep_wake_04_fresh_in_seq_rebirth_waits_for_new_trigger
        if reborn && self.is_fresh() {
            self.clear_prepared_bind(ctx);
            ctx.apply_deferred();
            for arg in self.args.values() {
                ctx.rt.store_release(&arg.id);
            }
            self.absent = None;
            self.set_callee(Callee::DynamicUnbound);
        } else if reborn && let Some(f) = self.callee.apply_mut() {
            f.reborn(ctx)
        }
        if matches!(self.callee, Callee::Imaged { .. })
            && let Err(e) = self.materialize(ctx).map(|()| self.decoded = true)
        {
            warn!("decoding the instance of {}: {e:#}; resolving it afresh", self.spec);
            self.release_held(ctx);
            self.set_callee(Callee::DynamicUnbound);
        }
        // a first bind reads every quiet production; a bound site's rebind
        // finds its arguments' standing values in the store, which its
        // first bind stood them in, and compiles its defaults afresh; a
        // constant function never rebinds
        let keep = match &self.callee {
            Callee::Static { first_update: true, .. } => Keep::Every,
            Callee::Static { .. } => Keep::Nothing,
            Callee::DynamicBound { .. }
                if matches!(self.fnode.view(), NodeView::Constant(_)) =>
            {
                Keep::Nothing
            }
            Callee::DynamicBound { .. } => Keep::Stored,
            _ => Keep::Every,
        };
        let root = if woke { QuietAtRoot::Stand } else { QuietAtRoot::Skip };
        let pass = Pass { keep, root, latch: self.is_fresh() };
        let ArgsOut { fired: arg_fired, moved: arg_moved, prods, mut set } =
            update_args(ctx, self.args.as_mut_slice(), &mut self.fork, pass);
        // `fnode.update` runs every cycle for its effects; a `Static`
        // callee discards the value.
        let static_callee = matches!(self.callee, Callee::Static { .. });
        let fresh_step = super::wake::in_fresh_frame(ctx);
        if fresh_step && !static_callee {
            self.step_due = true;
        }
        let (fnode_tag, fnode_value) = {
            let tv = self.fnode.update(ctx);
            let tag = tv.tag();
            (tag, (!static_callee && !tag.is_bottom()).then(|| tv.value_cloned()))
        };
        if fnode_tag.is_bottom() && !static_callee {
            return self.update_bottom_callee(
                ctx, fnode_tag, arg_fired, arg_moved, reborn, &mut set,
            );
        }
        // the event with a value: one that goes bottom starts nothing over

        // XCR gemini for gemini: [bug/high] `fresh let x = e { .. }` lowers to `(|#frv| {
        // let x = #frv; .. })(e)`, and `CallSite::update_call` runs `update_args`
        // unconditionally on every cycle even when `!renew`, overwriting `#frv` after
        // the start fire. When `e` is bottom between fires (`select .. { _ => never()
        // }`, the standard event pattern in `design/fresh_blocks.md`), `#frv` and `x`
        // go bottom on the next cycle and kill any body or `seq` reading `x`,
        // contradicting the rule that an event going bottom starts nothing over and the
        // block keeps running; likewise, in a select arm that sleeps while `e` changes
        // and wakes with `!renew`, `update_args` stands the new `e` into `#frv`,
        // mutating `x` mid-life without restarting the block. Needs a semantics
        // confirmation from Eric on latching `#frv` to the start fire's value when
        // `SiteKind::Fresh` has `!renew` (only publishing `arg` into `#frv` on `renew`,
        // matching `seq let`). probe:
        // design/review-2026-12-12/repro/x-on-fresh-fresh-let-bottom-and-wake.gx
        // (x-on-fresh-09)
        // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — latch #frv in
        // SiteKind::Fresh so CallSite only writes the argument into #frv when renew is
        // true (ignoring bottom transitions and quiet View::Wake updates between
        // restarts), matching seq let.
        // 2026-12-14 gemini: Latch #frv in SiteKind::Fresh so CallSite writes arg only
        // on renew per Eric ruling; pin
        // lang::cr_w2b::x_on_fresh_09_fresh_let_latches_across_bottom_and_arm_wake
        let fresh = self.is_fresh();
        let renew = fresh
            && self
                .args
                .values()
                .any(|a| ctx.event.variables.get(&a.id).is_some_and(|tv| tv.is_fired()));
        if fresh && !renew && matches!(self.callee, Callee::DynamicUnbound) {
            for id in set.drain(..) {
                ctx.event.variables.remove(&id);
            }
            return self.resident.set_bottom(false);
        }
        let retired = !static_callee && self.is_retired();
        let bound = if let Callee::Static { first_update, .. } = &mut self.callee {
            mem::replace(first_update, false)
        } else {
            fnode_value.is_some_and(|v| self.rebind(ctx, v, &mut set, renew))
        };
        // a fresh bind's quiet arguments stand: a formal fires when its
        // argument does, and an omitted default is a constant; when re-issuing
        // a pending seq step on a replacement instance, given arguments fire
        // again as in the step's original fresh frame
        if bound {
            let reissue = self.step_due && !fresh_step;
            for arg in self.args.values() {
                if arg.node.is_none() || !arg.stage.runs() {
                    continue;
                }
                if let Some(cur) = ctx.event.variables.get(&arg.id) {
                    if reissue
                        && !arg.stage.is_default()
                        && !cur.tag().is_bottom()
                        && !cur.tag().triggers()
                    {
                        let fired =
                            TagValue::tagged(cur.value_cloned(), cur.tag().fresh());
                        if publish_production(
                            ctx,
                            Feeds::Id(arg.id),
                            &fired,
                            QuietAtRoot::Stand,
                        ) && !set.contains(&arg.id)
                        {
                            set.push(arg.id);
                        }
                    }
                    continue;
                }
                let tv = match prods.iter().find(|(id, _)| *id == arg.id) {
                    Some((_, tv)) => tv.clone(),
                    None if keep == Keep::Stored && !arg.stage.is_default() => {
                        let Some((tv, _)) = ctx.rt.store_get(&arg.id) else { continue };
                        let tag =
                            if reissue { tv.tag().fresh() } else { tv.tag().quiet() };
                        TagValue::tagged(tv.value_cloned(), tag)
                    }
                    None => continue,
                };
                if tv.tag().is_bottom() {
                    continue;
                }
                let tv = if reissue && !arg.stage.is_default() {
                    TagValue::tagged(tv.value_cloned(), tv.tag().fresh())
                } else {
                    tv
                };
                if publish_production(ctx, Feeds::Id(arg.id), &tv, QuietAtRoot::Stand) {
                    set.push(arg.id);
                }
            }
        }
        if dbgenv::gxdbg_cs() {
            let kind = match self.callee.apply() {
                None => "none",
                Some(a) => match a.view() {
                    ApplyView::Lambda(_) => "lambda",
                    ApplyView::BuiltIn(_) => "builtin",
                    ApplyView::Opaque => "opaque",
                },
            };
            eprintln!(
                "CS spec={} bound={bound} kind={kind} argfired={arg_fired}",
                self.spec,
            );
        }
        let decoded = mem::take(&mut self.decoded);
        let absent = self.absent.take();
        let returned = absent.is_some();
        let prev_learned = mem::take(&mut ctx.event.learned);
        let res = match self.callee.apply_mut() {
            None => None,
            Some(_) if ctx.control.interrupted() => None,
            Some(f) if !bound => {
                let arg_refs = &mut self.arg_refs;
                match absent {
                    None => Some(f.update(ctx, arg_refs).clone()),
                    Some(absent) => Some((*absent).dispatch(ctx, f, arg_refs)),
                }
            }
            Some(f) => {
                // A fresh bind is a body's entry: nothing in it is born,
                // unless a seq step issued the call (or its function was
                // replaced while the step was pending), which runs with a
                // birth and fresh frame.
                let arg_refs = &mut self.arg_refs;
                let tv = match (renew, self.step_due) {
                    (true, _) => {
                        let owed = super::wake::deliver_owed(ctx, |r| f.refs(r));
                        let tv = ctx.born(|ctx| f.update(ctx, arg_refs).clone());
                        TrackedFires::restore(ctx.event, owed);
                        tv
                    }
                    (false, true) if !fresh_step => {
                        let frame = FreshFrame::open(ctx, |r| {
                            f.refs(r);
                            arg_refs.iter().for_each(|n| n.refs(r))
                        });
                        let tv =
                            ctx.under(View::Birth, |ctx| f.update(ctx, arg_refs).clone());
                        frame.close(ctx);
                        tv
                    }
                    (false, true) => {
                        let owed = super::wake::deliver_owed(ctx, |r| f.refs(r));
                        let tv =
                            ctx.under(View::Birth, |ctx| f.update(ctx, arg_refs).clone());
                        TrackedFires::restore(ctx.event, owed);
                        tv
                    }
                    (false, false) => {
                        let owed = super::wake::deliver_owed(ctx, |r| f.refs(r));
                        let tv = ctx.enter_body(|ctx| f.update(ctx, arg_refs).clone());
                        TrackedFires::restore(ctx.event, owed);
                        tv
                    }
                };
                Some(tv)
            }
        };
        let inner_learned = ctx.event.learned;
        if bound {
            self.callee_refs.take();
            ctx.event.learned = true;
        } else if inner_learned {
            let old = self.callee_refs.take();
            let unchanged = match (old, self.callee.apply()) {
                (Some(prev), Some(fun)) if matches!(fun.view(), ApplyView::Lambda(_)) => {
                    let fresh = collect_callee_refs(fun);
                    let same = *fresh == *prev;
                    let _ = self.callee_refs.set(fresh);
                    same
                }
                _ => false,
            };
            ctx.event.learned = if unchanged { prev_learned } else { true };
        } else {
            ctx.event.learned = prev_learned;
        }
        if decoded && let Some(f) = self.callee.apply_mut() {
            f.for_each_body_mut(&mut |n| Self::hold_imaged(ctx, n));
            ctx.apply_deferred();
        }
        if dbgenv::gxdbg_cs() {
            eprintln!(
                "CS-RES spec={} res={:?}",
                self.spec,
                res.as_ref().map(|tv| tv.tag()),
            );
        }
        for id in set.drain(..) {
            ctx.event.variables.remove(&id);
        }
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        // a call born again with its step is written no function: the one
        // it holds is born with it, and its body says what fires

        // XCR gemini for gemini: [bug/critical] Because `CallSite::try_static_resolve`
        // defers static resolution of collection calls during run-time binds
        // (`in_runtime_bind`), a constant collection callee such as `array::map` inside
        // a `fresh` block stays `!static_callee` in the interpreter. Under
        // `View::Birth`, `Ref(array::map)` returns `Tag::FIRED`, so
        // `CallSite::update_call` sets `written = true` and forces `tv.tag().fresh()`
        // on the body's result, promoting `MapQ`'s `Tag::STALE_BOTTOM` to
        // `Tag::FRESH_BOTTOM` in the interpreter while the JIT fuses the loop and
        // preserves `Tag::STALE_BOTTOM` (`interp != jit` divergence; dynamic callees
        // under `View::Birth` similarly upgrade `StaleBottom` to `FreshBottom` unlike
        // static callees). Do not treat a `View::Birth` standing-`Ref` read of a
        // non-rebound or deferred-static callee as a function write that upgrades a
        // bottom body result to `FreshBottom`. probe:
        // design/review-2026-12-12/repro/x-engine-firing-callsite-deferred-collection-fresh.gx
        // (x-engine-firing-02)
        // 2026-12-14 gemini: Do not treat standing-Ref View::Birth read of deferred-static
        // callee as a function write upgrading bottom to FreshBottom; pin
        // lang::cr_w2b::x_engine_firing_02_deferred_collection_in_fresh_keeps_stale_bottom
        let written = !static_callee && fnode_tag.is_fired() && (bound || !reborn);
        let fire_back = returned && fnode_tag.triggers();
        let force_fresh = fire_back || written;
        if self.step_due
            && res.as_ref().is_some_and(|tv| {
                !tv.tag().is_bottom() && (tv.tag().triggers() || force_fresh)
            })
        {
            self.step_due = false;
        }
        match res {
            // XCR gemini for gemini: [bug/high] `CallSite` mishandles quiet wake
            // transitions into and out of a bottom callee in both directions. When the
            // callee moves quietly to bottom (`StaleBottom | MOVED`),
            // `CallSite::update_bottom_callee` and the `Callee::Failed` branch in
            // `CallSite::update_call` call `self.resident.set_bottom(bool)` instead of
            // `set_bottom_as(...)`, dropping `fnode_tag.moved()` (and `arg_moved`) so
            // an enclosing `Bind` skips updating `rt.store` and permanently resurrects
            // the dead call result; symmetrically, when the callee returns quietly from
            // bottom at a wake (`returned == true`, `!fnode_tag.triggers()`),
            // `CallSite::update_call` unconditionally forces `tv.tag().fresh()`, firing
            // a spurious event in violation of the wake-fires-nothing rule. Preserve
            // `fnode_tag.moved()` (and `arg_moved` / `retired`) via `set_bottom_as` in
            // `update_bottom_callee` and `Callee::Failed`, and only upgrade a
            // `returned` result to `.fresh()` when `fnode_tag.triggers()` (otherwise
            // attach `Tag::MOVED`). probe:
            // design/review-2026-12-12/repro/x-engine-firing-callsite-moved-and-wake.gx
            // (x-engine-firing-06)
            // 2026-12-14 gemini: Preserve Tag::MOVED on quiet wake into bottom callee
            // via set_bottom_as and only upgrade returned on fnode_tag.triggers(); pin
            // lang::cr_w2b::x_engine_firing_06_dynamic_callee_quiet_bottom_and_quiet_return
            Some(mut tv)
                if force_fresh && !(tv.tag().is_bottom() && ctx.event.born()) =>
            {
                let tag = tv.tag().fresh();
                tv.retag(tag);
                self.resident.set(tv)
            }
            // a function that moved at a wake moved what its call gives,
            // and so did an argument of a builtin its arguments alone decide
            Some(mut tv) => {
                // XCR gemini for gemini: [bug/critical] When a `fresh` block renews
                // (`renew == true`), its inline lambda `fnode` is stale after cycle 0
                // (`written == false`, `fnode_tag.moved() == false`), so `moved` is
                // false and a newly built instance returning `Tag::STALE_BOTTOM` (such
                // as `let acc = never(); acc <- ev; acc` or an event-waiting body) is
                // emitted as unmoved `StaleBottom`. An enclosing `Bind` then skips
                // publishing under `QuietAtRoot::Skip`, leaving the torn-down
                // instance's last value permanently standing in `rt`'s store and
                // downstream `select`s stuck on it, disagreeing with an inline `fresh`.
                // Include `renew` in `moved` (or retag `.fresh()` when renewing from a
                // non-bottom resident) so `Bind` updates the store and notifies readers
                // of the new instance's bottom state. probe:
                // design/review-2026-12-12/repro/c-callsite-fresh-renew-stale-bottom.gx
                // (c-callsite-01)
                // 2026-12-14 gemini: Include renew in moved so Bind clears rt.store
                // when fresh renews to StaleBottom; pin
                // lang::cr_w2b::c_callsite_01_fresh_renew_stale_bottom_clears_let_store
                let moved = renew
                    || returned
                    || fnode_tag.moved()
                    || (arg_moved && self.callee.stateless(ctx));
                let tag = tv.tag().moved_if(moved);
                tv.retag(tag);
                self.resident.set(tv)
            }
            None if matches!(self.callee, Callee::Failed(_)) => {
                let arg_tag = if arg_fired || retired {
                    Tag::FIRED
                } else {
                    Tag::STALE.moved_if(arg_moved)
                };
                self.resident.set_bottom_as(fnode_tag.join(arg_tag))
            }
            None => self.resident.ride(),
        }
    }

    #[cold]
    #[inline(never)]
    fn update_bottom_callee(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        fnode_tag: Tag,
        arg_fired: bool,
        arg_moved: bool,
        reborn: bool,
        set: &mut Published,
    ) -> &TagValue {
        // a bound instance sleeps while its callee is bottom and
        // resumes when the same function returns, or is born then if a
        // seq step's call was due a birth meanwhile; one whose dynamic
        // module load retired tears down immediately
        let was_retired = self.is_retired();
        if was_retired {
            self.clear_prepared_bind(ctx);
            ctx.apply_deferred();
            self.absent = None;
            self.set_callee(Callee::DynamicUnbound);
        } else if let Some(f) = self.callee.apply_mut() {
            let absent = self.absent.get_or_insert_with(|| {
                Box::new(Absent {
                    // a call a seq step issues is the step's: as built
                    step: super::wake::in_fresh_frame(ctx).then(|| {
                        let captured =
                            TrackedFires::new(&ctx.env, ctx.rt.cycle(), 1, |_, r| {
                                f.refs(r)
                            });
                        (SmallVec::new(), captured)
                    }),
                    unborn: None,
                })
            });
            if reborn {
                let view = ctx.event.view;
                let frame = super::wake::in_fresh_frame(ctx);
                absent.unborn = Some(Unborn { view, frame });
            } else if self.step_due && absent.unborn.is_none() {
                absent.unborn = Some(Unborn { view: View::Birth, frame: true });
            }
            absent.observe(ctx, set, instance_boundary(&*f));
            f.sleep(ctx);
            self.slept.set();
        }
        for id in set.drain(..) {
            ctx.event.variables.remove(&id);
        }
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        let arg_tag = if arg_fired || (was_retired && !self.resident.tag().is_bottom()) {
            Tag::FIRED
        } else {
            Tag::STALE.moved_if(arg_moved)
        };
        self.resident.set_bottom_as(fnode_tag.join(arg_tag))
    }

    /// Bind the definition `v` unless it is the one bound (and still live),
    /// or the one whose bind failed; true when a fresh callee was bound.
    /// Under `renew` the one bound is bound again: its instance goes and a
    /// new one is built.
    #[inline(never)]
    fn rebind(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        v: Value,
        set: &mut Published,
        renew: bool,
    ) -> bool {
        let same = match &self.callee {
            Callee::DynamicBound { def, .. } => def == &v && !self.is_retired(),
            Callee::Failed(def) => def == &v,
            Callee::Prebound { def, .. } if def == &v && !self.is_retired() => {
                let Callee::Prebound { def, apply } =
                    mem::replace(&mut self.callee, Callee::DynamicUnbound)
                else {
                    unreachable!("matched above")
                };
                self.set_callee(Callee::DynamicBound { def, apply });
                self.prime_bound(ctx, set);
                return true;
            }
            _ => false,
        };
        if same && !renew {
            return false;
        }
        let Some(lb) = v.downcast_ref::<LambdaDef>() else {
            panic!("value {v:?} is not a function")
        };
        match self.bind(ctx, v.clone(), lb, set) {
            Ok(()) => true,
            Err(e) => {
                let msg =
                    format_compact!("{}: binding the callee failed: {e:#}", self.spec);
                super::error::report_failure!(&msg);
                self.set_callee(Callee::Failed(v));
                false
            }
        }
    }
}

/// How a site's callee travels: unbound (a dynamic site before its
/// first cycle), an imaged instance of a lambda, or a builtin's own
/// image, decoded by its registered decoder over the imaged arguments.
const CALLEE_UNBOUND: u8 = 0;
const CALLEE_INSTANCE: u8 = 1;
const CALLEE_BUILTIN: u8 = 2;

impl Arg {
    fn image_encode(&self, key: &ArgKey, buf: &mut ImageBuf) -> Result<(), PackError> {
        key.encode(buf)?;
        self.id.encode(buf)?;
        opt_node_encode(self.node.as_ref(), buf)?;
        buf.put_u8(match self.stage {
            ArgStage::Given => 0,
            ArgStage::Placeholder => 1,
            ArgStage::Compiled => 2,
            ArgStage::Running => 3,
        });
        Ok(())
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<(ArgKey, Self), PackError> {
        let key = ArgKey::decode(buf)?;
        let id = BindId::decode(buf)?;
        let node = opt_node_decode(ctx, buf)?;
        let stage = match u8::decode(buf)? {
            0 => ArgStage::Given,
            1 => ArgStage::Placeholder,
            2 => ArgStage::Compiled,
            3 => ArgStage::Running,
            _ => return Err(PackError::UnknownTag),
        };
        let spec = match &node {
            Some(n) => TArc::new(n.spec().clone()),
            None => NOP.clone(),
        };
        Ok((key, Arg::new(id, node, stage, spec)))
    }
}

impl RefsSummary {
    fn of_sets(refed: &IntSet<BindId>, bound: &IntSet<BindId>) -> Self {
        let sorted = |ids: &IntSet<BindId>| {
            let mut v: Vec<BindId> = ids.iter().copied().collect();
            v.sort_unstable();
            v
        };
        RefsSummary { refed: sorted(refed), bound: sorted(bound) }
    }

    fn add_to(&self, refs: &mut Refs) {
        refs.refed.extend(self.refed.iter().copied());
        refs.bound.extend(self.bound.iter().copied());
    }
}

impl CallSite {
    fn callee_mode(&self) -> Result<u8, PackError> {
        match &self.callee {
            Callee::DynamicUnbound => Ok(CALLEE_UNBOUND),
            Callee::DynamicBound { .. } | Callee::Prebound { .. } | Callee::Failed(_) => {
                Err(PackError::Application(image::NOT_QUIESCENT))
            }
            Callee::Static { apply, .. } => match apply.view() {
                ApplyView::Lambda(_) => Ok(CALLEE_INSTANCE),
                ApplyView::BuiltIn(_) => Ok(CALLEE_BUILTIN),
                ApplyView::Opaque => Err(PackError::Application(image::NOT_IMAGED)),
            },
            Callee::Imaged { .. } => Err(PackError::Application(image::NOT_IMAGED)),
        }
    }

    /// Record what `apply`'s body reads, its callees by instance, once
    /// per instance however many sites write it.
    fn record_instance_refs(apply: &dyn Apply) -> Result<(), PackError> {
        let ApplyView::Lambda(g) = apply.view() else {
            return Err(PackError::Application(image::NOT_IMAGED));
        };
        let instance = g.instance_id();
        let known = image::encoding(|e| {
            e.ext::<image::Compiled>().instance_refs.contains_key(&instance)
        })
        .ok_or(PackError::Application(image::NOT_IMAGED))?;
        if !known {
            let mut refs = Refs::stopping_at_callees();
            apply.refs(&mut refs);
            let callees = refs.take_callees();
            let holds = refs.take_static_holds();
            let own = RefsSummary::of_sets(&refs.refed, &refs.bound);
            image::encoding(|e| {
                e.ext::<image::Compiled>()
                    .instance_refs
                    .insert(instance, InstanceRefs { own, callees, holds })
            });
        }
        Ok(())
    }

    /// Release what this site registered for an imaged tree.
    fn release_held(&self, ctx: &mut ExecCtx<'_>) {
        if let Callee::Imaged { instance, refs, reader, held: true, .. } = &self.callee {
            for id in refs.flat(*instance).refed.iter() {
                ctx.unref_reader(*id, reader.clone())
            }
        }
    }

    /// Register the reads of every imaged site in `node` that holds none:
    /// the sites a just decoded instance's first update left imaged.
    fn hold_imaged(ctx: &mut ExecCtx<'_>, node: &mut Node) {
        ensure_sufficient(|| {
            if let Some(site) =
                node.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
                && let Callee::Imaged { instance, refs, reader, held, .. } =
                    &mut site.callee
                && !*held
            {
                for id in refs.flat(*instance).refed.iter() {
                    ctx.record_reader(*id, reader.clone())
                }
                *held = true;
            }
            node.for_each_child_mut(&mut |c| Self::hold_imaged(ctx, c))
        })
    }

    /// Decode the instance the image holds for this site and bind it.
    #[cold]
    #[inline(never)]
    fn materialize(&mut self, ctx: &mut ExecCtx<'_>) -> Result<()> {
        let Callee::Imaged { instance, .. } = &self.callee else { return Ok(()) };
        let instance = *instance;
        let shared =
            ctx.image_decoder.get().cloned().ok_or_else(|| {
                anyhow!("no image to decode instance {instance:?} from")
            })?;
        let mut dec = shared.lock();
        let mark = ctx.fusion.restored_mark();
        let at = dec
            .ext_ref::<image::Restored>()
            .and_then(|r| r.instances.get(&instance).copied());
        let decoded = match at {
            None => Err(anyhow!("instance {instance:?} is not in the image")),
            Some(at) => {
                let image = dec.image().clone();
                let outer =
                    mem::replace(&mut dec.ext::<image::Restored>().materializing, true);
                let decoded = image::DecodeImage::with(&mut dec, || {
                    let Some(mut sub) = image.get(at as usize..) else {
                        bail!("instance {instance:?} at {at} is past the image")
                    };
                    let gxl = GXLambda::image_decode(ctx, &mut sub)
                        .map_err(|e| anyhow!("instance {instance:?} at {at}: {e:?}"))?;
                    Ok(gxl)
                });
                dec.ext::<image::Restored>().materializing = outer;
                decoded
            }
        };
        drop(dec);
        // an instance whose arity mismatches or whose kernels do not install
        // is deleted, not dropped (after releasing `dec` so lazy spec/shared
        // decode inside `delete` cannot self-deadlock)

        // XCR gemini for gemini: [bug/high] `CallSite::materialize` holds `dec =
        // shared.lock()` (a non-reentrant `parking_lot::Mutex<ImageDecoder>`) across
        // `ctx.fusion.install_restored()` and its error-path `Apply::delete(&mut g,
        // ctx)`, after `DecodeImage::with` has already cleared the thread-local
        // decoder. `Node::delete` reads `self.0.spec().id` on every node in the body
        // (`Block`, `Bind`, `Lambda`, and `Module` hold `image::LazySpec`, whose
        // `Deref` calls `decode_lazy_with` -> `decoder.lock()`) and `Lambda::delete`
        // also calls `def.shared.get()` -> `decoder.lock()`, permanently
        // self-deadlocking the runtime thread on any install failure (corrupt deferred
        // kernel relocation or JIT arena OOM) instead of falling back to fresh
        // resolution. Drop `dec` immediately after restoring `materializing` (matching
        // `ExecCtx::decode_registration`) before calling `install_restored()` or
        // `Apply::delete`, and cleanly delete `gxl` on arity mismatch after dropping
        // `dec`. probe: design/review-2026-12-12/repro/c-image-materialize-deadlock.py
        // (c-image-01)
        // 2026-12-13 gemini: Dropped ImageDecoder mutex guard before arity check,
        // fusion.install_restored(), and Apply::delete in CallSite::materialize so
        // lazy spec/body_shared decode during delete cannot self-deadlock. Pin:
        // graphix-compiler
        // node::callsite::tests::materialize_arity_mismatch_drops_decoder_lock_before_delete.
        let decoded = decoded.and_then(|mut g| {
            if g.args().len() != self.arg_refs.len() {
                let got = g.args().len();
                Apply::delete(&mut g, ctx);
                bail!(
                    "instance {instance:?} arity {got} != site args {}",
                    self.arg_refs.len()
                );
            }
            match ctx.fusion.install_restored() {
                Ok(()) => Ok(g),
                Err(e) => {
                    Apply::delete(&mut g, ctx);
                    Err(e)
                }
            }
        });
        if decoded.is_err() {
            ctx.fusion.forget_restored_since(mark);
        }
        let apply: Box<dyn Apply> = match decoded {
            Ok(g) => {
                ctx.apply_deferred();
                self.release_held(ctx);
                Box::new(g)
            }
            Err(e) => {
                ctx.drop_deferred();
                return Err(e);
            }
        };
        let Callee::Imaged { first_update, .. } =
            mem::replace(&mut self.callee, Callee::DynamicUnbound)
        else {
            unreachable!()
        };
        self.set_callee(Callee::to_static(apply, first_update));
        ctx.control.rebuilt();
        Ok(())
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = TArc::new(Expr::decode(buf)?);
        let ftype = Option::<FnType>::decode(buf)?;
        let rtype = Type::decode(buf)?;
        let fnode = decode_node(ctx, buf)?;
        let n = crate::image::count_decode(buf)?;
        let mut args = ArgMap::with_capacity_and_hasher(
            crate::image::prealloc(n),
            Default::default(),
        );
        for _ in 0..n {
            let (key, arg) = Arg::image_decode(ctx, buf)?;
            args.insert(key, arg);
        }
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        let mut imaged = None;
        let (arg_refs, callee) = match buf.get_u8() {
            CALLEE_UNBOUND => (Vec::new(), Callee::DynamicUnbound),
            CALLEE_INSTANCE => {
                let arg_refs = decode_nodes(ctx, buf)?;
                let callee = match bool::decode(buf)? {
                    false => {
                        let gxl = GXLambda::image_decode(ctx, buf)?;
                        if arg_refs.len() != gxl.args().len() {
                            return Err(PackError::InvalidFormat);
                        }
                        let apply: Box<dyn Apply> = Box::new(gxl);
                        Callee::to_static(apply, bool::decode(buf)?)
                    }
                    true => {
                        let instance = LambdaInstanceId::decode(buf)?;
                        let first_update = bool::decode(buf)?;
                        let table = image::decoding(|d| {
                            d.ext::<image::Restored>().instance_refs.clone()
                        })
                        .ok_or(PackError::Application(image::NOT_IMAGED))?;
                        let refs = ImagedRefs { table, flat: OnceLock::new() };
                        imaged = Some((instance, first_update, refs));
                        Callee::DynamicUnbound
                    }
                };
                (arg_refs, callee)
            }
            CALLEE_BUILTIN => {
                let arg_refs = decode_nodes(ctx, buf)?;
                let apply: Box<dyn Apply> =
                    Box::new(BuiltInLambda::image_decode(ctx, &arg_refs, buf)?);
                (arg_refs, Callee::to_static(apply, bool::decode(buf)?))
            }
            _ => return Err(PackError::UnknownTag),
        };
        let static_target = Option::<StaticCallTarget>::decode(buf)?;
        let recursive_edge = bool::decode(buf)?;
        let kind = SiteKind::of_image(u8::decode(buf)?)?;
        let flags = image::flags_decode(buf)?;
        let scope = image::scope_decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let fork = ForkSite::image_decode(buf)?;
        let n = crate::image::count_decode(buf)?;
        let mut held: SmallVec<[BindId; 1]> =
            SmallVec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            held.push(BindId::decode(buf)?);
        }
        let mut site =
            Self::unbound(spec, ftype, rtype, fnode, args, scope, flags, top_id);
        site.fork = fork;
        site.kind = kind;
        held.into_iter().for_each(|id| site.hold_static(ctx, id));
        site.arg_refs = arg_refs;
        site.callee = match imaged {
            None => callee,
            Some((instance, first_update, refs)) => {
                let held = !image::decoding(|d| d.ext::<image::Restored>().materializing)
                    .unwrap_or(false);
                // a plain reader: the held reads only mark the site's boundary, and
                // the body decodes at the site's first update, the instance's birth,
                // which reads every standing value, so no late fire is owed
                let reader = ctx.reader(top_id);
                Callee::Imaged { instance, first_update, refs, reader, held }
            }
        };
        site.static_target = static_target;
        site.recursive_edge = AtomicBool::new(recursive_edge);
        // an imaged callee's reads schedule this site's boundary before its
        // body decodes, as a cold compile's registrations do; the site holds
        // them until the body decodes and registers its own (recorded, so a
        // failed read unwinds them)
        // and holds what its tree binds statically for as long as it lives:
        // an imaged site inside a decoding instance is under one that does
        if let Callee::Imaged { instance, refs, reader, held: true, .. } = &site.callee {
            for id in refs.flat(*instance).refed.iter() {
                ctx.record_reader(*id, reader.clone())
            }
            refs.reach(*instance, &mut |r| {
                site.static_holds
                    .extend(r.holds.iter().map(|(id, call)| ctx.hold_static(*id, call)))
            });
        }
        Ok(Node::new(CallNode::Call(site)))
    }
}

/// A call site as a node: the call, or, once its check lowered it (a
/// trait call over a union self, a self never produced), the node that
/// stands for it, with no call parts left to reach.
#[derive(Debug)]
pub(crate) enum CallNode {
    Call(CallSite),
    /// The call's lowering, under the call's own spec: errors and the
    /// attribute walk name the user's call.
    Lowered(Node, TArc<Expr>),
}

impl CallNode {
    /// The call, unless it was lowered.
    pub(crate) fn call_mut(&mut self) -> Option<&mut CallSite> {
        match self {
            Self::Call(c) => Some(c),
            Self::Lowered(..) => None,
        }
    }
}

impl Update for CallNode {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        match self {
            Self::Call(c) => {
                c.args.values().filter_map(|a| a.node.as_ref()).for_each(&mut *f);
                f(&c.fnode)
            }
            Self::Lowered(n, _) => n.for_each_child(f),
        }
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        match self {
            Self::Call(c) => {
                c.args.values_mut().filter_map(|a| a.node.as_mut()).for_each(&mut *f);
                f(&mut c.fnode)
            }
            Self::Lowered(n, _) => n.for_each_child_mut(f),
        }
    }

    /// A lowered call is imaged as its lowering, which decodes as itself.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        match self {
            Self::Call(c) => c.image_encode(buf),
            Self::Lowered(n, _) => n.image_encode(buf),
        }
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        match self {
            Self::Call(c) => c.update(ctx),
            Self::Lowered(n, _) => n.update(ctx),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Call(c) => c.delete(ctx),
            Self::Lowered(n, _) => n.delete(ctx),
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Call(c) => c.sleep(ctx),
            Self::Lowered(n, _) => n.sleep(ctx),
        }
    }

    fn typ(&self) -> &Type {
        match self {
            Self::Call(c) => c.typ(),
            Self::Lowered(n, _) => n.typ(),
        }
    }

    fn spec(&self) -> &Expr {
        match self {
            Self::Call(c) => c.spec(),
            Self::Lowered(_, spec) => spec,
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        match self {
            Self::Call(c) => c.typecheck0(ctx),
            Self::Lowered(n, _) => n.typecheck0(ctx),
        }
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        match self {
            Self::Call(c) => c.typecheck0_instance(ctx, types),
            // a lowering is built by elaboration: no table types it
            Self::Lowered(n, _) => n.typecheck0(ctx),
        }
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        match self {
            Self::Call(c) => {
                if let Some(lowered) = c.typecheck1(ctx)? {
                    let spec = c.spec.clone();
                    *self = Self::Lowered(lowered, spec);
                }
                Ok(())
            }
            Self::Lowered(n, _) => n.typecheck1(ctx),
        }
    }

    fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Call(c) => c.refs(refs),
            Self::Lowered(n, _) => n.refs(refs),
        }
    }

    fn view(&self) -> NodeView<'_> {
        match self {
            Self::Call(c) => c.view(),
            Self::Lowered(n, _) => n.view(),
        }
    }

    fn standing(&self) -> Option<&TagValue> {
        match self {
            Self::Call(c) => Some(&c.resident),
            Self::Lowered(n, _) => n.standing(),
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        match self {
            Self::Call(c) => c.fuse(ctx),
            Self::Lowered(n, _) => n.fuse(ctx),
        }
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        match self {
            Self::Call(c) => c.emit_clif(cx),
            Self::Lowered(n, _) => n.emit_clif(cx),
        }
    }
}

impl CallSite {
    /// The argument this call passes for the parameter the walk seeks,
    /// where its function's instance binds it.
    fn passes(&self, refs: &Refs) -> Option<&Arg> {
        if !refs.seeks_binding() {
            return None;
        }
        let ApplyView::Lambda(g) = self.callee.apply()?.view() else { return None };
        let NodeView::Ref(passed) =
            self.arg_refs.get(g.param(|id| refs.seeks(id))?)?.view()
        else {
            return None;
        };
        self.args.values().find(|a| a.id == passed.id)
    }

    /// Why the call has no value: an argument has none, it has not been
    /// made, the function's body has none, or a builtin has not answered.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        if explain::valued(&self.resident) {
            return;
        }
        let mut parts = Vec::new();
        cx.explain(&self.fnode, &mut parts);
        for a in self.args.values() {
            cx.param(a.id);
            if let Some(n) = &a.node {
                cx.explain(n, &mut parts)
            }
        }
        let called = match self.callee.apply().map(|f| f.view()) {
            None => Reached::Nothing,
            Some(ApplyView::BuiltIn(_) | ApplyView::Opaque) => Reached::BuiltIn,
            Some(ApplyView::Lambda(g)) => {
                if cx.enter_call() {
                    g.explain(cx, &mut parts)
                }
                Reached::Function
            }
        };
        let note = Note::Call { called, fresh: self.is_fresh(), awaits: self.is_await() };
        let spec = TArc::new((*self.spec).clone());
        out.push(Because::Of { spec, note, parts })
    }
}

/// The call's half of [`CallNode`]'s `Update`.
impl CallSite {
    pub(crate) fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.step_due {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        let mode = self.callee_mode()?;
        put_tag(NodeTag::CallSite, buf);
        self.spec.encode(buf)?;
        self.ftype.encode(buf)?;
        self.rtype.encode(buf)?;
        self.fnode.image_encode(buf)?;
        encode_varint(self.args.len() as u64, buf);
        for (k, a) in self.args.iter() {
            a.image_encode(k, buf)?;
        }
        buf.put_u8(mode);
        match (&self.callee, mode) {
            (Callee::Static { apply, first_update }, CALLEE_INSTANCE) => {
                encode_nodes(&self.arg_refs, buf)?;
                let deferred =
                    image::encoding(|e| e.ext::<image::Compiled>().defer_instances)
                        .unwrap_or(false);
                deferred.encode(buf)?;
                if deferred {
                    let ApplyView::Lambda(g) = apply.view() else {
                        return Err(PackError::Application(image::NOT_IMAGED));
                    };
                    let instance = g.instance_id();
                    instance.encode(buf)?;
                    first_update.encode(buf)?;
                    Self::record_instance_refs(&**apply)?;
                    // The session borrows every node it encodes for its
                    // whole length; the heap is written before it ends.
                    let body: &'static dyn Apply =
                        unsafe { mem::transmute::<&dyn Apply, _>(&**apply) };
                    image::encoding(|e| {
                        e.ext::<image::Compiled>()
                            .deferred
                            .push((instance, Box::new(move |buf| body.image_encode(buf))))
                    });
                } else {
                    apply.image_encode(buf)?;
                    first_update.encode(buf)?;
                }
            }
            (Callee::Static { apply, first_update }, CALLEE_BUILTIN) => {
                encode_nodes(&self.arg_refs, buf)?;
                apply.image_encode(buf)?;
                first_update.encode(buf)?;
            }
            _ => (),
        }
        self.static_target.encode(buf)?;
        self.recursive_edge.load(Relaxed).encode(buf)?;
        buf.put_u8(self.kind.image());
        image::flags_encode(self.flags, buf)?;
        image::scope_encode(&self.scope, buf)?;
        self.top_id.encode(buf)?;
        self.fork.image_encode(buf)?;
        encode_varint(self.static_holds.len() as u64, buf);
        self.static_holds.iter().try_for_each(|h| h.id.encode(buf))
    }

    pub(crate) fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.update_call(ctx)
    }

    pub(crate) fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(watches) = self.load_watch.take() {
            for watch in watches.into_iter() {
                ctx.unref_reader(watch.load.reload_var(), watch.reader);
            }
        }
        self.release_held(ctx);
        self.callee_refs.take();
        if let Some(mut f) = self.callee.take_apply() {
            f.delete(ctx)
        }
        self.fnode.delete(ctx);
        for arg in self.args.values_mut() {
            ctx.rt.store_release(&arg.id);
            if let Some(ref mut n) = arg.node {
                n.delete(ctx);
            }
        }
        for n in &mut self.arg_refs {
            n.delete(ctx);
        }
    }

    pub(crate) fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.step_due = false;
        // A recursive edge deselected by a shrink deletes its callee, so
        // re-reaching this depth binds a fresh activation. A static callee
        // that has never been dispatched is not slept, matching an imaged
        // callee that decodes fresh on first dispatch.
        if super::in_deselected_arm() {
            self.callee_refs.take();
        }
        // XCR gemini for gemini: [bug/high] Deselected recursive-edge teardown in
        // `CallSite::sleep` only calls `self.callee.take_apply()` and deletes the
        // `Apply`, leaving companion bound state behind on a `Callee::DynamicUnbound`
        // site: (1) `ArgStage::Running` compiled defaults in `self.args` and
        // `self.arg_refs` survive and are updated by `update_args` on wake before
        // `rebind` runs (firing stale effects or running while `fnode` is bottom);
        // (2) stale `self.absent` survives sleep and sets `returned = true` after
        // `rebind`, spuriously retagging the result `.fresh()` and clearing `step_due`;
        // (3) stale `self.load_watch` keeps `reload_var` readers and `is_retired()`
        // live on an unbound site; (4) `analysis::mark_recursion` marks mutual-recursion
        // `Callee::Static` edges recursive too, so `take_apply()` flips them to
        // `DynamicUnbound` while leaving `self.static_target` (making `shares_instance()`
        // true) and `self.static_holds` behind. Fix: tear down via
        // `self.clear_prepared_bind(ctx); ctx.apply_deferred(); self.absent = None;`
        // (plus clearing dynamic `static_holds`), matching `update_bottom_callee`. (nc-06)
        // 2026-12-10 gemini: Tore down deselected recursive edges in CallSite::sleep
        // (excluding Callee::Imaged) via clear_prepared_bind, apply_deferred, clearing
        // absent/static_target/static_holds, and setting Callee::DynamicUnbound;
        // regression tests:
        // node::callsite::test::deselected_recursive_edge_sleep_clears_bound_state and
        // lang::orphans::deselected_mutual_recursion_with_default_reenters_cleanly
        // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] The `nc-06` fix
        // excluded `Callee::Imaged` from deselected recursive-edge teardown in
        // `CallSite::sleep`, but did not exclude `Callee::Static { first_update: true, ..
        // }` or `Callee::Prebound { .. }`, even though the `else if` immediately below
        // treats them identically as never-dispatched callees. On a cold run, deselecting
        // an outer arm before an inner mutually-recursive static callee has ever run tears
        // it down to `Callee::DynamicUnbound` and discards its static specialization over
        // enclosing `fn_param_args` callbacks, whereas on a warm image `Callee::Imaged`
        // survives sleep and later materializes the fused static instance, causing
        // cold-vs-warm and `interp != jit` divergence (`Jit/cold` fails `#[native]`
        // binding while `Jit/warm` and `Interp` succeed). Exclude `Callee::Static {
        // first_update: true, .. } | Callee::Prebound { .. }` alongside `Callee::Imaged {
        // .. }` in the teardown guard. probe:
        // design/review-2026-12-12/repro/c-callsite-sleep-unrun-rec-cold-warm.gx
        // 2026-12-14 gemini: Preserve unrun mutually recursive static callees across sleep
        // teardown; pin
        // lang::cr_w2b::nc_06_unrun_mutually_recursive_static_callee_survives_sleep
        if super::in_deselected_arm()
            && self.is_recursive_edge()
            && !matches!(
                self.callee,
                Callee::Imaged { .. }
                    | Callee::Static { first_update: true, .. }
                    | Callee::Prebound { .. }
            )
        {
            self.clear_prepared_bind(ctx);
            ctx.apply_deferred();
            self.absent = None;
            self.static_target = None;
            self.static_holds.clear();
            self.set_callee(Callee::DynamicUnbound);
        } else if !matches!(
            self.callee,
            Callee::Static { first_update: true, .. } | Callee::Prebound { .. }
        ) && let Some(f) = self.callee.apply_mut()
        {
            f.sleep(ctx)
        }
        self.fnode.sleep(ctx);
        for arg in self.args.values_mut() {
            if let Some(ref mut n) = arg.node {
                n.sleep(ctx);
            }
        }
        for n in &mut self.arg_refs {
            n.sleep(ctx);
        }
    }

    pub(crate) fn typ(&self) -> &Type {
        &self.rtype
    }

    pub(crate) fn spec(&self) -> &Expr {
        &self.spec
    }

    /// Where the callee is a method of a trait whose `self` is a
    /// constructor (`self<'a>`): its name, the method as each
    /// implementation types it, and which positional argument is the
    /// receiver.
    fn constructor_method(
        &self,
        ctx: &CompileCtx,
    ) -> Option<(TraitMethodRef, ArcStr, GcSlice<Type>, usize)> {
        let NodeView::Ref(r) = self.fnode.view() else { return None };
        let method = *ctx.env.trait_methods.get(&r.id)?;
        let def = ctx.env.trait_def(method.trait_id).filter(|d| d.hole)?;
        let m = def.methods.get(method.index)?;
        let sig = Type::Fn(m.typ.clone());
        let impls = ctx.env.impls_of(def.id);
        let typings = impls
            .iter()
            .flat_map(|l| l.iter())
            .map(|im| bounds::method_typing(&sig, &im.target));
        // last, as the trait declares it: a receiver whose constructor is
        // a variable held to the trait is any implementor's
        let typings = typings.chain(std::iter::once(sig.clone()));
        let before = &m.typ.args[..m.self_index.unwrap_or(0)];
        let receiver = before.iter().filter(|a| a.is_positional()).count();
        let name = format_compact!("{}::{}", def.name, m.name);
        Some((method, name.as_str().into(), typings.collect(), receiver))
    }

    /// The copy of a generic binding's scheme this site's function read
    /// took, which the check fixed ([`CallSite::copies`]).
    pub(crate) fn copies(&self) -> Option<&AHashMap<usize, TVar>> {
        self.copies.as_deref()
    }

    /// A call of a trait method that leaves out labels the trait gives
    /// defaults: the receiver's implementation passes its own, as its
    /// parameter's type ([`Use::Defaults`]), on the receiver's type.
    fn method_defaults(
        &self,
        ctx: &CompileCtx,
        ft: &FnType,
        args: &[bounds::Arg],
    ) -> Option<(Type, Use)> {
        let NodeView::Ref(r) = self.fnode.view() else { return None };
        let method = *ctx.env.trait_methods.get(&r.id)?;
        let def = ctx.env.trait_def(method.trait_id)?;
        let m = def.methods.get(method.index)?;
        let before = &m.typ.args[..m.self_index?];
        let receiver = before.iter().filter(|a| a.is_positional()).count();
        let of = args.iter().filter(|(l, _)| l.is_none()).nth(receiver)?.1.clone();
        let left = ft.args.iter().filter_map(|a| match &a.kind {
            FnArgKind::Labeled { name, default: Some(_) }
                if !args.iter().any(|(l, _)| l.as_ref() == Some(name)) =>
            {
                Some((name.clone(), a.typ.clone()))
            }
            _ => None,
        });
        let labels: SmallVec<[(ArcStr, Type); 1]> = left.collect();
        if labels.is_empty() {
            return None;
        }
        let name = m.name.clone();
        Some((of, Use::Defaults { method, name, labels, level: current_level() }))
    }

    /// The positional index of the slot callback when this call targets a
    /// collection intrinsic directly (`Map` -> 1, `Fold` -> 2).
    fn collection_callback_pos(&self, ctx: &CompileCtx) -> Option<usize> {
        let NodeView::Ref(r) = self.fnode.view() else { return None };
        if ctx.var_written(r.id) {
            return None;
        }
        let def = ctx.bind_to_lambda.get(&r.id)?.downcast_ref::<LambdaDef>()?;
        match &def.origin {
            DefOrigin::Source { kind: DefKind::Collection(intrinsic), .. } => {
                match intrinsic {
                    CollectionIntrinsic::Map(_, _) => Some(1),
                    CollectionIntrinsic::Fold(_) => Some(2),
                }
            }
            _ => None,
        }
    }

    /// The check by bounds: each written argument is checked in the order
    /// written, then fits its parameter where the callee's type is decided
    /// here; a callee that is not is used as a function of these
    /// arguments, or waits as a call for the type that reaches it.
    /// `in_program`: the call is the program's, not one the build makes,
    /// which no catch it could be warned of covers.
    fn check_by_bounds(&mut self, ctx: &mut CompileCtx, in_program: bool) -> Result<()> {
        let cb_pos = self.collection_callback_pos(ctx);
        let mut source_non_const = false;
        let mut args: SmallVec<[bounds::Arg; 4]> = SmallVec::new();
        for (key, arg) in self.args.iter_mut() {
            let (ArgStage::Given, Some(n)) = (arg.stage, arg.node.as_mut()) else {
                continue;
            };
            let checked = if source_non_const
                && cb_pos.is_some_and(|p| *key == ArgKey::Positional(p))
                && let Some(id) = lambda_expr_id(n)
            {
                super::select::with_slot_callback(id, || n.typecheck0(ctx))
            } else {
                n.typecheck0(ctx)
            };
            wrap!(n, checked)?;
            if cb_pos.is_some() && *key == ArgKey::Positional(0) {
                source_non_const = !source_is_constant(ctx, n);
            }
            let label = match key {
                ArgKey::Named(name) => Some(name.clone()),
                ArgKey::Positional(_) => None,
            };
            args.push((label, n.typ().clone()))
        }
        // a builtin may ask more of its arguments than its signature says
        if let Some(check) = static_builtin(ctx, self).and_then(|n| ctx.builtin_check(n))
        {
            let types: SmallVec<[Type; 4]> =
                args.iter().map(|(_, t)| t.clone()).collect();
            check(&ctx.env, &types).map_err(|e| e.at(&*self.spec))?
        }
        // a callee written in place (a lambda, a block that gives one) is
        // its definition's scheme: the call is one use of it, as a call by
        // name is, and takes what the definition left to its instances
        let callee = bounds::instantiate(self.fnode.typ(), current_level());
        let handler = self.scope.dynamic.handler();
        // what the site uses its callee as: a function of the arguments
        // written. Where the callee's own type is not decided here it is
        // the site's signature, which the bind fits the callee to.
        let used = |throws: Type| FnType {
            args: GcSlice::from_iter(args.iter().map(|(label, typ)| FnArgType {
                kind: match label {
                    Some(name) => {
                        FnArgKind::Labeled { name: name.clone(), default: None }
                    }
                    None => FnArgKind::Positional { name: None },
                },
                typ: typ.clone(),
            })),
            vargs: None,
            rtype: self.rtype.clone(),
            throws,
            explicit_throws: false,
            quantifiers: TArc::from_iter([]),
            lambda_ids: Default::default(),
        };
        // XCR gemini for gemini: [bug/high] `CallSite::check_by_bounds` reads `b.typ`
        // directly from `ctx.env.by_id` without honoring `handler.sealed()`, unlike
        // `join_raised` in `node::error` which extracts the sealed written constraint
        // from `cell_above()`. In the unreached fn-parameter branch
        // (`Type::Fn(used).check_contains`), this places the catch binder's raw `TVar`
        // into the enclosing lambda's inferred parameter type, generalizing `e` as a
        // type parameter instead of fixing it to its written type and refusing valid
        // programs such as `|h| { catch(e: Error<Any>) e?; h(0) }` with "the type of
        // the operand of ? or $ is not known here: annotate it" (while annotating `h`
        // passes). Share a helper with `join_raised` that returns the sealed written
        // type when `handler.sealed()` is set and use it for `raised`. probe:
        // design/review-2026-12-12/repro/c-callsite-sealed-catch-param.gx
        // (c-callsite-06)
        // 2026-12-14 gemini: CallSite::check_by_bounds resolves sealed catch handlers
        // in unannotated fn params; pin
        // lang::cr_w2b::c_callsite_06_sealed_catch_in_unannotated_fn_param
        let raised = handler
            .as_ref()
            .and_then(|h| super::error::handler_target_type(&ctx.env, h))
            .unwrap_or_else(Type::empty_tvar);
        // XCR gemini for gemini: [bug/high] Constructor trait calls with omitted optional
        // labels fail elaboration or dispatch to the wrong impl (`typecheck0` accepts,
        // `typecheck1` refuses/misdispatches). Because Graphix requires labeled params
        // before positional ones (`LABELED_FIRST`), any constructor trait method with an
        // optional label has `m.self_index >= 1` (e.g. `val m: fn(#k: i64 = 0, self<'a>)
        // -> self<'a>`). `CallSite::check_by_bounds` sets `self.ftype` via `used()` in
        // written arg order with omitted labels absent, but `CallSite::resolve_trait_call`
        // indexes `ftype.args` (and rewrites the receiver slot) with formal `m.self_index`,
        // failing with `called without its self argument` or picking the next positional
        // argument as the receiver. Returning early here also skips
        // `CallSite::method_defaults` (`Use::Defaults`) and `Pending::Raise`
        // (`WarnUnhandled`). Fix: in `CallSite::resolve_trait_call`, locate the receiver
        // in `ftype.args` by positional offset rather than formal `m.self_index`, and run
        // `method_defaults` and `Pending::Raise` in this constructor-method branch. (nc-02)
        // 2026-12-10 gemini: Located constructor trait receivers by positional offset in
        // CallSite::resolve_trait_call, ran method_defaults and Pending::Raise in
        // CallSite::check_by_bounds's constructor-method branch, and populated/split
        // constructor impl defaults in constructor_method and bounds::Use::Defaults;
        // regression tests:
        // lang::traits::{constructor_trait_omitted_optional_label_sole_positional_self,
        // constructor_trait_omitted_optional_label_with_extra_positional,
        // constructor_trait_omitted_optional_label_checks_impl_default,
        // constructor_trait_unhandled_throws_warns}
        // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] The `nc-02` fix in
        // `CallSite::check_by_bounds` calls `method_defaults` with `callee`'s `ft`, which
        // is a separate instantiation of the trait signature never passed to `Use::Method`
        // (since `Solving::apply` instantiates `typings` freshly). The
        // `Use::Defaults.labels` slots therefore hold orphaned, unconstrained `TVar`s
        // disconnected from `args` and `self.rtype`; when a generic caller `|c: T<'a>, y:
        // 'z| T::m(c, y)` replays `Use::Defaults` at a concrete call site, the impl's
        // default type constrains only the orphaned `TVar`, so `--check` accepts ill-typed
        // calls that elaboration refuses. Wire `Use::Defaults` to the same signature/type
        // variables that `Use::Method` relates, or check impl defaults directly when
        // `Use::Method` resolves an impl. probe:
        // design/review-2026-12-12/repro/x-xcr-calls-traits-nc02-ctor-trait-defaults-disconnected.gx
        // 2026-12-14 gemini: Check constructor trait omitted optional defaults against impl
        // defaults; pin lang::cr_w2b::nc_02_ctor_trait_generic_caller_impl_default_refused
        if let Some((method, name, typings, receiver)) = self.constructor_method(ctx) {
            // the receiver's type says which implementation types the call
            let positional = args.iter().enumerate().filter(|(_, a)| a.0.is_none());
            let Some((at, of)) = positional.map(|(i, a)| (i, a.1.clone())).nth(receiver)
            else {
                bailat!(self.spec, "{name} is called without its receiver")
            };
            if self.ftype.is_none() {
                self.ftype = Some(Gc::new(used(raised.clone())))
            }
            let call = Use::Method {
                method,
                name,
                typings,
                receiver,
                at,
                args: args.clone(),
                out: self.rtype.clone(),
                throws: raised.clone(),
                level: current_level(),
            };
            wrap!(self, solving(|s| s.watch(&ctx.env, &of, call)))?;
            if handler.is_none()
                && in_program
                && self.flags.contains(CFlag::WarnUnhandled)
            {
                ctx.pending_names.push(crate::Pending::Raise {
                    raised,
                    at: (*self.spec).clone(),
                    callee: Some(self.fnode.spec().clone()),
                    flags: self.flags,
                })
            }
            return Ok(());
        }
        match &callee.with_deref(|t| t.cloned()) {
            Some(Type::Fn(ft)) => {
                if self.ftype.is_none() {
                    fill_omitted(&mut self.args, ft)?;
                    self.ftype = Some(ft.clone())
                }
                // a refused argument is placed at what the call passed
                let given: SmallVec<[&Expr; 4]> = self
                    .args
                    .iter()
                    .filter_map(|(_, a)| match (a.stage, a.node.as_ref()) {
                        (ArgStage::Given, Some(n)) => Some(n.spec()),
                        _ => None,
                    })
                    .collect();
                let mut at = |i: usize, e: anyhow::Error| match given.get(i) {
                    Some(spec) => e.at(spec),
                    None => e,
                };
                wrap!(
                    self,
                    solving(|s| s.call_at(&ctx.env, ft, &args, &self.rtype, &mut at))
                )?;
                if let Some((of, defaults)) = self.method_defaults(ctx, ft, &args) {
                    wrap!(self, solving(|s| s.watch(&ctx.env, &of, defaults)))?
                }
                match handler {
                    Some(h) => wrap!(self, join_raised(&ctx.env, &h, &ft.throws)),
                    None => {
                        if in_program && self.flags.contains(CFlag::WarnUnhandled) {
                            ctx.pending_names.push(crate::Pending::Raise {
                                raised: ft.throws.clone(),
                                at: (*self.spec).clone(),
                                callee: Some(self.fnode.spec().clone()),
                                flags: self.flags,
                            })
                        }
                        Ok(())
                    }
                }
            }
            // a callee nothing has reached (a parameter) takes its type from
            // the call, where a function type can say it
            None if args.iter().all(|(label, _)| label.is_none())
                && !bounds::reached(&callee) =>
            {
                let used = Gc::new(used(raised));
                if self.ftype.is_none() {
                    self.ftype = Some(used.clone())
                }
                wrap!(self, Type::Fn(used).check_contains(&ctx.env, &callee))
            }
            // every function that reaches the callee is called as written
            _ => {
                if self.ftype.is_none() {
                    self.ftype = Some(Gc::new(used(raised.clone())))
                }
                let call = Use::Call { args, out: self.rtype.clone(), throws: raised };
                wrap!(self, solving(|s| s.watch(&ctx.env, &callee, call)))
            }
        }
    }

    pub(crate) fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        // a call the build makes (a collection's callback, a lowering) is
        // checked as a program's are, in a check of its own
        let check = bounds::Check::begin();
        self.note_kept_view(ctx);
        if let Some(r) = self.fnode.downcast_mut::<super::bind::Ref>() {
            self.copies = wrap!(self.fnode, r.copy_scheme(ctx, false))?.map(TArc::new);
        }
        wrap!(self.fnode, self.fnode.typecheck0(ctx))?;
        self.check_by_bounds(ctx, !check.began())?;
        check.end(&ctx.env)
    }

    pub(crate) fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        self.note_kept_view(ctx);
        self.copies = types.call_copies(self.spec.id).map(TArc::new);
        let ftype = match self.ftype.is_none() {
            true => types.ftype(self.spec.id),
            false => None,
        };
        let Some(ftype) = ftype else {
            if self.ftype.is_none() {
                super::lambda::elab_audit::fallback(&self.spec);
            }
            return self.typecheck0(ctx);
        };
        wrap!(self.fnode, self.fnode.typecheck0_instance(ctx, types))?;
        fill_omitted(&mut self.args, &ftype)?;
        for (farg, key) in ftype.args.iter().zip(ArgKey::of_formals(&ftype.args)) {
            if let Some(n) = self.args.get_mut(&key).and_then(|a| a.node.as_mut()) {
                wrap!(n, n.typecheck0_instance(ctx, types))?;
                // a callback formal's other cells (its return) are decided
                // here, in the instance's task, not by its elaboration
                if farg.typ.is_function(&ctx.env) {
                    wrap!(n, farg.typ.check_contains(&ctx.env, n.typ()))?;
                }
            }
        }
        if ftype.vargs.is_some() {
            let positional = ftype.args.iter().filter(|a| a.is_positional()).count();
            for key in ArgKey::variadic(positional) {
                let Some(arg) = self.args.get_mut(&key) else { break };
                if let Some(n) = arg.node.as_mut() {
                    wrap!(n, n.typecheck0_instance(ctx, types))?;
                }
            }
        }
        if !types.settle(ctx, &self.spec, &self.rtype)? {
            wrap!(self.fnode, self.rtype.check_contains(&ctx.env, &ftype.rtype))?;
        }
        self.ftype = Some(Gc::new(ftype));
        Ok(())
    }

    /// Second pass: after the subtrees, drive `Apply::typecheck1` for every
    /// lambda dispatchable here (the callee and each fn-typed callback). A
    /// trait call it resolves may lower to another node, which then
    /// stands for the call.
    pub(crate) fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        wrap!(self.fnode, self.fnode.typecheck1(ctx))?;
        for arg in self.args.values_mut() {
            if let Some(n) = arg.node.as_mut() {
                wrap!(n, n.typecheck1(ctx))?;
            }
        }
        if self.ftype.is_none() {
            return Ok(None);
        }
        self.typecheck1_resolve(ctx)
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        if let Some(arg) = self.passes(refs) {
            let because = arg.node.as_ref().map(Explain::of).unwrap_or_default();
            let spec = TArc::new((*self.spec).clone());
            refs.sought(spec, BoundBy::Param, None, because, |r| {
                if let Some(n) = &arg.node {
                    n.refs(r)
                }
            })
        }
        if !refs.skip_callees {
            if let Some(fun) = self.callee.apply() {
                match (fun.view(), refs.callees.as_mut()) {
                    (ApplyView::Lambda(g), Some(callees)) => {
                        callees.push(g.instance_id())
                    }
                    (ApplyView::Lambda(_), None)
                        if super::wake::external_refs()
                            && refs.seek.is_none()
                            && refs.static_holds.is_none()
                            && refs.holders.is_none() =>
                    {
                        let free =
                            self.callee_refs.get_or_init(|| collect_callee_refs(fun));
                        refs.refed.extend(free.iter().copied());
                    }
                    _ => {
                        refs.enter_call(&self.spec);
                        fun.refs(refs);
                        refs.leave_call()
                    }
                }
            }
            if let Callee::Imaged { instance, refs: imaged, .. } = &self.callee {
                imaged.flat(*instance).add_to(refs);
            }
        }
        refs.static_holds(&self.static_holds);
        refs.static_holds(&self.bind_holds);
        self.fnode.refs(refs);
        for arg in self.args.values() {
            refs.bound.insert(arg.id);
            if let Some(ref n) = arg.node {
                n.refs(refs);
            }
        }
        for n in &self.arg_refs {
            n.refs(refs);
        }
    }

    pub(crate) fn view(&self) -> NodeView<'_> {
        NodeView::CallSite(self)
    }

    pub(crate) fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // Reached when this call did not inline: fuse its args in source
        // order, then give the callee its hook.

        // XCR gemini for gemini: [bug/high] `CallSite::fuse` fuses `self.args` and
        // `self.callee`, but never recurses into `self.fnode`. For any curried call
        // (`make_adder(10)(5)`) or computed-callee call, the entire `fnode` subtree is
        // skipped by fusion, causing `#[native]` inside it to fail compilation under
        // JIT (`attribute in a position the fusion pass cannot check`) while succeeding
        // under `--no-fusion` (`interp != jit`). Call `fusion::fuse(&mut self.fnode,
        // ctx)?` alongside `self.args`. probe:
        // design/review-2026-12-12/repro/c-callsite-fuse-skips-fnode.gx (c-callsite-07)
        // 2026-12-14 gemini: CallSite::fuse recurses into self.fnode; pin
        // lang::cr_w2b::c_callsite_07_fuse_recurses_into_fnode_curried_call
        fusion::fuse(&mut self.fnode, ctx)?;
        fusion::fuse_parts(self.args.values_mut().filter_map(|a| a.node.as_mut()), ctx)?;
        if let Some(apply) = self.callee.apply_mut() {
            apply.fuse(ctx)?;
        } else if self.deferred_collection(ctx).is_some() {
            share::note_skipped(ctx);
        }
        Ok(None)
    }

    pub(crate) fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        if let Some(f) = self.callee.apply() {
            if let Some(cv) = f.emit_clif(self, cx)? {
                return Ok(cv);
            }
            // A resolved lambda callee is a cross-kernel call; an
            // undiscovered site de-fuses.
            if matches!(f.view(), ApplyView::Lambda(_)) {
                if let Some(own) = cx.loop_own_call(self) {
                    return emit_lambda_call_node(cx, self, Called::Own(own));
                }
                if let Some(info) = cx.lambda_site(self.spec.id).cloned() {
                    return emit_lambda_call_node(cx, self, Called::Other(&info));
                }
                return Err(fusion::blocker(
                    &self.spec,
                    format_compact!(
                        "emit_clif: lambda call site `{}` not discovered — \
                         subtree node-walks",
                        self.spec.kind
                    ),
                ));
            }
        }
        if let Some(g) = cx.shared_loop(self)
            && let Some(cv) = Apply::emit_clif(g, self, cx)?
        {
            return Ok(cv);
        }
        // A value-position self-call: `self.callee` is unresolved here.
        if let Some(own) = cx.own_call(self) {
            return emit_lambda_call_node(cx, self, Called::Own(own));
        }
        if let Some(info) = cx.lambda_site(self.spec.id).cloned() {
            return emit_lambda_call_node(cx, self, Called::Other(&info));
        }
        if self.is_recursive_edge() {
            bail!("emit_clif: mutually recursive static call edge is not supported")
        }
        // A `MarshalArg::Call(i)` indexes the source-order arg list, which
        // spans labeled and positional args; `Default(name)` is this site's
        // compiled default node.
        let info = match cx.builtin_site(self.spec.id) {
            Some(info) => info.clone(),
            None if self.callee.apply().is_none() => {
                return Err(fusion::blocker(
                    &self.spec,
                    format_compact!(
                        "emit_clif: call `{}` has no static callee: its function is \
                         a run-time value, so it dispatches at run time",
                        self.spec.kind
                    ),
                ));
            }
            None => {
                return Err(fusion::blocker(
                    &self.spec,
                    format_compact!(
                        "emit_clif: builtin call site `{}` not discovered — doesn't fuse",
                        self.spec.kind
                    ),
                ));
            }
        };
        let written = self.spec_args();
        let source_nodes = ArgKey::of_written(written)
            .map(|key| {
                self.arg(&key)
                    .ok_or_else(|| anyhow!("emit_clif: missing call-site arg node"))
            })
            .collect::<Result<SmallVec<[&Node; 8]>>>()?;
        let arg_nodes = info
            .marshal_args
            .iter()
            .map(|m| match m {
                MarshalArg::Call(call_idx) => {
                    source_nodes.get(*call_idx).copied().ok_or_else(|| {
                        anyhow!("emit_clif: marshal arg index {call_idx} out of range")
                    })
                }
                MarshalArg::Default(name) => self.arg_named(name).ok_or_else(|| {
                    anyhow!("emit_clif: defaulted arg `{name}` has no compiled node")
                }),
            })
            .collect::<Result<SmallVec<[_; 8]>>>()?;
        let order = self.update_order(
            &arg_nodes.iter().map(|n| Some(*n)).collect::<SmallVec<[_; 8]>>(),
        );
        emit_builtin_call_node(cx, &info, &arg_nodes, &order)
    }
}

/// The bind ids a production feeds: one call argument's id, or a
/// formal's pattern ids.
pub(crate) enum Feeds<'a> {
    Id(BindId),
    Pattern(&'a StructPatternNode),
}

/// What updating a call's arguments left: whether one fired, whether
/// one moved ([`crate::Tag::moved`]), the productions a fresh bind
/// replays, and the argument ids published this cycle.
#[derive(Default)]
struct ArgsOut {
    fired: bool,
    moved: bool,
    prods: SmallVec<[(BindId, TagValue); 4]>,
    set: Published,
}

/// The walk-pruning boundary around the body of the instance `f`.
fn instance_boundary(f: &dyn Apply) -> Option<&BoundaryRef> {
    match f.view() {
        ApplyView::Lambda(l) => l.body_boundary(),
        ApplyView::BuiltIn(_) | ApplyView::Opaque => None,
    }
}

/// A bound instance asleep while its function is bottom. It resumes when
/// the same function returns, as a body does; a call a seq step issued is
/// caught up then, or makes up the birth it was due meanwhile.
#[derive(Debug)]
struct Absent {
    /// For a call a seq step issued: the arguments that fired meanwhile,
    /// and the tracker of the inputs the instance captures.
    step: Option<(SmallVec<[BindId; 2]>, TrackedFires)>,
    unborn: Option<Unborn>,
}

/// A birth an instance was due while its function was bottom: the view
/// it was due (`Birth` or `Step`), and whether a seq step issued it as a
/// fresh frame ([`FreshFrame`]).
#[derive(Debug, Clone, Copy)]
struct Unborn {
    view: View,
    frame: bool,
}

impl Absent {
    /// Dispatch `f` as the same function returns: the birth it was due,
    /// else a resume caught up.
    #[cold]
    #[inline(never)]
    fn dispatch(
        self,
        ctx: &mut ExecCtx<'_>,
        f: &mut dyn Apply,
        from: &mut [Node],
    ) -> TagValue {
        match self.unborn {
            Some(Unborn { view, frame: true }) => {
                let frame = FreshFrame::open(ctx, |r| {
                    f.refs(r);
                    from.iter().for_each(|n| n.refs(r))
                });
                let tv = ctx.under(view, |ctx| f.update(ctx, from).clone());
                frame.close(ctx);
                tv
            }
            unborn => {
                let view = unborn.map_or(View::Wake, |u| u.view);
                self.wake(ctx, view, |ctx| f.update(ctx, from).clone())
            }
        }
    }

    /// Record this cycle's fires, for a call a seq step issued: the
    /// arguments published in `set`, and the captured inputs.
    fn observe(
        &mut self,
        ctx: &ExecCtx<'_>,
        set: &Published,
        body: Option<&BoundaryRef>,
    ) {
        let Some((missed, captured)) = &mut self.step else { return };
        for id in set.iter() {
            let fired = ctx.event.variables.get(id).is_some_and(|tv| tv.tag().triggers());
            if fired && !missed.contains(id) {
                missed.push(*id);
            }
        }
        captured.observe(ctx);
        captured.observe_late(ctx, |_, b| BoundaryRef::held_by(body, b));
    }

    /// Run `update` under `view`: a body's resume, or, for a call a seq
    /// step issued, with one catch-up fire for each argument and captured
    /// input that fired unseen and is not delivered live this cycle, at
    /// its current value.
    fn wake<T>(
        self,
        ctx: &mut ExecCtx<'_>,
        view: View,
        update: impl FnOnce(&mut ExecCtx<'_>) -> T,
    ) -> T {
        let Some((missed, mut captured)) = self.step else {
            return ctx.under(view, |ctx| super::wake::in_body(ctx, update));
        };
        let mut injected = super::wake::Injected::new();
        for id in missed {
            super::wake::inject(ctx, id, &mut injected);
        }
        let r = ctx.under(view, |ctx| captured.run(ctx, 0, update).0);
        TrackedFires::restore(ctx.event, injected);
        r
    }
}

/// Collect `fun`'s sorted free external (`refed - bound`) refs, reusing
/// inner `CallSite`s' cached sets via [`super::wake::with_external_refs`].
fn collect_callee_refs(fun: &dyn Apply) -> Box<[BindId]> {
    super::wake::with_external_refs(|| {
        let mut inner = Refs::default();
        fun.refs(&mut inner);
        let mut ids: LPooled<Vec<BindId>> =
            inner.refed.difference(&inner.bound).copied().collect();
        ids.sort_unstable();
        ids.as_slice().into()
    })
}

/// Which quiet productions an update pass keeps for a bind to read.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Keep {
    Every,
    /// None: a rebind reads the given arguments from the store, and its
    /// defaults compile afresh.
    Stored,
    Nothing,
}

/// The argument ids a dispatch published on the overlay.
type Published = SmallVec<[BindId; 4]>;

/// How an update pass treats its arguments.
#[derive(Clone, Copy)]
struct Pass {
    keep: Keep,
    root: QuietAtRoot,
    latch: bool,
}

/// Update `args` and publish each production on its argument's id into
/// `out`, in order or forked where the site's plan says.
#[inline(never)]
fn update_args(
    ctx: &mut ExecCtx<'_>,
    args: &mut indexmap::map::Slice<ArgKey, Arg>,
    site: &mut ForkSite,
    pass: Pass,
) -> ArgsOut {
    let n = args.len();
    site.decide_siblings(ctx, n, args.values().filter_map(|a| a.node.as_ref()));
    let in_order = |c: &mut ExecCtx<'_>, p, m: Option<&mut Meter<'_>>| {
        update_args_in_order(c, p, m, pass)
    };
    crate::branch::fork_point(ctx, args, site, in_order, |mut a, b| {
        a.fired |= b.fired;
        a.moved |= b.moved;
        a.prods.extend(b.prods);
        a.set.extend(b.set);
        a
    })
}

fn update_args_in_order(
    ctx: &mut ExecCtx<'_>,
    args: &mut indexmap::map::Slice<ArgKey, Arg>,
    mut meter: Option<&mut Meter<'_>>,
    pass: Pass,
) -> ArgsOut {
    let mut out = ArgsOut::default();
    let Pass { keep, root, latch } = pass;
    for (i, arg) in args.values_mut().enumerate() {
        let Some(node) = &mut arg.node else { continue };
        if !arg.stage.runs() {
            continue;
        }
        let tv = timed(&mut meter, i, || node.update(ctx));
        if latch {
            if tv.is_fired() {
                out.fired = true;
                if publish_production(ctx, Feeds::Id(arg.id), tv, QuietAtRoot::Skip) {
                    out.set.push(arg.id);
                }
            }
            continue;
        }
        let fired = tv.tag().triggers();
        out.fired |= fired;
        out.moved |= tv.tag().moved();
        let kept = match keep {
            Keep::Every => true,
            Keep::Stored | Keep::Nothing => false,
        };
        if kept && !fired {
            out.prods.push((arg.id, tv.clone()));
        }
        if publish_production(ctx, Feeds::Id(arg.id), tv, root) {
            out.set.push(arg.id);
        }
    }
    out
}

/// If `n` (peeling explicit parentheses) is a lambda literal, its expression id.
fn lambda_expr_id(mut n: &Node) -> Option<ExprId> {
    loop {
        match n.view() {
            NodeView::ExplicitParens(p) => n = &p.n,
            NodeView::Lambda(_) => return Some(n.spec().id),
            _ => return None,
        }
    }
}

/// Whether `n` is a constant collection source whose slots are all born with
/// the collection (reads no non-lambda binding and makes no stateful, async,
/// or unresolved call).
fn source_is_constant(ctx: &CompileCtx, n: &Node) -> bool {
    ensure_sufficient(|| match n.view() {
        NodeView::Ref(r) => {
            !ctx.var_written(r.id) && ctx.bind_to_lambda.contains_key(&r.id)
        }
        NodeView::Lambda(l) => l
            .def_value()
            .downcast_ref::<LambdaDef>()
            .is_some_and(|d| d.facts.lock().is_pure_function()),
        NodeView::CallSite(cs) => {
            let pure_callee = if let Some(b) = static_builtin(ctx, cs) {
                matches!(ctx.builtin_effect(b), crate::Effect::Stateless(_))
            } else if let NodeView::Ref(r) = cs.fnode().view()
                && !ctx.var_written(r.id)
                && let Some(def) = ctx
                    .bind_to_lambda
                    .get(&r.id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
            {
                match &def.origin {
                    DefOrigin::Source { kind: DefKind::Collection(_), .. } => true,
                    _ => def.facts.lock().is_pure_function(),
                }
            } else {
                false
            };
            pure_callee && cs.arg_nodes().all(|a| source_is_constant(ctx, a))
        }
        NodeView::Select(_)
        | NodeView::SeqMachine(_)
        | NodeView::Connect(_)
        | NodeView::ConnectDeref(_)
        | NodeView::Deref(_)
        | NodeView::Qop(_)
        | NodeView::Catch(_)
        | NodeView::Never(_)
        | NodeView::Module(_)
        | NodeView::Sample(_)
        | NodeView::Any(_) => false,
        _ => {
            let mut ok = true;
            n.for_each_child(&mut |c| ok = ok && source_is_constant(ctx, c));
            ok
        }
    })
}

/// What a quiet production does; the store serves the value channel.
#[derive(Clone, Copy)]
pub(crate) enum QuietAtRoot {
    /// Nothing: the store already holds it.
    Skip,
    /// Stand it in the store: a wake refresh, a fresh formal's seed.
    Stand,
}

/// Publish `tv`, a production feeding `feeds`, to the readers of this
/// dispatch. A fire (a value or a fresh bottom) is delivered
/// ([`ExecCtx::deliver`]); a quiet one per `root`. Returns whether the
/// overlay was written.
pub(crate) fn publish_production(
    ctx: &mut ExecCtx<'_>,
    feeds: Feeds<'_>,
    tv: &TagValue,
    root: QuietAtRoot,
) -> bool {
    let tag = tv.tag();
    let bottom = tag.is_bottom();
    let fired = tag.triggers();
    // what a wake recomputed moved stands whatever the pass keeps
    let root = match root {
        QuietAtRoot::Skip if tag.moved() => QuietAtRoot::Stand,
        root => root,
    };
    if !fired && matches!(root, QuietAtRoot::Skip) {
        return false;
    }
    let born = ctx.event.born();
    let mut delivered = fired;
    let mut put = |id: BindId, v: Value| match (fired, root) {
        (true, _) => ctx.deliver(id, TagValue::tagged(v, tag), Notify::Walk),
        (false, QuietAtRoot::Skip) => (),
        (false, QuietAtRoot::Stand) => {
            if !born
                && ctx.var_written(id)
                && (ctx.event.variables.contains_key(&id)
                    || bottom
                    || ctx
                        .rt
                        .store_get(&id)
                        .is_some_and(|(old, _)| !old.tag().is_bottom()))
            {
                return;
            }
            if born && ctx.var_written(id) {
                let differs = ctx.rt.store_get(&id).is_some_and(|(old, _)| {
                    if bottom {
                        !old.tag().is_bottom()
                    } else {
                        old.tag().is_bottom() || old.with_value(|ov| ov != &v)
                    }
                });
                if differs {
                    delivered = true;
                    ctx.deliver(
                        id,
                        TagValue::tagged(v, tag.moved_if(true)),
                        Notify::Walk,
                    );
                    return;
                }
            }
            ctx.stand(id, TagValue::tagged(v, tag));
        }
    };
    match (feeds, bottom) {
        (Feeds::Id(id), true) => put(id, Value::Null),
        (Feeds::Id(id), false) => put(id, tv.value_cloned()),
        (Feeds::Pattern(pat), true) => pat.ids(&mut |id| put(id, Value::Null)),
        (Feeds::Pattern(pat), false) => {
            let v = tv.value_cloned();
            pat.bind(&v, &mut |id, v| put(id, v))
        }
    }
    delivered
}

// XCR gemini for gemini: [bug/critical] `lambda_literal` unwraps every
// `NodeView::Sample` around a `NodeView::Lambda`, so `CallSite::register_fn_params` and
// `CallSite::fn_arg_identity` treat any sampled lambda argument (`k ~! |x| ..`,
// including what `expr::seq::on::clocked` lowers `on k { f(|x| ..) }` to) as an
// unconditional static callee. Calls through that parameter become `Callee::Static`,
// whose `CallSite::update_call` skips `fnode_tag.is_bottom()` and
// `fnode_tag.is_fired()`, running the callback on Cycle 0 while `k` is bottom and never
// firing it when `k` later fires. Only unwrap `NodeView::Sample` in `lambda_literal`
// for unconditional seq-step entry samples (or stop unwrapping `NodeView::Sample` /
// enforce `fnode` bottom and fire checks on sampled static callees). probe:
// design/review-2026-12-12/repro/x-on-fresh-sampled-lambda-argument-is-unconditional.gx
// (x-on-fresh-01)
// 2026-12-14 gemini: lambda_literal does not unwrap clocked/sampled lambda arguments
// past Sample; pin lang::cr_w2b::x_on_fresh_01_sampled_lambda_argument_respects_clock
fn peel_parens(mut node: &Node) -> &Node {
    while let NodeView::ExplicitParens(p) = node.view() {
        node = &p.n;
    }
    node
}

fn is_seq_pc_sample(s: &super::Sample) -> bool {
    matches!(
        &s.trigger.spec().kind,
        ExprKind::Ref { name } if name.0.starts_with("#seqpc")
    )
}

/// The lambda literal an argument is: bare, or a seq step's unconditional
/// entry sample (`#seqpc ~! |x| ..`), whose value is the literal's.
pub(crate) fn lambda_literal(node: &Node) -> Option<&Lambda> {
    match peel_parens(node).view() {
        NodeView::Lambda(l) => Some(l),
        NodeView::Sample(s) if is_seq_pc_sample(s) => {
            match peel_parens(&s.arg.node).view() {
                NodeView::Lambda(l) => Some(l),
                _ => None,
            }
        }
        _ => None,
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use netidx_value::Typ;

    // A call's escape checks walk the argument's shared nodes once:
    // `carried_out` over a 24-deep shared tuple holding a cell.
    #[test]
    fn carried_out_walks_a_shared_node_once() {
        let mut t = Type::Tuple(GcSlice::from_iter([
            Type::empty_tvar(),
            Type::Primitive(Typ::I64.into()),
        ]));
        for _ in 0..24 {
            t = Type::Tuple(GcSlice::from_iter([t.clone(), t.clone()]));
        }
        WALK_STEPS.with(|n| n.set(0));
        assert!(carried_out(&[], &t).is_none());
        assert!(WALK_STEPS.with(|n| n.get()) <= 2 * (2 * 25 + 2));
    }

    #[test]
    fn first_expansion_distinguishes_distinct_open_cells() {
        let a = Type::TVar(TVar::empty_named(literal!("a")));
        let b = Type::TVar(TVar::empty_named(literal!("b")));
        let mut seen: Expanded = IntMap::default();
        let mut ends = StandingEnds::default();
        let pa: GcSlice<Type> = GcSlice::from_iter([a.clone()]);
        let pb: GcSlice<Type> = GcSlice::from_iter([b.clone()]);
        let def = crate::typ::TypeDefId::new();
        assert!(first_expansion(&mut seen, def, &pa, &mut ends));
        assert!(first_expansion(&mut seen, def, &pb, &mut ends));
        assert!(!first_expansion(&mut seen, def, &pa, &mut ends));
        assert!(!first_expansion(&mut seen, def, &pb, &mut ends));
        assert!(!same_type_strict(&a, &b, &mut ends));
        assert!(same_type_strict(&a, &a, &mut ends));
    }

    #[test]
    fn clear_prepared_bind_releases_dynamic_bind_holds() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let flag = state
            .cx
            .env
            .bind_variable(
                &scope.lexical,
                "flag",
                Type::Primitive(Typ::Bool.into()),
                Default::default(),
                crate::node::genn::SYNTHETIC.clone(),
            )
            .id;
        let compile_stmts =
            |state: &mut crate::ExecState, src: ArcStr| -> Result<Vec<Node>> {
                let ori =
                    crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
                let exprs = crate::expr::parser::parse(ori)?;
                let mut out = Vec::new();
                for e in exprs.iter() {
                    out.push(crate::compile(
                        &mut state.view(),
                        CFlag::FusionDisabled.into(),
                        &Scope::root(),
                        e.clone(),
                    )?);
                }
                Ok(out)
            };
        let mut nodes = compile_stmts(
            &mut state,
            literal!(
                "let h = |x: i64| x + 1; \
                 let call_g = |g: fn(i64) -> i64| g(1); \
                 let ignore_g = |_: fn(i64) -> i64| 0; \
                 let d = select flag { true => call_g, false => ignore_g }; \
                 d(h)"
            ),
        )?;
        // Cycle 0: `flag = true`, `d(h)` binds `call_g`, placing a dynamic bind hold on `h`.
        {
            let mut ctx = state.view();
            ctx.deliver(flag, TagValue::fired(Value::Bool(true)), Notify::Walk);
            ctx.under(View::Birth, |ctx| {
                let mut last = Value::Null;
                for n in &mut nodes {
                    last = n.update(ctx).value_cloned();
                }
                assert_eq!(last, Value::I64(2));
            });
        }
        // Cycle 1: `flag = false`, `d(h)` rebinds to `ignore_g`, releasing `h`'s bind hold.
        {
            let mut ctx = state.view();
            ctx.event.variables.clear();
            ctx.deliver(flag, TagValue::fired(Value::Bool(false)), Notify::Walk);
            let mut last = Value::Null;
            for n in &mut nodes {
                last = n.update(&mut ctx).value_cloned();
            }
            assert_eq!(last, Value::I64(0));
        }
        // A later input writing `h <- ...` must succeed now that `d(h)` no longer calls `h`.
        let _rebind = compile_stmts(&mut state, literal!("h <- |x: i64| x + 2"))?;
        Ok(())
    }

    #[test]
    fn deselected_recursive_edge_sleep_clears_bound_state() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let n_var = state
            .cx
            .env
            .bind_variable(
                &scope.lexical,
                "n_var",
                Type::Primitive(Typ::I64.into()),
                Default::default(),
                crate::node::genn::SYNTHETIC.clone(),
            )
            .id;
        let src = literal!(
            "{ \
                let rec f = |k: i64| -> i64 { \
                    let g = |#d: i64 = 1, m: i64| -> i64 select m { 0 => d, _ => f(m - 1) }; \
                    select k { 0 => 0, m => g(m - 1) } \
                }; \
                f(n_var) \
            }"
        );
        let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
        let exprs = crate::expr::parser::parse(ori)?;
        let mut root = crate::compile(
            &mut state.view(),
            CFlag::FusionDisabled.into(),
            &scope,
            exprs[0].clone(),
        )?;
        // Cycle 0: `n_var = 2` enters the `m => g(m - 1)` arm and runs `g`.
        {
            let mut ctx = state.view();
            ctx.deliver(n_var, TagValue::fired(Value::I64(2)), Notify::Walk);
            ctx.under(View::Birth, |ctx| {
                let tv = root.update(ctx);
                assert_eq!(tv.value_cloned(), Value::I64(0));
            });
        }
        // Cycle 1: `n_var = 0` deselects `m => g(m - 1)` and tears down the recursive edge.
        {
            let mut ctx = state.view();
            ctx.deliver(n_var, TagValue::fired(Value::I64(0)), Notify::Walk);
            let tv = root.update(&mut ctx);
            assert_eq!(tv.value_cloned(), Value::I64(0));
        }

        fn check_recursive_sites(node: &Node) -> usize {
            let mut found = 0;
            if let NodeView::CallSite(site) = node.view() {
                if site.is_recursive_edge() {
                    assert!(
                        matches!(site.callee, Callee::DynamicUnbound),
                        "recursive edge should be DynamicUnbound after deselected sleep"
                    );
                    assert!(
                        site.arg_refs.is_empty(),
                        "arg_refs not cleared on deselected recursive sleep"
                    );
                    assert!(
                        !site.args.values().any(|a| a.stage.is_default()),
                        "default ArgStage::Running args not cleared on deselected recursive sleep"
                    );
                    assert!(
                        site.absent.is_none(),
                        "absent not cleared on deselected recursive sleep"
                    );
                    assert!(
                        site.load_watch.is_none(),
                        "load_watch not cleared on deselected recursive sleep"
                    );
                    assert!(
                        !site.shares_instance(),
                        "static_target left behind making shares_instance() true"
                    );
                    assert!(
                        site.static_holds.is_empty(),
                        "static_holds not cleared on deselected recursive sleep"
                    );
                    found += 1;
                }
                if let Some(ApplyView::Lambda(g)) = site.callee.apply().map(|a| a.view())
                {
                    found += check_recursive_sites(g.body());
                }
            }
            node.for_each_child(&mut |c| {
                found += check_recursive_sites(c);
            });
            found
        }

        let checked = check_recursive_sites(&root);
        assert!(checked > 0, "expected at least one recursive CallSite");
        Ok(())
    }

    #[test]
    fn resolve_trait_call_records_static_hold_on_impl_method() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let src = literal!(
            "trait T { val get: fn(self) -> i64 }; \
             impl T for i64 { let get = |x| x + 1 }; \
             T::get(1)"
        );
        let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
        let exprs = crate::expr::parser::parse(ori)?;
        let mut nodes = Vec::new();
        for e in exprs.iter() {
            nodes.push(crate::compile(
                &mut state.view(),
                CFlag::FusionDisabled.into(),
                &scope,
                e.clone(),
            )?);
        }
        let trait_id = state
            .cx
            .env
            .lookup_trait(&scope.lexical, &crate::expr::ModPath::from(["T"]))?
            .expect("trait T registered");
        let im = state
            .cx
            .env
            .find_impl(trait_id, &Type::Primitive(Typ::I64.into()))?
            .expect("impl T for i64 registered");
        let method_bind = *im.methods.get("get").expect("method get registered");
        assert!(
            state.cx.static_callees.held(method_bind).is_some(),
            "expected resolve_trait_call to record a static hold on impl method bind"
        );
        assert!(
            state.cx.mark_connect_target(method_bind).is_err(),
            "expected static hold on impl method bind to refuse a later connect target"
        );
        fn has_hold(node: &Node) -> bool {
            let mut found = matches!(
                node.view(),
                NodeView::CallSite(site) if !site.static_holds.is_empty()
            );
            node.for_each_child(&mut |c| {
                found |= has_hold(c);
            });
            found
        }
        assert!(
            nodes.iter().any(has_hold),
            "expected trait CallSite to own its static hold"
        );
        Ok(())
    }

    #[test]
    fn materialize_arity_mismatch_drops_decoder_lock_before_delete() -> Result<()> {
        use crate::{
            image::{EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
            node::{Nop, lambda::SelfCall},
        };
        use netidx_core::pack::Pack;

        let mut state = crate::rt::GXRt::new_state()?;
        let inst_id = LambdaInstanceId::new();
        let one_arg_fn = FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: None },
                typ: Type::Bottom,
            }]),
            ..FnType::default()
        };
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        let inst_at = EncodeImage::with(&mut enc, || -> Result<u64, PackError> {
            let at = buf.len() as u64;
            LambdaId::new().encode(&mut buf)?;
            inst_id.encode(&mut buf)?;
            image::slice_encode(&[StructPatternNode::Ignore], &mut buf)?;
            Gc::new(one_arg_fn.clone()).encode(&mut buf)?;
            Nop::new(Type::Bottom).image_encode(&mut buf)?;
            Option::<SelfCall>::None.encode(&mut buf)?;
            image::lexical_encode(&crate::env::Lexical::default(), &mut buf)?;
            Ok(at)
        })
        .expect("encode instance");
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared =
            ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
        {
            let mut dec = shared.lock();
            dec.ext::<image::Restored>().instances.insert(inst_id, inst_at);
            dec.commit();
        }
        let _ = state.view().image_decoder.set(shared.clone());

        let spec = TArc::new(Expr::new(
            crate::expr::ExprKind::Constant(Value::Null),
            Default::default(),
        ));
        let mut site = CallSite::unbound(
            spec,
            Some(FnType::default()),
            Type::Bottom,
            Nop::new(Type::Bottom),
            ArgMap::default(),
            Scope::root(),
            BitFlags::empty(),
            ExprId::new(),
        );
        let refs = ImagedRefs {
            table: shared.lock().ext::<image::Restored>().instance_refs.clone(),
            flat: OnceLock::new(),
        };
        let reader = state.view().reader(ExprId::new());
        site.callee = Callee::Imaged {
            instance: inst_id,
            first_update: true,
            refs,
            reader,
            held: false,
        };
        let err = site
            .materialize(&mut state.view())
            .expect_err("arity mismatch must fail materialize cleanly");
        assert!(err.to_string().contains("arity"), "got: {err}");
        // Shared decoder mutex must remain unlocked after failed materialize.
        assert!(shared.try_lock().is_some(), "decoder lock leaked");
        Ok(())
    }

    #[test]
    fn deselected_sleep_preserves_unrun_static_recursive_edge() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let outer = state
            .cx
            .env
            .bind_variable(
                &scope.lexical,
                "outer",
                Type::Primitive(Typ::I64.into()),
                Default::default(),
                crate::node::genn::SYNTHETIC.clone(),
            )
            .id;
        let inner = state
            .cx
            .env
            .bind_variable(
                &scope.lexical,
                "inner",
                Type::Primitive(Typ::I64.into()),
                Default::default(),
                crate::node::genn::SYNTHETIC.clone(),
            )
            .id;
        let src = literal!(
            "{ \
                let rec a = |k: i64| -> i64 { \
                    let b = |m: i64| -> i64 select m { 0 => 42, _ => a(m - 1) }; \
                    select outer { 0 => 0, _ => select inner { 0 => 0, _ => b(k) } } \
                }; \
                a(0) \
            }"
        );
        let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
        let exprs = crate::expr::parser::parse(ori)?;
        let mut root = crate::compile(
            &mut state.view(),
            CFlag::FusionDisabled.into(),
            &scope,
            exprs[0].clone(),
        )?;
        // Cycle 0: `outer = 1`, `inner = 0` so `b(k)` is never dispatched.
        {
            let mut ctx = state.view();
            ctx.deliver(outer, TagValue::fired(Value::I64(1)), Notify::Walk);
            ctx.deliver(inner, TagValue::fired(Value::I64(0)), Notify::Walk);
            ctx.under(View::Birth, |ctx| {
                assert_eq!(root.update(ctx).value_cloned(), Value::I64(0));
            });
        }
        // Cycle 1: `outer = 0` deselects the outer arm while `b(k)` is still unrun.
        {
            let mut ctx = state.view();
            ctx.deliver(outer, TagValue::fired(Value::I64(0)), Notify::Walk);
            assert_eq!(root.update(&mut ctx).value_cloned(), Value::I64(0));
        }
        fn find_unrun_rec_static(n: &Node) -> bool {
            let mut found = matches!(
                n.view(),
                NodeView::CallSite(site)
                    if site.is_recursive_edge()
                        && matches!(site.callee, Callee::Static { first_update: true, .. })
            );
            n.for_each_child(&mut |c| found |= find_unrun_rec_static(c));
            if let NodeView::CallSite(site) = n.view()
                && let Some(ApplyView::Lambda(g)) = site.callee.apply().map(|a| a.view())
            {
                found |= find_unrun_rec_static(g.body());
            }
            found
        }
        assert!(
            find_unrun_rec_static(&root),
            "unrun static recursive edge must survive deselected arm sleep"
        );
        Ok(())
    }

    #[test]
    fn publish_production_preserves_written_formal_on_wake() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let id = state
            .cx
            .env
            .bind_variable(
                &scope.lexical,
                "p",
                Type::Primitive(Typ::I64.into()),
                Default::default(),
                crate::node::genn::SYNTHETIC.clone(),
            )
            .id;
        state.cx.mark_connect_target(id)?;
        let pat = StructPatternNode::Bind(id);
        {
            let mut ctx = state.view();
            ctx.deliver(id, TagValue::fired(Value::from(99i64)), Notify::Walk);
            ctx.event.variables.remove(&id);
            ctx.event.view = View::Wake;
            publish_production(
                &mut ctx,
                Feeds::Pattern(&pat),
                &TagValue::tagged(Value::from(1i64), Tag::STALE),
                QuietAtRoot::Stand,
            );
            let stored = ctx.rt.store_get(&id).map(|(tv, _)| tv.value_cloned());
            assert_eq!(
                stored,
                Some(Value::from(99i64)),
                "quiet wake refresh must not overwrite written formal's stored value"
            );
            ctx.event.view = View::Step;
            publish_production(
                &mut ctx,
                Feeds::Pattern(&pat),
                &TagValue::tagged(Value::from(1i64), Tag::STALE),
                QuietAtRoot::Stand,
            );
            let reset = ctx.rt.store_get(&id).map(|(tv, _)| tv.value_cloned());
            assert_eq!(
                reset,
                Some(Value::from(1i64)),
                "step rebirth must reset written formal to initializer value"
            );
        }
        Ok(())
    }
}
