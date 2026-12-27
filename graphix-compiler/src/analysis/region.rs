use super::{
    builtin_compares_places,
    call_graph::{StaticCallGraph, components},
    callee_def, calls_builtin, calls_recursive, can_use_self_bind, compares_places,
    effects::{OwnTargets, Unresolved, callee_facts, node_facts},
    fork::lambda_captures,
    formal_reaches, handed_def, is_dynamic_module, is_local_name, lambda_def,
};
use crate::{
    ApplyView, BindId, CompileCtx, LambdaId, LambdaInstanceId, Node, NodeView, Refs,
    dbgenv::gxdbg_seqplan,
    env::Env,
    expr::{BinOp, CatchRole, Expr, ExprKind, LambdaBody, ModPath, StructurePattern},
    fusion,
    node::{
        callsite::{ArgKey, CallSite},
        collection::{CollectionIntrinsic, Flavor},
        lambda::{DefBody, DefKind, DefOrigin, LambdaDef},
    },
    typ::{FnType, Type},
};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError};
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// What a builtin call can read or write through its arguments: each
/// argument whose value can hold a reference or function, at a parameter
/// its declared signature types as one, as `Any`, or by a bounded variable.
/// A statically known callback definition whose result does not reach out
/// is summarized from its own body and callees instead of collapsing to
/// opaque.
fn builtin_access(cs: &CallSite, ctx: &CompileCtx, detail: Detail, s: &mut Summary) {
    fn formal<'a>(ft: &'a FnType, key: &ArgKey) -> Option<&'a Type> {
        let mut formals = ArgKey::of_formals(&ft.args).zip(ft.args.iter());
        match formals.find(|(k, _)| k == key) {
            Some((_, a)) => Some(&a.typ),
            None => ft.vargs.as_ref(),
        }
    }
    let env = &ctx.env;
    let ft = callee_def(cs, ctx).map(LambdaDef::sig);
    let mut seen: LPooled<IntMap<LambdaId, u8>> = LPooled::take();
    for (key, a) in cs.args.iter() {
        let Some(n) = a.node.as_ref() else { continue };
        if !n.typ().reaches_out(env) {
            continue;
        }
        if !ft.is_none_or(|ft| formal(ft, key).is_none_or(|t| formal_reaches(ft, t, env)))
        {
            continue;
        }
        let Some(def) = handed_def(n, ctx) else {
            s.dynamic_call();
            return;
        };
        let inst = n.typ().with_deref(|t| match t {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        });
        let sig = def.sig();
        let cb_ft = inst.as_deref().unwrap_or(sig);
        if cb_ft.rtype.reaches_out(env) || sig.rtype.reaches_out(env) {
            s.dynamic_call();
            return;
        }
        summarize_def(def, Some(cb_ft), false, false, ctx, detail, &mut seen, s);
        if s.reads.all && s.writes.all && s.ordered && s.makes_refs {
            return;
        }
    }
}

fn pattern_has_literal(pat: &StructurePattern) -> bool {
    if matches!(pat, StructurePattern::Literal { .. }) {
        return true;
    }
    let mut found = false;
    crate::stack::ensure_sufficient(|| {
        pat.for_each_sub(&mut |p| {
            if !found && pattern_has_literal(p) {
                found = true;
            }
        });
    });
    found
}

/// Summarize a callback definition's reads, writes, ordering, and
/// reference creation from its source body and statically resolved
/// callees.
fn summarize_def(
    def: &LambdaDef,
    inst_ft: Option<&FnType>,
    caller_may_abstract: bool,
    caller_may_ref: bool,
    ctx: &CompileCtx,
    detail: Detail,
    seen: &mut IntMap<LambdaId, u8>,
    s: &mut Summary,
) {
    let env = &ctx.env;
    let ft = inst_ft.unwrap_or_else(|| def.sig());
    let may_abstract = caller_may_abstract
        || ft.args.iter().any(|a| a.typ.holds_abstract(env) || a.typ.holds_unknown(env))
        || ft
            .vargs
            .as_ref()
            .is_some_and(|t| t.holds_abstract(env) || t.holds_unknown(env));
    let may_ref = caller_may_ref
        || ft.args.iter().any(|a| a.typ.reaches_out(env))
        || ft.vargs.as_ref().is_some_and(|t| t.reaches_out(env));
    let bits = (may_abstract as u8) | ((may_ref as u8) << 1) | 4;
    let prev = seen.get(&def.id).copied().unwrap_or(0);
    if prev & bits == bits {
        return;
    }
    seen.insert(def.id, prev | bits);
    match &def.origin {
        DefOrigin::Runtime(_)
        | DefOrigin::Source { kind: DefKind::Collection(_), .. } => {
            s.dynamic_call();
        }
        DefOrigin::Source { kind: DefKind::BuiltIn(bname), .. } => {
            s.ordered |= ctx.builtin_ordered(bname);
            let reaches = ft.rtype.reaches_out(env)
                || ft.args.iter().any(|a| formal_reaches(ft, &a.typ, env))
                || ft.vargs.as_ref().is_some_and(|t| formal_reaches(ft, t, env));
            if reaches {
                s.dynamic_call();
            } else if may_abstract
                || ft.rtype.holds_abstract(env)
                || ft.rtype.holds_unknown(env)
            {
                s.hook_reads();
            }
        }
        DefOrigin::Source { kind: DefKind::Expr, data, .. } => {
            let Some(DefBody::Expr(body)) = data.get().map(|d| &d.body) else {
                s.dynamic_call();
                return;
            };
            let mut def_env = env.clone();
            def_env.lexical = def.env.clone();
            let mut walker = DefWalker {
                ctx,
                env: def_env,
                scope: def.scope.lexical.clone(),
                detail,
                seen,
                may_abstract,
                may_ref,
                saw_hook_op: false,
                saw_eq_op: false,
            };
            let mut locals: LPooled<Vec<ArcStr>> = LPooled::take();
            for arg in def.argspec.iter() {
                if let Some(d) = arg.kind.default() {
                    walker.walk(d, &mut locals, s);
                }
            }
            for arg in def.argspec.iter() {
                arg.pattern.with_names(&mut |n| locals.push(n.clone()));
            }
            walker.walk(body, &mut locals, s);
            if walker.saw_hook_op && walker.may_abstract {
                s.hook_reads();
            }
            if walker.saw_eq_op && walker.may_ref {
                s.reads.refs = true;
            }
        }
    }
}

struct DefWalker<'a> {
    ctx: &'a CompileCtx,
    env: Env,
    scope: ModPath,
    detail: Detail,
    seen: &'a mut IntMap<LambdaId, u8>,
    may_abstract: bool,
    may_ref: bool,
    saw_hook_op: bool,
    saw_eq_op: bool,
}

impl DefWalker<'_> {
    fn walk(&mut self, e: &Expr, locals: &mut LPooled<Vec<ArcStr>>, s: &mut Summary) {
        use ExprKind::*;
        crate::stack::ensure_sufficient(|| match &e.kind {
            NoOp | Constant(_) | TypeDef(_) | Builtin(_) => (),
            Use { .. }
            | Module { .. }
            | Trait(_)
            | Impl(_)
            | Seq(_)
            | Until(_)
            | Live(_)
            | Await(_)
            | TryWith(_)
            | SeqGuard(_)
            | SeqAbort(_)
            | Fresh(_)
            | SeqAwait(_)
            | SeqMachine(_)
            | SeqCapture(_) => s.dynamic_call(),
            Ref { name } => self.read_name(name, locals, s, true),
            Connect { name, value, kind, .. } => {
                self.walk(value, locals, s);
                if kind.is_deref() {
                    s.reads.refs = true;
                    s.writes.refs = true;
                    self.read_name(name, locals, s, false);
                } else if !is_local_name(name, locals) {
                    match self.env.lookup_bind(&self.scope, name) {
                        Ok(Some((_, bind))) => {
                            if self.detail == Detail::Ids {
                                s.writes.ids.insert(bind.id);
                            }
                        }
                        Ok(None) | Err(_) => s.writes.all = true,
                    }
                }
            }
            Deref(inner) => {
                s.reads.refs = true;
                self.walk(inner, locals, s);
            }
            ByRef(_, inner) => {
                s.makes_refs = true;
                self.may_ref = true;
                self.walk(inner, locals, s);
            }
            Bind(b) => {
                if b.kind.is_rec() {
                    b.pattern.with_names(&mut |n| locals.push(n.clone()));
                    self.walk(&b.value, locals, s);
                } else {
                    self.walk(&b.value, locals, s);
                    b.pattern.with_names(&mut |n| locals.push(n.clone()));
                }
            }
            Block { exprs } => {
                let mark = locals.len();
                for stmt in exprs.iter() {
                    self.walk(stmt, locals, s);
                }
                locals.truncate(mark);
            }
            Select(sel) => {
                self.walk(&sel.arg, locals, s);
                for (pat, arm) in sel.arms.iter() {
                    if pattern_has_literal(&pat.structure_predicate) {
                        self.saw_hook_op = true;
                    }
                    let mark = locals.len();
                    pat.structure_predicate.with_names(&mut |n| locals.push(n.clone()));
                    if let Some(g) = &pat.guard {
                        self.walk(g, locals, s);
                    }
                    self.walk(arm, locals, s);
                    locals.truncate(mark);
                }
            }
            Catch(c) => {
                let mark = locals.len();
                locals.push(c.bind.name.clone());
                self.walk(&c.handler, locals, s);
                if let CatchRole::Machine { action, .. } = &c.role {
                    self.walk(action, locals, s);
                }
                locals.truncate(mark);
            }
            Lambda(_) => (),
            Apply(app) => self.walk_apply(app, locals, s),
            StringInterpolate { args } => {
                self.saw_hook_op = true;
                for a in args.iter() {
                    self.walk(a, locals, s);
                }
            }
            BinOp { op, lhs, rhs } => {
                use crate::expr::BinOp::*;
                match op {
                    Eq | Ne => {
                        self.saw_hook_op = true;
                        self.saw_eq_op = true;
                    }
                    Lt | Gt | Lte | Gte => self.saw_hook_op = true,
                    _ => (),
                }
                self.walk(lhs, locals, s);
                self.walk(rhs, locals, s);
            }
            Map { .. } | MapRef { .. } => {
                self.saw_hook_op = true;
                e.for_each_child(&mut |c| self.walk(c, locals, s));
            }
            Construct { .. } => {
                self.may_abstract = true;
                e.for_each_child(&mut |c| self.walk(c, locals, s));
            }
            TypeCast { .. } => {
                self.may_abstract = true;
                self.saw_hook_op = true;
                e.for_each_child(&mut |c| self.walk(c, locals, s));
            }
            ExplicitParens(_)
            | StructRef { .. }
            | TupleRef { .. }
            | ArrayRef { .. }
            | ArraySlice { .. }
            | StructWith(_)
            | Never { .. }
            | Any { .. }
            | Array { .. }
            | List { .. }
            | Tuple { .. }
            | Variant { .. }
            | Struct(_)
            | Qop { .. }
            | Rethrow(_)
            | OrNever(_)
            | Neg(_)
            | Not { .. } => e.for_each_child(&mut |c| self.walk(c, locals, s)),
        });
    }

    fn read_name(
        &mut self,
        name: &ModPath,
        locals: &[ArcStr],
        s: &mut Summary,
        check_types: bool,
    ) {
        if is_local_name(name, locals) {
            return;
        }
        match self.env.lookup_bind(&self.scope, name) {
            Ok(Some((_, bind))) => {
                if self.detail == Detail::Ids {
                    s.reads.ids.insert(bind.id);
                }
                if check_types && !bind.typ.is_function(&self.ctx.env) {
                    if bind.typ.holds_abstract(&self.ctx.env)
                        || bind.typ.holds_unknown(&self.ctx.env)
                    {
                        self.may_abstract = true;
                    }
                    if bind.typ.reaches_out(&self.ctx.env) {
                        self.may_ref = true;
                    }
                }
            }
            Ok(None) | Err(_) => s.reads.all = true,
        }
    }

    fn walk_inline_lambda(
        &mut self,
        lam: &crate::expr::LambdaExpr,
        locals: &mut LPooled<Vec<ArcStr>>,
        s: &mut Summary,
    ) {
        match &lam.body {
            LambdaBody::Builtin(_) => s.dynamic_call(),
            LambdaBody::Expr(lbody) => {
                let mark = locals.len();
                for arg in lam.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        self.walk(d, locals, s);
                    }
                }
                for arg in lam.args.iter() {
                    arg.pattern.with_names(&mut |n| locals.push(n.clone()));
                }
                self.walk(lbody, locals, s);
                locals.truncate(mark);
            }
        }
    }

    fn walk_apply(
        &mut self,
        app: &crate::expr::ApplyExpr,
        locals: &mut LPooled<Vec<ArcStr>>,
        s: &mut Summary,
    ) {
        for (_, a) in app.args.iter() {
            self.walk(a, locals, s);
        }
        let mut f = &*app.function;
        loop {
            match &f.kind {
                ExprKind::ExplicitParens(inner) => f = inner,
                ExprKind::BinOp {
                    op: BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample,
                    lhs,
                    rhs,
                } => {
                    self.walk(lhs, locals, s);
                    f = rhs;
                }
                _ => break,
            }
        }
        match &f.kind {
            ExprKind::Lambda(lam) => self.walk_inline_lambda(lam, locals, s),
            ExprKind::Builtin(_) => s.dynamic_call(),
            ExprKind::Ref { name } if !is_local_name(name, locals) => {
                let Ok(Some((_, bind))) = self.env.lookup_bind(&self.scope, name) else {
                    s.dynamic_call();
                    return;
                };
                if self.detail == Detail::Ids {
                    s.reads.ids.insert(bind.id);
                }
                if self.ctx.env.trait_methods.contains_key(&bind.id)
                    || self.ctx.var_written(bind.id)
                {
                    s.dynamic_call();
                    return;
                }
                let callee = self
                    .ctx
                    .bind_to_lambda
                    .get(&bind.id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
                    .or_else(|| {
                        self.ctx
                            .fn_forward_resolutions
                            .get(&bind.id)
                            .and_then(|lid| lambda_def(self.ctx, *lid))
                    });
                let Some(callee) = callee else {
                    s.dynamic_call();
                    return;
                };
                let env = &self.ctx.env;
                let cft = callee.sig();
                if cft.rtype.holds_abstract(env)
                    || (cft.rtype.holds_unknown(env) && self.may_abstract)
                {
                    self.may_abstract = true;
                }
                if cft.rtype.reaches_out(env)
                    || (cft.rtype.holds_unknown(env) && self.may_ref)
                {
                    self.may_ref = true;
                }
                match &callee.origin {
                    DefOrigin::Runtime(_) => s.dynamic_call(),
                    DefOrigin::Source { kind: DefKind::BuiltIn(bname), .. } => {
                        s.ordered |= self.ctx.builtin_ordered(bname);
                        let reaches =
                            cft.args.iter().any(|a| formal_reaches(cft, &a.typ, env))
                                || cft
                                    .vargs
                                    .as_ref()
                                    .is_some_and(|t| formal_reaches(cft, t, env));
                        let hooks = cft.args.iter().any(|a| {
                            a.typ.holds_abstract(env)
                                || (a.typ.holds_unknown(env) && self.may_abstract)
                        }) || cft.vargs.as_ref().is_some_and(|t| {
                            t.holds_abstract(env)
                                || (t.holds_unknown(env) && self.may_abstract)
                        }) || cft.rtype.holds_abstract(env)
                            || (cft.rtype.holds_unknown(env) && self.may_abstract);
                        if reaches {
                            s.dynamic_call();
                        } else if hooks {
                            s.hook_reads();
                        }
                    }
                    DefOrigin::Source { kind: DefKind::Expr, .. } => {
                        let pass_abstract = self.may_abstract
                            && (cft.args.iter().any(|a| a.typ.holds_unknown(env))
                                || cft
                                    .vargs
                                    .as_ref()
                                    .is_some_and(|t| t.holds_unknown(env)));
                        let pass_ref = self.may_ref
                            && (cft.args.iter().any(|a| a.typ.holds_unknown(env))
                                || cft
                                    .vargs
                                    .as_ref()
                                    .is_some_and(|t| t.holds_unknown(env)));
                        summarize_def(
                            callee,
                            None,
                            pass_abstract,
                            pass_ref,
                            self.ctx,
                            self.detail,
                            self.seen,
                            s,
                        );
                    }
                    DefOrigin::Source {
                        kind: DefKind::Collection(intrinsic), ..
                    } => {
                        if matches!(
                            intrinsic,
                            CollectionIntrinsic::Map(_, Flavor::CMap)
                                | CollectionIntrinsic::Fold(Flavor::CMap)
                        ) {
                            self.saw_hook_op = true;
                        }
                        // A collection intrinsic invokes its function argument(s) over
                        // element values; summarize any inline/known callback args.
                        let mut pos = 0usize;
                        let pos_formals: SmallVec<[&Type; 4]> = cft
                            .args
                            .iter()
                            .filter(|a| a.is_positional())
                            .map(|a| &a.typ)
                            .collect();
                        for (label, arg_expr) in app.args.iter() {
                            let ftyp = match label {
                                Some(l) => cft
                                    .args
                                    .iter()
                                    .find(|a| a.label() == Some(l))
                                    .map(|a| &a.typ),
                                None => {
                                    let t = pos_formals
                                        .get(pos)
                                        .copied()
                                        .or(cft.vargs.as_ref());
                                    pos += 1;
                                    t
                                }
                            };
                            if !ftyp.is_none_or(|t| formal_reaches(cft, t, env)) {
                                continue;
                            }
                            let mut a = arg_expr;
                            loop {
                                match &a.kind {
                                    ExprKind::ExplicitParens(inner) => a = inner,
                                    ExprKind::BinOp {
                                        op:
                                            BinOp::Sample
                                            | BinOp::StrictSample
                                            | BinOp::BankedSample,
                                        rhs,
                                        ..
                                    } => a = rhs,
                                    _ => break,
                                }
                            }
                            match &a.kind {
                                ExprKind::Lambda(lam) => {
                                    self.walk_inline_lambda(lam, locals, s)
                                }
                                ExprKind::Ref { name }
                                    if !is_local_name(name, locals) =>
                                {
                                    let resolved = self
                                        .env
                                        .lookup_bind(&self.scope, name)
                                        .ok()
                                        .flatten()
                                        .map(|(_, b)| b.id)
                                        .filter(|id| {
                                            !self.ctx.var_written(*id)
                                                && !self
                                                    .ctx
                                                    .env
                                                    .trait_methods
                                                    .contains_key(id)
                                        })
                                        .and_then(|id| {
                                            self.ctx
                                                .bind_to_lambda
                                                .get(&id)
                                                .and_then(|v| {
                                                    v.downcast_ref::<LambdaDef>()
                                                })
                                                .or_else(|| {
                                                    self.ctx
                                                        .fn_forward_resolutions
                                                        .get(&id)
                                                        .and_then(|lid| {
                                                            lambda_def(self.ctx, *lid)
                                                        })
                                                })
                                        });
                                    match resolved {
                                        Some(cb) => summarize_def(
                                            cb,
                                            None,
                                            self.may_abstract,
                                            self.may_ref,
                                            self.ctx,
                                            self.detail,
                                            self.seen,
                                            s,
                                        ),
                                        None => s.dynamic_call(),
                                    }
                                }
                                _ => s.dynamic_call(),
                            }
                        }
                    }
                }
            }
            _ => {
                self.walk(f, locals, s);
                s.dynamic_call();
            }
        }
    }
}

/// Variables named by id, those some reference points to (`refs`), those
/// written by an untraced dynamic call (`dynamic`, tainting only bindings
/// written by some lambda), or every variable (`all`)
/// (`design/dependency_summaries.md` §2).
#[derive(Default)]
pub(super) struct Vars {
    pub(super) all: bool,
    pub(super) refs: bool,
    pub(super) dynamic: bool,
    pub(super) ids: LPooled<IntSet<BindId>>,
}

impl Vars {
    pub(super) fn is_empty(&self) -> bool {
        !self.all && !self.refs && !self.dynamic && self.ids.is_empty()
    }

    pub(super) fn unknown(&self) -> bool {
        self.all || self.refs
    }

    /// Add `other`; whether anything was added.
    pub(super) fn union(&mut self, other: &Vars) -> bool {
        if self.all {
            return false;
        }
        if other.all {
            self.all = true;
            self.ids.clear();
            return true;
        }
        let refs = !self.refs && other.refs;
        self.refs |= other.refs;
        let dyn_ = !self.dynamic && other.dynamic;
        self.dynamic |= other.dynamic;
        let n = self.ids.len();
        self.ids.extend(other.ids.iter().copied());
        refs || dyn_ || self.ids.len() != n
    }

    /// Where `self` and `other` meet: `Some(None)` when either is a
    /// reference or an unknown, else the id they share.
    pub(super) fn meeting(&self, other: &Vars) -> Option<Option<BindId>> {
        match (self.unknown(), other.unknown()) {
            (true, _) => (!other.is_empty()).then_some(None),
            (_, true) => (!self.is_empty()).then_some(None),
            _ => {
                let (small, large) = if self.ids.len() <= other.ids.len() {
                    (&self.ids, &other.ids)
                } else {
                    (&other.ids, &self.ids)
                };
                small.iter().find(|id| large.contains(id)).map(|id| Some(*id))
            }
        }
    }
}

/// What a summary keeps: the variables read and written, or only
/// whether reads are unknown (through a reference, an opaque call), with
/// the ordered and unbound bits.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Detail {
    Ids,
    Flags,
}

/// What code reads and writes, following statically resolved calls,
/// and whether it may call an ordered builtin ([`crate::BuiltIn::ORDERED`]).
#[derive(Default)]
pub(super) struct Summary {
    pub(super) reads: Vars,
    pub(super) writes: Vars,
    pub(super) ordered: bool,
    /// It calls a site not bound yet whose bind may resolve it, a static
    /// target or a slot site's own call (opaque until it is).
    pub(super) unbound: bool,
    /// It may make a reference, which publishes its cell in the cycle it
    /// fires: its own, a callee's, or an opaque call's, whose body no
    /// summary holds.
    pub(super) makes_refs: bool,
}

impl Summary {
    /// Drop `id` from its reads and writes.
    fn forget(&mut self, id: BindId) {
        self.reads.ids.remove(&id);
        self.writes.ids.remove(&id);
    }

    fn opaque(&mut self) {
        self.reads.all = true;
        self.writes.all = true;
        self.ordered = true;
        self.makes_refs = true;
    }

    /// A `#[pure]` core-trait hook (`Eq`, `Ord`, `Display`) writes nothing
    /// and performs no ordered effects, so it only marks reads unknown.
    fn hook_reads(&mut self) {
        self.reads.all = true;
    }

    /// An untraced dynamic call may read anything, write through a reference
    /// or to a binding written by some lambda, run ordered effects, or make
    /// references.
    fn dynamic_call(&mut self) {
        self.reads.all = true;
        self.writes.refs = true;
        self.writes.dynamic = true;
        self.ordered = true;
        self.makes_refs = true;
    }

    pub(super) fn union(&mut self, other: &Summary) -> bool {
        let r = self.reads.union(&other.reads);
        let o = !self.ordered && other.ordered;
        self.ordered |= other.ordered;
        let u = !self.unbound && other.unbound;
        self.unbound |= other.unbound;
        let m = !self.makes_refs && other.makes_refs;
        self.makes_refs |= other.makes_refs;
        self.writes.union(&other.writes) || r || o || u || m
    }
}

/// Whether `n` itself may run a core-trait impl (`Eq`, `Ord`,
/// `Display`): a comparison or a print of a value that can hold an
/// abstract one, a map literal or lookup keyed by one, a builtin handed
/// one, or a kernel whose region holds one.
fn runs_hooks(n: &Node, ctx: &CompileCtx) -> bool {
    let holds = |n: &Node| n.typ().holds_abstract(&ctx.env);
    match n.view() {
        NodeView::Eq(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Ne(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Lt(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Gt(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Lte(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Gte(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::Cmp(o) => holds(&o.lhs) || holds(&o.rhs),
        NodeView::StringInterpolate(si) => si.args.iter().any(holds),
        NodeView::Map(m) => m.n.iter().step_by(2).any(holds),
        NodeView::MapRef(mr) => holds(&mr.key),
        NodeView::TypeCast(tc) => holds(&tc.n) || tc.target.holds_abstract(&ctx.env),
        NodeView::MapQ(m) => m.flavor() == Flavor::CMap && (holds(&m.source) || holds(n)),
        NodeView::FoldQ(f) => f.flavor() == Flavor::CMap && holds(&f.source),
        NodeView::ByRef(b) => b.has_abstract_key(&ctx.env),
        NodeView::CallSite(cs)
            if matches!(cs.resolved_apply(), Some(ApplyView::BuiltIn(_)))
                || (cs.resolved_apply().is_none() && calls_builtin(cs, ctx)) =>
        {
            cs.arg_nodes().any(holds) || holds(n)
        }
        NodeView::FusedKernel(k) => k.facts().hooks,
        _ => false,
    }
}

/// What a fused region keeps of the nodes it replaced, callees
/// excluded, for the analyses that walk past it.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct RegionFacts {
    /// It may run a core-trait impl, whose reads its feeders do not show.
    pub(crate) hooks: bool,
    /// A raise in it goes to a handler.
    pub(crate) raises: bool,
    /// It calls a recursive definition.
    pub(crate) recurses: bool,
    /// It performs an `Effect::Io` call, its callees' included.
    pub(crate) io: bool,
}

impl Pack for RegionFacts {
    fn encoded_len(&self) -> usize {
        1
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let bits = self.hooks as u8
            | (self.raises as u8) << 1
            | (self.recurses as u8) << 2
            | (self.io as u8) << 3;
        Ok(buf.put_u8(bits))
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let bits = u8::decode(buf)?;
        if bits > 15 {
            return Err(PackError::InvalidFormat);
        }
        Ok(Self {
            hooks: bits & 1 != 0,
            raises: bits & 2 != 0,
            recurses: bits & 4 != 0,
            io: bits & 8 != 0,
        })
    }
}

/// The [`RegionFacts`] of the region `n`.
pub(crate) fn region_facts(n: &Node, ctx: &CompileCtx) -> RegionFacts {
    let mut f = RegionFacts::default();
    fusion::for_each_node(n, &mut |x| {
        f.hooks |= runs_hooks(x, ctx);
        f.recurses |= calls_recursive(x, ctx);
        let facts = node_facts(x, ctx, OwnTargets::All, None, &mut |cs| {
            callee_facts(cs, None, ctx, &Unresolved::ASYNC, &mut |_| ())
        });
        f.raises |= facts.event;
        f.io |= facts.io;
    });
    f
}

/// `n`'s own reads and writes into `s`, and the instances its calls
/// reach into `callees`. A write or read through a reference, a call
/// with no static target, a dynamic module, and a builtin handed a
/// reference or a function that may write touch every variable; a builtin
/// handed only functions that write nothing reads every variable.
/// A call with no static target is opaque: what it calls may change at
/// any bind. Only `current`, a slot site's own call, which the site
/// decides again when its callback rebinds, counts as the instance it
/// calls now.
pub(super) fn local_summary(
    n: &Node,
    current: Option<&Node>,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    s: &mut Summary,
    callees: &mut SmallVec<[LambdaInstanceId; 4]>,
) {
    fusion::for_each_node(n, &mut |x| {
        own_access(x, current, graph, ctx, detail, s, callees);
    })
}

/// The children an access summary walks: a kernel reads only through
/// its feeders.
pub(super) fn access_children<'a>(n: &'a Node, f: &mut dyn FnMut(&'a Node)) {
    match n.view() {
        NodeView::FusedKernel(k) => k.feeders().iter().for_each(f),
        _ => fusion::for_each_child(n, f),
    }
}

/// [`local_summary`] of `x` alone, its children aside.
pub(super) fn own_access(
    x: &Node,
    current: Option<&Node>,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    s: &mut Summary,
    callees: &mut SmallVec<[LambdaInstanceId; 4]>,
) {
    let ids = detail == Detail::Ids;
    match x.view() {
        NodeView::ByRef(_) => {
            s.makes_refs = true;
            if runs_hooks(x, ctx) {
                s.hook_reads();
            }
        }
        NodeView::Ref(r) => {
            if ids {
                s.reads.ids.insert(r.id);
            }
        }
        // through the core-trait impls its region may run, and bare Ref feeders
        // that `fusion::for_each_child` omits
        NodeView::FusedKernel(k) => {
            if k.facts().hooks {
                s.hook_reads()
            }
            if ids {
                for f in k.feeders() {
                    if let NodeView::Ref(r) = f.view() {
                        s.reads.ids.insert(r.id);
                    }
                }
            }
        }
        NodeView::Connect(c) => {
            if ids {
                s.writes.ids.insert(c.id);
            }
        }
        NodeView::ConnectDeref(c) => {
            s.reads.refs = true;
            s.writes.refs = true;
            if ids {
                s.reads.ids.insert(c.src_id);
            }
        }
        NodeView::Deref(_) => s.reads.refs = true,
        NodeView::Module(m) if is_dynamic_module(m) => s.opaque(),
        NodeView::CallSite(cs) => {
            if let Some(t) = cs.static_target()
                && graph.instances.contains_key(&t.instance)
            {
                return callees.push(t.instance);
            }
            let current = current.is_some_and(|c| std::ptr::eq(c, x));
            let forwarded = match cs.fnode().view() {
                NodeView::Ref(r) if !ctx.var_written(r.id) => {
                    ctx.fn_forward_resolutions.get(&r.id).copied()
                }
                _ => None,
            };
            match cs.resolved_apply() {
                Some(ApplyView::Lambda(g))
                    if (current || forwarded == Some(g.id()))
                        && graph.instances.contains_key(&g.instance_id()) =>
                {
                    return callees.push(g.instance_id());
                }
                Some(ApplyView::Opaque) => {
                    s.ordered = true;
                    return s.dynamic_call();
                }
                Some(ApplyView::BuiltIn(name))
                    if current
                        || cs.bound_statically()
                        || forwarded.is_some_and(|lid| {
                            lambda_def(ctx, lid).is_some_and(|d| d.is_builtin())
                        }) =>
                {
                    s.ordered |= ctx.builtin_ordered(name);
                    builtin_access(cs, ctx, detail, s);
                    if builtin_compares_places(cs, name, ctx) {
                        s.reads.refs = true;
                    }
                    if cs.arg_nodes().any(|a| a.typ().holds_abstract(&ctx.env))
                        || cs.typ().holds_abstract(&ctx.env)
                    {
                        s.hook_reads();
                    }
                    if (s.reads.all || s.writes.all || s.writes.dynamic)
                        && gxdbg_seqplan()
                    {
                        eprintln!("SEQPLAN   opaque builtin {}", cs.fnode().spec());
                    }
                    return;
                }
                _ => (),
            }
            if let NodeView::Ref(r) = cs.fnode().view()
                && let Some(ids) = graph.self_binds.get(&r.id)
                && can_use_self_bind(cs, r.id, ctx)
            {
                return callees.extend(ids.iter().copied());
            }
            if gxdbg_seqplan() {
                eprintln!(
                    "SEQPLAN   opaque call {} at {} static={} applied={}",
                    cs.spec(),
                    cs.spec().pos,
                    cs.static_target().is_some(),
                    match cs.resolved_apply() {
                        Some(ApplyView::Lambda(_)) => "lambda",
                        Some(ApplyView::BuiltIn(_)) => "builtin",
                        Some(ApplyView::Opaque) => "opaque",
                        None => "none",
                    }
                );
            }
            s.unbound |= cs.resolved_apply().is_none()
                && (cs.static_target().is_some() || current || forwarded.is_some());
            s.dynamic_call()
        }
        // a comparison, print, or map operation over an abstract value runs
        // its `#[pure]` core-trait impl, whose reads no summary holds
        _ if runs_hooks(x, ctx) => s.hook_reads(),
        _ if compares_places(x, &ctx.env) => s.reads.refs = true,
        NodeView::Bind(_)
        | NodeView::Lambda(_)
        | NodeView::Block(_)
        | NodeView::Module(_)
        | NodeView::MapQ(_)
        | NodeView::FoldQ(_)
        | NodeView::Select(_)
        | NodeView::Catch(_)
        | NodeView::SeqGuard(_)
        | NodeView::SeqAbort(_)
        | NodeView::SeqMachine(_)
        | NodeView::SeqCapture(_)
        | NodeView::Qop(_)
        | NodeView::ExplicitParens(_)
        | NodeView::ForkControl(_)
        | NodeView::TypeCast(_)
        | NodeView::StringInterpolate(_)
        | NodeView::Any(_)
        | NodeView::Never(_)
        | NodeView::Sample(_)
        | NodeView::Struct(_)
        | NodeView::StructWith(_)
        | NodeView::Tuple(_)
        | NodeView::Variant(_)
        | NodeView::Construct(_)
        | NodeView::Array(_)
        | NodeView::ListLit(_)
        | NodeView::Map(_)
        | NodeView::StructRef(_)
        | NodeView::TupleRef(_)
        | NodeView::ArrayRef(_)
        | NodeView::ArraySlice(_)
        | NodeView::MapRef(_)
        | NodeView::Add(_)
        | NodeView::Sub(_)
        | NodeView::Mul(_)
        | NodeView::Div(_)
        | NodeView::Mod(_)
        | NodeView::CheckedAdd(_)
        | NodeView::CheckedSub(_)
        | NodeView::CheckedMul(_)
        | NodeView::CheckedDiv(_)
        | NodeView::CheckedMod(_)
        | NodeView::Eq(_)
        | NodeView::Ne(_)
        | NodeView::Lt(_)
        | NodeView::Gt(_)
        | NodeView::Lte(_)
        | NodeView::Gte(_)
        | NodeView::Cmp(_)
        | NodeView::And(_)
        | NodeView::Or(_)
        | NodeView::Not(_)
        | NodeView::Neg(_)
        | NodeView::Constant(_)
        | NodeView::TypeDef(_)
        | NodeView::Impl(_)
        | NodeView::Nop(_) => (),
    }
}

/// The summary of every instance `roots` reach: its body's reads and
/// writes joined with its callees', less its own bindings (its formals and
/// what its body binds), which only a fresh activation of it reaches,
/// except those a lambda in it captures: a closure it hands to a fresh
/// activation of itself reads the caller's.
pub(super) fn instance_summaries(
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    roots: impl IntoIterator<Item = LambdaInstanceId>,
) -> LPooled<IntMap<LambdaInstanceId, Summary>> {
    let mut callees: LPooled<IntMap<LambdaInstanceId, SmallVec<[LambdaInstanceId; 4]>>> =
        LPooled::take();
    let mut sums: LPooled<IntMap<LambdaInstanceId, Summary>> = LPooled::take();
    let mut stack: LPooled<Vec<LambdaInstanceId>> = roots.into_iter().collect();
    while let Some(i) = stack.pop() {
        if sums.contains_key(&i) {
            continue;
        }
        let Some(g) = graph.instances.get(&i) else { continue };
        let mut s = Summary::default();
        let mut cs = SmallVec::new();
        local_summary(g.body(), None, graph, ctx, detail, &mut s, &mut cs);
        if detail == Detail::Ids {
            let mut own: LPooled<IntSet<BindId>> = LPooled::take();
            let mut refs = Refs::without_callees();
            g.body().refs(&mut refs);
            refs.with_bound(|id| {
                own.insert(id);
            });
            g.args().iter().for_each(|p| {
                p.ids(&mut |id| {
                    own.insert(id);
                })
            });
            own.iter().for_each(|id| s.forget(*id));
            fusion::for_each_node(g.body(), &mut |x| {
                lambda_captures(x, &mut s.reads, &mut |id| own.contains(&id))
            });
        }
        stack.extend(cs.iter().copied());
        sums.insert(i, s);
        callees.insert(i, cs);
    }
    for cs in callees.values_mut() {
        cs.retain(|c| sums.contains_key(c));
    }
    let components = components(&callees);
    for c in components.components.iter().rev() {
        let members = components.members(c);
        let mut acc = Summary::default();
        for i in members.iter() {
            acc.union(&sums[i]);
            for callee in callees[i].iter().filter(|c| !members.contains(c)) {
                acc.union(&sums[callee]);
            }
        }
        for i in members.iter() {
            let s = sums.get_mut(i).unwrap();
            *s = Summary::default();
            s.union(&acc);
        }
    }
    sums
}

/// What each of `children` reads, writes and calls, its callees
/// included, over `graph`, theirs.
pub(super) fn accesses<'a>(
    children: impl Iterator<Item = &'a Node>,
    graph: &StaticCallGraph<'a>,
    ctx: &CompileCtx,
    detail: Detail,
    sites: Sites,
) -> LPooled<Vec<Summary>> {
    let locals = local_summaries(children, graph, ctx, detail, sites);
    let sums = instance_summaries(
        graph,
        ctx,
        detail,
        locals.iter().flat_map(|(_, cs)| cs.iter().copied()),
    );
    with_callees(&locals, &sums)
}

/// Whether the children are a slot site's slot calls, each of which
/// counts as the instance it calls now.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Sites {
    Statements,
    Slots,
}

/// Each of `children`'s own reads, writes and calls, and its callees.
pub(super) fn local_summaries<'a>(
    children: impl Iterator<Item = &'a Node>,
    graph: &StaticCallGraph<'_>,
    ctx: &CompileCtx,
    detail: Detail,
    sites: Sites,
) -> LPooled<Vec<(Summary, SmallVec<[LambdaInstanceId; 4]>)>> {
    children
        .map(|n| {
            let mut s = Summary::default();
            let mut cs = SmallVec::new();
            let current = (sites == Sites::Slots).then_some(n);
            local_summary(n, current, graph, ctx, detail, &mut s, &mut cs);
            (s, cs)
        })
        .collect()
}

/// Each local summary joined with its callees' `sums`.
pub(super) fn with_callees(
    locals: &[(Summary, SmallVec<[LambdaInstanceId; 4]>)],
    sums: &IntMap<LambdaInstanceId, Summary>,
) -> LPooled<Vec<Summary>> {
    locals
        .iter()
        .map(|(local, cs)| {
            let mut access = Summary::default();
            access.union(local);
            cs.iter().filter_map(|c| sums.get(c)).for_each(|sum| {
                access.union(sum);
            });
            access
        })
        .collect()
}
