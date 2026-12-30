use super::{
    ISSUE_INPUT, SEQ_READS, block, callee_ref, direct_lambda, entry_fire, entry_snapshot,
    guard, inline_lambda, is_function, let_bind, note_lowered, pat_bind, qop, r#ref,
    ref_key, select, with_attr,
};
use crate::{
    BindId, SourcePosition,
    env::{Bind, Env, Glob, ImportEntry, chain_levels, scope_is_under},
    expr::{
        ApplyExpr, Arg, ArgKind, Attr, BinOp, BindExpr, CatchExpr, ConnectKind, Expr,
        ExprId, ExprKind, LambdaBody, LambdaExpr, ModPath, ModuleKind, Name, Origin,
        SelectExpr, SeqExpr, SeqKind, SeqTrigger, Sig, SigKind, StructurePattern,
        TraitExpr, TryWithExpr,
    },
    ide::IdeMode,
    mod_root,
    stack::ensure_sufficient,
    typ::Type,
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    collections::hash_map::Entry,
    iter, mem,
    sync::atomic::{AtomicU64, Ordering},
};
use triomphe::Arc;

static NEXT_REW_SCOPE: AtomicU64 = AtomicU64::new(0);

fn fresh_rew_block(parent: &ModPath) -> ModPath {
    let id = NEXT_REW_SCOPE.fetch_add(1, Ordering::Relaxed);
    let comp = format_compact!("#rew{id}");
    ModPath(parent.0.append(comp.as_str()))
}

/// What a step's entry snapshot ([`Redirect::Entry`]) stands over: dropping
/// the entry snapshot (for a write, `&`, a call's function, `live`, or a
/// nested `seq`) restores this base instead of falling back to an unbound
/// `seq let`/`with(e)` name or a bare trigger's live variable.
#[derive(Clone, PartialEq, Eq)]
pub(super) enum EntryBase {
    Source,
    Local,
    Cell(ArcStr),
    Snapshot(ArcStr),
}

/// Where the rewrite sends a name. A cell (a `seq let` trigger's name, a
/// try's `e`) takes every use. A snapshot (a trigger's value), a capture
/// (a `seqq` request's external values) and an entry (a step's snapshot)
/// take only reads: a write, a `&` or a call's function reaches the
/// variable itself (or the underlying cell for an entry over one). A nested
/// seq takes its own entries, and a `live` neither. A local identifies a
/// completed let for later steps' snapshots and hides outer bindings of the
/// same name.
/// A function is a local or outer name bound to a function: it stays
/// itself, and an issued call takes it at the call site, where the call
/// resolves it.
#[derive(Clone, PartialEq, Eq)]
pub(super) enum Redirect {
    Cell(ArcStr),
    Snapshot(ArcStr),
    Capture(ArcStr),
    Entry(ArcStr, EntryBase),
    Local(ArcStr),
    Function(ArcStr),
    /// A pattern bind of a scrutinee read live: read live, as its source.
    Live(ArcStr),
}

impl Redirect {
    fn name(&self) -> &ArcStr {
        match self {
            Self::Cell(n)
            | Self::Snapshot(n)
            | Self::Capture(n)
            | Self::Entry(n, _)
            | Self::Local(n)
            | Self::Function(n)
            | Self::Live(n) => n,
        }
    }

    fn lowered_written<'a>(&'a self, written: &'a str) -> &'a str {
        match self {
            Self::Entry(_, EntryBase::Cell(c)) => c.as_str(),
            _ => written,
        }
    }

    fn cell(&self) -> Option<&ArcStr> {
        match self {
            Self::Cell(c) | Self::Entry(_, EntryBase::Cell(c)) => Some(c),
            _ => None,
        }
    }

    fn without_entry(&self) -> Option<Self> {
        match self {
            Self::Entry(_, EntryBase::Source | EntryBase::Local) => None,
            Self::Entry(_, EntryBase::Cell(c)) => Some(Self::Cell(c.clone())),
            Self::Entry(_, EntryBase::Snapshot(c)) => Some(Self::Snapshot(c.clone())),
            other => Some(other.clone()),
        }
    }

    fn without_snapshots(&self) -> Option<Self> {
        match self.without_entry()? {
            Self::Snapshot(_) | Self::Capture(_) => None,
            other => Some(other),
        }
    }
}

pub(super) type Names = AHashMap<ArcStr, Redirect>;

#[derive(Clone, Copy)]
pub(super) enum Rewrite<'a> {
    Bindings,
    Issue(Issue<'a>),
}

/// How a step issues its calls: on the machine's `pc`.
#[derive(Clone, Copy)]
pub(super) struct Issue<'a> {
    pub(super) pc: &'a str,
}

/// How a name in a seq's text resolves: the env and scope the seq stands in.
#[derive(Clone, Copy)]
pub(super) struct Resolve<'a> {
    pub(super) env: &'a Env,
    pub(super) scope: &'a ModPath,
}

impl<'a> Resolve<'a> {
    pub(super) fn new(env: &'a Env, scope: &'a ModPath) -> Self {
        Self { env, scope }
    }
}

#[cfg(test)]
thread_local! {
    static REWRITER_BUILDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static LOCAL_BINDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
pub(super) fn reset_rewrite_stats() {
    REWRITER_BUILDS.with(|c| c.set(0));
    LOCAL_BINDS.with(|c| c.set(0));
}

#[cfg(test)]
pub(super) fn rewrite_stats() -> (usize, usize) {
    (REWRITER_BUILDS.with(|c| c.get()), LOCAL_BINDS.with(|c| c.get()))
}

fn bind_local(
    env: &mut Env,
    dummy_ori: &Arc<Origin>,
    scope: &ModPath,
    name: &str,
) -> BindId {
    #[cfg(test)]
    LOCAL_BINDS.with(|c| c.set(c.get() + 1));
    env.bind_variable(
        scope,
        name,
        Type::Bottom,
        SourcePosition::NOWHERE,
        dummy_ori.clone(),
    )
    .id
}

fn bind_pattern(
    env: &mut Env,
    dummy_ori: &Arc<Origin>,
    scope: &ModPath,
    p: &StructurePattern,
) {
    p.with_names(&mut |n| {
        bind_local(env, dummy_ori, scope, n.as_str());
    });
}

fn populate_dynamic_mods_in(
    env: &mut Env,
    scope: &ModPath,
    e: &Expr,
    dummy_ori: &Arc<Origin>,
) {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Block { .. }
        | ExprKind::Lambda(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_) => (),
        ExprKind::Select(s) => populate_dynamic_mods_in(env, scope, &s.arg, dummy_ori),
        ExprKind::Catch(c) => {
            if let Some(m) = c.role.manual() {
                populate_dynamic_mods_in(env, scope, m, dummy_ori);
            }
        }
        ExprKind::Seq(s) => {
            if matches!(s.kind, SeqKind::Fresh)
                && let Some(t) = &s.trigger
            {
                populate_dynamic_mods_in(env, scope, t.expr(), dummy_ori);
            }
        }
        ExprKind::SeqMachine(m) => populate_dynamic_mods_in(env, scope, &m.pc, dummy_ori),
        ExprKind::SeqCapture(c) => {
            populate_dynamic_mods_in(env, scope, &c.snapshot, dummy_ori);
            populate_dynamic_mods_in(env, scope, &c.live, dummy_ori);
        }
        ExprKind::Module { name, value } => {
            if let ModuleKind::Dynamic { sig, source } = &**value {
                populate_dynamic_mods_in(env, scope, source, dummy_ori);
                let mod_scope = ModPath(scope.append(name));
                env.bind_sig_for_names(&mod_scope, sig, &[], dummy_ori);
            }
        }
        _ => {
            e.for_each_child(&mut |c| populate_dynamic_mods_in(env, scope, c, dummy_ori))
        }
    })
}

fn populate_mod_body(
    env: &mut Env,
    mod_scope: &ModPath,
    exprs: &[Expr],
    dummy_ori: &Arc<Origin>,
) {
    let mut noop =
        |_: CompactString, _: ImportEntry, _: SourcePosition, _: &Arc<Origin>| {};
    let replace = env.replace_imports();
    let _: Result<(), std::convert::Infallible> = env.walk_stmts_with_uses(
        mod_scope,
        true,
        replace,
        exprs,
        dummy_ori,
        |_| {},
        &mut noop,
        |env, _, e| {
            match &e.kind {
                ExprKind::Use { .. } | ExprKind::Trait(_) => (),
                ExprKind::Bind(b) => {
                    if Env::declares_module(&b.value) {
                        populate_dynamic_mods_in(env, mod_scope, &b.value, dummy_ori);
                    }
                    bind_pattern(env, dummy_ori, mod_scope, &b.pattern);
                }
                ExprKind::Module { name, value } => match &**value {
                    ModuleKind::Resolved { exprs, sig, .. } => populate_static_mod(
                        env,
                        mod_scope,
                        name,
                        sig.as_ref(),
                        exprs,
                        dummy_ori,
                    ),
                    ModuleKind::Dynamic { sig, source } => {
                        if Env::declares_module(source) {
                            populate_dynamic_mods_in(env, mod_scope, source, dummy_ori);
                        }
                        let sub = ModPath(mod_scope.append(name));
                        env.bind_sig_for_names(&sub, sig, &[], dummy_ori);
                    }
                    ModuleKind::Unresolved { .. } => (),
                },
                _ if Env::declares_module(e) => {
                    populate_dynamic_mods_in(env, mod_scope, e, dummy_ori);
                }
                _ => (),
            }
            Ok(())
        },
    );
}

fn populate_static_mod(
    env: &mut Env,
    scope: &ModPath,
    name: &Name,
    sig: Option<&Sig>,
    exprs: &[Expr],
    dummy_ori: &Arc<Origin>,
) {
    let mod_scope = ModPath(scope.append(name));
    match sig {
        None => {
            env.lexical.modules.insert_cow(mod_scope.clone());
            populate_mod_body(env, &mod_scope, exprs, dummy_ori);
        }
        Some(sig) => {
            let mut inner_lexical = env.lexical.clone();
            inner_lexical.modules.insert_cow(mod_scope.clone());
            env.bind_sig_for_names(&mod_scope, sig, exprs, dummy_ori);
            env.swap_lexical(&mut inner_lexical);
            populate_mod_body(env, &mod_scope, exprs, dummy_ori);
            env.swap_lexical(&mut inner_lexical);
            env.export_sig_modules(&inner_lexical, &mod_scope, sig);
        }
    }
}

/// Spell an outer binding `bind` as a `ModPath` valid at `base_scope` in
/// `base_env`, avoiding `avoid` when another spelling exists.
fn spell_outer_bind(
    base_env: &Env,
    base_scope: &ModPath,
    bind: &Bind,
    avoid: Option<&ModPath>,
) -> Option<ModPath> {
    let ok = |cand: ModPath| -> Option<ModPath> {
        if avoid == Some(&cand) {
            return None;
        }
        base_env
            .lookup_bind(base_scope, &cand)
            .ok()
            .flatten()
            .is_some_and(|(_, b)| b.id == bind.id)
            .then_some(cand)
    };
    let mroot = mod_root(&base_scope.0);
    fn has_block(s: &str) -> bool {
        Path::parts(s).any(crate::is_block_component)
    }
    fn strip_prefix_segs<'s>(full: &'s str, prefix: &str) -> Option<&'s str> {
        if !scope_is_under(full, prefix) {
            return None;
        }
        let rest = if prefix == "/" {
            full.trim_start_matches('/')
        } else if full == prefix {
            ""
        } else {
            full[prefix.len()..].trim_start_matches('/')
        };
        (!has_block(rest)).then_some(rest)
    }
    if let Some(rest) = strip_prefix_segs(&bind.scope.0, mroot)
        && !rest.is_empty()
    {
        let cand = ModPath::from(Path::parts(rest).chain([bind.name.as_str()]));
        if let Some(hit) = ok(cand) {
            return Some(hit);
        }
    }
    if !has_block(&bind.scope.0) && !bind.scope.0.is_empty() && &*bind.scope.0 != "/" {
        let cand = ModPath::from(Path::parts(&bind.scope.0).chain([bind.name.as_str()]));
        if let Some(hit) = ok(cand) {
            return Some(hit);
        }
    }
    if let Some(rest) = strip_prefix_segs(&bind.scope.0, mroot) {
        let cand = ModPath::from(
            iter::once("self").chain(Path::parts(rest)).chain([bind.name.as_str()]),
        );
        if let Some(hit) = ok(cand) {
            return Some(hit);
        }
    }
    for lvl in chain_levels(&base_scope.0) {
        if lvl == mroot {
            break;
        }
        if let Some(rest) = strip_prefix_segs(&bind.scope.0, lvl)
            && !rest.is_empty()
        {
            let cand = ModPath::from(Path::parts(rest).chain([bind.name.as_str()]));
            if let Some(hit) = ok(cand) {
                return Some(hit);
            }
        }
    }
    let proot = base_env.package_root(&base_scope.0);
    if let Some(rest) = strip_prefix_segs(&bind.scope.0, proot) {
        let cand = ModPath::from(
            iter::once("package").chain(Path::parts(rest)).chain([bind.name.as_str()]),
        );
        if let Some(hit) = ok(cand) {
            return Some(hit);
        }
    }
    for k in 1usize.. {
        let Ok(anchor) = base_env.super_anchor(&base_scope.0, k) else { break };
        if let Some(rest) = strip_prefix_segs(&bind.scope.0, anchor) {
            let cand = ModPath::from(
                iter::repeat_n("super", k)
                    .chain(Path::parts(rest))
                    .chain([bind.name.as_str()]),
            );
            if let Some(hit) = ok(cand) {
                return Some(hit);
            }
        }
    }
    if let Some(hit) = ok(ModPath::from([bind.name.as_str()])) {
        return Some(hit);
    }
    for lvl in chain_levels(&base_scope.0) {
        let kept = base_env.kept_names(lvl);
        let Some(sn) = kept.as_ref().or_else(|| base_env.names.get(lvl)) else {
            continue;
        };
        for (alias, entry) in sn.imports.iter() {
            if entry.name == bind.name
                && let Some(hit) = ok(ModPath::from([alias.as_str()]))
            {
                return Some(hit);
            }
            let mod_target = ModPath(entry.scope.append(&entry.name));
            if let Some(rest) = strip_prefix_segs(&bind.scope.0, &mod_target.0) {
                let cand = ModPath::from(
                    iter::once(alias.as_str())
                        .chain(Path::parts(rest))
                        .chain([bind.name.as_str()]),
                );
                if let Some(hit) = ok(cand) {
                    return Some(hit);
                }
            }
        }
    }
    None
}

/// Resolve `name` at `cur_scope`, returning the bound target, any explicit
/// imports in `active_use_scopes` touched by this lookup, and whether an
/// inner `use` (explicit import or glob) in `active_use_scopes` participated.
fn lookup_with_use_trace<'e>(
    env: &'e Env,
    cur_scope: &ModPath,
    active_use_scopes: &[ModPath],
    name: &ModPath,
) -> (Option<&'e Bind>, SmallVec<[(usize, CompactString); 2]>, bool) {
    let mut saved: SmallVec<[(usize, CompactString); 4]> = SmallVec::new();
    for (si, s) in active_use_scopes.iter().enumerate() {
        if let Some(sn) = env.names.get(s) {
            for (k, e) in sn.imports.iter() {
                if e.used.swap(false, Ordering::Relaxed) {
                    saved.push((si, k.clone()));
                }
            }
        }
    }
    let hit = env.lookup_bind(cur_scope, name).ok().flatten().map(|(_, b)| b);
    let mut touched: SmallVec<[(usize, CompactString); 2]> = SmallVec::new();
    for (si, s) in active_use_scopes.iter().enumerate() {
        if let Some(sn) = env.names.get(s) {
            for (k, e) in sn.imports.iter() {
                if e.used.load(Ordering::Relaxed) {
                    touched.push((si, k.clone()));
                }
            }
        }
    }
    for (si, k) in saved {
        if let Some(sn) = env.names.get(&active_use_scopes[si])
            && let Some(e) = sn.imports.get(&k)
        {
            e.used.store(true, Ordering::Relaxed);
        }
    }
    let mut via_glob = false;
    if hit.is_some() && touched.is_empty() && !active_use_scopes.is_empty() {
        let mut parts = Path::parts(&name.0);
        if let Some(first) = parts.next() {
            let is_mod = parts.next().is_some();
            for s in active_use_scopes.iter().rev() {
                if let Some(sn) = env.names.get(s)
                    && !sn.globs.is_empty()
                {
                    let glob_hit = sn.globs.iter().any(|g| {
                        if is_mod {
                            env.glob_brings_module(g, first)
                        } else {
                            env.glob_brings_bind(g, first)
                        }
                    });
                    if glob_hit {
                        via_glob = true;
                        break;
                    }
                }
            }
        }
    }
    let via = !touched.is_empty() || via_glob;
    (hit, touched, via)
}

impl Rewrite<'_> {
    fn deferred(self) -> Self {
        match self {
            Self::Issue(_) => Self::Bindings,
            mode => mode,
        }
    }
}

/// Compiler-exact AST walker backed by a scratch [`Env`].
struct EnvScopeWalk<'a, F> {
    base_env: &'a Env,
    base_scope: &'a ModPath,
    env: Env,
    replace: bool,
    walk_modules: bool,
    track_uses: bool,
    active_use_scopes: SmallVec<[ModPath; 4]>,
    dummy_ori: Arc<Origin>,
    visit: F,
}

impl<'a, F> EnvScopeWalk<'a, F>
where
    F: FnMut(&ScopeWalkView<'_>, &'a Expr),
{
    fn new(res: Resolve<'a>, seed: &[ArcStr], visit: F) -> (Self, ModPath) {
        let mut env = res.env.clone();
        env.ide = IdeMode::Off;
        let dummy_ori = Arc::new(Origin::default());
        let seed_scope = fresh_rew_block(res.scope);
        for n in seed {
            bind_local(&mut env, &dummy_ori, &seed_scope, n.as_str());
        }
        (
            Self {
                base_env: res.env,
                base_scope: res.scope,
                env,
                replace: res.env.replace_imports(),
                walk_modules: false,
                track_uses: true,
                active_use_scopes: SmallVec::new(),
                dummy_ori,
                visit,
            },
            seed_scope,
        )
    }

    fn new_free_binds(env: &'a Env, scope: &'a ModPath, replace: bool, visit: F) -> Self {
        let mut scratch = env.clone();
        scratch.ide = IdeMode::Off;
        Self {
            base_env: env,
            base_scope: scope,
            env: scratch,
            replace,
            walk_modules: true,
            track_uses: false,
            active_use_scopes: SmallVec::new(),
            dummy_ori: Arc::new(Origin::default()),
            visit,
        }
    }

    // CR claude for claude: [dead/low] This, the `Trait` and `Impl` arms of `expr` and
    // of `walk_block_at`, `later.traits` and the trait half of `bind_sig_for_names` run
    // only for a trait or an impl inside a function body, which the compiler refuses
    // ("trait T is in a function body"). About 100 lines. Delete them, or name the
    // program that needs them. probe:
    // design/review-2026-12-26/repro/rev1228-07-trait-in-body-walk-dead.gx (rev1228-07)
    fn walk_trait_defaults(&mut self, scope: &ModPath, t: &'a TraitExpr) {
        let tpath = ModPath(scope.append(&t.name));
        if !t.methods.iter().any(|m| m.default.is_some()) {
            return;
        }
        let dscope = fresh_rew_block(scope);
        self.env.import_glob(&dscope, Glob::Module(tpath));
        for m in t.methods.iter() {
            if let Some(default) = &m.default {
                self.walk_expr(&dscope, default);
            }
        }
    }

    fn walk_static_mod_with_sig(
        &mut self,
        scope: &ModPath,
        name: &Name,
        sig: &'a Sig,
        exprs: &'a [Expr],
    ) {
        let mod_scope = ModPath(scope.append(name));
        let mut inner_lexical = self.env.lexical.clone();
        inner_lexical.modules.insert_cow(mod_scope.clone());
        self.env.bind_sig_for_names(&mod_scope, sig, exprs, &self.dummy_ori);
        self.env.swap_lexical(&mut inner_lexical);
        self.walk_block_at(&mod_scope, exprs, true, None);
        self.env.swap_lexical(&mut inner_lexical);
        self.env.export_sig_modules(&inner_lexical, &mod_scope, sig);
    }

    fn walk_block(
        &mut self,
        parent: &ModPath,
        stmts: &'a [Expr],
        prefix_name: Option<&str>,
    ) {
        let bscope = fresh_rew_block(parent);
        self.walk_block_at(&bscope, stmts, false, prefix_name);
    }

    fn walk_block_at(
        &mut self,
        bscope: &ModPath,
        stmts: &'a [Expr],
        module: bool,
        prefix_name: Option<&str>,
    ) {
        let track_uses = self.track_uses
            && stmts.iter().any(|s| matches!(s.kind, ExprKind::Use { .. }));
        let replace = self.replace;
        let dummy_ori = self.dummy_ori.clone();
        let mut env = mem::take(&mut self.env);
        let mut noop =
            |_: CompactString, _: ImportEntry, _: SourcePosition, _: &Arc<Origin>| {};
        let _: Result<(), std::convert::Infallible> = env.walk_stmts_with_uses(
            bscope,
            module,
            replace,
            stmts,
            &dummy_ori,
            |env| {
                if let Some(name) = prefix_name {
                    bind_local(env, &dummy_ori, bscope, name);
                }
            },
            &mut noop,
            |env, _, s| {
                self.env = mem::take(env);
                if track_uses && self.active_use_scopes.last() != Some(bscope) {
                    self.active_use_scopes.push(bscope.clone());
                }
                match &s.kind {
                    ExprKind::Use { .. } => (),
                    ExprKind::Trait(t) => {
                        if self.walk_modules {
                            self.walk_trait_defaults(bscope, t);
                        }
                    }
                    ExprKind::Bind(b) if b.kind.is_rec() => {
                        bind_pattern(&mut self.env, &self.dummy_ori, bscope, &b.pattern);
                        self.walk_expr(bscope, &b.value);
                    }
                    ExprKind::Bind(b) => {
                        self.walk_expr(bscope, &b.value);
                        bind_pattern(&mut self.env, &self.dummy_ori, bscope, &b.pattern);
                    }
                    _ => self.walk_expr(bscope, s),
                }
                *env = mem::take(&mut self.env);
                Ok(())
            },
        );
        self.env = env;
        if track_uses && self.active_use_scopes.last() == Some(bscope) {
            self.active_use_scopes.pop();
        }
    }

    fn walk_expr(&mut self, scope: &ModPath, e: &'a Expr) {
        ensure_sufficient(|| {
            {
                let view = ScopeWalkView {
                    base_env: self.base_env,
                    base_scope: self.base_scope,
                    env: &self.env,
                    cur_scope: scope,
                    active_use_scopes: &self.active_use_scopes,
                };
                (self.visit)(&view, e);
            }
            match &e.kind {
                ExprKind::Block { exprs } => self.walk_block(scope, exprs, None),
                ExprKind::Bind(b) if b.kind.is_rec() => {
                    let bscope = fresh_rew_block(scope);
                    bind_pattern(&mut self.env, &self.dummy_ori, &bscope, &b.pattern);
                    self.walk_expr(&bscope, &b.value);
                }
                ExprKind::Bind(b) => self.walk_expr(scope, &b.value),
                ExprKind::Lambda(l) => {
                    for a in l.args.iter() {
                        if let Some(d) = a.kind.default() {
                            self.walk_expr(scope, d);
                        }
                    }
                    let fn_scope = fresh_rew_block(scope);
                    for a in l.args.iter() {
                        bind_pattern(
                            &mut self.env,
                            &self.dummy_ori,
                            &fn_scope,
                            &a.pattern,
                        );
                    }
                    if let LambdaBody::Expr(b) = &l.body {
                        self.walk_expr(&fn_scope, b);
                    }
                }
                ExprKind::Select(s) => {
                    self.walk_expr(scope, &s.arg);
                    for (p, body) in s.arms.iter() {
                        let arm_scope = fresh_rew_block(scope);
                        bind_pattern(
                            &mut self.env,
                            &self.dummy_ori,
                            &arm_scope,
                            &p.structure_predicate,
                        );
                        if let Some(g) = &p.guard {
                            self.walk_expr(&arm_scope, g);
                        }
                        self.walk_expr(&arm_scope, body);
                    }
                }
                ExprKind::TryWith(t) => {
                    self.walk_block(scope, &t.body, None);
                    self.walk_block(scope, &t.handler, Some(t.bind.name.as_str()));
                }
                ExprKind::Catch(c) => {
                    if let Some(m) = c.role.manual() {
                        self.walk_expr(scope, m);
                    }
                    let cscope = fresh_rew_block(scope);
                    bind_local(
                        &mut self.env,
                        &self.dummy_ori,
                        &cscope,
                        c.bind.name.as_str(),
                    );
                    self.walk_expr(&cscope, &c.handler);
                    if let Some(a) = c.role.action() {
                        self.walk_expr(&cscope, a);
                    }
                }
                ExprKind::Seq(sq) => {
                    match &sq.trigger {
                        Some(SeqTrigger::Expr(t)) => self.walk_expr(scope, t),
                        Some(SeqTrigger::Bind(b)) => self.walk_expr(scope, &b.value),
                        None => (),
                    }
                    let inner = match &sq.trigger {
                        Some(SeqTrigger::Bind(b)) => {
                            let s = fresh_rew_block(scope);
                            bind_pattern(&mut self.env, &self.dummy_ori, &s, &b.pattern);
                            s
                        }
                        _ => scope.clone(),
                    };
                    if let Some(a) = &sq.abort {
                        self.walk_expr(&inner, a);
                    }
                    if let SeqKind::Queued { flush: Some(f) } = &sq.kind {
                        self.walk_expr(&inner, f);
                    }
                    self.walk_block(&inner, &sq.body, None);
                }
                ExprKind::SeqMachine(m) => {
                    self.walk_expr(scope, &m.pc);
                    let nscopes = m.scopes.len().max(1);
                    let mut scopes: SmallVec<[Option<ModPath>; 8]> =
                        smallvec::smallvec![None; nscopes];
                    scopes[0] = Some(fresh_rew_block(scope));
                    fn resolve_scope(
                        idx: usize,
                        parents: &[u32],
                        scopes: &mut [Option<ModPath>],
                    ) -> ModPath {
                        if let Some(s) = &scopes[idx] {
                            return s.clone();
                        }
                        let parent = parents[idx] as usize;
                        let p = if parent == idx {
                            scopes[0].clone().expect("root scope")
                        } else {
                            resolve_scope(parent, parents, scopes)
                        };
                        let s = fresh_rew_block(&p);
                        scopes[idx] = Some(s.clone());
                        s
                    }
                    for s in 1..nscopes {
                        resolve_scope(s, &m.scopes, &mut scopes);
                    }
                    for step in m.steps.iter() {
                        let step_scope =
                            scopes[step.scope as usize].as_ref().expect("step scope");
                        for item in step.items.iter() {
                            match &item.kind {
                                ExprKind::Bind(b) if b.kind.is_rec() => {
                                    bind_pattern(
                                        &mut self.env,
                                        &self.dummy_ori,
                                        step_scope,
                                        &b.pattern,
                                    );
                                    self.walk_expr(step_scope, &b.value);
                                }
                                ExprKind::Bind(b) => {
                                    self.walk_expr(step_scope, &b.value);
                                    bind_pattern(
                                        &mut self.env,
                                        &self.dummy_ori,
                                        step_scope,
                                        &b.pattern,
                                    );
                                }
                                _ => self.walk_expr(step_scope, item),
                            }
                        }
                    }
                }
                ExprKind::Trait(t) => {
                    if self.walk_modules {
                        let tpath = ModPath(scope.append(&t.name));
                        self.env.lexical.modules.insert_cow(tpath.clone());
                        for m in t.methods.iter() {
                            bind_local(&mut self.env, &self.dummy_ori, &tpath, &m.name);
                        }
                        self.walk_trait_defaults(scope, t);
                    }
                }
                ExprKind::Impl(im) if self.walk_modules => {
                    let iscope = fresh_rew_block(scope);
                    self.walk_block_at(&iscope, &im.methods, true, None);
                }
                ExprKind::Module { name, value } => match &**value {
                    ModuleKind::Dynamic { sig, source } => {
                        self.walk_expr(scope, source);
                        let mod_scope = ModPath(scope.append(name));
                        self.env.bind_sig_for_names(
                            &mod_scope,
                            sig,
                            &[],
                            &self.dummy_ori,
                        );
                        if self.walk_modules {
                            for si in sig.items.iter() {
                                if let SigKind::Trait(t) = &si.kind {
                                    self.walk_trait_defaults(&mod_scope, t);
                                }
                            }
                        }
                    }
                    ModuleKind::Resolved { exprs, sig, .. } if self.walk_modules => {
                        match sig {
                            None => {
                                let mod_scope = ModPath(scope.append(name));
                                self.env.lexical.modules.insert_cow(mod_scope.clone());
                                self.walk_block_at(&mod_scope, exprs, true, None);
                            }
                            Some(sig) => {
                                self.walk_static_mod_with_sig(scope, name, sig, exprs);
                            }
                        }
                    }
                    ModuleKind::Resolved { exprs, sig, .. } => {
                        populate_static_mod(
                            &mut self.env,
                            scope,
                            name,
                            sig.as_ref(),
                            exprs,
                            &self.dummy_ori,
                        );
                    }
                    ModuleKind::Unresolved { .. } => (),
                },
                _ => e.for_each_child(&mut |c| self.walk_expr(scope, c)),
            }
        })
    }
}

pub(super) struct ScopeWalkView<'v> {
    base_env: &'v Env,
    base_scope: &'v ModPath,
    env: &'v Env,
    cur_scope: &'v ModPath,
    active_use_scopes: &'v [ModPath],
}

impl ScopeWalkView<'_> {
    /// If `p` resolves here to a binding present in `base_env`, return its `BindId`.
    fn lookup_outer(&self, p: &ModPath) -> Option<BindId> {
        let (_, bind) = self.env.lookup_bind(self.cur_scope, p).ok()??;
        self.base_env.by_id.contains_key(&bind.id).then_some(bind.id)
    }

    /// Whether the value path `p` names here what it names outside the text.
    fn is_free(&self, p: &ModPath) -> bool {
        self.outside(p).is_some_and(|q| q == *p)
    }

    /// What the value path `p` names here, spelled from outside the walked
    /// text: `None` where a binding the text makes hides it.
    pub(super) fn outside(&self, p: &ModPath) -> Option<ModPath> {
        let (hit, _, mut via_inner_use) =
            lookup_with_use_trace(self.env, self.cur_scope, self.active_use_scopes, p);
        let bind = hit?;
        if !self.base_env.by_id.contains_key(&bind.id) {
            return None;
        }
        if !via_inner_use {
            let base_id = self
                .base_env
                .lookup_bind(self.base_scope, p)
                .ok()
                .flatten()
                .map(|(_, b)| b.id);
            if base_id != Some(bind.id) {
                via_inner_use = true;
            }
        }
        if !via_inner_use {
            return Some(p.clone());
        }
        spell_outer_bind(self.base_env, self.base_scope, bind, Some(p))
            .or_else(|| Some(p.clone()))
    }
}

// CR claude for claude: [perf/low] Checking costs 4.5% more than a09a539e8 on the 20
// largest examples, and 5.8% more on an empty program (930 M instructions against 879
// M). Part of it is here: the `free_binds` this replaced took a plain walk when the
// body declares no `use`, `type` or module, which is nearly every body, and this one
// clones the environment and binds every name into it, for every lambda, from both
// `open_outer_capture` and `DefGate::open`. Functions written inside functions pay
// most: 160 levels take 1.8 s to compile, up from 0.3 s. Give this the short way back.
// probe: design/review-2026-12-26/repro/rev1231-16-nested-functions-cost.py
// (rev1231-16)
/// Outer bindings referenced (`Ref` or `Connect`) by a lambda's default
/// expressions and body, respecting all inner lexical bindings, shadowing,
/// modules, traits, and block-wide `use` statements.
pub fn free_binds(
    env: &Env,
    scope: &ModPath,
    argspec: &[Arg],
    body: &Expr,
    replace: bool,
) -> LPooled<Vec<BindId>> {
    let mut binds: LPooled<Vec<BindId>> = LPooled::take();
    let mut seen: LPooled<AHashSet<BindId>> = LPooled::take();
    let mut w = EnvScopeWalk::new_free_binds(env, scope, replace, |view, e| {
        if let ExprKind::Ref { name } | ExprKind::Connect { name, .. } = &e.kind
            && let Some(id) = view.lookup_outer(name)
            && seen.insert(id)
        {
            binds.push(id);
        }
    });
    for a in argspec {
        if let Some(d) = a.kind.default() {
            w.walk_expr(scope, d);
        }
    }
    let fn_scope = fresh_rew_block(scope);
    for a in argspec {
        bind_pattern(&mut w.env, &w.dummy_ori, &fn_scope, &a.pattern);
    }
    w.walk_expr(&fn_scope, body);
    binds
}

// CR claude for claude: [bug/low] An `on` block reads a function live when it reaches
// it through a `use`, so when the function changes the block answers between two
// events. With `on click { let z = |q| { use dm::inc; num(inc, q) }; z(click) }` over a
// dynamic module, a reload answers with no click; written `dm::inc` it does not. It is
// older than (t-seq-03), whose rule it breaks: a name whose function changes stays
// sampled. The cause: `is_function` goes by type, here and in `lookup_redirect`, which
// is right for a seq but not for an `on` block. Tried, in rev1234-trial-fixes.diff
// beside the probe: the caller says which names stay as written, `is_static_fn` for an
// `on` block, and `lookup_redirect` looks for a sample before it leaves a function in
// place. It holds a test, which fails without it. probe:
// design/review-2026-12-26/repro/rev1234-02-imported-function-that-changes.gx
// (rev1234-02)

/// Each read in `stmts` of a variable a `use` there imports from outside,
/// spelled as the path it names, for the seq to take as it takes that
/// path. A function stays where the call resolves it.
pub(super) fn imported_reads(stmts: &[Expr], res: Resolve<'_>) -> LPooled<Vec<Expr>> {
    let mut reads: LPooled<Vec<Expr>> = LPooled::take();
    let imports = |e: &Expr| {
        e.fold(false, &mut |found, e| found || matches!(e.kind, ExprKind::Use { .. }))
    };
    if !stmts.iter().any(imports) {
        return reads;
    }
    walk_scoped_stmts(stmts, &[], res, |w, e| {
        let (ExprKind::Ref { name }
        | ExprKind::Connect { name, kind: ConnectKind::Deref, .. }) = &e.kind
        else {
            return;
        };
        let Some(path) = w.outside(name).filter(|p| p != name) else { return };
        if let Ok(Some((_, b))) = res.env.lookup_bind(res.scope, &path)
            && (b.mutable || !is_function(res.env, b))
        {
            // the lowering's own read: the source writes another name here
            let mut read = e.with_kind(ExprKind::Ref { name: path });
            read.pos = SourcePosition::NOWHERE;
            reads.push(read);
        }
    });
    reads
}

pub(super) fn walk_scoped_stmts<'a>(
    stmts: &'a [Expr],
    seed: &[ArcStr],
    res: Resolve<'a>,
    visit: impl FnMut(&ScopeWalkView<'_>, &'a Expr),
) {
    let (mut w, seed_scope) = EnvScopeWalk::new(res, seed, visit);
    w.walk_block(&seed_scope, stmts, None);
}

/// The names a seq body passes to a call that are functions where the seq
/// starts: an outer function binding, or a name passed where the callee,
/// resolved now, declares a function. Each is a [`Redirect::Function`]
/// until something in the body binds its name; a `let` of the body to a
/// lambda literal makes one too ([`EnvRewriter::add_step_binding`]).
pub(super) fn fn_names(
    body: &[Expr],
    seed: &[ArcStr],
    env: &Env,
    scope: &ModPath,
) -> LPooled<AHashSet<ArcStr>> {
    let mut fn_args: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut args: LPooled<AHashMap<ArcStr, ModPath>> = LPooled::take();
    walk_scoped_stmts(body, seed, Resolve::new(env, scope), |w, e| {
        if let ExprKind::Apply(a) = &e.kind {
            for (_, arg) in a.args.iter() {
                if let ExprKind::Ref { name } = &arg.unparen().kind
                    && w.is_free(name)
                {
                    args.entry(ArcStr::from(ref_key(name)))
                        .or_insert_with(|| name.clone());
                }
            }
            fn_position_args(a, w, env, scope, &mut fn_args);
        }
    });
    args.drain()
        .filter_map(|(key, path)| {
            let is_fn = fn_args.contains(&key)
                || env
                    .lookup_bind(scope, &path)
                    .ok()
                    .flatten()
                    .is_some_and(|(_, b)| is_function(env, b));
            is_fn.then_some(key)
        })
        .collect()
}

/// The unshadowed names `a` passes where its unshadowed callee, resolved now,
/// declares a function: each is one, whatever the check will make of its own
/// binding.
pub(super) fn fn_position_args(
    a: &ApplyExpr,
    w: &ScopeWalkView<'_>,
    env: &Env,
    scope: &ModPath,
    out: &mut AHashSet<ArcStr>,
) {
    if let ExprKind::Ref { name } = &a.function.unparen().kind
        && w.is_free(name)
        && let Ok(Some((_, b))) = env.lookup_bind(scope, name)
        && let Some(Type::Fn(ref ft)) = b.typ.deref_cloned()
    {
        let mut positional = ft.args.iter().filter(|f| f.is_positional());
        for (label, arg) in a.args.iter() {
            let formal = match label {
                Some(l) => ft.args.iter().find(|f| f.label() == Some(l)),
                None => positional.next(),
            };
            if let ExprKind::Ref { name } = &arg.unparen().kind
                && w.is_free(name)
                && formal
                    .is_some_and(|f| f.typ.with_deref(|t| matches!(t, Some(Type::Fn(_)))))
            {
                out.insert(ArcStr::from(ref_key(name)));
            }
        }
    }
}

pub(super) fn redirect<'a>(p: &ModPath, map: &'a Names) -> Option<&'a Redirect> {
    map.get(ref_key(p))
}

/// A connect's target `p`: a write, or with `deref` a read of the
/// reference written through.
pub(super) fn rewrite_target(
    p: &ModPath,
    at: SourcePosition,
    deref: bool,
    map: &Names,
) -> ModPath {
    match redirect(p, map) {
        Some(Redirect::Function(_) | Redirect::Local(_) | Redirect::Live(_)) => p.clone(),
        Some(r) if deref => {
            note_lowered(r.name(), r.lowered_written(ref_key(p)), Some(at), None);
            ModPath::from([r.name().as_str()])
        }
        Some(r) => match r.cell() {
            Some(c) => {
                note_lowered(c, ref_key(p), Some(at), None);
                ModPath::from([c.as_str()])
            }
            None => p.clone(),
        },
        None => p.clone(),
    }
}

pub(super) fn rewrite(e: &Expr, map: &Names, res: Resolve<'_>) -> Expr {
    rewrite_with(e, map, Rewrite::Bindings, res)
}

/// Whether a step produces later rather than standing as a level: it
/// holds a call, or a nested seq, whose result cell stands from its
/// previous run. A call under `live` is not issued, so it does not count.
/// The rewrite keeps the answer, so it is the same before and after.
fn has_call(e: &Expr) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Apply(_) | ExprKind::Seq(_) => true,
        ExprKind::Lambda(_) | ExprKind::Live(_) => false,
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || has_call(c));
            found
        }
    })
}

/// Whether `e` reads this seq's world live: it holds a `live(..)` of its
/// own, not one a lambda or a nested seq in it holds, or a pattern bind
/// of a scrutinee read live.
fn reads_live_with(
    e: &Expr,
    redirect_of: &impl Fn(&ModPath) -> Option<Redirect>,
) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Live(_) => true,
        ExprKind::Ref { name } => matches!(redirect_of(name), Some(Redirect::Live(_))),
        ExprKind::Lambda(_) | ExprKind::Seq(_) => false,
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || reads_live_with(c, redirect_of));
            found
        }
    })
}

/// One call issued per entry over a snapshot of the arguments taken on
/// the entry event, and again at each fire of an argument read live;
/// only the call's own fired production is this invocation's answer. A
/// nullary call is issued on the entry clock as any other.
fn issue_call_with(
    spec: &Expr,
    mut call: ApplyExpr,
    issue: Issue,
    redirect_of: &impl Fn(&ModPath) -> Option<Redirect>,
) -> Expr {
    let pc = issue.pc;
    let pos = spec.pos;
    let input = format_compact!("{ISSUE_INPUT}{}", spec.id.inner());
    let issued = format_compact!("#seqissued{}", spec.id.inner());
    let mut args: LPooled<Vec<Expr>> = LPooled::take();
    args.reserve(call.args.len() + 1);
    args.push(r#ref(pos, pc));
    call.args = Arc::from_iter(call.args.iter().map(|(label, arg)| {
        // a function stays at the call site, where the call resolves it: a
        // name bare, a lambda literal sampled at entry
        let value = if let ExprKind::Ref { name } = &arg.unparen().kind
            && let Some(Redirect::Function(_)) = redirect_of(name)
        {
            arg.clone()
        } else if reads_live_with(arg, redirect_of) {
            // read live, so each of its fires issues the call again
            arg.clone()
        } else if inline_lambda(arg) {
            ExprKind::BinOp {
                op: BinOp::StrictSample,
                lhs: Arc::new(r#ref(arg.pos, pc)),
                rhs: Arc::new(arg.clone()),
            }
            .to_expr(arg.pos)
        } else {
            let field = args.len();
            args.push(arg.clone());
            ExprKind::TupleRef { source: Arc::new(r#ref(arg.pos, &issued)), field }
                .to_expr(arg.pos)
        };
        (label.clone(), value)
    }));
    let input_tuple = if args.len() == 1 {
        args.pop().unwrap()
    } else {
        ExprKind::Tuple { args: Arc::from_iter(args.drain(..)) }.to_expr(pos)
    };
    let mut expr = spec.clone();
    expr.id = ExprId::new();
    expr.kind = ExprKind::Apply(call);
    let snapshot = entry_snapshot(pos, pc, &input);
    block(
        pos,
        [
            let_bind(pos, &input, None, input_tuple),
            select(pos, snapshot, [(pat_bind(&issued), guard(expr))]),
        ],
    )
}

#[derive(Clone, Copy)]
enum RedirectFilter {
    All,
    WithoutSnapshots,
    WithoutEntryOrCapture,
    CellsOnly,
}

impl RedirectFilter {
    fn apply(self, r: &Redirect) -> Option<Redirect> {
        match self {
            Self::All => Some(r.clone()),
            Self::WithoutSnapshots => r.without_snapshots(),
            Self::WithoutEntryOrCapture => match r.without_entry()? {
                Redirect::Capture(_) => None,
                other => Some(other),
            },
            Self::CellsOnly => r.cell().cloned().map(Redirect::Cell),
        }
    }

    fn compose(self, inner: Self) -> Self {
        match (self, inner) {
            (Self::CellsOnly, _) | (_, Self::CellsOnly) => Self::CellsOnly,
            (Self::WithoutSnapshots, _) | (_, Self::WithoutSnapshots) => {
                Self::WithoutSnapshots
            }
            (Self::WithoutEntryOrCapture, _) | (_, Self::WithoutEntryOrCapture) => {
                Self::WithoutEntryOrCapture
            }
            (Self::All, Self::All) => Self::All,
        }
    }
}

/// Compiler-exact rewriter backed by a scratch [`Env`], shared across a seq
/// block with incremental per-step bindings.
pub(super) struct EnvRewriter<'a> {
    base_env: &'a Env,
    base_scope: &'a ModPath,
    outer_by_key: LPooled<Names>,
    env: Env,
    outer_redirects: LPooled<AHashMap<BindId, (ArcStr, Redirect)>>,
    local_redirects: LPooled<AHashMap<BindId, (ArcStr, Redirect)>>,
    step_entries_by_id: LPooled<AHashMap<BindId, (ArcStr, Redirect)>>,
    step_entries_by_key: LPooled<Names>,
    active_use_scopes: SmallVec<[ModPath; 4]>,
    redirected_imports: LPooled<AHashMap<ModPath, LPooled<AHashSet<CompactString>>>>,
    dummy_ori: Arc<Origin>,
}

impl<'a> EnvRewriter<'a> {
    // CR claude for claude: [perf/medium] In a `seq` step, a module's function whose
    // type is written by an alias (`let op: Op = |x| ..`, or `val op: Op;` in a `.gxi`)
    // loses native code when it is passed on: `#[native] array::map([q], m::op)` is
    // refused, and a map over 2,000,000 elements takes 1.4 s, up from 0.2 s. It came
    // with (rev1230-29). A name that is not known to be a function here goes only to
    // `deferred_locals`, which nothing looks up by its path. Tried: put it in
    // `outer_by_key` as well. It is native again and the language tests pass. probe:
    // design/review-2026-12-26/repro/rev1231-11-module-function-by-alias (rev1231-11)
    pub(super) fn new_for_block(
        res: Resolve<'a>,
        map: &Names,
        extra_locals: Option<&AHashSet<ArcStr>>,
    ) -> (Self, ModPath) {
        #[cfg(test)]
        REWRITER_BUILDS.with(|c| c.set(c.get() + 1));
        let mut env = res.env.clone();
        env.ide = IdeMode::Off;
        let dummy_ori = Arc::new(Origin::default());
        let seed_scope = fresh_rew_block(res.scope);
        let mut outer_by_key: LPooled<Names> = LPooled::take();
        let mut outer_redirects: LPooled<AHashMap<BindId, (ArcStr, Redirect)>> =
            LPooled::take();
        let mut local_redirects: LPooled<AHashMap<BindId, (ArcStr, Redirect)>> =
            LPooled::take();
        let mut deferred_locals: SmallVec<[(&ArcStr, &Redirect); 4]> = SmallVec::new();
        for (key, redir) in map.iter() {
            let is_local = matches!(
                redir,
                Redirect::Cell(_)
                    | Redirect::Entry(_, EntryBase::Cell(_) | EntryBase::Local)
                    | Redirect::Local(_)
                    | Redirect::Live(_)
            );
            if is_local {
                deferred_locals.push((key, redir));
                continue;
            }
            let path = ModPath::from(Path::parts(key.as_str()));
            match res.env.lookup_bind(res.scope, &path) {
                Ok(Some((_, bind))) => {
                    if matches!(redir, Redirect::Function(_))
                        && !is_function(res.env, bind)
                    {
                        deferred_locals.push((key, redir));
                    } else {
                        outer_by_key.insert(key.clone(), redir.clone());
                        match outer_redirects.entry(bind.id) {
                            Entry::Vacant(e) => {
                                e.insert((key.clone(), redir.clone()));
                            }
                            Entry::Occupied(mut e) => {
                                let (cur_key, _) = e.get();
                                if (key.starts_with('/'), key.as_str())
                                    < (cur_key.starts_with('/'), cur_key.as_str())
                                {
                                    e.insert((key.clone(), redir.clone()));
                                }
                            }
                        }
                    }
                }
                _ => {
                    if !key.starts_with('/') {
                        deferred_locals.push((key, redir));
                    } else {
                        outer_by_key.insert(key.clone(), redir.clone());
                    }
                }
            }
        }
        let mut bound_seed: LPooled<AHashSet<ArcStr>> = LPooled::take();
        for (key, redir) in deferred_locals {
            if !key.starts_with('/') {
                let id = bind_local(&mut env, &dummy_ori, &seed_scope, key.as_str());
                local_redirects.insert(id, (key.clone(), redir.clone()));
                bound_seed.insert(key.clone());
            }
        }
        if let Some(extra) = extra_locals {
            for key in extra {
                if !key.starts_with('/') && !bound_seed.contains(key) {
                    let id = bind_local(&mut env, &dummy_ori, &seed_scope, key.as_str());
                    local_redirects
                        .insert(id, (key.clone(), Redirect::Local(key.clone())));
                }
            }
        }
        (
            Self {
                base_env: res.env,
                base_scope: res.scope,
                outer_by_key,
                env,
                outer_redirects,
                local_redirects,
                step_entries_by_id: LPooled::take(),
                step_entries_by_key: LPooled::take(),
                active_use_scopes: SmallVec::new(),
                redirected_imports: LPooled::take(),
                dummy_ori,
            },
            seed_scope,
        )
    }

    fn new(res: Resolve<'a>, map: &Names) -> (Self, ModPath) {
        Self::new_for_block(res, map, None)
    }

    pub(super) fn child_scope(&self, parent: &ModPath) -> ModPath {
        fresh_rew_block(parent)
    }

    pub(super) fn add_cell(&mut self, scope: &ModPath, name: &ArcStr, cell: ArcStr) {
        let id = bind_local(&mut self.env, &self.dummy_ori, scope, name.as_str());
        self.local_redirects.insert(id, (name.clone(), Redirect::Cell(cell)));
    }

    pub(super) fn add_step_binding(&mut self, scope: &ModPath, stmt: &Expr) {
        match &stmt.kind {
            ExprKind::Bind(b) => match b.pattern.single_bind() {
                Some(n) if !b.kind.is_mut() && direct_lambda(&b.value) => {
                    let id =
                        bind_local(&mut self.env, &self.dummy_ori, scope, n.as_str());
                    self.local_redirects
                        .insert(id, (n.clone(), Redirect::Function(n.clone())));
                }
                _ => b.pattern.with_names(&mut |n| {
                    let id =
                        bind_local(&mut self.env, &self.dummy_ori, scope, n.as_str());
                    self.local_redirects
                        .insert(id, (n.clone(), Redirect::Local(n.clone())));
                }),
            },
            ExprKind::Module { name, value } => {
                self.bind_module_decl(scope, name, value);
            }
            _ => (),
        }
    }

    pub(super) fn add_block_binding(&mut self, scope: &ModPath, stmt: &Expr) {
        match &stmt.kind {
            ExprKind::Bind(b) => self.bind_stmt_pattern(scope, b),
            ExprKind::Module { name, value } => {
                self.bind_module_decl(scope, name, value);
            }
            _ => (),
        }
    }

    fn bind_module_decl(&mut self, scope: &ModPath, name: &Name, value: &ModuleKind) {
        match value {
            ModuleKind::Resolved { exprs, sig, .. } => populate_static_mod(
                &mut self.env,
                scope,
                name,
                sig.as_ref(),
                exprs,
                &self.dummy_ori,
            ),
            ModuleKind::Dynamic { sig, .. } => {
                let mod_scope = ModPath(scope.append(name));
                self.env.bind_sig_for_names(&mod_scope, sig, &[], &self.dummy_ori);
            }
            ModuleKind::Unresolved { .. } => (),
        }
    }

    pub(super) fn set_step_entries(
        &mut self,
        scope: &ModPath,
        entries: &[(ArcStr, Redirect)],
    ) {
        self.step_entries_by_id.clear();
        self.step_entries_by_key.clear();
        for (key, redir) in entries {
            self.step_entries_by_key.insert(key.clone(), redir.clone());
            let path = ModPath::from(Path::parts(key.as_str()));
            let bind_id = match redir {
                Redirect::Entry(_, EntryBase::Local | EntryBase::Cell(_)) => {
                    self.env.lookup_bind(scope, &path).ok().flatten().map(|(_, b)| b.id)
                }
                _ => self
                    .base_env
                    .lookup_bind(self.base_scope, &path)
                    .ok()
                    .flatten()
                    .map(|(_, b)| b.id)
                    .or_else(|| {
                        self.env
                            .lookup_bind(scope, &path)
                            .ok()
                            .flatten()
                            .map(|(_, b)| b.id)
                    }),
            };
            if let Some(id) = bind_id {
                match self.step_entries_by_id.entry(id) {
                    Entry::Vacant(e) => {
                        e.insert((key.clone(), redir.clone()));
                    }
                    Entry::Occupied(mut e) => {
                        let (cur_key, _) = e.get();
                        if (key.starts_with('/'), key.as_str())
                            < (cur_key.starts_with('/'), cur_key.as_str())
                        {
                            e.insert((key.clone(), redir.clone()));
                        }
                    }
                }
            }
        }
    }

    pub(super) fn clear_step_entries(&mut self) {
        self.step_entries_by_id.clear();
        self.step_entries_by_key.clear();
    }

    pub(super) fn rewrite_at(
        &mut self,
        scope: &ModPath,
        e: &Expr,
        mode: Rewrite<'_>,
    ) -> Expr {
        self.rewrite_expr(scope, e, mode, RedirectFilter::All)
    }

    pub(super) fn issue_expr_at(
        &mut self,
        scope: &ModPath,
        e: &Expr,
        issue: Issue,
    ) -> Expr {
        let issued = has_call(e);
        let e = self.rewrite_expr(scope, e, Rewrite::Issue(issue), RedirectFilter::All);
        match &e.kind {
            ExprKind::SeqGuard(_) => e,
            _ => guard(if issued { e } else { entry_fire(e, issue.pc) }),
        }
    }

    fn lookup_redirect(
        &self,
        scope: &ModPath,
        name: &ModPath,
        filter: RedirectFilter,
    ) -> Option<(ArcStr, Redirect, SmallVec<[(usize, CompactString); 2]>)> {
        let (hit, touched, mut via_inner_use) =
            lookup_with_use_trace(&self.env, scope, &self.active_use_scopes, name);
        let bind = hit?;
        if let Some((local_key, local_redir)) = self.local_redirects.get(&bind.id) {
            let (key, redir) = self
                .step_entries_by_id
                .get(&bind.id)
                .map_or((local_key, local_redir), |(k, r)| (k, r));
            return Some((key.clone(), filter.apply(redir)?, SmallVec::new()));
        }
        if !self.base_env.by_id.contains_key(&bind.id) {
            return None;
        }
        if !via_inner_use {
            let base_id = self
                .base_env
                .lookup_bind(self.base_scope, name)
                .ok()
                .flatten()
                .map(|(_, b)| b.id);
            if base_id != Some(bind.id) {
                via_inner_use = true;
            }
        }
        let (key, redir) = if via_inner_use {
            if !bind.mutable && is_function(self.base_env, bind) {
                let n = ArcStr::from(bind.name.as_str());
                let r = Redirect::Function(n.clone());
                return Some((n, filter.apply(&r)?, SmallVec::new()));
            }
            self.step_entries_by_id
                .get(&bind.id)
                .or_else(|| self.outer_redirects.get(&bind.id))?
                .clone()
        } else {
            let k = ref_key(name);
            let r = self
                .step_entries_by_key
                .get(k)
                .or_else(|| self.outer_by_key.get(k))?
                .clone();
            (ArcStr::from(k), r)
        };
        let r = filter.apply(&redir)?;
        Some((key, r, touched))
    }

    fn resolve_redirect(
        &mut self,
        scope: &ModPath,
        name: &ModPath,
        filter: RedirectFilter,
        record_use: bool,
    ) -> Option<(ArcStr, Redirect)> {
        let (key, r, touched) = self.lookup_redirect(scope, name, filter)?;
        if record_use
            && !matches!(
                r,
                Redirect::Function(_) | Redirect::Local(_) | Redirect::Live(_)
            )
        {
            for (si, imp_key) in touched {
                let use_scope = self.active_use_scopes[si].clone();
                self.redirected_imports
                    .entry(use_scope)
                    .or_insert_with(LPooled::take)
                    .insert(imp_key);
            }
        }
        Some((key, r))
    }

    fn peek_redirect(
        &self,
        scope: &ModPath,
        name: &ModPath,
        filter: RedirectFilter,
    ) -> Option<Redirect> {
        self.lookup_redirect(scope, name, filter).map(|(_, r, _)| r)
    }

    fn rewrite_path(
        &mut self,
        scope: &ModPath,
        p: &ModPath,
        at: SourcePosition,
        filter: RedirectFilter,
    ) -> ModPath {
        match self.resolve_redirect(scope, p, filter, true) {
            Some((_, Redirect::Function(_) | Redirect::Local(_) | Redirect::Live(_)))
            | None => p.clone(),
            Some((_, r)) => {
                note_lowered(r.name(), r.lowered_written(ref_key(p)), Some(at), None);
                ModPath::from([r.name().as_str()])
            }
        }
    }

    fn rewrite_target(
        &mut self,
        scope: &ModPath,
        p: &ModPath,
        at: SourcePosition,
        deref: bool,
        filter: RedirectFilter,
    ) -> ModPath {
        if deref {
            return self.rewrite_path(scope, p, at, filter);
        }
        let f = filter.compose(RedirectFilter::CellsOnly);
        match self.resolve_redirect(scope, p, f, false) {
            Some((_, Redirect::Cell(c))) => {
                note_lowered(&c, ref_key(p), Some(at), None);
                ModPath::from([c.as_str()])
            }
            _ => p.clone(),
        }
    }

    fn bind_stmt_pattern(&mut self, scope: &ModPath, b: &BindExpr) {
        match b.pattern.single_bind() {
            Some(n) if !b.kind.is_mut() && direct_lambda(&b.value) => {
                let id = bind_local(&mut self.env, &self.dummy_ori, scope, n.as_str());
                self.local_redirects
                    .insert(id, (n.clone(), Redirect::Function(n.clone())));
            }
            _ => bind_pattern(&mut self.env, &self.dummy_ori, scope, &b.pattern),
        }
    }

    fn rewrite_block(
        &mut self,
        parent: &ModPath,
        stmts: &[Expr],
        mode: Rewrite<'_>,
        filter: RedirectFilter,
        prefix_name: Option<&str>,
    ) -> Arc<[Expr]> {
        let bscope = fresh_rew_block(parent);
        let has_uses = stmts.iter().any(|s| matches!(s.kind, ExprKind::Use { .. }));
        let replace = self.base_env.replace_imports();
        let dummy_ori = self.dummy_ori.clone();
        let mut out: LPooled<Vec<Expr>> = LPooled::take();
        out.reserve(stmts.len());
        let mut env = mem::take(&mut self.env);
        let mut noop =
            |_: CompactString, _: ImportEntry, _: SourcePosition, _: &Arc<Origin>| {};
        let _: Result<(), std::convert::Infallible> = env.walk_stmts_with_uses(
            &bscope,
            false,
            replace,
            stmts,
            &dummy_ori,
            |env| {
                if let Some(name) = prefix_name {
                    bind_local(env, &dummy_ori, &bscope, name);
                }
            },
            &mut noop,
            |env, _, x| {
                self.env = mem::take(env);
                if has_uses && self.active_use_scopes.last() != Some(&bscope) {
                    self.active_use_scopes.push(bscope.clone());
                }
                let rewritten = match &x.kind {
                    ExprKind::Use { .. } | ExprKind::Trait(_) => x.clone(),
                    ExprKind::Bind(b) => {
                        let rec = b.kind.is_rec();
                        if rec {
                            self.bind_stmt_pattern(&bscope, b);
                        }
                        let value = self.rewrite_expr(&bscope, &b.value, mode, filter);
                        if !rec {
                            self.bind_stmt_pattern(&bscope, b);
                        }
                        x.with_kind(ExprKind::Bind(Arc::new(BindExpr {
                            value,
                            ..(**b).clone()
                        })))
                    }
                    _ => self.rewrite_expr(&bscope, x, mode, filter),
                };
                out.push(rewritten);
                *env = mem::take(&mut self.env);
                Ok(())
            },
        );
        self.env = env;
        if has_uses && self.active_use_scopes.last() == Some(&bscope) {
            self.active_use_scopes.pop();
        }
        if let Some(used_set) = self.redirected_imports.remove(&bscope)
            && !used_set.is_empty()
        {
            for x in out.iter_mut() {
                if let ExprKind::Use { names, .. } = &x.kind {
                    let args: Arc<[Expr]> = Arc::from_iter(
                        names
                            .iter()
                            .filter_map(|u| u.bound_name())
                            .filter(|n| used_set.contains(*n))
                            .map(|n| {
                                ExprKind::Constant(Value::String(n.into()))
                                    .to_expr_nopos()
                            }),
                    );
                    if !args.is_empty() {
                        *x = with_attr(x.clone(), Attr { name: SEQ_READS, args });
                    }
                }
            }
        }
        Arc::from_iter(out.drain(..))
    }

    fn rewrite_place(
        &mut self,
        scope: &ModPath,
        e: &Expr,
        cells: RedirectFilter,
        full: RedirectFilter,
        mode: Rewrite<'_>,
    ) -> Expr {
        ensure_sufficient(|| {
            let kind = match &e.kind {
                ExprKind::ExplicitParens(inner) => ExprKind::ExplicitParens(Arc::new(
                    self.rewrite_place(scope, inner, cells, full, mode),
                )),
                ExprKind::ArrayRef { source, i } => ExprKind::ArrayRef {
                    source: Arc::new(
                        self.rewrite_place(scope, source, cells, full, mode),
                    ),
                    i: Arc::new(self.rewrite_expr(scope, i, mode, full)),
                },
                ExprKind::MapRef { source, key } => ExprKind::MapRef {
                    source: Arc::new(
                        self.rewrite_place(scope, source, cells, full, mode),
                    ),
                    key: Arc::new(self.rewrite_expr(scope, key, mode, full)),
                },
                ExprKind::TupleRef { source, field } => ExprKind::TupleRef {
                    source: Arc::new(
                        self.rewrite_place(scope, source, cells, full, mode),
                    ),
                    field: *field,
                },
                ExprKind::StructRef { source, field } => ExprKind::StructRef {
                    source: Arc::new(
                        self.rewrite_place(scope, source, cells, full, mode),
                    ),
                    field: field.clone(),
                },
                ExprKind::Ref { .. } => {
                    return self.rewrite_expr(scope, e, mode.deferred(), cells);
                }
                ExprKind::Deref(inner) => {
                    ExprKind::Deref(Arc::new(self.rewrite_expr(scope, inner, mode, full)))
                }
                _ => return self.rewrite_expr(scope, e, mode, full),
            };
            e.with_kind(kind)
        })
    }

    fn rewrite_expr(
        &mut self,
        scope: &ModPath,
        e: &Expr,
        mode: Rewrite<'_>,
        filter: RedirectFilter,
    ) -> Expr {
        ensure_sufficient(|| self.rewrite_expr_inner(scope, e, mode, filter))
    }

    fn rewrite_expr_inner(
        &mut self,
        scope: &ModPath,
        e: &Expr,
        mode: Rewrite<'_>,
        filter: RedirectFilter,
    ) -> Expr {
        let kind = match &e.kind {
            ExprKind::Live(x) => ExprKind::Live(Arc::new(self.rewrite_expr(
                scope,
                x,
                mode.deferred(),
                filter.compose(RedirectFilter::WithoutSnapshots),
            ))),
            ExprKind::Ref { name } => {
                ExprKind::Ref { name: self.rewrite_path(scope, name, e.pos, filter) }
            }
            ExprKind::Module { name, value } => match &**value {
                ModuleKind::Dynamic { sig, source } => {
                    let source = Arc::new(self.rewrite_expr(scope, source, mode, filter));
                    let mod_scope = ModPath(scope.append(name));
                    self.env.bind_sig_for_names(&mod_scope, sig, &[], &self.dummy_ori);
                    ExprKind::Module {
                        name: name.clone(),
                        value: Arc::new(ModuleKind::Dynamic { sig: sig.clone(), source }),
                    }
                }
                ModuleKind::Resolved { exprs, sig, .. } => {
                    populate_static_mod(
                        &mut self.env,
                        scope,
                        name,
                        sig.as_ref(),
                        exprs,
                        &self.dummy_ori,
                    );
                    return e.clone();
                }
                ModuleKind::Unresolved { .. } => return e.clone(),
            },
            ExprKind::Trait(_) => return e.clone(),
            ExprKind::Bind(b) => {
                if b.kind.is_rec() {
                    let bscope = fresh_rew_block(scope);
                    self.bind_stmt_pattern(&bscope, b);
                    let value = self.rewrite_expr(&bscope, &b.value, mode, filter);
                    ExprKind::Bind(Arc::new(BindExpr { value, ..(**b).clone() }))
                } else {
                    let value = self.rewrite_expr(scope, &b.value, mode, filter);
                    ExprKind::Bind(Arc::new(BindExpr { value, ..(**b).clone() }))
                }
            }
            ExprKind::Connect { name, at, value, kind } => ExprKind::Connect {
                name: self.rewrite_target(
                    scope,
                    name,
                    at.get().unwrap_or(e.pos),
                    kind.is_deref(),
                    filter,
                ),
                at: *at,
                value: Arc::new(self.rewrite_expr(scope, value, mode, filter)),
                kind: *kind,
            },
            ExprKind::Until(x) => ExprKind::Until(Arc::new(self.rewrite_expr(
                scope,
                x,
                mode.deferred(),
                filter,
            ))),
            ExprKind::TryWith(t) => ExprKind::TryWith(Arc::new(TryWithExpr {
                body: self.rewrite_block(scope, &t.body, mode, filter, None),
                bind: t.bind.clone(),
                constraint: t.constraint.clone(),
                handler: self.rewrite_block(
                    scope,
                    &t.handler,
                    mode,
                    filter,
                    Some(t.bind.name.as_str()),
                ),
            })),
            // CR claude for claude: [bug/medium] In a `seq` inside a `seq`, `await(ev)`
            // never answers when `ev` is the name the outer one is triggered by: it is
            // rewritten to the outer run's own copy, which fires once. `let same = ev`
            // outside and `await(same)` inside answers at the next event, as an
            // `await(ev)` in the outer `seq` does. Leave an `await`'s argument alone
            // here, as `live`'s is. Older than a09a539e8. probe:
            // design/review-2026-12-26/repro/rev1231-08-nested-await-of-outer-trigger.gx
            // (rev1231-08)
            ExprKind::Seq(s) => {
                let SeqExpr { kind, trigger, abort, body } = &**s;
                let seq_filter = filter.compose(RedirectFilter::WithoutEntryOrCapture);
                let trigger = trigger
                    .as_ref()
                    .map(|t| t.map(|e| self.rewrite_expr(scope, e, mode, seq_filter)));
                let inner_scope = match &trigger {
                    Some(SeqTrigger::Bind(b)) => {
                        let s = fresh_rew_block(scope);
                        bind_pattern(&mut self.env, &self.dummy_ori, &s, &b.pattern);
                        s
                    }
                    _ => scope.clone(),
                };
                let abort = abort.as_ref().map(|a| {
                    Arc::new(self.rewrite_expr(
                        &inner_scope,
                        a,
                        mode.deferred(),
                        seq_filter,
                    ))
                });
                let kind = match kind {
                    SeqKind::Plain => SeqKind::Plain,
                    SeqKind::On => SeqKind::On,
                    SeqKind::Fresh => SeqKind::Fresh,
                    SeqKind::Queued { flush } => SeqKind::Queued {
                        flush: flush.as_ref().map(|f| {
                            Arc::new(self.rewrite_expr(
                                &inner_scope,
                                f,
                                mode.deferred(),
                                seq_filter,
                            ))
                        }),
                    },
                };
                let body = self.rewrite_block(
                    &inner_scope,
                    body,
                    mode.deferred(),
                    seq_filter,
                    None,
                );
                let seq = ExprKind::Seq(Arc::new(SeqExpr { kind, trigger, abort, body }));
                match mode {
                    Rewrite::Issue(_) => ExprKind::SeqGuard(Arc::new(seq.to_expr(e.pos))),
                    _ => seq,
                }
            }
            ExprKind::Qop { arg: x, written } => {
                let original = x;
                let x = self.rewrite_expr(scope, x, mode, filter);
                let arg = match mode {
                    Rewrite::Issue(issue) if !has_call(&x) => {
                        Arc::new(entry_fire(x, issue.pc))
                    }
                    _ => Arc::new(x),
                };
                qop(original, written.as_ref(), arg)
            }
            ExprKind::ByRef(m, x) => {
                let inner = match x.place() {
                    Some(_) => self.rewrite_place(
                        scope,
                        x,
                        filter.compose(RedirectFilter::CellsOnly),
                        filter,
                        mode,
                    ),
                    None => self.rewrite_expr(scope, x, mode, filter),
                };
                ExprKind::ByRef(*m, Arc::new(inner))
            }
            ExprKind::Block { exprs } => ExprKind::Block {
                exprs: self.rewrite_block(scope, exprs, mode, filter, None),
            },
            ExprKind::Apply(a) => {
                let function = match callee_ref(e) {
                    Some(f) => self.rewrite_expr(
                        scope,
                        f,
                        mode,
                        filter.compose(RedirectFilter::WithoutSnapshots),
                    ),
                    None => self.rewrite_expr(scope, &a.function, mode, filter),
                };
                let call = ApplyExpr {
                    function: Arc::new(function),
                    args: Arc::from_iter(a.args.iter().map(|(n, v)| {
                        (n.clone(), self.rewrite_expr(scope, v, mode, filter))
                    })),
                };
                if let Rewrite::Issue(issue) = mode {
                    return issue_call_with(e, call, issue, &|p| {
                        self.peek_redirect(scope, p, filter)
                    });
                }
                ExprKind::Apply(call)
            }
            ExprKind::Select(s) => {
                let live_arg =
                    reads_live_with(&s.arg, &|p| self.peek_redirect(scope, p, filter));
                let arg = match mode {
                    // CR claude for claude: [bug/medium] This wraps the scrutinee in
                    // `any(pc ~! e, e)` even when the select holds no call at all, and
                    // `any` does not fuse, so no select in a seq step can be native. `seq k
                    // { let o = #[native] select k { 1 => 2, _ => 3 }; o }` is refused with
                    // a message about `any(#seqpc.. ~! k, k)`, which the author never
                    // wrote; the same line builds outside a seq and in an `on` block, and
                    // the book says an attribute on a step reads as it would outside a seq.
                    // The wrapper serves a select whose arm holds an issued call. One with
                    // no call is a level, and `issue_expr` already fires the whole step
                    // value at entry. Wrap only when the select holds a call
                    // (`has_call(e)`). probe:
                    // design/review-2026-12-26/repro/t-seq-native-select-in-step.gx
                    // (t-seq-04)
                    Rewrite::Issue(issue) if !has_call(&s.arg) => entry_fire(
                        self.rewrite_expr(scope, &s.arg, mode, filter),
                        issue.pc,
                    ),
                    _ => self.rewrite_expr(scope, &s.arg, mode, filter),
                };
                let arms = Arc::from_iter(s.arms.iter().map(|(p, b)| {
                    let arm_scope = fresh_rew_block(scope);
                    p.structure_predicate.with_names(&mut |n| {
                        let id = bind_local(
                            &mut self.env,
                            &self.dummy_ori,
                            &arm_scope,
                            n.as_str(),
                        );
                        if live_arg {
                            self.local_redirects
                                .insert(id, (n.clone(), Redirect::Live(n.clone())));
                        }
                    });
                    let guard = p
                        .guard
                        .as_ref()
                        .map(|g| self.rewrite_expr(&arm_scope, g, mode, filter));
                    let mut p = p.clone();
                    p.guard = guard;
                    (p, self.rewrite_expr(&arm_scope, b, mode, filter))
                }));
                ExprKind::Select(SelectExpr { arg: Arc::new(arg), arms })
            }
            ExprKind::Catch(c) => {
                let cscope = fresh_rew_block(scope);
                bind_local(&mut self.env, &self.dummy_ori, &cscope, c.bind.name.as_str());
                ExprKind::Catch(Arc::new(CatchExpr {
                    bind: c.bind.clone(),
                    constraint: c.constraint.clone(),
                    handler: Arc::new(self.rewrite_expr(
                        &cscope,
                        &c.handler,
                        mode.deferred(),
                        filter,
                    )),
                    role: c.role.clone(),
                }))
            }
            ExprKind::Lambda(l) => {
                let args =
                    Arc::from_iter(l.args.iter().map(|a| Arg {
                        comments: a.comments.clone(),
                        kind: match &a.kind {
                            ArgKind::Defaulted(d) => ArgKind::Defaulted(
                                self.rewrite_expr(scope, d, mode.deferred(), filter),
                            ),
                            other => other.clone(),
                        },
                        pattern: a.pattern.clone(),
                        constraint: a.constraint.clone(),
                        pos: a.pos,
                    }));
                let fn_scope = fresh_rew_block(scope);
                for a in l.args.iter() {
                    bind_pattern(&mut self.env, &self.dummy_ori, &fn_scope, &a.pattern);
                }
                let body = match &l.body {
                    LambdaBody::Expr(b) => LambdaBody::Expr(self.rewrite_expr(
                        &fn_scope,
                        b,
                        mode.deferred(),
                        filter,
                    )),
                    LambdaBody::Builtin(s) => LambdaBody::Builtin(s.clone()),
                };
                ExprKind::Lambda(Arc::new(LambdaExpr {
                    vargs_comments: l.vargs_comments.clone(),
                    below: l.below.clone(),
                    args,
                    vargs: l.vargs.clone(),
                    rtype: l.rtype.clone(),
                    constraints: l.constraints.clone(),
                    throws: l.throws.clone(),
                    body,
                }))
            }
            _ => {
                return e
                    .map_children(&mut |c| self.rewrite_expr(scope, c, mode, filter));
            }
        };
        Expr {
            id: ExprId::new(),
            ori: e.ori.clone(),
            pos: e.pos,
            kind,
            dec: e.dec.clone(),
            str_form: e.str_form,
            radix: e.radix,
            end: e.end,
        }
    }
}

/// `stmts` rewritten as one sequential scope.
pub(super) fn rewrite_stmts(
    stmts: &[Expr],
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Arc<[Expr]> {
    if map.is_empty() && !matches!(mode, Rewrite::Issue(_)) {
        return Arc::from_iter(stmts.iter().cloned());
    }
    let (mut rew, seed_scope) = EnvRewriter::new(res, map);
    rew.rewrite_block(&seed_scope, stmts, mode, RedirectFilter::All, None)
}

pub(super) fn rewrite_with(
    e: &Expr,
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Expr {
    if map.is_empty() && !matches!(mode, Rewrite::Issue(_)) {
        return e.clone();
    }
    let (mut rew, seed_scope) = EnvRewriter::new(res, map);
    rew.rewrite_expr(&seed_scope, e, mode, RedirectFilter::All)
}
