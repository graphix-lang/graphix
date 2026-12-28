//! Free variable and connect reference walk over a lambda's defaults and body.

use crate::{
    BindId, PendingImport, SourcePosition,
    env::{Env, Glob, Lexical, Unsettled},
    expr::{
        self, Expr, ExprKind, ModPath, ModuleKind, Name, Origin, Sig, SigItem, SigKind,
    },
    ide::IdeMode,
    node::module::{
        compile_use_items_at, declared_modules, declares_module, drain_sig_uses_in,
        install_uses_in,
    },
    typ::Type,
};
use ahash::{AHashMap, AHashSet};
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt::Write,
    mem,
    sync::atomic::{AtomicU64, Ordering},
};
use triomphe::Arc;

static NEXT_CAP_SCOPE: AtomicU64 = AtomicU64::new(0);

fn fresh_block(parent: &ModPath) -> ModPath {
    let id = NEXT_CAP_SCOPE.fetch_add(1, Ordering::Relaxed);
    let comp = format_compact!("#cap{id}");
    ModPath(parent.0.append(comp.as_str()))
}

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
    if !has_scope_decls(argspec, body) {
        let mut w = SimpleFreeRefs::new(env, scope);
        for a in argspec {
            if let Some(d) = a.kind.default() {
                w.expr(d);
            }
        }
        w.scoped(|w| {
            for a in argspec {
                w.bound(&a.pattern);
            }
            w.expr(body);
        });
        return w.binds;
    }
    let mut w = EnvFreeRefs::new(env, replace);
    for a in argspec {
        if let Some(d) = a.kind.default() {
            w.expr(scope, d);
        }
    }
    let fn_scope = fresh_block(scope);
    for a in argspec {
        w.bind_pattern(&fn_scope, &a.pattern);
    }
    w.expr(&fn_scope, body);
    w.binds
}

fn has_scope_decls(argspec: &[expr::Arg], body: &Expr) -> bool {
    fn check(e: &Expr) -> bool {
        crate::stack::ensure_sufficient(|| match &e.kind {
            ExprKind::Use { .. } | ExprKind::Module { .. } | ExprKind::Trait(_) => true,
            _ => {
                let mut found = false;
                e.for_each_child(&mut |c| {
                    if !found {
                        found = check(c);
                    }
                });
                found
            }
        })
    }
    argspec.iter().any(|a| a.kind.default().is_some_and(check)) || check(body)
}

/// Fast O(1)-per-binding walker when a lambda contains no `use`, `mod`, or `trait`.
struct SimpleFreeRefs<'a> {
    env: &'a Env,
    scope: &'a ModPath,
    frames: SmallVec<[usize; 4]>,
    bind_top: LPooled<AHashMap<CompactString, u32>>,
    binds_undo: LPooled<Vec<(CompactString, Option<u32>)>>,
    binds: LPooled<Vec<BindId>>,
    seen: LPooled<AHashSet<BindId>>,
}

impl<'a> SimpleFreeRefs<'a> {
    fn new(env: &'a Env, scope: &'a ModPath) -> Self {
        Self {
            env,
            scope,
            frames: SmallVec::new(),
            bind_top: LPooled::take(),
            binds_undo: LPooled::take(),
            binds: LPooled::take(),
            seen: LPooled::take(),
        }
    }

    fn record(&mut self, id: BindId) {
        if self.seen.insert(id) {
            self.binds.push(id);
        }
    }

    fn push_frame(&mut self) {
        self.frames.push(self.binds_undo.len());
    }

    fn pop_frame(&mut self) {
        if let Some(undo_start) = self.frames.pop() {
            for (name, prev) in self.binds_undo.drain(undo_start..).rev() {
                match prev {
                    Some(d) => {
                        self.bind_top.insert(name, d);
                    }
                    None => {
                        self.bind_top.remove(&name);
                    }
                }
            }
        }
    }

    fn nearer(&mut self, n: &str) {
        let cur = (self.frames.len() - 1) as u32;
        match self.bind_top.get_mut(n) {
            Some(prev) => {
                if *prev != cur {
                    let old = mem::replace(prev, cur);
                    self.binds_undo.push((n.into(), Some(old)));
                }
            }
            None => {
                let key: CompactString = n.into();
                self.bind_top.insert(key.clone(), cur);
                self.binds_undo.push((key, None));
            }
        }
    }

    fn bound(&mut self, p: &expr::StructurePattern) {
        p.with_names(&mut |n| self.nearer(n.as_str()));
    }

    fn scoped(&mut self, f: impl FnOnce(&mut Self)) {
        self.push_frame();
        f(self);
        self.pop_frame();
    }

    fn block(&mut self, exprs: &[Expr]) {
        self.block_with(exprs, None, None);
    }

    fn block_with(
        &mut self,
        exprs: &[Expr],
        prefix_pat: Option<&expr::StructurePattern>,
        prefix_name: Option<&str>,
    ) {
        self.scoped(|w| {
            if let Some(pat) = prefix_pat {
                w.bound(pat);
            }
            if let Some(name) = prefix_name {
                w.nearer(name);
            }
            for e in exprs {
                match &e.kind {
                    ExprKind::Bind(b) => {
                        w.expr(e);
                        w.bound(&b.pattern);
                    }
                    _ => w.expr(e),
                }
            }
        })
    }

    fn note_ref(&mut self, name: &ModPath) {
        let mut parts = Path::parts(&**name);
        let Some(first) = parts.next() else { return };
        if parts.next().is_none() && self.bind_top.contains_key(first) {
            return;
        }
        if let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) {
            self.record(bind.id);
        }
    }

    fn expr(&mut self, e: &Expr) {
        crate::stack::ensure_sufficient(|| match &e.kind {
            ExprKind::Ref { name } => self.note_ref(name),
            ExprKind::Connect { name, value, .. } => {
                self.note_ref(name);
                self.expr(value);
            }
            ExprKind::Bind(b) if b.kind.is_rec() => self.scoped(|w| {
                w.bound(&b.pattern);
                w.expr(&b.value);
            }),
            ExprKind::Lambda(l) => self.scoped(|w| {
                for arg in l.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        w.expr(d);
                    }
                }
                l.args.iter().for_each(|a| w.bound(&a.pattern));
                if let expr::LambdaBody::Expr(body) = &l.body {
                    w.expr(body);
                }
            }),
            ExprKind::Block { exprs } => self.block(exprs),
            ExprKind::Select(s) => {
                self.expr(&s.arg);
                for (p, body) in s.arms.iter() {
                    self.scoped(|w| {
                        w.bound(&p.structure_predicate);
                        if let Some(g) = &p.guard {
                            w.expr(g);
                        }
                        w.expr(body);
                    });
                }
            }
            ExprKind::Catch(c) => {
                if let Some(m) = c.role.manual() {
                    self.expr(m);
                }
                self.scoped(|w| {
                    w.nearer(c.bind.name.as_str());
                    w.expr(&c.handler);
                    if let Some(a) = c.role.action() {
                        w.expr(a);
                    }
                });
            }
            ExprKind::TryWith(t) => {
                self.block(&t.body);
                self.block_with(&t.handler, None, Some(t.bind.name.as_str()));
            }
            ExprKind::Seq(sq) => {
                if let Some(a) = &sq.abort {
                    self.expr(a);
                }
                if let expr::SeqKind::Queued { flush: Some(f) } = &sq.kind {
                    self.expr(f);
                }
                match &sq.trigger {
                    Some(expr::SeqTrigger::Bind(b)) => {
                        self.expr(&b.value);
                        self.block_with(&sq.body, Some(&b.pattern), None);
                    }
                    Some(expr::SeqTrigger::Expr(t)) => {
                        self.expr(t);
                        self.block(&sq.body);
                    }
                    None => self.block(&sq.body),
                }
            }
            ExprKind::SeqMachine(m) => {
                self.expr(&m.pc);
                let nscopes = m.scopes.len().max(1);
                let mut m_bounds: SmallVec<[LPooled<Vec<CompactString>>; 2]> =
                    SmallVec::with_capacity(nscopes);
                for _ in 0..nscopes {
                    m_bounds.push(LPooled::take());
                }
                let saved_frames = self.frames.len();
                self.push_frame();
                let mut active: SmallVec<[usize; 8]> = SmallVec::from_iter([0usize]);
                let mut cur_scope = 0usize;
                for step in m.steps.iter() {
                    let target = step.scope as usize;
                    if target != cur_scope {
                        let mut path: SmallVec<[usize; 8]> = SmallVec::new();
                        let mut s = target;
                        loop {
                            path.push(s);
                            if s == 0 {
                                break;
                            }
                            s = m.scopes[s] as usize;
                        }
                        path.reverse();
                        let common = active
                            .iter()
                            .zip(path.iter())
                            .take_while(|(a, b)| a == b)
                            .count();
                        while active.len() > common {
                            active.pop();
                            self.pop_frame();
                        }
                        for &pushed in &path[common..] {
                            self.push_frame();
                            for n in m_bounds[pushed].iter() {
                                self.nearer(n.as_str());
                            }
                            active.push(pushed);
                        }
                        cur_scope = target;
                    }
                    for e in step.items.iter() {
                        match &e.kind {
                            ExprKind::Bind(b) => {
                                self.expr(e);
                                b.pattern.with_names(&mut |n| {
                                    self.nearer(n.as_str());
                                    m_bounds[cur_scope].push(n.as_str().into());
                                });
                            }
                            _ => self.expr(e),
                        }
                    }
                }
                while active.pop().is_some() {
                    self.pop_frame();
                }
                debug_assert_eq!(self.frames.len(), saved_frames);
            }
            _ => e.for_each_child(&mut |c| self.expr(c)),
        })
    }
}

/// Compiler-exact walker backed by a scratch [`Env`] and the compiler's own
/// `use`-installation routines (`install_uses_in`, `WaitingUses::retry_in`,
/// `compile_use_items_at`, `drain_sig_uses_in`) for lambdas containing `use`,
/// `mod`, or `trait`.
struct EnvFreeRefs<'a> {
    base_env: &'a Env,
    env: Env,
    pending: LPooled<Vec<PendingImport>>,
    replace: bool,
    dummy_ori: Arc<Origin>,
    binds: LPooled<Vec<BindId>>,
    seen: LPooled<AHashSet<BindId>>,
}

impl<'a> EnvFreeRefs<'a> {
    fn new(base_env: &'a Env, replace: bool) -> Self {
        let mut env = base_env.clone();
        env.ide = IdeMode::Off;
        Self {
            base_env,
            env,
            pending: LPooled::take(),
            replace,
            dummy_ori: Arc::new(Origin::default()),
            binds: LPooled::take(),
            seen: LPooled::take(),
        }
    }

    fn record(&mut self, id: BindId) {
        if self.base_env.by_id.contains_key(&id) && self.seen.insert(id) {
            self.binds.push(id);
        }
    }

    fn bind_local(&mut self, scope: &ModPath, name: &str) {
        self.env.bind_variable(
            scope,
            name,
            Type::Bottom,
            SourcePosition::NOWHERE,
            self.dummy_ori.clone(),
        );
    }

    fn bind_pattern(&mut self, scope: &ModPath, p: &expr::StructurePattern) {
        p.with_names(&mut |n| self.bind_local(scope, n.as_str()));
    }

    fn note_ref(&mut self, scope: &ModPath, name: &ModPath) {
        if let Ok(Some((_, bind))) = self.env.lookup_bind(scope, name) {
            let id = bind.id;
            self.record(id);
        }
    }

    fn walk_block_at(
        &mut self,
        scope: &ModPath,
        exprs: &[Expr],
        module: bool,
        prefix_pat: Option<&expr::StructurePattern>,
        prefix_name: Option<&str>,
    ) {
        let refs: SmallVec<[&Expr; 32]> = exprs.iter().collect();
        for e in refs.iter() {
            declared_modules(e, &mut |name| {
                self.env.lexical.modules.insert_cow(ModPath(scope.append(name)));
            });
        }
        let mut waiting_uses = install_uses_in(
            &mut self.env,
            &mut self.pending,
            self.replace,
            scope,
            module,
            &refs,
        )
        .ok();
        let mut later = Unsettled::default();
        for (i, e) in refs.iter().enumerate() {
            declared_modules(e, &mut |name| {
                later.modules.push((i, name.name.as_str().into()));
            });
            if let ExprKind::Trait(t) = &e.kind {
                later.traits.push((i, t.name.as_str().into()));
            }
        }
        if let Some(wu) = &waiting_uses {
            wu.record_unsettled(&mut later);
        }
        let brings = !later.is_empty();
        let reopened = self.env.open_list(scope, later);
        if let Some(pat) = prefix_pat {
            self.bind_pattern(scope, pat);
        }
        if let Some(name) = prefix_name {
            self.bind_local(scope, name);
        }
        let n = exprs.len();
        for (i, e) in exprs.iter().enumerate() {
            let declares_mod = declares_module(e);
            if brings && declares_mod {
                self.env.settle_statement(scope, i);
            }
            match &e.kind {
                ExprKind::Use { reexport, names } => {
                    if (module || i + 1 < n)
                        && waiting_uses.as_ref().is_none_or(|wu| wu.is_waiting(i))
                    {
                        let _ = compile_use_items_at(
                            &mut self.env,
                            &mut self.pending,
                            e.pos,
                            &e.ori,
                            scope,
                            self.replace,
                            *reexport,
                            names,
                        );
                    }
                }
                ExprKind::Bind(b) => {
                    if b.kind.is_rec() {
                        self.bind_pattern(scope, &b.pattern);
                        self.expr(scope, &b.value);
                    } else {
                        self.expr(scope, &b.value);
                        self.bind_pattern(scope, &b.pattern);
                    }
                }
                ExprKind::Trait(t) => {
                    let tpath = ModPath(scope.append(&t.name));
                    self.env.lexical.modules.insert_cow(tpath.clone());
                    for m in t.methods.iter() {
                        self.bind_local(&tpath, &m.name);
                    }
                    if brings {
                        self.env.settle_statement(scope, i);
                    }
                    if let Some(wu) = waiting_uses.as_mut() {
                        let _ = wu.retry_in(
                            &mut self.env,
                            &mut self.pending,
                            self.replace,
                            scope,
                            i + 1,
                        );
                    }
                    self.walk_trait_defaults(scope, t);
                }
                _ => self.expr(scope, e),
            }
            if declares_mod {
                if let Some(wu) = waiting_uses.as_mut() {
                    let _ = wu.retry_in(
                        &mut self.env,
                        &mut self.pending,
                        self.replace,
                        scope,
                        i + 1,
                    );
                }
            }
        }
        self.env.close_list(scope, reopened);
    }

    fn bind_sig_for_names(&mut self, mod_scope: &ModPath, sig: &Sig) {
        self.env.lexical.modules.insert_cow(mod_scope.clone());
        for si in sig.items.iter() {
            if let SigKind::Module(m) = &si.kind {
                self.env.lexical.modules.insert_cow(ModPath(mod_scope.append(m)));
            }
        }
        let mut later = Unsettled::default();
        for (i, si) in sig.items.iter().enumerate() {
            if let SigKind::Trait(t) = &si.kind {
                later.traits.push((i, t.name.as_str().into()));
            }
        }
        let reopened = self.env.open_list(mod_scope, later);
        let mut uncompiled_traits: SmallVec<[&str; 4]> = sig
            .items
            .iter()
            .filter_map(|si| match &si.kind {
                SigKind::Trait(t) => Some(t.name.as_str()),
                _ => None,
            })
            .collect();
        let mut waiting_uses: SmallVec<[(usize, &SigItem); 8]> = sig
            .items
            .iter()
            .enumerate()
            .filter(|(_, si)| matches!(si.kind, SigKind::Use { .. }))
            .collect();
        let _ = drain_sig_uses_in(
            &mut self.env,
            &mut self.pending,
            mod_scope,
            &mut waiting_uses,
            &uncompiled_traits,
        );
        for (i, si) in sig.items.iter().enumerate() {
            if let SigKind::Trait(t) = &si.kind {
                let tpath = ModPath(mod_scope.append(&t.name));
                self.env.lexical.modules.insert_cow(tpath.clone());
                for m in t.methods.iter() {
                    self.bind_local(&tpath, &m.name);
                }
                self.env.settle_statement(mod_scope, i);
                uncompiled_traits.retain(|name| *name != t.name.as_str());
                if !waiting_uses.is_empty() {
                    let _ = drain_sig_uses_in(
                        &mut self.env,
                        &mut self.pending,
                        mod_scope,
                        &mut waiting_uses,
                        &uncompiled_traits,
                    );
                }
            }
        }
        for (_, si) in waiting_uses.iter() {
            if let SigKind::Use { reexport, names } = &si.kind {
                let _ = compile_use_items_at(
                    &mut self.env,
                    &mut self.pending,
                    si.pos,
                    &si.ori,
                    mod_scope,
                    false,
                    *reexport,
                    names,
                );
            }
        }
        for si in sig.items.iter() {
            if let SigKind::Bind(b) = &si.kind {
                self.bind_local(mod_scope, &b.name);
            }
        }
        self.env.close_list(mod_scope, reopened);
    }

    fn export_sig_modules(&mut self, inner: &Lexical, mod_scope: &ModPath, sig: &Sig) {
        let mut sub: LPooled<String> = LPooled::take();
        for si in sig.items.iter() {
            if let SigKind::Module(m) = &si.kind {
                let at = ModPath(mod_scope.append(m));
                sub.clear();
                let _ = write!(sub, "{}/", at.0);
                let under =
                    |path: &ModPath| *path == at || path.starts_with(sub.as_str());
                self.env.lexical.modules.insert_cow(at.clone());
                for p in inner.modules.iter().filter(|p| under(p)) {
                    self.env.lexical.modules.insert_cow(p.clone());
                }
                for (p, binds) in inner.binds.iter().filter(|(p, _)| under(p)) {
                    self.env.lexical.binds.insert_cow(p.clone(), binds.clone());
                }
            }
        }
    }

    fn walk_static_mod_with_sig(
        &mut self,
        scope: &ModPath,
        name: &Name,
        sig: &Sig,
        exprs: &[Expr],
    ) {
        let mod_scope = ModPath(scope.append(name));
        let mut inner_lexical = self.env.lexical.clone();
        inner_lexical.modules.insert_cow(mod_scope.clone());
        self.bind_sig_for_names(&mod_scope, sig);
        self.env.swap_lexical(&mut inner_lexical);
        self.walk_block_at(&mod_scope, exprs, true, None, None);
        self.env.swap_lexical(&mut inner_lexical);
        self.export_sig_modules(&inner_lexical, &mod_scope, sig);
    }

    // CR claude for claude: [dead/low] This, the `Trait` and `Impl` arms of `expr` and
    // of `walk_block_at`, `later.traits` and the trait half of `bind_sig_for_names` run
    // only for a trait or an impl inside a function body, which the compiler refuses
    // ("trait T is in a function body"). About 100 lines. Delete them, or name the
    // program that needs them. probe:
    // design/review-2026-12-26/repro/rev1228-07-trait-in-body-walk-dead.gx (rev1228-07)
    fn walk_trait_defaults(&mut self, scope: &ModPath, t: &expr::TraitExpr) {
        let tpath = ModPath(scope.append(&t.name));
        if !t.methods.iter().any(|m| m.default.is_some()) {
            return;
        }
        let dscope = fresh_block(scope);
        self.env.import_glob(&dscope, Glob::Module(tpath));
        for m in t.methods.iter() {
            if let Some(default) = &m.default {
                self.expr(&dscope, default);
            }
        }
    }

    fn expr(&mut self, scope: &ModPath, e: &Expr) {
        crate::stack::ensure_sufficient(|| match &e.kind {
            ExprKind::Ref { name } => self.note_ref(scope, name),
            ExprKind::Connect { name, value, .. } => {
                self.note_ref(scope, name);
                self.expr(scope, value);
            }
            ExprKind::Bind(b) => {
                if b.kind.is_rec() {
                    let bscope = fresh_block(scope);
                    self.bind_pattern(&bscope, &b.pattern);
                    self.expr(&bscope, &b.value);
                } else {
                    self.expr(scope, &b.value);
                }
            }
            ExprKind::Lambda(l) => {
                for arg in l.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        self.expr(scope, d);
                    }
                }
                let fn_scope = fresh_block(scope);
                for a in l.args.iter() {
                    self.bind_pattern(&fn_scope, &a.pattern);
                }
                if let expr::LambdaBody::Expr(body) = &l.body {
                    self.expr(&fn_scope, body);
                }
            }
            ExprKind::Block { exprs } => {
                let bscope = fresh_block(scope);
                self.walk_block_at(&bscope, exprs, false, None, None);
            }
            ExprKind::Select(s) => {
                self.expr(scope, &s.arg);
                for (p, body) in s.arms.iter() {
                    let arm_scope = fresh_block(scope);
                    self.bind_pattern(&arm_scope, &p.structure_predicate);
                    if let Some(g) = &p.guard {
                        self.expr(&arm_scope, g);
                    }
                    self.expr(&arm_scope, body);
                }
            }
            ExprKind::Catch(c) => {
                if let Some(m) = c.role.manual() {
                    self.expr(scope, m);
                }
                let cscope = fresh_block(scope);
                self.bind_local(&cscope, c.bind.name.as_str());
                self.expr(&cscope, &c.handler);
                if let Some(a) = c.role.action() {
                    self.expr(&cscope, a);
                }
            }
            ExprKind::TryWith(t) => {
                let bscope = fresh_block(scope);
                self.walk_block_at(&bscope, &t.body, false, None, None);
                let hscope = fresh_block(scope);
                self.walk_block_at(
                    &hscope,
                    &t.handler,
                    false,
                    None,
                    Some(t.bind.name.as_str()),
                );
            }
            ExprKind::Seq(sq) => {
                if let Some(a) = &sq.abort {
                    self.expr(scope, a);
                }
                if let expr::SeqKind::Queued { flush: Some(f) } = &sq.kind {
                    self.expr(scope, f);
                }
                let bscope = fresh_block(scope);
                match &sq.trigger {
                    Some(expr::SeqTrigger::Bind(b)) => {
                        self.expr(scope, &b.value);
                        self.walk_block_at(
                            &bscope,
                            &sq.body,
                            false,
                            Some(&b.pattern),
                            None,
                        );
                    }
                    Some(expr::SeqTrigger::Expr(t)) => {
                        self.expr(scope, t);
                        self.walk_block_at(&bscope, &sq.body, false, None, None);
                    }
                    None => self.walk_block_at(&bscope, &sq.body, false, None, None),
                }
            }
            ExprKind::SeqMachine(m) => {
                self.expr(scope, &m.pc);
                let nscopes = m.scopes.len().max(1);
                let mut scopes: SmallVec<[Option<ModPath>; 8]> =
                    smallvec::smallvec![None; nscopes];
                scopes[0] = Some(fresh_block(scope));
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
                    let s = fresh_block(&p);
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
                            ExprKind::Bind(b) => {
                                if b.kind.is_rec() {
                                    self.bind_pattern(step_scope, &b.pattern);
                                    self.expr(step_scope, &b.value);
                                } else {
                                    self.expr(step_scope, &b.value);
                                    self.bind_pattern(step_scope, &b.pattern);
                                }
                            }
                            _ => self.expr(step_scope, item),
                        }
                    }
                }
            }
            ExprKind::Trait(t) => {
                let tpath = ModPath(scope.append(&t.name));
                self.env.lexical.modules.insert_cow(tpath.clone());
                for m in t.methods.iter() {
                    self.bind_local(&tpath, &m.name);
                }
                self.walk_trait_defaults(scope, t);
            }
            ExprKind::Impl(im) => {
                let iscope = fresh_block(scope);
                self.walk_block_at(&iscope, &im.methods, true, None, None);
            }
            ExprKind::Module { name, value } => match &**value {
                ModuleKind::Resolved { exprs, sig: None, .. } => {
                    let mod_scope = ModPath(scope.append(name));
                    self.env.lexical.modules.insert_cow(mod_scope.clone());
                    self.walk_block_at(&mod_scope, exprs, true, None, None);
                }
                ModuleKind::Resolved { exprs, sig: Some(sig), .. } => {
                    self.walk_static_mod_with_sig(scope, name, sig, exprs);
                }
                ModuleKind::Dynamic { sig, source } => {
                    self.expr(scope, source);
                    let mod_scope = ModPath(scope.append(name));
                    self.bind_sig_for_names(&mod_scope, sig);
                    for si in sig.items.iter() {
                        if let SigKind::Trait(t) = &si.kind {
                            self.walk_trait_defaults(&mod_scope, t);
                        }
                    }
                }
                ModuleKind::Unresolved { .. } => (),
            },
            _ => e.for_each_child(&mut |c| self.expr(scope, c)),
        })
    }
}

#[cfg(test)]
#[path = "writes_test.rs"]
mod test;
