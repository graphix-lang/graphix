//! Free variable and connect reference walk over a lambda's defaults and body.

use crate::{
    BindId,
    env::{Env, Glob, LookupHit, UseAnchor},
    expr::{self, Expr, ExprKind, ModPath, ModuleKind, SigKind, UseItem},
    node::module::declared_module_decls,
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::CompactString;
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::mem;

/// Outer bindings referenced (`Ref` or `Connect`) by a lambda's default
/// expressions and body, respecting all inner lexical bindings, shadowing, and
/// block-wide `use` statements (named, renamed, module, and glob).
pub(crate) fn free_binds(
    env: &Env,
    scope: &ModPath,
    argspec: &[expr::Arg],
    body: &Expr,
) -> LPooled<Vec<BindId>> {
    let mut w = FreeRefs::new(env, scope);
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
    w.binds
}

enum LocalImport {
    External {
        scope: ModPath,
        name: CompactString,
        keyword_anchored: bool,
    },
    /// Names a module or trait declared inside the lambda body: shadows module
    /// lookups, not values.
    LocalModule,
    /// Names a value imported from a module or trait declared inside the lambda
    /// body: shadows value lookups, not modules.
    LocalValue,
}

enum LocalGlob {
    External(Glob),
    Local { values: SmallVec<[CompactString; 4]>, modules: SmallVec<[CompactString; 2]> },
}

enum ModHit {
    External(ModPath),
    Local,
    Missing,
}

struct FrameUses {
    imports: LPooled<AHashMap<CompactString, LocalImport>>,
    globs: SmallVec<[LocalGlob; 2]>,
}

impl FrameUses {
    fn new() -> Self {
        Self { imports: LPooled::take(), globs: SmallVec::new() }
    }
}

struct Frame {
    binds_undo_start: usize,
    mods_undo_start: usize,
    has_uses: bool,
    uses: Option<FrameUses>,
}

struct FreeRefs<'a> {
    env: &'a Env,
    scope: &'a ModPath,
    frames: SmallVec<[Frame; 4]>,
    /// Indices into `frames` that have `uses.is_some()`, in ascending order.
    uses_frames: SmallVec<[u32; 4]>,
    /// Deepest active frame index binding each local variable name.
    bind_top: LPooled<AHashMap<CompactString, u32>>,
    /// Undo log for `bind_top`, sliced by each frame's `binds_undo_start`.
    binds_undo: LPooled<Vec<(CompactString, Option<u32>)>>,
    /// Deepest active frame index declaring each local module or trait name.
    mod_top: LPooled<AHashMap<CompactString, u32>>,
    /// Undo log for `mod_top`, sliced by each frame's `mods_undo_start`.
    mods_undo: LPooled<Vec<(CompactString, Option<u32>)>>,
    /// Resolved outer `BindId`s reached during the walk.
    binds: LPooled<Vec<BindId>>,
    seen: LPooled<AHashSet<BindId>>,
}

fn local_module_exports(
    kind: &ModuleKind,
) -> (SmallVec<[CompactString; 4]>, SmallVec<[CompactString; 2]>) {
    let mut values = SmallVec::new();
    let mut modules = SmallVec::new();
    match kind {
        ModuleKind::Dynamic { sig, .. } => {
            for si in sig.items.iter() {
                match &si.kind {
                    SigKind::Bind(b) => values.push(b.name.as_str().into()),
                    SigKind::Module(m) => modules.push(m.as_str().into()),
                    SigKind::Trait(t) => modules.push(t.name.as_str().into()),
                    _ => (),
                }
            }
        }
        ModuleKind::Resolved { exprs, .. } => {
            for e in exprs.iter() {
                match &e.kind {
                    ExprKind::Bind(b) => {
                        b.pattern.with_names(&mut |n| values.push(n.as_str().into()));
                    }
                    ExprKind::Module { name, .. } => modules.push(name.as_str().into()),
                    ExprKind::Trait(t) => modules.push(t.name.as_str().into()),
                    _ => (),
                }
            }
        }
        ModuleKind::Unresolved { .. } => (),
    }
    (values, modules)
}

fn use_item_first_non_kw(item: &UseItem) -> Option<&str> {
    let mut parts = Path::parts(&*item.path.0);
    let first = parts.next()?;
    if matches!(first, "self" | "super" | "package" | "*") {
        return None;
    }
    match parts.next() {
        Some(_) => Some(first),
        None => item.rename.as_ref().filter(|r| r.as_str() != first).map(|_| first),
    }
}

fn use_item_bound(item: &UseItem) -> Option<&str> {
    if item.is_glob() {
        return None;
    }
    item.bound_name().or_else(|| Path::basename(&*item.path.0))
}

impl<'a> FreeRefs<'a> {
    fn new(env: &'a Env, scope: &'a ModPath) -> Self {
        Self {
            env,
            scope,
            frames: SmallVec::new(),
            uses_frames: SmallVec::new(),
            bind_top: LPooled::take(),
            binds_undo: LPooled::take(),
            mod_top: LPooled::take(),
            mods_undo: LPooled::take(),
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
        self.frames.push(Frame {
            binds_undo_start: self.binds_undo.len(),
            mods_undo_start: self.mods_undo.len(),
            has_uses: false,
            uses: None,
        });
    }

    fn pop_frame(&mut self) {
        if let Some(frame) = self.frames.pop() {
            if frame.has_uses {
                self.uses_frames.pop();
            }
            for (name, prev) in self.binds_undo.drain(frame.binds_undo_start..).rev() {
                match prev {
                    Some(d) => {
                        self.bind_top.insert(name, d);
                    }
                    None => {
                        self.bind_top.remove(&name);
                    }
                }
            }
            for (name, prev) in self.mods_undo.drain(frame.mods_undo_start..).rev() {
                match prev {
                    Some(d) => {
                        self.mod_top.insert(name, d);
                    }
                    None => {
                        self.mod_top.remove(&name);
                    }
                }
            }
        }
    }

    fn cur_uses_mut(&mut self) -> &mut FrameUses {
        let idx = (self.frames.len() - 1) as u32;
        let frame = self.frames.last_mut().expect("active frame");
        if !frame.has_uses {
            frame.has_uses = true;
            self.uses_frames.push(idx);
        }
        frame.uses.get_or_insert_with(FrameUses::new)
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

    fn nearer_mod(&mut self, n: &str) {
        let cur = (self.frames.len() - 1) as u32;
        match self.mod_top.get_mut(n) {
            Some(prev) => {
                if *prev != cur {
                    let old = mem::replace(prev, cur);
                    self.mods_undo.push((n.into(), Some(old)));
                }
            }
            None => {
                let key: CompactString = n.into();
                self.mod_top.insert(key.clone(), cur);
                self.mods_undo.push((key, None));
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

    fn resolve_module_path(&self, segs: &[&str]) -> ModHit {
        let Some((&first, rest)) = segs.split_first() else { return ModHit::Missing };
        if matches!(first, "self" | "super" | "package") {
            let p = ModPath::from_iter(segs.iter().copied());
            return match self.env.canonical_modpath(self.scope, &p) {
                Ok(Some(m)) => ModHit::External(m),
                _ => ModHit::Missing,
            };
        }
        let mod_at = self.mod_top.get(first).copied();
        let mut base: Option<ModPath> = None;
        let mut shadowed = false;
        for &idx in self.uses_frames.iter().rev() {
            if mod_at.is_some_and(|m| idx <= m) {
                return ModHit::Local;
            }
            let Some(uses) = &self.frames[idx as usize].uses else { continue };
            if let Some(imp) = uses.imports.get(first) {
                match imp {
                    LocalImport::LocalModule => return ModHit::Local,
                    LocalImport::LocalValue => (),
                    LocalImport::External { scope, name, keyword_anchored } => match self
                        .env
                        .resolve_import_module(self.scope, scope, name, *keyword_anchored)
                    {
                        Ok(LookupHit::Found(m)) => {
                            base = Some(m);
                            break;
                        }
                        Ok(LookupHit::Shadowed) | Err(_) => {
                            shadowed = true;
                            break;
                        }
                        Ok(LookupHit::Miss) => (),
                    },
                }
            }
            for g in uses.globs.iter() {
                match g {
                    LocalGlob::External(glob) => {
                        if let Some(m) = self.env.resolve_glob_module(glob, first) {
                            base = Some(m);
                            break;
                        }
                    }
                    LocalGlob::Local { modules, .. } => {
                        if modules.iter().any(|m| m.as_str() == first) {
                            return ModHit::Local;
                        }
                    }
                }
            }
            if base.is_some() {
                break;
            }
        }
        if !shadowed && base.is_none() && mod_at.is_some() {
            return ModHit::Local;
        }
        if shadowed {
            return ModHit::Missing;
        }
        let m = match base {
            Some(m) => match self.env.descend_module(self.scope, m, rest) {
                Ok(Some(m)) => m,
                _ => return ModHit::Missing,
            },
            None => {
                let p = ModPath::from_iter(segs.iter().copied());
                match self.env.canonical_modpath(self.scope, &p) {
                    Ok(Some(m)) => m,
                    _ => return ModHit::Missing,
                }
            }
        };
        ModHit::External(m)
    }

    fn try_install_item(
        &mut self,
        item: &UseItem,
        local_mods: &[(&str, &ModuleKind)],
    ) -> bool {
        let parts: SmallVec<[&str; 6]> = Path::parts(&*item.path.0).collect();
        if parts.is_empty() {
            return true;
        }
        let modpath = |p: &str| ModPath(Path::from(ArcStr::from(p)));
        let is_bare_kw = |prefix: &[&str]| {
            matches!(prefix, ["self"] | ["package"])
                || (!prefix.is_empty() && prefix.iter().all(|s| *s == "super"))
        };
        if item.is_glob() {
            let prefix = &parts[..parts.len() - 1];
            if prefix.is_empty() {
                return true;
            }
            let glob = if is_bare_kw(prefix) {
                match self.env.use_anchor(self.scope, prefix) {
                    Ok(Some(UseAnchor::Chain(a))) => {
                        LocalGlob::External(Glob::Chain(modpath(a)))
                    }
                    Ok(Some(UseAnchor::Module(m))) => {
                        LocalGlob::External(Glob::Module(m))
                    }
                    _ => return false,
                }
            } else {
                match self.resolve_module_path(prefix) {
                    ModHit::External(m) => LocalGlob::External(Glob::Module(m)),
                    ModHit::Local => {
                        let (values, modules) = match prefix {
                            [name] => local_mods
                                .iter()
                                .find(|(n, _)| n == name)
                                .map(|(_, k)| local_module_exports(k))
                                .unwrap_or_default(),
                            _ => Default::default(),
                        };
                        LocalGlob::Local { values, modules }
                    }
                    ModHit::Missing => return false,
                }
            };
            self.cur_uses_mut().globs.push(glob);
            return true;
        }
        let Some((&base, prefix)) = parts.split_last() else { return true };
        let key: CompactString = item.bound_name().unwrap_or(base).into();
        let entry = if prefix.is_empty() {
            match self.resolve_module_path(&[base]) {
                ModHit::External(m) => LocalImport::External {
                    scope: modpath(Path::dirname(&*m).unwrap_or("/")),
                    name: Path::basename(&*m).unwrap_or(base).into(),
                    keyword_anchored: false,
                },
                ModHit::Local => LocalImport::LocalModule,
                ModHit::Missing => return false,
            }
        } else if is_bare_kw(prefix) {
            match self.env.use_anchor(self.scope, prefix) {
                Ok(Some(UseAnchor::Chain(a))) => LocalImport::External {
                    scope: modpath(a),
                    name: base.into(),
                    keyword_anchored: true,
                },
                Ok(Some(UseAnchor::Module(m))) => LocalImport::External {
                    scope: m,
                    name: base.into(),
                    keyword_anchored: false,
                },
                _ => return false,
            }
        } else {
            match self.resolve_module_path(prefix) {
                ModHit::External(m) => LocalImport::External {
                    scope: m,
                    name: base.into(),
                    keyword_anchored: false,
                },
                ModHit::Local => {
                    let is_mod = match prefix {
                        [name] => local_mods.iter().find(|(n, _)| n == name).is_some_and(
                            |(_, k)| {
                                local_module_exports(k)
                                    .1
                                    .iter()
                                    .any(|m| m.as_str() == base)
                            },
                        ),
                        _ => false,
                    };
                    if is_mod {
                        LocalImport::LocalModule
                    } else {
                        LocalImport::LocalValue
                    }
                }
                ModHit::Missing => return false,
            }
        };
        self.cur_uses_mut().imports.entry(key).or_insert(entry);
        true
    }

    fn install_block_uses(&mut self, exprs: &[Expr]) {
        let mut local_mods: SmallVec<[(&str, &ModuleKind); 2]> = SmallVec::new();
        let mut pending: SmallVec<[&UseItem; 8]> = SmallVec::new();
        for e in exprs {
            let mods_before = local_mods.len();
            declared_module_decls(e, &mut |name, value| {
                local_mods.push((name.name.as_str(), value));
            });
            for &(name, _) in &local_mods[mods_before..] {
                self.nearer_mod(name);
            }
            match &e.kind {
                ExprKind::Trait(t) => {
                    self.nearer_mod(t.name.as_str());
                }
                ExprKind::Use { names, .. } => {
                    pending.extend(names.iter());
                }
                _ => (),
            }
        }
        if pending.is_empty() {
            return;
        }
        let is_kw_lead = |item: &UseItem| {
            matches!(
                Path::parts(&*item.path.0).next(),
                Some("self" | "super" | "package")
            )
        };
        loop {
            let before = pending.len();
            let has_glob = pending.iter().any(|it| it.is_glob());
            for priority_only in [true, false] {
                let mut i = 0;
                while i < pending.len() {
                    let item = pending[i];
                    if priority_only && has_glob && !item.is_glob() && !is_kw_lead(item) {
                        i += 1;
                        continue;
                    }
                    let blocked = use_item_first_non_kw(item).is_some_and(|lead| {
                        pending.iter().enumerate().any(|(j, other)| {
                            j != i && use_item_bound(other) == Some(lead)
                        })
                    });
                    if blocked {
                        i += 1;
                        continue;
                    }
                    if self.try_install_item(item, &local_mods) {
                        pending.remove(i);
                    } else {
                        i += 1;
                    }
                }
                if pending.len() < before {
                    break;
                }
            }
            if pending.is_empty() || pending.len() == before {
                break;
            }
        }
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
            w.install_block_uses(exprs);
            if let Some(pat) = prefix_pat {
                w.bound(pat);
            }
            if let Some(name) = prefix_name {
                w.nearer(name);
            }
            for e in exprs {
                match &e.kind {
                    ExprKind::Use { .. } => (),
                    ExprKind::Bind(b) => {
                        w.expr(e);
                        w.bound(&b.pattern)
                    }
                    _ => w.expr(e),
                }
            }
        })
    }

    fn note_ref(&mut self, name: &ModPath) {
        let mut parts_iter = Path::parts(&**name);
        let Some(first) = parts_iter.next() else { return };
        let Some(second) = parts_iter.next() else {
            let base = first;
            let bound_at = self.bind_top.get(base).copied();
            if base == "self" {
                if bound_at.is_some() {
                    return;
                }
                if let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) {
                    self.record(bind.id);
                }
                return;
            }
            for &idx in self.uses_frames.iter().rev() {
                if bound_at.is_some_and(|b| idx <= b) {
                    return;
                }
                let Some(uses) = &self.frames[idx as usize].uses else { continue };
                if let Some(imp) = uses.imports.get(base) {
                    match imp {
                        LocalImport::LocalValue => return,
                        LocalImport::LocalModule => (),
                        LocalImport::External { scope, name, keyword_anchored } => {
                            match self.env.resolve_import_bind(
                                self.scope,
                                scope,
                                name,
                                *keyword_anchored,
                            ) {
                                Ok(LookupHit::Found((_, bind))) => {
                                    self.record(bind.id);
                                    return;
                                }
                                Ok(LookupHit::Shadowed) | Err(_) => return,
                                Ok(LookupHit::Miss) => (),
                            }
                        }
                    }
                }
                let mut glob_hit = false;
                let mut glob_ids: SmallVec<[BindId; 2]> = SmallVec::new();
                for g in uses.globs.iter() {
                    match g {
                        LocalGlob::External(glob) => {
                            if let Some((_, bind)) =
                                self.env.resolve_glob_bind(glob, base)
                            {
                                glob_ids.push(bind.id);
                                glob_hit = true;
                            }
                        }
                        LocalGlob::Local { values, .. } => {
                            if values.iter().any(|n| n.as_str() == base) {
                                glob_hit = true;
                            }
                        }
                    }
                }
                if glob_hit {
                    for id in glob_ids {
                        self.record(id);
                    }
                    return;
                }
            }
            if bound_at.is_some() {
                return;
            }
            if let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) {
                self.record(bind.id);
            }
            return;
        };
        if matches!(first, "self" | "super" | "package") || first.starts_with('#') {
            if let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) {
                self.record(bind.id);
            }
            return;
        }
        let mut parts: SmallVec<[&str; 4]> = SmallVec::from_iter([first, second]);
        parts.extend(parts_iter);
        let Some((&base, prefix)) = parts.split_last() else { return };
        if let ModHit::External(m) = self.resolve_module_path(prefix)
            && let Ok(LookupHit::Found((_, bind))) =
                self.env.resolve_import_bind(self.scope, &m, base, false)
        {
            self.record(bind.id);
        }
    }

    fn expr(&mut self, e: &Expr) {
        crate::stack::ensure_sufficient(|| match &e.kind {
            ExprKind::Ref { name } => self.note_ref(name),
            ExprKind::Connect { name, value, .. } => {
                self.note_ref(name);
                self.expr(value)
            }
            ExprKind::Bind(b) if b.kind.is_rec() => self.scoped(|w| {
                w.bound(&b.pattern);
                w.expr(&b.value)
            }),
            ExprKind::Lambda(l) => self.scoped(|w| {
                for arg in l.args.iter() {
                    if let Some(d) = arg.kind.default() {
                        w.expr(d)
                    }
                }
                l.args.iter().for_each(|a| w.bound(&a.pattern));
                if let expr::LambdaBody::Expr(body) = &l.body {
                    w.expr(body)
                }
            }),
            ExprKind::Block { exprs } => self.block(exprs),
            ExprKind::Select(s) => {
                self.expr(&s.arg);
                for (p, body) in s.arms.iter() {
                    self.scoped(|w| {
                        w.bound(&p.structure_predicate);
                        if let Some(g) = &p.guard {
                            w.expr(g)
                        }
                        w.expr(body)
                    })
                }
            }
            ExprKind::Catch(c) => {
                if let Some(m) = c.role.manual() {
                    self.expr(m)
                }
                self.scoped(|w| {
                    w.nearer(c.bind.name.as_str());
                    w.expr(&c.handler);
                    if let Some(a) = c.role.action() {
                        w.expr(a)
                    }
                })
            }
            ExprKind::TryWith(t) => {
                self.block(&t.body);
                self.block_with(&t.handler, None, Some(t.bind.name.as_str()));
            }
            ExprKind::Seq(sq) => {
                if let Some(a) = &sq.abort {
                    self.expr(a)
                }
                if let expr::SeqKind::Queued { flush: Some(f) } = &sq.kind {
                    self.expr(f)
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
            // CR claude for claude: [bug/critical] c-bind-01 is closed only for the
            // forms it named: the check still accepts programs whose native code reads
            // an integer the program picked as a pointer, and they die with SIGSEGV.
            // This walk resolves a body's names a second time, and differs from the
            // compiler in two ways. A static `mod` in a body is not walked at all, so
            // `|x| { mod sub; (sub::v, x) }`, where `sub` reads an open `super::acc`,
            // becomes generic over it. And `install_block_uses` brings a body's `use`s
            // in by its own order: for `use sub::acc; use a::*;`, `use {a::sub,
            // sub::acc};` and three more shapes it finds another binding than the
            // compiler does. b30e3195f does the same in both. A third fix by shape will
            // leave a fourth: judge the captures from the `BindId`s the compiled body
            // resolved (`open_outer_capture` is the only caller of `free_binds`), or
            // have both sides install `use`s through one routine. (x-scoping-05) fixes
            // only two of the five orders. probe:
            // design/review-2026-12-26/repro/rev1227-01-capture-through-mod.sh,
            // rev1227-01-capture-use-order.sh (rev1227-01)
            ExprKind::Module { value, .. } => {
                if let ModuleKind::Dynamic { source, .. } = &**value {
                    self.expr(source)
                }
            }
            _ => e.for_each_child(&mut |c| self.expr(c)),
        })
    }
}

#[cfg(test)]
#[path = "writes_test.rs"]
mod test;
