//! Free variable and connect reference walk over a lambda's defaults and body.

use crate::{
    BindId,
    env::{Env, Glob, LookupHit, UseAnchor},
    expr::{self, Expr, ExprKind, ModPath, ModuleKind, SigKind, UseItem},
    node::module::declared_modules,
};
use ahash::AHashSet;
use arcstr::ArcStr;
use compact_str::CompactString;
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;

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

#[derive(Default)]
struct FrameUses {
    imports: SmallVec<[(CompactString, LocalImport); 4]>,
    globs: SmallVec<[LocalGlob; 2]>,
}

struct Frame {
    binds_start: usize,
    mods_start: usize,
    uses: Option<FrameUses>,
}

struct FreeRefs<'a> {
    env: &'a Env,
    scope: &'a ModPath,
    frames: SmallVec<[Frame; 4]>,
    /// Flat pooled storage of local binding names sliced by each frame's `binds_start`.
    binds_buf: LPooled<Vec<CompactString>>,
    /// Flat pooled storage of local module/trait names sliced by each frame's `mods_start`.
    mods_buf: LPooled<Vec<CompactString>>,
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
            binds_buf: LPooled::take(),
            mods_buf: LPooled::take(),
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
            binds_start: self.binds_buf.len(),
            mods_start: self.mods_buf.len(),
            uses: None,
        });
    }

    fn pop_frame(&mut self) {
        if let Some(frame) = self.frames.pop() {
            self.binds_buf.truncate(frame.binds_start);
            self.mods_buf.truncate(frame.mods_start);
        }
    }

    fn frame_binds(&self, idx: usize) -> &[CompactString] {
        let start = self.frames[idx].binds_start;
        let end =
            self.frames.get(idx + 1).map_or(self.binds_buf.len(), |f| f.binds_start);
        &self.binds_buf[start..end]
    }

    fn frame_mods(&self, idx: usize) -> &[CompactString] {
        let start = self.frames[idx].mods_start;
        let end = self.frames.get(idx + 1).map_or(self.mods_buf.len(), |f| f.mods_start);
        &self.mods_buf[start..end]
    }

    fn nearer(&mut self, n: CompactString) {
        self.binds_buf.push(n);
    }

    fn bound(&mut self, p: &expr::StructurePattern) {
        p.with_names(&mut |n| self.nearer(n.as_str().into()));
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
        let mut base: Option<ModPath> = None;
        let mut shadowed = false;
        for idx in (0..self.frames.len()).rev() {
            if self.frame_mods(idx).iter().any(|m| m.as_str() == first) {
                return ModHit::Local;
            }
            if let Some(uses) = &self.frames[idx].uses {
                if let Some((_, imp)) =
                    uses.imports.iter().find(|(k, _)| k.as_str() == first)
                {
                    match imp {
                        LocalImport::LocalModule => return ModHit::Local,
                        LocalImport::LocalValue => (),
                        LocalImport::External { scope, name, keyword_anchored } => {
                            match self.env.resolve_import_module(
                                self.scope,
                                scope,
                                name,
                                *keyword_anchored,
                            ) {
                                Ok(LookupHit::Found(m)) => {
                                    base = Some(m);
                                    break;
                                }
                                Ok(LookupHit::Shadowed) | Err(_) => {
                                    shadowed = true;
                                    break;
                                }
                                Ok(LookupHit::Miss) => (),
                            }
                        }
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
            self.frames
                .last_mut()
                .expect("active frame")
                .uses
                .get_or_insert_with(FrameUses::default)
                .globs
                .push(glob);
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
        let uses = self
            .frames
            .last_mut()
            .expect("active frame")
            .uses
            .get_or_insert_with(FrameUses::default);
        if !uses.imports.iter().any(|(k, _)| *k == key) {
            uses.imports.push((key, entry));
        }
        true
    }

    fn collect_local_mods<'e>(
        e: &'e Expr,
        out: &mut SmallVec<[(&'e str, &'e ModuleKind); 2]>,
    ) {
        match &e.kind {
            ExprKind::Block { .. }
            | ExprKind::Lambda(_)
            | ExprKind::Trait(_)
            | ExprKind::Impl(_) => (),
            ExprKind::Select(s) => Self::collect_local_mods(&s.arg, out),
            ExprKind::Catch(c) => {
                if let expr::CatchRole::Machine { manual: Some(m), .. } = &c.role {
                    Self::collect_local_mods(m, out);
                }
            }
            ExprKind::Seq(s) => {
                if matches!(s.kind, expr::SeqKind::Fresh)
                    && let Some(t) = &s.trigger
                {
                    Self::collect_local_mods(t.expr(), out);
                }
            }
            ExprKind::SeqMachine(m) => Self::collect_local_mods(&m.pc, out),
            ExprKind::SeqCapture(c) => {
                Self::collect_local_mods(&c.snapshot, out);
                Self::collect_local_mods(&c.live, out);
            }
            ExprKind::Module { name, value } => {
                out.push((name.as_str(), value));
                if let ModuleKind::Dynamic { source, .. } = &**value {
                    Self::collect_local_mods(source, out);
                }
            }
            _ => crate::stack::ensure_sufficient(|| {
                e.for_each_child(&mut |c| Self::collect_local_mods(c, out))
            }),
        }
    }

    fn install_block_uses(&mut self, exprs: &[Expr]) {
        let mut local_mods: SmallVec<[(&str, &ModuleKind); 2]> = SmallVec::new();
        let mut pending: SmallVec<[&UseItem; 8]> = SmallVec::new();
        for e in exprs {
            declared_modules(e, &mut |name| {
                self.mods_buf.push(name.name.as_str().into());
            });
            Self::collect_local_mods(e, &mut local_mods);
            match &e.kind {
                ExprKind::Trait(t) => {
                    self.mods_buf.push(t.name.as_str().into());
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
                w.nearer(name.into());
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
        let parts: SmallVec<[&str; 4]> = Path::parts(&**name).collect();
        let Some((&base, prefix)) = parts.split_last() else { return };
        if prefix.is_empty() {
            if base == "self" {
                for idx in (0..self.frames.len()).rev() {
                    if self.frame_binds(idx).iter().any(|b| b.as_str() == base) {
                        return;
                    }
                }
                if let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) {
                    self.record(bind.id);
                }
                return;
            }
            for idx in (0..self.frames.len()).rev() {
                if self.frame_binds(idx).iter().any(|b| b.as_str() == base) {
                    return;
                }
                if let Some(uses) = &self.frames[idx].uses {
                    if let Some((_, imp)) =
                        uses.imports.iter().find(|(k, _)| k.as_str() == base)
                    {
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
            }
            if let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) {
                self.record(bind.id);
            }
            return;
        }
        if matches!(prefix[0], "self" | "super" | "package") || prefix[0].starts_with('#')
        {
            if let Ok(Some((_, bind))) = self.env.lookup_bind(self.scope, name) {
                self.record(bind.id);
            }
            return;
        }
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
                    w.nearer(c.bind.name.as_str().into());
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
                                self.nearer(n.clone());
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
                                    let n: CompactString = n.as_str().into();
                                    self.nearer(n.clone());
                                    m_bounds[cur_scope].push(n);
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
