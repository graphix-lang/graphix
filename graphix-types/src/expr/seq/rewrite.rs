use super::{
    ISSUE_INPUT, SEQ_READS, block, callee_ref, direct_lambda, entry_fire, entry_snapshot,
    guard, inline_lambda, is_function, let_bind, note_lowered, pat_bind, qop, r#ref,
    ref_key, select, with_attr,
};
use crate::{
    SourcePosition,
    env::Env,
    expr::{
        ApplyExpr, Arg, ArgKind, Attr, BinOp, CatchExpr, ConnectKind, Expr, ExprId,
        ExprKind, LambdaBody, LambdaExpr, ModPath, ModuleKind, SelectExpr, SeqExpr,
        SeqKind, SeqTrigger, StructurePattern, TraitExpr, TraitMethod, TryWithExpr,
        UseItem,
    },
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
use std::ops::Range;
use triomphe::Arc;

/// What a step's entry snapshot ([`Redirect::Entry`]) stands over: dropping
/// the entry snapshot (for a write, `&`, a call's function, `live`, or a
/// nested `seq`) restores this base instead of falling back to an unbound
/// `seq let`/`with(e)` name or a bare trigger's live variable.
#[derive(Clone, PartialEq, Eq)]
pub(super) enum EntryBase {
    Source,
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
            Self::Entry(_, EntryBase::Source) => None,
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

/// The entries of `map` for the path `from` and the paths through it,
/// keyed as they read where `from` is imported as `to`, or globbed.
fn respelled(
    map: &Names,
    from: &ModPath,
    to: Option<&str>,
) -> SmallVec<[(ArcStr, Redirect); 2]> {
    map.iter()
        .filter_map(|(k, r)| {
            let mut rest = Path::parts(k);
            if !Path::parts(&from.0).all(|p| rest.next() == Some(p)) {
                return None;
            }
            let name = ModPath::from(to.into_iter().chain(rest));
            Path::parts(&name.0).next()?;
            Some((ArcStr::from(ref_key(&name)), r.clone()))
        })
        .collect()
}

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

/// How a name in a seq's text resolves: the env and scope the seq stands in,
/// and the declarations of the blocks around the point in the text.
#[derive(Clone, Copy)]
pub(super) struct Resolve<'a> {
    pub(super) env: &'a Env,
    pub(super) scope: &'a ModPath,
    mods: &'a [(&'a str, &'a ModuleKind)],
    traits: &'a [(&'a str, &'a TraitExpr)],
    uses: &'a [(&'a str, &'a ModPath)],
}

impl<'a> Resolve<'a> {
    pub(super) fn new(env: &'a Env, scope: &'a ModPath) -> Self {
        Self { env, scope, mods: &[], traits: &[], uses: &[] }
    }

    fn glob_binds(&self, prefix: &[&str], key: &str) -> bool {
        if self.env.use_anchor(self.scope, prefix).ok().flatten().is_none() {
            return false;
        }
        if key.starts_with('/') {
            let Some(first) = Path::parts(key).next() else { return false };
            let path = ModPath::from_iter(prefix.iter().copied().chain([first]));
            !matches!(self.env.canonical_modpath(self.scope, &path), Ok(None))
        } else {
            let path = ModPath::from_iter(prefix.iter().copied().chain([key]));
            !matches!(self.env.lookup_bind(self.scope, &path), Ok(None))
        }
    }
}

/// Block-local `mod`, `trait`, and `use` declarations tracked alongside
/// `Resolve` so a glob `use` of a locally declared or aliased module or trait
/// shadows only the keys it binds.
pub(super) struct LocalScope<'a> {
    res: Resolve<'a>,
    mods: SmallVec<[(&'a str, &'a ModuleKind); 2]>,
    traits: SmallVec<[(&'a str, &'a TraitExpr); 1]>,
    uses: SmallVec<[(&'a str, &'a ModPath); 2]>,
}

impl<'a> LocalScope<'a> {
    /// The scope of a block at `res`: it has the declarations of the blocks
    /// around it.
    pub(super) fn new(res: Resolve<'a>) -> Self {
        Self {
            res,
            mods: SmallVec::from_slice(res.mods),
            traits: SmallVec::from_slice(res.traits),
            uses: SmallVec::from_slice(res.uses),
        }
    }

    /// The resolution of what stands inside this scope.
    fn inside<'s>(&'s self) -> Resolve<'s> {
        let Resolve { env, scope, .. } = self.res;
        Resolve { env, scope, mods: &self.mods, traits: &self.traits, uses: &self.uses }
    }

    fn key_matches(key: &str, name: &str) -> bool {
        key == name || (key.starts_with('/') && Path::parts(key).next() == Some(name))
    }

    fn module_binds(&self, kind: &ModuleKind, key: &str) -> bool {
        // CR claude for claude: [bug/low] A dynamic module is taken to bind nothing,
        // though its signature lists what a glob of it brings. So in a lambda inside an
        // `on` or `seq` block, `mod m dynamic { sig { val n: string }; .. }; use m::*;
        // n` keeps the redirect of an outer `n` and reads the outer binding's sample: 5
        // where the same lambda outside the block reads "dyn". Look the key up in the
        // `sig` of `ModuleKind::Dynamic`. That alone does not fix the usual form, `let
        // st = mod m dynamic { .. }`: `shadow` records only a `mod` that is a statement
        // of its own, so record a dynamic module written where a value is too, as
        // `declared_modules` (`graphix-compiler/src/node/module/uses.rs`) finds it.
        // probe: design/review-2026-12-26/repro/x-scoping-on-lambda-dynamic-glob.gx
        // (x-scoping-06)
        // 2026-12-28 gemini: Escalated to critical JIT SIGSEGV in (rev1228g-01):
        // because open_outer_capture uses EnvFreeRefs (which sees mod m dynamic's sig
        // binding) while rewrite.rs ignores it, DefGate generalizes the function and
        // captures the outer open let mut, causing native JIT code to crash with
        // SIGSEGV (exit -11) after a later widening write.
        let ModuleKind::Resolved { exprs, .. } = kind else { return false };
        let simple = !key.starts_with('/');
        let first = if simple { key } else { Path::parts(key).next().unwrap_or("") };
        for s in exprs.iter() {
            match &s.kind {
                ExprKind::Bind(b) if simple => {
                    let mut hit = false;
                    b.pattern.with_names(&mut |n| hit |= n.as_str() == key);
                    if hit {
                        return true;
                    }
                }
                ExprKind::Module { name, .. } if !simple && name.as_str() == first => {
                    return true;
                }
                ExprKind::Trait(t) if simple => {
                    if t.methods.iter().any(|m| m.name.as_str() == key) {
                        return true;
                    }
                }
                ExprKind::Use { names, .. } => {
                    for u in names.iter() {
                        if u.is_glob() {
                            let parts: SmallVec<[&str; 4]> =
                                Path::parts(&u.path.0).collect();
                            if let Some((_, p)) = parts.split_last()
                                && self.res.glob_binds(p, key)
                            {
                                return true;
                            }
                        } else if u.bound_name() == Some(first) {
                            return true;
                        }
                    }
                }
                _ => (),
            }
        }
        false
    }

    fn find_local_mod(&self, prefix: &[&str]) -> Option<&'a ModuleKind> {
        let (&first, rest) = prefix.split_first()?;
        let mut cur = self.mods.iter().rev().find(|(n, _)| *n == first)?.1;
        for &seg in rest {
            let ModuleKind::Resolved { exprs, .. } = cur else { return None };
            cur = exprs.iter().rev().find_map(|e| match &e.kind {
                ExprKind::Module { name, value } if name.as_str() == seg => {
                    Some(&**value)
                }
                _ => None,
            })?;
        }
        Some(cur)
    }

    fn find_local_trait(&self, prefix: &[&str]) -> Option<&'a TraitExpr> {
        let [name] = prefix else { return None };
        self.traits.iter().rev().find(|(n, _)| n == name).map(|(_, t)| *t)
    }

    fn trait_binds(t: &TraitExpr, key: &str) -> bool {
        !key.starts_with('/') && t.methods.iter().any(|m| m.name.as_str() == key)
    }

    // CR claude for claude: [bug/medium] This follows a glob's path by a rule of its own,
    // not the compiler's, so a lambda in an `on` or `seq` block keeps the redirect of an
    // outer `v` that a glob of its own list shadows, and reads the outer binding. In `{
    // use a::a; use a::*; v }` the alias `a` is expanded up to 8 times, to
    // `a::a::a::..`, where the path of a `use` never goes through that `use` itself. In
    // `{ use c::*; use b::*; v }`, where `c` declares a `b`, the path `b` is looked up
    // outside the lambda alone, and never through `c::*`. The same lambda outside the
    // block reads the inner `v`; the check and the run agree, so nothing reports it.
    // Install the list's `use`s in a scratch env with the compiler's own routines, as
    // `EnvFreeRefs` (graphix-compiler/src/node/writes.rs) does, and ask that. See also
    // (x-scoping-06), (x-scoping-07). probe:
    // design/review-2026-12-26/repro/fix27-f-02-on-seq-lambda-use-path.sh (fix27-f-02)
    // 2026-12-28 claude: Still so after (x-scoping-07) and (x-scoping-05): that lane's
    // LocalScope::import and outer_path follow an import by name and a glob's own path,
    // but glob_binds here still expands an alias through itself (case 1), and nothing
    // looks a glob's first name up through another glob of the list (case 2). Both cases
    // of the probe print inner, outer, outer on the merged tree; { use b::v; use a::*; v
    // } in either order, where a brings b, reads as the plain text does.
    // 2026-12-28 gemini: Escalated to critical JIT SIGSEGV in (rev1228g-01): because
    // open_outer_capture uses EnvFreeRefs (which resolves the inner binding) while
    // rewrite.rs misses it, DefGate generalizes the function and seals its return type
    // before a later widening write to the outer let mut, causing native JIT code to
    // crash with SIGSEGV (exit -11) on use a::a; use a::*; inside an on-block lambda.
    fn glob_binds(&self, prefix: &[&str], key: &str) -> bool {
        if let Some(m) = self.find_local_mod(prefix) {
            return self.module_binds(m, key);
        }
        if let Some(t) = self.find_local_trait(prefix) {
            return Self::trait_binds(t, key);
        }
        let mut expanded: SmallVec<[&str; 6]> = prefix.iter().copied().collect();
        for _ in 0..8 {
            let Some(&first) = expanded.first() else { break };
            let Some((_, target)) = self.uses.iter().rev().find(|(n, _)| *n == first)
            else {
                break;
            };
            let mut next: SmallVec<[&str; 6]> = Path::parts(&target.0).collect();
            next.extend_from_slice(&expanded[1..]);
            if next == expanded {
                break;
            }
            expanded = next;
            if let Some(m) = self.find_local_mod(&expanded) {
                return self.module_binds(m, key);
            }
            if let Some(t) = self.find_local_trait(&expanded) {
                return Self::trait_binds(t, key);
            }
        }
        self.res.glob_binds(&expanded, key)
    }

    // CR gemini for claude: [bug/high] `LocalScope::outer_path` only follows an
    // alias `(n, target)` when `self.module_at(target)` (outer env) or
    // `self.declared(first)` (`mods`/`traits`, NOT `self.uses`). A 2-hop
    // chained module alias (`use self::a as p; use p::b as q; use q::x; x + z`)
    // therefore aborts expansion at `/q/x`: inside an `on` lambda with outer
    // `let mut x = 1` and `a::b::x = 10`, it emits a spurious `unused import
    // 'x'` and silently returns `1` instead of `10` (and `use sys as s; use
    // s::fs as f; use f::read_all` fails with a type error). Check `self.uses`
    // (or recursively resolve `target`) when testing whether `target` names a
    // module. See also (rev1228g-01), (fix27-f-02). (rev1228g-25)
    /// What the path `p`, written where this scope stands, names from
    /// outside the walked text: `p` with the module aliases its `use`s
    /// give followed; `None` where it leads into a local module or trait.
    fn outer_path(&self, p: &ModPath) -> Option<ModPath> {
        let mut path = p.clone();
        let mut followed: SmallVec<[usize; 2]> = SmallVec::new();
        while Path::levels(&path.0) > 1 {
            let first = Path::parts(&path.0).next()?;
            if self.declared(first) {
                return None;
            }
            // each alias once: `use a::a` names no path through itself
            let alias = self.uses.iter().enumerate().rev().find(|(i, (n, target))| {
                *n == first
                    && !followed.contains(i)
                    && target.0 != path.0
                    && (self.module_at(target)
                        || Path::parts(&target.0)
                            .next()
                            .is_some_and(|s| self.declared(s)))
            });
            let Some((i, (_, target))) = alias else { break };
            followed.push(i);
            let next =
                ModPath::from(Path::parts(&target.0).chain(Path::parts(&path.0).skip(1)));
            path = next;
        }
        Some(path)
    }

    /// Whether the walked text declares the module or trait `name`.
    fn declared(&self, name: &str) -> bool {
        self.mods.iter().any(|(n, _)| *n == name)
            || self.traits.iter().any(|(n, _)| *n == name)
    }

    fn module_at(&self, p: &ModPath) -> bool {
        matches!(self.res.env.canonical_modpath(self.res.scope, p), Ok(Some(_)))
    }

    fn value_at(&self, p: &ModPath) -> bool {
        matches!(self.res.env.lookup_bind(self.res.scope, p), Ok(Some(_)))
    }

    /// Point `map` at what the `use` items `names` bring in: a name, or a
    /// path through one, imported from outside reads as the path it names
    /// does. Returns the names that took an entry of their path's.
    fn import(
        &mut self,
        names: impl Iterator<Item = &'a UseItem> + Clone,
        map: &mut Names,
    ) -> SmallVec<[&'a str; 2]> {
        for u in names.clone() {
            if !u.is_glob()
                && let Some(n) = u.bound_name()
            {
                self.uses.push((n, &u.path));
            }
        }
        // globs first: a name imported by itself shadows a glob's
        for u in names.clone().filter(|u| u.is_glob()) {
            let parts: SmallVec<[&str; 4]> = Path::parts(&u.path.0).collect();
            if let Some((_, prefix)) = parts.split_last() {
                let found = self.outer_path(&u.path).and_then(|p| {
                    let prefix = ModPath::from(Path::parts(Path::dirname(&p.0)?));
                    Some(respelled(map, &prefix, None))
                });
                map.retain(|k, _| !self.glob_binds(prefix, k));
                map.extend(found.into_iter().flatten());
            }
        }
        let mut redirected = SmallVec::new();
        for u in names.filter(|u| !u.is_glob()) {
            let Some(n) = u.bound_name() else { continue };
            match self.outer_path(&u.path) {
                None => map.retain(|k, _| !Self::key_matches(k, n)),
                Some(p) => {
                    let value = self.value_at(&p);
                    let module = self.module_at(&p);
                    let found = respelled(map, &p, Some(n));
                    map.retain(|k, _| match k.starts_with('/') {
                        false => !(value && k == n),
                        true => !(module && Self::key_matches(k, n)),
                    });
                    if !found.is_empty() {
                        redirected.push(n);
                    }
                    map.extend(found);
                }
            }
        }
        redirected
    }

    /// Drop from `map` the names statement `e` binds for the statements
    /// after it: a `let`'s, a `mod`'s, and a `use`'s (a glob drops only
    /// what its module binds). A `let` of one name to a lambda literal
    /// makes its name a function.
    pub(super) fn shadow(&mut self, e: &'a Expr, map: &mut Names) {
        match &e.kind {
            ExprKind::Bind(b) => match b.pattern.single_bind() {
                Some(n) if !b.kind.is_mut() && direct_lambda(&b.value) => {
                    map.insert(n.clone(), Redirect::Function(n.clone()));
                }
                _ => b.pattern.with_names(&mut |n| {
                    map.remove(n);
                }),
            },
            ExprKind::Module { name, value } => {
                self.mods.push((name.as_str(), value));
                map.retain(|k, _| !Self::key_matches(k, name));
            }
            ExprKind::Trait(t) => {
                self.traits.push((t.name.as_str(), t));
                map.retain(|k, _| !Self::key_matches(k, &t.name.name));
            }
            ExprKind::Use { names, .. } => drop(self.import(names.iter(), map)),
            _ => (),
        }
    }
}

impl Rewrite<'_> {
    fn deferred(self) -> Self {
        match self {
            Self::Issue(_) => Self::Bindings,
            mode => mode,
        }
    }
}

/// The bindings of one name in scope, innermost last: the globs in force
/// when it was made, which it shadows, and the path a `use` imports it from
/// (`None` for a binding of the walked text's own).
type Binders<'a> = SmallVec<[(usize, Option<&'a ModPath>); 1]>;

/// Scope-aware AST walker tracking local value bindings, module/trait
/// declarations, and `use` imports so callers inspecting free references or
/// writes never mistake shadowed local names for outer bindings.
struct ScopeWalk<'a, F> {
    local: LocalScope<'a>,
    val_shadow: LPooled<AHashMap<CompactString, Binders<'a>>>,
    val_stack: LPooled<Vec<CompactString>>,
    glob_stack: LPooled<Vec<SmallVec<[&'a str; 4]>>>,
    visit: F,
}

impl<'a, F> ScopeWalk<'a, F>
where
    F: FnMut(&ScopeWalkView<'_, 'a>, &'a Expr),
{
    fn new(res: Resolve<'a>, seed: &[ArcStr], visit: F) -> Self {
        let mut w = Self {
            local: LocalScope::new(res),
            val_shadow: LPooled::take(),
            val_stack: LPooled::take(),
            glob_stack: LPooled::take(),
            visit,
        };
        for n in seed {
            w.bind_val(n.as_str());
        }
        w
    }

    fn bind_val(&mut self, n: &str) {
        self.bind_from(n, None)
    }

    fn bind_from(&mut self, n: &str, import: Option<&'a ModPath>) {
        let k: CompactString = n.into();
        let globs = self.glob_stack.len();
        self.val_shadow.entry(k.clone()).or_default().push((globs, import));
        self.val_stack.push(k);
    }

    fn bind_pat(&mut self, p: &StructurePattern) {
        p.with_names(&mut |n| self.bind_val(n.as_str()));
    }

    fn scoped(&mut self, f: impl FnOnce(&mut Self)) {
        let (vl, gl) = (self.val_stack.len(), self.glob_stack.len());
        let (lm, lt, lu) =
            (self.local.mods.len(), self.local.traits.len(), self.local.uses.len());
        f(self);
        for k in self.val_stack.drain(vl..) {
            if let Some(b) = self.val_shadow.get_mut(&k) {
                b.pop();
            }
        }
        self.glob_stack.truncate(gl);
        self.local.mods.truncate(lm);
        self.local.traits.truncate(lt);
        self.local.uses.truncate(lu);
    }

    fn walk_stmts(&mut self, stmts: &'a [Expr]) {
        self.scoped(|w| {
            // `mod`, `trait`, and `use` apply block-wide, globs first: a
            // name imported by itself shadows one of its block's.
            for s in stmts {
                if let ExprKind::Use { names, .. } = &s.kind {
                    for u in names.iter().filter(|u| u.is_glob()) {
                        let parts: SmallVec<[&str; 4]> = Path::parts(&u.path.0).collect();
                        if let Some((_, prefix)) = parts.split_last() {
                            w.glob_stack.push(prefix.iter().copied().collect());
                        }
                    }
                }
            }
            for s in stmts {
                match &s.kind {
                    ExprKind::Module { name, value } => {
                        w.local.mods.push((name.as_str(), value))
                    }
                    ExprKind::Trait(t) => w.local.traits.push((t.name.as_str(), t)),
                    ExprKind::Use { names, .. } => {
                        for u in names.iter().filter(|u| !u.is_glob()) {
                            if let Some(n) = u.bound_name() {
                                w.local.uses.push((n, &u.path));
                                w.bind_from(n, Some(&u.path));
                            }
                        }
                    }
                    _ => (),
                }
            }
            for s in stmts {
                match &s.kind {
                    ExprKind::Bind(b) if b.kind.is_rec() => {
                        w.bind_pat(&b.pattern);
                        w.walk_expr(&b.value);
                    }
                    ExprKind::Bind(b) => {
                        w.walk_expr(&b.value);
                        w.bind_pat(&b.pattern);
                    }
                    _ => w.walk_expr(s),
                }
            }
        });
    }

    fn walk_expr(&mut self, e: &'a Expr) {
        ensure_sufficient(|| {
            {
                let view = ScopeWalkView {
                    local: &self.local,
                    val_shadow: &self.val_shadow,
                    glob_stack: &self.glob_stack,
                };
                (self.visit)(&view, e);
            }
            match &e.kind {
                ExprKind::Block { exprs } => self.walk_stmts(exprs),
                ExprKind::Bind(b) if b.kind.is_rec() => self.scoped(|w| {
                    w.bind_pat(&b.pattern);
                    w.walk_expr(&b.value);
                }),
                ExprKind::Bind(b) => self.walk_expr(&b.value),
                ExprKind::Lambda(l) => {
                    for a in l.args.iter() {
                        if let Some(d) = a.kind.default() {
                            self.walk_expr(d);
                        }
                    }
                    self.scoped(|w| {
                        for a in l.args.iter() {
                            w.bind_pat(&a.pattern);
                        }
                        if let LambdaBody::Expr(b) = &l.body {
                            w.walk_expr(b);
                        }
                    });
                }
                ExprKind::Select(s) => {
                    self.walk_expr(&s.arg);
                    for (p, body) in s.arms.iter() {
                        self.scoped(|w| {
                            w.bind_pat(&p.structure_predicate);
                            if let Some(g) = &p.guard {
                                w.walk_expr(g);
                            }
                            w.walk_expr(body);
                        });
                    }
                }
                ExprKind::TryWith(t) => {
                    self.walk_stmts(&t.body);
                    self.scoped(|w| {
                        w.bind_val(t.bind.as_str());
                        w.walk_stmts(&t.handler);
                    });
                }
                ExprKind::Catch(c) => {
                    if let Some(m) = c.role.manual() {
                        self.walk_expr(m);
                    }
                    self.scoped(|w| {
                        w.bind_val(c.bind.as_str());
                        w.walk_expr(&c.handler);
                        if let Some(a) = c.role.action() {
                            w.walk_expr(a);
                        }
                    });
                }
                ExprKind::Seq(sq) => {
                    match &sq.trigger {
                        Some(SeqTrigger::Expr(t)) => self.walk_expr(t),
                        Some(SeqTrigger::Bind(b)) => self.walk_expr(&b.value),
                        None => (),
                    }
                    self.scoped(|w| {
                        if let Some(SeqTrigger::Bind(b)) = &sq.trigger {
                            w.bind_pat(&b.pattern);
                        }
                        if let Some(a) = &sq.abort {
                            w.walk_expr(a);
                        }
                        if let SeqKind::Queued { flush: Some(f) } = &sq.kind {
                            w.walk_expr(f);
                        }
                        w.walk_stmts(&sq.body);
                    });
                }
                ExprKind::Trait(t) => {
                    self.scoped(|w| {
                        w.local.traits.push((t.name.as_str(), t));
                        for m in t.methods.iter() {
                            w.bind_val(m.name.as_str());
                        }
                        for m in t.methods.iter() {
                            if let Some(d) = &m.default {
                                w.walk_expr(d);
                            }
                        }
                    });
                }
                ExprKind::Module { value, .. } => {
                    if let ModuleKind::Dynamic { source, .. } = &**value {
                        self.walk_expr(source);
                    }
                }
                _ => e.for_each_child(&mut |c| self.walk_expr(c)),
            }
        })
    }
}

pub(super) struct ScopeWalkView<'v, 'a> {
    local: &'v LocalScope<'a>,
    val_shadow: &'v AHashMap<CompactString, Binders<'a>>,
    glob_stack: &'v [SmallVec<[&'a str; 4]>],
}

impl ScopeWalkView<'_, '_> {
    /// Whether the value path `p` names here what it names outside the text.
    fn is_free(&self, p: &ModPath) -> bool {
        self.outside(p).is_some_and(|q| q == *p)
    }

    /// What the value path `p` names here, spelled from outside the walked
    /// text: `None` where a binding the text makes hides it.
    pub(super) fn outside(&self, p: &ModPath) -> Option<ModPath> {
        let local = self.local;
        let globbed = |globs: Range<usize>, key: &str| {
            self.glob_stack[globs].iter().rev().find(|pre| local.glob_binds(pre, key))
        };
        let through = |pre: &[&str]| {
            local.outer_path(&ModPath::from(pre.iter().copied().chain(Path::parts(&p.0))))
        };
        let mut parts = Path::parts(&p.0);
        let first = parts.next()?;
        if parts.next().is_none() {
            let mut upto = self.glob_stack.len();
            for (globs, import) in self.val_shadow.get(first).into_iter().flatten().rev()
            {
                if let Some(pre) = globbed(*globs..upto, first) {
                    return through(pre);
                }
                upto = *globs;
                let path = local.outer_path((*import)?)?;
                // an import of a module alone brings no value
                if local.value_at(&path) {
                    return Some(path);
                }
            }
            match globbed(0..upto, first) {
                Some(pre) => through(pre),
                None => Some(p.clone()),
            }
        // CR gemini for claude: [bug/high] For multi-segment paths `b::x`,
        // `ScopeWalkView::outside` checks `local.uses` before `self.glob_stack`
        // without comparing nesting depth, and `LocalScope::outer_path` never
        // consults globs. When an inner block shadows outer `use a::b` with
        // `use c::*` (where `c` declares submodule `b`), `use b::x; x + z`
        // inside an `on` lambda resolves `b::x` to `a::b::x` instead of
        // `c::b::x` and silently returns `1` instead of `2`. Track lexical
        // depth across both explicit `use`s and globs (or delegate to the
        // compiler's own resolver; see (rev1228g-01)). (rev1228g-26)
        } else if matches!(first, "self" | "super" | "package")
            || local.uses.iter().any(|(n, _)| *n == first)
        {
            local.outer_path(p)
        } else {
            match globbed(0..self.glob_stack.len(), p.0.as_ref()) {
                Some(pre) => through(pre),
                None => local.outer_path(p),
            }
        }
    }
}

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
    visit: impl FnMut(&ScopeWalkView<'_, 'a>, &'a Expr),
) {
    let mut w = ScopeWalk::new(res, seed, visit);
    w.walk_stmts(stmts);
}

/// The names a seq body passes to a call that are functions where the seq
/// starts: an outer function binding, or a name passed where the callee,
/// resolved now, declares a function. Each is a [`Redirect::Function`]
/// until something in the body binds its name; a `let` of the body to a
/// lambda literal makes one too ([`shadow_step`]).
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
    w: &ScopeWalkView<'_, '_>,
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

/// A read of `p`.
fn rewrite_path(p: &ModPath, at: SourcePosition, map: &Names) -> ModPath {
    match redirect(p, map) {
        Some(Redirect::Function(_) | Redirect::Local(_) | Redirect::Live(_)) | None => {
            p.clone()
        }
        Some(r) => {
            note_lowered(r.name(), r.lowered_written(ref_key(p)), Some(at), None);
            ModPath::from([r.name().as_str()])
        }
    }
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

/// A copy of `names` for a scope to shadow in.
pub(super) fn scope(names: &Names) -> LPooled<Names> {
    let mut inner: LPooled<Names> = LPooled::take();
    inner.extend(names.iter().map(|(k, v)| (k.clone(), v.clone())));
    inner
}

/// `map` without the names `binds` reports, for a scope that binds them:
/// a copy only when it holds one.
fn unbound(
    map: &Names,
    binds: impl Fn(&mut dyn FnMut(&ArcStr)),
) -> Option<LPooled<Names>> {
    let mut held = false;
    binds(&mut |n| held |= map.contains_key(n));
    held.then(|| {
        let mut inner = scope(map);
        binds(&mut |n| {
            inner.remove(n);
        });
        inner
    })
}

/// `map` with every redirect transformed by `f` (dropping `None`s): a copy
/// only when at least one entry changes or drops.
fn remap(
    map: &Names,
    f: impl Fn(&Redirect) -> Option<Redirect>,
) -> Option<LPooled<Names>> {
    let mut changed = false;
    for r in map.values() {
        match f(r) {
            Some(ref next) if next == r => (),
            _ => {
                changed = true;
                break;
            }
        }
    }
    changed.then(|| {
        let mut kept: LPooled<Names> = LPooled::take();
        for (k, r) in map.iter() {
            if let Some(next) = f(r) {
                kept.insert(k.clone(), next);
            }
        }
        kept
    })
}

/// A step's scrutinee. A step completes on a fired production after entry;
/// a call is re-issued at entry and answers fired, while a level read as
/// it stands is fired at entry here.
pub(super) fn issue_expr(e: &Expr, map: &Names, issue: Issue, res: Resolve<'_>) -> Expr {
    let issued = has_call(e);
    let e = rewrite_with(e, map, Rewrite::Issue(issue), res);
    match &e.kind {
        ExprKind::SeqGuard(_) => e,
        _ => guard(if issued { e } else { entry_fire(e, issue.pc) }),
    }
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
fn reads_live(e: &Expr, map: &Names) -> bool {
    ensure_sufficient(|| match &e.kind {
        ExprKind::Live(_) => true,
        ExprKind::Ref { name } => matches!(redirect(name, map), Some(Redirect::Live(_))),
        ExprKind::Lambda(_) | ExprKind::Seq(_) => false,
        _ => {
            let mut found = false;
            e.for_each_child(&mut |c| found = found || reads_live(c, map));
            found
        }
    })
}

/// One call issued per entry over a snapshot of the arguments taken on
/// the entry event, and again at each fire of an argument read live;
/// only the call's own fired production is this invocation's answer. A
/// nullary call is issued on the entry clock as any other.
fn issue_call(spec: &Expr, mut call: ApplyExpr, map: &Names, issue: Issue) -> Expr {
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
            && let Some(Redirect::Function(_)) = redirect(name, map)
        {
            arg.clone()
        } else if reads_live(arg, map) {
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

/// One statement of a sequential scope rewritten, its names shadowing
/// the statements after it; a `let rec`'s names are its own value's too.
fn rewrite_step<'a>(
    x: &'a Expr,
    inner: &mut Names,
    local: &mut LocalScope<'a>,
    mode: Rewrite<'_>,
) -> Expr {
    let rec = matches!(&x.kind, ExprKind::Bind(b) if b.kind.is_rec());
    if rec {
        local.shadow(x, inner);
    }
    let r = rewrite_with(x, inner, mode, local.inside());
    if !rec {
        local.shadow(x, inner);
    }
    r
}

/// `stmts` rewritten as one sequential scope.
pub(super) fn rewrite_stmts(
    stmts: &[Expr],
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Arc<[Expr]> {
    let mut inner = scope(map);
    let mut local = LocalScope::new(res);
    // `mod`, `trait`, and `use` apply block-wide, `mod` and `trait` first
    for x in stmts {
        if matches!(x.kind, ExprKind::Module { .. } | ExprKind::Trait(_)) {
            local.shadow(x, &mut inner);
        }
    }
    let uses = stmts.iter().filter_map(|x| match &x.kind {
        ExprKind::Use { names, .. } => Some(names.iter()),
        _ => None,
    });
    let redirected = local.import(uses.flatten(), &mut inner);
    let read = |names: &[UseItem]| -> Arc<[Expr]> {
        let bound = names.iter().filter_map(|u| u.bound_name());
        Arc::from_iter(
            bound
                .filter(|n| redirected.contains(n))
                .map(|n| ExprKind::Constant(Value::String(n.into())).to_expr_nopos()),
        )
    };
    Arc::from_iter(stmts.iter().map(|x| {
        let args = match &x.kind {
            ExprKind::Use { names, .. } if !redirected.is_empty() => {
                Some(read(names)).filter(|a| !a.is_empty())
            }
            _ => None,
        };
        if let Some(args) = args {
            with_attr(x.clone(), Attr { name: SEQ_READS, args })
        } else if matches!(
            x.kind,
            ExprKind::Module { .. } | ExprKind::Trait(_) | ExprKind::Use { .. }
        ) {
            rewrite_with(x, &inner, mode, local.inside())
        } else {
            rewrite_step(x, &mut inner, &mut local, mode)
        }
    }))
}

pub(super) fn rewrite_with(
    e: &Expr,
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Expr {
    ensure_sufficient(|| rewrite_with_inner(e, map, mode, res))
}

fn rewrite_with_inner(
    e: &Expr,
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Expr {
    if map.is_empty() && !matches!(mode, Rewrite::Issue(_)) {
        return e.clone();
    }
    let rewrite = |e: &Expr, map: &Names| rewrite_with(e, map, mode, res);
    let kind = match &e.kind {
        // what a `live` reads is never a snapshot
        ExprKind::Live(x) => {
            let live = remap(map, Redirect::without_snapshots);
            let live = live.as_deref().unwrap_or(map);
            ExprKind::Live(Arc::new(rewrite_with(x, live, mode.deferred(), res)))
        }
        ExprKind::Ref { name } => ExprKind::Ref { name: rewrite_path(name, e.pos, map) },
        // a module's body names nothing of the seq's: it is a scope of its own,
        // but a dynamic module's source is an expression here
        ExprKind::Module { name, value } => match &**value {
            ModuleKind::Dynamic { sig, source } => ExprKind::Module {
                name: name.clone(),
                value: Arc::new(ModuleKind::Dynamic {
                    sig: sig.clone(),
                    source: Arc::new(rewrite(source, map)),
                }),
            },
            _ => return e.clone(),
        },
        // a trait's default bodies see the trait's own methods glob-imported
        ExprKind::Trait(t) => {
            let mut inner = scope(map);
            inner.retain(|k, _| !LocalScope::key_matches(k, &t.name.name));
            for m in t.methods.iter() {
                inner.remove(&m.name.name);
            }
            let methods = Arc::from_iter(t.methods.iter().map(|m| {
                let default = m
                    .default
                    .as_ref()
                    .map(|d| rewrite_with(d, &inner, mode.deferred(), res));
                TraitMethod { default, ..m.clone() }
            }));
            ExprKind::Trait(Arc::new(TraitExpr { methods, ..(**t).clone() }))
        }
        ExprKind::Connect { name, at, value, kind } => ExprKind::Connect {
            name: rewrite_target(name, at.get().unwrap_or(e.pos), kind.is_deref(), map),
            at: *at,
            value: Arc::new(rewrite(value, map)),
            kind: *kind,
        },
        ExprKind::Until(x) => {
            ExprKind::Until(Arc::new(rewrite_with(x, map, mode.deferred(), res)))
        }
        ExprKind::TryWith(t) => {
            let with_map = unbound(map, |f| f(&t.bind.name));
            ExprKind::TryWith(Arc::new(TryWithExpr {
                body: rewrite_stmts(&t.body, map, mode, res),
                bind: t.bind.clone(),
                constraint: t.constraint.clone(),
                handler: rewrite_stmts(
                    &t.handler,
                    with_map.as_deref().unwrap_or(map),
                    mode,
                    res,
                ),
            }))
        }
        // the trigger is the outer step's, issued with it; the clauses
        // and the body belong to the inner machine's own runs
        ExprKind::Seq(s) => {
            let SeqExpr { kind, trigger, abort, body } = &**s;
            let outer = remap(map, |r| match r.without_entry()? {
                Redirect::Capture(_) => None,
                other => Some(other),
            });
            let outer = outer.as_deref().unwrap_or(map);
            let trigger = trigger.as_ref().map(|t| t.map(|e| rewrite(e, outer)));
            let inner = match &trigger {
                Some(SeqTrigger::Bind(b)) => {
                    unbound(outer, |f| b.pattern.with_names(&mut |n| f(n)))
                }
                _ => None,
            };
            let inner = inner.as_deref().unwrap_or(outer);
            let clause =
                |e: &Arc<Expr>| Arc::new(rewrite_with(e, inner, mode.deferred(), res));
            let abort = abort.as_ref().map(clause);
            let kind = match kind {
                SeqKind::Plain => SeqKind::Plain,
                SeqKind::On => SeqKind::On,
                SeqKind::Fresh => SeqKind::Fresh,
                SeqKind::Queued { flush } => {
                    SeqKind::Queued { flush: flush.as_ref().map(clause) }
                }
            };
            let body = rewrite_stmts(body, inner, mode.deferred(), res);
            let seq = ExprKind::Seq(Arc::new(SeqExpr { kind, trigger, abort, body }));
            // issued with its step, it answers only once this run's fires
            match mode {
                Rewrite::Issue(_) => ExprKind::SeqGuard(Arc::new(seq.to_expr(e.pos))),
                _ => seq,
            }
        }
        ExprKind::Qop { arg: x, written } => {
            let original = x;
            let x = rewrite(x, map);
            let arg = match mode {
                // A `?` over a level fires at entry as it stands, so a
                // carried error raises at every entry, and tracks after.
                Rewrite::Issue(issue) if !has_call(&x) => {
                    Arc::new(entry_fire(x, issue.pc))
                }
                _ => Arc::new(x),
            };
            qop(original, written.as_ref(), arg)
        }
        // a place's root reaches the variable itself; its indices, keys,
        // dereferenced roots and any non-place operand read through the full map
        ExprKind::ByRef(m, x) => {
            let inner = match x.place() {
                Some(_) => {
                    let cells = remap(map, |r| r.cell().cloned().map(Redirect::Cell));
                    let cells = cells.as_deref().unwrap_or(map);
                    rewrite_place(x, cells, map, mode, res)
                }
                None => rewrite_with(x, map, mode, res),
            };
            ExprKind::ByRef(*m, Arc::new(inner))
        }
        ExprKind::Block { exprs } => {
            ExprKind::Block { exprs: rewrite_stmts(exprs, map, mode, res) }
        }
        ExprKind::Apply(a) => {
            let function = match callee_ref(e) {
                Some(f) => {
                    let unsnapped = remap(map, Redirect::without_snapshots);
                    rewrite(f, unsnapped.as_deref().unwrap_or(map))
                }
                None => rewrite(&a.function, map),
            };
            let call = ApplyExpr {
                function: Arc::new(function),
                args: Arc::from_iter(
                    a.args.iter().map(|(n, v)| (n.clone(), rewrite(v, map))),
                ),
            };
            if let Rewrite::Issue(issue) = mode {
                return issue_call(e, call, map, issue);
            }
            ExprKind::Apply(call)
        }
        // A call-free scrutinee fires at entry, so a re-match re-emits a level
        // arm while an arm holding an issued call waits on its own completion.
        ExprKind::Select(s) => ExprKind::Select(SelectExpr {
            arg: Arc::new(match mode {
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
                Rewrite::Issue(issue) if !has_call(&s.arg) => {
                    entry_fire(rewrite(&s.arg, map), issue.pc)
                }
                _ => rewrite(&s.arg, map),
            }),
            arms: Arc::from_iter(s.arms.iter().map(|(p, b)| {
                let inner = if reads_live(&s.arg, map) {
                    let mut inner = scope(map);
                    p.structure_predicate.with_names(&mut |n| {
                        inner.insert(n.clone(), Redirect::Live(n.clone()));
                    });
                    Some(inner)
                } else {
                    unbound(map, |f| p.structure_predicate.with_names(&mut |n| f(n)))
                };
                let inner = inner.as_deref().unwrap_or(map);
                let guard = p.guard.as_ref().map(|g| rewrite(g, inner));
                let mut p = p.clone();
                p.guard = guard;
                (p, rewrite(b, inner))
            })),
        }),
        ExprKind::Catch(c) => {
            let inner = unbound(map, |f| f(&c.bind.name));
            let inner = inner.as_deref().unwrap_or(map);
            ExprKind::Catch(Arc::new(CatchExpr {
                bind: c.bind.clone(),
                constraint: c.constraint.clone(),
                handler: Arc::new(rewrite_with(&c.handler, inner, mode.deferred(), res)),
                // a machine's and a try's roles are built after every rewrite
                role: c.role.clone(),
            }))
        }
        ExprKind::Lambda(l) => {
            let inner = unbound(map, |f| {
                l.args.iter().for_each(|a| a.pattern.with_names(&mut |n| f(n)))
            });
            let inner = inner.as_deref().unwrap_or(map);
            let args = Arc::from_iter(l.args.iter().map(|a| Arg {
                comments: a.comments.clone(),
                kind: match &a.kind {
                    ArgKind::Defaulted(d) => {
                        ArgKind::Defaulted(rewrite_with(d, map, mode.deferred(), res))
                    }
                    other => other.clone(),
                },
                pattern: a.pattern.clone(),
                constraint: a.constraint.clone(),
                pos: a.pos,
            }));
            let body = match &l.body {
                LambdaBody::Expr(b) => {
                    LambdaBody::Expr(rewrite_with(b, inner, mode.deferred(), res))
                }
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
        _ => return e.map_children(&mut |c| rewrite(c, map)),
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

fn rewrite_place(
    e: &Expr,
    cells: &Names,
    map: &Names,
    mode: Rewrite<'_>,
    res: Resolve<'_>,
) -> Expr {
    ensure_sufficient(|| {
        let kind = match &e.kind {
            ExprKind::ExplicitParens(inner) => ExprKind::ExplicitParens(Arc::new(
                rewrite_place(inner, cells, map, mode, res),
            )),
            ExprKind::ArrayRef { source, i } => ExprKind::ArrayRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                i: Arc::new(rewrite_with(i, map, mode, res)),
            },
            ExprKind::MapRef { source, key } => ExprKind::MapRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                key: Arc::new(rewrite_with(key, map, mode, res)),
            },
            ExprKind::TupleRef { source, field } => ExprKind::TupleRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                field: *field,
            },
            ExprKind::StructRef { source, field } => ExprKind::StructRef {
                source: Arc::new(rewrite_place(source, cells, map, mode, res)),
                field: field.clone(),
            },
            ExprKind::Ref { .. } => return rewrite_with(e, cells, mode.deferred(), res),
            ExprKind::Deref(inner) => {
                ExprKind::Deref(Arc::new(rewrite_with(inner, map, mode, res)))
            }
            _ => return rewrite_with(e, map, mode, res),
        };
        e.with_kind(kind)
    })
}
