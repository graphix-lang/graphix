use super::{
    Bind, BlockHit, ChangesLater, Env, Glob, ImportEntry, WaitingGlob, WaitingUse,
    chain_levels, crosses_body, is_block_scope, lexical::written_level, same_origin,
    scope_is_under, scope_kind,
};
use crate::{
    BindId,
    expr::ModPath,
    is_lowered, mod_root,
    typ::{CellState, Peeked, ResolvedRef, TraitId, TypeRef},
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::sync::atomic::Ordering;
use triomphe::Arc;

/// Which namespace a resolution serves. Path interiors are always
/// modules; the terminal name's kind decides which preludes apply.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameNs {
    Value,
    Type,
    Module,
}

/// What a name in type position names.
pub enum TypeName {
    Def(std::sync::Arc<ResolvedRef>),
    Trait(TraitId),
}

/// Outcome of consulting one lexical level or chain for a name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LookupHit<T> {
    Found(T),
    /// Not found here; search may continue to globs, outer levels and preludes.
    Miss,
    /// Explicitly imported here, but target exists in no namespace: stop
    /// instead of falling through to globs, outer levels or preludes.
    Shadowed,
}

impl<T> LookupHit<T> {
    fn into_option(self) -> Option<T> {
        match self {
            Self::Found(t) => Some(t),
            Self::Miss | Self::Shadowed => None,
        }
    }
}

/// Why a type name its scope declares has no definition where it is
/// looked up.
enum Unseen {
    /// Its definition is gone.
    Dead,
    /// Its block or module declares it in a statement not compiled yet.
    Later,
}

/// What the prefix of a `use` path names. A bare keyword anchor
/// (`self`, `super::super`, `package`) resolves along the lexical chain
/// of the scope it is written in, and a `super` anchor may be a block
/// level; everything else is a canonical module.
pub enum UseAnchor<'a> {
    Chain(&'a str),
    Module(ModPath),
}

impl UseAnchor<'_> {
    /// The anchor as a scope path.
    pub fn path(&self) -> ModPath {
        match self {
            Self::Chain(a) => ModPath(Path::from(ArcStr::from(*a))),
            Self::Module(m) => m.clone(),
        }
    }
}

const MAX_IMPORT_DEPTH: usize = 32;

/// One step of completion's search ([`Env::completion_levels`]).
enum Visit<'a> {
    Level(&'a str),
    Import(&'a CompactString, &'a ImportEntry),
}

impl Env {
    /// The current package root of `scope`: `/pkg` when the first
    /// path component names a registered package, else `/` (the program
    /// is the package).
    pub fn package_root<'a>(&self, scope: &'a str) -> &'a str {
        match Path::parts(scope).next() {
            Some(first) if self.package_roots.contains(first) => {
                &scope[..1 + first.len()]
            }
            _ => "/",
        }
    }

    /// The scope a path's leading keywords name from `scope`: `self`,
    /// `package` or a run of `super`; `None` unless `lead` is exactly one.
    pub fn path_anchor<'a>(
        &self,
        scope: &'a str,
        lead: &[&str],
    ) -> Result<Option<&'a str>> {
        Ok(match lead {
            ["self"] => Some(mod_root(scope)),
            ["package"] => Some(self.package_root(scope)),
            [_, ..] if lead.iter().all(|s| *s == "super") => {
                Some(self.super_anchor(scope, lead.len())?)
            }
            _ => None,
        })
    }

    /// The scope `k` levels of `super` above the module enclosing
    /// `scope`: one `super` is the scope surrounding the module's
    /// declaration (possibly a block level). Errors on a step above
    /// the package root.
    pub fn super_anchor<'a>(&self, scope: &'a str, k: usize) -> Result<&'a str> {
        let mut anchor = scope;
        for _ in 0..k {
            let m = mod_root(anchor);
            let at_root = m == "/"
                || (Path::dirname(m).is_none()
                    && Path::basename(m)
                        .map(|b| self.package_roots.contains(b))
                        .unwrap_or(false));
            if at_root {
                bail!("`super` goes above the package root")
            }
            anchor = Path::dirname(m).unwrap_or("/");
        }
        Ok(anchor)
    }

    /// Consult one lexical level for `n`: its own declarations (via
    /// `f`), then, iff `origin` is inside the level's module, its
    /// explicit imports and its globs (two globs providing one name is
    /// an error at use). Where `settle`, a name the level does not hold
    /// yet is refused while a statement its list has still to compile may
    /// bring it there ([`Self::unsettled`]): it is never read from a
    /// glob such a statement may shadow, or from outside the level.
    fn lookup_at<T>(
        &self,
        origin: &str,
        level: &str,
        n: &str,
        ns: NameNs,
        depth: usize,
        settle: bool,
        f: &mut impl FnMut(&str, &str, bool) -> Option<T>,
    ) -> Result<LookupHit<T>> {
        let inside = scope_is_under(origin, mod_root(level));
        self.lookup_in(origin, level, inside, n, ns, depth, settle, true, f)
    }

    fn target_lookup<T>(
        &self,
        origin: &str,
        scope: &str,
        name: &str,
        keyword_anchored: bool,
        ns: NameNs,
        depth: usize,
        settle: bool,
        f: &mut impl FnMut(&str, &str, bool) -> Option<T>,
    ) -> Result<LookupHit<T>> {
        if keyword_anchored {
            self.chain_lookup(origin, scope, name, ns, depth, settle, f)
        } else {
            self.lookup_at(origin, scope, name, ns, depth, settle, f)
        }
    }

    /// Whether `(scope, name, keyword_anchored)` resolves in any namespace
    /// other than `ns`, so a miss in `ns` is a genuine kind-miss rather than
    /// a missing import target.
    fn target_hits_other_ns(
        &self,
        origin: &str,
        scope: &str,
        name: &str,
        keyword_anchored: bool,
        ns: NameNs,
        depth: usize,
    ) -> Result<bool> {
        if ns != NameNs::Value
            && matches!(
                self.target_lookup(
                    origin,
                    scope,
                    name,
                    keyword_anchored,
                    NameNs::Value,
                    depth,
                    false,
                    &mut |lvl, n, _| {
                        self.lexical.binds.get(lvl).and_then(|v| v.get(n)).map(|_| ())
                    },
                )?,
                LookupHit::Found(())
            )
        {
            return Ok(true);
        }
        if ns != NameNs::Type
            && matches!(
                self.target_lookup(
                    origin,
                    scope,
                    name,
                    keyword_anchored,
                    NameNs::Type,
                    depth,
                    false,
                    &mut |lvl, n, _| {
                        self.type_name_at(lvl, n)
                            .filter(|r| !matches!(r, Err(Unseen::Dead)))
                            .map(|_| ())
                    },
                )?,
                LookupHit::Found(())
            )
        {
            return Ok(true);
        }
        if ns != NameNs::Module
            && matches!(
                self.target_lookup(
                    origin,
                    scope,
                    name,
                    keyword_anchored,
                    NameNs::Module,
                    depth,
                    false,
                    &mut |lvl, n, pkg_ok| {
                        (pkg_ok || !self.is_package_at(lvl, n))
                            .then(|| self.module_at(lvl, n))
                            .flatten()
                            .map(|_| ())
                    },
                )?,
                LookupHit::Found(())
            )
        {
            return Ok(true);
        }
        Ok(false)
    }

    /// [`Self::lookup_at`], with whether `origin` is inside the level's
    /// module already known: one chain's levels share their module.
    fn lookup_in<T>(
        &self,
        origin: &str,
        level: &str,
        inside: bool,
        n: &str,
        ns: NameNs,
        depth: usize,
        settle: bool,
        pkg_ok: bool,
        f: &mut impl FnMut(&str, &str, bool) -> Option<T>,
    ) -> Result<LookupHit<T>> {
        if let Some(t) = f(level, n, pkg_ok) {
            return Ok(LookupHit::Found(t));
        }
        if !inside {
            return Ok(LookupHit::Miss);
        }
        let kind = || scope_kind(level);
        let open_at = (settle
            && (!self.unsettled.is_empty() || !self.lexical.open.is_empty()))
        .then(|| self.unsettled.get(level).or_else(|| self.lexical.open.get(level)))
        .flatten();
        if let Some((l, from)) = open_at {
            if ns != NameNs::Value
                && l.traits.iter().any(|(si, k)| *si >= *from && k.as_str() == n)
            {
                return Err(anyhow!(ChangesLater(format_compact!(
                    "{n} names the trait a later statement of this {kind} declares: \
                     declare it before its first use",
                    kind = kind()
                ))));
            }
            for wu in l.waiting_uses.iter() {
                if wu.bound.as_str() == n
                    && (!wu.values_only || ns == NameNs::Value)
                    && wu.lead_trait_stmt.is_none_or(|si| si >= *from)
                {
                    return Err(anyhow!(ChangesLater(format_compact!(
                        "{n} names what a `use` of this {kind} (`use {}`) imports \
                         from a declaration later in this {kind}: declare it before \
                         the name's first use",
                        wu.path,
                        kind = kind()
                    ))));
                }
            }
        }
        let kept = self
            .lexical
            .load
            .own
            .as_ref()
            .and_then(|b| b.names_at(level))
            .or_else(|| self.displaced_at(level));
        let mut later_module = None;
        if let Some(sn) = kept.as_ref().or_else(|| self.names.get(level)) {
            debug_assert!(
                sn.held_by(self.lexical.input.as_ref()) || !crosses_body(level),
                "{n} is looked up from {origin} through the import table at \
                 {level} by a view made in another input"
            );
            if depth > MAX_IMPORT_DEPTH {
                bail!("import chain too deep resolving `{n}` (import cycle?)")
            }
            if let Some(e) = sn.imports.get(n) {
                let hit = self.target_lookup(
                    origin,
                    &e.scope,
                    &e.name,
                    e.keyword_anchored,
                    ns,
                    depth + 1,
                    settle,
                    f,
                )?;
                if let LookupHit::Found(t) = hit {
                    e.used.store(true, Ordering::Relaxed);
                    return Ok(LookupHit::Found(t));
                }
                if settle && let Some(m) = self.unsettled_module(&e.scope) {
                    return Err(anyhow!(ChangesLater(format_compact!(
                        "{n} names what a `use` of this {kind} imports from module \
                         {}, which a later statement declares: declare the module \
                         before the name's first use",
                        written_level(m),
                        kind = kind()
                    ))));
                }
                if !self.target_hits_other_ns(
                    origin,
                    &e.scope,
                    &e.name,
                    e.keyword_anchored,
                    ns,
                    depth + 1,
                )? {
                    return Ok(LookupHit::Shadowed);
                }
                // A kind-miss on an import falls through to globs
                // (`use gui::text::{self, *}`).
            }
            let mut found: Option<(&str, T)> = None;
            for g in sn.globs.iter() {
                if settle
                    && let Glob::Module(m) = g
                    && let Some(m) = self.unsettled_module(m)
                {
                    later_module = Some(m);
                    continue;
                }
                if let Some((at, t)) = g.find(n, &mut |lvl, name| f(lvl, name, false)) {
                    match &found {
                        None => found = Some((at, t)),
                        Some((first, _)) if *first == at => (),
                        Some((first, _)) => bail!(
                            "`{n}` is ambiguous: both {} and {} provide it; \
                             import one explicitly",
                            written_level(first),
                            written_level(at)
                        ),
                    }
                }
            }
            // CR claude for claude: [bug/low] This returns one glob's hit before the
            // refusals below for a glob whose module or trait is still to be declared
            // (`later_module`, `waiting_globs`), so a name both provide is read as the
            // first one's, where the rule is an error at the first use. `mod a; use
            // a::*; use m::*; let r = x; mod m;` prints a's `x`, and the same program
            // with `mod m` moved up is refused as ambiguous; a cast above `mod m` reads
            // a's `T` where an annotation in the same list is refused as ambiguous.
            // Refusing with `ChangesLater` before returning a hit, as is done when
            // there is none, closes it at a price: a name only `a` has, read above `mod
            // m`, checks today and would be refused too, as a name no glob there has
            // (core's `count` included) already is. probe:
            // design/review-2026-12-26/repro/t-env-a-glob-before-later-mod.sh
            // (t-env-a-07)
            if let Some((_, t)) = found {
                return Ok(LookupHit::Found(t));
            }
        }
        if let Some(m) = later_module {
            return Err(anyhow!(ChangesLater(format_compact!(
                "{n} may name what a glob `use` of this {kind} imports from module \
                 {}, which a later statement declares: declare the module before \
                 the name's first use",
                written_level(m),
                kind = kind()
            ))));
        }
        if let Some((l, from)) = open_at {
            for wg in l.waiting_globs.iter() {
                if (!wg.values_only || ns == NameNs::Value)
                    && wg.lead_trait_stmt.is_none_or(|si| si >= *from)
                {
                    return Err(anyhow!(ChangesLater(format_compact!(
                        "{n} may name what a glob `use` of this {kind} (`use {}`) \
                         imports from a declaration later in this {kind}: declare it \
                         before the name's first use",
                        wg.path,
                        kind = kind()
                    ))));
                }
            }
        }
        Ok(LookupHit::Miss)
    }

    /// Whether the list being compiled at `level` declares a module named
    /// `name`, and registered its path before its statements compiled.
    pub fn list_declares_module(&self, level: &str, name: &str) -> bool {
        self.unsettled
            .get(level)
            .is_some_and(|(l, _)| l.modules.iter().any(|(_, k)| k.as_str() == name))
    }

    /// Consume the pre-declaration of module `name` at `level`, returning
    /// `true` at most once so a second module compiled at the same path
    /// hits the duplicate guard.
    pub fn claim_predeclared_module(&mut self, level: &str, name: &str) -> bool {
        let Some((l, _)) = self.unsettled.get_mut_cow(level) else { return false };
        if !l.modules.iter().any(|(_, k)| k.as_str() == name)
            || l.claimed_modules.iter().any(|k| k.as_str() == name)
        {
            return false;
        }
        Arc::make_mut(l).claimed_modules.push(name.into());
        true
    }

    /// Replace the still-waiting `use` entries recorded for the open list
    /// at `scope` after one or more waiting `use` statements were installed.
    pub fn update_waiting_uses(
        &mut self,
        scope: &ModPath,
        uses: SmallVec<[WaitingUse; 8]>,
        globs: SmallVec<[WaitingGlob; 4]>,
    ) {
        if let Some((l, _)) = self.unsettled.get_mut_cow(scope) {
            let u = Arc::make_mut(l);
            u.waiting_uses = uses;
            u.waiting_globs = globs;
        }
    }

    /// The module at or around `m` that a list being compiled declares
    /// in a statement it has not reached: nothing it holds is known yet.
    fn unsettled_module<'a>(&self, m: &'a str) -> Option<&'a str> {
        if self.unsettled.is_empty() && self.lexical.open.is_empty() {
            return None;
        }
        let mut at = m;
        while at != "/" {
            let parent = Path::dirname(at).unwrap_or("/");
            let name = Path::basename(at)?;
            if let Some((l, from)) =
                self.unsettled.get(parent).or_else(|| self.lexical.open.get(parent))
                && l.modules.iter().any(|(i, k)| i >= from && k.as_str() == name)
            {
                return Some(at);
            }
            at = parent;
        }
        None
    }

    /// [`Self::lookup_at`] over every level from `from` up to its
    /// module root, inclusive.
    fn chain_lookup<T>(
        &self,
        origin: &str,
        from: &str,
        n: &str,
        ns: NameNs,
        depth: usize,
        settle: bool,
        f: &mut impl FnMut(&str, &str, bool) -> Option<T>,
    ) -> Result<LookupHit<T>> {
        let inside = scope_is_under(origin, mod_root(from));
        for level in chain_levels(from) {
            match self.lookup_in(origin, level, inside, n, ns, depth, settle, false, f)? {
                LookupHit::Found(t) => return Ok(LookupHit::Found(t)),
                LookupHit::Shadowed => return Ok(LookupHit::Shadowed),
                LookupHit::Miss => (),
            }
        }
        Ok(LookupHit::Miss)
    }

    /// Whether `n` at `lvl` names a registered package root (from the
    /// package prelude, never a submodule declared at `/`).
    pub(super) fn is_package_at(&self, lvl: &str, n: &str) -> bool {
        lvl == "/" && self.package_roots.contains(n)
    }

    /// The module `lvl/n`, if there is one.
    pub(super) fn module_at(&self, lvl: &str, n: &str) -> Option<ModPath> {
        let mut p: LPooled<String> = LPooled::take();
        p.push_str(lvl);
        if !n.is_empty() {
            if !lvl.ends_with('/') {
                p.push('/');
            }
            p.push_str(n);
        }
        self.lexical.modules.get(p.as_str()).cloned()
    }

    /// Resolve the single segment `seg` as a module from `scope`: the
    /// lexical chain, then the package prelude, then the core prelude.
    fn resolve_module_seg(
        &self,
        scope: &str,
        seg: &str,
        settle: bool,
    ) -> Result<Option<ModPath>> {
        let mut f = |lvl: &str, n: &str, pkg_ok: bool| {
            (pkg_ok || !self.is_package_at(lvl, n))
                .then(|| self.module_at(lvl, n))
                .flatten()
        };
        match self.chain_lookup(scope, scope, seg, NameNs::Module, 0, settle, &mut f)? {
            LookupHit::Found(p) => return Ok(Some(p)),
            LookupHit::Shadowed => return Ok(None),
            LookupHit::Miss => (),
        }
        // A dynamic module's view may keep `/sys/net` without `/sys`: the
        // descent gates, not the root.
        if self.package_roots.contains(seg) {
            return Ok(Some(ModPath(Path::root().append(seg))));
        }
        Ok(self.module_at("/core", seg))
    }

    /// One qualified-path descent step: `seg` as a module within `cur`
    /// (its imports/globs visible iff `origin` is inside it).
    fn descend_step(
        &self,
        origin: &str,
        cur: &str,
        seg: &str,
        settle: bool,
    ) -> Result<Option<ModPath>> {
        Ok(self
            .lookup_at(origin, cur, seg, NameNs::Module, 0, settle, &mut |lvl, n, _| {
                self.module_at(lvl, n)
            })?
            .into_option())
    }

    /// Resolve `name`, written at `scope`: `f` is consulted with
    /// candidate `(module_scope, base_name)` pairs in precedence order
    /// and the first `Some` wins. Errors are structural: an ambiguous
    /// glob name, a `super` past the root, a missing interior module.
    pub fn resolve_visible<T>(
        &self,
        scope: &ModPath,
        name: &ModPath,
        ns: NameNs,
        f: impl FnMut(&str, &str) -> Option<T>,
    ) -> Result<Option<T>> {
        self.resolve_path(scope, name, ns, false, f)
    }

    /// [`Self::resolve_visible`]; where `settle`, a name a statement not
    /// compiled yet may change at a level on the way is refused there
    /// ([`Self::lookup_at`]).
    fn resolve_path<T>(
        &self,
        scope: &ModPath,
        name: &ModPath,
        ns: NameNs,
        settle: bool,
        mut f: impl FnMut(&str, &str) -> Option<T>,
    ) -> Result<Option<T>> {
        let parts: LPooled<Vec<&str>> = Path::parts(&**name).collect();
        let Some((&base, _)) = parts.split_last() else { return Ok(None) };
        let n_super = parts.iter().take_while(|s| **s == "super").count();
        let mut f = |lvl: &str, n: &str, pkg_ok: bool| {
            (ns != NameNs::Module || pkg_ok || !self.is_package_at(lvl, n))
                .then(|| f(lvl, n))
                .flatten()
        };
        if parts.len() == 2 && parts[0] == crate::expr::seq::CORE_ROOT {
            return Ok(f("/core", base, true));
        }
        // A bare `self` in value position is the receiver binding;
        // only `self::x` is the path keyword.
        if parts.len() == 1 && base == "self" && ns == NameNs::Value {
            return Ok(self
                .chain_lookup(scope, scope, base, ns, 0, settle, &mut f)?
                .into_option());
        }
        let lead = match parts[0] {
            "self" | "package" => 1,
            "super" => n_super,
            _ => 0,
        };
        if lead == parts.len() {
            bail!("a path must name something below self/super/package")
        }
        if let Some(kw) =
            parts[lead..].iter().find(|s| matches!(**s, "self" | "super" | "package"))
        {
            bail!("`{kw}` is only legal leading a path")
        }
        let interior = &parts[lead..parts.len() - 1];
        let anchor: &str = match self.path_anchor(scope, &parts[..lead])? {
            Some(anchor) => anchor,
            None if parts.len() == 1 => {
                match self.chain_lookup(scope, scope, base, ns, 0, settle, &mut f)? {
                    LookupHit::Found(t) => return Ok(Some(t)),
                    LookupHit::Shadowed => return Ok(None),
                    LookupHit::Miss => (),
                }
                if ns == NameNs::Module && self.package_roots.contains(base) {
                    if let Some(t) = f("/", base, true) {
                        return Ok(Some(t));
                    }
                }
                return Ok(f("/core", base, false));
            }
            None => match self.resolve_module_seg(scope, parts[0], settle)? {
                Some(m) => {
                    let m = self.descend(scope, m, &interior[1..], settle)?;
                    return Ok(self
                        .lookup_at(scope, &m, base, ns, 0, settle, &mut f)?
                        .into_option());
                }
                None => return Ok(None),
            },
        };
        // `super::x` resolves along the anchor's own chain (a super
        // anchor may be a block level). No preludes for keyword roots.
        if interior.is_empty() {
            return Ok(self
                .chain_lookup(scope, anchor, base, ns, 0, settle, &mut f)?
                .into_option());
        }
        let first = match self
            .chain_lookup(
                scope,
                anchor,
                interior[0],
                NameNs::Module,
                0,
                settle,
                &mut |lvl, n, pkg_ok| {
                    (pkg_ok || !self.is_package_at(lvl, n))
                        .then(|| self.module_at(lvl, n))
                        .flatten()
                },
            )?
            .into_option()
        {
            Some(m) => m,
            None => bail!("no module `{}` in `{anchor}`", interior[0]),
        };
        let m = self.descend(scope, first, &interior[1..], settle)?;
        Ok(self.lookup_at(scope, &m, base, ns, 0, settle, &mut f)?.into_option())
    }

    /// Walk `segs` down from module `cur`, erroring on a missing
    /// step.
    fn descend(
        &self,
        origin: &ModPath,
        cur: ModPath,
        segs: &[&str],
        settle: bool,
    ) -> Result<ModPath> {
        let mut m = cur;
        for seg in segs {
            match self.descend_step(origin, &m, seg, settle)? {
                Some(next) => m = next,
                None => bail!("no module `{seg}` in `{m}`"),
            }
        }
        Ok(m)
    }

    pub fn lookup_bind(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<(&ModPath, &Bind)>> {
        self.resolve_path(scope, name, NameNs::Value, true, |scope, name| {
            self.lexical.binds.get_full(scope).and_then(|(scope, vars)| {
                vars.get(name)
                    .and_then(|bid| self.by_id.get(bid).map(|bind| (scope, &**bind)))
            })
        })
    }

    /// The typedef a name in type position means at `scope`, as
    /// [`Self::resolve_type_name`] reads it; `None` where it names a trait
    /// or nothing.
    pub fn lookup_typedef(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<std::sync::Arc<ResolvedRef>>> {
        Ok(match self.resolve_type_name(scope, name)? {
            Some(TypeName::Def(d)) => Some(d),
            Some(TypeName::Trait(_)) | None => None,
        })
    }

    /// Resolve a trait NAME written at `scope` — declaration, import,
    /// or prelude, like a type name.
    pub fn lookup_trait(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<TraitId>> {
        self.resolve_path(scope, name, NameNs::Type, true, |scope, name| {
            self.lexical.traits.get(scope).and_then(|m| m.get(name)).copied()
        })
    }

    /// The trait a type reference names, if it names one rather than a
    /// typedef (a filled resolution cell never re-resolves).
    pub fn trait_of_ref(&self, tr: &TypeRef) -> Option<TraitId> {
        match tr.peek_target(self) {
            Peeked::Trait(id) => Some(id),
            Peeked::Def(_) | Peeked::Dead(_) | Peeked::Unresolved => None,
        }
    }

    /// [`Self::trait_of_ref`] for a reader that takes a trait for a bound
    /// as it compiles, where a type waits for the check: a name that means
    /// a trait as the scopes stand and that a statement not compiled yet
    /// may change is refused ([`Self::open_list`]).
    pub fn settled_trait_of_ref(&self, tr: &TypeRef) -> Result<Option<TraitId>> {
        match tr.cell_state() {
            CellState::Trait(id) => return Ok(Some(id)),
            CellState::Def(_) | CellState::Dead(_) => return Ok(None),
            CellState::Open => (),
        }
        let e = match self.resolve_type_name(&tr.scope, &tr.name) {
            Ok(Some(TypeName::Trait(id))) => return Ok(Some(id)),
            Ok(_) => return Ok(None),
            Err(e) if e.is::<ChangesLater>() => e,
            Err(_) => return Ok(None),
        };
        let stands =
            self.resolve_path(&tr.scope, &tr.name, NameNs::Type, false, |s, n| {
                self.type_name_at(s, n)
            });
        match stands {
            Ok(Some(Ok(TypeName::Trait(_)))) => Err(e),
            _ => Ok(None),
        }
    }

    /// What a name in type position means at `scope`: the first typedef
    /// or trait of that name along the lookup chain, so a closer one of
    /// either kind shadows a farther one of the other. A name a statement
    /// not compiled yet may change is refused: one its list declares
    /// below, and one a later `use` or a module declared below may bring
    /// to a level on the way ([`Self::open_list`]).
    pub fn resolve_type_name(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<TypeName>> {
        let mut kind = "";
        let hit = self.resolve_path(scope, name, NameNs::Type, true, |s, n| {
            let hit = self.type_name_at(s, n)?;
            kind = scope_kind(s);
            Some(hit)
        })?;
        match hit {
            None => Ok(None),
            Some(Ok(t)) => Ok(Some(t)),
            Some(Err(Unseen::Dead)) => {
                bail!("type `{name}` outlived its definition in `{scope}`")
            }
            Some(Err(Unseen::Later)) => bail!(
                "{name} names the type a later statement of this {kind} declares: \
                 declare it before its first use"
            ),
        }
    }

    /// The typedef or trait `n` names at the one level `s`.
    fn type_name_at(&self, s: &str, n: &str) -> Option<Result<TypeName, Unseen>> {
        if let Some(d) = self.lexical.typedefs.get(s).and_then(|m| m.get(n)) {
            return Some(Ok(TypeName::Def(d.def.clone())));
        }
        if let Some(id) = self.lexical.traits.get(s).and_then(|m| m.get(n)) {
            return Some(Ok(TypeName::Trait(*id)));
        }
        let later = match self.lexical.block_names.get(s) {
            Some(bn) if bn.names.get(n).is_none() => return None,
            Some(_) => Some(Err(Unseen::Later)),
            None => None,
        };
        if !is_block_scope(s) {
            return later;
        }
        match self.block_types.find(s, n) {
            Some(BlockHit::Live(def)) => Some(Ok(TypeName::Def(def))),
            Some(BlockHit::Dead) => Some(Err(Unseen::Dead)),
            None => later,
        }
    }

    /// Where the written name `tr` means a type its block or module
    /// declares below it while the name means something else at that
    /// scope's door (an outer type or trait, an import, a prelude's): what
    /// its reader is told. A name already resolved to a trait or to
    /// another definition means that one: no note.
    pub fn later_block_type_note(&self, tr: &TypeRef) -> Option<CompactString> {
        let (Some(pos), Some(ori)) = (tr.pos, &tr.ori) else { return None };
        if !matches!(tr.cell_state(), CellState::Open | CellState::Def(_)) {
            return None;
        }
        let mut level = CompactString::default();
        let hit = self
            .resolve_visible(&tr.scope, &tr.name, NameNs::Type, |s, n| {
                let hit = self.type_name_at(s, n)?;
                level = CompactString::from(s);
                Some(hit)
            })
            .ok()??;
        let named = tr.def_key();
        let declared = match hit {
            Err(Unseen::Later) if named.is_none() => None,
            Ok(TypeName::Def(d))
                if same_origin(d.ori(), ori)
                    && d.pos() > pos
                    && named.is_none_or(|k| k == d.def_key()) =>
            {
                Some(d.pos())
            }
            Ok(_) | Err(Unseen::Later | Unseen::Dead) => return None,
        };
        let other = self
            .resolve_visible(&tr.scope, &tr.name, NameNs::Type, |s, n| {
                if s == level { None } else { self.type_name_at(s, n)?.ok() }
            })
            .ok()??;
        let (opos, oori) = match &other {
            TypeName::Def(o) => (o.pos(), o.ori().clone()),
            TypeName::Trait(id) => {
                let t = self.trait_def(*id)?;
                (t.pos, t.ori.clone())
            }
        };
        let at = declared.map(|p| format_compact!(", at {p}")).unwrap_or_default();
        let elsewhere = match same_origin(&oori, ori) {
            true => CompactString::default(),
            false => format_compact!(" in {}", oori.source),
        };
        let name = &tr.name;
        let kind = scope_kind(&level);
        Some(format_compact!(
            "`{name}` here names the type this {kind} declares below it{at}, not the \
             `{name}` declared at {opos}{elsewhere}: a name a {kind} declares is its \
             type throughout the {kind}"
        ))
    }

    /// Resolve the segments before a `use` item's last one, written in
    /// `scope`; `None` for no prefix.
    pub fn use_anchor<'a>(
        &self,
        scope: &'a ModPath,
        prefix: &[&str],
    ) -> Result<Option<UseAnchor<'a>>> {
        let n_super = prefix.iter().take_while(|s| **s == "super").count();
        Ok(match prefix.first() {
            None => None,
            Some(&"self") if prefix.len() == 1 => Some(UseAnchor::Chain(mod_root(scope))),
            Some(&"super") if n_super == prefix.len() => {
                Some(UseAnchor::Chain(self.super_anchor(scope, n_super)?))
            }
            Some(&"package") if prefix.len() == 1 => {
                Some(UseAnchor::Chain(self.package_root(scope)))
            }
            Some(_) => {
                let p = ModPath(Path::from_iter(prefix.iter().copied()));
                match self.resolve_module(scope, &p)? {
                    Some(m) => Some(UseAnchor::Module(m)),
                    None => bail!("use: no module `{p}` in scope"),
                }
            }
        })
    }

    pub fn canonical_modpath(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<ModPath>> {
        self.resolve_visible(scope, name, NameNs::Module, |lvl, n| self.module_at(lvl, n))
    }

    /// Resolve module path `name` at `scope`, refusing unsettled declarations.
    pub fn resolve_module(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<ModPath>> {
        self.resolve_path(scope, name, NameNs::Module, true, |lvl, n| {
            self.module_at(lvl, n)
        })
    }

    /// Resolve a binding through an explicit import target `(scope, name,
    /// keyword_anchored)` as seen from `origin`, distinguishing a genuine
    /// kind-miss (`Miss`) from a missing target (`Shadowed`).
    pub fn resolve_import_bind(
        &self,
        origin: &ModPath,
        scope: &ModPath,
        name: &str,
        keyword_anchored: bool,
    ) -> Result<LookupHit<(&ModPath, &Bind)>> {
        let hit = self.target_lookup(
            origin,
            scope,
            name,
            keyword_anchored,
            NameNs::Value,
            1,
            false,
            &mut |lvl, n, _| {
                self.lexical.binds.get_full(lvl).and_then(|(s, vars)| {
                    vars.get(n)
                        .and_then(|bid| self.by_id.get(bid).map(|bind| (s, &**bind)))
                })
            },
        )?;
        match hit {
            LookupHit::Found(b) => Ok(LookupHit::Found(b)),
            LookupHit::Miss | LookupHit::Shadowed => {
                if self.target_hits_other_ns(
                    origin,
                    scope,
                    name,
                    keyword_anchored,
                    NameNs::Value,
                    1,
                )? {
                    Ok(LookupHit::Miss)
                } else {
                    Ok(LookupHit::Shadowed)
                }
            }
        }
    }

    /// Resolve a module through an explicit import target `(scope, name,
    /// keyword_anchored)` as seen from `origin`, distinguishing a genuine
    /// kind-miss (`Miss`) from a missing target (`Shadowed`).
    pub fn resolve_import_module(
        &self,
        origin: &ModPath,
        scope: &ModPath,
        name: &str,
        keyword_anchored: bool,
    ) -> Result<LookupHit<ModPath>> {
        let hit = self.target_lookup(
            origin,
            scope,
            name,
            keyword_anchored,
            NameNs::Module,
            1,
            false,
            &mut |lvl, n, pkg_ok| {
                (pkg_ok || !self.is_package_at(lvl, n))
                    .then(|| self.module_at(lvl, n))
                    .flatten()
            },
        )?;
        match hit {
            LookupHit::Found(m) => Ok(LookupHit::Found(m)),
            LookupHit::Miss | LookupHit::Shadowed => {
                if self.target_hits_other_ns(
                    origin,
                    scope,
                    name,
                    keyword_anchored,
                    NameNs::Module,
                    1,
                )? {
                    Ok(LookupHit::Miss)
                } else {
                    Ok(LookupHit::Shadowed)
                }
            }
        }
    }

    /// Look up binding `name` in glob source `glob`.
    pub fn resolve_glob_bind(
        &self,
        glob: &Glob,
        name: &str,
    ) -> Option<(&ModPath, &Bind)> {
        glob.find(name, &mut |lvl, n| {
            self.lexical.binds.get_full(lvl).and_then(|(s, vars)| {
                vars.get(n).and_then(|bid| self.by_id.get(bid).map(|bind| (s, &**bind)))
            })
        })
        .map(|(_, b)| b)
    }

    /// Look up module `name` in glob source `glob`.
    pub fn resolve_glob_module(&self, glob: &Glob, name: &str) -> Option<ModPath> {
        glob.find(name, &mut |lvl, n| {
            (!self.is_package_at(lvl, n)).then(|| self.module_at(lvl, n)).flatten()
        })
        .map(|(_, m)| m)
    }

    /// Descend `segs` from module `cur` as seen from `origin`, returning
    /// `None` if any step does not exist.
    pub fn descend_module(
        &self,
        origin: &ModPath,
        mut cur: ModPath,
        segs: &[&str],
    ) -> Result<Option<ModPath>> {
        for seg in segs {
            match self.descend_step(origin, &cur, seg, false)? {
                Some(next) => cur = next,
                None => return Ok(None),
            }
        }
        Ok(Some(cur))
    }

    /// Completion's search from `scope` for a partial name: every scope
    /// to scan (each lexical level, its glob sources, then `/core`) and
    /// every explicit import of each level.
    fn completion_levels(&self, scope: &str, mut f: impl FnMut(Visit<'_>)) {
        for lvl in chain_levels(scope) {
            f(Visit::Level(lvl));
            let kept = self
                .lexical
                .load
                .own
                .as_ref()
                .and_then(|b| b.names_at(lvl))
                .or_else(|| self.displaced_at(lvl));
            if let Some(sn) = kept.as_ref().or_else(|| self.names.get(lvl)) {
                for (name, e) in &sn.imports {
                    f(Visit::Import(name, e));
                }
                for g in sn.globs.iter() {
                    match g {
                        Glob::Module(m) => f(Visit::Level(m)),
                        Glob::Chain(from) => {
                            chain_levels(from).for_each(|l| f(Visit::Level(l)))
                        }
                    }
                }
            }
        }
        f(Visit::Level("/core"));
    }

    /// Where an import's target lives, following the chain rule for a
    /// keyword-anchored entry, as `find` sees it.
    fn import_target<T>(e: &ImportEntry, find: impl Fn(&str) -> Option<T>) -> Option<T> {
        if e.keyword_anchored {
            chain_levels(&e.scope).find_map(find)
        } else {
            find(&e.scope)
        }
    }

    /// Binds in scope matching a partial name (IDE/shell completion).
    pub fn lookup_matching(
        &self,
        scope: &ModPath,
        part: &ModPath,
    ) -> Vec<(CompactString, BindId)> {
        let mut res = vec![];
        let scan = |res: &mut Vec<(CompactString, BindId)>, level: &str, part: &str| {
            if let Some(vars) = self.lexical.binds.get(level) {
                let at = res.len();
                res.extend(
                    vars.iter()
                        .filter(|(name, _)| name.starts_with(part) && !is_lowered(name))
                        .map(|(name, bind)| (name.clone(), *bind)),
                );
                res[at..].sort_unstable_by(|(a, _), (b, _)| a.cmp(b));
            }
        };
        match Path::dirname(&**part) {
            None => {
                let part = Path::basename(&**part).unwrap_or("");
                self.completion_levels(scope, |v| match v {
                    Visit::Level(level) => scan(&mut res, level, part),
                    Visit::Import(name, e) if name.starts_with(part) => {
                        let find = |lvl: &str| {
                            self.lexical
                                .binds
                                .get(lvl)
                                .and_then(|v| v.get(&e.name))
                                .copied()
                        };
                        if let Some(id) = Self::import_target(e, find) {
                            res.push((name.clone(), id));
                        }
                    }
                    Visit::Import(..) => (),
                });
            }
            Some(dir) => {
                let part_base = Path::basename(&**part).unwrap_or("");
                let prefix = ModPath(Path::from(ArcStr::from(dir)));
                if let Ok(Some(m)) = self.canonical_modpath(scope, &prefix) {
                    scan(&mut res, &m, part_base);
                }
            }
        }
        res
    }

    /// Modules in scope matching a partial name (IDE/shell completion),
    /// each relative to the level it was found under.
    pub fn lookup_matching_modules(
        &self,
        scope: &ModPath,
        part: &ModPath,
    ) -> Vec<ModPath> {
        let mut res = vec![];
        let scan = |res: &mut Vec<ModPath>, level: &str, part: &str| {
            let p = ModPath(Path::from(ArcStr::from(level)).append(part));
            let mut found: LPooled<Vec<&ModPath>> =
                self.lexical.modules.iter().filter(|m| m.0.starts_with(&*p.0)).collect();
            found.sort_unstable();
            for m in found.drain(..) {
                let rel = m.strip_prefix(level).map(|m| m.trim_start_matches('/'));
                if let Some(rel) = rel.filter(|m| !m.trim().is_empty()) {
                    res.push(ModPath(Path::from(ArcStr::from(rel))));
                }
            }
        };
        match Path::dirname(&**part) {
            None => {
                let part = Path::basename(&**part).unwrap_or("");
                self.completion_levels(scope, |v| match v {
                    Visit::Level(level) => scan(&mut res, level, part),
                    Visit::Import(name, e)
                        if name.starts_with(part)
                            && Self::import_target(e, |lvl| {
                                (!(e.keyword_anchored
                                    && self.is_package_at(lvl, &e.name)))
                                .then(|| self.module_at(lvl, &e.name))
                                .flatten()
                            })
                            .is_some() =>
                    {
                        res.push(ModPath(Path::root().append(name)))
                    }
                    Visit::Import(..) => (),
                });
                for p in self.package_roots.iter() {
                    if p.starts_with(part) {
                        res.push(ModPath(Path::root().append(p.as_str())));
                    }
                }
            }
            Some(dir) => {
                let part_base = Path::basename(&**part).unwrap_or("");
                let prefix = ModPath(Path::from(ArcStr::from(dir)));
                if let Ok(Some(m)) = self.canonical_modpath(scope, &prefix) {
                    scan(&mut res, &m, part_base);
                }
            }
        }
        res
    }
}
