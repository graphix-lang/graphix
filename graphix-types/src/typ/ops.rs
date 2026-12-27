use super::{
    AbstractId, CORE_SCOPE, Copies, DefaultType, ERRCHAIN_NAME, FnArgKind, FnArgType,
    FnType, Lazy, MapType, Mutability, NameMeans, NodeKey, PinnedNodeSet, QUANTIFIED_FN,
    ResolvedRef, RigidRef, SchemeRef, TVar, TraitId, Type, TypeDefId, TypeRef, Unguarded,
};

// CR claude for claude: [structure/medium] A type variable is a cell, a rigid or a
// scheme variable, and five enums say so separately: this one, `OpenVar` in
// `tvar::type_ops`, `OpenVar` inside `open_collision`, `Open` inside `Type::crosses`,
// and `IdVar` in `setops` (a cell or a scheme variable, already with `addr`, `name`,
// `above` and `lower`). Beside them `typed_bounds` is implemented once per form, and a
// dozen walks that read what a variable holds repeat one arm three times (`visit_type`,
// `named_defs`, `named_traits`, `names_held`, `holds_other_cell`, `Type::holds`,
// `ref_over_any`, `uncastable_source`, `app_could_match`,
// `collect_candidate_abstracts`, `collect_abstract_ids`). The walks do not agree on
// what a variable holds: `named_defs` skips lower bounds, `collect_abstract_ids` reads
// a rigid's and a scheme's but not a cell's, and `uncastable_source` reads nothing
// else. One enum of the three forms with `addr`, `name`, `above`, `lower` and
// `typed_bounds` replaces the five and gives each walk a single arm. It has to be able
// to own the variable, as this one does: `open_var` finds one behind a binding or a
// typedef, where there is nothing to borrow. Found by reading; not run. (x-dup-04)
pub(crate) enum OpenVarOwned {
    Cell(TVar),
    Rigid(RigidRef),
    Scheme(SchemeRef),
}
use crate::{
    AddrSet, SourcePosition, TypArc, TypSlice,
    dbgenv::gxdbg_typeref,
    env::Env,
    expr::{ModPath, Origin, Source},
    stack::ensure_sufficient,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_core::path::Path;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{cell::RefCell, iter, ops::ControlFlow, sync};
use triomphe::Arc;

/// A classifiable resolution failure from [`Type::lookup_ref`]: the
/// name, and where it is written.
#[derive(Debug)]
pub struct UnresolvableRef {
    pub name: ModPath,
    pub scope: ModPath,
    pub pos: Option<SourcePosition>,
    pub ori: Option<Arc<Origin>>,
}

impl UnresolvableRef {
    pub fn of(tr: &TypeRef) -> Self {
        Self {
            name: tr.name.clone(),
            scope: tr.scope.clone(),
            pos: tr.pos,
            ori: tr.ori.clone(),
        }
    }

    /// The error a report names: a mistake in the path when there is
    /// one, else this.
    pub fn error(tr: &TypeRef, env: &Env) -> anyhow::Error {
        tr.resolve_error(env).unwrap_or_else(|| anyhow::Error::new(Self::of(tr)))
    }
}

/// `undefined type T[ in m][ at <pos>[ in <source>]]`: the scope only when
/// it is a module a program names (a block's or function's is minted).
impl std::fmt::Display for UnresolvableRef {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "undefined type {}", self.name)?;
        let minted = crate::env::crosses_body(&self.scope.0);
        if !minted && &*self.scope.0 != "/" {
            write!(f, " in {}", self.scope)?;
        }
        if let Some(pos) = self.pos {
            write!(f, " at {pos}")?;
            match self.ori.as_ref().map(|o| &o.source) {
                None | Some(Source::Program | Source::Unspecified) => (),
                Some(source) => write!(f, " in {source}")?,
            }
        }
        Ok(())
    }
}

/// Tarjan SCC memo for [`Type::seed_refs_memo`]: caches exact reach
/// completeness across definitions, composite nodes, and cells in one pass.
pub(crate) struct SeedMemo {
    index: LPooled<AHashMap<NodeKey, u32>>,
    done: LPooled<AHashMap<NodeKey, bool>>,
    stack: LPooled<Vec<(NodeKey, bool)>>,
    pinned: Lazy<Vec<Type>>,
    defs: Lazy<Vec<sync::Arc<ResolvedRef>>>,
    next_index: u32,
}

impl SeedMemo {
    pub(crate) fn new() -> Self {
        Self {
            index: LPooled::take(),
            done: LPooled::take(),
            stack: LPooled::take(),
            pinned: Lazy::new(),
            defs: Lazy::new(),
            next_index: 0,
        }
    }

    pub(crate) fn visit_def(&mut self, r: &ResolvedRef, env: &Env) -> bool {
        self.visit_def_inner(r, env).0
    }

    fn visit_def_inner(&mut self, r: &ResolvedRef, env: &Env) -> (bool, u32) {
        self.visit_key(((r as *const ResolvedRef).addr(), 0), None, |memo| {
            let (mut ok, mut low) = (true, u32::MAX);
            for (_, c) in r.params.iter() {
                if let Some(c) = c {
                    let (co, cl) = memo.visit_type(c, env);
                    ok &= co;
                    low = low.min(cl);
                }
            }
            let (co, cl) = memo.visit_type(&r.typ, env);
            (ok & co, low.min(cl))
        })
    }

    fn visit_key(
        &mut self,
        key: NodeKey,
        pin: Option<&Type>,
        body: impl FnOnce(&mut Self) -> (bool, u32),
    ) -> (bool, u32) {
        if let Some(&ok) = self.done.get(&key) {
            return (ok, u32::MAX);
        }
        if let Some(&idx) = self.index.get(&key) {
            return (true, idx);
        }
        if let Some(t) = pin {
            self.pinned.get_mut().push(t.clone());
        }
        let idx = self.next_index;
        self.next_index += 1;
        self.index.insert(key, idx);
        let base = self.stack.len();
        self.stack.push((key, true));
        let (ok, child_low) = body(self);
        self.stack[base].1 = ok;
        let low = idx.min(child_low);
        if low == idx {
            let scc_ok = self.stack[base..].iter().all(|&(_, o)| o);
            for (k, _) in self.stack.drain(base..) {
                self.done.insert(k, scc_ok);
            }
            (scc_ok, u32::MAX)
        } else {
            (ok, low)
        }
    }

    fn visit_type(&mut self, t: &Type, env: &Env) -> (bool, u32) {
        ensure_sufficient(|| match t {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Param(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => (true, u32::MAX),
            Type::Rigid(r) => self.visit_key((r.slot_addr(), 0), None, |memo| {
                let (mut ok, mut low) = (true, u32::MAX);
                for c in r.bounds().iter().chain(r.lower().iter()) {
                    let (co, cl) = memo.visit_type(c, env);
                    ok &= co;
                    low = low.min(cl);
                }
                (ok, low)
            }),
            Type::Scheme(sr) => self.visit_key((sr.slot_addr(), 0), None, |memo| {
                let (mut ok, mut low) = (true, u32::MAX);
                for c in sr.bounds().iter().chain(sr.lower().iter()) {
                    let (co, cl) = memo.visit_type(c, env);
                    ok &= co;
                    low = low.min(cl);
                }
                (ok, low)
            }),
            Type::TVar(tv) => self.visit_key((tv.cell_addr(), 0), None, |memo| {
                let (mut ok, mut low) = (true, u32::MAX);
                let (binding, cons, lower) = tv.peek(|cell| {
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.all()),
                        cell.lower.clone(),
                    )
                });
                for c in binding.iter().chain(cons.iter()).chain(lower.iter()) {
                    let (co, cl) = memo.visit_type(c, env);
                    ok &= co;
                    low = low.min(cl);
                }
                (ok, low)
            }),
            Type::Ref(tr) => {
                let step = |memo: &mut Self| {
                    let (mut ok, mut low) = match tr.resolve_in(env) {
                        None if tr.resolve_trait_in(env).is_some() => (true, u32::MAX),
                        None => (false, u32::MAX),
                        Some(r) => {
                            memo.defs.get_mut().push(r.clone());
                            memo.visit_def_inner(&r, env)
                        }
                    };
                    for p in tr.params.iter() {
                        let (co, cl) = memo.visit_type(p, env);
                        ok &= co;
                        low = low.min(cl);
                    }
                    (ok, low)
                };
                match t.part_key() {
                    Some(k) => self.visit_key(k, Some(t), step),
                    None => step(self),
                }
            }
            Type::Fn(ft) => {
                let children = |memo: &mut Self| {
                    let (mut ok, mut low) = (true, u32::MAX);
                    ft.for_each_type(&mut |c| {
                        let (co, cl) = memo.visit_type(c, env);
                        ok &= co;
                        low = low.min(cl);
                    });
                    for (_, c) in ft.bounds.iter() {
                        let (co, cl) = memo.visit_type(c, env);
                        ok &= co;
                        low = low.min(cl);
                    }
                    (ok, low)
                };
                match t.part_key() {
                    Some(k) => self.visit_key(k, Some(t), children),
                    None => children(self),
                }
            }
            t => {
                let children = |memo: &mut Self| {
                    let (mut ok, mut low) = (true, u32::MAX);
                    t.for_each_child(&mut |c| {
                        let (co, cl) = memo.visit_type(c, env);
                        ok &= co;
                        low = low.min(cl);
                    });
                    (ok, low)
                };
                match t.part_key() {
                    Some(k) => self.visit_key(k, Some(t), children),
                    None => children(self),
                }
            }
        })
    }
}

impl std::error::Error for UnresolvableRef {}

impl Type {
    /// Read-only walk over this type's immediate structural children.
    /// `TVar` is a leaf: cell contents are per-walk policy. A recursive
    /// walk matches its interesting arms and routes the rest here; see
    /// [`Self::cow_children`] for rebuild walks.
    pub(crate) fn try_for_each_child<B>(
        &self,
        f: &mut impl FnMut(&Type) -> ControlFlow<B>,
    ) -> ControlFlow<B> {
        match self {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::TVar(_)
            | Type::Hole
            | Type::Bound(_) => ControlFlow::Continue(()),
            Type::App(c, a) => {
                f(c)?;
                f(a)
            }
            Type::Ref(tr) => {
                for t in tr.params.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Abstract { id: _, params } => {
                for t in params.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                for t in ts.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Struct(fs) => {
                for (_, t, _) in fs.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Error(t) | Type::Array(t) | Type::List(t) | Type::ByRef(_, t) => f(t),
            Type::Settled(s) => f(&s.typ),
            Type::Map(m) => {
                f(&m.key)?;
                f(&m.value)
            }
            Type::Fn(ft) => ft.try_for_each_type(f),
        }
    }

    /// The definitions this type's filled cells name, and theirs, each
    /// once: through bindings and conjuncts.
    #[doc(hidden)]
    pub fn named_defs(
        &self,
        cells: &mut PinnedNodeSet,
        out: &mut AHashMap<usize, sync::Arc<ResolvedRef>>,
    ) {
        ensure_sufficient(|| match self {
            Type::Rigid(r) => {
                if cells.insert_id(r.slot_addr()) {
                    for c in r.bounds().iter() {
                        c.named_defs(cells, out)
                    }
                }
            }
            Type::Scheme(sr) => {
                if cells.insert_id(sr.slot_addr()) {
                    for c in sr.bounds().iter() {
                        c.named_defs(cells, out)
                    }
                }
            }
            Type::TVar(tv) => {
                if cells.insert_id(tv.cell_addr()) {
                    if let Some(b) = tv.binding() {
                        b.named_defs(cells, out)
                    }
                    for c in tv.cell_above() {
                        c.named_defs(cells, out)
                    }
                }
            }
            t if !cells.visit_part(t) => (),
            Type::Ref(tr) => {
                if let Some(r) = tr.resolved()
                    && !out.contains_key(&(sync::Arc::as_ptr(&r) as usize))
                {
                    out.insert(sync::Arc::as_ptr(&r) as usize, r.clone());
                    r.typ.named_defs(cells, out);
                    for c in r.params.iter().filter_map(|(_, c)| c.as_ref()) {
                        c.named_defs(cells, out)
                    }
                }
                self.for_each_child(&mut |c| c.named_defs(cells, out))
            }
            Type::Fn(ft) => {
                ft.for_each_type(&mut |t| t.named_defs(cells, out));
                for (_, tc) in ft.bounds.iter() {
                    tc.named_defs(cells, out);
                }
            }
            t => t.for_each_child(&mut |c| c.named_defs(cells, out)),
        })
    }

    /// The traits this type names as a bound, each once: a reference
    /// whose cell holds a trait, in a variable's binding or conjuncts or
    /// in a part. A definition's gate fills the cell of every bound its
    /// signature declares, and a call copies a callee's filled cells. A
    /// typedef's body names no trait (a written type refuses one,
    /// [`Self::rewrite_trait_args`]), so only a typedef's arguments are
    /// walked.
    #[doc(hidden)]
    pub fn named_traits(
        &self,
        cells: &mut PinnedNodeSet,
        out: &mut SmallVec<[TraitId; 2]>,
    ) {
        ensure_sufficient(|| match self {
            Type::Rigid(r) => {
                if cells.insert_id(r.slot_addr()) {
                    for c in r.bounds().iter() {
                        c.named_traits(cells, out)
                    }
                }
            }
            Type::Scheme(sr) => {
                if cells.insert_id(sr.slot_addr()) {
                    for c in sr.bounds().iter() {
                        c.named_traits(cells, out)
                    }
                }
            }
            Type::TVar(tv) => {
                if cells.insert_id(tv.cell_addr()) {
                    if let Some(b) = tv.binding() {
                        b.named_traits(cells, out)
                    }
                    for c in tv.cell_above() {
                        c.named_traits(cells, out)
                    }
                }
            }
            t if !cells.visit_part(t) => (),
            Type::Ref(tr) => {
                if let Some(id) = tr.trait_id()
                    && !out.contains(&id)
                {
                    out.push(id)
                }
                self.for_each_child(&mut |c| c.named_traits(cells, out))
            }
            Type::Fn(ft) => ft.for_each_type(&mut |t| t.named_traits(cells, out)),
            t => t.for_each_child(&mut |c| c.named_traits(cells, out)),
        })
    }

    /// Whether a trait method's `self` occurs in this type.
    pub fn mentions_self(&self) -> bool {
        if self.is_tvar_free() {
            return false;
        }
        crate::stack::ensure_sufficient(|| match self {
            Type::TVar(tv) if &*tv.name == "self" => true,
            Type::Scheme(sr) if &**sr.name() == "self" => true,
            Type::Param(name) if &**name == "self" => true,
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| found |= c.mentions_self());
                found
            }
        })
    }

    /// Whether a trait method's `self` occurs in this type where a value
    /// of it is taken in: under a function's parameter an odd number of
    /// times, or as the referent of a writable reference or an abstract
    /// type's parameter, through the typedefs the type names. Where it
    /// only flows out, a union's call returns each member's own.
    pub fn mentions_self_taken_in(&self, env: &Env) -> bool {
        self.self_taken_in(env, false, &mut SmallVec::new())
    }

    fn self_taken_in(
        &self,
        env: &Env,
        taken: bool,
        seen: &mut SmallVec<[(TypeDefId, bool, TypSlice<Type>); 4]>,
    ) -> bool {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => taken && &*tv.name == "self",
            Type::Scheme(sr) => taken && &**sr.name() == "self",
            Type::Param(name) => taken && &**name == "self",
            Type::Fn(ft) => {
                ft.bound_mentions_self()
                    || ft.args.iter().any(|a| a.typ.self_taken_in(env, !taken, seen))
                    || ft
                        .vargs
                        .as_ref()
                        .is_some_and(|t| t.self_taken_in(env, !taken, seen))
                    || ft.rtype.self_taken_in(env, taken, seen)
                    || ft.throws.self_taken_in(env, taken, seen)
            }
            Type::ByRef(Mutability::Mut, t) => t.mentions_self(),
            Type::Abstract { params, .. } => params.iter().any(Type::mentions_self),
            Type::Ref(tr) => match self.lookup_ref_probe(env) {
                Some((key, body)) => {
                    // CR claude for claude: [bug/medium] `seen` compares a typedef's
                    // parameters with `==`, under which any two open variables are
                    // equal, so once `Cb<'b>` has been visited `Cb<self>` counts as
                    // visited and its `self` is never found. A trait whose method
                    // returns `(Cb<'b>, Cb<self>)` (`type Cb<'a> = fn(x: 'a) -> i64`)
                    // then passes `TraitDef::self_beyond_receiver`: the check accepts a
                    // call of it on a `[i64, string]` and the build refuses it. With
                    // the two halves swapped the check refuses it, so the verdict
                    // depends on the order of the parts. Compare the parameters with
                    // `strictly_identical`, as `first_expansion` in trait_dispatch.rs
                    // does (an `Expanded` per value of `taken` would replace this
                    // list), and pin both orders. probe:
                    // design/review-2026-12-26/repro/t-ops-self-taken-in-conflates-vars.gx
                    // (t-ops-01)
                    let visit = (key, taken, tr.params.clone());
                    !seen.contains(&visit) && {
                        seen.push(visit);
                        body.self_taken_in(env, taken, seen)
                    }
                }
                None => tr.params.iter().any(Type::mentions_self),
            },
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| found |= c.self_taken_in(env, taken, seen));
                found
            }
        })
    }

    /// [`Self::try_for_each_child`] without early exit.
    #[doc(hidden)]
    pub fn for_each_child(&self, f: &mut impl FnMut(&Type)) {
        let _ = self.try_for_each_child::<()>(&mut |t| {
            f(t);
            ControlFlow::Continue(())
        });
    }

    /// Whether a value of `v` may be a value of `self` by their outermost
    /// constructors alone: two arrays, lists, maps, errors or function
    /// types; tuples of one arity; structs of one field set; variants of
    /// one tag and arity; two references, unless `self` is writable and `v`
    /// read-only; one abstract type; one typedef by its written name; one
    /// constructor variable applied (`self<'c>`).
    pub fn takes_constructor_of(&self, v: &Type) -> bool {
        match (self, v) {
            (Type::Array(_), Type::Array(_))
            | (Type::List(_), Type::List(_))
            | (Type::Map(_), Type::Map(_))
            | (Type::Error(_), Type::Error(_))
            | (Type::Fn(_), Type::Fn(_)) => true,
            (Type::ByRef(m, _), Type::ByRef(n, _)) => {
                *m == Mutability::Shared || *n == Mutability::Mut
            }
            (Type::Tuple(a), Type::Tuple(b)) => a.len() == b.len(),
            (Type::Struct(a), Type::Struct(b)) => {
                a.len() == b.len() && a.iter().zip(b.iter()).all(|(x, y)| x.0 == y.0)
            }
            (Type::Variant(t, a, _), Type::Variant(u, b, _)) => {
                t == u && a.len() == b.len()
            }
            (Type::Abstract { id: a, .. }, Type::Abstract { id: b, .. }) => a == b,
            (Type::Ref(a), Type::Ref(b)) => a.scope == b.scope && a.name == b.name,
            (Type::App(f, _), Type::App(g, _)) => {
                fn ctor_name(t: &Type) -> Option<&str> {
                    match t {
                        Type::TVar(tv) => Some(tv.name.as_str()),
                        Type::Scheme(sr) => Some(sr.name().as_str()),
                        Type::Param(p) => Some(p.as_str()),
                        _ => None,
                    }
                }
                matches!((ctor_name(f), ctor_name(g)), (Some(a), Some(b)) if a == b)
            }
            _ => false,
        }
    }

    /// Whether one value may be a value of both `self` and `t` by their
    /// outermost constructors ([`Self::takes_constructor_of`] either way).
    pub fn shares_constructor(&self, t: &Type) -> bool {
        self.takes_constructor_of(t) || t.takes_constructor_of(self)
    }

    /// Each own quantifier ([`FnType::each_quantifier`]) of every function
    /// type under this one, itself included, bindings followed.
    pub fn each_quantifier(&self, f: &mut impl FnMut(&ArcStr, &TVar)) {
        self.quantifiers_seen(
            false,
            &mut super::PinnedNodeSet::new(),
            &mut LPooled::take(),
            f,
        )
    }

    /// [`Self::each_quantifier`]; with `open_only`, a cell proved ground
    /// is passed by: its binding holds no quantifier whose cell is open.
    pub(crate) fn quantifiers_seen(
        &self,
        open_only: bool,
        seen: &mut super::PinnedNodeSet,
        conjuncts: &mut AddrSet,
        f: &mut impl FnMut(&ArcStr, &TVar),
    ) {
        ensure_sufficient(|| match self {
            Type::Rigid(_) | Type::Scheme(_) | Type::Param(_) | Type::Local(_) => (),
            Type::TVar(tv) => {
                if seen.insert_id(tv.cell_addr())
                    && !(open_only && tv.ground_now())
                    && let Some(b) = tv.binding()
                {
                    b.quantifiers_seen(open_only, seen, conjuncts, f)
                }
            }
            t if !seen.visit_part(t) => (),
            Type::Fn(ft) => {
                ft.each_quantifier(|name, tv| f(name, tv));
                ft.for_each_part_passing(
                    &mut (seen, conjuncts),
                    |(_, conjuncts), _, addr| conjuncts.insert(addr),
                    &mut |(seen, conjuncts), t, _| {
                        t.quantifiers_seen(open_only, seen, conjuncts, f)
                    },
                )
            }
            t => t.for_each_child(&mut |c| {
                c.quantifiers_seen(open_only, seen, conjuncts, f)
            }),
        })
    }

    /// Each function type this type holds outside any other function type,
    /// bindings followed, and what flows into a cell still open: the
    /// function values a holder of this type may carry.
    pub fn each_held_fn(&self, f: &mut impl FnMut(&FnType)) {
        self.held_fns_seen(&mut PinnedNodeSet::new(), f)
    }

    fn held_fns_seen(&self, seen: &mut PinnedNodeSet, f: &mut impl FnMut(&FnType)) {
        ensure_sufficient(|| match self {
            Type::Rigid(r) => {
                if seen.insert_id(r.slot_addr()) {
                    for t in r.lower().iter() {
                        t.held_fns_seen(seen, f)
                    }
                }
            }
            Type::Scheme(sr) => {
                if seen.insert_id(sr.slot_addr()) {
                    for t in sr.lower().iter() {
                        t.held_fns_seen(seen, f)
                    }
                }
            }
            Type::TVar(tv) => {
                if seen.insert_id(tv.cell_addr()) {
                    match tv.binding() {
                        Some(b) => b.held_fns_seen(seen, f),
                        None => {
                            tv.cell_lower().iter().for_each(|t| t.held_fns_seen(seen, f))
                        }
                    }
                }
            }
            t if !seen.visit_part(t) => (),
            Type::Fn(ft) => f(ft),
            t => t.for_each_child(&mut |c| c.held_fns_seen(seen, f)),
        })
    }

    /// Rebuild this type's immediate structural children through `f`
    /// (`None` from `f` means unchanged); `None` when nothing changed.
    /// Leaves, `TVar` included, return `None`. `Ref` params rebuild
    /// through [`TypeRef::with_params`], sharing the resolution cell.
    #[doc(hidden)]
    pub fn cow_children(
        &self,
        f: &mut impl FnMut(&Type) -> Option<Type>,
    ) -> Option<Type> {
        match self {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::TVar(_)
            | Type::Hole
            | Type::Bound(_) => None,
            Type::App(c, a) => match (f(c), f(a)) {
                (None, None) => None,
                (c2, a2) => Some(Type::app(
                    c2.unwrap_or_else(|| (**c).clone()),
                    a2.unwrap_or_else(|| (**a).clone()),
                )),
            },
            Type::Ref(tr) => Type::cow_slice(&tr.params, |t| f(t))
                .map(|params| Type::Ref(TypArc::new(tr.with_params(params)))),
            Type::Abstract { id, params } => Type::cow_slice(params, |t| f(t))
                .map(|params| Type::Abstract { id: *id, params }),
            Type::Error(t) => f(t).map(|t| Type::Error(TypArc::new(t))),
            Type::Settled(s) => {
                let nt = f(&s.typ);
                let mut na: Option<SmallVec<[Type; 2]>> = None;
                for (i, b) in s.above.iter().enumerate() {
                    if let Some(nb) = f(b) {
                        let v = na.get_or_insert_with(|| SmallVec::from(&s.above[..i]));
                        v.push(nb);
                    } else if let Some(v) = &mut na {
                        v.push(b.clone());
                    }
                }
                if nt.is_none() && na.is_none() {
                    None
                } else {
                    Some(Type::Settled(super::Settled::with_parts(
                        s.id,
                        s.name.clone(),
                        nt.unwrap_or_else(|| s.typ.clone()),
                        na.map(|v| v.into_boxed_slice())
                            .unwrap_or_else(|| s.above.clone()),
                        s.demanded,
                        s.at_input_end,
                    )))
                }
            }
            Type::Array(t) => f(t).map(|t| Type::Array(TypArc::new(t))),
            Type::List(t) => f(t).map(|t| Type::List(TypArc::new(t))),
            Type::ByRef(m, t) => f(t).map(|t| Type::ByRef(*m, TypArc::new(t))),
            Type::Map(m) => match (f(&m.key), f(&m.value)) {
                (None, None) => None,
                (k, v) => Some(Type::map(
                    k.unwrap_or_else(|| m.key.clone()),
                    v.unwrap_or_else(|| m.value.clone()),
                )),
            },
            Type::Tuple(ts) => Type::cow_slice(ts, |t| f(t)).map(Type::Tuple),
            Type::Variant(tag, ts, at) => Type::cow_slice(ts, |t| f(t))
                .map(|ts| Type::Variant(tag.clone(), ts, *at)),
            Type::Set(ts) => Type::cow_slice(ts, |t| f(t)).map(Type::Set),
            Type::Struct(fs) => {
                Type::cow_slice(fs, |(n, t, at)| f(t).map(|t| (n.clone(), t, *at)))
                    .map(Type::Struct)
            }
            Type::Fn(ft) => ft.cow_walk(|t| f(t)).map(|ft| Type::Fn(TypArc::new(ft))),
        }
    }

    pub fn empty_tvar() -> Self {
        Type::TVar(TVar::default())
    }

    pub fn map(key: Type, value: Type) -> Type {
        Type::Map(TypArc::new(MapType { key, value }))
    }

    /// Apply a constructor to an argument: a concrete constructor (a
    /// type with a hole) is filled, a variable stays an application
    /// until it binds.
    pub fn app(ctor: Type, arg: Type) -> Type {
        match &ctor {
            Type::TVar(_) => Type::App(TypArc::new(ctor), TypArc::new(arg)),
            c => c
                .fill_hole(&arg)
                .unwrap_or_else(|| Type::App(TypArc::new(ctor), TypArc::new(arg))),
        }
    }

    /// A bound constructor's application, filled: the constructor
    /// dereferenced through its cell and its hole replaced by `arg`.
    /// `None` while the constructor is an open variable.
    pub fn app_filled(ctor: &Type, arg: &Type) -> Option<Type> {
        ctor.with_deref(|c| match c {
            None | Some(Type::TVar(_)) => None,
            Some(c) => c.fill_hole(arg),
        })
    }

    /// The other side of a constructor application, dereferenced and
    /// [`Self::decompose`]d: a reference by name, a bare alias through
    /// its expansion.
    #[doc(hidden)]
    pub fn app_split(t: &Type, env: &Env) -> Result<Option<(Type, Type)>> {
        const MAX_HOPS: usize = 64;
        let Some(mut cur) = t.deref_cloned() else { return Ok(None) };
        let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
        for _ in 0..MAX_HOPS {
            if let Some(parts) = cur.decompose() {
                return Ok(Some(parts));
            }
            match &cur {
                Type::Ref(tr) if tr.params.is_empty() => {
                    if let Some(r) = tr.resolve_in(env) {
                        let key = r.def_key();
                        if seen.contains(&key) {
                            return Ok(None);
                        }
                        seen.push(key);
                    }
                    let next = cur.lookup_ref(env)?;
                    if next == cur {
                        return Ok(None);
                    }
                    let Some(derefed) = next.deref_cloned() else { return Ok(None) };
                    cur = derefed;
                }
                _ => return Ok(None),
            }
        }
        Ok(None)
    }

    /// How a trait signature spells its receiver: `applied` if `self`
    /// occurs as a constructor (`self<'a>`), `bare` if it occurs as a
    /// type. A trait uses one form throughout.
    pub(crate) fn self_shape(&self, applied: &mut bool, bare: &mut bool) {
        ensure_sufficient(|| match self {
            Type::App(c, a)
                if matches!(&**c, Type::TVar(tv) if &*tv.name == "self")
                    || matches!(&**c, Type::Scheme(sr) if &**sr.name() == "self")
                    || matches!(&**c, Type::Param(n) if &**n == "self") =>
            {
                *applied = true;
                a.self_shape(applied, bare)
            }
            Type::TVar(tv) if &*tv.name == "self" => *bare = true,
            Type::Scheme(sr) if &**sr.name() == "self" => *bare = true,
            Type::Param(n) if &**n == "self" => *bare = true,
            t => t.for_each_child(&mut |c| c.self_shape(applied, bare)),
        })
    }

    /// The number of holes in this type.
    #[doc(hidden)]
    pub fn holes(&self) -> usize {
        ensure_sufficient(|| match self {
            Type::Hole => 1,
            t => {
                let mut n = 0;
                t.for_each_child(&mut |c| n += c.holes());
                n
            }
        })
    }

    /// The name of the element a constructor quantifier `q` is applied
    /// to; a fn type lists it among its quantifiers, so a call copies it.
    pub fn elem_name(q: &str) -> ArcStr {
        format_compact!("{q}#elem").as_str().into()
    }

    /// A synthesized `#`-prefixed quantifier name starting from `base`
    /// that does not collide with any name already `taken`.
    #[doc(hidden)]
    pub fn fresh_trait_quantifier(
        base: ArcStr,
        mut taken: impl FnMut(&str) -> bool,
    ) -> ArcStr {
        if !taken(&base) {
            return base;
        }
        let mut n = 1usize;
        loop {
            let candidate = format_compact!("{base}#{n}");
            if !taken(&candidate) {
                return candidate.as_str().into();
            }
            n += 1;
        }
    }

    /// The type of a parameter whose written type is the trait `tr`:
    /// the fresh bounded quantifier `tv`, applied when the trait is a
    /// constructor trait, to the element written for it (`c:
    /// Collection<string>`, as written: the caller scopes it) or to a
    /// fresh one (`|c: Collection|` ≡ `'c: Collection, c: 'c<'e>`).
    #[doc(hidden)]
    pub fn trait_param(env: &Env, tv: TVar, tr: &TypeRef) -> Result<Type> {
        let hole = env
            .trait_of_ref(tr)
            .and_then(|tid| env.trait_def(tid))
            .is_some_and(|d| d.hole);
        let applied = |elem: Type| {
            Type::App(TypArc::new(Type::TVar(tv.clone())), TypArc::new(elem))
        };
        match (hole, &tr.params[..]) {
            (true, []) => Ok(applied(Type::empty_tvar())),
            (true, [elem]) => Ok(applied(elem.clone())),
            (true, _) => bail!(
                "{} is a constructor trait: it takes one type argument, the element \
                 (`{}<T>`)",
                tr.name,
                tr.name
            ),
            (false, []) => Ok(Type::TVar(tv)),
            (false, _) => bail!(
                "{} takes no type argument: its `self` is a type, not a constructor",
                tr.name
            ),
        }
    }

    /// Whether `tc` bounds by a constructor trait (`Collection`), whose
    /// implementations are constructors (`Array<'_>`).
    #[doc(hidden)]
    pub fn is_ctor_trait_bound(env: &Env, tc: &Type) -> bool {
        match tc {
            Type::Ref(tr) => env
                .trait_of_ref(tr)
                .and_then(|tid| env.trait_def(tid))
                .is_some_and(|d| d.hole),
            _ => false,
        }
    }

    /// This type with each occurrence of a quantifier `ctors` names
    /// applied to that quantifier's element: a variable bounded by a
    /// constructor trait (`'c: Collection`) stands for a constructor
    /// applied (`'c<'e>`), as a trait-typed parameter does
    /// ([`Self::trait_param`]).
    #[doc(hidden)]
    pub fn apply_ctor_quantifiers(&self, ctors: &[(ArcStr, Type)]) -> Type {
        self.apply_ctor_quantifiers_int(ctors).unwrap_or_else(|| self.clone())
    }

    fn apply_ctor_quantifiers_int(&self, ctors: &[(ArcStr, Type)]) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::Param(name) => {
                ctors.iter().find(|(n, _)| n == name).map(|(_, elem)| {
                    Type::App(TypArc::new(self.clone()), TypArc::new(elem.clone()))
                })
            }
            Type::TVar(tv) => {
                ctors.iter().find(|(name, _)| *name == tv.name).map(|(_, elem)| {
                    Type::App(TypArc::new(self.clone()), TypArc::new(elem.clone()))
                })
            }
            Type::App(c, a) => a
                .apply_ctor_quantifiers_int(ctors)
                .map(|a| Type::App(c.clone(), TypArc::new(a))),
            t => t.cow_children(&mut |c| c.apply_ctor_quantifiers_int(ctors)),
        })
    }

    /// This type with its hole replaced by `arg`; `None` if it has no
    /// hole (it is not a constructor).
    // CR claude for claude: [perf/low] This visits a shared node once per path: it has
    // no memo and can't tell that a subtree holds no hole, so filling `Map<K, '_>`
    // walks all of `K` as a tree, and `app_filled` does it each time a bound
    // constructor is looked at. Calling `|c: Collection| Collection::map(c, |v| (v,
    // 1))` on a map whose key is a chain of n shared pairs doubles the check with each
    // level (0.3 s at 20, 2.5 s at 24, 9.5 s at 26, dev build), where the same type as
    // an array's element stays at 0.15 s. design/type_operation_scaling.md asks every
    // type operation to scale with the DAG. A `HOLE` bit in `TypeFlags`, left out of
    // `is_tvar_free`, lets this and `holes` return at once below the hole, with no
    // memo. probe: design/review-2026-12-26/repro/t-ops-fill-hole-exponential.sh
    // (t-ops-02)
    pub fn fill_hole(&self, arg: &Type) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::Hole => Some(arg.clone()),
            t => t.cow_children(&mut |c| c.fill_hole(arg)),
        })
    }

    /// The constructor form of this type (last parameter replaced by a
    /// hole) with that parameter; `None` if the outermost form has no
    /// parameters. Syntactic: a reference is taken by name.
    pub fn decompose(&self) -> Option<(Type, Type)> {
        match self {
            Type::Array(t) => Some((Type::Array(TypArc::new(Type::Hole)), (**t).clone())),
            Type::List(t) => Some((Type::List(TypArc::new(Type::Hole)), (**t).clone())),
            Type::Map(m) => Some((Type::map(m.key.clone(), Type::Hole), m.value.clone())),
            Type::Ref(tr) if !tr.params.is_empty() => {
                let n = tr.params.len() - 1;
                let params = TypSlice::from_iter(
                    tr.params.iter().take(n).cloned().chain(iter::once(Type::Hole)),
                );
                Some((
                    Type::Ref(TypArc::new(tr.with_params(params))),
                    tr.params[n].clone(),
                ))
            }
            Type::Abstract { id, params } if !params.is_empty() => {
                let n = params.len() - 1;
                let ps = TypSlice::from_iter(
                    params.iter().take(n).cloned().chain(iter::once(Type::Hole)),
                );
                Some((Type::Abstract { id: *id, params: ps }, params[n].clone()))
            }
            _ => None,
        }
    }

    /// No TVar anywhere beneath (Ref params, not expansions). A
    /// tvar-free type's identity is stable, so it can key a cache.
    #[inline]
    pub fn tvar_free(&self) -> bool {
        self.is_tvar_free()
    }

    /// Every name this written type holds that names nothing in `env`
    /// now ([`TypeRef::names_something`]), into `out`: a name's
    /// parameters and a variable's bounds included, a variable's binding
    /// (inferred, not written) not. A name that does resolve is refused
    /// where it is applied wrongly ([`TypeRef::check_application`]). True
    /// when some name means a trait.
    #[doc(hidden)]
    pub fn unresolved_names(&self, env: &Env, out: &mut Vec<TypeRef>) -> Result<bool> {
        self.unresolved_names_seen(env, &mut LPooled::take(), out)
    }

    #[doc(hidden)]
    pub fn unresolved_names_seen(
        &self,
        env: &Env,
        seen: &mut AddrSet,
        out: &mut Vec<TypeRef>,
    ) -> Result<bool> {
        let mut res = Ok(());
        let mut trait_named = false;
        self.for_each_written_name_seen(seen, &mut |tr| {
            if res.is_ok() {
                res = match tr.means(env) {
                    Some(m) => {
                        trait_named |= m == NameMeans::Trait;
                        tr.check_application(env)
                    }
                    None => Ok(out.push(tr.clone())),
                }
            }
        });
        res.map(|()| trait_named)
    }

    /// [`TypeRef::resolve_only_in`] of every name this written type holds,
    /// as [`Self::unresolved_names`] walks them; the first refusal.
    pub fn resolve_names_only_in(&self, env: &Env) -> Result<()> {
        let mut res = Ok(());
        self.for_each_written_name(&mut |tr| {
            if res.is_ok() {
                res = tr.resolve_only_in(env).and_then(|()| tr.check_application(env))
            }
        });
        res
    }

    /// Each name this written type holds, under any constructor, a
    /// typedef's arguments and its variables' bounds included, no typedef
    /// looked through.
    #[doc(hidden)]
    pub fn for_each_written_name(&self, f: &mut impl FnMut(&TypeRef)) {
        self.for_each_written_name_seen(&mut LPooled::take(), f)
    }

    #[doc(hidden)]
    pub fn for_each_written_name_seen(
        &self,
        seen: &mut AddrSet,
        f: &mut impl FnMut(&TypeRef),
    ) {
        fn go(t: &Type, seen: &mut AddrSet, f: &mut impl FnMut(&TypeRef)) {
            ensure_sufficient(|| match t {
                Type::Ref(tr) => {
                    f(tr);
                    tr.params.iter().for_each(|p| go(p, seen, f))
                }
                Type::TVar(tv) if seen.insert(tv.cell_addr()) => {
                    tv.cell_above().iter().for_each(|c| go(c, seen, f))
                }
                Type::TVar(_) => (),
                Type::Scheme(sr) if seen.insert(sr.slot_addr()) => {
                    sr.bounds().iter().for_each(|c| go(c, seen, f))
                }
                Type::Scheme(_) => (),
                Type::Fn(ft) => {
                    ft.for_each_type(&mut |t| go(t, seen, f));
                    ft.bounds.iter().for_each(|(_, c)| go(c, seen, f));
                }
                t => t.for_each_child(&mut |c| go(c, seen, f)),
            })
        }
        go(self, seen, f)
    }

    /// Fill the resolution cell of every `Type::Ref` reachable from
    /// this type against `env`, for a type about to outlive the env
    /// that gives its names meaning. Names not visible are skipped
    /// (they fill at their first in-context lookup) and make the
    /// result false. Recurses through filled snapshot bodies and
    /// through cells' bindings and bounds.
    pub fn seed_refs(&self, env: &Env) -> bool {
        self.seed_refs_memo(env, &mut SeedMemo::new())
    }

    /// [`Self::seed_refs`] sharing Tarjan SCC completeness verdicts across
    /// one pass over an `env` ([`Env::seed_typedef_refs_under`]).
    pub(crate) fn seed_refs_memo(&self, env: &Env, memo: &mut SeedMemo) -> bool {
        memo.visit_type(self, env).0
    }

    /// [`Self::seed_refs`] over types that share `seen`, the cells and
    /// nodes already walked.
    #[doc(hidden)]
    pub fn seed_refs_seen(&self, env: &Env, seen: &mut PinnedNodeSet) {
        self.seed_walk(env, seen, true)
    }

    /// [`Self::seed_refs_seen`] but for the bodies of the definitions
    /// the names fill to, which [`Env::seed_typedef_refs`] seeds.
    #[doc(hidden)]
    pub fn seed_names_seen(&self, env: &Env, seen: &mut PinnedNodeSet) {
        self.seed_walk(env, seen, false)
    }

    /// [`Self::seed_names_seen`] for the names whose arguments hold no
    /// type variable alone: such a name means the same wherever it is
    /// read, so filling it here changes nothing a later reader sees.
    #[doc(hidden)]
    pub fn seed_closed_names_seen(&self, env: &Env, seen: &mut PinnedNodeSet) {
        self.seed_walk_where(env, seen, false, &|tr| {
            tr.params.iter().all(|p| p.tvar_free())
        });
    }

    fn seed_walk(&self, env: &Env, seen: &mut PinnedNodeSet, bodies: bool) {
        self.seed_walk_where(env, seen, bodies, &|_| true)
    }

    fn seed_walk_where(
        &self,
        env: &Env,
        seen: &mut PinnedNodeSet,
        bodies: bool,
        fills: &dyn Fn(&TypeRef) -> bool,
    ) {
        fn go(
            t: &Type,
            env: &Env,
            seen: &mut PinnedNodeSet,
            bodies: bool,
            fills: &dyn Fn(&TypeRef) -> bool,
        ) {
            ensure_sufficient(|| {
                if !seen.visit_part(t) {
                    return;
                }
                match t {
                    // Keyed on the cell: with_params clones share it.
                    Type::Ref(tr)
                        if fills(tr)
                            && seen.insert_id(Arc::as_ptr(&tr.resolved).addr()) =>
                    {
                        seen.pin(t);
                        match tr.resolve_in(env) {
                            None => {
                                let _ = tr.resolve_trait_in(env);
                            }
                            Some(_) if !bodies => (),
                            Some(r) => {
                                for (_, c) in r.params.iter() {
                                    if let Some(c) = c {
                                        go(c, env, seen, bodies, fills);
                                    }
                                }
                                go(&r.typ, env, seen, bodies, fills);
                            }
                        }
                    }
                    Type::Scheme(sr) => {
                        if !seen.insert_id(sr.slot_addr()) {
                            return;
                        }
                        for t in sr.bounds().iter().chain(sr.lower().iter()) {
                            go(t, env, seen, bodies, fills);
                        }
                    }
                    Type::TVar(tv) => {
                        if !seen.insert_id(tv.cell_addr()) {
                            return;
                        }
                        let (binding, cons, lower) = tv.peek(|cell| {
                            (
                                cell.binding.clone(),
                                SmallVec::<[Type; 1]>::from(cell.above.all()),
                                cell.lower.clone(),
                            )
                        });
                        for t in binding.iter().chain(cons.iter()).chain(lower.iter()) {
                            go(t, env, seen, bodies, fills);
                        }
                    }
                    _ => (),
                }
                t.for_each_child(&mut |c| go(c, env, seen, bodies, fills));
            })
        }
        go(self, env, seen, bodies, fills)
    }

    /// Whether this type reaches the definition `def` (a
    /// [`ResolvedRef::def_key`]) again through unions, aliases (expanded
    /// with their params) and bound cells alone, with no constructor
    /// between: compared by the definition, so a renaming import is the
    /// same type. A name not defined yet leaves the answer
    /// [`Unguarded::Unknown`]. The walk ends: a cycle among other
    /// definitions was refused when its last member was defined.
    pub(crate) fn reaches_unguarded(&self, env: &Env, def: TypeDefId) -> Unguarded {
        #[derive(Clone)]
        struct Summary {
            direct: Unguarded,
            params: SmallVec<[bool; 4]>,
        }

        struct Walk<'a> {
            env: &'a Env,
            target: TypeDefId,
            memo: LPooled<AHashMap<TypeDefId, Summary>>,
            active: LPooled<Vec<TypeDefId>>,
            cyclic: LPooled<AHashMap<TypeDefId, (sync::Arc<ResolvedRef>, Summary)>>,
        }

        impl Walk<'_> {
            fn eval(
                &mut self,
                t: &Type,
                formals: &[ArcStr],
                out_params: &mut [bool],
                hit_cycle: &mut bool,
                fixpoint: bool,
            ) -> Unguarded {
                ensure_sufficient(|| match t {
                    Type::Set(ts) => {
                        let mut acc = Unguarded::Guarded;
                        for m in ts.iter() {
                            acc = acc
                                .or(self
                                    .eval(m, formals, out_params, hit_cycle, fixpoint));
                            if acc == Unguarded::Reaches {
                                return acc;
                            }
                        }
                        acc
                    }
                    Type::Param(name) => {
                        if let Some(i) = formals.iter().position(|f| f == name) {
                            out_params[i] = true;
                        }
                        Unguarded::Guarded
                    }
                    Type::TVar(tv) => match tv.binding() {
                        Some(b) => {
                            self.eval(&b, formals, out_params, hit_cycle, fixpoint)
                        }
                        None => {
                            if let Some(i) = formals.iter().position(|f| *f == tv.name) {
                                out_params[i] = true;
                            }
                            Unguarded::Guarded
                        }
                    },
                    Type::App(c, a) => match Type::app_filled(c, a) {
                        Some(f) => {
                            self.eval(&f, formals, out_params, hit_cycle, fixpoint)
                        }
                        None => Unguarded::Guarded,
                    },
                    Type::Ref(tr) => {
                        let Some(r) = tr.resolve_peek(self.env) else {
                            return Unguarded::Unknown;
                        };
                        let key = r.def_key();
                        if key == self.target {
                            return Unguarded::Reaches;
                        }
                        if r.params.len() != tr.params.len() {
                            return Unguarded::Guarded;
                        }
                        let summary = if fixpoint {
                            self.memo
                                .get(&key)
                                .or_else(|| self.cyclic.get(&key).map(|(_, s)| s))
                                .cloned()
                                .unwrap_or_else(|| Summary {
                                    direct: Unguarded::Guarded,
                                    params: smallvec![false; r.params.len()],
                                })
                        } else {
                            self.summarize(&r, hit_cycle)
                        };
                        let mut acc = summary.direct;
                        if acc == Unguarded::Reaches {
                            return acc;
                        }
                        for (used, arg) in summary.params.iter().zip(tr.params.iter()) {
                            if *used {
                                acc = acc.or(self
                                    .eval(arg, formals, out_params, hit_cycle, fixpoint));
                                if acc == Unguarded::Reaches {
                                    return acc;
                                }
                            }
                        }
                        acc
                    }
                    _ => Unguarded::Guarded,
                })
            }

            fn summarize(
                &mut self,
                r: &sync::Arc<ResolvedRef>,
                parent_hit_cycle: &mut bool,
            ) -> Summary {
                let key = r.def_key();
                if let Some(s) = self.memo.get(&key) {
                    return s.clone();
                }
                if self.active.contains(&key) {
                    *parent_hit_cycle = true;
                    return self.cyclic.get(&key).map(|(_, s)| s.clone()).unwrap_or_else(
                        || Summary {
                            direct: Unguarded::Guarded,
                            params: smallvec![false; r.params.len()],
                        },
                    );
                }
                if let Some((_, s)) = self.cyclic.get(&key) {
                    *parent_hit_cycle = true;
                    return s.clone();
                }
                self.active.push(key);
                let formals: SmallVec<[ArcStr; 4]> =
                    r.params.iter().map(|(name, _)| name.clone()).collect();
                let mut params = smallvec![false; r.params.len()];
                let mut child_hit_cycle = false;
                let direct =
                    self.eval(&r.typ, &formals, &mut params, &mut child_hit_cycle, false);
                self.active.pop();
                let summary = Summary { direct, params };
                if !child_hit_cycle {
                    self.memo.insert(key, summary.clone());
                    return summary;
                }
                self.cyclic.insert(key, (r.clone(), summary.clone()));
                if self.active.is_empty() {
                    self.solve_cyclic();
                    return self.memo.get(&key).cloned().unwrap_or(summary);
                }
                *parent_hit_cycle = true;
                summary
            }

            fn solve_cyclic(&mut self) {
                let keys: LPooled<Vec<TypeDefId>> = self.cyclic.keys().copied().collect();
                loop {
                    let mut changed = false;
                    for &key in keys.iter() {
                        let (r, prev) = {
                            let (r, s) = &self.cyclic[&key];
                            (r.clone(), s.clone())
                        };
                        let formals: SmallVec<[ArcStr; 4]> =
                            r.params.iter().map(|(name, _)| name.clone()).collect();
                        let mut next_params = prev.params.clone();
                        let mut dummy = false;
                        let next_direct = prev.direct.or(self.eval(
                            &r.typ,
                            &formals,
                            &mut next_params,
                            &mut dummy,
                            true,
                        ));
                        if next_direct != prev.direct || next_params != prev.params {
                            if let Some((_, s)) = self.cyclic.get_mut(&key) {
                                s.direct = next_direct;
                                s.params = next_params;
                            }
                            changed = true;
                        }
                    }
                    if !changed {
                        break;
                    }
                }
                for (k, (_, s)) in self.cyclic.drain() {
                    self.memo.insert(k, s);
                }
            }
        }

        let mut walk = Walk {
            env,
            target: def,
            memo: LPooled::take(),
            active: LPooled::take(),
            cyclic: LPooled::take(),
        };
        let mut dummy = false;
        walk.eval(self, &[], &mut [], &mut dummy, false)
    }

    /// The abstract type this names without a lookup: itself, or through
    /// filled resolution cells and bound type variables.
    pub(crate) fn resolved_abstract(&self) -> Option<AbstractId> {
        const MAX_HOPS: usize = 64;
        let mut cur = self.clone();
        let mut seen: SmallVec<[(TypeDefId, TypSlice<Type>); 4]> = SmallVec::new();
        for _ in 0..MAX_HOPS {
            match cur {
                Type::Abstract { id, .. } => return Some(id),
                Type::TVar(ref tv) => match tv.binding() {
                    Some(b) => cur = b,
                    None => return None,
                },
                Type::Ref(ref tr) => {
                    let r = tr.resolved()?;
                    if let Type::Abstract { id, .. } = r.typ() {
                        return Some(*id);
                    }
                    let key = r.def_key();
                    if seen.iter().any(|(d, ps)| {
                        *d == key && Type::slice_eq_with_defs(ps, &tr.params)
                    }) {
                        return None;
                    }
                    seen.push((key, tr.params.clone()));
                    cur = if r.params().is_empty() {
                        r.typ().clone()
                    } else {
                        let known = r.bindings(&tr.params)?;
                        r.typ().replace_tvars(&known)
                    };
                }
                _ => return None,
            }
        }
        None
    }

    pub fn lookup_ref(&self, env: &Env) -> Result<Type> {
        Ok(self
            .lookup_ref_with(env, true)?
            .expect("a committing lookup refuses by error"))
    }

    /// [`Self::lookup_ref`] for a relation's walk. Committing, a violated
    /// parameter bound is an error and an open argument takes the bound
    /// as a conjunct; a probe (`!commit`) binds nothing and answers a
    /// violated bound with `None`.
    #[doc(hidden)]
    pub fn lookup_ref_with(&self, env: &Env, commit: bool) -> Result<Option<Type>> {
        self.lookup_ref_by(env, commit, TypeRef::resolve_in)
    }

    /// [`Self::lookup_ref`] that fills no resolution cell: a name whose
    /// cell is empty resolves in its scope as it stands, so a lookup made
    /// while the statements that may yet declare it compile decides
    /// nothing for later ones.
    #[doc(hidden)]
    pub fn lookup_ref_peek(&self, env: &Env) -> Result<Type> {
        Ok(self
            .lookup_ref_by(env, true, TypeRef::resolve_peek)?
            .expect("a committing lookup refuses by error"))
    }

    /// [`Self::lookup_ref_with`]'s probe that fills no resolution cell,
    /// as [`Self::lookup_ref_peek`], with the key of the definition it
    /// found: a walk that only looks decides no name for a check that may
    /// resolve it in another environment. `None` where it does not
    /// resolve or a parameter bound is violated.
    #[doc(hidden)]
    pub fn lookup_ref_probe(&self, env: &Env) -> Option<(TypeDefId, Type)> {
        self.lookup_ref_def(env).map(|(def, t)| (def.def_key(), t))
    }

    /// [`Self::lookup_ref_probe`] with the place the definition was
    /// declared at in place of its key: two cells filled from one
    /// declaration name it alike.
    #[doc(hidden)]
    pub fn lookup_ref_declared(
        &self,
        env: &Env,
    ) -> Option<((ModPath, SourcePosition), Type)> {
        self.lookup_ref_def(env)
            .map(|(def, t)| ((def.canonical_scope.clone(), def.pos), t))
    }

    fn lookup_ref_def(&self, env: &Env) -> Option<(sync::Arc<ResolvedRef>, Type)> {
        let Type::Ref(tr) = self else { return None };
        let def = tr.resolve_peek(env)?;
        let t = self.lookup_ref_by(env, false, TypeRef::resolve_peek).ok()??;
        Some((def, t))
    }

    pub(super) fn lookup_ref_by(
        &self,
        env: &Env,
        commit: bool,
        resolve: fn(&TypeRef, &Env) -> Option<sync::Arc<ResolvedRef>>,
    ) -> Result<Option<Type>> {
        match self {
            Self::Ref(tr) => {
                let TypeRef { scope, name, params, pos, ori, resolved: _ } = &**tr;
                let resolved = resolve(tr, env).ok_or_else(|| {
                    if gxdbg_typeref() {
                        eprintln!(
                            "TYPEREF-MISS {name} in {scope}; typedef scopes with the name:"
                        );
                        for (s, m) in env.lexical.typedefs.into_iter() {
                            if m.into_iter().any(|(n, _)| name.ends_with(n.as_str())) {
                                eprintln!("  {s}");
                            }
                        }
                    }
                    UnresolvableRef::error(tr, env)
                })?;
                let ResolvedRef {
                    id: _,
                    canonical_scope,
                    pos: _,
                    ori: _,
                    params: _,
                    typ: def_typ,
                    plain_body,
                    regular: _,
                    meets: _,
                } = &*resolved;
                resolved.check_arity(name, params)?;
                if env.ide.is_lsp() {
                    if let (Some(pos), Some(ori)) = (pos, ori) {
                        env.push_type_ref(crate::ide::TypeRefSite {
                            pos: *pos,
                            ori: ori.clone(),
                            scope: scope.clone(),
                            name: name.clone(),
                            canonical_scope: canonical_scope.clone(),
                            canonical_name: env.canonical_typedef_name(&resolved, name),
                        });
                    }
                }
                if *plain_body {
                    return Ok(Some(def_typ.clone()));
                }
                if !tr.hold_bounds_of(env, &resolved, commit)? {
                    return Ok(None);
                }
                let known = resolved.bindings(params).expect("arity checked");
                Ok(Some(def_typ.replace_tvars(&known)))
            }
            t => Ok(Some(t.clone())),
        }
    }

    /// Core's `ErrChain<payload>`.
    pub fn err_chain(payload: Type) -> Type {
        Type::Ref(TypArc::new(TypeRef::synthetic(
            CORE_SCOPE.clone(),
            ERRCHAIN_NAME.clone(),
            TypSlice::from_iter([payload]),
        )))
    }

    /// `E` when every non-bottom member of this type is visibly core's
    /// `ErrChain<E>` (through bound cells, type aliases, or filled type
    /// applications), peeling one chain layer to match `wrap_error`.
    pub fn chain_error_type(&self, env: &Env) -> Result<Option<Type>> {
        thread_local! {
            static JUDGING: RefCell<AHashSet<Type>> = RefCell::new(AHashSet::default());
        }
        struct Judging(Type);
        impl Drop for Judging {
            fn drop(&mut self) {
                JUDGING.with_borrow_mut(|j| {
                    j.remove(&self.0);
                });
            }
        }
        ensure_sufficient(|| {
            if let Type::TVar(tv) = self {
                return match tv.binding() {
                    Some(t) => t.chain_error_type(env),
                    None => Ok(None),
                };
            }
            // a recursive definition met again inside its own judgment is
            // no chain there
            let inserted = JUDGING.with_borrow_mut(|j| j.insert(self.clone()));
            if !inserted {
                return Ok(None);
            }
            let _judging = Judging(self.clone());
            match self {
                Type::Ref(tr) => match tr.resolve_peek(env) {
                    Some(r) if env.is_core_errchain(&r) => match &tr.params[..] {
                        [payload] => Ok(Some(payload.clone())),
                        _ => Ok(None),
                    },
                    _ => match self.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                        Some(t) => t.chain_error_type(env),
                        None => Ok(None),
                    },
                },
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(t) => t.chain_error_type(env),
                    None => Ok(None),
                },
                Type::Set(ts) if !ts.is_empty() => {
                    let mut errors: LPooled<Vec<Type>> = LPooled::take();
                    for t in ts.iter() {
                        if t.with_deref(|u| matches!(u, Some(Type::Bottom))) {
                            continue;
                        }
                        match t.chain_error_type(env)? {
                            Some(e) => errors.push(e),
                            None => return Ok(None),
                        }
                    }
                    match errors.len() {
                        0 => Ok(None),
                        1 => Ok(errors.pop()),
                        _ => Ok(Some(Type::Set(TypSlice::from_iter(errors.drain(..))))),
                    }
                }
                _ => Ok(None),
            }
        })
    }

    /// Push a `TypeRefSite` for every `Type::Ref` beneath that carries
    /// a source position. The caller gates on `env.ide.is_lsp()`.
    pub fn record_ide_refs(&self, env: &Env, fallback_scope: &ModPath) {
        ensure_sufficient(|| match self {
            Type::Ref(tr) => {
                if let (Some(pos), Some(ori)) = (tr.pos, &tr.ori) {
                    let (canonical_scope, canonical_name) = match tr.resolve_peek(env) {
                        Some(r) => (
                            r.canonical_scope.clone(),
                            env.canonical_typedef_name(&r, &tr.name),
                        ),
                        None => (
                            fallback_scope.clone(),
                            Path::basename(&tr.name.0).unwrap_or(&tr.name.0).into(),
                        ),
                    };
                    env.push_type_ref(crate::ide::TypeRefSite {
                        pos,
                        ori: ori.clone(),
                        scope: tr.scope.clone(),
                        name: tr.name.clone(),
                        canonical_scope,
                        canonical_name,
                    });
                }
                for p in tr.params.iter() {
                    p.record_ide_refs(env, fallback_scope);
                }
            }
            Type::TVar(tv) => {
                if let Some(t) = tv.binding() {
                    t.record_ide_refs(env, fallback_scope);
                }
            }
            t => t.for_each_child(&mut |c| c.record_ide_refs(env, fallback_scope)),
        })
    }

    pub fn boolean() -> Self {
        Self::Primitive(Typ::Bool.into())
    }

    /// A `Bottom` anywhere in the type's own structure (fn signatures
    /// and references are leaves): the diagnostic for `_` written in
    /// type position where a wildcard was meant.
    // CR claude for claude: [perf/low] This walks a type as a tree with no memo, and
    // `Type::could_pass` calls it on the parameters of every typedef name it reaches,
    // so a type that nests a parameterized typedef N deep costs 2^N although it has N
    // nodes. The cost falls on the runtime thread, at a select's first evaluation: with
    // `type P<'a, 'b> = ('a, 'b)` nested 27 deep a debug build spends about 2.7 s
    // there, doubling with each level, while the same program over a plain tuple stays
    // flat. Keep a visited set by node here, or answer the question from the `done`
    // memo of `bottom_as_any`, and extend
    // `could_pass_reads_a_predicate_dag_once_a_node` to a parameterized typedef. probe:
    // design/review-2026-12-26/repro/x-rerun-2-has-bottom-dag-exponential.sh
    // (x-rerun-2-03)
    pub fn has_bottom(&self) -> bool {
        ensure_sufficient(|| {
            self.with_deref(|t| match t {
                Some(Type::Bottom) => true,
                None | Some(Type::Fn(_)) => false,
                Some(t) => t
                    .try_for_each_child(&mut |c| match c.has_bottom() {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break(),
            })
        })
    }

    /// Whether this type is a function type through bindings and typedef
    /// names: a formal so typed is a callback formal however it is
    /// written. Only looks: it fills no resolution cell and binds nothing.
    pub fn is_function(&self, env: &Env) -> bool {
        ensure_sufficient(|| match self.deref_cloned() {
            Some(Type::Fn(_)) => true,
            Some(r @ Type::Ref(_)) => {
                r.lookup_ref_probe(env).is_some_and(|(_, t)| t.is_function(env))
            }
            _ => false,
        })
    }

    /// The open members (cells or rigid variables) of the union `t` this
    /// reaches, where this is a predicate: a union meets one only where each
    /// member does.
    pub(super) fn open_members(
        &self,
        env: &Env,
        t: &Type,
    ) -> SmallVec<[OpenVarOwned; 2]> {
        match (self, t.deref_cloned()) {
            (Type::Bound(_), Some(Type::Set(ref ms))) => {
                ms.iter().filter_map(|m| m.open_var(env)).collect()
            }
            _ => SmallVec::new(),
        }
    }

    /// The open cell or rigid variable this type is, through bound cells and
    /// typedef names. Fills nothing.
    pub(crate) fn open_var(&self, env: &Env) -> Option<OpenVarOwned> {
        ensure_sufficient(|| match self {
            Self::TVar(tv) => match tv.binding() {
                None => Some(OpenVarOwned::Cell(tv.clone())),
                Some(t) => t.open_var(env),
            },
            Self::Rigid(r) => Some(OpenVarOwned::Rigid(r.clone())),
            Self::Scheme(sr) => Some(OpenVarOwned::Scheme(sr.clone())),
            Self::Ref(_) => self.lookup_ref_probe(env).and_then(|(_, t)| t.open_var(env)),
            _ => None,
        })
    }

    /// The dereferenced type, cloned; `None` for an unbound cell.
    pub fn deref_cloned(&self) -> Option<Self> {
        self.with_deref(|t| t.cloned())
    }

    /// `f` over this type with bound cells and filled applications
    /// looked through; `None` for an open cell. `f` runs while the read
    /// guard of every cell on the chain is held: an `f` (or a walk it
    /// starts) that writes one of those cells deadlocks.
    pub fn with_deref<R, F: FnOnce(Option<&Self>) -> R>(&self, f: F) -> R {
        match self {
            // A filled application is its filled type to every walk.
            Self::App(c, a) => match Self::app_filled(c, a) {
                Some(filled) => ensure_sufficient(|| filled.with_deref(f)),
                None => f(Some(self)),
            },
            Self::Param(_) | Self::Hole | Self::Bound(_) => f(Some(self)),
            Self::Rigid(_) | Self::Scheme(_) | Self::Local(_) => f(None),
            Self::Settled(s) => ensure_sufficient(|| s.typ.with_deref(f)),
            Self::Bottom
            | Self::Abstract { .. }
            | Self::Any
            | Self::Primitive(_)
            | Self::Fn(_)
            | Self::Set(_)
            | Self::Error(_)
            | Self::Array(_)
            | Self::List(_)
            | Self::ByRef(..)
            | Self::Tuple(_)
            | Self::Struct(_)
            | Self::Variant(_, _, _)
            | Self::Ref(_)
            | Self::Map { .. } => f(Some(self)),
            Self::TVar(tv) => tv.with_deref_binding(|b| match b {
                Some(t) => ensure_sufficient(|| t.with_deref(f)),
                None => f(None),
            }),
        }
    }

    /// A predicate conjunct: a bound a type passes or fails, never a type
    /// a cell binds to. Exhaustive, so a new variant is decided here.
    pub fn is_predicate(&self) -> bool {
        match self {
            Type::Bound(_) => true,
            Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Primitive(_)
            | Type::Ref(_)
            | Type::Fn(_)
            | Type::Set(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Settled(_)
            | Type::Local(_)
            | Type::TVar(_)
            | Type::Error(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::ByRef(..)
            | Type::Tuple(_)
            | Type::Struct(_)
            | Type::Variant(..)
            | Type::Map { .. }
            | Type::Abstract { .. }
            | Type::App(..) => false,
        }
    }

    /// A bound's conjunct: a trait or a predicate itself, or a type
    /// holding neither a hole nor a trait, which only a parameter's type
    /// may be.
    pub fn check_bound(&self, env: &Env) -> Result<()> {
        match self {
            Type::Ref(tr) if let Some(tid) = env.trait_of_ref(tr) => {
                tr.check_trait_bound_params(env, tid)
            }
            t if t.is_predicate() => Ok(()),
            t => t.rewrite_trait_args(env).map(|_| ()),
        }
    }

    /// A trait named as a parameter's type (`fn(s: Read)`) becomes a
    /// fresh bounded quantifier `fn<'s: Read>(s: 's)` named `#s`; a
    /// trait anywhere else is an error. A function type with quantifiers
    /// of its own is refused ([`QUANTIFIED_FN`]): only a declared
    /// signature's top has them ([`Self::rewrite_declared_args`]).
    /// Returns the rewritten type.
    pub fn rewrite_trait_args(&self, env: &Env) -> Result<Type> {
        self.rewrite_written(env, false)
    }

    /// [`Self::rewrite_trait_args`] over a declared signature (an
    /// interface `val`, a trait method), whose own quantifiers at its top
    /// are its scheme's, which each use picks.
    pub fn rewrite_declared_args(&self, env: &Env) -> Result<Type> {
        let out = self.rewrite_written(env, true)?;
        let mut res = Ok(());
        out.for_each_written_name(&mut |tr| {
            if res.is_ok() {
                res = tr.check_application(env);
            }
        });
        res?;
        Ok(out)
    }

    /// The trait a name of this written type means, outside every
    /// variable's bounds: none where the type was written below the
    /// trait ([`Self::rewrite_trait_args`]).
    pub fn trait_as_type(&self, env: &Env) -> Option<ModPath> {
        ensure_sufficient(|| match self {
            Type::Ref(tr) if env.trait_of_ref(tr).is_some() => Some(tr.name.clone()),
            Type::Ref(tr) => tr.params.iter().find_map(|p| p.trait_as_type(env)),
            Type::TVar(_) | Type::Scheme(_) => None,
            Type::Fn(ft) => {
                let FnType { args, vargs, rtype, throws, .. } = &**ft;
                let parts = args
                    .iter()
                    .map(|a| &a.typ)
                    .chain(args.iter().filter_map(|a| a.kind.own_default()))
                    .chain(vargs.iter());
                parts.chain([rtype, throws]).find_map(|t| t.trait_as_type(env))
            }
            t => {
                let mut found = None;
                t.for_each_child(&mut |c| {
                    if found.is_none() {
                        found = c.trait_as_type(env)
                    }
                });
                found
            }
        })
    }

    /// Refuse a function type with quantifiers of its own, written or a
    /// trait as a parameter's type, anywhere in a written type that
    /// [`Self::rewrite_trait_args`] does not read (a catch's annotation, a
    /// cast's target, a type test).
    pub fn refuse_quantified_fns(&self, env: &Env) -> Result<()> {
        let mut found = false;
        let _ = self.try_for_each_written_fn(&mut |ft| {
            found = !ft.quantifiers.is_empty()
                || ft.args.iter().any(
                    |a| matches!(&a.typ, Type::Ref(tr) if env.trait_of_ref(tr).is_some()),
                );
            match found {
                true => ControlFlow::Break(()),
                false => ControlFlow::Continue(()),
            }
        });
        match found {
            true => bail!("{QUANTIFIED_FN}"),
            false => Ok(()),
        }
    }

    fn try_for_each_written_fn(
        &self,
        f: &mut impl FnMut(&FnType) -> ControlFlow<()>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| {
            if let Type::Fn(ft) = self {
                f(ft)?;
            }
            self.try_for_each_child(&mut |c| c.try_for_each_written_fn(f))
        })
    }

    fn rewrite_written(&self, env: &Env, scheme: bool) -> Result<Type> {
        if self.holes() > 0 {
            bail!(
                "'_ is the hole of a constructor trait's implementation target \
                 (`impl Collection for Array<'_>`); it is not a type"
            )
        }
        Ok(self.rewrite_trait_args_int(env, scheme)?.unwrap_or_else(|| self.clone()))
    }

    /// The rewrite of what changed; `None` for a type it leaves alone.
    fn rewrite_trait_args_int(&self, env: &Env, scheme: bool) -> Result<Option<Type>> {
        ensure_sufficient(|| self.rewrite_trait_args_inner(env, scheme))
    }

    fn rewrite_trait_args_inner(&self, env: &Env, scheme: bool) -> Result<Option<Type>> {
        match self {
            Type::Ref(tr) if env.trait_of_ref(tr).is_some() => bail!(
                "trait {} used as a type: a trait is a bound — write it as a \
                 parameter's type (`fn(x: {})`) or a quantifier's (`fn<'a: {}>`)",
                tr.name,
                tr.name,
                tr.name
            ),
            Type::Fn(ft) => {
                if !scheme && !ft.quantifiers.is_empty() {
                    bail!("{QUANTIFIED_FN}")
                }
                for (_, c) in ft.param_bounds().iter() {
                    c.check_bound(env)?;
                }
                let mut quantifiers: LPooled<Vec<ArcStr>> =
                    ft.quantifiers.iter().cloned().collect();
                let mut changed = false;
                let mut part = |t: &Type| -> Result<Type> {
                    Ok(match t.rewrite_trait_args_int(env, false)? {
                        Some(r) => {
                            changed = true;
                            r
                        }
                        None => t.clone(),
                    })
                };
                let mut args: LPooled<Vec<FnArgType>> = LPooled::take();
                let mut params_changed = false;
                for (i, a) in ft.args.iter().enumerate() {
                    let typ = match &a.typ {
                        Type::Ref(tr) if env.settled_trait_of_ref(tr)?.is_some() => {
                            let base: ArcStr = match a.name() {
                                Some(n) => format_compact!("#{n}").as_str().into(),
                                None => format_compact!("#arg{i}").as_str().into(),
                            };
                            let name = Type::fresh_trait_quantifier(base, |n| {
                                quantifiers.iter().any(|q| &**q == n)
                            });
                            let tv = TVar::empty_generic(name.clone());
                            tv.add_cell_constraint(Type::Ref(TypArc::new(
                                tr.unapplied(),
                            )));
                            let t = match &Type::trait_param(env, tv, tr)? {
                                Type::App(c, elem) if !tr.params.is_empty() => {
                                    Type::App(c.clone(), TypArc::new(part(elem)?))
                                }
                                // a fn type's element is a quantifier, copied per call
                                Type::App(c, _) => {
                                    let elem = Type::elem_name(&name);
                                    quantifiers.push(elem.clone());
                                    let elem = Type::TVar(TVar::empty_generic(elem));
                                    Type::App(c.clone(), TypArc::new(elem))
                                }
                                t => t.clone(),
                            };
                            quantifiers.push(name);
                            params_changed = true;
                            t
                        }
                        t => part(t)?,
                    };
                    let kind = match &a.kind {
                        FnArgKind::Labeled {
                            name,
                            default: Some(DefaultType::Of(d)),
                        } => FnArgKind::Labeled {
                            name: name.clone(),
                            default: Some(DefaultType::Of(part(d)?)),
                        },
                        kind => kind.clone(),
                    };
                    args.push(FnArgType { kind, typ });
                }
                let vargs = ft.vargs.as_ref().map(|t| part(t)).transpose()?;
                let rtype = part(&ft.rtype)?;
                let throws = part(&ft.throws)?;
                let ctors = ctor_quantifiers(ft, env);
                if !scheme && !quantifiers.is_empty() {
                    bail!("{QUANTIFIED_FN}")
                }
                if !changed && !params_changed && ctors.is_empty() {
                    return Ok(None);
                }
                quantifiers.extend(ctors.iter().map(|(q, _)| Type::elem_name(q)));
                let ft = FnType {
                    args: TypSlice::from_iter(args.drain(..)),
                    vargs,
                    rtype,
                    throws,
                    explicit_throws: ft.explicit_throws,
                    quantifiers: Arc::from_iter(quantifiers.drain(..)),
                    bounds: ft.bounds.clone(),
                    lambda_ids: ft.lambda_ids.clone(),
                };
                if ctors.is_empty() {
                    return Ok(Some(Type::Fn(TypArc::new(ft))));
                }
                let ft =
                    ft.cow_walk(|t| t.apply_ctor_quantifiers_int(&ctors)).unwrap_or(ft);
                Ok(Some(Type::Fn(TypArc::new(ft))))
            }
            t => {
                let mut err = None;
                let r =
                    t.cow_children(&mut |c| match c.rewrite_trait_args_int(env, false) {
                        Ok(r) => r,
                        Err(e) => {
                            err = Some(e);
                            None
                        }
                    });
                match err {
                    Some(e) => Err(e),
                    None => Ok(r),
                }
            }
        }
    }

    pub fn scope_refs(&self, scope: &ModPath) -> Type {
        let mut copies: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.scope_refs_with(scope, &mut copies)
    }

    fn scope_refs_raw(&self, scope: &ModPath, erase_tvars: bool) -> Type {
        fn go(t: &Type, scope: &ModPath, erase_tvars: bool) -> Option<Type> {
            ensure_sufficient(|| match t {
                Type::TVar(tv) if erase_tvars => Some(match tv.binding() {
                    Some(b) => go(&b, scope, true).unwrap_or(b),
                    None => Type::Param(tv.name.clone()),
                }),
                Type::TVar(_) => None,
                Type::Ref(tr) => {
                    let params =
                        TypSlice::from_iter(tr.params.iter().map(|p| {
                            go(p, scope, erase_tvars).unwrap_or_else(|| p.clone())
                        }));
                    Some(Type::Ref(TypArc::new(tr.with_scope(scope.clone(), params))))
                }
                Type::Fn(ft) => ft
                    .cow_walk(|c| go(c, scope, erase_tvars))
                    .map(|f| Type::Fn(TypArc::new(f))),
                t => t.cow_children(&mut |c| go(c, scope, erase_tvars)),
            })
        }
        go(self, scope, erase_tvars).unwrap_or_else(|| self.clone())
    }

    /// Scope every `Type::Ref` under `scope`, leaving `Type::Param` as
    /// `Type::Param` without allocating `TVar` cells (used for `TypeDef`
    /// bodies, representations, and parameter bounds).
    pub fn scope_refs_params(&self, scope: &ModPath) -> Type {
        self.scope_refs_raw(scope, true)
    }

    /// Scope every `Type::Ref` under `scope` while leaving `Type::Param` and
    /// existing `Type::TVar` untouched, so written-annotation checks run before
    /// enclosing type variables are substituted.
    pub fn scope_refs_only(&self, scope: &ModPath) -> Type {
        self.scope_refs_raw(scope, false)
    }

    /// [`Self::scope_refs`] over `copies`, shared with the other parts of
    /// one type.
    #[doc(hidden)]
    pub fn scope_refs_with(
        &self,
        scope: &ModPath,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        let mut copies = Copies::Cells(copies, LPooled::take());
        self.scope_refs_int(Some(scope), &mut copies).unwrap_or_else(|| self.clone())
    }

    /// [`Self::scope_refs`] where same-named variables are one variable:
    /// a name `names` holds is that variable, and any other is copied once
    /// and goes into `names`. A nested fn type's own quantifiers are its own.
    pub fn scope_refs_named(
        &self,
        scope: &ModPath,
        names: &mut AHashMap<ArcStr, TVar>,
    ) -> Type {
        let mut copies = Copies::Names(names, LPooled::take());
        self.scope_refs_int(Some(scope), &mut copies).unwrap_or_else(|| self.clone())
    }

    /// [`Self::scope_refs_named`] where enclosing definitions' names may map to
    /// immutable `Type::Rigid` or instantiated `Type`s.
    pub fn scope_refs_scoped(
        &self,
        scope: &ModPath,
        names: &mut AHashMap<ArcStr, Type>,
    ) -> Type {
        let mut copies = Copies::Scoped(names, LPooled::take());
        self.scope_refs_int(Some(scope), &mut copies).unwrap_or_else(|| self.clone())
    }

    /// [`Self::scope_refs_named`] where the type's names stay as they
    /// were scoped.
    pub fn named_in(&self, names: &mut AHashMap<ArcStr, TVar>) -> Type {
        let mut copies = Copies::Names(names, LPooled::take());
        self.scope_refs_int(None, &mut copies).unwrap_or_else(|| self.clone())
    }

    /// `None` when no `Ref` or `TVar` is beneath; a `Ref` takes `scope`
    /// where there is one.
    pub(crate) fn scope_refs_int(
        &self,
        scope: Option<&ModPath>,
        copies: &mut Copies,
    ) -> Option<Type> {
        #[cfg(test)]
        super::fntyp::TVAR_WALK_STEPS.with(|c| c.set(c.get() + 1));
        ensure_sufficient(|| self.scope_refs_int_inner(scope, copies))
    }

    fn scope_refs_int_inner(
        &self,
        scope: Option<&ModPath>,
        copies: &mut Copies,
    ) -> Option<Type> {
        match self {
            Type::Param(name) => Some(copies.param(name)),
            Type::Rigid(_) | Type::Local(_) => None,
            Type::Scheme(sr) => {
                let addr = sr.slot_addr();
                if let Some(copy_t) = copies.get_by(addr, &sr.name) {
                    if let Type::TVar(copy) = &copy_t {
                        let met = match copies {
                            Copies::Names(_, met) | Copies::Scoped(_, met) => Some(met),
                            Copies::Cells(..) => None,
                        };
                        if let Some(met) = met
                            && met.insert(addr)
                        {
                            for c in sr.declared().iter() {
                                let c = c
                                    .scope_refs_int(scope, copies)
                                    .unwrap_or_else(|| c.clone());
                                copy.add_cell_constraint(c)
                            }
                        }
                    }
                    return Some(copy_t);
                }
                let fresh = TVar::empty_generic(sr.name.clone());
                copies.insert_by(addr, &sr.name, fresh.clone());
                if let Copies::Names(_, met) | Copies::Scoped(_, met) = copies {
                    met.insert(addr);
                }
                for c in sr.declared().iter() {
                    let c = c.scope_refs_int(scope, copies).unwrap_or_else(|| c.clone());
                    fresh.add_cell_constraint(c);
                }
                Some(Type::TVar(fresh))
            }
            Type::TVar(tv) => {
                if let Some(copy_t) = copies.get(tv) {
                    // a bound written at any occurrence of a name is the
                    // variable's
                    if let Type::TVar(copy) = &copy_t {
                        let met = match copies {
                            Copies::Names(_, met) | Copies::Scoped(_, met) => Some(met),
                            Copies::Cells(..) => None,
                        };
                        if let Some(met) = met
                            && met.insert(tv.cell_addr())
                            && !copy.same_cell(tv)
                        {
                            let cons = tv.cell_declared();
                            for c in cons.iter() {
                                let c = c
                                    .scope_refs_int(scope, copies)
                                    .unwrap_or_else(|| c.clone());
                                copy.add_cell_constraint(c)
                            }
                        }
                    }
                    return Some(copy_t);
                }
                let (bound, cons) = tv.peek(|cell| {
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.declared()),
                    )
                });
                let fresh = tv.fresh_copy();
                copies.insert(tv, fresh.clone());
                if let Copies::Names(_, met) | Copies::Scoped(_, met) = copies {
                    met.insert(tv.cell_addr());
                }
                if let Some(typ) = bound {
                    fresh.bind(typ.scope_refs_int(scope, copies).unwrap_or(typ))
                }
                // The re-minted cell keeps the conjunction (an annotated
                // bound lives only there).
                for c in cons.iter() {
                    let c = c.scope_refs_int(scope, copies).unwrap_or_else(|| c.clone());
                    fresh.add_cell_constraint(c);
                }
                Some(Type::TVar(fresh))
            }
            Type::Ref(tr) => {
                let params = TypSlice::from_iter(tr.params.iter().map(|t| {
                    t.scope_refs_int(scope, copies).unwrap_or_else(|| t.clone())
                }));
                let scope = scope.unwrap_or(&tr.scope).clone();
                Some(Type::Ref(TypArc::new(tr.with_scope(scope, params))))
            }
            Type::Fn(ft) => Some(Type::Fn(TypArc::new(ft.scope_refs_in(scope, copies)))),
            t => t.cow_children(&mut |c| c.scope_refs_int(scope, copies)),
        }
    }

    /// A unification view of this type with every `Any` leaf replaced
    /// by a throwaway TVar, sharing the existing cells so bindings made
    /// through the view land in the original. Select's arm typecheck
    /// unifies pattern predicates through it: `T.contains(Any)` is
    /// false, which would stop the walk at a `_` slot before later
    /// slots' binds narrowed.
    pub fn any_as_tvar(&self) -> Type {
        self.any_as_tvar_int().unwrap_or_else(|| self.clone())
    }

    /// `None` when no `Any` is beneath. `Ref`/`Abstract` params and
    /// `Fn` signatures are leaves: the select arm walk never descends
    /// them.
    fn any_as_tvar_int(&self) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::Any => Some(Type::empty_tvar()),
            Type::Ref(_) | Type::Fn(_) | Type::Abstract { .. } => None,
            t => t.cow_children(&mut |c| c.any_as_tvar_int()),
        })
    }
}

/// The declared quantifiers of `ft` bounded by constructor traits alone,
/// each with an element of its own ([`Type::apply_ctor_quantifiers`]).
fn ctor_quantifiers(ft: &FnType, env: &Env) -> LPooled<Vec<(ArcStr, Type)>> {
    let mut out: LPooled<Vec<(ArcStr, Type)>> = LPooled::take();
    if ft.quantifiers.is_empty() {
        return out;
    }
    let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    ft.collect_tvars(&mut named);
    for q in ft.quantifiers.iter() {
        if let Some(tv) = named.get(q) {
            let cons = tv.cell_above();
            if !tv.is_bound()
                && !cons.is_empty()
                && cons.iter().all(|c| Type::is_ctor_trait_bound(env, c))
            {
                out.push((
                    q.clone(),
                    Type::TVar(TVar::empty_generic(Type::elem_name(q))),
                ));
            }
        } else {
            let mut has_bound = false;
            let mut all_ctor = true;
            for (b_name, c) in ft.bounds.iter() {
                if b_name == q {
                    has_bound = true;
                    if !Type::is_ctor_trait_bound(env, c) {
                        all_ctor = false;
                        break;
                    }
                }
            }
            if has_bound && all_ctor {
                out.push((q.clone(), Type::Param(Type::elem_name(q))));
            }
        }
    }
    out
}
