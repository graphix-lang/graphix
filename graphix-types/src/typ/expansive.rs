//! Whether a typedef is expansive (Kennedy and Pierce): whether it
//! unfolds to infinitely many distinct applications. A parameter of one
//! definition flows into a parameter of a definition its body applies,
//! plainly (`'a` in `C<'a>`) or under a constructor (`C<Array<'a>>`).
//! A definition's unfolding is finite unless a parameter's flow returns
//! to it through a flow under a constructor (`type N<'a> = [`Nil,
//! `Cons('a, N<Array<'a>>)]`). An abstract type with a representation
//! is a definition too: a walk may look into it.
//!
//! An alias applied to a parameter in an argument (`T<Opt<'a>>` over
//! `type Opt<'a> = ['a, null]`) wraps nothing, yet as written it nests
//! at every unfolding. So a definition stores such an argument as the
//! alias's expansion ([`through_aliases`]), and every walk unfolds the
//! union written out. An alias that cannot be looked through where it
//! is applied stays as written and counts as a constructor.

use crate::{
    TypArc,
    env::Env,
    expr::ModPath,
    stack::ensure_sufficient,
    typ::{
        AbstractId, AppKey, Peeked, PinnedNodeSet, ResolvedRef, Type, TypeDefId, TypeRef,
    },
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use poolshark::local::LPooled;
use triomphe::Arc;

/// What [`expansive`] found of a definition.
pub(crate) enum Expansive {
    Regular,
    /// The parameter whose flow returns to it under a constructor.
    Grows(ArcStr),
    /// The parameter whose flow returns to it through nothing but
    /// applications of the alias named, which no walk looks through.
    Through(ArcStr, ModPath, Blind),
    /// The parameter whose declared bound reaches this typedef recursively.
    CyclicBound(ArcStr),
    /// A name the body reaches is not defined yet.
    Unknown,
}

/// Why an alias applied to a parameter is not looked through.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Blind {
    /// It is not defined above the definition that applies it.
    Late,
    /// A parameter of it has a bound, which only its application holds.
    Bounded,
}

/// What a flow passes through.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Wrap {
    Bare,
    Ctor,
    /// The alias at this index of [`Flow::blind`].
    Alias(usize),
}

impl Wrap {
    /// What a cycle through `self` and `other` passes through.
    fn and(self, other: Self) -> Self {
        match (self, other) {
            (Wrap::Ctor, _) | (_, Wrap::Ctor) => Wrap::Ctor,
            (Wrap::Bare, w) | (w, _) => w,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Key {
    Def(super::TypeDefId),
    Abstract(AbstractId),
}

type Params = Arc<[(ArcStr, Option<Type>)]>;
type DefRef = std::sync::Arc<ResolvedRef>;

/// A definition a walk reached. Its nodes are its parameters, from
/// `first`.
struct Def {
    first: usize,
    params: Params,
    body: Type,
    /// Where its verdict is kept; an abstract type's representation has
    /// none.
    named: Option<DefRef>,
}

struct Flow<'a> {
    env: &'a Env,
    index: LPooled<AHashMap<Key, usize>>,
    defs: LPooled<Vec<Def>>,
    /// Per node, `(to, through what)`.
    flows: LPooled<Vec<LPooled<Vec<(usize, Wrap)>>>>,
    blind: LPooled<Vec<(ModPath, Blind)>>,
    unknown: bool,
}

#[cfg(test)]
thread_local! {
    /// Definitions scanned, for the tests' count of a check's work.
    static SCANS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Alias bodies looked through.
    static LOOKS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

impl<'a> Flow<'a> {
    /// The walk from `def`, whatever is known of it already.
    fn from(env: &'a Env, def: &DefRef) -> Self {
        let mut flow = Flow {
            env,
            index: LPooled::take(),
            defs: LPooled::take(),
            flows: LPooled::take(),
            blind: LPooled::take(),
            unknown: false,
        };
        if let Type::Abstract { id, .. } = def.typ()
            && let Some(r) = env.abstract_reps.get(id)
            && r.params.len() == def.params().len()
        {
            flow.intern(Key::Abstract(*id), &r.params, &r.rep, Some(def));
        } else {
            flow.intern(Key::Def(def.def_key()), def.params(), def.typ(), Some(def));
        }
        let mut d = 0;
        while d < flow.defs.len() {
            flow.scan(d);
            d += 1;
        }
        flow
    }

    fn intern(
        &mut self,
        key: Key,
        params: &Params,
        body: &Type,
        named: Option<&DefRef>,
    ) -> usize {
        if let Some(i) = self.index.get(&key) {
            return *i;
        }
        let i = self.defs.len();
        self.defs.push(Def {
            first: self.flows.len(),
            params: params.clone(),
            body: body.clone(),
            named: named.cloned(),
        });
        self.flows.extend(params.iter().map(|_| LPooled::take()));
        self.index.insert(key, i);
        i
    }

    fn scan(&mut self, d: usize) {
        #[cfg(test)]
        SCANS.with(|n| n.set(n.get() + 1));
        let Def { params, body, .. } = &self.defs[d];
        let (params, body) = (params.clone(), body.clone());
        let formals: LPooled<Vec<ArcStr>> =
            params.iter().map(|(f, _)| f.clone()).collect();
        self.walk(d, &formals, &body);
        for (_, bound) in params.iter() {
            if let Some(bound) = bound {
                self.walk(d, &formals, bound);
            }
        }
    }

    /// Record the flows of `d`'s formals into the parameters of `c`,
    /// applied to `args`. A formal standing bare as a union's member flows
    /// plainly: a union flattens, so `T<['a, string]>` applied to itself
    /// is `T<['a, string]>` again.
    fn apply(&mut self, d: usize, formals: &[ArcStr], c: usize, args: &[Type]) {
        let Def { first, params, .. } = &self.defs[c];
        let (first, arity) = (*first, params.len());
        for (j, arg) in args.iter().enumerate().take(arity) {
            let members = match arg {
                Type::Set(ms) => &ms[..],
                arg => std::slice::from_ref(arg),
            };
            for m in members {
                let bare = bare_formal(m);
                let mut wrap = None;
                for (i, f) in formals.iter().enumerate() {
                    let through = match &bare {
                        Some(b) if b == f => Wrap::Bare,
                        _ if holds_formal(m, f) => {
                            *wrap.get_or_insert_with(|| self.wrap(formals, m))
                        }
                        _ => continue,
                    };
                    let from = self.defs[d].first + i;
                    self.flows[from].push((first + j, through));
                }
            }
        }
    }

    /// What the argument member `m`, which holds a formal and is none
    /// bare, wraps it in. A definition stores an alias it looked through
    /// as its expansion, so one that stands as written and wraps nothing
    /// was not defined where it was applied.
    fn wrap(&mut self, formals: &[ArcStr], m: &Type) -> Wrap {
        let Type::Ref(tr) = m else { return Wrap::Ctor };
        let (name, why) = match Aliases::new(self.env, formals).look(m) {
            Look::Wraps => return Wrap::Ctor,
            Look::Bare(_) => (tr.name.clone(), Blind::Late),
            Look::Blind(name, why) => (name, why),
        };
        self.blind.push((name, why));
        Wrap::Alias(self.blind.len() - 1)
    }

    fn walk(&mut self, d: usize, formals: &[ArcStr], t: &Type) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if let Some(b) = tv.binding() {
                    self.walk(d, formals, &b)
                }
            }
            Type::Ref(tr) => {
                if passes_formal(&tr.params, formals) {
                    match definition(tr, self.env) {
                        Named::Def(c) if c.regular.get().is_some() => (),
                        Named::Def(c) => {
                            let key = Key::Def(c.def_key());
                            let c = self.intern(key, c.params(), c.typ(), Some(&c));
                            self.apply(d, formals, c, &tr.params)
                        }
                        Named::Trait => (),
                        Named::Unknown => self.unknown = true,
                    }
                }
                for arg in tr.params.iter() {
                    self.walk(d, formals, arg)
                }
            }
            Type::Abstract { id, params } => {
                if passes_formal(params, formals) {
                    match self.env.abstract_reps.get(id) {
                        Some(r) => {
                            let (rp, rep) = (r.params.clone(), r.rep.clone());
                            let c = self.intern(Key::Abstract(*id), &rp, &rep, None);
                            self.apply(d, formals, c, params)
                        }
                        None => self.unknown = true,
                    }
                }
                for p in params.iter() {
                    self.walk(d, formals, p)
                }
            }
            t => t.for_each_child(&mut |c| self.walk(d, formals, c)),
        })
    }

    /// Per node, what the cycles of flows it lies on pass through
    /// (Tarjan's strongly connected components).
    fn growing(&self) -> LPooled<Vec<Wrap>> {
        let n = self.flows.len();
        let mut order: LPooled<Vec<usize>> = LPooled::take();
        order.resize(n, usize::MAX);
        let mut low: LPooled<Vec<usize>> = LPooled::take();
        low.resize(n, 0);
        let mut comp: LPooled<Vec<usize>> = LPooled::take();
        comp.resize(n, usize::MAX);
        let mut stack: LPooled<Vec<usize>> = LPooled::take();
        let mut work: LPooled<Vec<(usize, usize)>> = LPooled::take();
        let mut next = 0;
        for root in 0..n {
            if order[root] != usize::MAX {
                continue;
            }
            work.push((root, 0));
            while let Some((v, k)) = work.pop() {
                if k == 0 {
                    order[v] = next;
                    low[v] = next;
                    next += 1;
                    stack.push(v);
                }
                if let Some((w, _)) = self.flows[v].get(k).copied() {
                    work.push((v, k + 1));
                    if order[w] == usize::MAX {
                        work.push((w, 0));
                    } else if comp[w] == usize::MAX {
                        low[v] = low[v].min(order[w]);
                    }
                    continue;
                }
                if low[v] == order[v] {
                    while let Some(w) = stack.pop() {
                        comp[w] = v;
                        if w == v {
                            break;
                        }
                    }
                }
                if let Some((u, _)) = work.last() {
                    low[*u] = low[*u].min(low[v]);
                }
            }
        }
        let mut grows: LPooled<Vec<Wrap>> = LPooled::take();
        grows.resize(n, Wrap::Bare);
        for v in 0..n {
            for (w, through) in self.flows[v].iter() {
                if comp[*w] == comp[v] {
                    grows[comp[v]] = grows[comp[v]].and(*through)
                }
            }
        }
        (0..n).map(|v| grows[comp[v]]).collect()
    }
}

/// What a typedef applied to a parameter, standing as an argument or a
/// member of one, is to the flow of that parameter.
#[derive(Clone)]
enum Look {
    /// Its expansion, where every parameter stands bare in a union or not
    /// at all: the application adds members and wraps nothing.
    Bare(Type),
    /// Its expansion holds a parameter under a constructor.
    Wraps,
    /// The name that hides its expansion, and why.
    Blind(ModPath, Blind),
}

/// The alias applications over `formals` looked through so far.
struct Aliases<'a> {
    env: &'a Env,
    formals: &'a [ArcStr],
    /// The definitions being expanded: one met again is recursive.
    active: LPooled<Vec<super::TypeDefId>>,
    /// Each application looked through, held so its key stays its own.
    seen: LPooled<AHashMap<AppKey, (Type, Look)>>,
}

impl<'a> Aliases<'a> {
    fn new(env: &'a Env, formals: &'a [ArcStr]) -> Self {
        Aliases { env, formals, active: LPooled::take(), seen: LPooled::take() }
    }

    fn holds(&self, t: &Type) -> bool {
        self.formals.iter().any(|f| holds_formal(t, f))
    }

    fn look(&mut self, t: &Type) -> Look {
        ensure_sufficient(|| match t {
            Type::Param(_) => Look::Bare(t.clone()),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.look(&b),
                None => Look::Bare(t.clone()),
            },
            Type::Set(ms) => {
                let mut members: LPooled<Vec<Type>> = LPooled::take();
                let mut blind = None;
                for m in ms.iter() {
                    match self.look(m) {
                        Look::Bare(t) => members.push(t),
                        Look::Wraps => return Look::Wraps,
                        hidden => blind = blind.or(Some(hidden)),
                    }
                }
                blind.unwrap_or_else(|| Look::Bare(Type::flatten_set(members.drain(..))))
            }
            t if !self.holds(t) => Look::Bare(t.clone()),
            Type::Ref(tr) => self.expand(t, tr),
            _ => Look::Wraps,
        })
    }

    fn expand(&mut self, t: &Type, tr: &TypeRef) -> Look {
        let def = match definition(tr, self.env) {
            Named::Def(def) => def,
            Named::Trait => return Look::Wraps,
            Named::Unknown => return Look::Blind(tr.name.clone(), Blind::Late),
        };
        let key = def.def_key();
        if self.active.contains(&key) {
            return Look::Wraps;
        }
        if def.params().iter().any(|(_, bound)| bound.is_some()) {
            return Look::Blind(tr.name.clone(), Blind::Bounded);
        }
        let app = tr.app_key(key);
        if let Some((_, found)) = self.seen.get(&app) {
            return found.clone();
        }
        let found = self.expansion(&def, &tr.params);
        self.seen.insert(app, (t.clone(), found.clone()));
        found
    }

    /// `def`'s body over `args`, each looked through before the body is:
    /// an alias in an argument is not the body naming itself.
    fn expansion(&mut self, def: &ResolvedRef, args: &[Type]) -> Look {
        #[cfg(test)]
        LOOKS.with(|n| n.set(n.get() + 1));
        let mut bare: LPooled<Vec<Type>> = LPooled::take();
        for arg in args {
            match self.look(arg) {
                Look::Bare(t) => bare.push(t),
                hidden => return hidden,
            }
        }
        let Some(known) = def.bindings(&bare) else { return Look::Wraps };
        self.active.push(def.def_key());
        let found = self.look(&def.typ().replace_tvars(&known));
        self.active.pop();
        found
    }

    /// Whether an application of `tr` in the body of the typedef `name`
    /// may unfold back to that body: `tr` names it, or something not
    /// defined yet, or a definition no walk has closed.
    fn may_return(&self, name: &str, tr: &TypeRef) -> bool {
        match definition(tr, self.env) {
            Named::Def(c) => c.regular.get().is_none() || tr.name == [name],
            Named::Trait => false,
            Named::Unknown => true,
        }
    }

    fn arg(&mut self, name: &str, arg: &Type) -> Option<Type> {
        let mut member = |m: &Type| match m {
            Type::Ref(_) if self.holds(m) => match self.look(m) {
                Look::Bare(t) => Some(t),
                Look::Wraps | Look::Blind(..) => self.stored(name, m),
            },
            m => self.stored(name, m),
        };
        match arg {
            Type::Set(ms) => Type::cow_slice::<_, LPooled<Vec<_>>>(ms, member)
                .map(|mut ms| Type::flatten_set(ms.drain(..))),
            arg => member(arg),
        }
    }

    fn stored(&mut self, name: &str, t: &Type) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::Ref(tr)
                if passes_formal(&tr.params, self.formals)
                    && self.may_return(name, tr) =>
            {
                Type::cow_slice(&tr.params, |a| self.arg(name, a))
                    .map(|params| Type::Ref(TypArc::new(tr.with_params(params))))
            }
            Type::Abstract { id, params }
                if passes_formal(params, self.formals)
                    && self.env.abstract_reps.get(id).is_some() =>
            {
                Type::cow_slice(params, |a| self.arg(name, a))
                    .map(|params| Type::Abstract { id: *id, params })
            }
            t => t.cow_children(&mut |c| self.stored(name, c)),
        })
    }
}

/// `body`, the body or the representation of the typedef `name` over
/// `params`, as its definition stores it, when that is not as written:
/// in each application that may unfold back to the body, an argument
/// that applies an alias to a parameter is the alias's expansion, where
/// that leaves every parameter bare in a union. The alias is one defined
/// already, so the definition's own unfolding never nests it.
pub(crate) fn through_aliases(
    env: &Env,
    name: &str,
    params: &Params,
    body: &Type,
) -> Option<Type> {
    if params.is_empty() {
        return None;
    }
    let formals: LPooled<Vec<ArcStr>> = params.iter().map(|(f, _)| f.clone()).collect();
    Aliases::new(env, &formals).stored(name, body)
}

pub(super) enum Named {
    Def(DefRef),
    Trait,
    Unknown,
}

pub(super) fn definition(tr: &TypeRef, env: &Env) -> Named {
    match tr.peek_target(env) {
        Peeked::Def(d) => Named::Def(d),
        Peeked::Trait(_) => Named::Trait,
        Peeked::Dead(_) | Peeked::Unresolved => Named::Unknown,
    }
}

/// The formal `arg` is, when it is one bare.
fn bare_formal(arg: &Type) -> Option<ArcStr> {
    match arg {
        Type::Param(name) => Some(name.clone()),
        Type::TVar(tv) => match tv.binding() {
            Some(b) => bare_formal(&b),
            None => Some(tv.name.clone()),
        },
        _ => None,
    }
}

/// Whether `args` hold one of `formals`: only then does the application
/// take a flow, and only then does what it names matter.
fn passes_formal(args: &[Type], formals: &[ArcStr]) -> bool {
    args.iter().any(|a| formals.iter().any(|f| holds_formal(a, f)))
}

pub(super) fn holds_formal(t: &Type, f: &ArcStr) -> bool {
    ensure_sufficient(|| match t {
        Type::Param(name) => name == f,
        Type::TVar(tv) => match tv.binding() {
            Some(b) => holds_formal(&b, f),
            None => &tv.name == f,
        },
        t => {
            let mut found = false;
            t.for_each_child(&mut |c| found = found || holds_formal(c, f));
            found
        }
    })
}

/// Whether `def` is expansive: one of its parameters flows back into
/// itself through a flow under a constructor, in its own body or through
/// the definitions it reaches. A walk that meets no undefined name
/// settles every definition it reached whose parameters do not grow: each
/// one's own walk is a part of this one.
/// Whether any parameter bound of `def` reaches `def` itself (through typedef
/// bodies, other typedef parameter bounds, or abstract representations).
fn cyclic_param_bound(env: &Env, def: &DefRef) -> Option<Result<ArcStr, ()>> {
    struct Walk<'a> {
        env: &'a Env,
        target_def: TypeDefId,
        target_abs: Option<AbstractId>,
        seen_defs: LPooled<AHashSet<Key>>,
        seen_nodes: PinnedNodeSet,
        unknown: bool,
    }
    impl Walk<'_> {
        fn reaches(&mut self, t: &Type) -> bool {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => self.reaches(&b),
                    None => false,
                },
                Type::Ref(tr) => {
                    if tr.params.iter().any(|p| self.reaches(p)) {
                        return true;
                    }
                    match definition(tr, self.env) {
                        Named::Def(d) => {
                            let id = d.def_key();
                            if id == self.target_def {
                                return true;
                            }
                            if !self.seen_defs.insert(Key::Def(id)) {
                                return false;
                            }
                            for (_, b) in d.params().iter() {
                                if let Some(b) = b
                                    && self.reaches(b)
                                {
                                    return true;
                                }
                            }
                            self.reaches(d.typ())
                        }
                        Named::Trait => false,
                        Named::Unknown => {
                            self.unknown = true;
                            false
                        }
                    }
                }
                Type::Abstract { id, params } => {
                    if self.target_abs == Some(*id) {
                        return true;
                    }
                    if params.iter().any(|p| self.reaches(p)) {
                        return true;
                    }
                    if let Some(r) = self.env.abstract_reps.get(id)
                        && self.seen_defs.insert(Key::Abstract(*id))
                    {
                        for (_, b) in r.params.iter() {
                            if let Some(b) = b
                                && self.reaches(b)
                            {
                                return true;
                            }
                        }
                        return self.reaches(&r.rep);
                    }
                    false
                }
                t => {
                    if !self.seen_nodes.visit_part(t) {
                        return false;
                    }
                    let mut found = false;
                    t.for_each_child(&mut |c| {
                        if !found {
                            found = self.reaches(c);
                        }
                    });
                    found
                }
            })
        }
    }
    let target_abs = match def.typ() {
        Type::Abstract { id, .. } => Some(*id),
        _ => None,
    };
    let mut unknown = false;
    for (name, bound) in def.params().iter() {
        let Some(bound) = bound else { continue };
        let mut walk = Walk {
            env,
            target_def: def.def_key(),
            target_abs,
            seen_defs: LPooled::take(),
            seen_nodes: PinnedNodeSet::new(),
            unknown: false,
        };
        if walk.reaches(bound) {
            return Some(Ok(name.clone()));
        }
        unknown |= walk.unknown;
    }
    unknown.then_some(Err(()))
}

pub(crate) fn expansive(env: &Env, def: &DefRef) -> Expansive {
    // CR claude for claude: [bug/medium] `regular` may have been set by the walk of
    // another definition that applies this one, and that walk judges growth alone.
    // Returning here then skips `cyclic_param_bound`, so whether a typedef that reaches
    // itself through a parameter's bound is refused depends on the order its block
    // declares the types in. ``type D<'a, 'b: P<i64>> = `X('a, 'b); type P<'p> = [i64,
    // `C(D<'p, i64>)];`` is accepted, and the same two declarations swapped are refused
    // with "names itself in the bound of 'b", though a list's declarations are in force
    // throughout it. Judging the bound before this shortcut is not enough.
    // `Env::check_typedef_guard` (env/typedefs.rs) reads the same mark, and
    // `recheck_pending_typedefs` (graphix-compiler/src/input.rs) then forgets the
    // deferred definition without calling this function again. Give the bound's verdict
    // a mark of its own that only the definition's own walk sets, read it in both
    // places, and pin every order. probe:
    // design/review-2026-12-26/repro/t-typ-mod-cyclic-bound-order.sh (t-typ-mod-03)
    if def.params().is_empty() || def.regular.get().is_some() {
        return Expansive::Regular;
    }
    let bound_unknown = match cyclic_param_bound(env, def) {
        Some(Ok(tv)) => return Expansive::CyclicBound(tv),
        Some(Err(())) => true,
        None => false,
    };
    let flow = Flow::from(env, def);
    let growing = flow.growing();
    let grows = |d: &Def| {
        growing[d.first..d.first + d.params.len()].iter().any(|g| *g != Wrap::Bare)
    };
    let own = def.params().iter().zip(&growing[..]);
    if let Some(((tv, _), _)) = own.clone().find(|(_, g)| **g == Wrap::Ctor) {
        return Expansive::Grows(tv.clone());
    }
    for ((tv, _), g) in own {
        if let Wrap::Alias(i) = g {
            let (alias, why) = &flow.blind[*i];
            return Expansive::Through(tv.clone(), alias.clone(), *why);
        }
    }
    if flow.unknown || bound_unknown {
        return Expansive::Unknown;
    }
    if !flow.index.keys().any(|k| matches!(k, Key::Abstract(_))) {
        for d in flow.defs.iter().filter(|d| !grows(d)) {
            if let Some(named) = &d.named {
                let _ = named.regular.set(());
            }
        }
    }
    Expansive::Regular
}

#[cfg(test)]
#[path = "expansive_test.rs"]
mod test;
