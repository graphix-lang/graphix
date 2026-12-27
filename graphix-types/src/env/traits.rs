use super::{Env, Lexical, LoadToken, Map, in_scope, same_origin, scope_is_under};
use crate::{
    BindId, SourcePosition, TypArc, TypSlice,
    expr::{ModPath, Origin},
    reference::Lives,
    typ::{
        AbstractId, CoreTrait, FnType, ResolvedRef, SchemeRef, TraitId, Type, TypeDefId,
    },
};
use ahash::AHashMap;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use netidx_derive::Pack;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

impl crate::tracked::SameValue for TraitMethodRef {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

impl crate::tracked::SameValue for TraitId {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

/// A declared trait: its identity, declaring scope and methods. Lives
/// in the global [`Env::trait_defs`]; an interface's declaration and
/// the implementation's re-declaration mint the same id.
#[derive(Debug, Clone)]
pub struct TraitDef {
    pub id: TraitId,
    pub name: ArcStr,
    /// The declaring module scope.
    pub scope: ModPath,
    /// `scope::Name` — the trait's own module-like scope, where its
    /// method dispatchers are bound (`Trait::method`, `use Trait::*`).
    pub path: ModPath,
    pub methods: Arc<[TraitMethodDef]>,
    /// The binding at `path::`[`TraitDef::ANCHOR`] that stands for this
    /// declaration, which a trait with no method has no dispatcher to do.
    pub anchor: BindId,
    /// A constructor trait: every signature applies `self` (`self<'a>`),
    /// so an impl head names a constructor (`Array<'_>`) and a call
    /// selects by the receiver's outermost form. A trait is one where a
    /// supertrait is.
    pub hole: bool,
    /// The traits written after its name's `:`: a type that implements
    /// this trait implements each, so a variable this trait bounds is
    /// used where one of them is asked for ([`Env::trait_extends`]).
    pub supers: Arc<[TraitId]>,
    /// `#[sealed]`: only the trait's own package implements it, for any
    /// target, so what holds it is a closed set its author chose.
    pub sealed: bool,
    pub doc: Option<ArcStr>,
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
}

impl TraitDef {
    /// The name of a declaration's [`TraitDef::anchor`] under its path.
    pub const ANCHOR: &'static str = "#decl";

    /// The bindings this declaration mints: its methods' dispatchers and
    /// its anchor.
    pub fn dispatchers(&self) -> impl Iterator<Item = BindId> + '_ {
        self.methods.iter().map(|m| m.dispatcher).chain(std::iter::once(self.anchor))
    }

    /// The first method that takes `self` beyond its receiver, in another
    /// parameter's type, in the bound of a variable its signature holds, or
    /// where its result takes a value of it in (under a function's
    /// parameter, behind a writable reference): a union cannot implement
    /// such a trait, since a call narrows only the receiver.
    pub fn self_beyond_receiver(&self, env: &Env) -> Option<&TraitMethodDef> {
        self.methods.iter().find(|m| {
            m.typ
                .args
                .iter()
                .enumerate()
                .any(|(i, a)| Some(i) != m.self_index && a.typ.mentions_self())
                || m.typ.vargs.as_ref().is_some_and(|t| t.mentions_self())
                || m.typ.bound_mentions_self()
                || m.typ.rtype.mentions_self_taken_in(env)
                || m.typ.throws.mentions_self_taken_in(env)
        })
    }
}

#[derive(Debug, Clone, Pack)]
#[pack(unwrapped)]
pub struct TraitMethodDef {
    pub name: ArcStr,
    /// The declared signature with the receiver `self` constrained by
    /// the trait: `fn<self: Trait>(self, ..) -> T`.
    pub typ: TypArc<FnType>,
    /// Index of the `self` parameter in `typ.args`; `None` when `self` is
    /// only the result.
    pub self_index: Option<usize>,
    /// The definition assertions every body of the method carries, an
    /// implementation's and the default's (`pure`, `sync`).
    pub requires: Arc<[ArcStr]>,
    /// The dispatcher binding at `path::name`, resolved to an
    /// implementation by the self argument's type.
    pub dispatcher: BindId,
    /// The default body's binding, when the method has one and the
    /// declaring implementation has compiled it.
    pub default: Option<BindId>,
}

/// A method as [`Env::deftrait`] declares it.
pub struct TraitMethodSig {
    pub name: ArcStr,
    pub pos: SourcePosition,
    pub typ: TypArc<FnType>,
    pub self_index: Option<usize>,
    pub requires: Arc<[ArcStr]>,
}

/// Which trait method a dispatcher binding stands for
/// ([`Env::trait_methods`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Pack)]
#[pack(unwrapped)]
pub struct TraitMethodRef {
    pub trait_id: TraitId,
    pub index: usize,
}

/// One `impl Trait for Target` ([`Env::impls`], global).
#[derive(Debug, Clone)]
pub struct ImplDef {
    pub trait_id: TraitId,
    /// Anchor binding of the [`TraitDef`] declaration this impl belongs to,
    /// isolating impls across delete-and-redeclare of a trait at the same path.
    pub trait_anchor: BindId,
    /// The target type, scoped; may mention `params`.
    pub target: Type,
    /// The head's declared type variables (`impl<'a: C> T for P<'a>`),
    /// sealed into the target's `SchemeGraph`. Lookup instantiates them fresh
    /// and unifies the head with the use site's type.
    pub params: Arc<[SchemeRef]>,
    /// The scope whose bindings are the implementation's methods.
    pub scope: ModPath,
    /// Method name → the binding a resolved call references.
    pub methods: Map<CompactString, BindId>,
    /// From an interface declaration (`impl T for X;`): its method
    /// bindings were minted by the signature and the implementation's
    /// methods proxy to them.
    pub declared: bool,
    /// The dynamic module load that registered this impl, if any:
    /// non-core impls of a load are visible only inside that load.
    pub load: Option<Arc<LoadToken>>,
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
}

impl TraitDef {
    /// One declaration, whether or not both sides were decoded from an
    /// image (an image carries a def by value): its dispatchers are
    /// minted per declaration.
    pub(crate) fn same_definition(&self, other: &TraitDef) -> bool {
        self.id == other.id
            && self.pos == other.pos
            && self.supers == other.supers
            && self.sealed == other.sealed
            && self.dispatchers().eq(other.dispatchers())
    }
}

impl ImplDef {
    /// One implementation, whether or not both sides were decoded from
    /// an image: its scope is its own block, or, declared by an
    /// interface, a block every load names alike, so its load's.
    pub fn same_definition(&self, other: &ImplDef) -> bool {
        self.trait_id == other.trait_id
            && self.trait_anchor == other.trait_anchor
            && self.scope == other.scope
            && self.declared == other.declared
            && self.pos == other.pos
            && same_origin(&self.ori, &other.ori)
    }
}

/// A trait declaration deleted while a function value named one of its
/// dispatchers, as the registries held it then, for the view that names
/// those dispatchers ([`Env::kept_trait`]). It goes with the last of them.
#[derive(Debug)]
pub struct KeptTrait {
    /// The record, with the defaults its implementation compiled.
    def: Arc<TraitDef>,
    /// The impl entries the registry held for the record.
    impls: SmallVec<[Arc<ImplDef>; 2]>,
    /// The typedefs the signatures and the heads name, which a
    /// resolution cell holds only weakly.
    _named: Vec<std::sync::Arc<ResolvedRef>>,
}

impl KeptTrait {
    fn new(def: Arc<TraitDef>, impls: SmallVec<[Arc<ImplDef>; 2]>) -> Self {
        let mut cells = crate::typ::PinnedNodeSet::new();
        let mut defs: LPooled<AHashMap<usize, std::sync::Arc<ResolvedRef>>> =
            LPooled::take();
        for m in def.methods.iter() {
            Type::Fn(m.typ.clone()).named_defs(&mut cells, &mut defs)
        }
        for im in impls.iter() {
            im.target.named_defs(&mut cells, &mut defs);
            for sr in im.params.iter() {
                Type::Scheme(sr.clone()).named_defs(&mut cells, &mut defs)
            }
        }
        let _named = defs.drain().map(|(_, d)| d).collect();
        Self { def, impls, _named }
    }

    /// The bindings a call through one of the dispatchers reaches: the
    /// defaults and the impls' methods.
    fn reached(&self) -> impl Iterator<Item = BindId> {
        let defaults = self.def.methods.iter().filter_map(|m| m.default);
        let methods = self.impls.iter().flat_map(|im| im.methods.into_iter());
        defaults.chain(methods.map(|(_, id)| *id))
    }
}

/// An impl entry given back while its trait's declaration stood, as the
/// registry held it, for the views that name its method bindings
/// ([`Env::keep_impl`]). It goes with the last of them.
#[derive(Debug)]
pub struct KeptImpl {
    im: Arc<ImplDef>,
    /// The typedefs the head names, which a resolution cell holds only
    /// weakly.
    _named: Vec<std::sync::Arc<ResolvedRef>>,
}

impl KeptImpl {
    fn new(im: Arc<ImplDef>) -> Self {
        let mut cells = crate::typ::PinnedNodeSet::new();
        let mut defs: LPooled<AHashMap<usize, std::sync::Arc<ResolvedRef>>> =
            LPooled::take();
        im.target.named_defs(&mut cells, &mut defs);
        for sr in im.params.iter() {
            Type::Scheme(sr.clone()).named_defs(&mut cells, &mut defs)
        }
        let _named = defs.drain().map(|(_, d)| d).collect();
        Self { im, _named }
    }

    /// Whether `view` names this entry, kept under its method binding
    /// `id`: by its bindings at the entry's scope or by [`Lexical::kept`].
    fn named_by(&self, id: &BindId, view: &Lexical) -> bool {
        let names = |b: &Map<CompactString, BindId>| {
            self.im.methods.into_iter().any(|(n, id)| b.get(n) == Some(id))
        };
        view.kept.as_ref().is_some_and(|k| k.contains(id))
            || view.binds.get(&self.im.scope).is_some_and(names)
    }
}

/// The kept impl entries a view names, each by its scope and the method
/// binding that keys it: what [`Env::name_kept_impls`] reads of a
/// caller's view, held by a call site that binds its callee later.
#[derive(Clone, Debug)]
pub struct KeptView(Box<[(ModPath, BindId)]>);

impl KeptView {
    /// Name these entries in `view`, a definition's, as
    /// [`Env::name_kept_impls`] does for the view they were read from.
    pub fn name_in(&self, view: &mut Lexical) {
        name_kept(self.0.iter().map(|(scope, id)| (scope, *id)), view)
    }
}

fn name_kept<'a>(named: impl Iterator<Item = (&'a ModPath, BindId)>, view: &mut Lexical) {
    for (scope, id) in named {
        if view.binds.get(scope).is_none() {
            Arc::make_mut(view.kept.get_or_insert_default()).insert_cow(id);
        }
    }
}

impl Env {
    /// Keep the trait `tid` nameable where it is declared: a dynamic
    /// module implements the traits its interface declares impls of.
    pub fn grant_trait(&mut self, tid: TraitId) {
        if let Some(d) = self.trait_defs.get(&tid) {
            let (scope, name) = (d.scope.clone(), CompactString::from(d.name.as_str()));
            self.keep_module_path(&scope, true);
            self.lexical.traits.get_or_default_cow(scope).insert_cow(name, tid);
        }
    }

    /// Declare trait `name` in `scope`: one dispatcher per method at
    /// `scope::name::method`, recorded in `trait_methods`, and the
    /// definition registered globally. The first registration of an
    /// identity is the definition of record.
    pub fn deftrait(
        &mut self,
        scope: &ModPath,
        name: &ArcStr,
        supers: &[TraitId],
        sealed: bool,
        methods: impl Iterator<Item = TraitMethodSig>,
        doc: Option<ArcStr>,
        pos: SourcePosition,
        ori: Arc<Origin>,
    ) -> Result<Arc<TraitDef>> {
        if self.lexical.traits.get(scope).and_then(|m| m.get(name.as_str())).is_some() {
            bail!("trait {name} is already defined {}", in_scope(scope))
        }
        if self.lexical.typedefs.get(scope).and_then(|m| m.get(name.as_str())).is_some() {
            bail!("{name} is already defined as a type {}", in_scope(scope))
        }
        let base = TraitId::of(scope, name);
        let id = if CoreTrait::of_id(base).is_some() {
            base
        } else {
            let epoch = self.trait_gens.get(&base).copied().unwrap_or(0);
            TraitId::of_gen(scope, name, epoch)
        };
        let path = ModPath(scope.append(name));
        if self.lexical.modules.contains(&path) {
            bail!("{name} is already defined as a module {}", in_scope(scope))
        }
        let mut defs: LPooled<Vec<TraitMethodDef>> = LPooled::take();
        let (mut applied, mut bare) = (false, false);
        for sup in supers {
            if *sup == id || self.trait_extends(*sup, id) {
                bail!("trait {name}: supertrait cycle")
            }
            let Some(sup) = self.trait_def(*sup) else {
                bail!("trait {name}: a supertrait of it is not declared")
            };
            match sup.hole {
                true => applied = true,
                // a trait with no method, and none above it, spells no receiver
                false => bare |= !sup.methods.is_empty() || !sup.supers.is_empty(),
            }
        }
        if applied && bare {
            bail!(
                "trait {name}: one of its supertraits takes `self` as a type \
                 constructor (`self<'a>`) and another as a type; a trait's receiver \
                 is one of the two"
            )
        }
        self.lexical.modules.insert_cow(path.clone());
        for TraitMethodSig { name: mname, pos: mpos, typ, self_index, requires } in
            methods
        {
            Type::Fn(typ.clone()).self_shape(&mut applied, &mut bare);
            if applied && bare {
                bail!(
                    "trait {name}: `self` is a type constructor (`self<'a>`) in one \
                     signature and a type in another; a trait spells its receiver one \
                     way throughout, as its supertraits do"
                )
            }
            let bind = self.bind_variable(
                &path,
                &mname,
                Type::Fn(typ.clone()),
                mpos,
                ori.clone(),
            );
            let dispatcher = bind.id;
            let index = defs.len();
            self.trait_methods.insert(dispatcher, TraitMethodRef { trait_id: id, index });
            self.poly_binds.insert(dispatcher);
            defs.push(TraitMethodDef {
                name: mname,
                typ,
                self_index,
                requires,
                dispatcher,
                default: None,
            });
        }
        let anchor = self
            .bind_variable(
                &path,
                TraitDef::ANCHOR,
                Type::Bottom,
                pos.clone(),
                ori.clone(),
            )
            .id;
        self.trait_anchors.insert(anchor, id);
        let def = Arc::new(TraitDef {
            id,
            name: name.clone(),
            scope: scope.clone(),
            path,
            methods: Arc::from_iter(defs.drain(..)),
            anchor,
            hole: applied,
            supers: Arc::from_iter(supers.iter().copied()),
            sealed,
            doc,
            pos,
            ori,
        });
        self.lexical
            .traits
            .get_or_default_cow(scope.clone())
            .insert_cow(name.as_str().into(), id);
        // A re-declaration contributes only its default bodies.
        if self.trait_defs.get(&id).is_none() {
            self.trait_defs.insert(id, def.clone());
        }
        Ok(def)
    }

    /// Whether a type that implements `sub` implements `sup`: they are
    /// one trait, or `sup` is a supertrait of `sub` at some depth.
    pub fn trait_extends(&self, sub: TraitId, sup: TraitId) -> bool {
        if sub == sup {
            return true;
        }
        let mut visited: LPooled<IntSet<TraitId>> = LPooled::take();
        let mut stack: LPooled<Vec<TraitId>> = LPooled::take();
        visited.insert(sub);
        stack.push(sub);
        while let Some(cur) = stack.pop() {
            let Some(def) = self.trait_def(cur) else { continue };
            for &s in def.supers.iter() {
                if s == sup {
                    return true;
                }
                if visited.insert(s) {
                    stack.push(s);
                }
            }
        }
        false
    }

    /// Record the compiled default-method bindings of trait `id` on
    /// its definition of record. Returns that definition.
    pub fn set_trait_defaults(
        &mut self,
        id: TraitId,
        defaults: impl Iterator<Item = (CompactString, BindId)>,
    ) -> Arc<TraitDef> {
        let mut by_name: LPooled<AHashMap<CompactString, BindId>> = LPooled::take();
        for (n, b) in defaults {
            by_name.insert(n, b);
        }
        let cur =
            self.trait_defs.get(&id).expect("set_trait_defaults on an unknown trait");
        let methods: Arc<[TraitMethodDef]> =
            Arc::from_iter(cur.methods.iter().map(|m| {
                let default = by_name.get(m.name.as_str()).copied().or(m.default);
                TraitMethodDef { default, ..m.clone() }
            }));
        let def = Arc::new(TraitDef { methods, ..(**cur).clone() });
        self.trait_defs.insert(id, def.clone());
        def
    }

    /// Resolve any forward-referenced typedefs in trait `id`'s method
    /// signatures, apply their parameter bounds, and re-seal each method
    /// signature and its dispatcher binding.
    pub fn finalize_trait_methods(&mut self, id: TraitId) -> Result<Arc<TraitDef>> {
        let Some(cur) = self.trait_defs.get(&id).cloned() else {
            bail!("unknown trait {id:?}");
        };
        let mut new_methods: LPooled<Vec<TraitMethodDef>> = LPooled::take();
        let mut changed = false;
        for m in cur.methods.iter() {
            let t = Type::Fn(m.typ.clone());
            let mut needs = false;
            t.for_each_written_name(&mut |tr| {
                if !tr.params.is_empty() {
                    needs = true;
                }
            });
            t.seed_refs(self);
            if !needs {
                new_methods.push(m.clone());
                continue;
            }
            let sealed = crate::typ::bounds::scoped(|| -> Result<Type> {
                let opened = t.reset_tvars();
                opened.seed_refs(self);
                let mut res = Ok(());
                opened.for_each_written_name(&mut |tr| {
                    if res.is_ok() {
                        res = tr.check_application(self);
                    }
                });
                res?;
                Ok(crate::typ::SchemeGraph::seal_declared(&opened))
            })?;
            let Type::Fn(ft) = &sealed else {
                unreachable!("a sealed function type is a function type");
            };
            self.retype(m.dispatcher, sealed.clone());
            new_methods.push(TraitMethodDef { typ: ft.clone(), ..m.clone() });
            changed = true;
        }
        if !changed {
            return Ok(cur);
        }
        let def = Arc::new(TraitDef {
            methods: Arc::from_iter(new_methods.drain(..)),
            ..(*cur).clone()
        });
        self.trait_defs.insert(id, def.clone());
        Ok(def)
    }

    /// Take the declaration `def` out of scope and out of the record.
    /// Its dispatchers stay bound: whoever deletes the declaration
    /// decides whether a value still names them.
    pub fn undeftrait(&mut self, def: &Arc<TraitDef>) {
        if let Some(m) = self.lexical.traits.get_mut_cow(&def.scope) {
            m.remove_cow(&CompactString::from(def.name.as_str()));
            if m.len() == 0 {
                self.lexical.traits.remove_cow(&def.scope);
            }
        }
        self.lexical.modules.remove_cow(&def.path);
        self.unrecord_trait(def)
    }

    /// Give the definition of record back where `def` is it, so another
    /// declaration of the trait registers as the first did.
    pub fn unrecord_trait(&mut self, def: &Arc<TraitDef>) {
        if self.trait_defs.get(&def.id).is_some_and(|d| d.same_definition(def)) {
            self.trait_defs.remove(&def.id);
            self.impls.remove(&def.id);
            let base = TraitId::of(&def.scope, &def.name);
            if CoreTrait::of_id(base).is_none() {
                let next =
                    self.trait_gens.get(&base).copied().unwrap_or(0).wrapping_add(1);
                self.trait_gens.insert(base, next);
            }
        }
    }

    /// The trait `id` as this view sees it: a deleted declaration it
    /// names, else the definition of record.
    pub fn trait_def(&self, id: TraitId) -> Option<Arc<TraitDef>> {
        self.kept_trait(id)
            .map(|k| k.def.clone())
            .or_else(|| self.trait_defs.get(&id).cloned())
    }

    /// The dispatchers of the traits the signature `ft` names as a
    /// bound ([`Type::named_traits`]): a function whose types name a
    /// trait names them, and a declaration deleted while one does is kept
    /// for it ([`Self::keep_trait`]).
    pub fn bound_dispatchers(&self, ft: &FnType, f: &mut impl FnMut(BindId)) {
        let mut cells = crate::typ::PinnedNodeSet::new();
        let mut ids: SmallVec<[TraitId; 2]> = SmallVec::new();
        ft.for_each_type(&mut |t| t.named_traits(&mut cells, &mut ids));
        for id in ids {
            if let Some(def) = self.trait_def(id) {
                let anchor = self
                    .lexical
                    .binds
                    .get(&def.path)
                    .and_then(|b| b.get(TraitDef::ANCHOR))
                    .copied()
                    .filter(|a| self.trait_anchors.get(a) == Some(&id))
                    .unwrap_or(def.anchor);
                f(anchor)
            }
        }
    }

    /// The trait the binding `id`, named `name`, is a dispatcher or the
    /// anchor of.
    pub fn trait_of_binding(&self, id: BindId, name: &str) -> Option<TraitId> {
        match self.trait_methods.get(&id) {
            Some(r) => Some(r.trait_id),
            None if name == TraitDef::ANCHOR => self
                .trait_anchors
                .get(&id)
                .copied()
                .or_else(|| self.kept_traits.get(&id).map(|k| k.def.id))
                .or_else(|| {
                    self.trait_defs
                        .iter()
                        .find(|(_, d)| d.anchor == id)
                        .map(|(tid, _)| *tid)
                }),
            None => None,
        }
    }

    /// The method bindings of the registered impls of `trait_id` that
    /// `view` names under their own scope, for impls of blocks and
    /// modules a definition at `at` is inside: what a function value
    /// that dispatches through the trait names, for the entry
    /// [`Self::keep_impl`] keeps once the impl is given back.
    pub fn impl_bindings(
        &self,
        trait_id: TraitId,
        view: &Lexical,
        at: &ModPath,
        f: &mut impl FnMut(&ModPath, &CompactString),
    ) {
        let Some(list) = self.impls.get(&trait_id) else { return };
        for im in list.iter() {
            let up = Path::dirname(&im.scope.0).unwrap_or("/");
            let Some(binds) = view.binds.get(&im.scope) else { continue };
            if scope_is_under(&at.0, up) {
                for (n, id) in im.methods.into_iter() {
                    if binds.get(n) == Some(id) {
                        f(&im.scope, n)
                    }
                }
            }
        }
    }

    /// The deleted declaration of the trait `id`, when function values still
    /// keep it alive. Each redeclaration gets its own `TraitId`, so `id` names
    /// that declaration uniquely from any caller's view.
    fn kept_trait(&self, id: TraitId) -> Option<&Arc<KeptTrait>> {
        if self.kept_traits.len() == 0 {
            return None;
        }
        self.kept_traits.iter().map(|(_, k)| k).find(|k| k.def.id == id)
    }

    /// The declaration `def` is about to be deleted and function values
    /// name `named` among its dispatchers: each of those keeps the
    /// record and the impl entries the registry holds for it, and holds
    /// the bindings a call through it reaches ([`Lives::hold`]), until
    /// [`Self::release_dispatcher`]. An interface's splice into its body
    /// is kept with the interface's.
    pub fn keep_trait(&mut self, lives: &Lives, def: &Arc<TraitDef>, named: &[BindId]) {
        if named.is_empty() {
            return;
        }
        let kept = match named.iter().find_map(|id| self.kept_traits.get(id)) {
            Some(k) => k.clone(),
            None => {
                let record = self.trait_defs.get(&def.id);
                let Some(record) = record.filter(|r| r.same_definition(def)) else {
                    return;
                };
                let registered = self.impls.get(&def.id);
                let impls = registered.iter().flat_map(|l| l.iter()).cloned().collect();
                Arc::new(KeptTrait::new(record.clone(), impls))
            }
        };
        for id in named {
            if self.kept_traits.get(id).is_none() {
                lives.hold(*id, kept.reached());
                self.kept_traits.insert(*id, kept.clone());
            }
        }
    }

    /// The dispatcher `id` is gone, and no value names it: what it kept
    /// of its declaration goes when the last of that declaration's does.
    pub fn release_dispatcher(&mut self, id: BindId) {
        self.trait_methods.remove(&id);
        self.trait_anchors.remove(&id);
        self.kept_traits.remove(&id);
        self.kept_impls.remove(&id);
    }

    /// The implementation `im` is being given back and function values
    /// name `named` among its method bindings: each of those keeps the
    /// entry until [`Self::release_dispatcher`], for the views that name
    /// one ([`Self::impls_all`]).
    pub fn keep_impl(&mut self, im: &Arc<ImplDef>, named: &[BindId]) {
        if named.is_empty() {
            return;
        }
        let kept = match named.iter().find_map(|id| self.kept_impls.get(id)) {
            Some(k) => k.clone(),
            None => Arc::new(KeptImpl::new(im.clone())),
        };
        for id in named {
            if self.kept_impls.get(id).is_none() {
                self.kept_impls.insert(*id, kept.clone());
            }
        }
    }

    /// The entries kept for `trait_id` (declaration `anchor`) this view names.
    fn kept_impls_named(
        &self,
        trait_id: TraitId,
        anchor: BindId,
        own: &mut Vec<Arc<ImplDef>>,
    ) {
        for (id, k) in self.kept_impls.iter() {
            if k.im.trait_id == trait_id
                && k.im.trait_anchor == anchor
                && k.named_by(id, &self.lexical)
                && !own.iter().any(|o| Arc::ptr_eq(o, &k.im))
            {
                own.push(k.im.clone())
            }
        }
    }

    /// `view`, a definition's, for an instance a call compiled under this
    /// view makes: it names in [`Lexical::kept`] the kept entries this
    /// view names whose scope `view` holds nothing at, so the instance
    /// dispatches to the impls its caller does, as [`Lexical::called_in`]
    /// does for a load.
    pub fn has_kept_impls(&self, trait_id: TraitId, anchor: BindId) -> bool {
        self.kept_impls
            .iter()
            .any(|(_, k)| k.im.trait_id == trait_id && k.im.trait_anchor == anchor)
    }

    pub fn name_kept_impls(&self, view: &mut Lexical) {
        if self.kept_impls.len() == 0 {
            return;
        }
        name_kept(self.kept_named(), view)
    }

    /// The kept entries this view names, by scope and keying binding.
    fn kept_named(&self) -> impl Iterator<Item = (&ModPath, BindId)> {
        self.kept_impls
            .iter()
            .filter(|(id, k)| k.named_by(id, &self.lexical))
            .map(|(id, k)| (&k.im.scope, *id))
    }

    /// What this view names of the kept entries, for a call site whose
    /// instance is built when the program runs, in a view of its own
    /// ([`KeptView::name_in`]).
    pub fn kept_view(&self) -> Option<KeptView> {
        if self.kept_impls.len() == 0 {
            return None;
        }
        let named: Box<[_]> =
            self.kept_named().map(|(scope, id)| (scope.clone(), id)).collect();
        (!named.is_empty()).then_some(KeptView(named))
    }

    fn impl_overlaps(
        &self,
        id: Option<AbstractId>,
        other: &ImplDef,
        target: &Type,
    ) -> Result<bool> {
        let distinct_abstracts = id
            .is_some_and(|id| self.head_abstract(&other.target).is_some_and(|o| o != id));
        Ok(!distinct_abstracts && self.heads_overlap(&other.target, target)?)
    }

    /// Whether `self` already has a declared (`sig` / `.gxi`) impl of
    /// `trait_id` at `scope` that `target` would fulfil.
    pub fn has_declared_impl(
        &self,
        scope: &ModPath,
        trait_id: TraitId,
        target: &Type,
    ) -> Result<bool> {
        let Some(list) = self.impls.get(&trait_id) else { return Ok(false) };
        let id = self.head_abstract(target);
        for other in list.iter() {
            if !other.declared || Path::dirname(&*other.scope) != Some(&**scope) {
                continue;
            }
            if self.impl_overlaps(id, other, target)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Register an implementation. One impl per (trait, target): an
    /// overlapping head is a conflict unless it is the same module's
    /// interface declaration, which the implementation fulfils — the
    /// declaration stays the entry of record and the implementation's
    /// methods proxy to it. Returns the fulfilled declaration.
    pub fn register_impl(&mut self, im: Arc<ImplDef>) -> Result<Option<Arc<ImplDef>>> {
        let empty = Arc::new(Vec::new());
        let list = self.impls.get(&im.trait_id).cloned().unwrap_or(empty);
        let id = self.head_abstract(&im.target);
        for other in list.iter() {
            if self.is_other_dyn_private_impl(other) {
                continue;
            }
            if self.impl_overlaps(id, other, &im.target)? {
                if other.declared
                    && !im.declared
                    && Path::dirname(&*other.scope) == Path::dirname(&*im.scope)
                {
                    return Ok(Some(other.clone()));
                }
                let elsewhere = match same_origin(&other.ori, &im.ori) {
                    true => CompactString::default(),
                    false => format_compact!(" in {}", other.ori.source),
                };
                bail!(
                    "conflicting implementation: {} is already implemented for {} at {}{}",
                    self.trait_defs
                        .get(&im.trait_id)
                        .map(|d| d.name.clone())
                        .unwrap_or_else(|| arcstr::literal!("?")),
                    other.target,
                    other.pos,
                    elsewhere
                )
            }
        }
        let trait_id = im.trait_id;
        let mut list = list;
        // CR claude for eric: [bug/medium] An `Ord` can come into force, or change, for
        // a type whose values already key live maps, and those maps keep the order they
        // were built in. In the REPL, `type K = Abstract<string>`, a map over `K`, then
        // `impl Ord for K` in a later input: `m{K("D")}` was 4 and is now
        // `MapKeyError`, though `m` still prints the key. A dynamic module that
        // declares `type W; impl Ord for W` does the same when it reloads with a
        // different order. design/traits.md (section 4) calls such a map silent
        // corruption and gives it as the reason for coherence. D38 rules that a value
        // compares by the implementation registered now, and a reload that changes a
        // declared `Eq` or `Display` is pinned as supported, but neither says what
        // becomes of maps already built. For `Ord`, which should hold: an
        // implementation is refused outside the input or load that declares its type,
        // and a declared `Ord` may not change on reload (whether two orders differ
        // cannot be decided, so any new body would count); or the docs say that maps
        // built before are invalid? probe:
        // design/review-2026-12-26/repro/x-traits-abstract-ord-after-map.sh and
        // design/review-2026-12-26/repro/x-traits-abstract-ord-reload-map.gx Also
        // reported as (x-repl-01) with x-repl-later-ord-breaks-map.sh. The choice is
        // D97 in cr-discuss.md. (x-traits-abstract-04)
        Arc::make_mut(&mut list).push(im);
        self.impls.insert(trait_id, list);
        Ok(None)
    }

    /// Put `new` in the place of the registered `old`, the same
    /// definition.
    pub fn replace_impl(&mut self, old: &Arc<ImplDef>, new: Arc<ImplDef>) {
        let Some(mut list) = self.impls.get(&old.trait_id).cloned() else { return };
        for o in Arc::make_mut(&mut list).iter_mut().filter(|o| o.same_definition(old)) {
            *o = new.clone()
        }
        self.impls.insert(old.trait_id, list);
    }

    pub fn unregister_impl(&mut self, im: &Arc<ImplDef>) {
        let Some(list) = self.impls.get(&im.trait_id) else { return };
        let list: Vec<Arc<ImplDef>> =
            list.iter().filter(|o| !o.same_definition(im)).cloned().collect();
        if list.is_empty() {
            self.impls.remove(&im.trait_id);
        } else {
            self.impls.insert(im.trait_id, Arc::new(list));
        }
    }

    /// Whether the abstract type `id` has any implementation of `t`.
    pub fn implements(&self, t: CoreTrait, id: AbstractId) -> bool {
        self.impls_of(t.id()).is_some_and(|l| {
            l.iter().any(|im| self.head_abstract(&im.target) == Some(id))
        })
    }

    /// Whether the abstract type `id` at `params` has an implementation of `t`.
    /// While `params` holds an open cell, admits if any impl of `t` on `id`
    /// overlaps it.
    pub fn implements_type(&self, t: CoreTrait, id: AbstractId, params: &[Type]) -> bool {
        let target =
            Type::Abstract { id, params: TypSlice::from_iter(params.iter().cloned()) };
        if !target.has_free() {
            return self.find_impl(t.id(), &target).ok().flatten().is_some();
        }
        let Some(list) = self.impls_of(t.id()) else { return false };
        list.iter().any(|im| {
            self.head_abstract(&im.target) == Some(id)
                && self.heads_overlap(&im.target, &target).unwrap_or(false)
        })
    }

    /// Whether the abstract type `id` at `params` has a `Cast`
    /// implementation. While `params` holds an open cell, admits if any
    /// `Cast` impl on `id` overlaps it.
    pub fn casts_type(&self, id: AbstractId, params: &TypSlice<Type>) -> bool {
        self.implements_type(CoreTrait::Cast, id, params)
    }

    /// Whether the abstract type `id` at `params` is written as its
    /// representation: its matching `Cast` implementation leaves `to_value`
    /// out.
    pub fn written_as_representation_type(
        &self,
        id: AbstractId,
        params: &TypSlice<Type>,
    ) -> bool {
        self.cast_impl_for(id, params)
            .is_some_and(|im| !im.methods.contains_key("to_value"))
    }

    /// Whether the abstract type `id` at `params` is read as its
    /// representation: its matching `Cast` implementation leaves
    /// `from_value` out.
    pub fn read_as_representation_type(
        &self,
        id: AbstractId,
        params: &TypSlice<Type>,
    ) -> bool {
        self.cast_impl_for(id, params)
            .is_some_and(|im| !im.methods.contains_key("from_value"))
    }

    fn cast_impl_for(
        &self,
        id: AbstractId,
        params: &TypSlice<Type>,
    ) -> Option<Arc<ImplDef>> {
        let t = Type::Abstract { id, params: params.clone() };
        if let Some(im) = self.find_impl(CoreTrait::Cast.id(), &t).ok().flatten() {
            return Some(im);
        }
        if !t.has_free() {
            return None;
        }
        let list = self.impls_of(CoreTrait::Cast.id())?;
        let mut found: Option<Arc<ImplDef>> = None;
        for im in list.iter() {
            if self.head_abstract(&im.target) == Some(id)
                && self.heads_overlap(&im.target, &t).unwrap_or(false)
            {
                if found.is_some() {
                    return None;
                }
                found = Some(im.clone());
            }
        }
        found
    }

    /// The abstract type an impl head names, through its typedef chain: two
    /// heads of different abstract types never overlap.
    pub(super) fn head_abstract(&self, t: &Type) -> Option<AbstractId> {
        if let Some(id) = t.resolved_abstract() {
            return Some(id);
        }
        const MAX_HOPS: usize = 64;
        let mut cur = t.clone();
        let mut seen: SmallVec<[(TypeDefId, TypSlice<Type>); 4]> = SmallVec::new();
        for _ in 0..MAX_HOPS {
            match cur {
                Type::Abstract { id, .. } => return Some(id),
                Type::TVar(ref tv) => match tv.binding() {
                    Some(b) => cur = b,
                    None => return None,
                },
                Type::Ref(ref tr) => {
                    let def = tr.resolve_peek(self)?;
                    if let Type::Abstract { id, .. } = def.typ() {
                        return Some(*id);
                    }
                    let key = def.def_key();
                    if seen.iter().any(|(d, ps)| {
                        *d == key && Type::slice_eq_with_defs_in(ps, &tr.params, self)
                    }) {
                        return None;
                    }
                    seen.push((key, tr.params.clone()));
                    cur = if def.params().is_empty() {
                        def.typ().clone()
                    } else {
                        let known = def.bindings(&tr.params)?;
                        def.typ().replace_tvars(&known)
                    };
                }
                _ => return None,
            }
        }
        None
    }

    /// Do two impl heads name a common type? Each side's head
    /// variables are instantiated fresh, so the probe binds nothing
    /// that outlives it.
    pub(crate) fn heads_overlap(&self, a: &Type, b: &Type) -> Result<bool> {
        Ok(crate::typ::bounds::scoped(|| {
            let a = a.reset_tvars();
            let b = b.reset_tvars();
            a.drop_bounds();
            b.drop_bounds();
            crate::typ::bounds::unifies(self, &[(&a, &b)])
        }))
    }

    /// The implementations of `trait_id` this compile task sees: those
    /// registered, less a sibling's undeclared ones ([`Self::hidden_impls`]).
    #[doc(hidden)]
    pub fn impls_of(&self, trait_id: TraitId) -> Option<Arc<Vec<Arc<ImplDef>>>> {
        let list = self.impls_all(trait_id)?;
        if !list.iter().any(|im| self.impl_hidden(im)) {
            return Some(list);
        }
        Some(Arc::new(list.iter().filter(|im| !self.impl_hidden(im)).cloned().collect()))
    }

    /// Every impl of `trait_id`, hidden ones included (see
    /// [`Self::impl_hidden`]). Kept impls of a deleted declaration the
    /// view names come before the registered ones of their heads.
    pub(crate) fn impls_all(&self, trait_id: TraitId) -> Option<Arc<Vec<Arc<ImplDef>>>> {
        let kept = self.kept_trait(trait_id);
        let fallback = || match kept {
            Some(k) => Some(Arc::new(k.impls.to_vec())),
            None => self.impls.get(&trait_id).cloned(),
        };
        if self.kept_impls.len() == 0 {
            return fallback();
        }
        let anchor = kept
            .map(|k| k.def.anchor)
            .or_else(|| self.trait_defs.get(&trait_id).map(|d| d.anchor));
        let mut own: LPooled<Vec<Arc<ImplDef>>> = LPooled::take();
        if let Some(anchor) = anchor {
            self.kept_impls_named(trait_id, anchor, &mut own);
        }
        if own.is_empty() {
            return fallback();
        }
        let base: Option<&[Arc<ImplDef>]> = match kept {
            Some(k) => Some(&k.impls),
            None => self.impls.get(&trait_id).map(|l| l.as_slice()),
        };
        let heads: LPooled<Vec<Option<AbstractId>>> =
            own.iter().map(|im| self.head_abstract(&im.target)).collect();
        let stands_for = |r: &Arc<ImplDef>| {
            let head = self.head_abstract(&r.target);
            own.iter().zip(heads.iter()).any(|(o, oh)| {
                Arc::ptr_eq(o, r)
                    || self
                        .impl_overlaps(head, o, &r.target)
                        .unwrap_or_else(|_| head.is_some() && *oh == head)
            })
        };
        let rest = base.into_iter().flatten().filter(|r| !stands_for(r));
        Some(Arc::new(own.iter().chain(rest).cloned().collect()))
    }

    /// An impl hidden from this view: a sibling module's undeclared impl
    /// during parallel checking, or a non-core impl registered inside a
    /// dynamic module load this view is not within.
    pub(crate) fn impl_hidden(&self, im: &ImplDef) -> bool {
        if !im.declared && self.in_sibling(&im.scope) {
            return true;
        }
        // CR claude for eric: [bug/medium] Because core traits skip this rule, an `impl
        // Cast for C` that a dynamic module's body writes, for a type its sig declares,
        // is visible outside the load although the sig does not declare it. A caller's
        // verdict then depends on load order: the same text is refused when it is
        // checked before the module loads and accepted after, and the accepted call
        // fails with "C has no Cast implementation" once the module reloads without the
        // impl. Eq, Ord and Display are visible the same way, but only change how
        // values compare and print. An undeclared impl of the sig's own trait is
        // refused in both orders. A static module differs again: the program around it
        // sees the undeclared Cast impl, and a sibling module is refused with "the impl
        // in module /d is not in its interface (declare `impl Cast for C;` there)".
        // Question for Eric: should a load refuse an undeclared core impl of a type its
        // sig declares, naming the line to add to the sig, or should the check hide it
        // outside the load? I would refuse it at the load, so no value compares or
        // prints by an impl the interface does not mention. Either way the refusal
        // before the first load needs fixing: it calls a sig's `type C;` a Rust type
        // (typ/mismatch.rs, `minted` in not_data), where it should name the sig line as
        // the sibling message does. Probe:
        // design/review-2026-12-26/repro/t-env-b-undeclared-core-impl-by-load-order.gx
        // The choice is D97 in cr-discuss.md. (t-env-b-03)
        if CoreTrait::of_id(im.trait_id).is_none()
            && let Some(im_load) = &im.load
        {
            return !self.lexical.load.sees_load(im_load);
        }
        false
    }

    /// Whether `scope` is in a sibling module of the one this task checks
    /// ([`Self::hidden_impls`]), whose check this one does not read.
    pub fn in_sibling(&self, scope: &ModPath) -> bool {
        self.hidden_impls.iter().any(|m| scope_is_under(&scope.0, &m.0))
    }

    /// Whether `im` is a private implementation owned by another dynamic
    /// module load, invisible here for both lookup and coherence.
    pub fn is_other_dyn_private_impl(&self, im: &ImplDef) -> bool {
        im.load.is_some() && self.impl_hidden(im)
    }

    /// The registered impl whose head names the same types as
    /// `target` (an interface's `impl T for X;` pairing with the
    /// implementation's), parameterized heads included.
    pub fn impl_entry(
        &self,
        trait_id: TraitId,
        target: &Type,
    ) -> Result<Option<Arc<ImplDef>>> {
        let Some(list) = self.impls.get(&trait_id) else { return Ok(None) };
        for im in list.iter() {
            if self.is_other_dyn_private_impl(im) {
                continue;
            }
            if self.heads_overlap(&im.target, target)? {
                return Ok(Some(im.clone()));
            }
        }
        Ok(None)
    }

    /// Whether `t` implements `trait_id`, as a bound of that trait asks.
    pub fn type_implements(&self, trait_id: TraitId, t: &Type) -> Result<bool> {
        Type::trait_holds(trait_id, self, t)
    }

    /// The implementation of `trait_id` for `t`: unifies a fresh
    /// instantiation of each impl head with `t` (with an abstract-id
    /// pre-filter when both sides resolve to an abstract type).
    pub fn find_impl(&self, trait_id: TraitId, t: &Type) -> Result<Option<Arc<ImplDef>>> {
        crate::typ::find_impl(self, trait_id, t)
    }
}
