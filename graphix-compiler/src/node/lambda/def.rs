use super::{
    instance::{BuiltInLambda, GXLambda, UnknownBuiltIn, instance_type, instantiate},
    table::{DefTable, DefTables, InstanceTypes, KnownMap, decode_lazy},
};
use crate::{
    Apply, BindId, BindMode, CFlag, CompileCtx, InitFn, LambdaId, Node, Scope, TypArc,
    effects::{LambdaFacts, NoLoop, RecursionKind},
    env::{Bind, Env, Lexical},
    expr::{Arg, Expr, ExprId, LambdaBody, ModPath},
    ide::ExprTypeSite,
    image::ImageDecoder,
    node::collection::CollectionIntrinsic,
    reference::{Captures, Lives},
    typ::{
        FnType, RewriteMemo, RigidGroupId, SchemeRemapMap, TVar, Type, ZonkMemo, bounds,
        rigid::{seal_reachable_cells_memo, unskolemize_reachable_cells_memo},
        tvar::Level,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cmp::Ordering,
    fmt,
    hash::Hash,
    sync::{
        Arc as SArc, OnceLock, Weak,
        atomic::{AtomicBool, Ordering as AtomicOrdering},
    },
};
use triomphe::Arc;

/// What every compile of a definition's body shares
/// (`CompileCtx::body`).
pub type BodyShare = SArc<Mutex<BodyShared>>;

/// A definition's body share: held directly, or decoded from an image
/// on first use.
#[derive(Debug, Default)]
pub struct DefShare {
    share: OnceLock<BodyShare>,
    imaged: Option<(Weak<Mutex<ImageDecoder>>, u32)>,
}

impl DefShare {
    pub(crate) fn new(share: BodyShare) -> Self {
        let cell = OnceLock::new();
        let _ = cell.set(share);
        Self { share: cell, imaged: None }
    }

    pub(crate) fn imaged(decoder: Weak<Mutex<ImageDecoder>>, ord: u32) -> Self {
        Self { share: OnceLock::new(), imaged: Some((decoder, ord)) }
    }

    pub(crate) fn get(&self) -> &BodyShare {
        self.share.get_or_init(|| {
            let Some(imaged) = self.imaged.as_ref() else {
                return BodyShare::default();
            };
            match decode_lazy(imaged, |b| crate::image::defs::body_share_decode(b)) {
                Ok(Some(share)) => share,
                Ok(None) => BodyShare::default(),
                Err(e) => {
                    log::error!(
                        "a restored definition's body share did not decode: {e:?}"
                    );
                    BodyShare::default()
                }
            }
        })
    }

    #[cfg(test)]
    pub(crate) fn is_loaded(&self) -> bool {
        self.share.get().is_some()
    }
}

/// The bindings [`LambdaDef::restore_captures`] put back.
pub(crate) struct Restored(SmallVec<[BindId; 2]>);

impl Restored {
    /// Take them out of `env` again.
    pub(crate) fn forget(self, env: &mut Env) {
        for id in self.0 {
            env.by_id.remove(&id);
        }
    }
}

/// A definition a returned function names, and the bindings it captures,
/// as its enclosing definition's check left them.
#[derive(Debug)]
pub(crate) struct Held {
    pub(crate) id: LambdaId,
    pub(crate) binds: Vec<Arc<Bind>>,
}

#[derive(Debug, Default)]
pub struct BodyShared {
    /// Each expression the body rewrites (a seq's machine, a trait
    /// method's eta expansion), by expression: one body compiles each
    /// under one scope.
    pub(crate) lowerings: AHashMap<ExprId, Expr>,
    /// The specs the definition's check (or first post-restore compile) put
    /// in an `Arc`, by expression: an instance's node takes it
    /// (`CompileCtx::shared_spec`). Kept out of images and seeded once.
    pub(crate) specs: AHashMap<ExprId, Arc<Expr>>,
    pub(crate) specs_seeded: bool,
    /// What each lambda literal in the body shares, by its expression:
    /// every compile of the body makes a definition of it, and they share
    /// one.
    pub(crate) literals: AHashMap<ExprId, BodyShare>,
    /// A collection intrinsic's prototype call, by the expression id
    /// every compile of the intrinsic gives it.
    pub(crate) prototype: Option<ExprId>,
    /// The definition of this literal that its enclosing definition's
    /// check made and a function the enclosing definition returns names:
    /// it stays registered until the enclosing definition is deleted, so
    /// a later input's call of that result finds the defaults it omits.
    pub(crate) held: Option<Held>,
    /// Whether the literal sits in another definition's body: its
    /// enclosing definition's deletion releases what it holds, not its own.
    pub(crate) nested: bool,
    /// The kernels the run-time binds of the definition's instances built
    /// (`fusion::fuse_instance`).
    pub(crate) bound: crate::fusion::BoundKernels,
}

impl Drop for BodyShared {
    fn drop(&mut self) {
        if self.literals.is_empty() {
            return;
        }
        let mut work: LPooled<Vec<BodyShare>> = LPooled::take();
        work.extend(self.literals.drain().map(|(_, s)| s));
        while let Some(s) = work.pop() {
            if let Ok(mutex) = SArc::try_unwrap(s) {
                let mut inner = mutex.into_inner();
                work.extend(inner.literals.drain().map(|(_, child)| child));
            }
        }
    }
}

#[derive(Clone, Copy)]
pub(crate) enum AnnotationKind {
    Value,
    Declared,
    Predicate,
}

/// Scope, validate, and substitute a type written in a body: references are
/// scoped and written-syntax checks run before enclosing type variables are
/// substituted, so instantiating an enclosing variable never trips written-type
/// refusals. Same-named variables within the type are one variable; any not
/// declared by an enclosing definition becomes `Level::Written`.
pub(crate) fn body_annotation(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    t: &Type,
    scope: &ModPath,
    kind: AnnotationKind,
) -> Result<Type> {
    let t = t.scope_refs_only(scope);
    crate::warn_later_block_names(ctx, flags, &t)?;
    let t = match kind {
        AnnotationKind::Value => t.rewrite_trait_args(&ctx.env)?,
        AnnotationKind::Declared => t.rewrite_declared_args(&ctx.env)?,
        AnnotationKind::Predicate => {
            t.refuse_quantified_fns(&ctx.env)?;
            if let Some(name) = t.trait_as_type(&ctx.env) {
                bail!(
                    "trait {name} used as a type: a trait is a bound — write it as a \
                     parameter's type (`fn(x: {name})`) or a quantifier's \
                     (`fn<'a: {name}>`)"
                )
            }
            t
        }
    };
    let mut names: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    enclosing_tvars(ctx, &mut names);
    let enclosing: LPooled<AHashSet<ArcStr>> = names.keys().cloned().collect();
    let t = t.scope_refs_scoped(scope, &mut names);
    for (name, ty) in names.iter() {
        if !enclosing.contains(name)
            && let Type::TVar(tv) = ty
        {
            tv.own_written()
        }
    }
    Ok(t)
}

/// The variables the definitions around the body being compiled declare,
/// by name, the innermost's where two share one ([`Around::declared`]).
pub(in crate::node) fn enclosing_tvars(
    ctx: &CompileCtx,
    known: &mut AHashMap<ArcStr, Type>,
) {
    if let Some(body) = &ctx.body {
        for (name, ty) in body.around.declared.iter().rev() {
            known.entry(name.clone()).or_insert_with(|| ty.clone());
        }
    }
}

/// The variables the signature `def` writes ([`FnType::written_vars`]),
/// as a body compiled under it names them: the definition's own types
/// (including `Type::Rigid` during its check), or, through `known` (an
/// instance's map of its definition's cells), the instance's copies.
pub(super) fn written_tvars(
    def: &FnType,
    mut known: Option<&mut KnownMap>,
) -> LPooled<Vec<(ArcStr, Type)>> {
    def.written_vars()
        .drain(..)
        .map(|(n, ty)| {
            let ty = match known.as_deref_mut() {
                None => ty,
                Some(k) if bounds::scheme(&ty) => {
                    bounds::specialize_with(&ty, &mut k.cells, &mut k.schemes)
                }
                Some(k) => ty.rename_with(&k.cells),
            };
            (n, ty)
        })
        .collect()
}

/// What a body takes from the definitions lexically around it, innermost
/// last.
#[derive(Debug, Clone)]
pub struct Around {
    /// The variables their signatures write, each `(name, type)` this compile
    /// holds for it (`Type::Rigid` during a definition's check).
    pub declared: Arc<[(ArcStr, Type)]>,
    /// The types of their instances, which a run-time bind's kernels are
    /// kept by ([`crate::fusion::BoundKey`]).
    pub instances: Arc<[TypArc<FnType>]>,
}

impl Around {
    pub(super) fn nothing() -> Self {
        Self { declared: Arc::from_iter([]), instances: Arc::from_iter([]) }
    }

    pub(super) fn unskolemized(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Self> {
        self.map_types(
            &mut (graphs, memo),
            |(g, m), t| t.unskolemize_memo(group_id, replacement, g, m),
            |(g, m), ft| ft.unskolemize_memo(group_id, replacement, g, m),
        )
    }

    pub(super) fn sealed(
        &self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Self> {
        self.map_types(
            &mut (graphs, memo),
            |(g, m), t| t.seal_with_memo(map, g, m),
            |(g, m), ft| ft.seal_with_memo(map, g, m),
        )
    }

    pub(super) fn zonked(&self, memo: &mut ZonkMemo) -> Option<Self> {
        self.map_types(memo, |m, t| t.zonk_with(m), |m, ft| ft.zonk_with(m))
    }

    fn map_types<C>(
        &self,
        cx: &mut C,
        mut map_t: impl FnMut(&mut C, &Type) -> Option<Type>,
        mut map_ft: impl FnMut(&mut C, &FnType) -> Option<FnType>,
    ) -> Option<Self> {
        let mut changed = false;
        let declared: SmallVec<[(ArcStr, Type); 4]> = self
            .declared
            .iter()
            .map(|(n, t)| match map_t(cx, t) {
                Some(u) => {
                    changed = true;
                    (n.clone(), u)
                }
                None => (n.clone(), t.clone()),
            })
            .collect();
        let instances: SmallVec<[TypArc<FnType>; 2]> = self
            .instances
            .iter()
            .map(|ft| match map_ft(cx, ft) {
                Some(u) => {
                    changed = true;
                    TypArc::new(u)
                }
                None => ft.clone(),
            })
            .collect();
        changed.then(|| Self {
            declared: Arc::from_iter(declared),
            instances: Arc::from_iter(instances),
        })
    }
}

/// The body compiling now: what it shares, whether this compile is its
/// definition's check, and whether it seeds `BodyShared::specs`.
#[derive(Debug, Clone)]
pub(crate) struct BodyCompile {
    pub(crate) share: BodyShare,
    pub(crate) checking: bool,
    pub(crate) seed_specs: bool,
    pub(crate) types: Option<InstanceTypes>,
    pub(crate) around: Around,
}

impl BodyShared {
    /// Hand `out` the id each literal under `this` holds, none held after.
    pub(super) fn release_held(
        this: &BodyShare,
        seen: &mut AHashSet<usize>,
        out: &mut impl FnMut(LambdaId),
    ) {
        let children: SmallVec<[BodyShare; 4]> =
            this.lock().literals.values().cloned().collect();
        for child in children {
            if seen.insert(SArc::as_ptr(&child) as usize) {
                if let Some(held) = child.lock().held.take() {
                    out(held.id)
                }
                Self::release_held(&child, seen, out)
            }
        }
    }

    /// Visit `this` and every literal's share under it, each once.
    pub(crate) fn visit(
        this: &BodyShare,
        seen: &mut AHashSet<usize>,
        f: &mut impl FnMut(&Self),
    ) {
        if seen.insert(SArc::as_ptr(this) as usize) {
            let l = this.lock();
            f(&l);
            for child in l.literals.values() {
                Self::visit(child, seen, f)
            }
        }
    }
}

/// Trait method requirement context (`#[pure]`/`#[sync]`) carried on a
/// `LambdaDef` so deferred `DefAssertion` failures keep the
/// `"method {m} of trait {T} requires ..."` wording.
#[derive(Debug, Clone, PartialEq, Eq, netidx_derive::Pack)]
pub struct MethodRequirement {
    pub trait_name: ArcStr,
    pub method_name: ArcStr,
    /// Bit 0 = `#[pure]`, bit 1 = `#[sync]`.
    pub kinds: u8,
}

impl MethodRequirement {
    pub(crate) fn new(
        trait_name: ArcStr,
        method_name: ArcStr,
        requires: &[ArcStr],
    ) -> Self {
        let mut kinds = 0u8;
        for r in requires {
            if r.as_str() == "pure" {
                kinds |= 1;
            } else if r.as_str() == "sync" {
                kinds |= 2;
            }
        }
        Self { trait_name, method_name, kinds }
    }

    pub(crate) fn matches(&self, kind: crate::DefAssertionKind) -> bool {
        match kind {
            crate::DefAssertionKind::Pure => self.kinds & 1 != 0,
            crate::DefAssertionKind::Sync => self.kinds & 2 != 0,
            _ => false,
        }
    }
}

pub struct LambdaDef {
    pub id: LambdaId,
    pub env: Lexical,
    pub scope: Scope,
    pub argspec: Arc<[Arg]>,
    typ: TypArc<FnType>,
    /// The finalized signature after generalization seals its scheme cells to
    /// immutable `Type::Scheme` nodes (or after unskolemizing an inner def).
    /// Read through [`LambdaDef::sig`].
    pub sealed_typ: OnceLock<TypArc<FnType>>,
    /// The finalized zonked signature after `bounds::end` eliminates all bound
    /// `TVar`s. Read through [`LambdaDef::sig`].
    pub zonked_typ: OnceLock<TypArc<FnType>>,
    /// What the definition's check settled, for its instances.
    pub table: SArc<DefTables>,
    /// What every compile of its body shares.
    pub shared: DefShare,
    /// Proven sync/async effect and statelessness facts: what the
    /// definition's check proved without unresolved guesses, joined with
    /// every analyzed instance's facts.
    pub known_facts: Mutex<LambdaFacts>,
    /// Conservative facts: `known_facts` joined with unresolved guesses from
    /// the definition's check, used for uncalled definitions and callers
    /// outside an analysis.
    pub facts: Mutex<LambdaFacts>,
    /// The function parameters its body calls that its check could not
    /// resolve.
    pub param_calls: Mutex<ParamCalls>,
    /// How this lambda recurses, computed by `analysis::analyze`. The
    /// operational tail-loop gate is `GXLambda::tail_loop`, not this.
    pub recursion: Mutex<RecursionKind>,
    /// Why a `TailCalls` recursion builds no loop, when its body is pure.
    pub no_loop: Mutex<Option<NoLoop>>,
    /// The lambda expression this def was compiled from; stable across
    /// instance re-compiles, which is what [`crate::FnArgIdentity`] keys on.
    pub source: ExprId,
    pub origin: DefOrigin,
    /// The definition's level: the cells it owns are its signature's
    /// and its body's.
    pub level: Level,
    /// The `BindId` of the immutable `let` binding that directly binds this
    /// definition, so fused calls through aliases (`let h = helper; h(v)`)
    /// still record the definition's binding for debugger lookups.
    pub(crate) bind_id: OnceLock<BindId>,
    pub(crate) trait_method: OnceLock<MethodRequirement>,
    pub captures: OnceLock<Captures>,
    /// Whether this definition's `#[pure]` assertion has already passed an
    /// analysis: later builds that do not instantiate this definition need not
    /// re-judge it from conservative `def_facts`.
    pure_passed: AtomicBool,
}

impl LambdaDef {
    /// The `BindId` of the `let` binding that directly defines this lambda, if any.
    pub(crate) fn bind_id(&self) -> Option<BindId> {
        self.bind_id.get().copied()
    }
    /// Keep registered each definition of a literal in this body that
    /// `rtype`, the type of what the body returns, names.
    pub(super) fn hold_returned(&self, ctx: &CompileCtx, rtype: &Type) {
        rtype.each_held_fn(&mut |ft| {
            for id in ft.lambda_ids.own().iter() {
                let Some(inner) =
                    ctx.lambda_defs.get(id).and_then(|v| v.downcast_ref::<LambdaDef>())
                else {
                    continue;
                };
                let own = self
                    .shared
                    .get()
                    .lock()
                    .literals
                    .get(&inner.source)
                    .is_some_and(|s| SArc::ptr_eq(s, inner.shared.get()));
                if own {
                    let mut binds = Vec::new();
                    inner.captured_ids(&mut |id| {
                        binds.extend(ctx.env.by_id.get(&id).cloned())
                    });
                    inner.shared.get().lock().held = Some(Held { id: inner.id, binds })
                }
            }
        })
    }

    /// The definition of the lambda expression `spec`, compiled from
    /// source: its instances are built from its parts, the analysis facts
    /// as given, nothing else of a run.
    pub(crate) fn of_source(
        id: LambdaId,
        env: Lexical,
        scope: Scope,
        argspec: Arc<[Arg]>,
        typ: TypArc<FnType>,
        table: SArc<DefTables>,
        shared: BodyShare,
        facts: LambdaFacts,
        param_calls: ParamCalls,
        recursion: RecursionKind,
        source: ExprId,
        level: Level,
        body: DefBody,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        enclosing: Around,
    ) -> Self {
        let origin = DefOrigin::Source {
            kind: DefKind::of(&body),
            flags,
            data: DefSource::new(SourceData { body, spec, enclosing }),
            body_lexical: OnceLock::new(),
        };
        Self::with(
            id,
            env,
            scope,
            argspec,
            typ,
            table,
            DefShare::new(shared),
            facts,
            facts,
            param_calls,
            recursion,
            source,
            origin,
            level,
            false,
        )
    }

    /// A source definition restored from an image: its body, spec,
    /// enclosing context, check tables and body share stay undecoded
    /// until first use.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn from_image(
        id: LambdaId,
        env: Lexical,
        scope: Scope,
        argspec: Arc<[Arg]>,
        typ: TypArc<FnType>,
        table: SArc<DefTables>,
        shared: DefShare,
        known_facts: LambdaFacts,
        facts: LambdaFacts,
        param_calls: ParamCalls,
        recursion: RecursionKind,
        source: ExprId,
        level: Level,
        kind: DefKind,
        flags: BitFlags<CFlag>,
        data: DefSource,
        bind_id: Option<BindId>,
        trait_method: Option<MethodRequirement>,
    ) -> Self {
        let origin =
            DefOrigin::Source { kind, flags, data, body_lexical: OnceLock::new() };
        let def = Self::with(
            id,
            env,
            scope,
            argspec,
            typ,
            table,
            shared,
            known_facts,
            facts,
            param_calls,
            recursion,
            source,
            origin,
            level,
            true,
        );
        if let Some(bid) = bind_id {
            let _ = def.bind_id.set(bid);
        }
        if let Some(tm) = trait_method {
            let _ = def.trait_method.set(tm);
        }
        def
    }

    /// The definition an `Apply` built by Rust at run time stands for:
    /// `init` builds it, and an analysis knows nothing of it.
    pub fn runtime(
        id: LambdaId,
        env: Lexical,
        scope: Scope,
        argspec: Arc<[Arg]>,
        typ: TypArc<FnType>,
        init: InitFn,
        source: ExprId,
        level: Level,
    ) -> Self {
        Self::with(
            id,
            env,
            scope,
            argspec,
            typ,
            Default::default(),
            Default::default(),
            LambdaFacts::ASYNC,
            LambdaFacts::ASYNC,
            Default::default(),
            RecursionKind::NotRecursive,
            source,
            DefOrigin::Runtime(init),
            level,
            false,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn with(
        id: LambdaId,
        env: Lexical,
        scope: Scope,
        argspec: Arc<[Arg]>,
        typ: TypArc<FnType>,
        table: SArc<DefTables>,
        shared: DefShare,
        known_facts: LambdaFacts,
        facts: LambdaFacts,
        param_calls: ParamCalls,
        recursion: RecursionKind,
        source: ExprId,
        origin: DefOrigin,
        level: Level,
        pure_passed: bool,
    ) -> Self {
        LambdaDef {
            id,
            env,
            scope,
            argspec,
            typ,
            sealed_typ: OnceLock::new(),
            zonked_typ: OnceLock::new(),
            table,
            shared,
            known_facts: Mutex::new(known_facts),
            facts: Mutex::new(facts),
            param_calls: Mutex::new(param_calls),
            recursion: Mutex::new(recursion),
            no_loop: Mutex::new(None),
            source,
            origin,
            level,
            bind_id: OnceLock::new(),
            trait_method: OnceLock::new(),
            captures: OnceLock::new(),
            pure_passed: AtomicBool::new(pure_passed),
        }
    }

    pub(crate) fn pure_passed(&self) -> bool {
        self.pure_passed.load(AtomicOrdering::Relaxed)
    }

    pub(crate) fn mark_pure_passed(&self) {
        self.pure_passed.store(true, AtomicOrdering::Relaxed);
    }
}

/// Which kind of source body a definition has, known without decoding
/// its AST.
#[derive(Debug, Clone)]
pub enum DefKind {
    Expr,
    /// A traversal the compiler builds (`'array_map`, ..).
    Collection(CollectionIntrinsic),
    /// A Rust builtin, by its registered name.
    BuiltIn(ArcStr),
}

impl DefKind {
    pub(crate) fn of(body: &DefBody) -> Self {
        match body {
            DefBody::Expr(_) => DefKind::Expr,
            DefBody::Collection(intrinsic) => DefKind::Collection(*intrinsic),
            DefBody::BuiltIn(name) => DefKind::BuiltIn(name.clone()),
        }
    }
}

/// The AST and enclosing type context of a source definition, decoded
/// lazily when restored from an image.
#[derive(Debug)]
pub struct SourceData {
    pub body: DefBody,
    pub spec: Arc<Expr>,
    /// What the definitions lexically around the literal give its
    /// body, as the compile that met the literal held them.
    pub enclosing: Around,
}

/// A source definition's payload: held directly, or decoded from an
/// image on first use.
#[derive(Debug)]
pub struct DefSource {
    data: OnceLock<SArc<SourceData>>,
    zonked: OnceLock<SArc<SourceData>>,
    imaged: Option<(Weak<Mutex<ImageDecoder>>, u32)>,
}

impl DefSource {
    pub(crate) fn new(data: SourceData) -> Self {
        let cell = OnceLock::new();
        let _ = cell.set(SArc::new(data));
        Self { data: cell, zonked: OnceLock::new(), imaged: None }
    }

    pub(crate) fn imaged(decoder: Weak<Mutex<ImageDecoder>>, ord: u32) -> Self {
        Self {
            data: OnceLock::new(),
            zonked: OnceLock::new(),
            imaged: Some((decoder, ord)),
        }
    }

    pub(crate) fn zonk(&self, memo: &mut ZonkMemo) {
        if self.zonked.get().is_some() {
            return;
        }
        let Some(d) = self.data.get() else { return };
        if let Some(enclosing) = d.enclosing.zonked(memo) {
            let _ = self.zonked.set(SArc::new(SourceData {
                body: d.body.clone(),
                spec: d.spec.clone(),
                enclosing,
            }));
        }
    }

    pub(crate) fn get_arc(&self) -> Option<&SArc<SourceData>> {
        if let Some(d) = self.zonked.get() {
            return Some(d);
        }
        if let Some(d) = self.data.get() {
            return Some(d);
        }
        let imaged = self.imaged.as_ref()?;
        match decode_lazy(imaged, |b| crate::image::defs::source_data_decode(b)) {
            Ok(Some(data)) => {
                let _ = self.data.set(data);
            }
            Ok(None) => (),
            Err(e) => {
                log::error!("a restored definition's source did not decode: {e:?}")
            }
        }
        self.data.get()
    }

    pub fn get(&self) -> Option<&SourceData> {
        self.get_arc().map(|d| d.as_ref())
    }

    #[cfg(test)]
    pub(crate) fn is_loaded(&self) -> bool {
        self.data.get().is_some()
    }
}

/// Where a definition came from: a lambda expression, which an image
/// carries as data, or Rust code building an `Apply` at runtime, which
/// no image can carry.
pub enum DefOrigin {
    Source {
        kind: DefKind,
        flags: BitFlags<CFlag>,
        data: DefSource,
        /// `self.scope.append_place("fn", spec, None).lexical`, built once
        /// on first instantiation and shared across every activation.
        body_lexical: OnceLock<ModPath>,
    },
    Runtime(InitFn),
}

impl DefOrigin {
    pub fn spec(&self) -> Option<&Arc<Expr>> {
        match self {
            DefOrigin::Source { data, .. } => data.get().map(|d| &d.spec),
            DefOrigin::Runtime(_) => None,
        }
    }

    pub(crate) fn body_expr(&self) -> Option<&Arc<Expr>> {
        match self {
            DefOrigin::Source { kind: DefKind::Expr, data, .. } => {
                match &data.get()?.body {
                    DefBody::Expr(body) => Some(body),
                    _ => None,
                }
            }
            _ => None,
        }
    }
}

/// What a source definition's instances run.
#[derive(Debug, Clone)]
pub enum DefBody {
    Expr(Arc<Expr>),
    /// A traversal the compiler builds (`'array_map`, ..).
    Collection(CollectionIntrinsic),
    /// A Rust builtin, by its registered name.
    BuiltIn(ArcStr),
}

impl DefBody {
    pub(crate) fn of(body: &LambdaBody) -> Self {
        match body {
            LambdaBody::Expr(e) => DefBody::Expr(Arc::new(e.clone())),
            LambdaBody::Builtin(name) => match CollectionIntrinsic::from_name(name) {
                Some(intrinsic) => DefBody::Collection(intrinsic),
                None => DefBody::BuiltIn(name.clone()),
            },
        }
    }
}

/// The function parameters a definition's body calls that its check could
/// not resolve: its own, which a caller passes, or a builtin it is handed
/// supplies from data, and its enclosing definitions', which each instance
/// resolves (`CompileCtx::fn_forward_resolutions`).
#[derive(Debug, Clone, Default, PartialEq, Eq, netidx_derive::Pack)]
pub struct ParamCalls {
    /// It calls its own, or an enclosing instance's that the instance did
    /// not name: resolved by no instance.
    pub own: bool,
    pub captured: SmallVec<[BindId; 2]>,
}

impl LambdaDef {
    /// The definition's current signature: its sealed scheme once generalized,
    /// or its initial `typ` during checking / for non-generic defs.
    pub fn sig(&self) -> &TypArc<FnType> {
        self.zonked_typ.get().or_else(|| self.sealed_typ.get()).unwrap_or(&self.typ)
    }

    pub(super) fn set_sealed_typ(&self, ft: TypArc<FnType>) {
        let _ = self.sealed_typ.set(ft);
    }

    /// Zonk this definition's signature, check tables, enclosing context, and
    /// any held nested definitions' captured binds.
    pub(crate) fn zonk(&self, memo: &mut ZonkMemo) {
        if self.zonked_typ.get().is_none()
            && let Some(z) = self.sig().zonk_with(memo)
        {
            let _ = self.zonked_typ.set(TypArc::new(z));
        }
        self.table.zonk(memo);
        if let DefOrigin::Source { data, .. } = &self.origin {
            data.zonk(memo);
        }
        if let Some(share) = self.shared.share.get() {
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            let mut work: LPooled<Vec<BodyShare>> = LPooled::take();
            work.push(share.clone());
            while let Some(s) = work.pop() {
                if !seen.insert(SArc::as_ptr(&s) as usize) {
                    continue;
                }
                let mut l = s.lock();
                if let Some(held) = &mut l.held {
                    for b in held.binds.iter_mut() {
                        if let Some(t) = b.typ.zonk_with(memo) {
                            *b = Arc::new(Bind { typ: t, ..(**b).clone() });
                        }
                    }
                }
                work.extend(l.literals.values().cloned());
            }
        }
    }

    /// The dispatchers of the traits the definition's signature names as
    /// a bound.
    pub(super) fn bound_ids(&self, env: &Env, f: &mut impl FnMut(BindId)) {
        env.bound_dispatchers(self.sig(), f)
    }

    /// Put back into `env` the bindings this definition captures that
    /// its enclosing definition's check made and the end of that check
    /// closed, and say which; `None` where one it captures is still gone.
    pub(crate) fn restore_captures(&self, env: &mut Env) -> Option<Restored> {
        let mut gone: SmallVec<[BindId; 2]> = SmallVec::new();
        self.captured_ids(&mut |id| {
            if env.by_id.get(&id).is_none() {
                gone.push(id)
            }
        });
        let shared = self.shared.get().lock();
        let mut put: SmallVec<[BindId; 2]> = SmallVec::new();
        let mut binds: SmallVec<[&Arc<Bind>; 2]> = SmallVec::new();
        for id in gone {
            let held = shared.held.as_ref().filter(|h| h.id == self.id)?;
            binds.push(held.binds.iter().find(|b| b.id == id)?);
            put.push(id)
        }
        for b in binds {
            env.by_id.insert(b.id, b.clone());
        }
        Some(Restored(put))
    }

    /// Pin captured bindings and register this lambda's `LambdaId` for deferred
    /// `forget_def` cleanup once its last live reference drops.
    pub(crate) fn pin_captures(&self, lives: &Arc<Lives>) {
        self.captures.get_or_init(|| {
            let mut ids: LPooled<Vec<BindId>> = LPooled::take();
            self.captured_ids(&mut |id| ids.push(id));
            Lives::capture_lambda(lives, self.id, ids.drain(..))
        });
    }

    pub(crate) fn captured_ids(&self, f: &mut impl FnMut(BindId)) {
        if let Some(captures) = self.table.captures() {
            for capture in captures {
                if let Some(id) = capture.id(&self.env, &self.scope.lexical) {
                    f(id);
                }
            }
        }
    }

    /// Visit every type stored in this definition's `DefTable` and nested
    /// lambdas' `DefTable`s.
    pub(crate) fn for_each_table_type(&self, f: &mut dyn FnMut(&str, &Type)) {
        let Some(tables) = self.table.get() else { return };
        let imaged = DefTable::imaged(tables);
        let mut work: SmallVec<[&DefTable; 4]> = SmallVec::from_iter([&*tables.table]);
        if !SArc::ptr_eq(&imaged, &tables.table) {
            work.push(&*imaged);
        }
        while let Some(table) = work.pop() {
            for t in table.types.values() {
                f("types", t);
            }
            for ts in table.aux.values() {
                for t in ts.iter() {
                    f("aux", t);
                }
            }
            for t in table.formals.iter() {
                f("formals", t);
            }
            for ft in table.ftypes.values() {
                f("ftypes", &Type::Fn(ft.clone()));
            }
            for ps in table.copies.values() {
                for (_, t) in ps.iter() {
                    f("copies", t);
                }
            }
            for inner in table.lambdas.values() {
                work.push(inner);
            }
        }
    }

    /// Visit every `(Option<ExprId>, &Type)` stored in this definition's
    /// `DefTable` and lexically nested lambdas' `DefTable`s.
    pub(crate) fn for_each_table_expr_type(
        &self,
        f: &mut dyn FnMut(Option<ExprId>, &Type),
    ) {
        let Some(tables) = self.table.get() else { return };
        let imaged = DefTable::imaged(tables);
        let mut work: SmallVec<[&DefTable; 4]> = SmallVec::from_iter([&*tables.table]);
        if !SArc::ptr_eq(&imaged, &tables.table) {
            work.push(&*imaged);
        }
        while let Some(table) = work.pop() {
            for (&id, t) in table.types.iter() {
                f(Some(id), t);
            }
            for (&id, ts) in table.aux.iter() {
                for t in ts.iter() {
                    f(Some(id), t);
                }
            }
            for t in table.formals.iter() {
                f(None, t);
            }
            for (&id, ft) in table.ftypes.iter() {
                f(Some(id), &Type::Fn(ft.clone()));
            }
            for (&id, ps) in table.copies.iter() {
                for (_, t) in ps.iter() {
                    f(Some(id), t);
                }
            }
            for inner in table.lambdas.values() {
                work.push(inner);
            }
        }
    }

    /// Record every expression's written span and type snapshot from this
    /// definition's check (`DefTable`), including defaults and nested lambdas.
    pub(crate) fn record_expr_types(&self, out: &mut Vec<ExprTypeSite>) {
        let Some(tables) = self.table.get() else { return };
        let table = DefTable::imaged(tables);
        let mut seen: LPooled<AHashSet<ExprId>> = LPooled::take();
        let share = self.shared.get();
        for a in self.argspec.iter() {
            if let Some(d) = a.kind.default() {
                table.record_expr(d, Some(share), &mut seen, out);
            }
        }
        if let Some(body) = self.origin.body_expr() {
            table.record_expr(body, Some(share), &mut seen, out);
        }
    }

    /// Degrade the conservative facts by `facts`; they never improve.
    pub(crate) fn join_facts(&self, facts: LambdaFacts) {
        let mut f = self.facts.lock();
        *f = f.join(facts);
    }

    /// Degrade both proven and conservative facts by `facts`.
    pub(crate) fn join_proven_facts(&self, facts: LambdaFacts) {
        {
            let mut k = self.known_facts.lock();
            *k = k.join(facts);
        }
        self.join_facts(facts);
    }

    /// The effect facts of a checked default lambda literal recorded in this
    /// definition's table.
    pub(crate) fn default_lambda_facts(&self, id: ExprId) -> Option<LambdaFacts> {
        self.table.get()?.table.default_lambda_facts(id)
    }

    /// Whether the definition is a Rust builtin's.
    pub(crate) fn is_builtin(&self) -> bool {
        self.builtin_name().is_some()
    }

    /// Whether the definition is a collection intrinsic (`'array_map`, ..).
    pub(crate) fn is_collection(&self) -> bool {
        matches!(self.origin, DefOrigin::Source { kind: DefKind::Collection(_), .. })
    }

    /// Whether the definition's body calls a function parameter (its own or captured).
    pub(crate) fn calls_param(&self) -> bool {
        let pc = self.param_calls.lock();
        pc.own || !pc.captured.is_empty()
    }

    /// The Rust builtin the definition is, by its registered name.
    pub(crate) fn builtin_name(&self) -> Option<&ArcStr> {
        match &self.origin {
            DefOrigin::Source { kind: DefKind::BuiltIn(name), .. } => Some(name),
            _ => None,
        }
    }

    /// Unskolemize every `held` nested definition (and its captured binds)
    /// reachable from `self.shared` so no `Type::Rigid` of `group_id` survives
    /// into runtime state or a program image.
    pub(super) fn unskolemize_held(
        &self,
        ctx: &mut CompileCtx,
        group_id: RigidGroupId,
        replacement: &[TVar],
        graphs: &mut SchemeRemapMap,
    ) {
        let mut memo = RewriteMemo::new();
        self.rewrite_held(
            ctx,
            &mut HeldRewrite::Unskolemize {
                group_id,
                replacement,
                graphs,
                memo: &mut memo,
            },
        );
    }

    /// Apply a sealed scheme's `(map, graphs)` to every `held` nested
    /// definition (and its captured binds, unresolved trait calls, and pending
    /// names) reachable from `self.shared`.
    pub(super) fn seal_held(
        &self,
        ctx: &mut CompileCtx,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
    ) {
        let mut memo = RewriteMemo::new();
        self.rewrite_held(ctx, &mut HeldRewrite::Seal { map, graphs, memo: &mut memo });
    }

    fn rewrite_held(&self, ctx: &mut CompileCtx, rw: &mut HeldRewrite<'_>) {
        let mut held_ids: SmallVec<[LambdaId; 4]> = SmallVec::new();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut work: LPooled<Vec<BodyShare>> = LPooled::take();
        work.push(self.shared.get().clone());
        while let Some(share) = work.pop() {
            if !seen.insert(SArc::as_ptr(&share) as usize) {
                continue;
            }
            let mut l = share.lock();
            if let Some(held) = &mut l.held {
                for b in held.binds.iter_mut() {
                    rw.pre_type(&b.typ);
                    if let Some(t) = rw.typ(&b.typ) {
                        *b = Arc::new(Bind { typ: t, ..(**b).clone() });
                    }
                }
                held_ids.push(held.id);
            }
            work.extend(l.literals.values().cloned());
        }
        for hid in held_ids.iter().copied() {
            let rebuilt = {
                let Some(inner) =
                    ctx.lambda_defs.get(&hid).and_then(|v| v.downcast_ref::<LambdaDef>())
                else {
                    continue;
                };
                let cur_sig = inner.sig();
                let ty = Type::Fn(cur_sig.clone());
                rw.pre_type(&ty);
                let new_typ = rw.fntyp(cur_sig).map(TypArc::new);
                let new_table = inner.table.get().and_then(|ts| {
                    rw.table(&ts.table).map(|t| {
                        let dt = DefTables::default();
                        dt.set(super::table::Tables {
                            table: SArc::new(t),
                            outer: ts.outer.clone(),
                        });
                        SArc::new(dt)
                    })
                });
                let new_enclosing = match &inner.origin {
                    DefOrigin::Source { data, .. } => {
                        data.get().and_then(|d| rw.around(&d.enclosing))
                    }
                    DefOrigin::Runtime(_) => None,
                };
                if new_typ.is_none() && new_table.is_none() && new_enclosing.is_none() {
                    continue;
                }
                let DefOrigin::Source { flags, data, .. } = &inner.origin else {
                    continue;
                };
                let Some(src) = data.get() else { continue };
                let enclosing = new_enclosing.unwrap_or_else(|| src.enclosing.clone());
                let rebuilt = LambdaDef::of_source(
                    inner.id,
                    inner.env.clone(),
                    inner.scope.clone(),
                    inner.argspec.clone(),
                    new_typ.unwrap_or_else(|| cur_sig.clone()),
                    new_table.unwrap_or_else(|| inner.table.clone()),
                    inner.shared.get().clone(),
                    *inner.known_facts.lock(),
                    inner.param_calls.lock().clone(),
                    *inner.recursion.lock(),
                    inner.source,
                    inner.level,
                    src.body.clone(),
                    *flags,
                    src.spec.clone(),
                    enclosing,
                );
                rebuilt.join_facts(*inner.facts.lock());
                if let Some(bid) = inner.bind_id.get().copied() {
                    let _ = rebuilt.bind_id.set(bid);
                }
                if let Some(tm) = inner.trait_method.get().cloned() {
                    let _ = rebuilt.trait_method.set(tm);
                }
                rebuilt
            };
            let wrapped = ctx.registry.lambdawrap.wrap(rebuilt);
            ctx.lambda_defs.insert(hid, wrapped);
        }
        let mut updated_calls: SmallVec<[(LambdaId, crate::UnresolvedTraitCalls); 2]> =
            SmallVec::new();
        {
            let calls = ctx.unresolved_trait_calls.lock();
            for id in std::iter::once(self.id).chain(held_ids.iter().copied()) {
                let Some(utc) = calls.get(&id) else { continue };
                let mut changed = false;
                let items = utc
                    .0
                    .iter()
                    .map(|(m, ty)| {
                        let new_ty = ty.as_ref().map(|t| match rw.typ(t) {
                            Some(u) => {
                                changed = true;
                                u
                            }
                            None => t.clone(),
                        });
                        (*m, new_ty)
                    })
                    .collect();
                if changed {
                    updated_calls.push((id, crate::UnresolvedTraitCalls(items)));
                }
            }
        }
        if !updated_calls.is_empty() {
            let mut calls = ctx.unresolved_trait_calls.lock();
            for (id, utc) in updated_calls {
                calls.insert(id, utc);
            }
        }
        for p in ctx.pending_names.iter_mut() {
            match p {
                crate::Pending::Name(tr, _) => {
                    let mut changed = false;
                    let params: SmallVec<[Type; 4]> = tr
                        .params
                        .iter()
                        .map(|t| match rw.typ(t) {
                            Some(u) => {
                                changed = true;
                                u
                            }
                            None => t.clone(),
                        })
                        .collect();
                    if changed {
                        *tr = tr.with_params(crate::TypSlice::from_iter(params));
                    }
                }
                crate::Pending::Body(t, _)
                | crate::Pending::Written(t, _)
                | crate::Pending::Raise { raised: t, .. }
                | crate::Pending::SilentCatch { binder: t, .. } => {
                    if let Some(u) = rw.typ(t) {
                        *t = u;
                    }
                }
                crate::Pending::Typedef(..) => (),
            }
        }
    }

    /// Build an instance of this definition at a call site (or definition check).
    /// Typecheck a source definition's body at a synthetic argument signature
    /// (`sig`, `args`) without modifying its recorded table, facts, or IDE
    /// state, discarding the temporary instance on exit. Used to verify that a
    /// parametric `Eq`/`Ord` impl method typechecks over unions of instances.
    pub(crate) fn check_body_at_union(
        &self,
        ctx: &mut CompileCtx,
        sig: TypArc<FnType>,
        args: &mut [Node],
    ) -> Result<()> {
        let DefOrigin::Source { data, body_lexical, .. } = &self.origin else {
            return Ok(());
        };
        let Some(source) = data.get() else {
            return Ok(());
        };
        let SourceData { body, spec, enclosing } = source;
        let DefBody::Expr(body) = body else {
            return Ok(());
        };
        let lexical = body_lexical
            .get_or_init(|| self.scope.append_place("fn", spec, None).lexical)
            .clone();
        let scope = Scope { lexical, ..Scope::root() };
        let (mut ide_bind_mark, mut ide_field_ref_mark, mut ide_held_mark) = (0, 0, 0);
        ctx.env.with_ide(|ide| {
            ide_bind_mark = ide.binds.len();
            ide_field_ref_mark = ide.field_refs.len();
            ide_held_mark = ide.held.len();
        });
        ctx.def_gate_depth += 1;
        let res = ctx.with_restored(self.env.clone(), |ctx| {
            let compiling = BodyCompile {
                share: self.shared.get().clone(),
                checking: true,
                seed_specs: true,
                types: None,
                around: enclosing.clone(),
            };
            let outer = ctx.body.replace(compiling);
            let built = GXLambda::new(
                ctx,
                CFlag::CheckOnly.into(),
                self.id,
                sig,
                super::instance::Typing::Definition,
                self.argspec.clone(),
                args,
                &scope,
                ExprId::new(),
                body.as_ref().clone(),
            );
            ctx.body = outer;
            let mut f = built?;
            let checked = f.typecheck0(ctx, args);
            ctx.discard_apply(Box::new(f));
            checked
        });
        ctx.def_gate_depth -= 1;
        ctx.env.with_ide(|ide| {
            ide.binds.truncate(ide_bind_mark);
            ide.field_refs.truncate(ide_field_ref_mark);
            ide.held.truncate(ide_held_mark);
        });
        res
    }

    pub(crate) fn instantiate(
        &self,
        scope: &Scope,
        ctx: &mut CompileCtx,
        args: &mut [Node],
        mode: BindMode<'_>,
        tid: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let DefOrigin::Source { flags, data, body_lexical, .. } = &self.origin else {
            let DefOrigin::Runtime(init) = &self.origin else { unreachable!() };
            return init(scope, ctx, args, mode, tid);
        };
        let Some(source) = data.get() else {
            bail!("a restored definition's body did not decode")
        };
        let SourceData { body, spec, enclosing } = source;
        let lexical = body_lexical
            .get_or_init(|| self.scope.append_place("fn", spec, None).lexical)
            .clone();
        let env = match mode {
            BindMode::Definition => self.env.clone(),
            BindMode::Static { .. } => {
                let mut env = self.env.called_in(&scope.load);
                ctx.env.name_kept_impls(&mut env);
                env
            }
            BindMode::Dynamic(_, kept) => {
                let mut env = self.env.called_in(&scope.load);
                if let Some(kept) = kept {
                    kept.name_in(&mut env)
                }
                env
            }
        };
        let def_typ = match mode {
            BindMode::Definition => {
                ctx.rec_defs.get(&self.id).cloned().unwrap_or_else(|| self.sig().clone())
            }
            _ => self.sig().clone(),
        };
        // the definition's names, the call site's handlers
        let scope =
            Scope { dynamic: scope.dynamic.clone(), lexical, load: env.load.clone() };
        ctx.with_restored(env, |ctx| match body {
            DefBody::Expr(body) => {
                let share = self.shared.get().clone();
                let checking = matches!(mode, BindMode::Definition);
                let was_seeded = std::mem::replace(&mut share.lock().specs_seeded, true);
                let compiling = BodyCompile {
                    share,
                    checking,
                    seed_specs: checking || !was_seeded,
                    types: None,
                    around: enclosing.clone(),
                };
                let outer = ctx.body.replace(compiling);
                let instance =
                    instantiate(ctx, mode, &def_typ, &self.table, |ctx, typ, typing| {
                        GXLambda::new(
                            ctx,
                            *flags,
                            self.id,
                            typ,
                            typing,
                            self.argspec.clone(),
                            args,
                            &scope,
                            tid,
                            body.as_ref().clone(),
                        )
                    });
                ctx.body = outer;
                instance
            }
            DefBody::Collection(intrinsic) => {
                let prototype =
                    *self.shared.get().lock().prototype.get_or_insert_with(ExprId::new);
                instantiate(ctx, mode, &def_typ, &self.table, |ctx, typ, typing| {
                    GXLambda::new_collection(
                        ctx,
                        self.id,
                        typ,
                        typing,
                        self.argspec.clone(),
                        args.len(),
                        &scope,
                        tid,
                        spec.clone(),
                        *intrinsic,
                        prototype,
                    )
                })
            }
            DefBody::BuiltIn(name) => {
                let (init, arity) = match ctx.registry.builtins.get(&**name) {
                    Some(b) => (b.init, b.arity),
                    None if ctx.env.ide.is_lsp() => (UnknownBuiltIn::init as _, None),
                    None => bail!("unknown builtin function {name}"),
                };
                let typ = instance_type(ctx, mode, &def_typ)?;
                debug_assert!(
                    arity.is_none_or(|a| a.matches_fn(&typ)),
                    "builtin {name} instantiated with mismatched arity: typ={typ}, arity={arity:?}"
                );
                let resolved = match mode {
                    BindMode::Definition => None,
                    BindMode::Static { .. } | BindMode::Dynamic(..) => Some(&*typ),
                };
                let apply = init(ctx, &def_typ, resolved, &scope, args, tid)?;
                let builtin = BuiltInLambda::with(typ, name.clone(), apply);
                Ok(Box::new(builtin) as Box<_>)
            }
        })
    }

    /// `f` compiling an expression the signature holds, a labeled
    /// default: a type it writes names the variables of the definitions
    /// around this one, as the signature does.
    pub(crate) fn in_signature<T>(
        &self,
        ctx: &mut CompileCtx,
        types: Option<InstanceTypes>,
        f: impl FnOnce(&mut CompileCtx) -> T,
    ) -> T {
        let around = match &self.origin {
            DefOrigin::Source { data, .. } => {
                data.get().map(|d| d.enclosing.clone()).unwrap_or_else(Around::nothing)
            }
            DefOrigin::Runtime(_) => Around::nothing(),
        };
        let outer_checking = ctx.body.as_ref().is_some_and(|b| b.checking);
        let outer = ctx.body.replace(BodyCompile {
            share: self.shared.get().clone(),
            checking: types.is_none() || outer_checking,
            seed_specs: false,
            types,
            around,
        });
        let r = f(ctx);
        ctx.body = outer;
        r
    }
}

impl fmt::Debug for LambdaDef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.origin.spec() {
            Some(spec) => write!(f, "{spec}"),
            None => write!(f, "{}", self.sig()),
        }
    }
}

enum HeldRewrite<'a> {
    Unskolemize {
        group_id: RigidGroupId,
        replacement: &'a [TVar],
        graphs: &'a mut SchemeRemapMap,
        memo: &'a mut RewriteMemo,
    },
    Seal {
        map: &'a AHashMap<usize, Type>,
        graphs: &'a mut SchemeRemapMap,
        memo: &'a mut RewriteMemo,
    },
}

impl HeldRewrite<'_> {
    fn pre_type(&mut self, t: &Type) {
        match self {
            Self::Unskolemize { group_id, replacement, graphs, memo } => {
                unskolemize_reachable_cells_memo(
                    &[t],
                    &[],
                    *group_id,
                    replacement,
                    graphs,
                    memo,
                );
            }
            Self::Seal { map, graphs, memo } => {
                seal_reachable_cells_memo(&[t], &[], map, graphs, memo);
            }
        }
    }

    fn typ(&mut self, t: &Type) -> Option<Type> {
        match self {
            Self::Unskolemize { group_id, replacement, graphs, memo } => {
                t.unskolemize_memo(*group_id, replacement, graphs, memo)
            }
            Self::Seal { map, graphs, memo } => t.seal_with_memo(map, graphs, memo),
        }
    }

    fn fntyp(&mut self, ft: &FnType) -> Option<FnType> {
        match self {
            Self::Unskolemize { group_id, replacement, graphs, memo } => {
                ft.unskolemize_memo(*group_id, replacement, graphs, memo)
            }
            Self::Seal { map, graphs, memo } => ft.seal_with_memo(map, graphs, memo),
        }
    }

    fn table(&mut self, table: &DefTable) -> Option<DefTable> {
        match self {
            Self::Unskolemize { group_id, replacement, graphs, .. } => {
                table.unskolemized(*group_id, replacement, graphs)
            }
            Self::Seal { map, graphs, .. } => table.sealed(map, graphs),
        }
    }

    fn around(&mut self, around: &Around) -> Option<Around> {
        match self {
            Self::Unskolemize { group_id, replacement, graphs, memo } => {
                around.unskolemized(*group_id, replacement, graphs, memo)
            }
            Self::Seal { map, graphs, memo } => around.sealed(map, graphs, memo),
        }
    }
}

impl PartialEq for LambdaDef {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
    }
}

impl Eq for LambdaDef {}

/// Functions have no order (`Ordered` refuses them); under `Any` one orders
/// by its id, minted in run order, so such an order is nondeterministic.
impl PartialOrd for LambdaDef {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.id.cmp(&other.id))
    }
}

impl Ord for LambdaDef {
    fn cmp(&self, other: &Self) -> Ordering {
        self.id.cmp(&other.id)
    }
}

impl Hash for LambdaDef {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.id.hash(state)
    }
}

impl Pack for LambdaDef {
    fn encoded_len(&self) -> usize {
        0
    }

    fn encode(&self, _buf: &mut impl BufMut) -> Result<(), PackError> {
        Err(PackError::Application(0))
    }

    fn decode(_buf: &mut impl Buf) -> Result<Self, PackError> {
        Err(PackError::Application(0))
    }
}
