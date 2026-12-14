use super::{
    Nop, WakeBit,
    callsite::{CallSite, Feeds, QuietAtRoot, publish_production},
    collection::CollectionIntrinsic,
    compiler::{compile, compile_sink},
    error::RaiseProbe,
    pattern::{Holder, StructPatternNode, rigid_refusal},
    produce_constant,
    select::ArmDiscriminants,
    solving,
};
use crate::{
    AddrSet, Apply, ApplyView, BindId, BindMode, CFlag, CompileCtx, ExecCtx, Gc, GcSlice,
    InitFn, LambdaId, LambdaInstanceId, Node, NodeView, Refs, Scope, SourcePosition,
    TagValue, Update, bailat, dbgenv,
    effects::{LambdaFacts, NoLoop, RecursionKind},
    env::{Bind, Env, Lexical},
    explain::{Because, Explain},
    expr::{
        self, Arg, ArgKind, At, Expr, ExprId, ExprKind, LambdaBody, ModPath, Origin,
        WrittenPath,
    },
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr, adapt_call_result},
    },
    ide::{ExprTypeSite, HeldSpan, Ide, ModuleRefSite},
    image::{
        self, ImageBuf, ImageDecoder, lexical_decode, lexical_encode,
        nodes::{NodeTag, decode_node, put_tag},
    },
    profile::{self, Phase},
    prune::BoundaryRef,
    reference::{Captures, Lives},
    stack::ensure_sufficient,
    typ::{
        DefaultType, FnArgKind, FnArgType, FnType, ResolvedRef, TVar, TraitId, Type,
        TypeMismatch, bounds, check_bounds_acyclic,
        tvar::{AtLevel, Declaring, Level, RigidGate, current_level},
    },
    wrap,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack, PackError, encode_varint},
    path::Path,
};
use netidx_value::Value;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cmp::Ordering,
    fmt,
    hash::Hash,
    mem,
    num::NonZeroUsize,
    sync::{Arc as SArc, OnceLock, Weak},
};
use triomphe::Arc;

/// What a definition's check settled, by the expression id of each node
/// of its body: an instance takes its types from here instead of checking
/// again. An id two nodes share has no row.
#[derive(Debug, Default)]
pub struct DefTable {
    /// Only closed rows may share discriminants across substitutions.
    discriminants: Mutex<AHashMap<ExprId, Option<Arc<ArmDiscriminants>>>>,
    types: AHashMap<ExprId, Type>,
    ftypes: AHashMap<ExprId, FnType>,
    /// What a node derives beside its own type, in the order the node
    /// lists it: a select's arm predicates and pattern binds, a catch's
    /// error binds, what a `?` or `$` strips.
    aux: AHashMap<ExprId, Box<[Type]>>,
    /// The types the check gave the names of the formals taken apart, in
    /// the formals' order, each in [`StructPatternNode::ids`] order.
    formals: Box<[Type]>,
    /// The table of each lambda literal of the body, by its id.
    lambdas: AHashMap<ExprId, SArc<DefTable>>,
    /// The typedefs the rows name, owned here: a block's is in the env
    /// only while the block compiles, and the registry of block types
    /// holds it weakly.
    typedefs: Vec<SArc<ResolvedRef>>,
    /// The body's own effect facts (`analysis::def_body_facts`), which
    /// every definition this table types starts from.
    facts: LambdaFacts,
    /// The body's calls through its own parameters, and the enclosing
    /// definitions' parameters it calls, by definition and position, which
    /// an instance resolves to its own formals (`ParamCalls`).
    calls_own: bool,
    calls_captured: Box<[(ExprId, u32)]>,
    captures: Box<[Captured]>,
    /// The rows of the labeled defaults' nodes, which `settle_open` leaves
    /// open: a call's bind narrows them by its own view of the label. Only
    /// the definition's check reads it.
    defaults: AHashSet<ExprId>,
    /// Under a check by bounds, the copy of a generic binding's scheme
    /// each call site through a read of it took, by the address of the
    /// scheme's cell each copies: an instance's call is an instance of
    /// that copy as the instance has it. Not imaged: a restored
    /// definition's calls find their instances' types again.
    copies: AHashMap<ExprId, Box<[(usize, TVar)]>>,
    /// Which parameters the body's text writes, by position
    /// ([`Self::written`]): read off the body by its first instance.
    written: OnceLock<Box<[bool]>>,
    /// The binding each `Ref` in the definition's check names, recorded
    /// only under `CFlag::CheckOnly` for `record_expr_types`. Not imaged.
    ref_binds: AHashMap<ExprId, BindId>,
}

impl Drop for DefTable {
    fn drop(&mut self) {
        if self.lambdas.is_empty() {
            return;
        }
        let mut work: LPooled<Vec<SArc<DefTable>>> = LPooled::take();
        work.extend(self.lambdas.drain().map(|(_, t)| t));
        while let Some(t) = work.pop() {
            if let Ok(mut inner) = SArc::try_unwrap(t) {
                work.extend(inner.lambdas.drain().map(|(_, child)| child));
            }
        }
    }
}

#[derive(Debug, Clone, netidx_derive::Pack)]
struct Captured {
    up: u32,
    path: ModPath,
    name: CompactString,
}

impl Captured {
    fn new(scope: &ModPath, binding: ModPath, name: CompactString) -> Self {
        let common = Path::parts(&scope.0)
            .zip(Path::parts(&binding.0))
            .take_while(|(a, b)| a == b)
            .count();
        Self {
            up: (Path::levels(&scope.0) - common) as u32,
            path: ModPath::from_iter(Path::parts(&binding.0).skip(common)),
            name,
        }
    }

    fn id(&self, env: &Lexical, scope: &ModPath) -> Option<BindId> {
        let base = Path::dirnames(&scope.0).rev().nth(self.up as usize)?;
        let mut path: LPooled<String> = LPooled::take();
        let scope = if &*self.path.0 == "/" {
            base
        } else {
            path.push_str(base.trim_end_matches('/'));
            path.push_str(&self.path.0);
            path.as_str()
        };
        env.binds.get(scope).and_then(|bs| bs.get(&self.name)).copied()
    }
}

/// One instance's cell map, shared with the lambdas its body defines:
/// their own instances read the enclosing body's cells through it.
type Known = SArc<Mutex<AHashMap<usize, TVar>>>;

/// What a definition's instances substitute: its table and, for a lambda
/// defined in an instance, the enclosing instance's map, through which
/// the table's cells of the enclosing definition are renamed first.
#[derive(Debug, Clone)]
pub struct Tables {
    table: SArc<DefTable>,
    outer: Option<Known>,
}

/// Which rows of a [`DefTable`] a walk takes.
enum RowsOf<'a> {
    /// Every row, the formals' included.
    All,
    /// The rows of these nodes.
    Nodes(&'a AHashSet<ExprId>),
}

impl RowsOf<'_> {
    fn has(&self, id: &ExprId) -> bool {
        match self {
            Self::All => true,
            Self::Nodes(ids) => ids.contains(id),
        }
    }
}

/// Each name the formals taken apart bind, in [`DefTable::formals`] order:
/// a formal that is one name is the signature's, and has no row.
fn for_taken_apart(formals: &[StructPatternNode], f: &mut impl FnMut(BindId)) {
    for p in formals.iter().filter(|p| p.single_bind_id().is_none()) {
        p.ids(&mut |id| f(id))
    }
}

impl DefTable {
    fn with(
        types: AHashMap<ExprId, Type>,
        ftypes: AHashMap<ExprId, FnType>,
        aux: AHashMap<ExprId, Box<[Type]>>,
        formals: Box<[Type]>,
        lambdas: AHashMap<ExprId, SArc<DefTable>>,
        typedefs: Vec<SArc<ResolvedRef>>,
        facts: LambdaFacts,
        calls_own: bool,
        calls_captured: Box<[(ExprId, u32)]>,
        captures: Box<[Captured]>,
    ) -> Self {
        Self {
            discriminants: Mutex::default(),
            types,
            ftypes,
            aux,
            formals,
            lambdas,
            typedefs,
            facts,
            calls_own,
            calls_captured,
            captures,
            defaults: AHashSet::default(),
            copies: AHashMap::default(),
            written: OnceLock::new(),
            ref_binds: AHashMap::default(),
        }
    }

    /// Which of `argspec`'s parameters `body` writes via `<-` or `&mut`.
    fn written(&self, argspec: &[Arg], body: &Expr) -> &[bool] {
        self.written.get_or_init(|| {
            let written = super::writes::written_formal_names(argspec, body);
            argspec
                .iter()
                .map(|a| {
                    let mut hit = false;
                    a.pattern.with_names(&mut |n| hit |= written.contains(n.as_str()));
                    hit
                })
                .collect()
        })
    }

    /// Every type the table's rows hold but the signatures'.
    fn rows(&self) -> impl Iterator<Item = &Type> {
        let aux = self.aux.values().flat_map(|ts| ts.iter());
        self.types.values().chain(aux).chain(self.formals.iter())
    }

    /// Every type the table holds: its rows, then each function type's
    /// parts, with whether the part is a constraint.
    fn for_each_type(&self, f: &mut impl FnMut(&Type, bool)) {
        for t in self.rows() {
            f(t, false)
        }
        for ft in self.ftypes.values() {
            ft.for_each_part(&mut |t, constraint| f(t, constraint));
        }
    }

    /// The check of `body`, whose typedefs are in `env`: every type
    /// reference a row holds is resolved there now, so no instance looks
    /// a name up by a scope only this check had (an image relocates the
    /// ids a block's scope is named by, never the names). The body's own
    /// binds are in `checked`, the check's environment.
    fn record(
        body: &Node,
        formals: &[StructPatternNode],
        def_env: &Lexical,
        checked: &Env,
        facts: LambdaFacts,
        calls_own: bool,
        calls_captured: Box<[(ExprId, u32)]>,
        captures: &mut AHashSet<(ModPath, CompactString)>,
        record_binds: bool,
    ) -> Self {
        let mut table = Self::default();
        table.facts = facts;
        table.calls_own = calls_own;
        table.calls_captured = calls_captured;
        table.add_rows(body, checked, record_binds, &mut |n| {
            capture_names(n, def_env, checked, captures)
        });
        let mut taken: LPooled<Vec<Type>> = LPooled::take();
        for_taken_apart(formals, &mut |id| {
            taken.push(checked.by_id.get(&id).map_or(Type::Bottom, |b| b.typ.clone()))
        });
        table.formals = Box::from_iter(taken.drain(..));
        table.seed_and_own(def_env, checked, RowsOf::All);
        table
    }

    /// Fill every name the rows `of` hold, in the definition's environment
    /// (a block's own types through the registry of block types), and own
    /// what they name.
    fn seed_and_own(&mut self, def_env: &Lexical, checked: &Env, of: RowsOf) {
        let mut env = checked.clone();
        env.lexical = def_env.clone();
        let mut seen: LPooled<AddrSet> = LPooled::take();
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut defs: LPooled<AHashMap<usize, SArc<ResolvedRef>>> = LPooled::take();
        for r in self.typedefs.drain(..) {
            defs.insert(SArc::as_ptr(&r) as usize, r);
        }
        self.for_each_row(&of, &mut |t| {
            t.seed_refs_seen(&env, &mut seen);
            t.named_defs(&mut cells, &mut defs)
        });
        self.typedefs.extend(defs.drain().map(|(_, r)| r));
    }

    /// Every type the rows `of` hold, signatures' parts included.
    fn for_each_row(&self, of: &RowsOf, f: &mut impl FnMut(&Type)) {
        for (_, t) in self.types.iter().filter(|(id, _)| of.has(id)) {
            f(t)
        }
        for (_, ts) in self.aux.iter().filter(|(id, _)| of.has(id)) {
            ts.iter().for_each(&mut *f)
        }
        for (_, ft) in self.ftypes.iter().filter(|(id, _)| of.has(id)) {
            ft.for_each_part(&mut |t, _| f(t))
        }
        if let RowsOf::All = of {
            self.formals.iter().for_each(&mut *f)
        }
    }

    /// The rows of the definition's labeled defaults as its check
    /// compiled them: a call's bind types its default from them, as an
    /// instance types its body.
    fn record_defaults(
        &mut self,
        defaults: &[Node],
        def_env: &Lexical,
        checked: &Env,
        record_binds: bool,
    ) {
        let mut ids: LPooled<AHashSet<ExprId>> = LPooled::take();
        for n in defaults {
            self.add_rows(n, checked, record_binds, &mut |n| {
                ids.insert(n.spec().id);
            });
        }
        if !ids.is_empty() {
            self.seed_and_own(def_env, checked, RowsOf::Nodes(&ids));
            self.defaults.extend(ids.drain());
        }
    }

    /// A row for each node of the tree at `root`, `visit`ing each; an id
    /// two nodes share has none.
    fn add_rows(
        &mut self,
        root: &Node,
        checked: &Env,
        record_binds: bool,
        visit: &mut impl FnMut(&Node),
    ) {
        let mut shared: LPooled<AHashSet<ExprId>> = LPooled::take();
        fusion::for_each_node(root, &mut |n| {
            visit(n);
            let id = n.spec().id;
            if self.types.insert(id, n.typ().clone()).is_some() {
                shared.insert(id);
            }
            match n.view() {
                NodeView::Ref(r) if record_binds => {
                    self.ref_binds.insert(id, r.id);
                }
                NodeView::CallSite(cs) => {
                    if let Some(ft) = cs.ftype.as_ref() {
                        self.ftypes.insert(id, (**ft).clone());
                    }
                    if let Some(copies) = cs.copies() {
                        let pairs = copies.iter().map(|(a, v)| (*a, v.clone()));
                        self.copies.insert(id, pairs.collect());
                    }
                }
                NodeView::Lambda(l) => {
                    let def = l.def_value().downcast_ref::<LambdaDef>();
                    if let Some(t) = def.and_then(|d| d.table.get()) {
                        self.lambdas.insert(id, t.table.clone());
                    }
                }
                NodeView::Select(s) => {
                    self.aux.insert(id, s.aux_types(checked));
                }
                NodeView::Catch(c) => {
                    self.aux.insert(id, c.aux_types(checked));
                }
                NodeView::Bind(b) if b.pattern.single_bind_id().is_none() => {
                    self.aux.insert(id, b.aux_types(checked));
                }
                NodeView::Qop(q) => {
                    self.aux.insert(id, Box::new([q.strip.removed()]));
                }
                _ => (),
            }
        });
        for id in shared.drain() {
            self.types.remove(&id);
            self.ftypes.remove(&id);
            self.lambdas.remove(&id);
            self.aux.remove(&id);
            self.copies.remove(&id);
            self.ref_binds.remove(&id);
        }
    }

    fn own_typedefs(&mut self) {
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut defs: LPooled<AHashMap<usize, SArc<ResolvedRef>>> = LPooled::take();
        for r in self.typedefs.drain(..) {
            defs.insert(SArc::as_ptr(&r) as usize, r);
        }
        self.for_each_type(&mut |t, _| t.named_defs(&mut cells, &mut defs));
        self.typedefs.extend(defs.drain().map(|(_, r)| r));
    }

    /// The table an image carries for `tables`: a lambda an instance
    /// defined has its rows specialized through the enclosing instance's map
    /// already, as its instances read them.
    fn imaged(tables: &Tables) -> SArc<DefTable> {
        match &tables.outer {
            None => tables.table.clone(),
            Some(outer) => {
                let mut map = outer.lock().clone();
                SArc::new(tables.table.specialized(&mut map))
            }
        }
    }

    fn specialized(&self, known: &mut AHashMap<usize, TVar>) -> DefTable {
        ensure_sufficient(|| {
            let spec_t = |t: &Type, known: &mut AHashMap<usize, TVar>| {
                if bounds::scheme(t) {
                    bounds::specialize(t, known)
                } else {
                    t.rename_with(known)
                }
            };
            let spec_ft = |ft: &FnType, known: &mut AHashMap<usize, TVar>| {
                let t = Type::Fn(Gc::new(ft.clone()));
                match &spec_t(&t, known) {
                    Type::Fn(ft) => (**ft).clone(),
                    _ => unreachable!("specializing a function type"),
                }
            };
            let types =
                self.types.iter().map(|(id, t)| (*id, spec_t(t, known))).collect();
            let ftypes =
                self.ftypes.iter().map(|(id, ft)| (*id, spec_ft(ft, known))).collect();
            let aux = self
                .aux
                .iter()
                .map(|(id, ts)| (*id, ts.iter().map(|t| spec_t(t, known)).collect()))
                .collect();
            let formals = self.formals.iter().map(|t| spec_t(t, known)).collect();
            let lambdas = self
                .lambdas
                .iter()
                .map(|(id, t)| (*id, SArc::new(t.specialized(known))))
                .collect();
            let mut table = DefTable::with(
                types,
                ftypes,
                aux,
                formals,
                lambdas,
                self.typedefs.clone(),
                self.facts,
                self.calls_own,
                self.calls_captured.clone(),
                self.captures.clone(),
            );
            table.ref_binds = self.ref_binds.clone();
            table.own_typedefs();
            table
        })
    }

    /// This table with an enclosing definition's cells renamed through
    /// `known`, its lambdas' tables included, which name them too.
    fn renamed(&self, known: &AHashMap<usize, TVar>) -> DefTable {
        ensure_sufficient(|| {
            let mut table = DefTable::with(
                self.types.iter().map(|(id, t)| (*id, t.rename_with(known))).collect(),
                self.ftypes.iter().map(|(id, ft)| (*id, ft.rename_with(known))).collect(),
                self.aux
                    .iter()
                    .map(|(id, ts)| {
                        (*id, ts.iter().map(|t| t.rename_with(known)).collect())
                    })
                    .collect(),
                self.formals.iter().map(|t| t.rename_with(known)).collect(),
                self.lambdas
                    .iter()
                    .map(|(id, t)| (*id, SArc::new(t.renamed(known))))
                    .collect(),
                self.typedefs.clone(),
                self.facts,
                self.calls_own,
                self.calls_captured.clone(),
                self.captures.clone(),
            );
            let rename =
                |v: &TVar| known.get(&v.cell_addr()).cloned().unwrap_or(v.clone());
            table.copies = self
                .copies
                .iter()
                .map(|(id, cs)| (*id, cs.iter().map(|(a, v)| (*a, rename(v))).collect()))
                .collect();
            table.ref_binds = self.ref_binds.clone();
            table.own_typedefs();
            table
        })
    }

    fn record_expr(
        &self,
        e: &Expr,
        share: Option<&BodyShare>,
        seen: &mut AHashSet<ExprId>,
        out: &mut Vec<ExprTypeSite>,
    ) {
        ensure_sufficient(|| {
            if let Some(t) = self.types.get(&e.id) {
                out.push(ExprTypeSite {
                    ori: e.ori.clone(),
                    pos: e.pos,
                    end: e.end.get(),
                    typ: t.snapshot(),
                    cell: matches!(t, Type::TVar(_)),
                    bind: self.ref_binds.get(&e.id).copied(),
                });
            }
            if let ExprKind::Lambda(lam) = &e.kind {
                if let Some(inner_table) = self.lambdas.get(&e.id) {
                    let inner_share =
                        share.and_then(|s| s.lock().literals.get(&e.id).cloned());
                    for a in lam.args.iter() {
                        if let Some(d) = a.kind.default() {
                            inner_table.record_expr(d, inner_share.as_ref(), seen, out);
                        }
                    }
                    if let LambdaBody::Expr(body) = &lam.body {
                        inner_table.record_expr(body, inner_share.as_ref(), seen, out);
                    }
                }
                return;
            }
            if let Some(lowered) =
                share.and_then(|s| s.lock().lowerings.get(&e.id).cloned())
                && seen.insert(e.id)
            {
                self.record_expr(&lowered, share, seen, out);
                return;
            }
            e.for_each_child(&mut |c| self.record_expr(c, share, seen, out));
        })
    }

    fn image_encode(
        table: &SArc<DefTable>,
        buf: &mut impl BufMut,
    ) -> Result<(), PackError> {
        let key = SArc::as_ptr(table) as usize;
        image::object_encode(
            &key,
            |k| (*k, table.clone()),
            |e| &mut e.ext::<image::Compiled>().def_tables,
            buf,
            |buf| {
                encode_varint(table.types.len() as u64, buf);
                for (id, t) in table.types.iter() {
                    id.encode(buf)?;
                    t.encode(buf)?;
                }
                encode_varint(table.ftypes.len() as u64, buf);
                for (id, ft) in table.ftypes.iter() {
                    id.encode(buf)?;
                    ft.encode(buf)?;
                }
                encode_varint(table.aux.len() as u64, buf);
                for (id, ts) in table.aux.iter() {
                    id.encode(buf)?;
                    encode_varint(ts.len() as u64, buf);
                    for t in ts.iter() {
                        t.encode(buf)?;
                    }
                }
                encode_varint(table.formals.len() as u64, buf);
                for t in table.formals.iter() {
                    t.encode(buf)?;
                }
                encode_varint(table.lambdas.len() as u64, buf);
                for (id, l) in table.lambdas.iter() {
                    id.encode(buf)?;
                    Self::image_encode(l, buf)?;
                }
                encode_varint(table.typedefs.len() as u64, buf);
                for r in table.typedefs.iter() {
                    image::resolved_encode(r, buf)?;
                }
                encode_varint(table.captures.len() as u64, buf);
                for capture in &table.captures {
                    capture.encode(buf)?;
                }
                table.facts.encode(buf)?;
                table.calls_own.encode(buf)?;
                encode_varint(table.calls_captured.len() as u64, buf);
                for (source, i) in table.calls_captured.iter() {
                    source.encode(buf)?;
                    i.encode(buf)?;
                }
                Ok(())
            },
        )
    }

    fn image_decode(buf: &mut impl Buf) -> Result<SArc<DefTable>, PackError> {
        graphix_types::image::with_decode_depth(|| {
            ensure_sufficient(|| {
                image::foreign_decode(
                    buf,
                    |sub| {
                        let n = image::count_decode(sub)?;
                        let mut types = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            types.insert(ExprId::decode(sub)?, Type::decode(sub)?);
                        }
                        let n = image::count_decode(sub)?;
                        let mut ftypes = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            ftypes.insert(ExprId::decode(sub)?, FnType::decode(sub)?);
                        }
                        let n = image::count_decode(sub)?;
                        let mut aux = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            let id = ExprId::decode(sub)?;
                            let m = image::count_decode(sub)?;
                            let mut ts = Vec::with_capacity(image::prealloc(m));
                            for _ in 0..m {
                                ts.push(Type::decode(sub)?);
                            }
                            aux.insert(id, ts.into_boxed_slice());
                        }
                        let n = image::count_decode(sub)?;
                        let mut formals = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            formals.push(Type::decode(sub)?);
                        }
                        let formals = formals.into_boxed_slice();
                        let n = image::count_decode(sub)?;
                        let mut lambdas = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            lambdas
                                .insert(ExprId::decode(sub)?, Self::image_decode(sub)?);
                        }
                        let n = image::count_decode(sub)?;
                        let mut typedefs = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            typedefs.push(image::resolved_decode(sub)?);
                        }
                        let n = image::count_decode(sub)?;
                        let mut captures = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            captures.push(Pack::decode(sub)?);
                        }
                        let captures = captures.into_boxed_slice();
                        let facts = LambdaFacts::decode(sub)?;
                        let calls_own = bool::decode(sub)?;
                        let n = image::count_decode(sub)?;
                        let mut calls_captured = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            calls_captured
                                .push((ExprId::decode(sub)?, u32::decode(sub)?));
                        }
                        let calls_captured = calls_captured.into_boxed_slice();
                        Ok(SArc::new(DefTable::with(
                            types,
                            ftypes,
                            aux,
                            formals,
                            lambdas,
                            typedefs,
                            facts,
                            calls_own,
                            calls_captured,
                            captures,
                        )))
                    },
                    |b| Self::image_decode(b),
                )
            })
        })
    }
}

/// A definition's check tables as an image writes them, `None` for a
/// definition with none. Captures are written eagerly beside the lazy
/// table reference so cycle-0 `Lambda::update` does not force uncalled
/// definitions to decode their `DefTable`.
pub(crate) fn tables_encode(
    tables: Option<&Tables>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    match tables {
        None => Ok(buf.put_u8(0)),
        Some(t) => {
            buf.put_u8(1);
            encode_varint(t.table.captures.len() as u64, buf);
            for capture in &t.table.captures {
                capture.encode(buf)?;
            }
            DefTable::image_encode(&DefTable::imaged(t), buf)
        }
    }
}

/// A restored definition's tables are read from the image by its first
/// instance; its captures are read eagerly for cycle-0 `Lambda::update`.
pub(crate) fn tables_decode(buf: &mut impl Buf) -> Result<DefTables, PackError> {
    if !buf.has_remaining() {
        return Err(PackError::BufferShort);
    }
    match buf.get_u8() {
        0 => Ok(DefTables::default()),
        1 => {
            let n = image::count_decode(buf)?;
            let mut captures = Vec::with_capacity(image::prealloc(n));
            for _ in 0..n {
                captures.push(Pack::decode(buf)?);
            }
            let ord = image::object_ref(buf)?;
            let decoder =
                image::decoding(|d| d.shared()).ok_or(PackError::InvalidFormat)?;
            Ok(DefTables {
                tables: OnceLock::new(),
                imaged: Some((decoder, ord)),
                imaged_captures: Some(captures.into_boxed_slice()),
            })
        }
        _ => Err(PackError::UnknownTag),
    }
}

fn decode_lazy<T: Clone + Send + Sync + 'static>(
    imaged: &(Weak<Mutex<ImageDecoder>>, u32),
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<Option<T>, PackError> {
    let (decoder, ord) = imaged;
    image::decode_lazy_with(decoder, || image::foreign_at(*ord, full))
}

/// A definition's check tables: set by its check, or, for a definition
/// restored from an image, read from it when an instance first asks.
#[derive(Debug, Default)]
pub struct DefTables {
    tables: OnceLock<Tables>,
    imaged: Option<(Weak<Mutex<ImageDecoder>>, u32)>,
    imaged_captures: Option<Box<[Captured]>>,
}

impl DefTables {
    pub(crate) fn get(&self) -> Option<&Tables> {
        if let Some(t) = self.tables.get() {
            return Some(t);
        }
        let imaged = self.imaged.as_ref()?;
        match decode_lazy(imaged, |b| DefTable::image_decode(b)) {
            Ok(Some(table)) => self.set(Tables { table, outer: None }),
            Ok(None) => (),
            Err(e) => log::error!("a restored definition's tables did not decode: {e:?}"),
        }
        self.tables.get()
    }

    fn captures(&self) -> Option<&[Captured]> {
        if let Some(c) = self.imaged_captures.as_deref() {
            return Some(c);
        }
        self.tables.get().map(|t| &*t.table.captures)
    }

    pub(crate) fn set(&self, tables: Tables) {
        let _ = self.tables.set(tables);
    }

    #[cfg(test)]
    pub(crate) fn is_loaded(&self) -> bool {
        self.tables.get().is_some()
    }
}

/// An instance's view of its definition's [`DefTable`]: each row
/// instantiated through one cell map, which starts from the definition's
/// signature unified with the instance's.
#[derive(Debug, Clone)]
pub struct InstanceTypes {
    tables: Tables,
    known: Known,
}

/// The copy the instance at `instance` holds of each open cell of its
/// definition's signature `def`, by the cell's address, fixed by the
/// instance's type: a scheme's cells, or where no check made `def` generic
/// the cells a definition owns ([`bounds::instance_of_owned`]). `None`
/// when the instance's signature does not hold the definition's.
fn instance_cells(
    ctx: &CompileCtx,
    def: &FnType,
    instance: &FnType,
    leaves: &[ArcStr],
) -> Option<AHashMap<usize, TVar>> {
    let def = Type::Fn(Gc::new(def.clone()));
    let at = Type::Fn(Gc::new(instance.clone()));
    let fit = match bounds::scheme(&def) {
        true => bounds::instance(&ctx.env, &def, &at, leaves),
        false => bounds::instance_of_owned(&ctx.env, &def, &at, leaves),
    };
    fit.inspect_err(|e| bounds::debug(|| format!("instance of {def} at {at}: {e:#}")))
        .ok()
}

/// Compose an enclosing instance's cell map `outer` with this instance's
/// `own` map so every nested lookup and `specialize` sees both without
/// mutating `outer`.
fn compose_known(outer: Option<&Known>, mut own: AHashMap<usize, TVar>) -> Known {
    if let Some(outer) = outer {
        let outer = outer.lock();
        for (&addr, tv) in outer.iter() {
            let target = own.get(&tv.cell_addr()).cloned().unwrap_or_else(|| tv.clone());
            own.entry(addr).or_insert(target);
        }
    }
    SArc::new(Mutex::new(own))
}

impl InstanceTypes {
    /// The types of `def`'s default of the label `name`, at `root`, as its
    /// check recorded them, each open cell its definition owns copied.
    /// Where the check was by bounds they are the scheme's, and the
    /// default's are those of the instance `site` calls.
    pub(crate) fn of_default(
        ctx: &CompileCtx,
        def: &LambdaDef,
        name: &ArcStr,
        root: ExprId,
        site: Option<&FnType>,
    ) -> Result<Self> {
        // a default the compile rewrites (a seq, a trait method named as a
        // value) has its rows at the rewrite's root

        // XCR gemini for gemini: [bug/high] A labeled default whose root is a `fresh`
        // block lowers to `ExprKind::Fresh(call)`, which `compiler::compile` compiles
        // via `CallSite::compile_marked` using the inner `call.id` as the node's
        // `spec.id` rather than the outer `ExprKind::Fresh` wrapper's id.
        // `InstanceTypes::of_default` only maps `root` through `BodyShared::lowerings`
        // to the outer wrapper's id, misses `DefTable::types`, and fails every
        // omitted-label build with "the default of #.., which its definition's check
        // recorded no types of" (check accepts, build refuses; behind a run-time bind
        // the call logs failure and stays bottom). Follow `lowerings` and unwrap
        // transparent wrapper forms (`ExprKind::Fresh(c) | ExprKind::SeqAwait(c)`) in a
        // loop until reaching the compiled node's `ExprId`. probe:
        // design/review-2026-12-12/repro/x-rerun-2-fresh-default-check-build-divergence.gx
        // (x-rerun-2-02)
        // 2026-12-14 gemini: Labeled defaults rooted in fresh work both statically and
        // dynamically; pin
        // lang::cr_w2b::x_rerun_2_02_fresh_root_labeled_default_static_and_dynamic
        let root = {
            let shared = def.shared.get().lock();
            let mut id = root;
            for _ in 0..64 {
                let Some(e) = shared.lowerings.get(&id) else { break };
                let mut cur = e;
                while let ExprKind::Fresh(c) | ExprKind::SeqAwait(c) = &cur.kind {
                    cur = c;
                }
                if cur.id == id {
                    break;
                }
                id = cur.id;
            }
            id
        };
        match def.table.get() {
            Some(tables) if tables.table.types.contains_key(&root) => {
                let own = site
                    .and_then(|site| {
                        instance_cells(ctx, &def.typ, site, std::slice::from_ref(name))
                    })
                    .unwrap_or_default();
                let known = compose_known(tables.outer.as_ref(), own);
                Ok(Self { tables: tables.clone(), known })
            }
            _ => bail!(
                "the default of #{name}, which its definition's check recorded no types of"
            ),
        }
    }

    /// `None` when the instance's signature does not hold the
    /// definition's: a type-system bug, which `instance_types` refuses.
    fn new(
        ctx: &CompileCtx,
        tables: Tables,
        def: &FnType,
        instance: &FnType,
    ) -> Option<Self> {
        let own = instance_cells(ctx, def, instance, &[])?;
        let known = compose_known(tables.outer.as_ref(), own);
        Some(Self { tables, known })
    }

    /// The types of an instance a call builds through a read of a generic
    /// binding, at the copy of the scheme the read took, which the check
    /// fixed: no second solve need find them again. `None` where the
    /// read's scheme is not the definition's own (a val's declaration is
    /// another).
    fn copied(
        table: &SArc<DefTables>,
        def: &Gc<FnType>,
        copies: &AHashMap<usize, TVar>,
    ) -> Option<Self> {
        let tables = table.get()?;
        let sig = Type::Fn(def.clone());
        if !bounds::cells_in(&sig).iter().all(|c| copies.contains_key(&c.cell_addr())) {
            return None;
        }
        // a copy the check left open is no instance's types
        if copies.values().any(|v| !bounds::cells_in(&Type::TVar(v.clone())).is_empty()) {
            return None;
        }
        let known = compose_known(tables.outer.as_ref(), copies.clone());
        Some(Self { tables: tables.clone(), known })
    }

    /// A row read from this definition's check, instantiated through this
    /// instance's composed cell map.
    fn instance_of(&self, t: &Type) -> Type {
        // a row a check by bounds made holds scheme cells: the instance's
        // own, or those of a generic definition inside it
        if bounds::scheme(t) {
            return bounds::specialize(t, &mut self.known.lock());
        }
        bounds::instantiate_through(t, current_level(), &mut self.known.lock())
    }

    /// The type of the node at `id` as its definition's check left it,
    /// over the definition's own variables.
    pub(crate) fn definitions(&self, id: ExprId) -> Option<&Type> {
        self.tables.table.types.get(&id)
    }

    /// The type the definition's check settled for the node at `id`.
    pub(crate) fn typ(&mut self, id: ExprId) -> Option<Type> {
        let t = self.tables.table.types.get(&id)?;
        Some(self.instance_of(t))
    }

    /// Bind `typ`, a node's own type, to the row for `id`
    /// ([`Type::take_row`]); false when there is none, or when an open
    /// cell of `typ` found no part of it, and the caller derives the
    /// type. A node of an instance can be born knowing a type its
    /// definition's check widened (`d.domain` born `string` where the
    /// check unified it with a formal's `[Array<i64>, string]`): the
    /// instance's knowledge stands where either holds the other, and the
    /// instance is refused where a closed born type and a closed row are
    /// disjoint.
    pub(crate) fn settle(
        &mut self,
        ctx: &CompileCtx,
        spec: &Expr,
        typ: &Type,
    ) -> Result<bool> {
        self.settle_in(&ctx.env, spec.id, typ).at(spec)
    }

    fn settle_in(&mut self, env: &Env, id: ExprId, typ: &Type) -> Result<bool> {
        let Some(row) = self.typ(id) else { return Ok(false) };
        let born_closed = !typ.has_unbound();
        if !typ.take_row(&row) {
            return Ok(false);
        }
        if born_closed
            && !row.has_unbound()
            && !row.contains(env, typ)?
            && !typ.contains(env, &row)?
        {
            return crate::format_with_flags(crate::PrintFlag::DerefTVars, || {
                bail!(
                    "a node of an instance is {typ} where its definition's check settled {row}"
                )
            });
        }
        Ok(true)
    }

    /// What the node at `id` derived beside its own type, in its order
    /// ([`DefTable::aux`]).
    /// The copy of a generic binding's scheme the definition's call site
    /// at `id` took, as this instance has it: each cell, the scheme's and
    /// the copy's, through the enclosing instance's map, then this one's
    /// (a scheme the body defines is the instance's own copy of it).
    pub(crate) fn call_copies(&mut self, id: ExprId) -> Option<AHashMap<usize, TVar>> {
        let pairs = self.tables.table.copies.get(&id)?.clone();
        let mut out = AHashMap::default();
        for (addr, d) in pairs.iter() {
            let _ = self.instance_of(&Type::TVar(d.clone()));
            let known = self.known.lock();
            let key = known.get(addr).map(|t| t.cell_addr()).unwrap_or(*addr);
            let v = known.get(&d.cell_addr()).cloned().unwrap_or_else(|| d.clone());
            // a copy this instance has not settled is no instance's types
            if !bounds::cells_in(&Type::TVar(v.clone())).is_empty() {
                return None;
            }
            out.insert(key, v);
        }
        Some(out)
    }

    pub(crate) fn aux(&mut self, id: ExprId) -> Option<SmallVec<[Type; 8]>> {
        let ts = self.tables.table.aux.get(&id)?;
        Some(ts.iter().map(|t| self.instance_of(t)).collect())
    }

    /// Give each name the instance's formals taken apart bind its row
    /// ([`DefTable::formals`]).
    fn take_formals(&self, env: &Env, formals: &[StructPatternNode]) -> Result<()> {
        let mut rows = self.tables.table.formals.iter();
        let mut short = false;
        for_taken_apart(formals, &mut |id| match rows.next() {
            None => short = true,
            Some(row) => {
                if let Some(b) = env.by_id.get(&id) {
                    b.typ.take_row(&self.instance_of(row));
                }
            }
        });
        if short || rows.next().is_some() {
            bail!("BUG: an instance's formals and its definition's rows differ")
        }
        Ok(())
    }

    pub(crate) fn arm_discriminants(
        &self,
        id: ExprId,
        arg: ExprId,
        arms: usize,
    ) -> Option<Arc<ArmDiscriminants>> {
        let table = &self.tables.table;
        table
            .discriminants
            .lock()
            .entry(id)
            .or_insert_with(|| {
                let scrutinee = table.types.get(&arg)?;
                let predicates = table.aux.get(&id)?;
                if scrutinee.has_unbound() || predicates.iter().any(Type::has_unbound) {
                    return None;
                }
                Some(Arc::new(ArmDiscriminants::new(scrutinee.clone(), arms)))
            })
            .clone()
    }

    /// The signature the definition's check settled for the call at `id`.
    pub(crate) fn ftype(&mut self, id: ExprId) -> Option<FnType> {
        let ft = self.tables.table.ftypes.get(&id)?.clone();
        let t = Type::Fn(Gc::new(ft));
        match &bounds::instantiate_through(&t, current_level(), &mut self.known.lock()) {
            Type::Fn(ft) => Some((**ft).clone()),
            t => unreachable!("a signature's instance is {t}"),
        }
    }

    /// The tables of the lambda literal at `id` of this instance's body.
    pub(crate) fn lambda(&self, id: ExprId) -> Option<Tables> {
        let table = self.tables.table.lambdas.get(&id)?.clone();
        Some(Tables { table, outer: Some(self.known.clone()) })
    }
}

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

/// A type written in a body, scoped to `scope`: its same-named variables
/// are one variable, and one a definition around the body declares (a
/// nested fn type's own quantifiers are its own) is the innermost such
/// definition's; any other is the written type's own (`Level::Written`).
pub(crate) fn body_annotation(ctx: &CompileCtx, t: &Type, scope: &ModPath) -> Type {
    let mut names: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    enclosing_tvars(ctx, &mut names);
    let enclosing: LPooled<AHashSet<ArcStr>> = names.keys().cloned().collect();
    let t = t.scope_refs_named(scope, &mut names);
    for (_, tv) in names.iter().filter(|(name, _)| !enclosing.contains(*name)) {
        tv.own_written()
    }
    t
}

/// The variables the definitions around the body being compiled declare,
/// by name, the innermost's where two share one ([`Around::declared`]).
pub(super) fn enclosing_tvars(ctx: &CompileCtx, known: &mut AHashMap<ArcStr, TVar>) {
    if let Some(body) = &ctx.body {
        for tv in body.around.declared.iter().rev() {
            known.entry(tv.name.clone()).or_insert_with(|| tv.clone());
        }
    }
}

/// The variables the signature `def` writes ([`FnType::written_tvars`]),
/// as a body compiled under it names them: the definition's own cells,
/// or, through `known` (an instance's map of its definition's cells), the
/// instance's copies. One the definition holds bound to a type (a lambda
/// no binding names is its one instance) is a cell of its name bound to
/// that type as the instance holds it, so the name never reaches a
/// variable a definition further out declares alike.
fn written_tvars(
    def: &FnType,
    known: Option<&AHashMap<usize, TVar>>,
) -> LPooled<Vec<TVar>> {
    let held = |tv: TVar| match known {
        None => tv,
        Some(known) => match &Type::TVar(tv.clone()).rename_with(known) {
            Type::TVar(tv) => tv.clone(),
            t => TVar::named(tv.name.clone(), t.clone()),
        },
    };
    def.written_tvars().drain(..).map(|(_, tv)| held(tv)).collect()
}

/// What a body takes from the definitions lexically around it, innermost
/// last.
#[derive(Debug, Clone)]
pub struct Around {
    /// The variables their signatures write, each the cell this compile
    /// holds for it.
    pub declared: Arc<[TVar]>,
    /// The types of their instances, which a run-time bind's kernels are
    /// kept by ([`crate::fusion::BoundKey`]).
    pub instances: Arc<[Gc<FnType>]>,
}

impl Around {
    fn nothing() -> Self {
        Self { declared: Arc::from_iter([]), instances: Arc::from_iter([]) }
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
    fn release_held(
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

pub struct LambdaDef {
    pub id: LambdaId,
    pub env: Lexical,
    pub scope: Scope,
    pub argspec: Arc<[Arg]>,
    pub typ: Gc<FnType>,
    /// What the definition's check settled, for its instances.
    pub table: SArc<DefTables>,
    /// What every compile of its body shares.
    pub shared: DefShare,
    /// Sync/async effect and statelessness, computed by
    /// `analysis::infer_effects`: the body's own, joined with every
    /// instance's an analysis reached (a resolved callback's instance
    /// joins its HOF instance's; a call through an unresolved parameter
    /// is async), so they only degrade. Stateless: the body holds no
    /// per-activation state (every builtin it reaches is
    /// `Effect::Stateless` or `Effect::Io`, no `<-` targets its own
    /// binding, every callee is stateless); a tail loop reuses one
    /// activation only then.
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
    pub captures: OnceLock<Captures>,
}

impl LambdaDef {
    /// Keep registered each definition of a literal in this body that
    /// `rtype`, the type of what the body returns, names.
    fn hold_returned(&self, ctx: &CompileCtx, rtype: &Type) {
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
        typ: Gc<FnType>,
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
            param_calls,
            recursion,
            source,
            origin,
            level,
        )
    }

    /// A source definition restored from an image: its body, spec,
    /// enclosing context, check tables and body share stay undecoded
    /// until first use.
    pub(crate) fn from_image(
        id: LambdaId,
        env: Lexical,
        scope: Scope,
        argspec: Arc<[Arg]>,
        typ: Gc<FnType>,
        table: SArc<DefTables>,
        shared: DefShare,
        facts: LambdaFacts,
        param_calls: ParamCalls,
        recursion: RecursionKind,
        source: ExprId,
        level: Level,
        kind: DefKind,
        flags: BitFlags<CFlag>,
        data: DefSource,
    ) -> Self {
        let origin =
            DefOrigin::Source { kind, flags, data, body_lexical: OnceLock::new() };
        Self::with(
            id,
            env,
            scope,
            argspec,
            typ,
            table,
            shared,
            facts,
            param_calls,
            recursion,
            source,
            origin,
            level,
        )
    }

    /// The definition an `Apply` built by Rust at run time stands for:
    /// `init` builds it, and an analysis knows nothing of it.
    pub fn runtime(
        id: LambdaId,
        env: Lexical,
        scope: Scope,
        argspec: Arc<[Arg]>,
        typ: Gc<FnType>,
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
            Default::default(),
            RecursionKind::NotRecursive,
            source,
            DefOrigin::Runtime(init),
            level,
        )
    }

    fn with(
        id: LambdaId,
        env: Lexical,
        scope: Scope,
        argspec: Arc<[Arg]>,
        typ: Gc<FnType>,
        table: SArc<DefTables>,
        shared: DefShare,
        facts: LambdaFacts,
        param_calls: ParamCalls,
        recursion: RecursionKind,
        source: ExprId,
        origin: DefOrigin,
        level: Level,
    ) -> Self {
        LambdaDef {
            id,
            env,
            scope,
            argspec,
            typ,
            table,
            shared,
            facts: Mutex::new(facts),
            param_calls: Mutex::new(param_calls),
            recursion: Mutex::new(recursion),
            no_loop: Mutex::new(None),
            source,
            origin,
            level,
            captures: OnceLock::new(),
        }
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
    imaged: Option<(Weak<Mutex<ImageDecoder>>, u32)>,
}

impl DefSource {
    pub(crate) fn new(data: SourceData) -> Self {
        let cell = OnceLock::new();
        let _ = cell.set(SArc::new(data));
        Self { data: cell, imaged: None }
    }

    pub(crate) fn imaged(decoder: Weak<Mutex<ImageDecoder>>, ord: u32) -> Self {
        Self { data: OnceLock::new(), imaged: Some((decoder, ord)) }
    }

    pub(crate) fn get_arc(&self) -> Option<&SArc<SourceData>> {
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
    /// The dispatchers of the traits the definition's signature names as
    /// a bound.
    fn bound_ids(&self, env: &Env, f: &mut impl FnMut(BindId)) {
        env.bound_dispatchers(&self.typ, f)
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

    /// Degrade the facts by `facts`; they never improve.
    pub(crate) fn join_facts(&self, facts: LambdaFacts) {
        let mut f = self.facts.lock();
        *f = f.join(facts);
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

    /// Build an instance of this definition at a call site (or definition check).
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
                    instantiate(ctx, mode, &self.typ, &self.table, |ctx, typ, typing| {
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
                instantiate(ctx, mode, &self.typ, &self.table, |ctx, typ, typing| {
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
                let init = match ctx.registry.builtins.get(&**name).map(|b| b.init) {
                    Some(init) => init,
                    None if ctx.env.ide.is_lsp() => UnknownBuiltIn::init as _,
                    None => bail!("unknown builtin function {name}"),
                };
                let typ = instance_type(ctx, mode, &self.typ)?;
                let resolved = match mode {
                    BindMode::Definition => None,
                    BindMode::Static { .. } | BindMode::Dynamic(..) => Some(&*typ),
                };
                let apply = init(ctx, &self.typ, resolved, &scope, args, tid)?;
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
        // XCR gemini for gemini: [bug/high] `LambdaDef::in_signature` hardcodes
        // `checking: false` even when `types` is `None` (a check-only default compile
        // from `check_defaults` or `callsite::checked_default` under `Judge::Check`,
        // whose compiled node is immediately discarded) and even when the outer
        // `ctx.body` had `checking: true`. Because `compiler::compile_inner` only skips
        // pushing registered attributes such as `#[native]` into `ctx.attr_census` when
        // `body.checking` is true, any `#[native]` inside a labeled default leaks into
        // `ctx.attr_census` and fails JIT compilation in `check_attribute_census`
        // whenever the default is not statically bound in the same compile (`interp !=
        // jit`). Set `checking` when `types.is_none()` or the outer `BodyCompile` has
        // `checking: true` (keeping `warn_later_block_names` gated to definition
        // checks) so discarded check-only default nodes do not pollute
        // `ctx.attr_census`. probe:
        // design/review-2026-12-12/repro/c-data-map-native-in-labeled-default.gx
        // (c-data-map-02)
        // 2026-12-14 gemini: LambdaDef::in_signature sets checking when types.is_none()
        // || outer_checking, and CallSite::fuse_bound / collection::fuse_callback fuse
        // compiled omitted defaults; pins lang::cr_w2b::c_data_map_02_*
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
            None => write!(f, "{}", self.typ),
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

/// One runtime activation-budget charge (`stack::activation_born`), released
/// on `delete` or if dropped while that runtime's cycle is still active.
#[derive(Debug)]
struct ActivationCharge(Option<NonZeroUsize>);

impl ActivationCharge {
    fn born() -> Self {
        Self(crate::stack::activation_born().and_then(NonZeroUsize::new))
    }

    fn none() -> Self {
        Self(None)
    }

    fn release(&mut self, control: &Arc<crate::Control>) {
        if self.0.take().map(NonZeroUsize::get) == Some(Arc::as_ptr(control) as usize) {
            control.activation_died();
        }
    }
}

impl Drop for ActivationCharge {
    fn drop(&mut self) {
        if let Some(p) = self.0.take() {
            crate::stack::with_current_control(|c| {
                if let Some(c) = c
                    && (c as *const crate::Control as usize) == p.get()
                {
                    c.activation_died();
                }
            });
        }
    }
}

/// A call-site instance of a Graphix lambda, produced by
/// [`LambdaDef::init`] when a `CallSite` resolves to it (lazily at
/// runtime or statically in `typecheck1`). Fusion reaches the body
/// through [`ApplyView::Lambda`].
#[derive(Debug)]
pub struct GXLambda {
    slept: WakeBit,
    id: LambdaId,
    instance_id: LambdaInstanceId,
    args: Box<[StructPatternNode]>,
    body: Node,
    typ: Gc<FnType>,
    /// How the body calls itself ([`SelfCall`]), when it does.
    self_call: Mutex<Option<SelfCall>>,
    /// The dispatch's return slot, lent to the owning `CallSite`.
    resident: TagValue,
    /// `true` until the first dispatch, which seeds the fresh formal
    /// ids' value channel from the args' quiet productions; true in an
    /// image, which is written before any cycle.
    first_dispatch: bool,
    /// The def-side lexical env the body was compiled under. The body
    /// typechecks under it too: the caller's env, which drives the
    /// checks, may lack the defining module's private typedefs.
    env: Lexical,
    typing: Typing,
    /// The runtime this activation counts against, when a cycle bound it
    /// (`stack::activation_born`).
    charged: ActivationCharge,
}

impl GXLambda {
    /// The index of the parameter whose pattern binds an id `sought`
    /// holds for.
    pub(crate) fn param(&self, sought: impl Fn(BindId) -> bool) -> Option<usize> {
        self.args.iter().position(|pat| {
            let mut binds = false;
            pat.ids(&mut |id| binds |= sought(id));
            binds
        })
    }

    /// Why the body has no value. Its parameters are the call's to
    /// account for.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        for pat in self.args.iter() {
            pat.ids(&mut |id| cx.param(id))
        }
        cx.explain(&self.body, out)
    }
}

/// `site`, the signature an instance is built at, with each parameter its
/// body writes at the type its definition's check settled, as the names a
/// parameter's pattern binds are. A site may pass less than the parameter
/// takes, and a parameter nothing writes holds only what its site passes;
/// one the body writes holds what is written too.
fn written_formals(
    ctx: &CompileCtx,
    site: Gc<FnType>,
    def: &FnType,
    types: &InstanceTypes,
    argspec: &[Arg],
    body: &Expr,
) -> Gc<FnType> {
    if site.args.len() != def.args.len() || site.args.len() != argspec.len() {
        return site;
    }
    let mut args: Option<LPooled<Vec<FnArgType>>> = None;
    let written = types.tables.table.written(argspec, body);
    for (i, _) in written.iter().enumerate().filter(|(_, written)| **written) {
        let settled = types.instance_of(&def.args[i].typ);
        // a site whose type holds the definition's passes all of it
        if site.args[i].typ.contains(&ctx.env, &settled).unwrap_or(false) {
            continue;
        }
        let args = args.get_or_insert_with(|| site.args.iter().cloned().collect());
        args[i].typ = settled
    }
    match args {
        None => site,
        Some(mut args) => Gc::new(FnType {
            args: GcSlice::from_iter(args.drain(..)),
            ..(*site).clone()
        }),
    }
}

/// How an instance's check types its body.
#[derive(Debug)]
pub(crate) enum Typing {
    /// It is its definition's check, which checks the body.
    Definition,
    /// From the definition's check, substituted by the instance's
    /// signature: the definition's tables and signature.
    Substituted(SArc<DefTables>, Gc<FnType>),
    /// Like [`Self::Substituted`], carrying the construction's substitution
    /// map consumed by the first check.
    Prepared(Box<(SArc<DefTables>, Gc<FnType>, InstanceTypes)>),
    /// Restored from an image, written after its check.
    Restored,
}

/// The callback instance whose body the collection loop at `node` (a
/// collection-bodied lambda's body) runs, which a fused loop emits inline.
pub(crate) fn loop_callback(node: &Node) -> Option<&GXLambda> {
    match node.view() {
        NodeView::MapQ(map) => map.callback(),
        NodeView::FoldQ(fold) => fold.callback(),
        _ => None,
    }
}

impl GXLambda {
    /// The definition's id, shared by every instance of it.
    pub fn id(&self) -> LambdaId {
        self.id
    }

    pub fn instance_id(&self) -> LambdaInstanceId {
        self.instance_id
    }

    /// The compiled body.
    pub fn body(&self) -> &Node {
        &self.body
    }

    pub(crate) fn body_mut(&mut self) -> &mut Node {
        &mut self.body
    }

    /// The walk-pruning boundary around the body.
    pub(crate) fn body_boundary(&self) -> Option<&BoundaryRef> {
        self.body.as_prune().map(|p| p.boundary_ref())
    }

    /// The callback instance of a collection-bodied lambda, whose body a
    /// fused loop emits inline.
    pub(crate) fn inline_callback(&self) -> Option<&GXLambda> {
        loop_callback(&self.body)
    }

    /// Argument-binding patterns, parallel to `self.typ().args`.
    pub fn args(&self) -> &[StructPatternNode] {
        &self.args
    }

    /// This instance's resolved `FnType` (same as `Apply::typ()`).
    pub fn typ(&self) -> &Gc<FnType> {
        &self.typ
    }

    /// The tail-loop gate (see the `self_call` field).
    pub fn tail_loop(&self) -> bool {
        self.self_call.lock().is_some_and(|s| s.tail_loop)
    }

    /// The binding the body calls itself through.
    pub fn self_bind(&self) -> Option<BindId> {
        self.self_call.lock().map(|s| s.bind)
    }

    /// Set how the body calls itself; `&self` so analysis can mark
    /// through a shared `&Node`.
    pub fn set_self_call(&self, call: Option<SelfCall>) {
        *self.self_call.lock() = call;
    }
}

/// How an instance's body calls itself: through `bind`, and as one native
/// loop when `tail_loop` (its self-calls are tails over loop-able
/// formals; set by `analysis::analyze`, the JIT emits the loop and the
/// node-walk dispatches every call).
#[derive(Debug, Clone, Copy, netidx_derive::Pack)]
pub struct SelfCall {
    pub bind: BindId,
    pub tail_loop: bool,
}

impl GXLambda {
    /// The types an instance takes from its definition's check; `None`
    /// for the definition's own check, which checks the body. An
    /// instance its definition's check cannot type is a compiler bug.
    fn instance_types(&mut self, ctx: &CompileCtx) -> Result<Option<InstanceTypes>> {
        self.typing.take_instance_types(ctx, self.id, &self.typ)
    }
}

impl Typing {
    fn take_instance_types(
        &mut self,
        ctx: &CompileCtx,
        id: LambdaId,
        typ: &FnType,
    ) -> Result<Option<InstanceTypes>> {
        if matches!(self, Typing::Prepared(_)) {
            let Typing::Prepared(b) = mem::replace(self, Typing::Definition) else {
                unreachable!()
            };
            let (table, def, types) = *b;
            *self = Typing::Substituted(table, def);
            return Ok(Some(types));
        }
        self.instance_types(ctx, id, typ)
    }

    fn instance_types(
        &self,
        ctx: &CompileCtx,
        id: LambdaId,
        typ: &FnType,
    ) -> Result<Option<InstanceTypes>> {
        let (table, def) = match self {
            Typing::Definition => return Ok(None),
            Typing::Restored => {
                bail!("a restored instance of {:?} is checked again", id)
            }
            Typing::Prepared(b) => return Ok(Some(b.2.clone())),
            Typing::Substituted(table, def) => (table, def),
        };
        let Some(tables) = table.get() else {
            bail!("an instance of {:?}, whose definition's check recorded no types", id)
        };
        match InstanceTypes::new(ctx, tables.clone(), def, typ) {
            Some(types) => Ok(Some(types)),
            None => crate::format_with_flags(crate::PrintFlag::DerefTVars, || {
                bail!("an instance at {} of a definition typed {def}", typ)
            }),
        }
    }
}

impl Apply for GXLambda {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.id.encode(buf)?;
        self.instance_id.encode(buf)?;
        image::slice_encode(&self.args, buf)?;
        self.typ.encode(buf)?;
        self.body.image_encode(buf)?;
        self.self_call.lock().encode(buf)?;
        lexical_encode(&self.env, buf)
    }

    fn view(&self) -> ApplyView<'_> {
        ApplyView::Lambda(self)
    }

    fn for_each_body_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.body)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let woke = self.slept.take();
        let first = mem::replace(&mut self.first_dispatch, false);
        // the formals' value channel seeds from a quiet arg production on
        // the first dispatch and after a wake
        let root = if first || woke || ctx.event.born() {
            QuietAtRoot::Stand
        } else {
            QuietAtRoot::Skip
        };
        for (arg, pat) in from.iter_mut().zip(&self.args) {
            let tv = arg.update(ctx);
            publish_production(ctx, Feeds::Pattern(pat), tv, root);
        }
        // an interrupted dispatch is not a bottom: it rides its last result
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        // a collection intrinsic is part of its call site
        let flags = match self.body.view() {
            NodeView::MapQ(_) | NodeView::FoldQ(_) => ctx.fork,
            _ => ctx.fork.body(),
        };
        let res = ctx.with_fork_flags(flags, |ctx| self.body.update(ctx).clone());
        self.resident.set(res)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, args: &mut [Node]) -> Result<()> {
        let mut p = profile::phase(Phase::InstanceCheck);
        profile::instance(&mut p, self.instance_id, self.id, self.body.spec());
        elab_audit::enter();
        let res = (|| {
            // an instance's formals and return are its site's, which the
            // definition's check covers
            let types = self.instance_types(ctx)?;
            for (arg, FnArgType { typ, .. }) in args.iter_mut().zip(self.typ.args.iter())
            {
                wrap!(arg, arg.typecheck0(ctx))?;
                if types.is_none() {
                    wrap!(arg, typ.check_contains(&ctx.env, &arg.typ()))?;
                }
            }
            let env = self.env.clone();
            ctx.with_restored(env, |ctx| match types {
                Some(mut types) => {
                    types.take_formals(&ctx.env, &self.args)?;
                    wrap!(self.body, self.body.typecheck0_instance(ctx, &mut types))
                }
                None => {
                    wrap!(self.body, self.body.typecheck0(ctx))?;
                    let body = self.body.typ().clone();
                    let rtype = &self.typ.rtype;
                    let contain = rtype.check_contains(&ctx.env, &body).map_err(|e| {
                        let declared_return = ctx
                            .lambda_defs
                            .get(&self.id)
                            .and_then(|d| d.downcast_ref::<LambdaDef>())
                            .is_some_and(|d| {
                                method_value(&d.scope)
                                    || ctx.declared_returns.contains(&d.source)
                            });
                        match declared_return {
                            true => e,
                            false => picked_return(&ctx.env, rtype, &body, e),
                        }
                    });
                    wrap!(self.body, contain)?;
                    let top = self.body.spec().id;
                    wrap!(
                        self.body,
                        super::callsite::check_hidden_defaults(
                            ctx,
                            BitFlags::empty(),
                            &Scope::root(),
                            top,
                            &self.typ.rtype,
                            &body,
                            super::callsite::Narrowing::Copy
                        )
                    )
                }
            })
        })();
        elab_audit::leave(ctx.def_gate_depth, "typecheck0", self.body.spec(), &res);
        res?;
        profile::instance_signature(self.instance_id, &self.typ, || None);
        Ok(())
    }

    /// Drives the body's `typecheck1`; the driving `CallSite::typecheck1`
    /// already walked the args.
    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        _resolved: &FnType,
    ) -> Result<()> {
        let _elaboration = profile::elaboration(self.instance_id);
        // a formal taken apart was compiled by its own shape: it takes its
        // places from the signature now that is decided
        for (pat, at) in self.args.iter_mut().zip(self.typ.args.iter()) {
            if pat.single_bind_id().is_none() {
                pat.realign_decided(&ctx.env, &at.typ.resolve_tvars())?
            }
        }
        elab_audit::enter();
        let env = self.env.clone();
        let body = &mut self.body;
        let res = ctx.with_restored(env, |ctx| wrap!(body, body.typecheck1(ctx)));
        elab_audit::leave(ctx.def_gate_depth, "typecheck1", self.body.spec(), &res);
        res
    }

    fn emit_clif(
        &self,
        callsite: &CallSite,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        let recursion =
            callsite.recursion_callback().or_else(|| callsite.shared_loop_callback(self));
        let res = match self.body.view() {
            NodeView::MapQ(map) => map.emit_clif_call(callsite, recursion, cx)?,
            NodeView::FoldQ(fold) => fold.emit_clif_call(callsite, recursion, cx)?,
            _ => None,
        };
        match res {
            Some(cv) => {
                Ok(Some(adapt_call_result(cx, callsite.typ(), &self.typ.rtype, cv)?))
            }
            None => Ok(None),
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        if dbgenv::gxdbg_instance_fusion() {
            let before = ctx.fusion.stats.failed.len();
            let fused_before = ctx.fusion.stats.fused;
            let r = fusion::fuse_instance_body(self, ctx);
            eprintln!(
                "INSTANCE-FUSION GXLambda::fuse id={:?} fused_delta={} new_failures:",
                self.id,
                ctx.fusion.stats.fused - fused_before
            );
            for failure in &ctx.fusion.stats.failed[before..] {
                eprintln!("  INSTANCE-FUSION-FAIL {:?}: {}", failure.id, failure.reason);
            }
            return r;
        }
        fusion::fuse_instance_body(self, ctx)
    }

    fn typ(&self) -> Gc<FnType> {
        self.typ.clone()
    }

    fn refs(&self, refs: &mut Refs) {
        for pat in &self.args {
            pat.ids(&mut |id| {
                refs.bound.insert(id);
            })
        }
        self.body.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charged.release(&ctx.control);
        self.body.delete(ctx);
        for n in &self.args {
            n.ids(&mut |id| {
                ctx.fn_forward_resolutions.remove(&id);
            });
            n.delete(ctx)
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        // a recursion shrinking one level does not shrink the external
        // calls it made
        super::deselecting_arm(false, || self.body.sleep(ctx));
    }
}

impl GXLambda {
    #[allow(clippy::too_many_arguments)]
    fn with(
        id: LambdaId,
        instance_id: LambdaInstanceId,
        args: Box<[StructPatternNode]>,
        body: Node,
        typ: Gc<FnType>,
        self_call: Option<SelfCall>,
        env: Lexical,
        typing: Typing,
        charged: ActivationCharge,
    ) -> Self {
        Self {
            slept: WakeBit::default(),
            id,
            instance_id,
            args,
            body,
            typ,
            self_call: Mutex::new(self_call),
            resident: TagValue::phantom(),
            first_dispatch: true,
            env,
            typing,
            charged,
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn new(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        id: LambdaId,
        typ: Gc<FnType>,
        typing: Typing,
        argspec: Arc<[Arg]>,
        args: &[Node],
        scope: &Scope,
        tid: ExprId,
        body: Expr,
    ) -> Result<Self> {
        let origin = body.ori.clone();
        let instance_id = LambdaInstanceId::new();
        let (typing, types) = match typing {
            Typing::Prepared(b) => {
                let (table, def, types) = *b;
                (Typing::Substituted(table, def), Some(types))
            }
            typing => {
                let mut p = profile::phase(Phase::InstanceCheck);
                profile::instance(&mut p, instance_id, id, &body);
                elab_audit::enter();
                let res = typing.instance_types(ctx, id, &typ);
                elab_audit::leave(ctx.def_gate_depth, "instance-signature", &body, &res);
                (typing, res?)
            }
        };
        let typ = match (&types, &typing) {
            (Some(types), Typing::Substituted(_, def)) => {
                written_formals(ctx, typ, def, types, &argspec, &body)
            }
            (_, _) => typ,
        };
        // what a type the body writes names: the instance's variables,
        // under the definition's names
        let written = match (&types, &typing) {
            (Some(types), Typing::Substituted(_, def)) => {
                written_tvars(def, Some(&types.known.lock()))
            }
            _ => written_tvars(&typ, None),
        };
        let own = typ.clone();
        let written_params = super::writes::written_formal_names(&argspec, &body);
        let build = |ctx: &mut CompileCtx, argpats: &[StructPatternNode]| {
            if !written_params.is_empty() {
                for pat in argpats {
                    let mut targets: SmallVec<[BindId; 4]> = SmallVec::new();
                    pat.ids(&mut |id| {
                        if ctx
                            .env
                            .by_id
                            .get(&id)
                            .is_some_and(|b| written_params.contains(&b.name))
                        {
                            targets.push(id);
                        }
                    });
                    for id in targets {
                        ctx.mark_connect_target(id).at(&body)?;
                    }
                }
            }
            let outer = ctx.body.as_mut().map(|b| {
                let around = &b.around;
                let declared = match written.is_empty() {
                    true => around.declared.clone(),
                    false => {
                        around.declared.iter().chain(written.iter()).cloned().collect()
                    }
                };
                let instances = around.instances.iter().chain([&own]).cloned().collect();
                (
                    mem::replace(&mut b.types, types.clone()),
                    mem::replace(&mut b.around, Around { declared, instances }),
                )
            });
            let body = compile_sink(ctx, flags, body, scope, tid);
            if let Some((types, around)) = outer {
                let b = ctx.body.as_mut().expect("compiling body");
                b.types = types;
                b.around = around;
            }
            body
        };
        let mut instance = Self::new_with_body(
            ctx,
            id,
            instance_id,
            typ,
            typing,
            argspec,
            args.len(),
            scope,
            origin,
            build,
        )?;
        if let Some(types) = types
            && matches!(instance.typing, Typing::Substituted(..))
        {
            let Typing::Substituted(table, def) =
                mem::replace(&mut instance.typing, Typing::Definition)
            else {
                unreachable!()
            };
            instance.typing = Typing::Prepared(Box::new((table, def, types)));
        }
        Ok(instance)
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn new_collection(
        ctx: &mut CompileCtx,
        id: LambdaId,
        typ: Gc<FnType>,
        typing: Typing,
        argspec: Arc<[Arg]>,
        arg_count: usize,
        scope: &Scope,
        tid: ExprId,
        spec: Arc<Expr>,
        intrinsic: CollectionIntrinsic,
        prototype: ExprId,
    ) -> Result<Self> {
        let origin = spec.ori.clone();
        Self::new_with_body(
            ctx,
            id,
            LambdaInstanceId::new(),
            typ.clone(),
            typing,
            argspec,
            arg_count,
            scope,
            origin,
            |ctx, argpats| {
                intrinsic.build(ctx, spec, scope, tid, &typ, argpats, prototype)
            },
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn new_with_body(
        ctx: &mut CompileCtx,
        id: LambdaId,
        instance_id: LambdaInstanceId,
        typ: Gc<FnType>,
        typing: Typing,
        argspec: Arc<[Arg]>,
        arg_count: usize,
        scope: &Scope,
        origin: Arc<Origin>,
        build_body: impl FnOnce(&mut CompileCtx, &[StructPatternNode]) -> Result<Node>,
    ) -> Result<Self> {
        if arg_count != argspec.len() {
            bail!("arity mismatch, expected {} arguments", argspec.len())
        }
        // a narrower `typ` would truncate the zip below and silently drop
        // parameters
        if argspec.len() != typ.args.len() {
            bail!(
                "instance signature has {} parameters, the definition has {}",
                typ.args.len(),
                argspec.len()
            )
        }
        // the instance's env is read for type names alone: the binds from
        // before the formals are the definition's, shared by every instance
        let binds = ctx.env.lexical.binds.clone();
        let mut argpats: LPooled<Vec<StructPatternNode>> = LPooled::take();
        for (a, atyp) in argspec.iter().zip(typ.args.iter()) {
            {
                let ids = expr::StructurePattern::abstracts_at(&ctx.env, &scope.lexical);
                if let Some(tv) = a.pattern.meets_rigid(&ctx.env, &ids, &atyp.typ)? {
                    let (pat, typ) = (&a.pattern, &atyp.typ);
                    let e = rigid_refusal(&ctx.env, &ids, pat, typ, &tv, Holder::Formal);
                    return Err(e);
                }
            }
            // a parameter taken apart is a select of one arm over it in its
            // definition's check; an instance's takes its names' types from
            // that check ([`DefTable::formals`])
            if a.pattern.single_bind().is_none()
                && !matches!(a.pattern, expr::StructurePattern::Ignore)
            {
                let checked = matches!(typing, Typing::Definition);
                if checked && a.constraint.is_some() {
                    StructPatternNode::named_before(ctx, &atyp.typ)?
                }
                let pattern = StructPatternNode::compile_shape(
                    ctx,
                    &a.pattern,
                    Holder::Formal,
                    scope,
                    a.pos.0,
                    origin.clone(),
                )?;
                if checked {
                    let parts = pattern.by_bounds(ctx)?;
                    super::pattern::destructure(ctx, parts, &atyp.typ, a.pos.0)?;
                }
                argpats.push(pattern);
                continue;
            }
            let pattern = StructPatternNode::compile(
                ctx,
                &atyp.typ,
                &a.pattern,
                Holder::Formal,
                scope,
                a.pos.0,
                origin.clone(),
            )?;
            argpats.push(pattern);
        }
        let mut p = profile::phase(Phase::InstanceGraph);
        let body = super::prune::Prune::compile(ctx, |ctx| build_body(ctx, &argpats))?;
        profile::instance(&mut p, instance_id, id, body.spec());
        drop(p);
        Ok(Self::with(
            id,
            instance_id,
            Box::from_iter(argpats.drain(..)),
            body,
            typ,
            None,
            Lexical { binds, ..ctx.env.lexical() },
            typing,
            ActivationCharge::born(),
        ))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let id = LambdaId::decode(buf)?;
        let instance_id = LambdaInstanceId::decode(buf)?;
        let args = Vec::<StructPatternNode>::decode(buf)?.into_boxed_slice();
        let typ: Gc<FnType> = Pack::decode(buf)?;
        if args.len() != typ.args.len() {
            return Err(PackError::InvalidFormat);
        }
        let body = decode_node(ctx, buf)?;
        let self_call = Option::<SelfCall>::decode(buf)?;
        let env = lexical_decode(buf)?;
        // an image holds compile-time instances, which no cycle charged
        Ok(Self::with(
            id,
            instance_id,
            args,
            body,
            typ,
            self_call,
            env,
            Typing::Restored,
            ActivationCharge::none(),
        ))
    }
}

#[derive(Debug)]
pub(crate) struct BuiltInLambda {
    typ: Gc<FnType>,
    name: ArcStr,
    apply: Box<dyn Apply + Send + Sync + 'static>,
}

impl BuiltInLambda {
    fn with(
        typ: Gc<FnType>,
        name: ArcStr,
        apply: Box<dyn Apply + Send + Sync + 'static>,
    ) -> Self {
        Self { typ, name, apply }
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let typ = Gc::new(FnType::decode(buf)?);
        let name = ArcStr::decode(buf)?;
        let (decode, arity) = ctx
            .registry
            .builtins
            .get(name.as_str())
            .map(|b| (b.decode, b.arity))
            .ok_or_else(|| {
                log::warn!("the image names an unregistered builtin {name}");
                PackError::InvalidFormat
            })?;
        if from.len() < typ.args.len()
            || (from.len() > typ.args.len() && typ.vargs.is_none())
        {
            return Err(PackError::InvalidFormat);
        }
        // XCR gemini for gemini: [bug/high] `BuiltInLambda::image_decode` only validates
        // the decoded `FnType` arity against the registered builtin when
        // `BuiltIn::BUILT` is `Some`, so hand-written `BuiltIn` impls rely on every
        // individual `image_decode` checking `from.len()`. The `ti-14` sweep missed six
        // hand-written decoders in `graphix-package-sys` (`CreateWatcher`,
        // `WatchApply`, `ReadOne`, `ReadMany`, `IoLines`, and `IoStarved`): a crafted
        // image with empty `arg_refs` and a 0-arg `FnType` passes decode and panics
        // with index out of bounds in `Apply::update` on cycle 0. Enforce builtin arity
        // centrally via `BuiltIn` metadata in `BuiltInLambda::image_decode` and
        // validate `from.len()` in all six decoders. (WatchStream::image_decode also
        // skips checking K::ARITY.) probe:
        // design/review-2026-12-12/repro/x-xcr-image-ti14-sys-builtin-arity.py
        // (x-xcr-image-03)
        // 2026-12-13 gemini: Added Arity + Built::arity + sig::arity_of +
        // BuiltIn::ARITY + register_package_builtin agreement check, enforced arity
        // centrally in BuiltInLambda::image_decode, and added from.len() checks across
        // sys/json/pack manual decoders. Pin: graphix-compiler
        // node::lambda::tests::corrupt_arity_in_builtin_and_gxlambda_is_rejected.
        if let Some(arity) = arity
            && !arity.matches_fn(&typ)
        {
            return Err(PackError::InvalidFormat);
        }
        let apply = decode(ctx, from, buf)?;
        Ok(Self::with(typ, name, apply))
    }
}

/// Stands in for a builtin this binary does not have, under an IDE
/// check: a package under development declares builtins only its own
/// build registers. Like any builtin it is typed by its declared
/// signature alone; it never produces, and the check never runs it.
#[derive(Debug)]
struct UnknownBuiltIn(TagValue);

impl UnknownBuiltIn {
    fn init(
        _: &mut CompileCtx,
        _: &FnType,
        _: Option<&FnType>,
        _: &Scope,
        _: &[Node],
        _: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self(TagValue::phantom())))
    }
}

impl Apply for UnknownBuiltIn {
    fn update(&mut self, _: &mut ExecCtx<'_>, _: &mut [Node]) -> &TagValue {
        &self.0
    }

    fn image_encode(&self, _: &mut ImageBuf) -> Result<(), PackError> {
        Err(PackError::Application(crate::image::NOT_IMAGED))
    }

    fn sleep(&mut self, _: &mut ExecCtx<'_>) {}
}

impl Apply for BuiltInLambda {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.typ.encode(buf)?;
        self.name.encode(buf)?;
        self.apply.image_encode(buf)
    }

    /// Fusion sees the wrapped builtin's own view, named.
    fn view(&self) -> ApplyView<'_> {
        match self.apply.view() {
            ApplyView::BuiltIn(_) | ApplyView::Opaque => ApplyView::BuiltIn(&self.name),
            v => v,
        }
    }

    fn emit_clif(
        &self,
        callsite: &CallSite,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        // the trait default's `Ok(None)` would silently de-fuse every builtin
        self.apply.emit_clif(callsite, cx)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.apply.fuse(ctx)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        self.apply.update(ctx, from)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, args: &mut [Node]) -> Result<()> {
        if args.len() < self.typ.args.len()
            || (args.len() > self.typ.args.len() && self.typ.vargs.is_none())
        {
            let vargs = if self.typ.vargs.is_some() { "at least " } else { "" };
            bail!(
                "expected {}{} arguments got {}",
                vargs,
                self.typ.args.len(),
                args.len()
            )
        }
        for i in 0..args.len() {
            wrap!(args[i], args[i].typecheck0(ctx))?;
            let atyp = if i < self.typ.args.len() {
                &self.typ.args[i].typ
            } else {
                self.typ.vargs.as_ref().unwrap()
            };
            wrap!(args[i], atyp.check_contains(&ctx.env, &args[i].typ()))?
        }
        self.apply.typecheck0(ctx, args)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        args: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.apply.typecheck1(ctx, args, resolved)
    }

    fn typ(&self) -> Gc<FnType> {
        self.typ.clone()
    }

    fn refs(&self, refs: &mut Refs) {
        self.apply.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.apply.delete(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.apply.sleep(ctx);
    }

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.apply.reborn(ctx);
    }
}

#[derive(Debug)]
pub struct Lambda {
    spec: image::LazySpec,
    def: Value,
    typ: Type,
    /// A binding names it (a `let` of it, or of a data literal holding
    /// it): its gate generalizes its signature. Anywhere else its
    /// signature is one instance, its enclosing level's.
    pub(crate) named: bool,
    /// The level around it where it was compiled. One no binding names
    /// is checked there, whatever level its check is run from: a part of
    /// a definition that is computed once is compiled at the level around
    /// the definition and checked with it.
    around: Level,
    /// A lambda literal is a constant: present from birth (see Constant).
    resident: TagValue,
    charged: ActivationCharge,
}

impl Lambda {
    /// The definition's `LambdaId`.
    pub fn lambda_id(&self) -> Option<LambdaId> {
        self.def.downcast_ref::<LambdaDef>().map(|d| d.id)
    }

    /// The wrapped `LambdaDef` `Value`, which this node emits at init.
    pub fn def_value(&self) -> &Value {
        &self.def
    }

    /// The literal's source identity (`LambdaDef::source`).
    pub fn source_id(&self) -> ExprId {
        self.def.downcast_ref::<LambdaDef>().map_or_else(|| self.spec.id, |d| d.source)
    }
}

/// Do `a` and `b` list the same parameters, kind for kind?
pub(crate) fn same_parameters(a: &FnType, b: &FnType) -> bool {
    a.args.len() == b.args.len()
        && a.args.iter().zip(b.args.iter()).all(|(a, b)| a.kind.same_shape(&b.kind))
}

/// Build an instance at the signature `mode` names ([`instance_type`]).
fn instantiate(
    ctx: &mut CompileCtx,
    mode: BindMode<'_>,
    def_typ: &Gc<FnType>,
    table: &SArc<DefTables>,
    build: impl FnOnce(&mut CompileCtx, Gc<FnType>, Typing) -> Result<GXLambda>,
) -> Result<Box<dyn Apply>> {
    let typing = match mode {
        BindMode::Definition => Typing::Definition,
        BindMode::Static { copies: Some(copies), .. }
            if let Some(types) = InstanceTypes::copied(table, def_typ, copies) =>
        {
            Typing::Prepared(Box::new((table.clone(), def_typ.clone(), types)))
        }
        BindMode::Static { .. } | BindMode::Dynamic(..) => {
            Typing::Substituted(table.clone(), def_typ.clone())
        }
    };
    let typ = instance_type(ctx, mode, def_typ)?;
    Ok(Box::new(build(ctx, typ, typing)?))
}

/// The signature an instance is built at: the site's, unless a dynamic
/// bind's runtime callee lists other parameters than the site's view (a
/// label the site omits, defaulted): then a call's copy of the
/// definition's, fitted to the site's view as a call fits it.
fn instance_type(
    ctx: &mut CompileCtx,
    mode: BindMode<'_>,
    def_typ: &Gc<FnType>,
) -> Result<Gc<FnType>> {
    Ok(match mode {
        BindMode::Static { instance, .. } => Gc::new(instance.clone()),
        BindMode::Dynamic(r, _) if same_parameters(r, def_typ) => Gc::new(r.clone()),
        BindMode::Dynamic(r, _) => Gc::new(fit_callee(ctx, r, def_typ)?),
        BindMode::Definition => def_typ.clone(),
    })
}

/// A call's copy of the definition's signature `def_typ`, fitted to the
/// site's view `site` of it as a call fits it: the one rule a static and
/// a dynamic bind both take when the views list other parameters.
pub(crate) fn fit_callee(
    ctx: &CompileCtx,
    site: &FnType,
    def_typ: &FnType,
) -> Result<FnType> {
    // a definition the check made generic: the instance the site's view
    // decides, with its types; one it decided whole is held to the view by
    // the same relation
    let scheme = Type::Fn(Gc::new(def_typ.clone()));
    if bounds::scheme(&scheme) || !scheme.has_unbound() {
        let view = Type::Fn(Gc::new(site.clone()));
        let mut known = bounds::instance(&ctx.env, &scheme, &view, &[])?;
        return match &bounds::specialize(&scheme, &mut known) {
            Type::Fn(ft) => Ok((**ft).clone()),
            _ => bail!("BUG: a function type's instance is no function type"),
        };
    }
    let copy = def_typ.instantiate(current_level());
    site.check_contains(&ctx.env, &copy)?;
    Ok(copy)
}

impl Lambda {
    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        l: &expr::LambdaExpr,
        _top_id: ExprId,
    ) -> Result<Node> {
        let mut flags = flags;
        flags.remove(CFlag::SeqStep | CFlag::InArm);
        let mut s: LPooled<Vec<&ArcStr>> = LPooled::take();
        for a in l.args.iter() {
            a.pattern.with_names(&mut |n| s.push(n));
        }
        let len = s.len();
        s.sort();
        s.dedup();
        if len != s.len() {
            bail!("arguments must have unique names");
        }
        let id = LambdaId::new();
        let around = current_level();
        let level = Level::definition(id);
        let _level = AtLevel::enter(level);
        // a quantifier bounded by constructor traits alone stands for a
        // constructor applied: each occurrence is `'c<'c#elem>`
        let mut ctors: LPooled<Vec<(ArcStr, Type)>> = LPooled::take();
        let ctor_bound = |tc: &Type| {
            Type::is_ctor_trait_bound(&ctx.env, &tc.scope_refs(&scope.lexical))
        };
        for (tv, tc) in l.constraints.iter() {
            let bounds = || l.constraints.iter().filter(|(t, _)| t.name == tv.name);
            if !ctor_bound(tc)
                || ctors.iter().any(|(n, _)| *n == tv.name)
                || !bounds().all(|(_, tc)| ctor_bound(tc))
            {
                continue;
            }
            let elem =
                TVar::empty_named(format_compact!("{}#elem", tv.name).as_str().into());
            ctors.push((tv.name.clone(), Type::TVar(elem)));
        }
        let signature = l.args.iter().filter_map(|a| a.constraint.as_ref());
        let signature = signature
            .chain(l.rtype.iter())
            .chain(l.throws.iter())
            .chain(l.constraints.iter().map(|(_, tc)| tc));
        for t in signature {
            crate::warn_later_block_names(ctx, flags, &t.scope_refs(&scope.lexical))?
        }
        if l.vargs.is_some() && matches!(l.body, LambdaBody::Expr(_)) {
            bail!("a variadic argument (`@args`) is for builtins only")
        }
        // the signature's variables by name: one the definitions around
        // this one declare, and this one does not, is theirs
        let mut names: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        enclosing_tvars(ctx, &mut names);
        names.retain(|name, _| {
            !l.constraints.iter().any(|(tv, _)| tv.name == *name)
                && !ctors
                    .iter()
                    .any(|(_, e)| matches!(e, Type::TVar(e) if e.name == *name))
        });
        // one variable per quantifier: a `'a: A + B` bound is a pair per
        // conjunct over one var
        let mut constraints: LPooled<Vec<_>> = l
            .constraints
            .iter()
            .map(|(tv, tc)| {
                let tv = match &Type::TVar(tv.clone())
                    .scope_refs_named(&scope.lexical, &mut names)
                {
                    Type::TVar(tv) => tv.clone(),
                    _ => bail!("BUG: a quantifier copied to no variable"),
                };
                let tc = tc.scope_refs_named(&scope.lexical, &mut names);
                tc.check_bound(&ctx.env)?;
                record_trait_ref(&ctx.env, &tc);
                Ok((tv, tc))
            })
            .collect::<Result<_>>()?;
        check_bounds_acyclic(&constraints)?;
        // a written type, as the definition's signature holds it
        let mut written = |env: &Env, t: &Type| -> Result<Type> {
            Ok(t.scope_refs_named(&scope.lexical, &mut names)
                .rewrite_trait_args(env)?
                .apply_ctor_quantifiers(&ctors))
        };
        let rtype = l.rtype.as_ref().map(|t| written(&ctx.env, t)).transpose()?;
        let throws = l.throws.as_ref().map(|t| written(&ctx.env, t)).transpose()?;
        // a trait as a parameter's type is a fresh bounded quantifier
        // (`|s: Read|` ≡ `'s: Read |s: 's|`), joined to the declared ones
        // so the def gate holds it rigid
        let mut trait_quantifiers: LPooled<Vec<(TVar, Type)>> = LPooled::take();
        let mut param = |env: &Env, base: ArcStr, typ: &Type| -> Result<Type> {
            let scoped = typ.scope_refs(&scope.lexical);
            match &scoped {
                Type::Ref(tr) if env.settled_trait_of_ref(tr)?.is_some() => {
                    record_trait_ref(env, &scoped);
                    let name = Type::fresh_trait_quantifier(base, |n| {
                        constraints.iter().any(|(tv, _)| &*tv.name == n)
                            || trait_quantifiers.iter().any(|(tv, _)| &*tv.name == n)
                    });
                    let tv = TVar::empty_named(name);
                    let bound = Type::Ref(Gc::new(tr.unapplied()));
                    trait_quantifiers.push((tv.clone(), bound));
                    match (&Type::trait_param(env, tv, tr)?, typ) {
                        // the element as written: the definition's own
                        // variables are its
                        (Type::App(c, _), Type::Ref(raw)) if !raw.params.is_empty() => {
                            let elem = written(env, &raw.params[0])?;
                            Ok(Type::App(c.clone(), Gc::new(elem)))
                        }
                        (t, _) => Ok(t.clone()),
                    }
                }
                _ => written(env, typ),
            }
        };
        let vargs = match l.vargs.as_ref() {
            None => None,
            Some(None) => Some(None),
            Some(Some(t)) => Some(Some(param(&ctx.env, arcstr::literal!("#args"), t)?)),
        };
        let mut argspec: LPooled<Vec<Arg>> = LPooled::take();
        for (i, a) in l.args.iter().enumerate() {
            let constraint = match &a.constraint {
                None => None,
                Some(typ) => {
                    let name: ArcStr = match a.pattern.single_bind() {
                        Some(n) => format_compact!("#{n}").as_str().into(),
                        None => format_compact!("#arg{i}").as_str().into(),
                    };
                    Some(param(&ctx.env, name, typ)?)
                }
            };
            argspec.push(Arg {
                comments: a.comments.clone(),
                kind: a.kind.clone(),
                pattern: a.pattern.clone(),
                constraint,
                pos: a.pos,
            });
        }
        let argspec = Arc::from_iter(argspec.drain(..));
        constraints.extend(trait_quantifiers.drain(..));
        let body = DefBody::of(&l.body);
        let builtin = match &l.body {
            LambdaBody::Expr(_) => None,
            LambdaBody::Builtin(name) => Some(name),
        };
        if let DefBody::BuiltIn(builtin) = &body
            && ctx.registry.builtins.get(builtin.as_str()).is_none()
        {
            if !ctx.env.ide.is_lsp() {
                bail!("unknown builtin function {builtin}")
            }
            // the `'name` that ends the lambda's text
            let end = spec.end.0;
            let len = builtin.chars().count() as i32 + 1;
            let pos = SourcePosition { column: (end.column - len).max(1), ..end };
            let pos = if end == expr::WrittenAt::NOWHERE.0 { spec.pos } else { pos };
            let msg = format_args!(
                "unknown builtin function {builtin}: this graphix was not built \
                 with it, so calls are checked against its signature only"
            );
            ctx.env.warn(flags, &spec, pos, end, msg)?;
        }
        if let Some(builtin) = builtin {
            if flags.contains(CFlag::NoBuiltins) {
                bail!("defining builtins is not allowed in this context")
            }
            // a builtin's signature is trusted: fused code reads its
            // result as the type written here
            if !(flags.contains(CFlag::BindBuiltins)
                || ctx.env.ide.is_lsp()
                || ctx.env.package_source(&spec.ori, &scope.lexical))
            {
                bail!(
                    "builtin function {builtin} can be bound only in the source of a \
                     package: a program calls it by the name its package gives it"
                )
            }
            if argspec.iter().any(|a| a.constraint.is_none())
                || matches!(l.vargs, Some(None))
            {
                bail!(
                    "builtin function {builtin} requires all arguments to have type \
                     annotations: write them, or declare the binding's name in its \
                     module's interface (`val f: fn(..) -> ..`), which gives them"
                )
            }
            if rtype.is_none() {
                bail!(
                    "builtin function {builtin} requires a return type annotation: \
                     write it, or declare the binding's name in its module's interface \
                     (`val f: fn(..) -> ..`), which gives it"
                )
            }
            let entry = ctx.registry.builtins.get(builtin.as_str());
            if let Some(built) = entry.and_then(|b| b.built.as_ref()) {
                built.admits(builtin, l)?
            }
        }
        let typ = {
            let args = GcSlice::from_iter(argspec.iter().map(|a| {
                let typ = match a.constraint.as_ref() {
                    Some(t) => t.clone(),
                    None => Type::empty_tvar(),
                };
                let kind = match (&a.kind, a.pattern.single_bind()) {
                    (ArgKind::Positional, name) => {
                        FnArgKind::Positional { name: name.cloned() }
                    }
                    (_, None) => FnArgKind::Positional { name: None },
                    // a default's type is its own where the parameter's
                    // is written with a variable or left to inference, which
                    // a call picks: a call that leaves the label out picks
                    // it by the default
                    (kind, Some(name)) => FnArgKind::Labeled {
                        name: name.clone(),
                        default: kind.default().map(|_| match typ.tvar_free() {
                            true => DefaultType::Param,
                            false => DefaultType::Of(Type::empty_tvar()),
                        }),
                    },
                };
                FnArgType { kind, typ }
            }));
            let vargs = match vargs {
                Some(Some(t)) => Some(t.clone()),
                Some(None) => Some(Type::empty_tvar()),
                None => None,
            };
            let rtype = rtype.clone().unwrap_or_else(|| Type::empty_tvar());
            let explicit_throws = throws.is_some();
            let throws = throws.clone().unwrap_or_else(|| Type::empty_tvar());
            let ft = FnType {
                args,
                vargs,
                rtype,
                throws,
                explicit_throws,
                ..FnType::default()
            };
            let ft = ft.declaring(&constraints)?;
            ft.check_quantifiers_held()?;
            ft
        };
        typ.lambda_ids.set_id(id);
        typ.claim(level);
        let table = SArc::new(DefTables::default());
        let (shared, enclosing) = match &ctx.body {
            Some(outer) => {
                let share =
                    outer.share.lock().literals.entry(spec.id).or_default().clone();
                share.lock().nested = true;
                (share, outer.around.clone())
            }
            None => (BodyShare::default(), Around::nothing()),
        };
        let facts = match &body {
            DefBody::Expr(_) | DefBody::Collection(_) => LambdaFacts::PURE,
            DefBody::BuiltIn(name) => ctx.builtin_effect(name).facts(),
        };
        // No signature ref seeding here: the module tree is mid-registration
        // and a name's final target may not be registered yet. Cells fill
        // at typecheck.
        let def = ctx.registry.lambdawrap.wrap(LambdaDef::of_source(
            id,
            ctx.env.lexical(),
            scope.clone(),
            argspec,
            typ.clone(),
            table,
            shared,
            facts,
            ParamCalls::default(),
            RecursionKind::NotRecursive,
            spec.id,
            level,
            body,
            flags,
            spec.clone(),
            enclosing,
        ));
        ctx.lambda_defs.insert(id, def.clone());
        Ok(Self::with(spec, def, Type::Fn(typ), around, ActivationCharge::born()))
    }
}

impl Lambda {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = image::LazySpec::decode(buf)?;
        let id = LambdaId::decode(buf)?;
        let typ = Type::decode(buf)?;
        let def = ctx.lambda_defs.get(&id).ok_or(PackError::InvalidFormat)?.clone();
        Ok(Self::with(spec, def, typ, Level::TOP, ActivationCharge::none()))
    }

    fn with(
        spec: impl Into<image::LazySpec>,
        def: Value,
        typ: Type,
        around: Level,
        charged: ActivationCharge,
    ) -> Node {
        Node::new(Self {
            spec: spec.into(),
            def: def.clone(),
            typ,
            named: false,
            around,
            resident: TagValue::stale(def),
            charged,
        })
    }

    /// A literal an instance compiles with no row of its definition's
    /// check (a builtin, an id two nodes share) is checked as a program's
    /// are, in a check of its own.
    fn check_alone(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let check = bounds::Check::begin();
        Update::typecheck0(self, ctx).and_then(|()| check.end(&ctx.env))
    }
}

/// A definition's gate: its body checks once, over a `Nop` per declared
/// argument, raising to a faux catch that collects its throws. Its
/// declared tvars are rigid (the body must be well-typed for any 'a;
/// anonymous '_N inference cells stay bindable) and a self-call knots to
/// its own cells (`CompileCtx::rec_defs`). Every path leaves by `close`.
struct DefGate {
    def: LambdaId,
    depth: u32,
    /// The level the definition stands at, where an unnamed one's
    /// signature belongs.
    outer: Level,
    _at: AtLevel,
    sig: Gc<FnType>,
    faux: RaiseProbe,
    args: LPooled<Vec<Node>>,
    scope: Scope,
    rigid: LPooled<Vec<RigidGate>>,
    _declaring: Declaring,
    /// Each variable the definition writes that is its own, in its header
    /// or bare in its signature: one of a definition around it is that
    /// definition's.
    declared: LPooled<Vec<TVar>>,
    closing: Closing,
}

/// How a definition's check by bounds closes.
#[derive(Clone, Copy)]
enum Closing {
    /// A lambda no binding names that declares no variable: checked at
    /// the level around it, as any expression there.
    Inline,
    /// A definition of its own: the cells the check met since `mark` are
    /// fixed, all but its signature's, which are the scheme's. Where no
    /// binding names it, it then stands as one instance of that scheme.
    Scheme { mark: usize, named: bool },
}

impl DefGate {
    fn open(
        ctx: &mut CompileCtx,
        def: &LambdaDef,
        binding_names: bool,
        around: Level,
    ) -> Self {
        let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        def.typ.collect_tvars_through_bounds(&mut named);
        named.retain(|name, _| !name.starts_with('_'));
        let closing = match binding_names || !named.is_empty() {
            true => Closing::Scheme { mark: solving(|s| s.mark()), named: binding_names },
            false => Closing::Inline,
        };
        let at = match closing {
            Closing::Inline => {
                def.typ.claim(around);
                AtLevel::enter(around)
            }
            Closing::Scheme { .. } => AtLevel::enter(def.level),
        };
        let args = def.typ.args.iter().map(|at| Nop::new(at.typ.clone())).collect();
        let (faux, scope) = RaiseProbe::open(ctx, &def.scope);
        let mut seen: LPooled<AddrSet> = LPooled::take();
        for tv in named.values() {
            Type::TVar(tv.clone()).seed_names_seen(&ctx.env, &mut seen);
        }
        def.typ.for_each_type(&mut |t| {
            let _ = bounds::bounded_by_names(&ctx.env, t);
        });
        let rigid = named.values().map(|tv| tv.open_rigid()).collect();
        let declaring = Declaring::enter(named.values().cloned());
        let declared =
            named.values().filter(|tv| tv.level() == def.level).cloned().collect();
        ctx.rec_defs.insert(def.id);
        ctx.def_gate_depth += 1;
        Self {
            def: def.id,
            depth: def.level.depth(),
            outer: around,
            _at: at,
            sig: def.typ.clone(),
            faux,
            args,
            scope,
            rigid,
            _declaring: declaring,
            declared,
            closing,
        }
    }

    /// What the body raised.
    fn thrown(&self, ctx: &CompileCtx) -> Type {
        self.faux.raised(ctx)
    }

    /// A definition of its own becomes its scheme; where no binding names
    /// it, the one instance of that scheme the lambda stands as: its type,
    /// and its cell for each of the scheme's, by that cell's address.
    fn close(
        mut self,
        ctx: &mut CompileCtx,
        spec: &Expr,
    ) -> Result<Option<(Type, AHashMap<usize, TVar>)>> {
        ctx.def_gate_depth -= 1;
        let mut stands = None;
        let mut closed = Ok(());
        match self.closing {
            Closing::Inline => {
                let sig = Type::Fn(self.sig.clone());
                solving(|s| {
                    for v in bounds::cells_in(&sig) {
                        if !v.is_rigid() && !v.level().is_generic() {
                            s.track(&v);
                        }
                    }
                });
            }
            Closing::Scheme { mark, named } => {
                if named {
                    ctx.env.with_ide(|ide| self.tell_held(ide, spec))
                }
                let sig = Type::Fn(self.sig.clone());
                closed = solving(|s| s.generalize(&ctx.env, &sig, self.depth - 1, mark))
                    .at(spec);
                self.rigid.clear();
                for tv in self.declared.iter() {
                    solving(|s| s.own(tv))
                }
                if !named && closed.is_ok() {
                    let mut copies = AHashMap::default();
                    let one = solving(|s| {
                        let one = s.instantiate_into(
                            &sig,
                            self.depth - 1,
                            self.outer,
                            &mut copies,
                        );
                        s.stand_as(&sig, &copies);
                        one
                    });
                    stands = Some((one, copies))
                }
            }
        }
        ctx.rec_defs.remove(&self.def);
        self.faux.close(ctx);
        self.rigid.clear();
        closed.map(|()| stands)
    }

    /// Tell the editor the quantifiers the close is about to generalize,
    /// which a type shown in the definition's text holds as its own.
    fn tell_held(&self, ide: &mut Ide, spec: &Expr) {
        let Some(end) = spec.end.get() else { return };
        let mut cells = SmallVec::new();
        self.sig.each_quantifier(|name, tv| {
            if let Some(c) = tv.open_cell()
                && !c.level().is_generic()
                && c.level().depth() >= self.depth
            {
                cells.push(c.renamed(name.clone()))
            }
        });
        if !cells.is_empty() {
            ide.held.push(HeldSpan { ori: spec.ori.clone(), pos: spec.pos, end, cells })
        }
    }
}

/// Whether a lambda compiled in `scope` is in a method's value outside
/// every lambda's body: what its signature leaves out is its trait's.
fn method_value(scope: &Scope) -> bool {
    Path::parts(&*scope.lexical)
        .filter(|p| crate::is_fn_block(p) || crate::is_method_block(p))
        .last()
        .is_some_and(crate::is_method_block)
}

/// The refusal of a body whose type the written return would hold were
/// its variables open: each call picks those, a type narrower than a
/// bound included. Told as the annotation that fixes it.
fn picked_return(
    env: &Env,
    rtype: &Type,
    body: &Type,
    e: anyhow::Error,
) -> anyhow::Error {
    if e.downcast_ref::<TypeMismatch>().is_none() {
        return e;
    }
    let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    rtype.collect_tvars(&mut named);
    let mut picked: LPooled<Vec<TVar>> = named
        .drain()
        .map(|(_, tv)| tv)
        .filter(|tv| !tv.generated() && tv.is_rigid() && tv.binding().is_none())
        .collect();
    if picked.is_empty() || !rtype.reset_tvars().decided_holds(env, body).unwrap_or(false)
    {
        return e;
    }
    picked.sort_by(|a, b| a.name.cmp(&b.name));
    crate::format_with_flags(crate::PrintFlag::ReplacePrims, || {
        use std::fmt::Write;
        let mut vars = CompactString::new("");
        for (i, tv) in picked.iter().enumerate() {
            let sep = match i {
                0 => "",
                i if i + 1 == picked.len() => " and ",
                _ => ", ",
            };
            let _ = write!(vars, "{sep}{tv}");
        }
        let s = if picked.len() == 1 { "" } else { "s" };
        let fix = match body.written_form(&mut |_| None) {
            Some(t) => {
                format_compact!("drop `-> {rtype}`, or write the body's type, `-> {t}`")
            }
            None => format_compact!("drop `-> {rtype}`, or write the body's type"),
        };
        anyhow!(
            "{e}: a call picks {vars}, and the body's value need not be of the type{s} \
             it picks; {fix}"
        )
    })
}

fn capture_id(
    id: BindId,
    outer: &Lexical,
    checked: &Env,
    captures: &mut AHashSet<(ModPath, CompactString)>,
) {
    if let Some(b) = checked.by_id.get(&id)
        && outer.binds.get(&b.scope).and_then(|bs| bs.get(&b.name)) == Some(&id)
    {
        captures.insert((b.scope.clone(), b.name.clone()));
    }
}

/// The methods of the impls of every trait `captures` names a dispatcher
/// or the anchor of, or names as a bound in a type, which a call through
/// it may reach once the impl is given back.
fn capture_impls(
    def: &LambdaDef,
    checked: &Env,
    captures: &mut AHashSet<(ModPath, CompactString)>,
) {
    let mut traits: LPooled<AHashSet<TraitId>> = LPooled::take();
    let mut cells: LPooled<AddrSet> = LPooled::take();
    let mut bounds: SmallVec<[TraitId; 2]> = SmallVec::new();
    for (scope, name) in captures.iter() {
        let id = def.env.binds.get(scope).and_then(|bs| bs.get(name));
        traits.extend(id.and_then(|id| checked.trait_of_binding(*id, name)));
        if let Some(b) = id.and_then(|id| checked.by_id.get(id)) {
            b.typ.named_traits(&mut cells, &mut bounds)
        }
    }
    traits.extend(bounds);
    let mut found: LPooled<Vec<(ModPath, CompactString)>> = LPooled::take();
    for t in traits.drain() {
        checked.impl_bindings(t, &def.env, &def.scope.lexical, &mut |s, n| {
            found.push((s.clone(), n.clone()))
        })
    }
    captures.extend(found.drain(..))
}

fn capture_names(
    node: &Node,
    outer: &Lexical,
    checked: &Env,
    captures: &mut AHashSet<(ModPath, CompactString)>,
) {
    let mut add = |id| capture_id(id, outer, checked, captures);
    match node.view() {
        NodeView::Ref(r) => add(r.id),
        NodeView::Connect(c) => add(c.id),
        NodeView::ConnectDeref(c) => add(c.src_id),
        NodeView::Lambda(l) => {
            if let Some(d) = l.def_value().downcast_ref::<LambdaDef>() {
                d.captured_ids(&mut add);
            }
        }
        _ => (),
    }
}

/// The definition's check of its labeled defaults, under the gate:
/// each default compiles in the def's scope and must fit its parameter.
/// Against a declared tvar it must fit the tvar's constraints, not the
/// variable, since a default is allowed to instantiate the variable at
/// a site that omits the argument (`CallSite::check_omitted_defaults`).
/// A default whose type holds an enclosing definition's declared
/// variable fits its parameter whole: a call instantiates no variable of
/// the definitions around it, and an omitting site outside them sees
/// their schemes (`callsite::Judge`).
fn check_defaults(
    ctx: &mut CompileCtx,
    def: &LambdaDef,
    scope: &Scope,
    captures: &mut AHashSet<(ModPath, CompactString)>,
    checked: &mut Vec<Node>,
) -> Result<()> {
    let flags = match &def.origin {
        DefOrigin::Source { flags, .. } => {
            let mut flags = *flags;
            flags.remove(CFlag::WarnUnhandled);
            flags
        }
        DefOrigin::Runtime(_) => return Ok(()),
    };
    for (arg, at) in def.argspec.iter().zip(def.typ.args.iter()) {
        let Some(expr) = arg.kind.default() else { continue };
        super::traits::impl_outside_defaults(expr)?;
        let (node, res) = ctx.with_restored(def.env.clone(), |ctx| {
            let mut node = def.in_signature(ctx, None, |ctx| {
                compile(ctx, flags, expr.clone(), scope, ExprId::new())
            })?;
            super::bind::name_value(&mut node, true);
            let res = judge_default(ctx, flags, scope, at, &mut node);
            Ok::<_, anyhow::Error>((node, res))
        })?;
        if let Err(e) = res {
            let e = e.at(&node.spec());
            ctx.discard(node);
            return Err(e);
        }
        fusion::for_each_node(&node, &mut |n| {
            capture_names(n, &def.env, &ctx.env, captures);
        });
        checked.push(node);
    }
    Ok(())
}

/// Record an LSP module reference site when `t` names a trait (as a
/// parameter's type or a declared quantifier's bound).
pub(super) fn record_trait_ref(env: &Env, t: &Type) {
    if !env.ide.is_lsp() {
        return;
    }
    let Type::Ref(tr) = t else { return };
    let Ok(Some(id)) = env.settled_trait_of_ref(tr) else { return };
    let Some(def) = env.trait_def(id) else { return };
    let (Some(pos), Some(ori)) = (tr.pos, &tr.ori) else { return };
    let mut column = pos.column;
    let mut segs: SmallVec<[SourcePosition; 4]> = SmallVec::new();
    for seg in Path::parts(&*tr.name) {
        segs.push(SourcePosition { line: pos.line, column });
        column += seg.chars().count() as i32 + 2;
    }
    env.push_module_reference(ModuleRefSite {
        pos,
        ori: ori.clone(),
        name: tr.name.clone(),
        canonical: def.path.clone(),
        def_ori: None,
        segments: Some(WrittenPath(segs)),
    });
}

/// The default `node` of the parameter `at` checked against it, in the
/// lexical environment the default compiled in.
fn judge_default(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    at: &FnArgType,
    node: &mut Node,
) -> Result<()> {
    node.typecheck0(ctx).and_then(|()| {
        // XCR gemini for gemini: [bug/critical] `judge_default` passes a default's
        // uninstantiated `Level::Generic` scheme straight to `check_contains` after
        // `check_defaults` marked it with `bind::name_value`, unlike every other caller
        // of `name_value`. Because `bounds::Solving` neither tracks nor settles
        // `Level::Generic` cells, cell-level constraints (`Singleton`, `Ordered`,
        // `Use::Compare`) on the default are skipped during `--check` while mutating
        // the stored scheme cells in place, and tvar-free annotated parameters record
        // `DefaultType::Param` so call sites never re-check the default. This causes
        // check/build divergence with a corrupted scheme, runtime dynamic-bind
        // failures, and unsound acceptance of disallowed operations such as `i64 ==
        // string` executing at runtime. Instantiate `typ` at `current_level()` via
        // `bounds::instantiate` before calling `check_contains` (keeping the raw scheme
        // for `own_default()`), and invoke `callsite::check_hidden_defaults` when
        // `at.typ` hides labels of the default. probe:
        // design/review-2026-12-12/repro/c-node-mod-judge-default-generic-scheme.gx
        // (c-node-mod-02)
        // 2026-12-14 gemini: judge_default instantiates generic schemes before checking
        // defaults; pin
        // lang::cr_w2b::c_node_mod_02_judge_default_instantiates_generic_scheme_refused
        let typ = node.typ().clone();
        // the default's own type is what a call that leaves the label out
        // passes: the default's type itself
        if let Some(default) = at.kind.own_default()
            && !bounds::take(default, &typ)
        {
            return Err(crate::typ::InfiniteType.into());
        }
        let inst = match typ.has_unbound() {
            true => bounds::instantiate(&typ, current_level()),
            false => typ.clone(),
        };
        // a parameter whose type a call decides takes the default at each
        // call that leaves the label out, and at no other; over a declared
        // variable, some instance of it has to
        let target = match (at.typ.has_rigid(), bounds::cells_in(&at.typ).is_empty()) {
            (true, _) => {
                let target = at.typ.reset_tvars();
                target.check_contains(&ctx.env, &inst)?;
                Some(target)
            }
            (false, false) => None,
            (false, true) => {
                at.typ.check_contains(&ctx.env, &inst)?;
                Some(at.typ.clone())
            }
        };
        if let Some(target) = target {
            super::callsite::check_hidden_defaults(
                ctx,
                flags,
                scope,
                node.spec().id,
                &target,
                &inst,
                super::callsite::Narrowing::Copy,
            )?;
        }
        Ok(())
    })
}

impl Lambda {
    fn typecheck0_inner(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let def = self
            .def
            .downcast_ref::<LambdaDef>()
            .ok_or_else(|| anyhow!("failed to unwrap lambda"))?;
        let spec: &Expr = &self.spec;
        crate::defer_written_names(ctx, &Type::Fn(def.typ.clone()), spec)?;
        // Every arg, defaulted labeled ones included, checks as a Nop of
        // its declared type. The defaults are checked first: a call in the
        // body that leaves a label out takes the default its parameter
        // records.
        let mut gate = DefGate::open(ctx, def, self.named, self.around);
        let mut table = None;
        let mut captures: LPooled<AHashSet<(ModPath, CompactString)>> = LPooled::take();
        let mut defaults: LPooled<Vec<Node>> = LPooled::take();
        let record_binds = matches!(
            &def.origin,
            DefOrigin::Source { flags, .. } if flags.contains(CFlag::CheckOnly)
        );
        let res = check_defaults(ctx, def, &gate.scope, &mut captures, &mut defaults);
        let res = res.and_then(|()| {
            def.instantiate(
                &gate.scope,
                ctx,
                &mut gate.args,
                BindMode::Definition,
                ExprId::new(),
            )
            .at(spec)
        });
        let res = res.and_then(|mut f| {
            let ftyp = f.typ().clone();
            // fn-typed params knot like self-calls: a call to `f` unifies
            // against the param's own declared cells (`CompileCtx::def_gate_params`)
            let mut param_knot: LPooled<Vec<BindId>> = LPooled::take();
            if let ApplyView::Lambda(g) = f.view() {
                for (i, pat) in g.args().iter().enumerate() {
                    if let Some(id) = pat.single_bind_id() {
                        ctx.def_gate_params.insert(id, (def.source, i as u32));
                        param_knot.push(id);
                    }
                }
            }
            let res = f.typecheck0(ctx, &mut gate.args).at(spec);
            for id in param_knot.drain(..) {
                ctx.def_gate_params.remove(&id);
            }
            if res.is_ok() {
                def.hold_returned(ctx, &ftyp.rtype);
            }
            if res.is_ok()
                && let ApplyView::Lambda(g) = f.view()
            {
                let (facts, calls) = crate::analysis::def_body_facts(g, ctx);
                def.join_facts(facts);
                if let DefOrigin::Source { flags, .. } = &def.origin {
                    super::select::warn_undriven_effect(ctx, *flags, spec, g)?
                }
                let captured = calls
                    .captured
                    .iter()
                    .filter_map(|id| ctx.def_gate_params.get(id).copied())
                    .collect();
                table = Some(DefTable::record(
                    &g.body,
                    g.args(),
                    &g.env,
                    &ctx.env,
                    facts,
                    calls.own,
                    captured,
                    &mut captures,
                    record_binds,
                ));
                *def.param_calls.lock() = calls;
            }
            ctx.discard_apply(f);
            res?;
            let inferred_throws = gate.thrown(ctx).normalize();
            ftyp.throws.check_contains(&ctx.env, &inferred_throws).at(spec)?;
            Ok(())
        });
        if res.is_ok() {
            def.bound_ids(&ctx.env, &mut |id| {
                capture_id(id, &def.env, &ctx.env, &mut captures)
            });
            capture_impls(def, &ctx.env, &mut captures);
        }
        let mut checked = None;
        if res.is_ok()
            && (table.is_some() || !captures.is_empty() || !defaults.is_empty())
        {
            let mut table = table.unwrap_or_else(|| {
                let mut t = DefTable::default();
                t.facts = *def.facts.lock();
                t
            });
            table.record_defaults(&defaults, &def.env, &ctx.env, record_binds);
            table.captures = captures
                .drain()
                .map(|(scope, name)| Captured::new(&def.scope.lexical, scope, name))
                .collect();
            checked = Some(SArc::new(table));
        }
        for n in defaults.drain(..) {
            ctx.discard(n)
        }
        let closed = gate.close(ctx, spec);
        // a lambda that stands as one instance of its scheme reads its
        // check's types as that instance has them
        let one = closed.as_ref().ok().and_then(|stands| stands.as_ref());
        if let Some(table) = checked {
            let table = match one {
                Some((_, copies)) => SArc::new(table.renamed(copies)),
                None => table,
            };
            def.table.set(Tables { table, outer: None })
        }
        res.and(closed).map(|stands| {
            if let Some((t, _)) = stands {
                self.typ = t
            }
        })
    }
}

impl Update for Lambda {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        let _ = f;
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        let _ = f;
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Lambda, buf);
        self.spec.encode(buf)?;
        self.lambda_id().ok_or(PackError::InvalidFormat)?.encode(buf)?;
        self.typ.encode(buf)
    }

    /// A lambda literal is a constant.
    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if let Some(def) = self.def.downcast_ref::<LambdaDef>() {
            def.pin_captures(ctx.control.lives());
        }
        produce_constant(ctx.event, &mut self.resident, || self.def.clone())
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    // XCR gemini for gemini: [bug/high] `Lambda::delete` calls
    // `ctx.fusion.forget_def(def.id)` only when the literal AST node is deleted, and
    // `FusionCtx::forget_def` ignores ids not yet present in `Emission::caches`. When a
    // closure escapes its defining expression (for example in a REPL or
    // `GXHandle::compile` session via `saved <- g`) and that expression is dropped
    // before the closure is called and fused, its later-compiled callee kernels stay
    // forever in `Emission::caches`, `Emission::names`, `Emission::records`, and
    // `Generation::loaded`, inflating `Generation::live` so `Generation::mostly_dead`
    // stops reclaiming JIT arenas. In addition, `BodyShared::release_held` in the same
    // delete path removes held nested `LambdaId`s from `ctx.lambda_defs` without
    // calling `forget_def` or pruning `ctx.def_assertions`. Track live `LambdaDef`
    // lifetimes (e.g. queuing dead `LambdaId`s on `LambdaDef` drop or skipping caching
    // for unregistered defs) and call `forget_def` / prune `def_assertions` for every
    // id released by `BodyShared::release_held`. probe:
    // design/review-2026-12-12/repro/x-leaks-escaped-jit.py (x-leaks-04)
    // 2026-12-14 gemini: Lambda::delete reclaims JIT defs for escaped closures fused
    // after delete; pin
    // lang::cr_w2b::x_leaks_04_escaped_closure_fused_after_delete_reclaims_jit_defs
    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charged.release(&ctx.control);
        if let Some(def) = self.def.downcast_ref::<LambdaDef>() {
            let share = def.shared.get();
            let (held, nested) = {
                let shared = share.lock();
                (shared.held.as_ref().is_some_and(|h| h.id == def.id), shared.nested)
            };
            if !held {
                ctx.lambda_defs.remove(&def.id);
            }
            let mut released: SmallVec<[LambdaId; 4]> = SmallVec::new();
            if !nested {
                let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
                BodyShared::release_held(share, &mut seen, &mut |id| {
                    ctx.lambda_defs.remove(&id);
                    released.push(id);
                });
            }
            ctx.def_assertions
                .lock()
                .retain(|a| a.id != def.id && !released.contains(&a.id));
            ctx.fusion.forget_def(def.id);
            for id in released {
                ctx.fusion.forget_def(id);
            }
        }
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let saved_reads = ctx.holder_reads.take();
        let res = self.typecheck0_inner(ctx);
        ctx.holder_reads = saved_reads;
        res
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        let def = self
            .def
            .downcast_ref::<LambdaDef>()
            .ok_or_else(|| anyhow!("failed to unwrap lambda"))?;
        let tables = match def.is_builtin() {
            false => types.lambda(self.spec.id),
            true => None,
        };
        let Some(tables) = tables else { return self.check_alone(ctx) };
        let level = def.level;
        let row = {
            let _at = AtLevel::enter(level);
            types.typ(self.spec.id)
        };
        let Some(row) = row else {
            elab_audit::fallback(&self.spec);
            return self.check_alone(ctx);
        };
        if !bounds::take(&self.typ, &row) {
            bailat!(self.spec, "BUG: a lambda's signature took no row")
        }
        // a definition a check by bounds made generic is that scheme, as
        // the instance holds it
        match (bounds::scheme(&row), self.named) {
            (true, _) => (),
            (false, true) => def.typ.generalize(def.level.depth()),
            (false, false) => def.typ.claim(current_level()),
        }
        let own = tables.table.calls_own;
        let mut facts = tables.table.facts;
        let mut captured = SmallVec::new();
        // XCR gemini for gemini: [bug/high] `DefTable::calls_captured` records captured
        // fn-parameters keyed by the enclosing lambda's check-time `LambdaId` (from
        // `Lambda::typecheck0`), but nested lambdas recompiled inside an instance get
        // fresh `LambdaId`s registered in `CompileCtx::instance_fn_params` by
        // `CallSite::register_fn_params`. For 3-level nesting (`outer` -> `mid` ->
        // `inner` calling `mid`'s fn-param `g`), this lookup always returns `None` and
        // sets `own = true` while leaving `captured` empty and `def.facts` pure,
        // causing `analysis::callee_facts` to classify calls to `inner` as pure
        // (skipping select-arm sleep and producing wrong traces in all engines) while
        // causing `#[sync]` to falsely reject valid sync callbacks. In addition,
        // `Lambda::typecheck0` filters `def_gate_params` with `at.typ.is_function`
        // before typechecking the body, omitting unannotated fn parameters even at 2
        // levels. Key `def_gate_params`, `DefTable::calls_captured`, and
        // `instance_fn_params` by `(def.source, param_idx)`, register all single-bind
        // formals without the pre-check `is_function` guard, and degrade `def.facts` to
        // `LambdaFacts::ASYNC` on a genuine miss rather than setting `own = true`.
        // probe: design/review-2026-12-12/repro/c-lambda-calls-captured-3lvl.gx
        // (c-lambda-03)
        // 2026-12-14 gemini: DefTable::calls_captured records transitively captured
        // fn-param calls across nested closures; pin
        // lang::cr_w2b::c_lambda_03_three_level_nested_closure_captured_fn_param_sleeps_arm
        for k in tables.table.calls_captured.iter() {
            match ctx.instance_fn_params.get(k) {
                Some(id) => captured.push(*id),
                None => facts = facts.join(LambdaFacts::ASYNC),
            }
        }
        *def.param_calls.lock() = ParamCalls { own, captured };
        def.join_facts(facts);
        def.table.set(tables);
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Lambda(self)
    }
}

/// `GRAPHIX_ELAB_AUDIT`: reports every error an instance's check raises
/// outside a definition gate, once, at the innermost instance that
/// raised it. The definition and call-site checks are meant to leave
/// elaboration nothing to refuse.
pub(crate) mod elab_audit {
    use crate::{dbgenv, expr::Expr};
    use anyhow::Result;
    use std::cell::Cell;

    thread_local! {
        static REPORTED: Cell<bool> = const { Cell::new(false) };
    }

    pub(crate) fn enter() {
        if dbgenv::graphix_elab_audit() {
            REPORTED.set(false)
        }
    }

    pub(crate) fn leave<T>(gate_depth: usize, kind: &str, spec: &Expr, res: &Result<T>) {
        if let Err(e) = res
            && dbgenv::graphix_elab_audit()
            && gate_depth == 0
            && !REPORTED.replace(true)
        {
            report(kind, spec, format_args!("{e:#}"))
        }
    }

    /// A node its definition's table has no row for (its id is shared,
    /// a default compiled at two sites) is checked in full.
    pub(crate) fn fallback(spec: &Expr) {
        if dbgenv::graphix_elab_audit() {
            report("fallback", spec, format_args!("no check-table row: checked in full"))
        }
    }

    pub(crate) fn report(kind: &str, spec: &Expr, what: std::fmt::Arguments) {
        let text = spec.to_string().replace('\n', " ");
        let text = text.get(..160).unwrap_or(&text);
        eprintln!(
            "ELAB-AUDIT {kind} at {:?}:{} `{text}`: {what}",
            spec.ori.source, spec.pos
        );
        if std::env::var_os("GRAPHIX_ELAB_AUDIT").is_some_and(|v| v == "bt") {
            eprintln!("{}", std::backtrace::Backtrace::force_capture());
        }
    }
}

#[cfg(test)]
mod settle_tests {
    use super::*;
    use netidx_value::Typ;

    fn instance_of(id: ExprId, row: Type) -> InstanceTypes {
        let mut table = DefTable::default();
        table.types.insert(id, row);
        InstanceTypes {
            tables: Tables { table: SArc::new(table), outer: None },
            known: Known::default(),
        }
    }

    #[test]
    fn a_closed_born_type_disjoint_from_a_closed_row_is_refused() {
        let (env, id) = (Env::default(), ExprId::new());
        let mut types = instance_of(id, Type::Primitive(Typ::I64.into()));
        let err = types
            .settle_in(&env, id, &Type::Primitive(Typ::String.into()))
            .expect_err("string where the row is i64");
        assert!(
            err.to_string()
                .contains("is string where its definition's check settled i64")
        );
    }

    #[test]
    fn a_closed_born_type_beside_a_row_that_holds_it_or_is_held_by_it_stands() {
        let (env, id) = (Env::default(), ExprId::new());
        let wide = Type::Set(GcSlice::from_iter([
            Type::Primitive(Typ::I64.into()),
            Type::Primitive(Typ::String.into()),
        ]));
        let string = Type::Primitive(Typ::String.into());
        let mut types = instance_of(id, wide.clone());
        assert!(types.settle_in(&env, id, &string).unwrap());
        let mut types = instance_of(id, string);
        assert!(types.settle_in(&env, id, &wide).unwrap());
    }

    #[test]
    fn lsp_records_trait_in_param_and_bound_positions() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let ide = Arc::new(Mutex::new(Ide::default()));
        state.cx.env.ide = crate::ide::IdeMode::Lsp(Some(ide.clone()));
        let src = arcstr::literal!(
            "{ trait Show { val show: fn(self) -> i64 }; \
               let f = |x: Show| Show::show(x); \
               let g = 'a: Show |x: 'a| Show::show(x); \
               (f, g) }"
        );
        let spec = crate::expr::parser::parse_one(&src)?;
        let _node = compile(
            &mut state.cx,
            BitFlags::empty(),
            spec,
            &Scope::root(),
            ExprId::new(),
        )?;
        let ide = ide.lock();
        let sites: Vec<_> = ide
            .module_references
            .iter()
            .filter(|m| m.canonical.ends_with("/Show"))
            .collect();
        assert!(
            sites.len() >= 2,
            "expected ModuleRefSites for |x: Show| and 'a: Show, got {sites:?}"
        );
        assert_ne!(sites[0].pos, sites[1].pos);
        Ok(())
    }

    #[test]
    fn builtin_and_lambda_decode_reject_mismatched_arity() {
        use crate::{
            BuiltIn,
            arg::{Built, Kind},
            image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
            node::Nop,
            rt::GXRt,
        };
        use arcstr::literal;

        #[derive(Debug)]
        struct TwoArg;
        impl BuiltIn for TwoArg {
            const NAME: &str = "test::two_arg_arity_check";
            const BUILT: Option<Built> = Some(Built {
                params: &[Kind::ANY, Kind::ANY],
                vargs: None,
                ret: Kind::ANY,
            });

            fn init<'a, 'b, 'c, 'd>(
                _: &'a mut CompileCtx,
                _: &'a FnType,
                _: Option<&'d FnType>,
                _: &'b Scope,
                _: &'c [Node],
                _: ExprId,
            ) -> Result<Box<dyn Apply>> {
                Ok(Box::new(Self))
            }

            fn image_decode(
                _: &mut ExecCtx<'_>,
                _: &[Node],
                _: &mut &[u8],
            ) -> Result<Box<dyn Apply>, PackError> {
                Ok(Box::new(Self))
            }
        }
        impl Apply for TwoArg {
            fn image_encode(&self, _: &mut ImageBuf) -> Result<(), PackError> {
                Ok(())
            }
            fn update(&mut self, _: &mut ExecCtx<'_>, _: &mut [Node]) -> &TagValue {
                TagValue::phantom_ref()
            }
            fn sleep(&mut self, _: &mut ExecCtx<'_>) {}
        }

        let decode_builtin = |typ: &FnType,
                              from_len: usize|
         -> Result<BuiltInLambda, PackError> {
            let mut enc = ImageEncoder::new();
            let mut buf = ImageBuf::default();
            EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                typ.encode(&mut buf)?;
                literal!("test::two_arg_arity_check").encode(&mut buf)
            })
            .expect("encode");
            let body_len = buf.len();
            let counts = enc.counts();
            let offsets = enc.finish(&mut buf);
            let bytes = buf.freeze();
            let shared = ImageDecoder::new(counts, bytes.clone(), offsets)
                .expect("decoder")
                .share();
            let mut state = GXRt::new_state().expect("state");
            state.register_builtin::<TwoArg>().expect("register");
            let from: Vec<Node> = (0..from_len).map(|_| Nop::new(Type::Bottom)).collect();
            let mut dec = shared.lock();
            DecodeImage::with(&mut dec, || {
                let mut slice = &bytes[..body_len];
                BuiltInLambda::image_decode(&mut state.view(), &from, &mut slice)
            })
        };

        let two_arg_fn = FnType {
            args: GcSlice::from_iter([
                FnArgType {
                    kind: FnArgKind::Positional { name: None },
                    typ: Type::Bottom,
                },
                FnArgType {
                    kind: FnArgKind::Positional { name: None },
                    typ: Type::Bottom,
                },
            ]),
            ..FnType::default()
        };
        let zero_arg_fn = FnType::default();

        assert!(decode_builtin(&two_arg_fn, 2).is_ok());
        assert!(matches!(decode_builtin(&two_arg_fn, 1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_builtin(&two_arg_fn, 3), Err(PackError::InvalidFormat)));
        // Corrupt FnType claiming 0 args while Built requires 2 args must also fail.
        assert!(matches!(decode_builtin(&zero_arg_fn, 0), Err(PackError::InvalidFormat)));

        // Non-BUILT builtins with explicit ARITY and package signature arity also validate.
        #[derive(Debug)]
        struct ManualFixed;
        impl BuiltIn for ManualFixed {
            const NAME: &str = "test::manual_fixed_arity";
            const ARITY: Option<crate::arg::Arity> = Some(crate::arg::Arity::fixed(2));
            fn init<'a, 'b, 'c, 'd>(
                _: &'a mut CompileCtx,
                _: &'a FnType,
                _: Option<&'d FnType>,
                _: &'b Scope,
                _: &'c [Node],
                _: ExprId,
            ) -> Result<Box<dyn Apply>> {
                Ok(Box::new(Self))
            }
            fn image_decode(
                _: &mut ExecCtx<'_>,
                _: &[Node],
                _: &mut &[u8],
            ) -> Result<Box<dyn Apply>, PackError> {
                Ok(Box::new(Self))
            }
        }
        impl Apply for ManualFixed {
            fn image_encode(&self, _: &mut ImageBuf) -> Result<(), PackError> {
                Ok(())
            }
            fn update(&mut self, _: &mut ExecCtx<'_>, _: &mut [Node]) -> &TagValue {
                TagValue::phantom_ref()
            }
            fn sleep(&mut self, _: &mut ExecCtx<'_>) {}
        }
        let decode_manual = |typ: &FnType, from_len: usize| {
            let mut enc = ImageEncoder::new();
            let mut buf = ImageBuf::default();
            EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                typ.encode(&mut buf)?;
                literal!("test::manual_fixed_arity").encode(&mut buf)
            })
            .expect("encode");
            let body_len = buf.len();
            let counts = enc.counts();
            let offsets = enc.finish(&mut buf);
            let bytes = buf.freeze();
            let shared = ImageDecoder::new(counts, bytes.clone(), offsets)
                .expect("decoder")
                .share();
            let mut state = GXRt::new_state().expect("state");
            state.register_builtin::<ManualFixed>().expect("register");
            let from: Vec<Node> = (0..from_len).map(|_| Nop::new(Type::Bottom)).collect();
            let mut dec = shared.lock();
            DecodeImage::with(&mut dec, || {
                let mut slice = &bytes[..body_len];
                BuiltInLambda::image_decode(&mut state.view(), &from, &mut slice)
            })
        };
        assert!(decode_manual(&two_arg_fn, 2).is_ok());
        assert!(matches!(decode_manual(&zero_arg_fn, 0), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_manual(&two_arg_fn, 1), Err(PackError::InvalidFormat)));
        // register_package_builtin rejects mismatched ARITY vs signature arity.
        let mut state = GXRt::new_state().expect("state");
        assert!(
            state
                .view()
                .register_package_builtin::<ManualFixed>(Some(crate::arg::Arity::fixed(
                    1
                )))
                .is_err()
        );

        // GXLambda with args.len() != typ.args.len() must fail.
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        let body = Nop::new(Type::Bottom);
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            LambdaId::new().encode(&mut buf)?;
            LambdaInstanceId::new().encode(&mut buf)?;
            image::slice_encode(&[StructPatternNode::Ignore], &mut buf)?;
            Gc::new(two_arg_fn.clone()).encode(&mut buf)?;
            body.image_encode(&mut buf)?;
            Option::<SelfCall>::None.encode(&mut buf)?;
            image::lexical_encode(&crate::env::Lexical::default(), &mut buf)
        })
        .expect("encode gxl");
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared =
            ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
        let mut state = GXRt::new_state().expect("state");
        let mut dec = shared.lock();
        let gxl = DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            GXLambda::image_decode(&mut state.view(), &mut slice)
        });
        assert!(matches!(gxl, Err(PackError::InvalidFormat)));
    }
}
