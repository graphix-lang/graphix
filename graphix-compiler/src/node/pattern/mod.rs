mod analysis;
mod compile;
mod refusal;
#[cfg(test)]
mod test;

pub(crate) use compile::{destructure, destructure_let};
pub(super) use refusal::{Holder, members_refusal, rigid_refusal};

use compile::PatCx;

use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Notify, Scope, SourcePosition, Tag, TagValue,
    TypSlice, abstract_value,
    branch::Stamp,
    env::Env,
    expr::{ExprId, Origin, Pattern, WrittenAt},
    image::{ImageBuf, count_decode},
    node::{Held, compiler, list, prune::Prune},
    prune::BoundaryRef,
    rep,
    stack::ensure_sufficient,
    typ::{AbstractId, ShallowScrutinee, Type},
};
use ahash::AHashMap;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError, encode_varint, varint_len};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use triomphe::Arc;

/// The three shapes the exact-length slice pattern compiles against:
/// a tuple (fixed arity), an array, or the native List.
#[derive(Debug, Clone, Copy, PartialEq, Eq, netidx_derive::Pack)]
#[pack(unwrapped)]
pub enum SliceKind {
    Tuple,
    Array,
    List,
}

/// How many fields a struct a struct pattern matches has.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StructWidth {
    /// The field count of the struct type the pattern was compiled or
    /// realigned against.
    Exact(usize),
    /// A partial pattern over a predicate inferred from the fields it
    /// names, which nothing completed.
    AtLeast(usize),
    /// A pattern over struct types that put a field it names at different
    /// places: at least this many fields, each read by its name.
    Named(usize),
}

impl StructWidth {
    pub fn admits(self, len: usize) -> bool {
        match self {
            Self::Exact(n) => len == n,
            Self::AtLeast(n) | Self::Named(n) => len >= n,
        }
    }

    fn parts(self) -> (u8, usize) {
        match self {
            Self::Exact(n) => (0, n),
            Self::AtLeast(n) => (1, n),
            Self::Named(n) => (2, n),
        }
    }

    /// Whether a struct type with `fields` has `name` where this width reads it.
    fn admits_field(
        self,
        fields: &[(ArcStr, Type, WrittenAt)],
        name: &ArcStr,
        i: usize,
    ) -> bool {
        match self {
            Self::Named(_) => fields.iter().any(|(f, _, _)| f == name),
            Self::Exact(_) | Self::AtLeast(_) => {
                fields.get(i).is_some_and(|(f, _, _)| f == name)
            }
        }
    }

    /// The field `name` of the struct `fields`, at `i` where every
    /// struct the pattern takes has it there.
    fn field<'a>(
        self,
        fields: &'a [Value],
        name: &ArcStr,
        i: usize,
    ) -> Option<&'a Value> {
        match self {
            Self::Named(_) => rep::field_named(fields, name).map(|(_, v)| v),
            Self::Exact(_) | Self::AtLeast(_) => match rep::field_at(fields, i) {
                Some((field, v)) if field == name => Some(v),
                _ => None,
            },
        }
    }
}

impl Pack for StructWidth {
    fn encoded_len(&self) -> usize {
        self.parts().encoded_len()
    }

    fn encode(&self, buf: &mut impl bytes::BufMut) -> Result<(), PackError> {
        self.parts().encode(buf)
    }

    fn decode(buf: &mut impl bytes::Buf) -> Result<Self, PackError> {
        match <(u8, usize)>::decode(buf)? {
            (0, n) => Ok(Self::Exact(n)),
            (1, n) => Ok(Self::AtLeast(n)),
            (2, n) => Ok(Self::Named(n)),
            _ => Err(PackError::UnknownTag),
        }
    }
}

#[derive(Debug)]
pub enum StructPatternNode {
    Ignore,
    Literal {
        all: Option<BindId>,
        value: Value,
    },
    Bind(BindId),
    Slice {
        kind: SliceKind,
        all: Option<BindId>,
        binds: Box<[StructPatternNode]>,
    },
    SlicePrefix {
        /// true = the native-list prefix form `[<h, rest..>]`; `tail`
        /// binds the tail as a List, sharing structure.
        list: bool,
        all: Option<BindId>,
        prefix: Box<[StructPatternNode]>,
        tail: Option<BindId>,
    },
    SliceSuffix {
        all: Option<BindId>,
        head: Option<BindId>,
        suffix: Box<[StructPatternNode]>,
    },
    Struct {
        all: Option<BindId>,
        width: StructWidth,
        binds: Box<[(ArcStr, usize, StructPatternNode)]>,
    },
    Variant {
        tag: ArcStr,
        all: Option<BindId>,
        binds: Box<[StructPatternNode]>,
    },
    /// `T(p)`: a value of the abstract type `id`, its payload
    /// destructured by `bind` against `rep`, the representation of
    /// `own`: the type at this scrutinee's parameters, or under an
    /// inferred predicate at parameters of the pattern's own
    Abstract {
        id: AbstractId,
        all: Option<BindId>,
        own: Type,
        rep: Type,
        bind: Box<StructPatternNode>,
    },
    /// Or-alternatives share alternative 0's BindIds, so the id walks
    /// (`ids`, `fresh_ids`, `delete`) visit alternative 0 only; `is_match`
    /// is any-of and `bind` delivers the first matching alternative.
    Or {
        alts: Box<[StructPatternNode]>,
    },
}

impl StructPatternNode {
    pub(crate) fn zonk(&mut self, memo: &mut crate::typ::ZonkMemo) {
        ensure_sufficient(|| match self {
            Self::Ignore | Self::Literal { .. } | Self::Bind(_) => (),
            Self::Slice { binds, .. } | Self::Variant { binds, .. } => {
                for b in binds.iter_mut() {
                    b.zonk(memo);
                }
            }
            Self::SlicePrefix { prefix, .. } => {
                for b in prefix.iter_mut() {
                    b.zonk(memo);
                }
            }
            Self::SliceSuffix { suffix, .. } => {
                for b in suffix.iter_mut() {
                    b.zonk(memo);
                }
            }
            Self::Struct { binds, .. } => {
                for (_, _, b) in binds.iter_mut() {
                    b.zonk(memo);
                }
            }
            Self::Abstract { own, rep, bind, .. } => {
                own.zonk(memo);
                rep.zonk(memo);
                if own.has_tvar() {
                    *own = Type::Bottom;
                }
                if rep.has_tvar() {
                    *rep = Type::Bottom;
                }
                bind.zonk(memo);
            }
            Self::Or { alts } => {
                for a in alts.iter_mut() {
                    a.zonk(memo);
                }
            }
        })
    }
}

/// The members of an inferred Set, one per child: an or-pattern's
/// alternatives, or a slice's elements followed by its rest.
pub(crate) fn set_members(typ: &Type, n: usize) -> Option<TypSlice<Type>> {
    typ.with_deref(|t| match t {
        Some(Type::Set(ts)) if ts.len() == n => Some(ts.clone()),
        _ => None,
    })
}

/// `typ` through its bindings and aliases: the constructor at its head.
/// The chase fills no alias's cell: a name the body names may yet be
/// declared by a later statement.
fn expand(env: &Env, typ: &Type) -> Option<Type> {
    let mut t = typ.deref_cloned()?;
    while let Type::Ref(_) = t {
        t = t.lookup_ref_peek(env).ok()?.deref_cloned()?;
    }
    Some(t)
}

/// The union of `parts`, `None` of none.
fn union_of(mut parts: SmallVec<[Type; 4]>) -> Option<Type> {
    match parts.len() {
        0 => None,
        1 => parts.pop(),
        _ => Some(Type::Set(TypSlice::from_iter(parts)).normalize()),
    }
}

/// Whether `typ`'s head is a constructor every value of it has, or a union
/// of such: an open cell, `Any` or ⊥, alone or in a union, may yet hold a
/// value of any shape.
fn decided_head(env: &Env, typ: &Type) -> bool {
    ensure_sufficient(|| match &expand(env, typ) {
        Some(Type::Set(ts)) => ts.iter().all(|t| decided_head(env, t)),
        Some(
            Type::Primitive(_)
            | Type::Error(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Tuple(_)
            | Type::Struct(_)
            | Type::Variant(..)
            | Type::ByRef(..)
            | Type::Fn(_)
            | Type::Abstract { .. },
        ) => true,
        _ => false,
    })
}

fn struct_fields(env: &Env, typ: &Type) -> Option<TypSlice<(ArcStr, Type, WrittenAt)>> {
    typ.with_deref(|t| match t {
        Some(t @ Type::Ref(_)) => match &t.lookup_ref(env) {
            Ok(Type::Struct(elts)) => Some(elts.clone()),
            Ok(_) | Err(_) => None,
        },
        Some(Type::Struct(elts)) => Some(elts.clone()),
        _ => None,
    })
}

/// One leaf name of a pattern with the part of a type it stands over.
/// `fresh`: the name's own cell is fresh and takes `typ` once the select
/// narrows the arm: a capture (`name@`, a slice's rest), which stands
/// over a whole position, or a name or-alternatives share, which is the
/// union of theirs. Any other plain bind is its position's own cell.
#[derive(Clone)]
pub(super) struct Leaf {
    pub(super) id: BindId,
    pub(super) typ: Type,
    pub(super) fresh: bool,
}

#[derive(Default)]
struct PatMemo {
    footprints:
        Option<LPooled<AHashMap<(usize, crate::typ::DefType, bool), Option<Type>>>>,
    admits: Option<LPooled<AHashMap<(usize, crate::typ::DefType, bool), bool>>>,
    leaves: Option<
        LPooled<AHashMap<(usize, crate::typ::DefType, bool, bool), SmallVec<[Leaf; 4]>>>,
    >,
    may_admit: Option<LPooled<AHashMap<(usize, crate::typ::DefType), bool>>>,
}

/// `leaves` gathered over several members or alternatives, each name
/// once, at the union of its types.
fn merge_leaves(
    env: &Env,
    all: SmallVec<[Leaf; 4]>,
    out: &mut SmallVec<[Leaf; 4]>,
) -> Result<()> {
    let mut by_id: SmallVec<[(BindId, bool, SmallVec<[Type; 2]>); 4]> = SmallVec::new();
    for l in all {
        match by_id.iter_mut().find(|(id, _, _)| *id == l.id) {
            Some((_, _, ts)) => ts.push(l.typ),
            None => by_id.push((l.id, l.fresh, smallvec![l.typ])),
        }
    }
    for (id, fresh, ts) in by_id {
        let typ = match &ts[..] {
            [t] => t.clone(),
            ts => Type::union(env, &ts.iter().collect::<SmallVec<[&Type; 2]>>())?,
        };
        out.push(Leaf { id, typ, fresh })
    }
    Ok(())
}

impl StructPatternNode {
    /// For a tuple destructure pattern `(a, b, …)` with only simple
    /// `Bind`/`Ignore` leaves and no whole-binding, return each `Bind`
    /// leaf's `(BindId, tuple position)`. `None` for any other shape.
    pub fn tuple_leaves(&self) -> Option<Vec<(BindId, usize)>> {
        match self {
            Self::Slice { kind: SliceKind::Tuple, all: None, binds } => {
                let mut out = Vec::with_capacity(binds.len());
                for (i, b) in binds.iter().enumerate() {
                    match b {
                        Self::Bind(id) => out.push((*id, i)),
                        Self::Ignore => {}
                        _ => return None,
                    }
                }
                Some(out)
            }
            _ => None,
        }
    }

    /// For a single-name binding pattern (`x` in `|x| body`), the bound
    /// `BindId`; `None` for destructures / ignores / literals.
    pub fn single_bind_id(&self) -> Option<BindId> {
        match self {
            Self::Bind(id) => Some(*id),
            _ => None,
        }
    }

    pub fn ids<'a>(&'a self, f: &mut (dyn FnMut(BindId) + 'a)) {
        ensure_sufficient(|| self.ids_inner(f))
    }

    fn ids_inner<'a>(&'a self, f: &mut (dyn FnMut(BindId) + 'a)) {
        match self {
            Self::Bind(id) => f(*id),
            Self::Or { alts } => alts[0].ids(f),
            _ => {
                self.whole_binds().for_each(&mut *f);
                for c in self.children() {
                    c.ids(f)
                }
            }
        }
    }

    pub fn bind<F: FnMut(BindId, Value)>(&self, v: &Value, f: &mut F) {
        ensure_sufficient(|| self.bind_inner(v, f))
    }

    fn bind_inner<F: FnMut(BindId, Value)>(&self, v: &Value, f: &mut F) {
        match &self {
            Self::Abstract { id, all, bind, .. } => {
                if let Some(bid) = all {
                    f(*bid, v.clone())
                }
                if let Some(g) = abstract_value::get(v)
                    && g.id == *id
                {
                    bind.bind(&g.payload, f)
                }
            }
            Self::Ignore | Self::Literal { all: None, .. } => (),
            Self::Bind(id) | Self::Literal { all: Some(id), .. } => f(*id, v.clone()),
            // the first matching alternative delivers the shared ids
            Self::Or { alts } => {
                for a in alts.iter() {
                    if a.is_match(v) {
                        return a.bind(v, f);
                    }
                }
            }
            Self::Slice {
                kind: kind @ (SliceKind::Tuple | SliceKind::Array),
                all,
                binds,
            } => match slice_elems(*kind, v) {
                Some(a) if a.len() == binds.len() => {
                    if let Some(id) = all {
                        f(*id, v.clone());
                    }
                    for (j, n) in binds.iter().enumerate() {
                        n.bind(&a[j], f)
                    }
                }
                _ => (),
            },
            Self::Slice { kind: SliceKind::List, all, binds } => {
                if let Some(id) = all {
                    f(*id, v.clone());
                }
                list::zip_prefix(v, binds, |n, h| {
                    n.bind(h, f);
                    true
                });
            }
            Self::Variant { tag: _, all, binds } => {
                if let Some(id) = all {
                    f(*id, v.clone())
                }
                if let Some((_, payload)) = rep::variant(v)
                    && payload.len() == binds.len()
                {
                    for (n, v) in binds.iter().zip(payload) {
                        n.bind(v, f)
                    }
                }
            }
            Self::SlicePrefix { list: false, all, prefix, tail } => {
                match rep::array_elems(v) {
                    Some(a) if a.len() >= prefix.len() => {
                        if let Some(id) = all {
                            f(*id, v.clone())
                        }
                        for (j, n) in prefix.iter().enumerate() {
                            n.bind(&a[j], f)
                        }
                        if let Some(id) = tail {
                            let ss = a.subslice(prefix.len()..).unwrap();
                            f(*id, Value::Array(ss))
                        }
                    }
                    _ => (),
                }
            }
            // heads bind by walking the spine; the tail bind is the k-th
            // tail itself
            Self::SlicePrefix { list: true, all, prefix, tail } => {
                if let Some(id) = all {
                    f(*id, v.clone())
                }
                let rest = list::zip_prefix(v, prefix, |n, h| {
                    n.bind(h, f);
                    true
                });
                if let (Some(rest), Some(id)) = (rest, tail) {
                    f(*id, rest.clone())
                }
            }
            Self::SliceSuffix { all, head, suffix } => match rep::array_elems(v) {
                Some(a) if a.len() >= suffix.len() => {
                    // binds read from the same offset `is_match` skips to
                    let split = a.len() - suffix.len();
                    if let Some(id) = all {
                        f(*id, v.clone())
                    }
                    if let Some(id) = head {
                        let ss = a.subslice(..split).unwrap();
                        f(*id, Value::Array(ss))
                    }
                    let tail = a.subslice(split..).unwrap();
                    for (j, n) in suffix.iter().enumerate() {
                        n.bind(&tail[j], f)
                    }
                }
                _ => (),
            },
            Self::Struct { all, width, binds } => match rep::struct_fields(v) {
                Some(a) if width.admits(a.len()) => {
                    if let Some(id) = all {
                        f(*id, v.clone())
                    }
                    for (name, i, n) in binds.iter() {
                        if let Some(v) = width.field(a, name, *i) {
                            n.bind(v, f)
                        }
                    }
                }
                _ => (),
            },
        }
    }

    pub fn is_match(&self, v: &Value) -> bool {
        ensure_sufficient(|| self.is_match_inner(v))
    }

    fn is_match_inner(&self, v: &Value) -> bool {
        match &self {
            Self::Abstract { id, bind, .. } => match abstract_value::get(v) {
                Some(g) => g.id == *id && bind.is_match(&g.payload),
                None => false,
            },
            Self::Ignore | Self::Bind(_) => true,
            Self::Or { alts } => alts.iter().any(|a| a.is_match(v)),
            Self::Literal { value, .. } => v == value,
            Self::Slice {
                kind: kind @ (SliceKind::Tuple | SliceKind::Array),
                all: _,
                binds,
            } => match slice_elems(*kind, v) {
                Some(a) => {
                    a.len() == binds.len()
                        && binds.iter().zip(a.iter()).all(|(b, v)| b.is_match(v))
                }
                None => false,
            },
            // exactly `binds.len()` cells, each head matching, ending at nil
            Self::Slice { kind: SliceKind::List, all: _, binds } => {
                list::zip_prefix(v, binds, |b, h| b.is_match(h)).is_some_and(list::is_nil)
            }
            Self::Variant { tag, all: _, binds } => match rep::variant(v) {
                Some((t, payload)) => {
                    t == tag
                        && payload.len() == binds.len()
                        && binds.iter().zip(payload).all(|(b, v)| b.is_match(v))
                }
                None => false,
            },
            Self::SlicePrefix { list: false, all: _, prefix, tail: _ } => {
                match rep::array_elems(v) {
                    Some(a) => {
                        a.len() >= prefix.len()
                            && prefix.iter().zip(a.iter()).all(|(b, v)| b.is_match(v))
                    }
                    _ => false,
                }
            }
            Self::SlicePrefix { list: true, all: _, prefix, tail: _ } => {
                list::zip_prefix(v, prefix, |b, h| b.is_match(h)).is_some()
            }
            Self::SliceSuffix { all: _, head: _, suffix } => match rep::array_elems(v) {
                Some(a) => {
                    a.len() >= suffix.len()
                        && suffix
                            .iter()
                            .zip(a.iter().skip(a.len() - suffix.len()))
                            .all(|(b, v)| b.is_match(v))
                }
                _ => false,
            },
            // a field is the pair at its index naming it: a struct of
            // another shape that has the index fails
            Self::Struct { all: _, width, binds } => match rep::struct_fields(v) {
                Some(a) => {
                    width.admits(a.len())
                        && binds.iter().all(|(name, i, p)| {
                            width.field(a, name, *i).is_some_and(|v| p.is_match(v))
                        })
                }
                _ => false,
            },
        }
    }

    pub fn delete(&self, ctx: &mut ExecCtx<'_>) {
        self.ids(&mut |id| {
            ctx.delete_binding(id);
        })
    }
}

/// One arm's consultation verdict. `NoStruct`: the type/structure test
/// failed and the guard was not consulted. `GuardBottom`: the structure
/// matched and the guard's current channel is bottom, so the selection
/// is undecidable and the select bottoms.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ArmMatch {
    NoStruct,
    GuardFalse,
    GuardBottom,
    Matched,
}

#[derive(Debug)]
pub struct PatternNode {
    pub explicit_type_predicate: bool,
    pub type_predicate: Type,
    pub(crate) narrowed_reach: Option<Type>,
    pub structure_predicate: StructPatternNode,
    pub guard: Option<Held>,
}

impl PatternNode {
    pub(crate) fn zonk(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.type_predicate.zonk(memo);
        if let Some(r) = &mut self.narrowed_reach {
            r.zonk(memo);
        }
        self.structure_predicate.zonk(memo);
    }

    fn with(
        explicit_type_predicate: bool,
        type_predicate: Type,
        structure_predicate: StructPatternNode,
        guard: Option<Held>,
    ) -> Self {
        Self {
            explicit_type_predicate,
            type_predicate,
            narrowed_reach: None,
            structure_predicate,
            guard,
        }
    }

    pub(crate) fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.explicit_type_predicate.encode(buf)?;
        self.type_predicate.encode(buf)?;
        self.structure_predicate.encode(buf)?;
        self.guard.is_some().encode(buf)?;
        match &self.guard {
            Some(g) => g.image_encode(buf),
            None => Ok(()),
        }
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let explicit_type_predicate = bool::decode(buf)?;
        let type_predicate = Type::decode(buf)?;
        let structure_predicate = StructPatternNode::decode(buf)?;
        let guard = match bool::decode(buf)? {
            true => Some(Held::image_decode(ctx, buf)?),
            false => None,
        };
        Ok(Self::with(
            explicit_type_predicate,
            type_predicate,
            structure_predicate,
            guard,
        ))
    }

    pub(super) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: &Pattern,
        scope: &Scope,
        top_id: ExprId,
        pos: SourcePosition,
        ori: Arc<Origin>,
    ) -> Result<Self> {
        let (explicit, type_predicate, head_for_check) = match &spec.type_predicate {
            Some(t) => {
                let t = super::lambda::body_annotation(ctx, t, &scope.lexical);
                crate::warn_later_block_names(ctx, flags, &t)?;
                t.refuse_quantified_fns(&ctx.env)?;
                if let Some(name) = t.trait_as_type(&ctx.env) {
                    bail!(
                        "trait {name} used as a type: a trait is a bound — write it as \
                         a parameter's type (`fn(x: {name})`) or a quantifier's \
                         (`fn<'a: {name}>`)"
                    )
                }
                let resolved = t.lookup_ref(&ctx.env)?;
                t.seed_refs(&ctx.env);
                (true, t, resolved)
            }
            None => {
                let typ = spec
                    .structure_predicate
                    .infer_type_predicate(&ctx.env, &scope.lexical)?;
                let head = typ.clone();
                (false, typ, head)
            }
        };
        // an explicit predicate on an abstract type is a nominal tag
        // test that compares the parameters a Graphix-minted value
        // carries; a Rust-backed value carries its id alone, and the
        // select refuses a test over two of its instantiations
        match &head_for_check {
            Type::Fn(_) => bail!("can't match on Fn type"),
            t if explicit && t.holds_fn(&ctx.env) => {
                bail!(
                    "can't match on a type holding a function: a test tells a function from a value, not one signature from another"
                )
            }
            Type::App(..) | Type::Hole => bail!("can't match on a type constructor"),
            Type::Bound(_) => {
                bail!("can't match on a constraint")
            }
            Type::Bottom
            | Type::Abstract { .. }
            | Type::Any
            | Type::Primitive(_)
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
            | Type::Map { .. }
            | Type::ByRef(..)
            | Type::Tuple(_)
            | Type::Variant(_, _, _)
            | Type::Struct(_)
            | Type::Ref(_) => (),
        }
        let sp = &spec.structure_predicate;
        // the structure stands by its own shape and its names are
        // cells: the check routes what reaches the arm to them
        let shape = sp.infer_type_predicate(&ctx.env, &scope.lexical)?;
        let cx = PatCx {
            scope,
            pos,
            ori: &ori,
            inferred: true,
            own_payloads: true,
            holder: Holder::Arm,
            whole: sp,
        };
        let structure_predicate = StructPatternNode::compile_with(ctx, cx, &shape, sp)?;
        structure_predicate.ids(&mut |id| ctx.env.retype(id, Type::empty_tvar()));
        let guard = spec
            .guard
            .as_ref()
            .map(|g| {
                Prune::compile(ctx, |ctx| {
                    compiler::compile(ctx, flags, g.clone(), &scope, top_id)
                })
            })
            .transpose()?
            .map(Held::new);
        Ok(Self::with(explicit, type_predicate, structure_predicate, guard))
    }

    /// Deliver the scrutinee's destructured leaves to this arm's binds,
    /// carrying the scrutinee's production tag: a stale scrutinee binds
    /// stale leaves, never fired ones. The walk passes no reader inside
    /// the guard: the guard reads the binds through its own consult,
    /// [`Self::bind_tentative`], whenever it runs.
    pub(super) fn bind_event(&self, ctx: &mut ExecCtx<'_>, v: &Value, tag: Tag) {
        let took = self.guard_boundary();
        let hold_written = !tag.triggers() && !ctx.event.born();
        self.structure_predicate.bind(v, &mut |id, v| {
            if hold_written
                && ctx.var_written(id)
                && (ctx.event.variables.contains_key(&id)
                    || ctx.rt.store_get(&id).is_some_and(|(tv, _)| !tv.tag().is_bottom()))
            {
                return;
            }
            ctx.deliver_took(id, TagValue::tagged(v, tag), Notify::Walk, took)
        })
    }

    /// The walk-pruning boundary around the guard.
    pub(super) fn guard_boundary(&self) -> Option<&BoundaryRef> {
        self.guard.as_ref().and_then(|g| g.node.as_prune()).map(|p| p.boundary_ref())
    }

    /// [`Self::bind_event`] for a guard's tick, returning the store
    /// entries it replaced for [`Self::retract`]. `held`: the guard ran on
    /// these leaves at its last consult, which was the select's last run,
    /// so its readers hold them and none is marked; a reader outside the
    /// guard reads what the retract puts back. Tentative binds record no
    /// late fires and no cross-root production; the arm's take delivers
    /// those if the guard passes.
    pub(super) fn bind_tentative(
        &self,
        ctx: &mut ExecCtx<'_>,
        v: &Value,
        tag: Tag,
        held: bool,
    ) -> SmallVec<[(BindId, Option<(TagValue, Stamp)>, crate::branch::Prior<TagValue>); 4]>
    {
        let mut saved = SmallVec::new();
        self.structure_predicate.ids(&mut |id| {
            let prev_store = ctx.rt.store_get(&id).cloned();
            let prev_var = ctx.event.variables.put(id, TagValue::phantom());
            saved.push((id, prev_store, prev_var));
        });
        // retracted, so never a stand an outside reader takes as a fire
        let stood = if tag.triggers() { tag } else { tag.quiet() };
        if held {
            debug_assert!(!tag.triggers() && !tag.moved());
            self.structure_predicate
                .bind(v, &mut |id, v| ctx.restand(id, TagValue::tagged(v, stood)))
        } else {
            let bottom = tag.is_bottom();
            self.structure_predicate.bind(v, &mut |id, v| {
                let st = match bottom {
                    true => TagValue::tagged(Value::Null, stood),
                    false => TagValue::tagged(v.clone(), stood),
                };
                if stood.triggers() {
                    ctx.rt.store_insert(id, st);
                } else {
                    ctx.stand(id, st);
                }
                ctx.publish(id, TagValue::tagged(v, tag));
            });
        }
        saved
    }

    /// Undo a [`Self::bind_tentative`]: the overlay and the store as
    /// they were, so an arm not taken leaves no value behind.
    pub(super) fn retract(
        &self,
        ctx: &mut ExecCtx<'_>,
        saved: SmallVec<
            [(BindId, Option<(TagValue, Stamp)>, crate::branch::Prior<TagValue>); 4],
        >,
    ) {
        for (id, prev_store, prev_var) in saved.into_iter().rev() {
            ctx.event.variables.put_back(id, prev_var);
            ctx.rt.store_put(id, prev_store);
        }
    }

    /// Update the guard, which the chain reaches, and return its
    /// production tag (`None` = no guard). The caller reads channel
    /// bottomness off `guard.tag`.
    pub(super) fn update(&mut self, ctx: &mut ExecCtx<'_>) -> Option<Tag> {
        match &mut self.guard {
            None => None,
            Some(g) => Some(g.update(ctx)),
        }
    }

    /// The chain no longer reaches the guard: it sleeps.
    pub(super) fn sleep_guard(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(g) = &mut self.guard {
            g.sleep(ctx)
        }
    }

    /// The O(1) shallow discriminator for this arm's predicate
    /// against the select's scrutinee type ([`Type::shallow_discriminant`]);
    /// `None` = run the full `is_a` walk. Read once every tvar in the
    /// predicate is settled, at the select's first consult.
    pub(super) fn shallow_discriminant(
        &self,
        env: &Env,
        scrutinee: &ShallowScrutinee,
    ) -> Option<Type> {
        let shallow = scrutinee.discriminant(env, &self.type_predicate).filter(|_| {
            !self.explicit_type_predicate || self.covers_what_it_meets(env, scrutinee)
        });
        if crate::dbgenv::gxdbg_shallow() {
            match &shallow {
                Some(t) => eprintln!("SHALLOW {} => {t}", self.type_predicate),
                None => eprintln!("SHALLOW {} => deep", self.type_predicate),
            }
        }
        shallow
    }

    /// Whether a written predicate holds the whole of every member of
    /// `scrutinee` it could match, so telling the members apart decides
    /// it: `Array<i64> as a` over `Array<[i64, string]>` tests elements.
    fn covers_what_it_meets(&self, env: &Env, scrutinee: &ShallowScrutinee) -> bool {
        scrutinee.members(env).is_some_and(|members| {
            self.type_predicate.holds_what_it_meets(env, members, Type::could_match)
        })
    }

    /// Whether the arm's type and structure predicates admit `v`, given
    /// the arm's shallow discriminator. The checker narrows the arm's
    /// binds by exactly this, so a value that fails it is never
    /// delivered to them.
    pub(super) fn shape_matches(
        &self,
        env: &Env,
        shallow: Option<&Type>,
        v: &Value,
    ) -> bool {
        let t = shallow.unwrap_or(&self.type_predicate);
        t.is_a(env, v) && self.structure_predicate.is_match(v)
    }

    /// The arm's verdict over a value whose shape test gave `shaped`
    /// ([`Self::shape_matches`]).
    pub(super) fn arm_match(&self, shaped: bool) -> ArmMatch {
        if !shaped {
            return ArmMatch::NoStruct;
        }
        match &self.guard {
            None => ArmMatch::Matched,
            Some(g) => {
                if g.tag.is_bottom() {
                    return ArmMatch::GuardBottom;
                }
                match g.value.as_ref().and_then(|v| v.clone().get_as::<bool>()) {
                    Some(true) => ArmMatch::Matched,
                    // a non-bool guard is a type error upstream
                    Some(false) | None => ArmMatch::GuardFalse,
                }
            }
        }
    }

    pub(super) fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(n) = &mut self.guard {
            n.node.delete(ctx)
        }
        self.structure_predicate.delete(ctx)
    }
}

/// The elements a tuple or array slice pattern reads from `v`.
fn slice_elems(kind: SliceKind, v: &Value) -> Option<&[Value]> {
    match kind {
        SliceKind::Tuple => rep::tuple_elems(v),
        _ => rep::array_elems(v).map(|a| &a[..]),
    }
}

fn boxed_len(items: &[StructPatternNode]) -> usize {
    varint_len(items.len() as u64) + items.iter().map(|p| p.encoded_len()).sum::<usize>()
}

fn boxed_encode(
    items: &[StructPatternNode],
    buf: &mut impl bytes::BufMut,
) -> Result<(), PackError> {
    encode_varint(items.len() as u64, buf);
    for p in items {
        p.encode(buf)?;
    }
    Ok(())
}

/// The compiled pattern is data: bind ids, literals and shapes.
impl Drop for StructPatternNode {
    fn drop(&mut self) {
        if matches!(self, Self::Ignore | Self::Literal { .. } | Self::Bind(_)) {
            return;
        }
        let mut stack: LPooled<Vec<Self>> = LPooled::take();
        let peel = |p: &mut Self, stack: &mut Vec<Self>| match p {
            Self::Ignore | Self::Literal { .. } | Self::Bind(_) => {}
            Self::Slice { binds: ps, .. }
            | Self::SlicePrefix { prefix: ps, .. }
            | Self::SliceSuffix { suffix: ps, .. }
            | Self::Variant { binds: ps, .. }
            | Self::Or { alts: ps } => {
                for sub in ps.iter_mut() {
                    stack.push(std::mem::replace(sub, Self::Ignore));
                }
            }
            Self::Struct { binds, .. } => {
                for (_, _, sub) in binds.iter_mut() {
                    stack.push(std::mem::replace(sub, Self::Ignore));
                }
            }
            Self::Abstract { bind, .. } => {
                stack.push(std::mem::replace(&mut **bind, Self::Ignore));
            }
        };
        peel(self, &mut stack);
        while let Some(mut cur) = stack.pop() {
            peel(&mut cur, &mut stack);
        }
    }
}

const MAX_STRUCT_PATTERN_DEPTH: u32 = 1024;

impl Pack for StructPatternNode {
    fn encoded_len(&self) -> usize {
        ensure_sufficient(|| self.encoded_len_inner())
    }

    fn encode(&self, buf: &mut impl bytes::BufMut) -> Result<(), PackError> {
        ensure_sufficient(|| self.encode_inner(buf))
    }

    fn decode(buf: &mut impl bytes::Buf) -> Result<Self, PackError> {
        Self::decode_depth(buf, 0)
    }
}

impl StructPatternNode {
    fn encoded_len_inner(&self) -> usize {
        1 + match self {
            Self::Ignore => 0,
            Self::Literal { all, value } => all.encoded_len() + value.encoded_len(),
            Self::Bind(id) => id.encoded_len(),
            Self::Slice { kind, all, binds } => {
                kind.encoded_len() + all.encoded_len() + boxed_len(binds)
            }
            Self::SlicePrefix { list, all, prefix, tail } => {
                list.encoded_len()
                    + all.encoded_len()
                    + boxed_len(prefix)
                    + tail.encoded_len()
            }
            Self::SliceSuffix { all, head, suffix } => {
                all.encoded_len() + head.encoded_len() + boxed_len(suffix)
            }
            Self::Struct { all, width, binds } => {
                all.encoded_len()
                    + width.encoded_len()
                    + varint_len(binds.len() as u64)
                    + binds
                        .iter()
                        .map(|(n, i, p)| {
                            n.encoded_len() + i.encoded_len() + p.encoded_len()
                        })
                        .sum::<usize>()
            }
            Self::Variant { tag, all, binds } => {
                tag.encoded_len() + all.encoded_len() + boxed_len(binds)
            }
            Self::Abstract { id, all, own, rep, bind } => {
                id.encoded_len()
                    + all.encoded_len()
                    + own.encoded_len()
                    + rep.encoded_len()
                    + bind.encoded_len()
            }
            Self::Or { alts } => boxed_len(alts),
        }
    }

    fn encode_inner(&self, buf: &mut impl bytes::BufMut) -> Result<(), PackError> {
        match self {
            Self::Ignore => buf.put_u8(0),
            Self::Literal { all, value } => {
                buf.put_u8(1);
                all.encode(buf)?;
                value.encode(buf)?
            }
            Self::Bind(id) => {
                buf.put_u8(2);
                id.encode(buf)?
            }
            Self::Slice { kind, all, binds } => {
                buf.put_u8(3);
                kind.encode(buf)?;
                all.encode(buf)?;
                boxed_encode(binds, buf)?
            }
            Self::SlicePrefix { list, all, prefix, tail } => {
                buf.put_u8(4);
                list.encode(buf)?;
                all.encode(buf)?;
                boxed_encode(prefix, buf)?;
                tail.encode(buf)?
            }
            Self::SliceSuffix { all, head, suffix } => {
                buf.put_u8(5);
                all.encode(buf)?;
                head.encode(buf)?;
                boxed_encode(suffix, buf)?
            }
            Self::Struct { all, width, binds } => {
                buf.put_u8(6);
                all.encode(buf)?;
                width.encode(buf)?;
                encode_varint(binds.len() as u64, buf);
                for (n, i, p) in binds.iter() {
                    n.encode(buf)?;
                    i.encode(buf)?;
                    p.encode(buf)?;
                }
            }
            Self::Variant { tag, all, binds } => {
                buf.put_u8(7);
                tag.encode(buf)?;
                all.encode(buf)?;
                boxed_encode(binds, buf)?
            }
            Self::Abstract { id, all, own, rep, bind } => {
                buf.put_u8(8);
                id.encode(buf)?;
                all.encode(buf)?;
                own.encode(buf)?;
                rep.encode(buf)?;
                bind.encode(buf)?
            }
            Self::Or { alts } => {
                buf.put_u8(9);
                boxed_encode(alts, buf)?
            }
        }
        Ok(())
    }

    fn decode_depth(buf: &mut impl bytes::Buf, depth: u32) -> Result<Self, PackError> {
        if depth >= MAX_STRUCT_PATTERN_DEPTH {
            return Err(PackError::InvalidFormat);
        }
        let next = depth + 1;
        let mut body = || -> Result<Self, PackError> {
            let decode_slice =
                |buf: &mut _| -> Result<Box<[StructPatternNode]>, PackError> {
                    let n = count_decode(buf)?;
                    let mut out = Vec::with_capacity(crate::image::prealloc(n));
                    for _ in 0..n {
                        out.push(Self::decode_depth(buf, next)?);
                    }
                    Ok(out.into_boxed_slice())
                };
            if !buf.has_remaining() {
                return Err(PackError::BufferShort);
            }
            Ok(match buf.get_u8() {
                0 => Self::Ignore,
                1 => Self::Literal { all: Pack::decode(buf)?, value: Pack::decode(buf)? },
                2 => Self::Bind(Pack::decode(buf)?),
                3 => Self::Slice {
                    kind: Pack::decode(buf)?,
                    all: Pack::decode(buf)?,
                    binds: decode_slice(buf)?,
                },
                4 => Self::SlicePrefix {
                    list: Pack::decode(buf)?,
                    all: Pack::decode(buf)?,
                    prefix: decode_slice(buf)?,
                    tail: Pack::decode(buf)?,
                },
                5 => Self::SliceSuffix {
                    all: Pack::decode(buf)?,
                    head: Pack::decode(buf)?,
                    suffix: decode_slice(buf)?,
                },
                6 => {
                    let all = Pack::decode(buf)?;
                    let width = Pack::decode(buf)?;
                    let n = count_decode(buf)?;
                    let mut binds = Vec::with_capacity(crate::image::prealloc(n));
                    for _ in 0..n {
                        binds.push((
                            Pack::decode(buf)?,
                            Pack::decode(buf)?,
                            Self::decode_depth(buf, next)?,
                        ));
                    }
                    let binds = binds.into_boxed_slice();
                    Self::Struct { all, width, binds }
                }
                7 => Self::Variant {
                    tag: Pack::decode(buf)?,
                    all: Pack::decode(buf)?,
                    binds: decode_slice(buf)?,
                },
                8 => Self::Abstract {
                    id: Pack::decode(buf)?,
                    all: Pack::decode(buf)?,
                    own: Pack::decode(buf)?,
                    rep: Pack::decode(buf)?,
                    bind: Box::new(Self::decode_depth(buf, next)?),
                },
                9 => {
                    let alts = decode_slice(buf)?;
                    if alts.is_empty() {
                        return Err(PackError::InvalidFormat);
                    }
                    Self::Or { alts }
                }
                _ => return Err(PackError::UnknownTag),
            })
        };
        graphix_types::image::with_decode_depth(|| {
            if depth & 31 == 0 { ensure_sufficient(body) } else { body() }
        })
    }
}
