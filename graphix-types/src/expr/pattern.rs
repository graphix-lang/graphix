use super::{
    Expr, IntRadix, ModPath, Name, WrittenAt, WrittenForm, parser, print::Literal,
};
use crate::{
    Gc, GcSlice, PrintFlag,
    env::{Env, EphemeralKeep, current_abstracts},
    format_with_flags,
    image::{PREALLOC_CAP, decode_count, with_decode_depth},
    print_as_written,
    stack::ensure_sufficient,
    typ::{AbstractId, TVar, Type, strictly_identical},
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, encode_varint, varint_len};
use netidx_derive::Pack;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{cell::Cell, fmt};
use triomphe::Arc;

// XCR gemini for gemini: [bug/high] `StructurePattern` derives `Pack` with no nesting
// depth cap and no `stack::ensure_sufficient`, and lacks a stack-guarded `Drop`.
// Because `ExprKind::decode` decodes `StructurePattern` directly inside
// `Expr::syntax_decode`, deeply nested pattern wrappers (e.g. `StructurePattern::Or` at
// 2 bytes per level) bypass `ExprDepthGuard` and abort `graphix` with a native stack
// overflow (`SIGABRT`) on a ~120 KB crafted session image instead of returning
// `PackError::InvalidFormat` and falling back to cold compile. Hand-implement `Pack`
// for `StructurePattern` with a nesting depth cap and periodic
// `stack::ensure_sufficient` matching `Expr::syntax_decode`, and add a stack-guarded
// `Drop` matching `Expr::drop`. probe:
// design/review-2026-12-12/repro/t-expr-core-pattern-decode-stack-overflow.py
// (t-expr-core-01)
// 2026-12-13 gemini: Added iterative Drop for Origin walking parent Arc chain in
// graphix-types/src/expr/mod.rs. Pin: graphix-types
// expr::origin_drop_tests::deep_origin_drops_iteratively.
// 2026-12-13 gemini: Correction: hand-implemented Pack for StructurePattern with
// MAX_PATTERN_DECODE_DEPTH=1024 + with_decode_depth + prealloc cap + non-empty Or +
// iterative Drop in graphix-types/src/expr/pattern.rs (and iterative Drop for Origin in
// expr/mod.rs). Pin: graphix-types
// expr::pattern::tests::structure_pattern_drops_iteratively_and_rejects_corrupt_pack.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum StructurePattern {
    Ignore,
    /// A literal, and for a string how it was delimited.
    Literal {
        all: Option<Name>,
        value: Value,
        form: WrittenForm,
    },
    Bind(Name),
    Slice {
        /// true = a list pattern `[<..>]` over the native List; false
        /// = an array slice.
        list: bool,
        all: Option<Name>,
        binds: Arc<[StructurePattern]>,
    },
    SlicePrefix {
        /// true = `[<h, rest..>]` — `tail` binds the tail as a List, O(1).
        list: bool,
        all: Option<Name>,
        prefix: Arc<[StructurePattern]>,
        tail: Option<Name>,
    },
    SliceSuffix {
        all: Option<Name>,
        head: Option<Name>,
        suffix: Arc<[StructurePattern]>,
    },
    Tuple {
        all: Option<Name>,
        binds: Arc<[StructurePattern]>,
    },
    Variant {
        all: Option<Name>,
        tag: ArcStr,
        binds: Arc<[StructurePattern]>,
    },
    /// `T(p)` — destructure a value of the abstract type at `name`
    /// into its payload
    Abstract {
        all: Option<Name>,
        name: ModPath,
        /// where `name` was written
        at: WrittenAt,
        bind: Arc<StructurePattern>,
    },
    Struct {
        exhaustive: bool,
        all: Option<Name>,
        binds: Arc<[(ArcStr, StructurePattern, WrittenAt)]>,
    },
    /// Or-alternatives `p1 | p2 | …`. Flat: ≥ 2 alternatives, none itself
    /// an `Or`. Every alternative binds the same names (a shared name's
    /// type is the union of the alternatives'), so name-set walks read
    /// alternative 0.
    Or(Arc<[StructurePattern]>),
}

const MAX_PATTERN_DECODE_DEPTH: u32 = 1024;

thread_local! {
    static PATTERN_DECODE_DEPTH: Cell<u32> = const { Cell::new(0) };
}

impl Drop for StructurePattern {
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
            | Self::Tuple { binds: ps, .. }
            | Self::Variant { binds: ps, .. }
            | Self::Or(ps) => {
                if let Some(slice) = Arc::get_mut(ps) {
                    for sub in slice.iter_mut() {
                        stack.push(std::mem::replace(sub, Self::Ignore));
                    }
                }
            }
            Self::Abstract { bind, .. } => {
                if let Some(sub) = Arc::get_mut(bind) {
                    stack.push(std::mem::replace(sub, Self::Ignore));
                }
            }
            Self::Struct { binds, .. } => {
                if let Some(slice) = Arc::get_mut(binds) {
                    for (_, sub, _) in slice.iter_mut() {
                        stack.push(std::mem::replace(sub, Self::Ignore));
                    }
                }
            }
        };
        peel(self, &mut stack);
        while let Some(mut cur) = stack.pop() {
            peel(&mut cur, &mut stack);
        }
    }
}

fn slice_encoded_len(ps: &[StructurePattern]) -> usize {
    varint_len(ps.len() as u64) + ps.iter().map(Pack::encoded_len).sum::<usize>()
}

fn slice_encode(ps: &[StructurePattern], buf: &mut impl BufMut) -> Result<(), PackError> {
    encode_varint(ps.len() as u64, buf);
    for p in ps {
        p.encode(buf)?;
    }
    Ok(())
}

fn slice_decode(buf: &mut impl Buf) -> Result<Arc<[StructurePattern]>, PackError> {
    let n = decode_count(buf, 1)?;
    let mut out = Vec::with_capacity(n.min(PREALLOC_CAP));
    for _ in 0..n {
        out.push(StructurePattern::decode(buf)?);
    }
    Ok(Arc::from_iter(out))
}

impl Pack for StructurePattern {
    fn encoded_len(&self) -> usize {
        ensure_sufficient(|| {
            1 + match self {
                Self::Ignore => 0,
                Self::Literal { all, value, form } => {
                    all.encoded_len() + value.encoded_len() + form.encoded_len()
                }
                Self::Bind(name) => name.encoded_len(),
                Self::Slice { list, all, binds } => {
                    list.encoded_len() + all.encoded_len() + slice_encoded_len(binds)
                }
                Self::SlicePrefix { list, all, prefix, tail } => {
                    list.encoded_len()
                        + all.encoded_len()
                        + slice_encoded_len(prefix)
                        + tail.encoded_len()
                }
                Self::SliceSuffix { all, head, suffix } => {
                    all.encoded_len() + head.encoded_len() + slice_encoded_len(suffix)
                }
                Self::Tuple { all, binds } => {
                    all.encoded_len() + slice_encoded_len(binds)
                }
                Self::Variant { all, tag, binds } => {
                    all.encoded_len() + tag.encoded_len() + slice_encoded_len(binds)
                }
                Self::Abstract { all, name, at, bind } => {
                    all.encoded_len()
                        + name.encoded_len()
                        + at.encoded_len()
                        + bind.encoded_len()
                }
                Self::Struct { exhaustive, all, binds } => {
                    exhaustive.encoded_len()
                        + all.encoded_len()
                        + varint_len(binds.len() as u64)
                        + binds
                            .iter()
                            .map(|(n, p, at)| {
                                n.encoded_len() + p.encoded_len() + at.encoded_len()
                            })
                            .sum::<usize>()
                }
                Self::Or(alts) => slice_encoded_len(alts),
            }
        })
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        ensure_sufficient(|| {
            match self {
                Self::Ignore => buf.put_u8(0),
                Self::Literal { all, value, form } => {
                    buf.put_u8(1);
                    all.encode(buf)?;
                    value.encode(buf)?;
                    form.encode(buf)?;
                }
                Self::Bind(name) => {
                    buf.put_u8(2);
                    name.encode(buf)?;
                }
                Self::Slice { list, all, binds } => {
                    buf.put_u8(3);
                    list.encode(buf)?;
                    all.encode(buf)?;
                    slice_encode(binds, buf)?;
                }
                Self::SlicePrefix { list, all, prefix, tail } => {
                    buf.put_u8(4);
                    list.encode(buf)?;
                    all.encode(buf)?;
                    slice_encode(prefix, buf)?;
                    tail.encode(buf)?;
                }
                Self::SliceSuffix { all, head, suffix } => {
                    buf.put_u8(5);
                    all.encode(buf)?;
                    head.encode(buf)?;
                    slice_encode(suffix, buf)?;
                }
                Self::Tuple { all, binds } => {
                    buf.put_u8(6);
                    all.encode(buf)?;
                    slice_encode(binds, buf)?;
                }
                Self::Variant { all, tag, binds } => {
                    buf.put_u8(7);
                    all.encode(buf)?;
                    tag.encode(buf)?;
                    slice_encode(binds, buf)?;
                }
                Self::Abstract { all, name, at, bind } => {
                    buf.put_u8(8);
                    all.encode(buf)?;
                    name.encode(buf)?;
                    at.encode(buf)?;
                    bind.encode(buf)?;
                }
                Self::Struct { exhaustive, all, binds } => {
                    buf.put_u8(9);
                    exhaustive.encode(buf)?;
                    all.encode(buf)?;
                    encode_varint(binds.len() as u64, buf);
                    for (n, p, at) in binds.iter() {
                        n.encode(buf)?;
                        p.encode(buf)?;
                        at.encode(buf)?;
                    }
                }
                Self::Or(alts) => {
                    buf.put_u8(10);
                    slice_encode(alts, buf)?;
                }
            }
            Ok(())
        })
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        struct Guard(u32);
        impl Drop for Guard {
            fn drop(&mut self) {
                PATTERN_DECODE_DEPTH.with(|d| d.set(self.0));
            }
        }
        let depth = PATTERN_DECODE_DEPTH.with(|d| {
            let cur = d.get();
            if cur >= MAX_PATTERN_DECODE_DEPTH {
                Err(PackError::InvalidFormat)
            } else {
                d.set(cur + 1);
                Ok(cur)
            }
        })?;
        let _guard = Guard(depth);
        let mut decode_body = || -> Result<Self, PackError> {
            if !buf.has_remaining() {
                return Err(PackError::BufferShort);
            }
            Ok(match buf.get_u8() {
                0 => Self::Ignore,
                1 => Self::Literal {
                    all: Pack::decode(buf)?,
                    value: Pack::decode(buf)?,
                    form: Pack::decode(buf)?,
                },
                2 => Self::Bind(Pack::decode(buf)?),
                3 => Self::Slice {
                    list: Pack::decode(buf)?,
                    all: Pack::decode(buf)?,
                    binds: slice_decode(buf)?,
                },
                4 => Self::SlicePrefix {
                    list: Pack::decode(buf)?,
                    all: Pack::decode(buf)?,
                    prefix: slice_decode(buf)?,
                    tail: Pack::decode(buf)?,
                },
                5 => Self::SliceSuffix {
                    all: Pack::decode(buf)?,
                    head: Pack::decode(buf)?,
                    suffix: slice_decode(buf)?,
                },
                6 => Self::Tuple { all: Pack::decode(buf)?, binds: slice_decode(buf)? },
                7 => Self::Variant {
                    all: Pack::decode(buf)?,
                    tag: Pack::decode(buf)?,
                    binds: slice_decode(buf)?,
                },
                8 => Self::Abstract {
                    all: Pack::decode(buf)?,
                    name: Pack::decode(buf)?,
                    at: Pack::decode(buf)?,
                    bind: Arc::new(Self::decode(buf)?),
                },
                9 => {
                    let exhaustive = Pack::decode(buf)?;
                    let all = Pack::decode(buf)?;
                    let n = decode_count(buf, 1)?;
                    let mut binds = Vec::with_capacity(n.min(PREALLOC_CAP));
                    for _ in 0..n {
                        binds.push((
                            Pack::decode(buf)?,
                            Self::decode(buf)?,
                            Pack::decode(buf)?,
                        ));
                    }
                    Self::Struct { exhaustive, all, binds: Arc::from_iter(binds) }
                }
                10 => {
                    let alts = slice_decode(buf)?;
                    if alts.is_empty() {
                        return Err(PackError::InvalidFormat);
                    }
                    Self::Or(alts)
                }
                _ => return Err(PackError::UnknownTag),
            })
        };
        with_decode_depth(|| {
            if depth & 31 == 0 { ensure_sufficient(decode_body) } else { decode_body() }
        })
    }
}

impl StructurePattern {
    /// A literal the compiler built.
    pub fn literal(v: Value) -> Self {
        Self::Literal { all: None, value: v, form: WrittenForm::default() }
    }

    /// Each sub-pattern, in written order.
    pub fn for_each_sub<'a>(&'a self, f: &mut impl FnMut(&'a Self)) {
        match self {
            Self::Ignore | Self::Literal { .. } | Self::Bind(_) => (),
            Self::Abstract { bind, .. } => f(bind),
            Self::Struct { binds, .. } => binds.iter().for_each(|(_, p, _)| f(p)),
            Self::Slice { binds: ps, .. }
            | Self::Tuple { binds: ps, .. }
            | Self::Variant { binds: ps, .. }
            | Self::SlicePrefix { prefix: ps, .. }
            | Self::SliceSuffix { suffix: ps, .. }
            | Self::Or(ps) => ps.iter().for_each(|p| f(p)),
        }
    }

    /// Whether a struct pattern that leaves fields out (`{x, ..}`) is
    /// here or in a sub-pattern outside an abstract payload (which
    /// completes against its declared representation).
    pub fn has_partial_struct(&self) -> bool {
        crate::stack::ensure_sufficient(|| match self {
            Self::Abstract { .. } => false,
            Self::Struct { exhaustive: false, .. } => true,
            _ => {
                let mut partial = false;
                self.for_each_sub(&mut |p| partial |= p.has_partial_struct());
                partial
            }
        })
    }

    /// Whether a slice or list pattern is here or in a sub-pattern.
    fn has_slice(&self) -> bool {
        crate::stack::ensure_sufficient(|| {
            let mut slice = matches!(
                self,
                Self::Slice { .. } | Self::SlicePrefix { .. } | Self::SliceSuffix { .. }
            );
            self.for_each_sub(&mut |p| slice |= p.has_slice());
            slice
        })
    }

    /// `t` with each application of an open constructor (`'c<T>`) a slice
    /// of this pattern stands over read as the slice's collection,
    /// `Array<T>` or `List<T>`: the values its runtime test passes. `None`
    /// where `t` holds none.
    pub fn collection_view(&self, env: &Env, t: &Type) -> Option<Type> {
        match self.has_slice() {
            true => self.collection_view_inner(env, t),
            false => None,
        }
    }

    fn collection_view_inner(&self, env: &Env, t: &Type) -> Option<Type> {
        /// Each part's view, where any part has one.
        fn parts<'a>(
            env: &Env,
            parts: impl Iterator<Item = (Option<&'a StructurePattern>, &'a Type)>,
        ) -> Option<SmallVec<[Type; 8]>> {
            let views: SmallVec<[(Option<Type>, &Type); 8]> = parts
                .map(|(p, t)| (p.and_then(|p| p.collection_view_inner(env, t)), t))
                .collect();
            views.iter().any(|(v, _)| v.is_some()).then(|| {
                views.into_iter().map(|(v, t)| v.unwrap_or_else(|| t.clone())).collect()
            })
        }
        fn each<'a>(
            env: &Env,
            ps: &'a [StructurePattern],
            ts: &'a [Type],
        ) -> Option<GcSlice<Type>> {
            if ps.len() != ts.len() {
                return None;
            }
            parts(env, ps.iter().map(Some).zip(ts.iter())).map(GcSlice::from_iter)
        }
        fn seq<'a>(
            env: &Env,
            ps: impl Iterator<Item = &'a StructurePattern>,
            t: &Type,
        ) -> Option<Type> {
            let mut view: Option<Type> = None;
            for p in ps {
                if let Some(v) = p.collection_view_inner(env, view.as_ref().unwrap_or(t))
                {
                    view = Some(v)
                }
            }
            view
        }
        fn elems(
            env: &Env,
            ps: &[StructurePattern],
            list: bool,
            t: &Type,
        ) -> Option<Type> {
            let (et, open) = match (list, t) {
                (false, Type::Array(et)) | (true, Type::List(et)) => (et, false),
                (_, Type::App(_, et)) => (et, true),
                _ => return None,
            };
            let view = seq(env, ps.iter(), et);
            if !open && view.is_none() {
                return None;
            }
            let et = view.map(Gc::new).unwrap_or_else(|| et.clone());
            Some(if list { Type::List(et) } else { Type::Array(et) })
        }
        fn push_unique(out: &mut SmallVec<[Type; 8]>, t: Type) {
            if let Type::Set(ms) = &t {
                for m in ms.iter() {
                    push_unique(out, m.clone());
                }
            } else if !out.iter().any(|seen| strictly_identical(seen, &t)) {
                out.push(t);
            }
        }
        fn union_views(ts: impl IntoIterator<Item = Type>) -> Option<Type> {
            let mut out: SmallVec<[Type; 8]> = SmallVec::new();
            for t in ts {
                push_unique(&mut out, t);
            }
            match out.len() {
                0 => None,
                1 => out.pop(),
                _ => Some(Type::Set(GcSlice::from_iter(out))),
            }
        }
        use StructurePattern as P;
        crate::stack::ensure_sufficient(|| match (self, t) {
            (P::Ignore | P::Bind(_) | P::Literal { .. } | P::Abstract { .. }, _) => None,
            (_, Type::TVar(tv)) => self.collection_view_inner(env, &tv.binding()?),
            (_, Type::Ref(_)) => {
                self.collection_view_inner(env, &t.lookup_ref(env).ok()?)
            }
            (_, Type::Set(ts)) => {
                parts(env, ts.iter().map(|m| (Some(self), m))).and_then(union_views)
            }
            (P::Or(alts), _) => {
                union_views(alts.iter().filter_map(|p| p.collection_view_inner(env, t)))
            }
            (_, Type::App(c, a)) if let Some(f) = Type::app_filled(c, a) => {
                Some(self.collection_view_inner(env, &f).unwrap_or(f))
            }
            (P::Tuple { binds, .. }, Type::Tuple(ts)) => {
                each(env, binds, ts).map(Type::Tuple)
            }
            (P::Variant { tag, binds, .. }, Type::Variant(vt, ts, at)) if vt == tag => {
                each(env, binds, ts).map(|ts| Type::Variant(vt.clone(), ts, *at))
            }
            (P::Struct { binds, .. }, Type::Struct(fs)) => {
                let pat =
                    |n: &ArcStr| binds.iter().find(|(b, _, _)| b == n).map(|(_, p, _)| p);
                parts(env, fs.iter().map(|(n, ft, _)| (pat(n), ft))).map(|ts| {
                    Type::Struct(
                        fs.iter()
                            .zip(ts)
                            .map(|((n, _, at), t)| (n.clone(), t, *at))
                            .collect(),
                    )
                })
            }
            (P::Slice { list, binds, .. }, _)
            | (P::SlicePrefix { list, prefix: binds, .. }, _) => {
                elems(env, binds, *list, t)
            }
            (P::SliceSuffix { suffix, .. }, _) => elems(env, suffix, false, t),
            (P::Tuple { .. } | P::Variant { .. } | P::Struct { .. }, _) => None,
        })
    }

    pub fn single_bind(&self) -> Option<&ArcStr> {
        match self {
            Self::Bind(s) => Some(s),
            Self::Ignore
            | Self::Literal { .. }
            | Self::Slice { .. }
            | Self::SlicePrefix { .. }
            | Self::SliceSuffix { .. }
            | Self::Tuple { .. }
            | Self::Struct { .. }
            | Self::Variant { .. }
            | Self::Abstract { .. }
            | Self::Or(_) => None,
        }
    }

    pub fn with_names<'a>(&'a self, f: &mut impl FnMut(&'a ArcStr)) {
        self.with_bound_names(&mut |n| f(&n.name))
    }

    /// Each name the pattern binds, with where it was written.
    pub fn with_bound_names<'a>(&'a self, f: &mut impl FnMut(&'a Name)) {
        crate::stack::ensure_sufficient(|| self.with_names_inner(f))
    }

    /// The `name@` capture of this pattern.
    pub(crate) fn all(&self) -> Option<&Name> {
        match self {
            Self::Literal { all, .. }
            | Self::Slice { all, .. }
            | Self::SlicePrefix { all, .. }
            | Self::SliceSuffix { all, .. }
            | Self::Tuple { all, .. }
            | Self::Variant { all, .. }
            | Self::Abstract { all, .. }
            | Self::Struct { all, .. } => all.as_ref(),
            Self::Ignore | Self::Bind(_) | Self::Or(_) => None,
        }
    }

    fn with_names_inner<'a>(&'a self, f: &mut impl FnMut(&'a Name)) {
        if let Some(n) = self.all() {
            f(n)
        }
        let (rest, subs): (Option<&Name>, &[Self]) = match self {
            Self::Bind(n) => return f(n),
            Self::Ignore | Self::Literal { .. } => return,
            Self::Abstract { bind, .. } => return bind.with_bound_names(f),
            Self::Or(alts) => return alts[0].with_bound_names(f),
            Self::Struct { binds, .. } => {
                return binds.iter().for_each(|(_, t, _)| t.with_bound_names(f));
            }
            Self::Slice { binds, .. }
            | Self::Tuple { binds, .. }
            | Self::Variant { binds, .. } => (None, binds),
            Self::SlicePrefix { prefix, tail, .. } => (tail.as_ref(), prefix),
            Self::SliceSuffix { head, suffix, .. } => (head.as_ref(), suffix),
        };
        if let Some(n) = rest {
            f(n)
        }
        subs.iter().for_each(|t| t.with_bound_names(f))
    }

    pub fn binds_uniq(&self) -> bool {
        let mut names: SmallVec<[&ArcStr; 16]> = smallvec![];
        self.with_names(&mut |s| names.push(s));
        names.sort();
        let len = names.len();
        names.dedup();
        names.len() == len
    }

    pub fn infer_type_predicate(&self, env: &Env, scope: &ModPath) -> Result<Type> {
        crate::stack::ensure_sufficient(|| self.infer_type_predicate_inner(env, scope))
    }

    fn infer_type_predicate_inner(&self, env: &Env, scope: &ModPath) -> Result<Type> {
        match self {
            // `_` must match everything for exhaustiveness and dispatch;
            // select unifies through `Type::any_as_tvar` to narrow past it.
            Self::Ignore => Ok(Type::Any),
            Self::Bind(_) => Ok(Type::empty_tvar()),
            Self::Literal { value, .. } => Type::of_literal(value),
            Self::Tuple { all: _, binds } => {
                let a = binds
                    .iter()
                    .map(|p| p.infer_type_predicate(env, scope))
                    .collect::<Result<SmallVec<[_; 8]>>>()?;
                Ok(Type::Tuple(GcSlice::from_iter(a)))
            }
            Self::Variant { all: _, tag, binds } => {
                let a = binds
                    .iter()
                    .map(|p| p.infer_type_predicate(env, scope))
                    .collect::<Result<SmallVec<[_; 8]>>>()?;
                Ok(Type::Variant(tag.clone(), GcSlice::from_iter(a), WrittenAt::NOWHERE))
            }
            Self::Abstract { name, .. } => {
                let td = env
                    .lookup_typedef(scope, name)?
                    .ok_or_else(|| anyhow!("unknown type {name}"))?;
                let Type::Abstract { id, params } = td.typ() else {
                    bail!("{name} is not an abstract type, so it has no constructor")
                };
                let params =
                    GcSlice::from_iter(params.iter().map(|_| Type::empty_tvar()));
                Ok(Type::Abstract { id: *id, params })
            }
            Self::Slice { list, all: _, binds } => {
                Self::infer_slice(env, scope, *list, false, binds)
            }
            Self::SlicePrefix { list, all: _, prefix, tail: _ } => {
                Self::infer_slice(env, scope, *list, true, prefix)
            }
            Self::SliceSuffix { all: _, head: _, suffix } => {
                Self::infer_slice(env, scope, false, true, suffix)
            }
            Self::Struct { all: _, exhaustive: _, binds } => {
                let mut typs = binds
                    .iter()
                    .map(|(n, p, _)| {
                        let t = p.infer_type_predicate(env, scope)?;
                        Ok((n.clone(), t, WrittenAt::NOWHERE))
                    })
                    .collect::<Result<SmallVec<[(ArcStr, Type, WrittenAt); 8]>>>()?;
                typs.sort_by(|a, b| a.0.cmp(&b.0));
                Ok(Type::Struct(GcSlice::from_iter(typs.into_iter())))
            }
            Self::Or(alts) => {
                // The uncollapsed Set keeps one member per alternative so
                // `complete_type_predicate` can zip them.
                let a = alts
                    .iter()
                    .map(|p| p.infer_type_predicate(env, scope))
                    .collect::<Result<SmallVec<[_; 8]>>>()?;
                Ok(Type::Set(GcSlice::from_iter(a)))
            }
        }
    }

    /// The inferred type of a slice pattern: its element type is a Set
    /// with one member per element pattern, in order, and with `rest` a
    /// cell last for the elements the rest stands over, so each element
    /// narrows against the scrutinee's element type on its own and the
    /// rest takes it whole.
    fn infer_slice(
        env: &Env,
        scope: &ModPath,
        list: bool,
        rest: bool,
        elems: &[Self],
    ) -> Result<Type> {
        if elems.is_empty() {
            return Ok(slice_type(list, Type::empty_tvar()));
        }
        let mut ts: SmallVec<[Type; 8]> = SmallVec::new();
        for p in elems {
            ts.push(p.infer_type_predicate(env, scope)?);
        }
        if rest {
            ts.push(Type::empty_tvar())
        }
        Ok(slice_type(list, Type::Set(GcSlice::from_iter(ts))))
    }

    /// Complete a partial struct pattern's inferred type (`{x, ..}` infers
    /// `{x: 'a}`) against the scrutinee: the member the pattern can match,
    /// with the named fields replaced by the pattern's. Recurses through
    /// composites. `None` if unchanged; an error when the pattern can
    /// match more than one member, members told apart only by cells not
    /// decided yet included: each is one type, equal only to itself.
    pub fn complete_type_predicate(
        &self,
        env: &Env,
        ptype: &Type,
        scrutinee: &Type,
    ) -> Result<Option<Type>> {
        let mut over_any = None;
        let t = self.complete(env, ptype, scrutinee, &mut over_any)?;
        match over_any {
            Some(e) => Err(e),
            None => Ok(t),
        }
    }

    /// [`Self::complete_type_predicate`], the refusal of a partial struct
    /// pattern over a part that may be `Any` ([`Self::no_struct_type`])
    /// left in `over_any`: it stands only where the pattern could match
    /// the member that holds the part ([`Self::unique_completion`]).
    fn complete(
        &self,
        env: &Env,
        ptype: &Type,
        scrutinee: &Type,
        over_any: &mut OverAny,
    ) -> Result<Option<Type>> {
        crate::stack::ensure_sufficient(|| {
            self.complete_type_predicate_inner(env, ptype, scrutinee, over_any)
        })
    }

    /// `pt` completed against the scrutinee position `st`, and whether
    /// that changed it.
    fn complete_at(
        &self,
        env: &Env,
        pt: &Type,
        st: &Type,
        over_any: &mut OverAny,
    ) -> Result<(bool, Type)> {
        Ok(match self.complete(env, pt, st, over_any)? {
            Some(t) => (true, t),
            None => (false, pt.clone()),
        })
    }

    /// Complete element patterns position by position.
    fn complete_elems(
        env: &Env,
        elems: &[Self],
        pts: &[Type],
        sts: &[Type],
        over_any: &mut OverAny,
    ) -> Result<Option<GcSlice<Type>>> {
        let mut changed = false;
        let mut out: SmallVec<[Type; 8]> = SmallVec::new();
        for ((p, pt), st) in elems.iter().zip(pts).zip(sts) {
            let (c, t) = p.complete_at(env, pt, st, over_any)?;
            changed |= c;
            out.push(t)
        }
        Ok(changed.then(|| GcSlice::from_iter(out)))
    }

    /// The refusal of this pattern, which holds a partial struct pattern,
    /// over `scrutinee`, which may be `Any`: the fields it leaves out are
    /// of no type, so its test would be the exact struct of those it names.
    pub fn no_struct_type(&self, scrutinee: &Type) -> anyhow::Error {
        format_with_flags(PrintFlag::DerefTVars, || {
            anyhow!(
                "the partial struct pattern {self} over {scrutinee} has no struct type \
                 to complete it: test the struct's type first (`{{a: i64, b: string}} \
                 as {{a, ..}}`)"
            )
        })
    }

    /// The completion of the one scrutinee member `complete` answers
    /// for and the pattern, of the inferred type `ptype`, could match. A
    /// member that holds a part `over_any` refuses is refused only where
    /// the pattern could match it.
    fn unique_completion(
        &self,
        env: &Env,
        ptype: &Type,
        scrutinee: &Type,
        over_any: &mut OverAny,
        mut complete: impl FnMut(&Type, &mut OverAny) -> Result<Option<Type>>,
    ) -> Result<Option<Type>> {
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        // an open scrutinee completes against its bound, whose values it holds
        match scrutinee.open_bound(env) {
            Some(bound) => bound.union_members(env, &mut members)?,
            None => scrutinee.union_members(env, &mut members)?,
        }
        if members.iter().any(|m| matches!(m, Type::Any)) && self.has_partial_struct() {
            over_any.get_or_insert_with(|| self.no_struct_type(scrutinee));
            return Ok(None);
        }
        let mut found: Option<(Type, &Type)> = None;
        for m in members.iter() {
            let mut refused = None;
            let t = match complete(m, &mut refused)? {
                Some(t) => t,
                None if refused.is_some() => ptype.clone(),
                None => continue,
            };
            if !t.could_match(env, m)? {
                continue;
            }
            if let Some(e) = refused {
                over_any.get_or_insert(e);
                continue;
            }
            match &found {
                None => found = Some((t, m)),
                Some((f, _)) if strictly_identical(f, &t) => (),
                Some((f, first)) => {
                    let apart = match *f == t {
                        true => Apart::Undecided,
                        false => Apart::Decided,
                    };
                    let members = [(*first).clone(), m.clone()];
                    return Err(ManyMembers {
                        pattern: self.clone(),
                        members,
                        apart,
                        _abstracts: current_abstracts(),
                    }
                    .into());
                }
            }
        }
        Ok(found.map(|(t, _)| t))
    }

    fn complete_type_predicate_inner(
        &self,
        env: &Env,
        ptype: &Type,
        scrutinee: &Type,
        over_any: &mut OverAny,
    ) -> Result<Option<Type>> {
        match self {
            Self::Struct { all: _, exhaustive, binds } => {
                let Type::Struct(pfields) = ptype else { return Ok(None) };
                self.unique_completion(env, ptype, scrutinee, over_any, |m, over_any| {
                    let Type::Struct(sf) = m else { return Ok(None) };
                    let named = |n: &ArcStr| binds.iter().find(|(bn, _, _)| bn == n);
                    let fits = if *exhaustive {
                        sf.len() == binds.len()
                            && sf.iter().all(|(n, _, _)| named(n).is_some())
                    } else {
                        binds.iter().all(|(n, _, _)| sf.iter().any(|(sn, _, _)| sn == n))
                    };
                    if !fits {
                        return Ok(None);
                    }
                    let mut changed = !*exhaustive;
                    let mut fields: SmallVec<[(ArcStr, Type, WrittenAt); 8]> =
                        SmallVec::new();
                    for (sn, st, at) in sf.iter() {
                        let t = match named(sn) {
                            None => st.clone(),
                            Some((_, p, _)) => {
                                let pt = pfields
                                    .iter()
                                    .find(|(pn, _, _)| pn == sn)
                                    .map(|(_, pt, _)| pt)
                                    .expect("inferred field missing");
                                let (c, t) = p.complete_at(env, pt, st, over_any)?;
                                changed |= c;
                                t
                            }
                        };
                        fields.push((sn.clone(), t, *at))
                    }
                    Ok(changed.then(|| Type::Struct(GcSlice::from_iter(fields))))
                })
            }
            Self::Tuple { all: _, binds } => {
                let Type::Tuple(pts) = ptype else { return Ok(None) };
                self.unique_completion(env, ptype, scrutinee, over_any, |m, over_any| {
                    match m {
                        Type::Tuple(sts) if sts.len() == binds.len() => {
                            let ts =
                                Self::complete_elems(env, binds, pts, sts, over_any)?;
                            Ok(ts.map(Type::Tuple))
                        }
                        _ => Ok(None),
                    }
                })
            }
            Self::Variant { all: _, tag, binds } => {
                let Type::Variant(_, pts, at) = ptype else { return Ok(None) };
                self.unique_completion(env, ptype, scrutinee, over_any, |m, over_any| {
                    match m {
                        Type::Variant(t, sts, _)
                            if t == tag && sts.len() == binds.len() =>
                        {
                            let ts =
                                Self::complete_elems(env, binds, pts, sts, over_any)?;
                            Ok(ts.map(|ts| Type::Variant(tag.clone(), ts, *at)))
                        }
                        _ => Ok(None),
                    }
                })
            }
            Self::Slice { list, all: _, binds }
            | Self::SlicePrefix { list, all: _, prefix: binds, tail: _ } => {
                self.complete_slice(env, ptype, scrutinee, *list, binds, over_any)
            }
            Self::SliceSuffix { all: _, head: _, suffix } => {
                self.complete_slice(env, ptype, scrutinee, false, suffix, over_any)
            }
            Self::Or(alts) => {
                let Type::Set(pts) = ptype else { return Ok(None) };
                if pts.len() != alts.len() {
                    return Ok(None);
                }
                let mut changed = false;
                let mut out: SmallVec<[Type; 8]> = SmallVec::new();
                for (p, pt) in alts.iter().zip(pts.iter()) {
                    let (c, t) = p.complete_at(env, pt, scrutinee, over_any)?;
                    changed |= c;
                    out.push(t)
                }
                Ok(changed.then(|| Type::Set(GcSlice::from_iter(out))))
            }
            Self::Abstract { .. }
            | Self::Ignore
            | Self::Bind(_)
            | Self::Literal { .. } => Ok(None),
        }
    }

    /// A slice pattern's completion, member by member of its element
    /// Set.
    fn complete_slice(
        &self,
        env: &Env,
        ptype: &Type,
        scrutinee: &Type,
        list: bool,
        elems: &[Self],
        over_any: &mut OverAny,
    ) -> Result<Option<Type>> {
        fn slice_elem(env: &Env, list: bool, t: &Type) -> Option<Gc<Type>> {
            crate::stack::ensure_sufficient(|| match (list, t) {
                (true, Type::List(t)) | (false, Type::Array(t)) => Some(t.clone()),
                (false, Type::Primitive(p)) if p.contains(Typ::Array) => {
                    Some(Gc::new(Type::Any))
                }
                (_, Type::App(c, a)) => match Type::app_filled(c, a) {
                    Some(f) => slice_elem(env, list, &f),
                    None => Some(a.clone()),
                },
                (_, Type::Ref(_)) => slice_elem(env, list, &t.lookup_ref(env).ok()?),
                (_, Type::TVar(tv)) => slice_elem(env, list, &tv.binding()?),
                _ => None,
            })
        }
        let pts = match slice_elem(env, list, ptype).as_deref() {
            Some(Type::Set(pts)) if pts.len() >= elems.len() => pts.clone(),
            _ => return Ok(None),
        };
        self.unique_completion(env, ptype, scrutinee, over_any, |m, over_any| {
            let Some(st) = slice_elem(env, list, m) else { return Ok(None) };
            let mut changed = false;
            let mut ts: SmallVec<[Type; 8]> = SmallVec::new();
            for (i, pt) in pts.iter().enumerate() {
                match elems.get(i) {
                    None => ts.push(pt.clone()),
                    Some(p) => {
                        let (c, t) = p.complete_at(env, pt, &st, over_any)?;
                        changed |= c;
                        ts.push(t)
                    }
                }
            }
            Ok(changed.then(|| slice_type(list, Type::Set(GcSlice::from_iter(ts)))))
        })
    }
}

/// The refusal of a partial struct pattern over a part of a scrutinee
/// member that may be `Any`, held while the pattern's completion against
/// that member goes on.
type OverAny = Option<anyhow::Error>;

/// What tells the two members a partial struct pattern matches apart.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Apart {
    /// Only cells not decided where the pattern is completed.
    Undecided,
    /// Types decided there.
    Decided,
}

/// A partial struct pattern that two members of the scrutinee could take.
/// The site that completes it tells the refusal in its own words, naming
/// the cells.
#[derive(Debug)]
pub struct ManyMembers {
    pub pattern: StructurePattern,
    pub members: [Type; 2],
    pub apart: Apart,
    /// Keeps ephemeral block-scoped abstract names alive until the message formats.
    pub _abstracts: Option<EphemeralKeep>,
}

impl fmt::Display for ManyMembers {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { pattern, members: [a, b], apart, _abstracts: _ } = self;
        format_with_flags(PrintFlag::DerefTVars, || match apart {
            Apart::Undecided => write!(
                f,
                "the pattern {pattern} matches two members, {a} and {b}, told apart by \
                 types not decided where it takes them apart; annotate those types, or \
                 name every field"
            ),
            Apart::Decided => write!(
                f,
                "the pattern {pattern} matches more than one member, {a} and {b}; \
                 test the member you mean, or name every field"
            ),
        })
    }
}

impl std::error::Error for ManyMembers {}

/// The abstract type each abstract pattern of a pattern names, as the
/// pattern's compile resolved it.
pub type AbstractOf<'a> = dyn Fn(&StructurePattern) -> Option<AbstractId> + 'a;

impl StructurePattern {
    /// [`AbstractOf`] by a lookup of each name at `scope`, which agrees
    /// with a compile at `scope` only while the env is the compile's.
    pub fn abstracts_at<'a>(
        env: &'a Env,
        scope: &'a ModPath,
    ) -> impl Fn(&StructurePattern) -> Option<AbstractId> + 'a {
        move |p| {
            let Self::Abstract { name, .. } = p else { return None };
            match env.lookup_typedef(scope, name).ok().flatten()?.typ() {
                Type::Abstract { id, .. } => Some(*id),
                _ => None,
            }
        }
    }

    /// The first type variable a definition holds rigid whose value this
    /// pattern, over a value of `typ`, tests or binds inside. Nothing
    /// types the parts of such a value, so only a name or `_` stands over
    /// it. At a union holding the variable beside other members, a part
    /// meets it where it may hold one of its values ([`Self::may_hold`]),
    /// inside a member the whole pattern may hold.
    pub fn meets_rigid(
        &self,
        env: &Env,
        ids: &AbstractOf,
        typ: &Type,
    ) -> Result<Option<TVar>> {
        Ok(self.meets(env, ids, typ, None, Met::Rigid)?.map(|(tv, _)| tv))
    }

    /// The first open cell `undecided` admits, never one held rigid, whose
    /// value this pattern, over a value of `typ`, tests or binds inside,
    /// met as [`Self::meets_rigid`] meets a rigid one.
    pub fn meets_undecided(
        &self,
        env: &Env,
        ids: &AbstractOf,
        typ: &Type,
        undecided: &dyn Fn(&TVar) -> bool,
    ) -> Result<Option<TVar>> {
        let met = Met::Undecided(undecided);
        Ok(self.meets(env, ids, typ, None, met)?.map(|(tv, _)| tv))
    }

    /// The first cell `decided` admits, read as still open though bound,
    /// whose value this pattern, over a value of `typ`, tests or binds
    /// inside, met as [`Self::meets_undecided`] meets an open one.
    pub fn meets_decided(
        &self,
        env: &Env,
        ids: &AbstractOf,
        typ: &Type,
        decided: &Decided,
    ) -> Result<Option<TVar>> {
        let met = Met::Decided(decided);
        Ok(self.meets(env, ids, typ, None, met)?.map(|(tv, _)| tv))
    }

    /// [`Self::meets_rigid`] under `written`, the written test over a value
    /// of `typ`: the first variable met where the test's part over it,
    /// returned with it, holds `_` (through the types it names too) or an
    /// open cell, so types nothing inside it.
    pub fn meets_rigid_written(
        &self,
        env: &Env,
        ids: &AbstractOf,
        typ: &Type,
        written: &Type,
    ) -> Result<Option<(TVar, Type)>> {
        Ok(self
            .meets(env, ids, typ, Some(written), Met::Rigid)?
            .and_then(|(tv, w)| w.map(|w| (tv, w))))
    }

    fn meets(
        &self,
        env: &Env,
        ids: &AbstractOf,
        typ: &Type,
        written: Option<&Type>,
        met: Met,
    ) -> Result<Option<(TVar, Option<Type>)>> {
        let mut may_hold = PatMemo::new();
        let mut none = PatMemo::new();
        self.meets_in(env, ids, typ, written, met, &mut may_hold, &mut none)
    }

    fn meets_in(
        &self,
        env: &Env,
        ids: &AbstractOf,
        typ: &Type,
        written: Option<&Type>,
        met: Met,
        may_hold: &mut PatMemo<bool>,
        none: &mut PatMemo<()>,
    ) -> Result<Option<(TVar, Option<Type>)>> {
        crate::stack::ensure_sufficient(|| match self {
            Self::Ignore | Self::Bind(_) => Ok(None),
            Self::Or(alts) if !matches!(met, Met::Decided(_)) => {
                let pat_ptr = self as *const Self as usize;
                let open = matches!(met, Met::Decided(_)) || typ.has_unbound();
                if written.is_none() && none.get(env, pat_ptr, typ, open).is_some() {
                    return Ok(None);
                }
                for a in alts.iter() {
                    if let Some(r) =
                        a.meets_in(env, ids, typ, written, met, may_hold, none)?
                    {
                        return Ok(Some(r));
                    }
                }
                if written.is_none() {
                    none.insert(env, pat_ptr, typ.clone(), (), open);
                }
                Ok(None)
            }
            _ => {
                let pat_ptr = self as *const Self as usize;
                let open = matches!(met, Met::Decided(_)) || typ.has_unbound();
                if written.is_none() && none.get(env, pat_ptr, typ, open).is_some() {
                    return Ok(None);
                }
                let mut members: SmallVec<[Type; 8]> = SmallVec::new();
                let mut rigid: SmallVec<[TVar; 2]> = SmallVec::new();
                let (stop, held) = met.decided();
                typ.union_members_stopping(env, &mut members, &stop, &held, &mut |tv| {
                    match met {
                        Met::Decided(_) => {
                            if stop(tv) {
                                rigid.push(tv.clone())
                            }
                        }
                        _ => {
                            if let Some(c) = tv.open_cell().filter(|c| met.counts(c)) {
                                rigid.push(c)
                            }
                        }
                    }
                })?;
                for tv in rigid {
                    // beside a member of its shape a destructure chooses
                    // among members, so tests what it decided
                    if let Met::Decided(_) = met
                        && self.destructures(env, ids, &Type::TVar(tv.clone()))?
                        && !members.iter().any(|m| self.parts_over(env, ids, m).is_some())
                    {
                        continue;
                    }
                    if members.is_empty() || self.may_hold_value_of(env, ids, &tv)? {
                        match written {
                            None => return Ok(Some((tv, None))),
                            Some(w) if w.has_free() || w.holds_bottom(env) => {
                                return Ok(Some((tv, Some(w.clone()))));
                            }
                            Some(_) => (),
                        }
                    }
                }
                if let Self::Or(alts) = self {
                    for a in alts.iter() {
                        if let Some(r) =
                            a.meets_in(env, ids, typ, written, met, may_hold, none)?
                        {
                            return Ok(Some(r));
                        }
                    }
                    if written.is_none() {
                        none.insert(env, pat_ptr, typ.clone(), (), open);
                    }
                    return Ok(None);
                }
                for m in members.iter() {
                    if !self.may_hold_met_in(env, ids, m, met, may_hold)? {
                        continue;
                    }
                    let Some(parts) = self.parts_over(env, ids, m) else { continue };
                    let ws = match written {
                        None => None,
                        Some(w) => match self.written_parts(env, ids, w, parts.len())? {
                            Some(ws) => Some(ws),
                            None => continue,
                        },
                    };
                    for (i, (p, t)) in parts.iter().enumerate() {
                        let w = ws.as_ref().map(|ws| &ws[i]);
                        if let Some(r) =
                            p.meets_in(env, ids, t, w, met, may_hold, none)?
                        {
                            return Ok(Some(r));
                        }
                    }
                }
                if written.is_none() {
                    none.insert(env, pat_ptr, typ.clone(), (), open);
                }
                Ok(None)
            }
        })
    }

    /// Whether this pattern only takes a value apart: a tuple, a struct
    /// naming every field, a slice or list with a rest, an abstract
    /// payload, holding only names, `_` and such patterns. It chooses no
    /// value, tag or length.
    pub fn only_destructures(&self) -> bool {
        crate::stack::ensure_sufficient(|| match self {
            Self::Ignore | Self::Bind(_) => true,
            Self::Literal { .. }
            | Self::Variant { .. }
            | Self::Or(_)
            | Self::Slice { .. }
            | Self::Struct { exhaustive: false, .. } => false,
            Self::SlicePrefix { .. }
            | Self::SliceSuffix { .. }
            | Self::Tuple { .. }
            | Self::Struct { .. }
            | Self::Abstract { .. } => {
                let mut only = true;
                self.for_each_sub(&mut |p| only &= p.only_destructures());
                only
            }
        })
    }

    /// Whether this pattern [only destructures](Self::only_destructures)
    /// and takes apart every value of `typ`, each of its parts of the shape
    /// of every member there but open cells: it decides the shape of an
    /// open part as an annotation would, and tests nothing a later arm
    /// could be told apart by.
    fn destructures(&self, env: &Env, ids: &AbstractOf, typ: &Type) -> Result<bool> {
        fn fits(
            p: &StructurePattern,
            env: &Env,
            ids: &AbstractOf,
            typ: &Type,
            memo: &mut PatMemo<bool>,
        ) -> Result<bool> {
            if matches!(p, StructurePattern::Ignore | StructurePattern::Bind(_)) {
                return Ok(true);
            }
            let pat_ptr = p as *const StructurePattern as usize;
            let open_key = typ.has_unbound();
            if let Some(&hit) = memo.get(env, pat_ptr, typ, open_key) {
                return Ok(hit);
            }
            let res = crate::stack::ensure_sufficient(|| -> Result<bool> {
                let mut members: SmallVec<[Type; 8]> = SmallVec::new();
                // an open cell there, the arm's own, takes the shape it
                // destructures
                let open = typ.union_members_open(env, &mut members)?;
                if members.is_empty() {
                    return Ok(open);
                }
                for m in members.iter() {
                    let Some(parts) = p.parts_over(env, ids, m) else { return Ok(false) };
                    for (q, t) in parts {
                        if !fits(q, env, ids, &t, memo)? {
                            return Ok(false);
                        }
                    }
                }
                Ok(true)
            })?;
            memo.insert(env, pat_ptr, typ.clone(), res, open_key);
            Ok(res)
        }
        Ok(self.only_destructures() && fits(self, env, ids, typ, &mut PatMemo::new())?)
    }

    /// The part of `written`, a written test, each of this pattern's `n`
    /// sub-patterns stands over: the union of its parts over each member
    /// of this pattern's shape; `written` itself for each where it holds
    /// an open cell or no member; `None` where no member is of the shape.
    fn written_parts(
        &self,
        env: &Env,
        ids: &AbstractOf,
        written: &Type,
        n: usize,
    ) -> Result<Option<SmallVec<[Type; 8]>>> {
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        if written.union_members_open(env, &mut members)? || members.is_empty() {
            return Ok(Some((0..n).map(|_| written.clone()).collect()));
        }
        let mut parts: SmallVec<[SmallVec<[Type; 2]>; 8]> =
            (0..n).map(|_| SmallVec::new()).collect();
        let mut any = false;
        for m in members.iter() {
            let Some(ps) = self.parts_over(env, ids, m) else { continue };
            any = true;
            for (i, (_, t)) in ps.into_iter().enumerate() {
                parts[i].push(t)
            }
        }
        if !any {
            return Ok(None);
        }
        let parts = parts
            .into_iter()
            .map(|ts| match &ts[..] {
                [t] => Ok(t.clone()),
                ts => Type::union(env, &ts.iter().collect::<SmallVec<[&Type; 2]>>()),
            })
            .collect::<Result<_>>()?;
        Ok(Some(parts))
    }

    /// Whether a value of `typ` may pass this pattern: false only where no
    /// member of `typ` has the constructor, tag, arity or fields it tests,
    /// or the type of a literal it tests, here or below.
    pub fn may_hold(&self, env: &Env, ids: &AbstractOf, typ: &Type) -> Result<bool> {
        self.may_hold_met_in(env, ids, typ, Met::Rigid, &mut PatMemo::new())
    }

    /// [`Self::may_hold`], a cell `met` reads as decided taken as the open
    /// cell it was.
    fn may_hold_met_in(
        &self,
        env: &Env,
        ids: &AbstractOf,
        typ: &Type,
        met: Met,
        memo: &mut PatMemo<bool>,
    ) -> Result<bool> {
        let (stop, held) = met.decided();
        crate::stack::ensure_sufficient(|| match self {
            Self::Ignore | Self::Bind(_) => Ok(true),
            Self::Literal { .. } if matches!(typ, Type::TVar(tv) if stop(tv)) => Ok(true),
            Self::Literal { value, .. } => Type::of_literal(value)?.could_match(env, typ),
            Self::Or(alts) => {
                let pat_ptr = self as *const Self as usize;
                let open_key = matches!(met, Met::Decided(_)) || typ.has_unbound();
                if let Some(&hit) = memo.get(env, pat_ptr, typ, open_key) {
                    return Ok(hit);
                }
                let mut res = false;
                for a in alts.iter() {
                    if a.may_hold_met_in(env, ids, typ, met, memo)? {
                        res = true;
                        break;
                    }
                }
                memo.insert(env, pat_ptr, typ.clone(), res, open_key);
                Ok(res)
            }
            _ => {
                let pat_ptr = self as *const Self as usize;
                let open_key = matches!(met, Met::Decided(_)) || typ.has_unbound();
                if let Some(&hit) = memo.get(env, pat_ptr, typ, open_key) {
                    return Ok(hit);
                }
                let mut members: SmallVec<[Type; 8]> = SmallVec::new();
                let mut open = false;
                typ.union_members_stopping(env, &mut members, &stop, &held, &mut |_| {
                    open = true
                })?;
                let res = if open {
                    true
                } else {
                    let mut matched = false;
                    'members: for m in members.iter() {
                        if let Type::Any = m {
                            matched = true;
                            break;
                        }
                        let Some(parts) = self.parts_over(env, ids, m) else { continue };
                        for (p, t) in parts {
                            if !p.may_hold_met_in(env, ids, &t, met, memo)? {
                                continue 'members;
                            }
                        }
                        matched = true;
                        break;
                    }
                    matched
                };
                memo.insert(env, pat_ptr, typ.clone(), res, open_key);
                Ok(res)
            }
        })
    }

    /// Whether a value of `tv`, an open cell, may pass this pattern: a
    /// value of each of its typed bounds may, or it has none.
    fn may_hold_value_of(&self, env: &Env, ids: &AbstractOf, tv: &TVar) -> Result<bool> {
        for b in tv.typed_bounds(env).iter() {
            if !self.may_hold(env, ids, b)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Each sub-pattern with the part of `m`, a member of a type (a
    /// constructor at its head), it stands over; `None` where `m` is not
    /// of this pattern's shape. An abstract pattern holds the type `ids`
    /// gives it; a slice's elements stand over an open constructor's
    /// argument (`'c<'b>`).
    fn parts_over<'a>(
        &'a self,
        env: &Env,
        ids: &AbstractOf,
        m: &Type,
    ) -> Option<SmallVec<[(&'a Self, Type); 8]>> {
        type Parts<'a> = SmallVec<[(&'a StructurePattern, Type); 8]>;
        fn each<'a>(ps: &'a [StructurePattern], ts: &[Type]) -> Option<Parts<'a>> {
            (ps.len() == ts.len()).then(|| ps.iter().zip(ts.iter().cloned()).collect())
        }
        fn elems<'a>(
            ps: &'a [StructurePattern],
            list: bool,
            m: &Type,
        ) -> Option<Parts<'a>> {
            let et = match (list, m) {
                (false, Type::Array(et))
                | (true, Type::List(et))
                | (_, Type::App(_, et)) => (**et).clone(),
                (false, Type::Primitive(p)) if p.contains(Typ::Array) => Type::Any,
                _ => return None,
            };
            Some(ps.iter().map(|p| (p, et.clone())).collect())
        }
        match (self, m) {
            (Self::Tuple { binds, .. }, Type::Tuple(ts)) => each(binds, ts),
            (Self::Variant { tag, binds, .. }, Type::Variant(t, ts, _)) if t == tag => {
                each(binds, ts)
            }
            (Self::Struct { exhaustive, binds, .. }, Type::Struct(fs))
                if !*exhaustive || fs.len() == binds.len() =>
            {
                binds
                    .iter()
                    .map(|(n, p, _)| {
                        fs.iter().find(|(f, _, _)| f == n).map(|(_, t, _)| (p, t.clone()))
                    })
                    .collect()
            }
            (Self::Slice { list, binds, .. }, _)
            | (Self::SlicePrefix { list, prefix: binds, .. }, _) => {
                elems(binds, *list, m)
            }
            (Self::SliceSuffix { suffix, .. }, _) => elems(suffix, false, m),
            (Self::Abstract { bind, .. }, Type::Abstract { id, params })
                if ids(self) == Some(*id) =>
            {
                let rep = env.abstract_reps.get(id)?;
                Some(smallvec![(&**bind, rep.instantiate_with(params))])
            }
            _ => None,
        }
    }
}

/// Which open cells [`StructurePattern::meets`] meets.
#[derive(Clone, Copy)]
enum Met<'a> {
    Rigid,
    Undecided(&'a dyn Fn(&TVar) -> bool),
    /// Bound cells, each met as the open cell it was.
    Decided(&'a Decided<'a>),
}

impl<'a> Met<'a> {
    /// The cells read as the open cells they were, and the bindings read
    /// as they were.
    fn decided(
        self,
    ) -> (impl Fn(&TVar) -> bool + 'a, impl Fn(&TVar) -> Option<Type> + 'a) {
        let d = match self {
            Self::Decided(d) => Some(d),
            Self::Rigid | Self::Undecided(_) => None,
        };
        (
            move |tv: &TVar| d.is_some_and(|d| (d.cell)(tv)),
            move |tv: &TVar| d.and_then(|d| (d.held)(tv)),
        )
    }

    fn counts(self, c: &TVar) -> bool {
        match self {
            Self::Rigid => c.is_rigid(),
            Self::Undecided(f) => !c.is_rigid() && f(c),
            Self::Decided(_) => false,
        }
    }
}

/// The cells a select's arms decided, read as they stood before.
pub struct Decided<'a> {
    /// A cell that was open.
    pub cell: &'a dyn Fn(&TVar) -> bool,
    /// The binding a cell held before a decision beneath rewrote it.
    pub held: &'a dyn Fn(&TVar) -> Option<Type>,
}

fn slice_type(list: bool, elem: Type) -> Type {
    if list { Type::List(Gc::new(elem)) } else { Type::Array(Gc::new(elem)) }
}

/// Memo over `(pattern_ptr, Type)` for recursive pattern walks (`meets`,
/// `may_hold_met`, `destructures`). Closed types key by definition-aware
/// equality (`DefType`); open or `Met::Decided` types compare by
/// `strictly_identical` so distinct cells never collide.
struct PatMemo<V> {
    closed: LPooled<AHashMap<(usize, crate::typ::DefType), V>>,
    open: LPooled<AHashMap<usize, SmallVec<[(Type, V); 2]>>>,
}

impl<V> PatMemo<V> {
    fn new() -> Self {
        Self { closed: LPooled::take(), open: LPooled::take() }
    }

    fn get(&self, env: &Env, pat_ptr: usize, typ: &Type, open: bool) -> Option<&V> {
        if !open {
            self.closed.get(&(pat_ptr, crate::typ::DefType::resolve(typ, env)))
        } else {
            self.open
                .get(&pat_ptr)?
                .iter()
                .find_map(|(t, v)| strictly_identical(t, typ).then_some(v))
        }
    }

    fn insert(&mut self, env: &Env, pat_ptr: usize, typ: Type, val: V, open: bool) {
        if !open {
            self.closed.insert((pat_ptr, crate::typ::DefType::resolve(&typ, env)), val);
        } else {
            let bucket = self.open.entry(pat_ptr).or_default();
            if !bucket.iter().any(|(t, _)| strictly_identical(t, &typ)) {
                bucket.push((typ, val));
            }
        }
    }
}

/// Forwarding shim to [`Type::union_members`].
#[doc(hidden)]
pub fn union_members(env: &Env, t: &Type, out: &mut SmallVec<[Type; 8]>) -> Result<()> {
    t.union_members(env, out)
}

/// Forwarding shim to [`Type::union_members_open`].
#[doc(hidden)]
pub fn union_members_open(
    env: &Env,
    t: &Type,
    out: &mut SmallVec<[Type; 8]>,
) -> Result<bool> {
    t.union_members_open(env, out)
}

/// Forwarding shim to [`Type::union_members_with`].
#[doc(hidden)]
pub fn union_members_with(
    env: &Env,
    t: &Type,
    out: &mut SmallVec<[Type; 8]>,
    open: &mut dyn FnMut(&TVar),
) -> Result<()> {
    t.union_members_with(env, out, open)
}

/// A struct pattern's fields in the order they print (as written when
/// printing as written), each with its pattern, or `None` for a pun.
pub(super) fn printed_fields(
    binds: &[(ArcStr, StructurePattern, WrittenAt)],
) -> SmallVec<[(&ArcStr, Option<&StructurePattern>); 16]> {
    let mut fields: SmallVec<[_; 16]> = binds
        .iter()
        .map(|(name, pat, at)| {
            let pun = matches!(pat, StructurePattern::Bind(n) if n.name == *name)
                && !parser::is_reserved_binding(name);
            (at, (name, (!pun).then_some(pat)))
        })
        .collect();
    if print_as_written() {
        fields.sort_by_key(|(at, _)| at.order());
    }
    fields.into_iter().map(|(_, f)| f).collect()
}

impl fmt::Display for StructurePattern {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        crate::stack::ensure_sufficient(|| self.fmt_inner(f))
    }
}

impl StructurePattern {
    fn fmt_inner(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        macro_rules! with_sep {
            ($binds:expr) => {
                for (i, b) in $binds.iter().enumerate() {
                    write!(f, "{b}")?;
                    if i < $binds.len() - 1 {
                        write!(f, ", ")?
                    }
                }
            };
        }
        if let Some(all) = self.all() {
            write!(f, "{all}@ ")?
        }
        match self {
            StructurePattern::Ignore => write!(f, "_"),
            StructurePattern::Literal { value: v @ Value::String(s), form, .. }
                if print_as_written() =>
            {
                super::print::write_str_constant(f, v, s, form.str_form)
            }
            StructurePattern::Literal { value, form, .. }
                if print_as_written() && form.radix != IntRadix::Decimal =>
            {
                super::print::write_int_radix(f, value, form.radix)
            }
            StructurePattern::Literal { value, .. } => write!(f, "{}", Literal(value)),
            StructurePattern::Bind(n) => write!(f, "{n}"),
            StructurePattern::Slice { list, all: _, binds } => {
                write!(f, "{}", if *list { "[<" } else { "[" })?;
                with_sep!(binds);
                write!(f, "{}", if *list { ">]" } else { "]" })
            }
            StructurePattern::SlicePrefix { list, all: _, prefix, tail } => {
                write!(f, "{}", if *list { "[<" } else { "[" })?;
                for b in prefix.iter() {
                    write!(f, "{b}, ")?
                }
                let close = if *list { ">]" } else { "]" };
                match tail {
                    None => write!(f, "..{close}"),
                    Some(name) => write!(f, "{name}..{close}"),
                }
            }
            StructurePattern::SliceSuffix { all: _, head, suffix } => {
                write!(f, "[")?;
                match head {
                    None => write!(f, ".., ")?,
                    Some(name) => write!(f, "{name}.., ")?,
                }
                with_sep!(suffix);
                write!(f, "]")
            }
            StructurePattern::Tuple { all: _, binds } => {
                write!(f, "(")?;
                with_sep!(binds);
                write!(f, ")")
            }
            StructurePattern::Variant { all: _, tag, binds } if binds.is_empty() => {
                write!(f, "`{tag}")
            }
            StructurePattern::Variant { all: _, tag, binds } => {
                write!(f, "`{tag}(")?;
                with_sep!(binds);
                write!(f, ")")
            }
            StructurePattern::Abstract { name, bind, .. } => {
                write!(f, "{name}({bind})")
            }
            StructurePattern::Or(alts) => {
                for (i, p) in alts.iter().enumerate() {
                    write!(f, "{p}")?;
                    if i < alts.len() - 1 {
                        write!(f, " | ")?
                    }
                }
                Ok(())
            }
            StructurePattern::Struct { exhaustive, all: _, binds } => {
                write!(f, "{{ ")?;
                for (i, (name, pat)) in printed_fields(binds).into_iter().enumerate() {
                    match pat {
                        None => write!(f, "{name}")?,
                        Some(pat) => write!(f, "{name}: {pat}")?,
                    }
                    if !exhaustive || i < binds.len() - 1 {
                        write!(f, ", ")?
                    }
                }
                if !exhaustive {
                    write!(f, "..")?
                }
                write!(f, " }}")
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct Pattern {
    pub type_predicate: Option<Type>,
    pub structure_predicate: StructurePattern,
    pub guard: Option<Expr>,
    /// Where the pattern's text starts, if it was parsed (the guard
    /// excluded); decides nothing.
    pub pos: WrittenAt,
    /// Where it ends (exclusive), if it was parsed.
    pub end: WrittenAt,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::expr::ExprKind;
    use arcstr::literal;
    use netidx_value::Typ;

    fn parse_pat(pat: &str) -> StructurePattern {
        let src = format!("select x {{ {pat} => 0 }}");
        let e = parser::parse_one(&src).expect("parse select");
        let ExprKind::Select(s) = &e.kind else { panic!("expected select") };
        s.arms[0].0.structure_predicate.clone()
    }

    #[test]
    fn or_slice_collection_view_unions_both_orders() {
        let env = Env::default();
        let elem = Type::TVar(TVar::empty_named(literal!("a")));
        let ctor = Type::App(
            Gc::new(Type::TVar(TVar::empty_named(literal!("c")))),
            Gc::new(elem.clone()),
        );
        let arr = Type::Array(Gc::new(elem.clone()));
        let lst = Type::List(Gc::new(elem));

        let arr_first = parse_pat("[h, t..] | [<h, t..>]");
        let v1 = arr_first.collection_view(&env, &ctor).expect("view arr first");
        assert!(matches!(&v1, Type::Set(ms) if ms.len() == 2));
        let Type::Set(ms1) = &v1 else { unreachable!() };
        assert!(ms1.iter().any(|m| strictly_identical(m, &arr)));
        assert!(ms1.iter().any(|m| strictly_identical(m, &lst)));

        let lst_first = parse_pat("[<h, t..>] | [h, t..]");
        let v2 = lst_first.collection_view(&env, &ctor).expect("view list first");
        assert!(matches!(&v2, Type::Set(ms) if ms.len() == 2));
        let Type::Set(ms2) = &v2 else { unreachable!() };
        assert!(ms2.iter().any(|m| strictly_identical(m, &arr)));
        assert!(ms2.iter().any(|m| strictly_identical(m, &lst)));

        let same = parse_pat("[1] | [2]");
        let v3 = same.collection_view(&env, &ctor).expect("view same");
        assert!(strictly_identical(&v3, &arr));
    }

    #[test]
    fn complete_slice_reads_applied_constructor_elem() {
        let env = Env::default();
        let i64_t = Type::Primitive(Typ::I64.into());
        let st = Type::Struct(GcSlice::from_iter([
            (literal!("a"), i64_t.clone(), WrittenAt::NOWHERE),
            (literal!("b"), i64_t.clone(), WrittenAt::NOWHERE),
        ]));
        let open_ctor = Type::App(
            Gc::new(Type::TVar(TVar::empty_named(literal!("c")))),
            Gc::new(st.clone()),
        );
        let scope = ModPath::root();

        let arr_pat = parse_pat("[{a, ..}, ..]");
        let ptype = arr_pat.infer_type_predicate(&env, &scope).unwrap();
        let completed = arr_pat
            .complete_type_predicate(&env, &ptype, &open_ctor)
            .unwrap()
            .expect("array slice completed over open constructor");
        let Type::Array(el) = &completed else {
            panic!("expected Array, got {completed}")
        };
        let Type::Set(parts) = el.as_ref() else { panic!("expected Set, got {el}") };
        let Type::Struct(fs) = &parts[0] else { panic!("expected Struct") };
        assert_eq!(fs.len(), 2);
        assert_eq!(fs[0].0, "a");
        assert_eq!(fs[1].0, "b");

        let list_pat = parse_pat("[<{a, ..}, ..>]");
        let ptype = list_pat.infer_type_predicate(&env, &scope).unwrap();
        let completed = list_pat
            .complete_type_predicate(&env, &ptype, &open_ctor)
            .unwrap()
            .expect("list slice completed over open constructor");
        let Type::List(el) = &completed else { panic!("expected List, got {completed}") };
        let Type::Set(parts) = el.as_ref() else { panic!("expected Set, got {el}") };
        let Type::Struct(fs) = &parts[0] else { panic!("expected Struct") };
        assert_eq!(fs.len(), 2);

        let tup_pat = parse_pat("([{a, ..}, ..], _)");
        let tup_scrut = Type::Tuple(GcSlice::from_iter([open_ctor, i64_t]));
        let ptype = tup_pat.infer_type_predicate(&env, &scope).unwrap();
        let completed = tup_pat
            .complete_type_predicate(&env, &ptype, &tup_scrut)
            .unwrap()
            .expect("tuple-nested slice completed over open constructor");
        let Type::Tuple(ts) = &completed else { panic!("expected Tuple") };
        let Type::Array(el) = &ts[0] else { panic!("expected Array") };
        let Type::Set(parts) = el.as_ref() else { panic!("expected Set") };
        let Type::Struct(fs) = &parts[0] else { panic!("expected Struct") };
        assert_eq!(fs.len(), 2);

        let filled_list =
            Type::App(Gc::new(Type::List(Gc::new(Type::Hole))), Gc::new(st));
        let ptype = arr_pat.infer_type_predicate(&env, &scope).unwrap();
        assert!(
            arr_pat
                .complete_type_predicate(&env, &ptype, &filled_list)
                .unwrap()
                .is_none()
        );
    }

    #[test]
    fn has_partial_struct_stops_at_abstract() {
        assert!(!parse_pat("W({a, ..})").has_partial_struct());
        assert!(!parse_pat("(W({a, ..}), _)").has_partial_struct());
        assert!(parse_pat("(W({a, ..}), {b, ..})").has_partial_struct());
        assert!(parse_pat("{a, ..}").has_partial_struct());
    }

    #[test]
    fn meets_and_may_hold_scale_linearly_over_mutual_recursive_unions() {
        let (env, t_ref) = Env::typed_at_root(
            &[("T", "[(T, i64), (U, string)]"), ("U", "[(T, bool), (U, f64)]")],
            "T",
        )
        .unwrap();
        let mut pat_src = String::from("v");
        for _ in 0..22 {
            pat_src = format!("({pat_src}, _)");
        }
        let pat = parse_pat(&pat_src);
        let no_abs = |_: &StructurePattern| None;
        let start = std::time::Instant::now();
        assert!(pat.may_hold(&env, &no_abs, &t_ref).unwrap());
        assert!(pat.meets_rigid(&env, &no_abs, &t_ref).unwrap().is_none());
        assert!(
            start.elapsed() < std::time::Duration::from_secs(1),
            "meets_rigid / may_hold over D=22 mutual recursive unions took {:?}",
            start.elapsed()
        );
    }

    #[test]
    fn structure_pattern_drops_iteratively_and_rejects_corrupt_pack() {
        use bytes::{BufMut, BytesMut};
        use netidx_core::pack::{Pack, PackError, encode_varint};

        // Deeply nested StructurePattern drops iteratively without stack overflow.
        let mut pat = StructurePattern::Ignore;
        for _ in 0..5_000 {
            pat = StructurePattern::Tuple { all: None, binds: Arc::from_iter([pat]) };
        }
        drop(pat);

        // Empty Or pattern is rejected.
        let mut empty_or = BytesMut::new();
        empty_or.put_u8(10); // Or
        encode_varint(0, &mut empty_or);
        let mut cur = empty_or.freeze();
        assert!(matches!(
            StructurePattern::decode(&mut cur),
            Err(PackError::InvalidFormat)
        ));

        // Excessively nested StructurePattern is rejected before stack overflow.
        let mut deep = BytesMut::new();
        for _ in 0..(MAX_PATTERN_DECODE_DEPTH + 4) {
            deep.put_u8(6); // Tuple
            deep.put_u8(0); // all: None
            encode_varint(1, &mut deep);
        }
        deep.put_u8(0); // Ignore
        let mut cur = deep.freeze();
        assert!(matches!(
            StructurePattern::decode(&mut cur),
            Err(PackError::InvalidFormat)
        ));
    }
}
