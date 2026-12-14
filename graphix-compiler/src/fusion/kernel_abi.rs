//! The kernel ABI contract: the body-free half of the fusion/JIT boundary.
//!
//! Derived from netidx [`Type`]s: the register-scalar set ([`PrimType`]),
//! the runtime shape classifier ([`abi_kind`] / [`AbiKind`]), the
//! encodability gate ([`freeze_for_abi`]), and [`KernelSig`], the
//! source-ordered parameter list every ABI site derives its wire layout
//! from.

use crate::{
    BindId, Gc, GcSlice,
    expr::WrittenAt,
    profile::{self, Phase},
    typ::{FnType, MapType, Type, TypeRef},
};
use ahash::AHashMap;
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use enumflags2::BitFlags;
use netidx_core::pack::{Pack as PackTrait, PackError};
use netidx_derive::Pack;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    hash::{Hash, Hasher},
    mem,
    sync::LazyLock,
};
use triomphe::Arc;

/// Upper bound on kernel per-instance state words, site-leaf strides,
/// activation-layout words, and site-block word counts (8 MiB per instance).
pub(crate) const MAX_STATE_WORDS: usize = 1 << 20;

/// The primitive types a kernel holds in a register: the numerics and bool.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Pack)]
pub enum PrimType {
    I8,
    I16,
    I32,
    I64,
    U8,
    U16,
    U32,
    U64,
    F32,
    F64,
    Bool,
}

impl PrimType {
    pub fn from_typ(t: Typ) -> Option<PrimType> {
        Some(match t {
            Typ::I8 => PrimType::I8,
            Typ::I16 => PrimType::I16,
            Typ::I32 => PrimType::I32,
            Typ::I64 => PrimType::I64,
            Typ::U8 => PrimType::U8,
            Typ::U16 => PrimType::U16,
            Typ::U32 => PrimType::U32,
            Typ::U64 => PrimType::U64,
            Typ::F32 => PrimType::F32,
            Typ::F64 => PrimType::F64,
            Typ::Bool => PrimType::Bool,
            _ => return None,
        })
    }

    /// The netidx [`Typ`] for this primitive; the inverse of [`PrimType::from_typ`].
    pub fn to_typ(self) -> Typ {
        match self {
            PrimType::I8 => Typ::I8,
            PrimType::I16 => Typ::I16,
            PrimType::I32 => Typ::I32,
            PrimType::I64 => Typ::I64,
            PrimType::U8 => Typ::U8,
            PrimType::U16 => Typ::U16,
            PrimType::U32 => Typ::U32,
            PrimType::U64 => Typ::U64,
            PrimType::F32 => Typ::F32,
            PrimType::F64 => Typ::F64,
            PrimType::Bool => Typ::Bool,
        }
    }

    /// The [`PrimType`] of a single-bit numeric or bool primitive type,
    /// dereferencing bound TVars; `None` for anything else.
    pub fn from_type(t: &Type) -> Option<PrimType> {
        t.with_deref(|resolved| match resolved? {
            Type::Primitive(flags) => {
                let mut iter = flags.iter();
                let first = iter.next()?;
                if iter.next().is_some() {
                    return None;
                }
                Self::from_typ(first)
            }
            _ => None,
        })
    }

    pub fn is_numeric(self) -> bool {
        !matches!(self, PrimType::Bool)
    }

    pub fn is_integer(self) -> bool {
        matches!(
            self,
            PrimType::I8
                | PrimType::I16
                | PrimType::I32
                | PrimType::I64
                | PrimType::U8
                | PrimType::U16
                | PrimType::U32
                | PrimType::U64
        )
    }

    pub fn is_float(self) -> bool {
        matches!(self, PrimType::F32 | PrimType::F64)
    }

    /// The least value of a signed integer type; `None` for any other.
    pub fn signed_int_min(self) -> Option<i64> {
        match self {
            PrimType::I8 => Some(i8::MIN as i64),
            PrimType::I16 => Some(i16::MIN as i64),
            PrimType::I32 => Some(i32::MIN as i64),
            PrimType::I64 => Some(i64::MIN),
            _ => None,
        }
    }

    pub fn is_signed(self) -> bool {
        matches!(
            self,
            PrimType::I8
                | PrimType::I16
                | PrimType::I32
                | PrimType::I64
                | PrimType::F32
                | PrimType::F64
        )
    }
}

/// The top-level runtime shape of a `Type` at the ABI boundary. Not
/// nested: element, field and payload types are read back out of the
/// classified [`Type`] by the structure accessors ([`array_elem`],
/// [`tuple_slots`], [`struct_fields`], [`variant_cases`], [`nullable_inner`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AbiKind {
    Scalar(PrimType),
    Array,
    Tuple,
    Struct,
    String,
    Variant,
    Nullable,
    /// An opaque two-word `Value`: `DateTime`, `Duration`, `Bytes`, `Map`,
    /// `Error`, `List`, and abstract types. The carried `Type` says which.
    Value,
    /// `Type::Bottom`. Not a valid kernel parameter.
    Unit,
    /// The `null` type; crosses the kernel boundary as `ParamKind::Value`.
    Null,
}

/// True for a `Type::Primitive` carrying exactly the single bit `which`.
fn is_single_prim(t: &Type, which: Typ) -> bool {
    t.with_deref(|r| match r {
        Some(Type::Primitive(p)) => p.contains(which) && p.iter().count() == 1,
        _ => false,
    })
}

/// What a walk found of each named type it expanded, by its definition
/// and the parameters applied. Parameters compare by `==`, which reads a
/// bound cell as its binding and takes two open cells as one: the walks
/// keyed here read a type through its bindings and an open cell as no
/// type, so applications `==` alike get one answer.
struct Applied<V> {
    fp: TypeFp,
    map: Option<
        LPooled<
            AHashMap<(crate::typ::TypeDefId, u64), SmallVec<[(GcSlice<Type>, V); 1]>>,
        >,
    >,
}

impl<V> Default for Applied<V> {
    fn default() -> Self {
        Self { fp: TypeFp::default(), map: None }
    }
}

impl<V: Copy> Applied<V> {
    // XCR gemini for gemini: [bug/critical] `TypeFp::fp_ref` hashes only `(scope, name,
    // params)`, and its memoized table callers — `Applied::get`/`set`/`remove` and
    // `Freeze::find` in `fusion::kernel_abi` plus `ResolveCx::intern` in
    // `fusion::lowering` — compare `TypeRef` via `TypeRef::eq`, omitting
    // `TypeRef::def_key()` (and `ParamKind` derives `PartialEq` over `Type`, inheriting
    // the same omission). When a single union or composite holds two distinct typedefs
    // sharing a lexical scope and name (e.g. under REPL `CFlag::ReplaceImports`),
    // `prim_bits` folds distinct primitives into one (dereferencing an `i64` as an
    // `ArcStr` pointer -> `SIGABRT` misaligned pointer dereference, or leaking a
    // `ValArray` pointer as `i64`), `Freeze::find` miscompiles select patterns, and
    // `ResolveCx::intern` collapses `[Pos, Mode]` to `Struct Pos` and panics the
    // runtime in `FusedKernel::stage`. Include `TypeRef::def_key()` in `TypeFp::fp_ref`
    // and use definition-aware structural `Type`/`TypeRef` equality (comparing
    // `def_key()` recursively through parameters) in `Applied`, `Freeze::find`,
    // `ResolveCx::intern`, and `ParamKind`. probe:
    // design/review-2026-12-12/repro/f-kernel-applied-typeref-defkey-abort.sh
    // (f-kernel-01)
    // 2026-12-13 gemini: Hashed TypeRef::peek_target_id in TypeFp::fp_ref_in and
    // switched Applied, Freeze::find, ResolveCx::intern, and ParamKind to
    // definition-aware TypeDefId equality (slice_eq_with_defs / eq_with_defs_in); pin:
    // graphix-compiler
    // fusion::kernel_abi::tests::same_named_distinct_typedefs_do_not_collide_in_abi_caches.
    fn get(&mut self, def: crate::typ::TypeDefId, params: &GcSlice<Type>) -> Option<V> {
        self.map.as_ref()?;
        let key = (def, self.fp.fp_slice(params).0);
        let applied = self.map.as_ref()?.get(&key)?;
        applied
            .iter()
            .find(|(ps, _)| Type::slice_eq_with_defs(ps, params))
            .map(|(_, v)| *v)
    }

    fn set(&mut self, def: crate::typ::TypeDefId, params: &GcSlice<Type>, v: V) {
        let key = (def, self.fp.fp_slice(params).0);
        let applied = self.map.get_or_insert_with(LPooled::take).entry(key).or_default();
        match applied.iter_mut().find(|(ps, _)| Type::slice_eq_with_defs(ps, params)) {
            Some((_, old)) => *old = v,
            None => applied.push((params.clone(), v)),
        }
    }

    fn remove(&mut self, def: crate::typ::TypeDefId, params: &GcSlice<Type>) {
        if self.map.is_none() {
            return;
        }
        let key = (def, self.fp.fp_slice(params).0);
        if let Some(applied) = self.map.as_mut().and_then(|m| m.get_mut(&key)) {
            applied.retain(|(ps, _)| !Type::slice_eq_with_defs(ps, params))
        }
    }
}

/// What each named type a walk expanded folds to ([`prim_bits`]).
type Folds = Applied<Option<BitFlags<Typ>>>;

#[cfg(test)]
use std::cell::Cell;

#[cfg(test)]
thread_local! {
    static EXPANSIONS: Cell<usize> = const { Cell::new(0) };
}

/// The primitive set `t` is: a primitive, a union whose members all are
/// one, or a named type whose expansion is, each named type expanded
/// once however many paths reach it; `None` for anything else (⊥ and an
/// empty set are no primitive).
fn prim_bits(t: &Type, folds: &mut Folds) -> Option<BitFlags<Typ>> {
    crate::stack::ensure_sufficient(|| match &t.deref_cloned()? {
        Type::Primitive(p) if !p.is_empty() => Some(*p),
        Type::Set(ms) if !ms.is_empty() => ms
            .iter()
            .try_fold(BitFlags::empty(), |acc, m| Some(acc | prim_bits(m, folds)?)),
        Type::Ref(tr) => {
            let def = tr.def_key()?;
            if let Some(bits) = folds.get(def, &tr.params) {
                return bits;
            }
            #[cfg(test)]
            EXPANSIONS.with(|n| n.set(n.get() + 1));
            let bits = tr.expand_cell().and_then(|x| prim_bits(&x, folds));
            folds.set(def, &tr.params, bits);
            bits
        }
        _ => None,
    })
}

/// A union with its primitives, unions of them and typedefs naming them
/// (`Number = [Int, Real]`) folded into the one primitive set they are,
/// beside its other members; `None` when that changes nothing.
fn primitive_union(members: &[Type], folds: &mut Folds) -> Option<Type> {
    let mut acc = BitFlags::empty();
    let mut folded = 0;
    let mut plain = true;
    let mut rest: LPooled<Vec<Type>> = LPooled::take();
    for m in members {
        match prim_bits(m, folds) {
            Some(bits) => {
                acc |= bits;
                folded += 1;
                plain &= matches!(m.deref_cloned(), Some(Type::Primitive(_)));
            }
            None => rest.push(m.clone()),
        }
    }
    if folded == 0 || (folded == 1 && plain) {
        return None;
    }
    Some(match rest.is_empty() {
        true => Type::Primitive(acc),
        false => Type::Set(GcSlice::from_iter(
            std::iter::once(Type::Primitive(acc)).chain(rest.drain(..)),
        )),
    })
}

/// The top-level [`AbiKind`] of a `Type`; nested elements are not
/// checked (see [`freeze_for_abi`]). A `Set` is one of: a union that
/// folds to one primitive set ([`primitive_union`]), an option or a
/// result (`Nullable`, recursive options included), all variants
/// (`Variant`, recursive variant unions included), or any other union of
/// encoded members (`Value`). `None` for shapes with no kernel encoding:
/// an unbound TVar, `Fn`, `Any`, `ByRef`, a `Set` holding one of them or
/// a `Set`, a `Ref` with an empty resolution cell, a named type recurring
/// inside a union member's own classification, or an application the
/// deref cannot fill.
pub fn abi_kind(t: &Type) -> Option<AbiKind> {
    abi_kind_d(t, &mut AbiWalk::default())
}

/// One [`abi_kind`] walk: what each named type it expanded classifies
/// to, and what each folds to as primitives.
#[derive(Default)]
struct AbiWalk {
    kinds: Applied<Classified>,
    folds: Folds,
    /// The classification in progress met a named type its own
    /// expansion holds: what it found holds on this path alone.
    recurred: bool,
}

#[derive(Clone, Copy)]
enum Classified {
    /// Its expansion is being classified: met inside it, the type
    /// recurs, which no kernel encodes.
    Expanding,
    Kind(Option<AbiKind>),
}

/// Whether a value of `t` crosses a kernel's boundary, as a call's
/// argument or a region's return: every encoded shape but `Unit`.
pub(crate) fn crosses_boundary(t: &Type) -> bool {
    match abi_kind(t) {
        Some(
            AbiKind::Scalar(_)
            | AbiKind::Array
            | AbiKind::Tuple
            | AbiKind::Struct
            | AbiKind::Variant
            | AbiKind::Nullable
            | AbiKind::Value
            | AbiKind::String
            | AbiKind::Null,
        ) => true,
        Some(AbiKind::Unit) | None => false,
    }
}

fn abi_kind_d(t: &Type, walk: &mut AbiWalk) -> Option<AbiKind> {
    // The TVar lock is not reentrant: clone out of the guard before recursing.
    let resolved = t.deref_cloned();
    {
        let resolved = resolved.as_ref()?;
        match resolved {
            Type::Bottom => return Some(AbiKind::Unit),
            Type::Map { .. } => return Some(AbiKind::Value),
            Type::Error(_) => return Some(AbiKind::Value),
            Type::Array(_) => return Some(AbiKind::Array),
            Type::List(_) => return Some(AbiKind::Value),
            Type::Tuple(_) => return Some(AbiKind::Tuple),
            Type::Struct(_) => return Some(AbiKind::Struct),
            Type::Variant(_, _, _) => return Some(AbiKind::Variant),
            Type::Abstract { .. } => return Some(AbiKind::Value),
            Type::Ref(tr) => {
                let def = tr.def_key()?;
                match walk.kinds.get(def, &tr.params) {
                    Some(Classified::Kind(k)) => return k,
                    Some(Classified::Expanding) => {
                        walk.recurred = true;
                        return None;
                    }
                    None => (),
                }
                #[cfg(test)]
                EXPANSIONS.with(|n| n.set(n.get() + 1));
                walk.kinds.set(def, &tr.params, Classified::Expanding);
                let outer = std::mem::replace(&mut walk.recurred, false);
                let k = tr.expand_cell().and_then(|c| abi_kind_d(&c, walk));
                match walk.recurred {
                    true => walk.kinds.remove(def, &tr.params),
                    false => walk.kinds.set(def, &tr.params, Classified::Kind(k)),
                }
                walk.recurred |= outer;
                return k;
            }
            _ => {}
        }
        if is_single_prim(resolved, Typ::String) {
            return Some(AbiKind::String);
        }
        if is_single_prim(resolved, Typ::Null) {
            return Some(AbiKind::Null);
        }
        if is_single_prim(resolved, Typ::DateTime)
            || is_single_prim(resolved, Typ::Duration)
            || is_single_prim(resolved, Typ::Bytes)
        {
            return Some(AbiKind::Value);
        }
        if let Type::Primitive(p) = resolved {
            if nullable_prim(p).is_some() {
                return Some(AbiKind::Nullable);
            }
            if let Some(prim) = PrimType::from_type(resolved) {
                return Some(AbiKind::Scalar(prim));
            }
            if p.is_empty() {
                return None;
            }
            return Some(AbiKind::Value);
        }
        if let Type::Set(members) = resolved {
            if let Some(p) = primitive_union(members, &mut walk.folds) {
                return abi_kind_d(&p, walk);
            }
            if let Some(succ) = option_result_success(members) {
                return abi_kind_d(succ, walk).map(|_| AbiKind::Nullable);
            }
            let all_variants = members
                .iter()
                .all(|m| m.with_deref(|r| matches!(r, Some(Type::Variant(_, _, _)))));
            if all_variants {
                return Some(AbiKind::Variant);
            }
            // any other union rides as the Value it is: its members' kind
            // markers and value tags tell them apart, and a select tests a
            // member before reading it as that member
            let encoded = |m: &Type| {
                !m.with_deref(|r| matches!(r, Some(Type::Set(_))))
                    && abi_kind_d(m, walk).is_some_and(|k| k != AbiKind::Unit)
            };
            return members.iter().all(encoded).then_some(AbiKind::Value);
        }
        None
    }
}

/// The member `T` of a `T | null` primitive union when `T` has a
/// register or string form: such a union is [`AbiKind::Nullable`], any
/// other a plain two-word Value.
fn nullable_prim(p: &BitFlags<Typ>) -> Option<Typ> {
    if !p.contains(Typ::Null) || p.iter().count() != 2 {
        return None;
    }
    let other = p.iter().find(|t| *t != Typ::Null)?;
    (other == Typ::String || PrimType::from_typ(other).is_some()).then_some(other)
}

/// The success member of an option (`[T, null]`) or result (`[T, Error]`)
/// set; `None` for any other member list. A null marker takes precedence:
/// `[null, Error<T>]` is the option of `Error<T>`.
fn option_result_success(members: &[Type]) -> Option<&Type> {
    if members.len() != 2 {
        return None;
    }
    let is_null = |m: &Type| is_single_prim(m, Typ::Null);
    let is_err = |m: &Type| m.with_deref(|r| matches!(r, Some(Type::Error(_))));
    match (is_null(&members[0]), is_null(&members[1])) {
        (true, false) => return Some(&members[1]),
        (false, true) => return Some(&members[0]),
        _ => {}
    }
    match (is_err(&members[0]), is_err(&members[1])) {
        (true, false) => Some(&members[1]),
        (false, true) => Some(&members[0]),
        _ => None,
    }
}

/// Which marker a [`AbiKind::Nullable`] shape carries: `Some(false)` for
/// the option forms (the non-success value is null), `Some(true)` for the
/// result form (the non-success value is an error, whose disc is not
/// null, so a success test must be positive against T's own disc).
/// `None` for a non-Nullable shape.
pub fn nullable_error_marked(t: &Type) -> Option<bool> {
    let resolved = t.deref_cloned()?;
    match &resolved {
        Type::Primitive(p) => nullable_prim(p).map(|_| false),
        Type::Set(members) => {
            option_result_success(members)?;
            let is_null = |m: &Type| is_single_prim(m, Typ::Null);
            Some(!is_null(&members[0]) && !is_null(&members[1]))
        }
        _ => None,
    }
}

#[allow(dead_code)]
enum FpPin {
    Ref(Gc<TypeRef>),
    Type(Gc<Type>),
    Slice(GcSlice<Type>),
    Fields(GcSlice<(ArcStr, Type, WrittenAt)>),
    Map(Gc<MapType>),
    Fn(Gc<FnType>),
}

/// Per-walk memoized structural fingerprint consistent with `Type::eq` and
/// `TypeRef::eq`, paired with exact `Type::tvar_free` status. Pinning each
/// memoized allocation keeps addresses disjoint for the walk so deep chains
/// (`W<W<...>>`) and shared DAGs hash in linear time.
#[derive(Default)]
pub(crate) struct TypeFp {
    memo: Option<LPooled<AHashMap<usize, (FpPin, u64, bool)>>>,
}

impl TypeFp {
    /// Structural fingerprint of `tr` and whether its parameters are TVar-free.
    pub(crate) fn fp_ref(&mut self, tr: &Gc<TypeRef>) -> (u64, bool) {
        self.fp_ref_in(tr, None)
    }

    /// Structural fingerprint of `tr`, peeking open cells in `env` when provided.
    pub(crate) fn fp_ref_in(
        &mut self,
        tr: &Gc<TypeRef>,
        env: Option<&crate::env::Env>,
    ) -> (u64, bool) {
        let target = tr.peek_target_id(env);
        if tr.params.is_empty() {
            let mut h = ahash::AHasher::default();
            target.hash(&mut h);
            if matches!(target, crate::typ::RefTarget::Open) {
                tr.scope.hash(&mut h);
                tr.name.hash(&mut h);
            }
            0usize.hash(&mut h);
            return (h.finish(), true);
        }
        let ptr = Gc::as_ptr(tr) as usize;
        if let Some(&(_, fp, closed)) = self.memo.as_ref().and_then(|m| m.get(&ptr)) {
            return (fp, closed);
        }
        let (params_fp, closed) = self.fp_slice_in(&tr.params, env);
        let mut h = ahash::AHasher::default();
        target.hash(&mut h);
        if matches!(target, crate::typ::RefTarget::Open) {
            tr.scope.hash(&mut h);
            tr.name.hash(&mut h);
        }
        tr.params.len().hash(&mut h);
        params_fp.hash(&mut h);
        let fp = h.finish();
        self.memo
            .get_or_insert_with(LPooled::take)
            .insert(ptr, (FpPin::Ref(tr.clone()), fp, closed));
        (fp, closed)
    }

    pub(crate) fn fp_slice(&mut self, ts: &GcSlice<Type>) -> (u64, bool) {
        self.fp_slice_in(ts, None)
    }

    fn fp_slice_in(
        &mut self,
        ts: &GcSlice<Type>,
        env: Option<&crate::env::Env>,
    ) -> (u64, bool) {
        if ts.is_empty() {
            return (0, true);
        }
        let ptr = <[Type]>::as_ptr(ts) as usize;
        if let Some(&(_, fp, closed)) = self.memo.as_ref().and_then(|m| m.get(&ptr)) {
            return (fp, closed);
        }
        let mut h = ahash::AHasher::default();
        ts.len().hash(&mut h);
        let mut closed = true;
        for t in ts.iter() {
            let (tfp, tc) = self.fp_type_in(t, env);
            tfp.hash(&mut h);
            closed &= tc;
        }
        let fp = h.finish();
        self.memo
            .get_or_insert_with(LPooled::take)
            .insert(ptr, (FpPin::Slice(ts.clone()), fp, closed));
        (fp, closed)
    }

    fn fp_one(&mut self, t: &Gc<Type>, env: Option<&crate::env::Env>) -> (u64, bool) {
        let ptr = Gc::as_ptr(t) as usize;
        if let Some(&(_, fp, closed)) = self.memo.as_ref().and_then(|m| m.get(&ptr)) {
            return (fp, closed);
        }
        let (fp, closed) = self.fp_type_in(t, env);
        self.memo
            .get_or_insert_with(LPooled::take)
            .insert(ptr, (FpPin::Type(t.clone()), fp, closed));
        (fp, closed)
    }

    fn fp_fields(
        &mut self,
        fs: &GcSlice<(ArcStr, Type, WrittenAt)>,
        env: Option<&crate::env::Env>,
    ) -> (u64, bool) {
        if fs.is_empty() {
            return (0, true);
        }
        let ptr = <[(ArcStr, Type, WrittenAt)]>::as_ptr(fs) as usize;
        if let Some(&(_, fp, closed)) = self.memo.as_ref().and_then(|m| m.get(&ptr)) {
            return (fp, closed);
        }
        let mut h = ahash::AHasher::default();
        fs.len().hash(&mut h);
        let mut closed = true;
        for (name, t, _) in fs.iter() {
            name.hash(&mut h);
            let (tfp, tc) = self.fp_type_in(t, env);
            tfp.hash(&mut h);
            closed &= tc;
        }
        let fp = h.finish();
        self.memo
            .get_or_insert_with(LPooled::take)
            .insert(ptr, (FpPin::Fields(fs.clone()), fp, closed));
        (fp, closed)
    }

    fn fp_map(&mut self, m: &Gc<MapType>, env: Option<&crate::env::Env>) -> (u64, bool) {
        let ptr = Gc::as_ptr(m) as usize;
        if let Some(&(_, fp, closed)) = self.memo.as_ref().and_then(|m| m.get(&ptr)) {
            return (fp, closed);
        }
        let (kfp, kc) = self.fp_type_in(&m.key, env);
        let (vfp, vc) = self.fp_type_in(&m.value, env);
        let mut h = ahash::AHasher::default();
        kfp.hash(&mut h);
        vfp.hash(&mut h);
        let fp = h.finish();
        let closed = kc && vc;
        self.memo
            .get_or_insert_with(LPooled::take)
            .insert(ptr, (FpPin::Map(m.clone()), fp, closed));
        (fp, closed)
    }

    fn fp_fn(&mut self, ft: &Gc<FnType>, env: Option<&crate::env::Env>) -> (u64, bool) {
        let ptr = Gc::as_ptr(ft) as usize;
        if let Some(&(_, fp, closed)) = self.memo.as_ref().and_then(|m| m.get(&ptr)) {
            return (fp, closed);
        }
        let mut h = ahash::AHasher::default();
        ft.args.len().hash(&mut h);
        ft.vargs.is_some().hash(&mut h);
        let mut closed = true;
        ft.for_each_type(&mut |t| {
            let (tfp, tc) = self.fp_type_in(t, env);
            tfp.hash(&mut h);
            closed &= tc;
        });
        let fp = h.finish();
        self.memo
            .get_or_insert_with(LPooled::take)
            .insert(ptr, (FpPin::Fn(ft.clone()), fp, closed));
        (fp, closed)
    }

    fn fp_type_in(&mut self, t: &Type, env: Option<&crate::env::Env>) -> (u64, bool) {
        crate::stack::ensure_sufficient(|| {
            let mut h = ahash::AHasher::default();
            match t {
                Type::Bottom => {
                    0u8.hash(&mut h);
                    (h.finish(), true)
                }
                Type::Any => {
                    1u8.hash(&mut h);
                    (h.finish(), true)
                }
                Type::Hole => {
                    2u8.hash(&mut h);
                    (h.finish(), true)
                }
                Type::Bound(b) => {
                    3u8.hash(&mut h);
                    b.hash(&mut h);
                    (h.finish(), true)
                }
                Type::Primitive(p) => {
                    4u8.hash(&mut h);
                    p.bits().hash(&mut h);
                    (h.finish(), true)
                }
                Type::Ref(tr) => {
                    5u8.hash(&mut h);
                    let (rfp, closed) = self.fp_ref_in(tr, env);
                    rfp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Fn(ft) => {
                    6u8.hash(&mut h);
                    let (ffp, closed) = self.fp_fn(ft, env);
                    ffp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::TVar(tv) => {
                    // Match `TVar::eq`, which follows `Type::TVar` alias chains
                    // to the terminal cell.
                    let mut cur = tv.binding();
                    while let Some(Type::TVar(ref next)) = cur {
                        cur = next.binding();
                    }
                    7u8.hash(&mut h);
                    if let Some(b) = cur {
                        1u8.hash(&mut h);
                        let (bfp, _) = self.fp_type_in(&b, env);
                        bfp.hash(&mut h);
                    } else {
                        0u8.hash(&mut h);
                    }
                    (h.finish(), false)
                }
                Type::Set(ts) => {
                    8u8.hash(&mut h);
                    let (sfp, closed) = self.fp_slice_in(ts, env);
                    sfp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Tuple(ts) => {
                    9u8.hash(&mut h);
                    let (sfp, closed) = self.fp_slice_in(ts, env);
                    sfp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Error(inner) => {
                    10u8.hash(&mut h);
                    let (ifp, closed) = self.fp_one(inner, env);
                    ifp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Array(inner) => {
                    11u8.hash(&mut h);
                    let (ifp, closed) = self.fp_one(inner, env);
                    ifp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::List(inner) => {
                    12u8.hash(&mut h);
                    let (ifp, closed) = self.fp_one(inner, env);
                    ifp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::ByRef(m, inner) => {
                    13u8.hash(&mut h);
                    m.hash(&mut h);
                    let (ifp, closed) = self.fp_one(inner, env);
                    ifp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Struct(fs) => {
                    14u8.hash(&mut h);
                    let (ffp, closed) = self.fp_fields(fs, env);
                    ffp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Variant(name, ts, _) => {
                    15u8.hash(&mut h);
                    name.hash(&mut h);
                    let (sfp, closed) = self.fp_slice_in(ts, env);
                    sfp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Map(m) => {
                    16u8.hash(&mut h);
                    let (mfp, closed) = self.fp_map(m, env);
                    mfp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::Abstract { id, params } => {
                    17u8.hash(&mut h);
                    id.hash(&mut h);
                    let (pfp, closed) = self.fp_slice_in(params, env);
                    pfp.hash(&mut h);
                    (h.finish(), closed)
                }
                Type::App(c, a) => {
                    18u8.hash(&mut h);
                    let (cfp, cc) = self.fp_one(c, env);
                    let (afp, ac) = self.fp_one(a, env);
                    cfp.hash(&mut h);
                    afp.hash(&mut h);
                    (h.finish(), cc && ac)
                }
            }
        })
    }
}

/// The kernel-ABI encodability gate: the concrete form of `t` over the
/// fusable subset, or `None` if any part has no kernel encoding.
/// Accept/reject matches [`abi_kind`] at each level. Every part the
/// kernel reads structurally is TVar-free; a `Map`, an `Error` and an
/// option/result's non-success member cross as an opaque `Value` and are
/// kept unread, each bound cell replaced by its binding. A frozen type
/// holds no cell of the epoch that made it: a kernel's signature outlives
/// that epoch in the caches that hand it to a later bind.
///
/// A recursive named type freezes to an opaque leaf: the recurring
/// `Ref` stays unexpanded, so the output is finite and the value
/// crosses the boundary as a 2-word opaque. Consumers needing flat
/// payload structure refuse the leaf per node. Every typedef is
/// regular (`Env::deftype` refuses an expansive one), so a path holds
/// finitely many distinct expansions; structural depth is unbounded.
pub fn freeze_for_abi(t: &Type) -> Option<Type> {
    try_freeze_for_abi(t).ok()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum FreezeError {
    Unsupported,
    NonCanonical,
    Unresolved,
}

fn try_freeze_for_abi(t: &Type) -> Result<Type, FreezeError> {
    let _profile = profile::phase(Phase::Freeze);
    Freeze::default().freeze(t)
}

/// A hash of a frozen node's own content and its parts' node keys (a
/// part with none, a leaf, by content): parts interned first, two equal
/// nodes key alike. `None` for a node not interned.
pub(crate) fn shallow_key(t: &Type) -> Option<u64> {
    use std::hash::{Hash, Hasher};
    fn part(t: &Type, h: &mut ahash::AHasher) {
        match t.node_key() {
            Some(id) => id.hash(h),
            None => t.hash(h),
        }
    }
    let mut h = ahash::AHasher::default();
    std::mem::discriminant(t).hash(&mut h);
    match t {
        Type::Array(e) | Type::List(e) => part(e, &mut h),
        Type::Tuple(ts) | Type::Set(ts) => ts.iter().for_each(|t| part(t, &mut h)),
        Type::Struct(fs) => fs.iter().for_each(|(n, t, _)| {
            n.hash(&mut h);
            part(t, &mut h)
        }),
        Type::Variant(tag, ps, _) => {
            tag.hash(&mut h);
            ps.iter().for_each(|t| part(t, &mut h))
        }
        Type::Abstract { id, params } => {
            id.hash(&mut h);
            params.iter().for_each(|t| part(t, &mut h))
        }
        _ => return None,
    }
    Some(h.finish())
}

/// Whether two nodes [`shallow_key`] keys alike are equal: their own
/// content equal and their parts the same nodes (leaves equal).
pub(crate) fn shallow_same(a: &Type, b: &Type) -> bool {
    fn part(a: &Type, b: &Type) -> bool {
        match (a.node_key(), b.node_key()) {
            (Some(x), Some(y)) => x == y,
            (None, None) => a == b,
            _ => false,
        }
    }
    fn parts(a: &[Type], b: &[Type]) -> bool {
        a.len() == b.len() && a.iter().zip(b).all(|(a, b)| part(a, b))
    }
    match (a, b) {
        (Type::Array(x), Type::Array(y)) | (Type::List(x), Type::List(y)) => part(x, y),
        (Type::Tuple(x), Type::Tuple(y)) | (Type::Set(x), Type::Set(y)) => parts(x, y),
        (Type::Struct(x), Type::Struct(y)) => {
            x.len() == y.len()
                && x.iter()
                    .zip(y.iter())
                    .all(|((n0, t0, _), (n1, t1, _))| n0 == n1 && part(t0, t1))
        }
        (Type::Variant(t0, x, _), Type::Variant(t1, y, _)) => t0 == t1 && parts(x, y),
        (Type::Abstract { id: i0, params: x }, Type::Abstract { id: i1, params: y }) => {
            i0 == i1 && parts(x, y)
        }
        _ => false,
    }
}

/// One freeze's walk. Refs compare by `==`, which takes two open cells
/// as one: an open cell outlives a freeze only in a part that crosses as
/// an opaque Value.
#[derive(Default)]
struct Freeze {
    /// Structural fingerprint cache for ref keys.
    fp: RefCell<TypeFp>,
    /// The index in `refs` of each ref, by [`TypeFp::fp_ref`].
    index: RefCell<LPooled<AHashMap<u64, SmallVec<[usize; 1]>>>>,
    /// Each ref the walk expanded.
    refs: RefCell<LPooled<Vec<Expansions>>>,
    /// The refs being expanded on the path.
    open: RefCell<RefSet>,
    /// The refs the expansion in progress met.
    met: RefCell<RefSet>,
    folds: RefCell<Folds>,
}

/// A ref a freeze expanded: the occurrence it first expanded (its
/// resolution cell filled), and what each expansion froze to by the refs
/// it met, then by those of them open around it. A ref the walk meets
/// open becomes a leaf and nothing else turns on the path, so a form
/// holds wherever the same refs of those it met are open.
struct Expansions {
    key: Gc<TypeRef>,
    frozen: SmallVec<[(RefSet, LPooled<AHashMap<RefSet, Type>>); 1]>,
}

/// A dense bitset of interned ref indices.
#[derive(Default, Clone)]
pub(crate) struct RefSet(SmallVec<[u64; 2]>);

impl RefSet {
    /// The words up to the last that holds a member.
    fn words(&self) -> &[u64] {
        let n = self.0.iter().rposition(|w| *w != 0).map_or(0, |i| i + 1);
        &self.0[..n]
    }

    pub(crate) fn contains(&self, r: usize) -> bool {
        self.0.get(r / 64).is_some_and(|w| w & (1 << (r % 64)) != 0)
    }

    pub(crate) fn insert(&mut self, r: usize) {
        if self.0.len() <= r / 64 {
            self.0.resize(r / 64 + 1, 0)
        }
        self.0[r / 64] |= 1 << (r % 64)
    }

    pub(crate) fn remove(&mut self, r: usize) {
        if let Some(w) = self.0.get_mut(r / 64) {
            *w &= !(1 << (r % 64))
        }
    }

    pub(crate) fn union_with(&mut self, other: &RefSet) {
        if self.0.len() < other.0.len() {
            self.0.resize(other.0.len(), 0)
        }
        self.0.iter_mut().zip(other.0.iter()).for_each(|(w, o)| *w |= o)
    }

    pub(crate) fn intersection(&self, other: &RefSet) -> RefSet {
        RefSet(self.0.iter().zip(other.0.iter()).map(|(w, o)| w & o).collect())
    }

    pub(crate) fn is_subset_of(&self, other: &RefSet) -> bool {
        self.0
            .iter()
            .enumerate()
            .all(|(i, &w)| (w & !other.0.get(i).copied().unwrap_or(0)) == 0)
    }

    pub(crate) fn is_disjoint(&self, other: &RefSet) -> bool {
        self.0.iter().zip(other.0.iter()).all(|(&w, &o)| (w & o) == 0)
    }
}

impl PartialEq for RefSet {
    fn eq(&self, other: &Self) -> bool {
        self.words() == other.words()
    }
}

impl Eq for RefSet {}

impl std::hash::Hash for RefSet {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.words().hash(state)
    }
}

impl Freeze {
    fn freeze(&self, t: &Type) -> Result<Type, FreezeError> {
        crate::stack::ensure_sufficient(|| {
            self.freeze_inner(t).map(super::TypeMemo::intern_frozen)
        })
    }

    fn find(&self, fp: u64, tr: &TypeRef) -> Option<usize> {
        let (index, refs) = (self.index.borrow(), self.refs.borrow());
        index.get(&fp)?.iter().copied().find(|r| refs[*r].key.eq_with_defs(tr))
    }

    /// What an expansion of `r` froze to where the refs it met that are
    /// open now were open then.
    fn memoized(&self, r: usize) -> Option<Type> {
        let (refs, open) = (self.refs.borrow(), self.open.borrow());
        let (met, t) = refs[r].frozen.iter().find_map(|(met, by_open)| {
            Some((met, by_open.get(&met.intersection(&open))?))
        })?;
        self.met.borrow_mut().union_with(met);
        Some(t.clone())
    }

    /// `tr`, the ref `r` if met before, expanded and frozen.
    fn expand(
        &self,
        fp: u64,
        tr: &Gc<TypeRef>,
        r: Option<usize>,
    ) -> Result<Type, FreezeError> {
        let expanded = tr.expand_cell().ok_or(FreezeError::Unresolved)?;
        #[cfg(test)]
        EXPANSIONS.with(|n| n.set(n.get() + 1));
        let r = r.unwrap_or_else(|| {
            let mut refs = self.refs.borrow_mut();
            refs.push(Expansions { key: tr.clone(), frozen: SmallVec::new() });
            self.index.borrow_mut().entry(fp).or_default().push(refs.len() - 1);
            refs.len() - 1
        });
        self.open.borrow_mut().insert(r);
        let outer = std::mem::take(&mut *self.met.borrow_mut());
        let t = self.freeze(&expanded);
        self.open.borrow_mut().remove(r);
        let mut met = std::mem::replace(&mut *self.met.borrow_mut(), outer);
        let t = t?;
        met.insert(r);
        let opened = met.intersection(&self.open.borrow());
        self.met.borrow_mut().union_with(&met);
        let mut refs = self.refs.borrow_mut();
        let frozen = &mut refs[r].frozen;
        let i = match frozen.iter().position(|(m, _)| *m == met) {
            Some(i) => i,
            None => {
                frozen.push((met, LPooled::take()));
                frozen.len() - 1
            }
        };
        frozen[i].1.insert(opened, t.clone());
        Ok(t)
    }

    fn freeze_inner(&self, t: &Type) -> Result<Type, FreezeError> {
        use FreezeError::{NonCanonical, Unsupported};
        // The TVar lock is not reentrant: clone out of the guard before recursing.
        let resolved = t.deref_cloned();
        {
            let resolved = resolved.as_ref().ok_or(Unsupported)?;
            match resolved {
                Type::Bottom => Ok(Type::Bottom),
                Type::Map { .. } | Type::Error(_) => Ok(resolved.resolve_tvars()),
                Type::Primitive(p) => {
                    // A primitive with no register form (a varint, a decimal,
                    // an error) and a union of several are one two-word Value.
                    if p.is_empty() {
                        return Err(Unsupported);
                    }
                    Ok(Type::Primitive(*p))
                }
                Type::Array(inner) => {
                    let inner = self.freeze(inner)?;
                    Ok(Type::Array(Gc::new(inner)))
                }
                Type::List(inner) => {
                    let inner =
                        self.freeze(inner).unwrap_or_else(|_| inner.resolve_tvars());
                    Ok(Type::List(Gc::new(inner)))
                }
                Type::Tuple(elems) => {
                    let frozen: Result<LPooled<Vec<Type>>, FreezeError> =
                        elems.iter().map(|e| self.freeze(e)).collect();
                    let mut frozen = frozen?;
                    Ok(Type::Tuple(GcSlice::from_iter(frozen.drain(..))))
                }
                Type::Struct(fields) => {
                    let frozen: Result<
                        LPooled<Vec<(ArcStr, Type, WrittenAt)>>,
                        FreezeError,
                    > = fields
                        .iter()
                        .map(|(n, ft, at)| self.freeze(ft).map(|t| (n.clone(), t, *at)))
                        .collect();
                    let mut frozen = frozen?;
                    Ok(Type::Struct(GcSlice::from_iter(frozen.drain(..))))
                }
                Type::Variant(tag, payloads, at) => {
                    let frozen: Result<LPooled<Vec<Type>>, FreezeError> =
                        payloads.iter().map(|p| self.freeze(p)).collect();
                    let mut frozen = frozen?;
                    Ok(Type::Variant(
                        tag.clone(),
                        GcSlice::from_iter(frozen.drain(..)),
                        *at,
                    ))
                }
                Type::Set(members) => {
                    let folded = primitive_union(members, &mut self.folds.borrow_mut());
                    if let Some(p) = folded {
                        return self.freeze(&p);
                    }
                    if let Some(succ) = option_result_success(members) {
                        let frozen_succ = self.freeze(succ)?;
                        let both = match std::ptr::eq(&members[0], succ) {
                            true => [frozen_succ, members[1].resolve_tvars()],
                            false => [members[0].resolve_tvars(), frozen_succ],
                        };
                        return Ok(Type::Set(GcSlice::from_iter(both)));
                    }
                    let variant =
                        |m: &Type| m.with_deref(|r| matches!(r, Some(Type::Variant(..))));
                    if !members.iter().all(variant) {
                        // one the normalizer would collapse freezes as what it
                        // collapses to
                        let canonical = matches!(
                            resolved.resolve_tvars().normalize(),
                            Type::Set(ref ms) if ms.len() == members.len()
                        );
                        if !canonical {
                            return Err(NonCanonical);
                        }
                    }
                    let mut frozen: LPooled<Vec<Type>> = LPooled::take();
                    let mut spliced = false;
                    for m in members.iter() {
                        let m = self.freeze(m)?;
                        match &m {
                            Type::Bottom => return Err(NonCanonical),
                            Type::Set(ms) => {
                                spliced = true;
                                frozen.extend(ms.iter().cloned())
                            }
                            _ => frozen.push(m),
                        }
                    }
                    let set = Type::Set(GcSlice::from_iter(frozen.drain(..)));
                    if !spliced {
                        return Ok(set);
                    }
                    // a member naming a union is the members it expands to,
                    // merged as the written flat union's are
                    let flat = set.resolve_tvars().normalize();
                    let nested = |m: &Type| matches!(m, Type::Set(_) | Type::Bottom);
                    match &flat {
                        Type::Bottom => Err(NonCanonical),
                        Type::Set(ms) if ms.iter().any(nested) => Err(NonCanonical),
                        _ => Ok(flat),
                    }
                }
                Type::Abstract { id, params } => {
                    let mut frozen: LPooled<Vec<Type>> = LPooled::take();
                    for p in params.iter() {
                        frozen.push(self.freeze(p).unwrap_or_else(|_| p.resolve_tvars()));
                    }
                    Ok(Type::Abstract {
                        id: *id,
                        params: GcSlice::from_iter(frozen.drain(..)),
                    })
                }
                // An application the deref left is one it cannot fill: its
                // constructor open or holding no hole.
                Type::App(..) => Err(NonCanonical),
                // A recurring ref becomes the opaque leaf, built on the
                // occurrence first expanded (its cell filled) with its params
                // frozen so the leaf stays TVar-free.
                Type::Ref(tr) => {
                    let (fp, _) = self.fp.borrow_mut().fp_ref(tr);
                    let r = self.find(fp, tr);
                    match r {
                        Some(r) if self.open.borrow().contains(r) => {
                            self.met.borrow_mut().insert(r);
                            let frozen: Result<LPooled<Vec<Type>>, FreezeError> =
                                tr.params.iter().map(|p| self.freeze(p)).collect();
                            let mut frozen = frozen?;
                            let outer = self.refs.borrow()[r].key.clone();
                            Ok(Type::Ref(Gc::new(
                                outer.with_params(GcSlice::from_iter(frozen.drain(..))),
                            )))
                        }
                        Some(r) if let Some(t) = self.memoized(r) => Ok(t),
                        r => self.expand(fp, tr, r),
                    }
                }
                // No value's type: the hole of a constructor its
                // application did not fill, kept in a cell of the
                // constructor, which the normalized form fills.
                Type::Hole => Err(NonCanonical),
                _ => Err(Unsupported),
            }
        }
    }
}

/// Element type of a `Type::Array`; `None` otherwise.
pub fn array_elem(t: &Type) -> Option<&Type> {
    match t {
        Type::Array(e) => Some(e),
        _ => None,
    }
}

/// Per-slot types of a `Type::Tuple`; `None` otherwise.
pub fn tuple_slots(t: &Type) -> Option<&[Type]> {
    match t {
        Type::Tuple(es) => Some(es),
        _ => None,
    }
}

/// Sorted field list of a `Type::Struct`; `None` otherwise.
pub fn struct_fields(t: &Type) -> Option<&[(ArcStr, Type, WrittenAt)]> {
    match t {
        Type::Struct(fs) => Some(fs),
        _ => None,
    }
}

/// The `(tag, payload-types)` case of a variant type; `None` otherwise.
pub fn variant_case(t: &Type) -> Option<(ArcStr, Vec<Type>)> {
    t.with_deref(|r| match r {
        Some(Type::Variant(tag, payloads, _)) => {
            Some((tag.clone(), payloads.iter().cloned().collect()))
        }
        _ => None,
    })
}

/// The `(tag, payload-types)` cases of a `Type::Variant` or a `Type::Set`
/// of single-Variant members; `None` otherwise.
pub fn variant_cases(t: &Type) -> Option<Vec<(ArcStr, Vec<Type>)>> {
    match t {
        Type::Variant(_, _, _) => variant_case(t).map(|c| vec![c]),
        Type::Set(members) => members.iter().map(variant_case).collect(),
        _ => None,
    }
}

/// [`freeze_for_abi`], retrying on an un-flattened union or a hole left
/// in a cell through `resolve_tvars().normalize()`. The retry must
/// normalize a deep clone, never `t`: `normalize` writes bindings back
/// into shared TVar cells, and attempting fusion must not change the
/// program's static types.
pub fn freeze_for_abi_normalized(t: &Type) -> Option<Type> {
    try_freeze_for_abi_normalized(t).ok()
}

pub(crate) fn try_freeze_for_abi_normalized(t: &Type) -> Result<Type, FreezeError> {
    super::TypeMemo::frozen(t, || match try_freeze_for_abi(t) {
        Err(FreezeError::NonCanonical) => {
            let p = profile::phase(Phase::Normalize);
            let normalized = t.resolve_tvars().normalize();
            drop(p);
            try_freeze_for_abi(&normalized)
        }
        result => result,
    })
}

/// The success type `T` of a frozen [`AbiKind::Nullable`] shape
/// (`[T, null]`, `[T, Error]`, or the collapsed `T | null` primitive);
/// `None` for any other shape.
pub fn nullable_inner(t: &Type) -> Option<Type> {
    t.with_deref(|r| match r? {
        Type::Primitive(p) => nullable_prim(p).map(|t| Type::Primitive(t.into())),
        Type::Set(members) => option_result_success(members).cloned(),
        _ => None,
    })
}

/// The [`PrimType`] of a register-scalar `Type`; `None` otherwise.
pub fn scalar_prim(t: &Type) -> Option<PrimType> {
    match abi_kind(t) {
        Some(AbiKind::Scalar(p)) => Some(p),
        _ => None,
    }
}

/// True for types whose kernel representation is a two-register `Value`:
/// `Variant`, `Nullable`, the [`AbiKind::Value`] group and a bare null.
pub fn is_value_shape(t: &Type) -> bool {
    matches!(
        abi_kind(t),
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null)
    )
}

/// A plain scalar `Type` for a [`PrimType`].
pub fn prim_type(p: PrimType) -> Type {
    Type::Primitive(p.to_typ().into())
}

/// The `null` type.
pub fn null_type() -> Type {
    Type::Primitive(Typ::Null.into())
}

/// A placeholder `Map<null, null>` type; codegen only reads its
/// [`AbiKind::Value`] classification, never its key/value types.
pub fn map_type() -> Type {
    Type::map(null_type(), null_type())
}

/// One parameter of a fused kernel. The `KernelSig::params` order is
/// the ABI order, the packer's arg order and the tail-rebind order.
/// `bind_id` is `None` for synthetic inputs (lambda formals).
#[derive(Debug, Clone, Pack)]
#[pack(unwrapped)]
pub struct KernelParam {
    pub name: ArcStr,
    pub kind: ParamKind,
    pub bind_id: Option<BindId>,
}

/// The shape of one kernel parameter with the static metadata the body
/// emitter and packer need. The wire shape is a two-word Value pair
/// for every kind.
#[derive(Debug, Clone, Pack)]
#[pack(unwrapped)]
pub enum ParamKind {
    Scalar(PrimType),
    Array {
        elem: Type,
    },
    Tuple {
        elems: Vec<Type>,
    },
    /// Fields sorted by name.
    Struct {
        fields: Vec<(ArcStr, Type)>,
    },
    /// Its runtime form is `rep`'s marked variant (`rep::variant`).
    Variant {
        cases: Vec<(ArcStr, Vec<Type>)>,
    },
    /// `elem` is the non-null inner type.
    Nullable {
        elem: Type,
    },
    String,
    /// Carries the full `Type` so a `Ref` read re-wraps correctly.
    Value {
        typ: Type,
    },
}

impl PartialEq for ParamKind {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Scalar(a), Self::Scalar(b)) => a == b,
            (Self::Array { elem: a }, Self::Array { elem: b })
            | (Self::Nullable { elem: a }, Self::Nullable { elem: b }) => {
                a.eq_with_defs(b)
            }
            (Self::Tuple { elems: a }, Self::Tuple { elems: b }) => {
                a.len() == b.len()
                    && a.iter().zip(b.iter()).all(|(x, y)| x.eq_with_defs(y))
            }
            (Self::Struct { fields: a }, Self::Struct { fields: b }) => {
                a.len() == b.len()
                    && a.iter()
                        .zip(b.iter())
                        .all(|((n0, t0), (n1, t1))| n0 == n1 && t0.eq_with_defs(t1))
            }
            (Self::Variant { cases: a }, Self::Variant { cases: b }) => {
                a.len() == b.len()
                    && a.iter().zip(b.iter()).all(|((t0, p0), (t1, p1))| {
                        t0 == t1
                            && p0.len() == p1.len()
                            && p0.iter().zip(p1.iter()).all(|(x, y)| x.eq_with_defs(y))
                    })
            }
            (Self::String, Self::String) => true,
            (Self::Value { typ: a }, Self::Value { typ: b }) => a.eq_with_defs(b),
            _ => false,
        }
    }
}

impl Eq for ParamKind {}

/// The [`PrimType`] of a scalar [`Value`]; variable-width integers
/// collapse to their fixed-width form. `None` for a non-scalar.
pub fn scalar_prim_of_value(v: &Value) -> Option<PrimType> {
    Some(match v {
        Value::I8(_) => PrimType::I8,
        Value::I16(_) => PrimType::I16,
        Value::I32(_) | Value::Z32(_) => PrimType::I32,
        Value::I64(_) | Value::Z64(_) => PrimType::I64,
        Value::U8(_) => PrimType::U8,
        Value::U16(_) => PrimType::U16,
        Value::U32(_) | Value::V32(_) => PrimType::U32,
        Value::U64(_) | Value::V64(_) => PrimType::U64,
        Value::F32(_) => PrimType::F32,
        Value::F64(_) => PrimType::F64,
        Value::Bool(_) => PrimType::Bool,
        _ => return None,
    })
}

/// One kernel parameter at the ABI boundary. `wire_slot` is the first
/// of its two `u64` slots.
#[derive(Debug, Clone, Copy)]
pub struct AbiParamDesc<'a> {
    pub name: &'a ArcStr,
    pub kind: &'a ParamKind,
    pub wire_slot: usize,
    /// The source binding, `None` for synthetic inputs. `Ref` emission
    /// resolves by it first, since basenames alias under shadowing.
    pub bind_id: Option<BindId>,
}

/// A kernel's identity: the address of its shared [`KernelSig`]. Every
/// "which kernel" map keys on this, never on `fn_name`: names shadow, and
/// a polymorphic lambda mints one kernel per monomorphization.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct KernelKey(usize);

pub(crate) fn kernel_key(k: &Arc<KernelSig>) -> KernelKey {
    KernelKey(Arc::as_ptr(k) as usize)
}

/// A kernel's ABI contract, shared by `Arc` between the runtime dispatch
/// node and the JIT cache. The address is the kernel's identity
/// ([`kernel_key`]).
#[derive(Debug)]
pub struct KernelSig {
    /// A label for emitted symbols and diagnostics; never resolve calls by it.
    pub fn_name: ArcStr,
    /// The parameters in source order, which is the ABI order.
    pub params: Vec<KernelParam>,
    pub return_type: Type,
    /// True iff the body contains a self-tail-call.
    pub has_tail_loop: bool,
    /// Formal positions with no param slot: fn-typed formals whose every
    /// use is a statically-resolved call and which every self-call
    /// forwards unchanged. Callers skip the arg entirely.
    pub skipped_args: Vec<u32>,
    /// Formal positions every self-call forwards unchanged; the tail
    /// loop never rebinds them, so their kind is not loop-gated.
    pub tail_invariant: Vec<u32>,
    /// This body's call-site block size in words, filled once the layout
    /// is final. A self-call reads it at run time because the size is
    /// unknown while the body is still being emitted.
    pub site_block_words: std::sync::atomic::AtomicU64,
}

/// The word at `rel` holds the root of a per-activation block tree: a
/// self-call's activation depth is a run-time fact, so its callee block
/// is a lazily allocated child (`graphix_site_child_block`) rather than
/// a static carve-out. Keyed by call site, never by depth (siblings at
/// one depth are distinct activations).
#[derive(Debug, Clone)]
pub struct SelfBlock {
    pub rel: u32,
    pub stamp: Option<u32>,
    pub layout: Arc<ActivationLayout>,
}

/// What every block of an activation tree holds, identical at every
/// level: `words` words and the reach stamp after them, the child
/// activations' roots at `slots`, the per-slot chains of child roots
/// `slot_roots` own, the chains `anchors` own and the other kernels'
/// activation trees rooted at `nested`.
#[derive(Debug)]
pub struct ActivationLayout {
    pub words: u32,
    pub slots: Box<[u32]>,
    pub slot_roots: Box<[SlotRoots]>,
    pub anchors: Box<[SiteAnchor]>,
    pub nested: Box<[SelfBlock]>,
}

/// A self-call in a loop: the block word at `rel` owns a slot chain of
/// `own_levels` directory levels over a leaf of one word per slot, each
/// the root of a child activation with the layout of the block that
/// holds the chain.
#[derive(Debug, Clone, Copy, Pack)]
pub struct SlotRoots {
    pub rel: u32,
    pub own_levels: u32,
}

impl SlotRoots {
    /// The chain as an anchor outside the activation that holds it,
    /// `leaf` the [`SiteLeaf::child_roots`] of that activation's layout.
    pub fn anchor(&self, leaf: &Arc<SiteLeaf>, stamp: Option<u32>) -> SiteAnchor {
        SiteAnchor {
            rel: self.rel,
            own_levels: self.own_levels,
            stamp,
            leaf: Some(leaf.clone()),
        }
    }
}

/// One owner of a per-slot state chain: the word at `rel` (absolute in
/// the instance buffer, or block-relative inside a call-site block) owns
/// a boxed `Vec<u64>` with `own_levels` directory levels below it;
/// `leaf` describes the bottom table when its entries are call-site
/// blocks. The chain is per-position state: it survives frames and
/// sleep, is prefix-retained across resizes, and is freed by `Drop`.
#[derive(Debug, Clone)]
pub struct SiteAnchor {
    pub rel: u32,
    pub own_levels: u32,
    pub stamp: Option<u32>,
    pub leaf: Option<Arc<SiteLeaf>>,
}

impl SiteAnchor {
    /// Whether the chain's call-site blocks root activation trees, its
    /// own or a nested chain's.
    pub fn roots_trees(&self) -> bool {
        let Some(first) = self.leaf.as_deref() else { return false };
        let mut seen: LPooled<crate::AddrSet> = LPooled::take();
        let mut stack: LPooled<Vec<&SiteLeaf>> = LPooled::take();
        stack.push(first);
        while let Some(l) = stack.pop() {
            if !seen.insert(l as *const SiteLeaf as usize) {
                continue;
            }
            if !l.self_blocks.is_empty() {
                return true;
            }
            for a in l.anchors.iter() {
                if let Some(sub) = a.leaf.as_deref() {
                    stack.push(sub);
                }
            }
        }
        false
    }
}

static EMPTY_ANCHORS: LazyLock<Arc<[SiteAnchor]>> =
    LazyLock::new(|| Arc::from_iter(std::iter::empty()));
static EMPTY_SELF_BLOCKS: LazyLock<Arc<[SelfBlock]>> =
    LazyLock::new(|| Arc::from_iter(std::iter::empty()));
static EMPTY_LAYOUT: LazyLock<Arc<ActivationLayout>> = LazyLock::new(|| {
    Arc::new(ActivationLayout {
        words: 0,
        slots: Box::from([]),
        slot_roots: Box::from([]),
        anchors: Box::from([]),
        nested: Box::from([]),
    })
});

enum DropLayout {
    Leaf(Arc<SiteLeaf>),
    Layout(Arc<ActivationLayout>),
}

fn drain_site_leaf(leaf: &mut SiteLeaf, work: &mut Vec<DropLayout>) {
    let mut anchors = mem::replace(&mut leaf.anchors, EMPTY_ANCHORS.clone());
    if let Some(slice) = Arc::get_mut(&mut anchors) {
        for a in slice.iter_mut() {
            if let Some(sub) = a.leaf.take() {
                work.push(DropLayout::Leaf(sub));
            }
        }
    }
    let mut blocks = mem::replace(&mut leaf.self_blocks, EMPTY_SELF_BLOCKS.clone());
    if let Some(slice) = Arc::get_mut(&mut blocks) {
        for b in slice.iter_mut() {
            let layout = mem::replace(&mut b.layout, EMPTY_LAYOUT.clone());
            work.push(DropLayout::Layout(layout));
        }
    }
}

fn drain_activation_layout(layout: &mut ActivationLayout, work: &mut Vec<DropLayout>) {
    for mut a in mem::take(&mut layout.anchors) {
        if let Some(sub) = a.leaf.take() {
            work.push(DropLayout::Leaf(sub));
        }
    }
    for b in mem::take(&mut layout.nested) {
        work.push(DropLayout::Layout(b.layout));
    }
}

fn drop_layouts(mut work: LPooled<Vec<DropLayout>>) {
    while let Some(item) = work.pop() {
        match item {
            DropLayout::Leaf(leaf) => {
                if let Ok(mut leaf) = Arc::try_unwrap(leaf) {
                    drain_site_leaf(&mut leaf, &mut work);
                }
            }
            DropLayout::Layout(layout) => {
                if let Ok(mut layout) = Arc::try_unwrap(layout) {
                    drain_activation_layout(&mut layout, &mut work);
                }
            }
        }
    }
}

impl Drop for SiteLeaf {
    fn drop(&mut self) {
        if self.anchors.is_empty() && self.self_blocks.is_empty() {
            return;
        }
        let mut work: LPooled<Vec<DropLayout>> = LPooled::take();
        drain_site_leaf(self, &mut work);
        drop_layouts(work);
    }
}

impl Drop for ActivationLayout {
    fn drop(&mut self) {
        if self.anchors.is_empty() && self.nested.is_empty() {
            return;
        }
        let mut work: LPooled<Vec<DropLayout>> = LPooled::take();
        drain_activation_layout(self, &mut work);
        drop_layouts(work);
    }
}

/// A chain leaf whose entries are per-slot call-site blocks: `stride`
/// words per slot, `anchors` naming the in-block words owning further
/// chains and `self_blocks` those rooting activation trees. A block
/// with a `key` holds, from that word on, a flag and a `Value`'s two
/// words, which it owns while the flag is [`KEY_LIVE`].
#[derive(Debug, Clone)]
pub struct SiteLeaf {
    pub stride: u32,
    pub anchors: Arc<[SiteAnchor]>,
    pub self_blocks: Arc<[SelfBlock]>,
    pub key: Option<u32>,
}

/// A key row no key stands in: free for a new key.
pub const KEY_FREE: u64 = 0;
/// A key row that holds its key.
pub const KEY_LIVE: u64 = 1;
/// A key row whose key left in a run that has not yet reset the row's
/// state in the loop's other tables: no key may take it before then.
pub const KEY_SPENT: u64 = 2;
/// The words of a key row: its flag and its key.
pub const KEY_STRIDE: u32 = 3;
/// The words of a cached loop result: `[KEY_LIVE, disc, payload, last_gen,
/// taint_mask]`.
pub const LOOP_CACHE_STRIDE: u32 = 5;

impl SiteLeaf {
    /// The leaf of a keyed loop's key table: a row per key the loop's
    /// collection holds or held, addressed by the row the key was given.
    pub fn keys() -> Self {
        SiteLeaf {
            stride: KEY_STRIDE,
            anchors: Arc::from_iter(std::iter::empty()),
            self_blocks: Arc::from_iter(std::iter::empty()),
            key: Some(0),
        }
    }

    /// The leaf of a fused loop's result cache: one [`LOOP_CACHE_STRIDE`]-word
    /// block whose leading 3 words hold `[KEY_LIVE, disc, payload]`.
    pub fn loop_cache() -> Self {
        SiteLeaf {
            stride: LOOP_CACHE_STRIDE,
            anchors: Arc::from_iter(std::iter::empty()),
            self_blocks: Arc::from_iter(std::iter::empty()),
            key: Some(0),
        }
    }

    /// The leaf of a [`SlotRoots`] chain: one word per slot rooting an
    /// activation of `layout`.
    pub fn child_roots(layout: &Arc<ActivationLayout>) -> Self {
        let root = SelfBlock { rel: 0, stamp: None, layout: layout.clone() };
        SiteLeaf {
            stride: 1,
            anchors: Arc::from_iter(std::iter::empty()),
            self_blocks: Arc::from_iter([root]),
            key: None,
        }
    }
}

/// Leading `u64` wire slots before the parameter list, present in every
/// kernel.
///
/// Slot 0 is the cycle-context word: bit 0 = born (`View::born`, a
/// Birth or a Step: constants fire), bit 1 = standing values read stale
/// (a Wake, a Step, or the kernel's own slept bit). A Birth is
/// `bit0 & !bit1`.
///
/// Slot 1 is the per-instance state pointer (`*mut u64`, 0 when the
/// kernel claimed no words); only the region's root body may claim
/// words, since a callee's claims would alias across call sites.
///
/// Slot 2 is the per-call-site state block pointer, sized by the callee
/// and supplied by each caller from its own storage (a self-call's is a
/// per-activation child block); 0 for region parents and callees that
/// claim nothing; a site-channel claim traps on a null one.
///
/// Slot 3 is the region input-array pointer (`*const u64` pointing to the
/// staged `(disc, payload)` pairs of the enclosing region's inputs, 0 when
/// the region has no inputs); threaded through every call and outlined chunk
/// so callees read region-level captures directly by fixed slot index.
pub(crate) const CTX_WIRE_SLOTS: usize = 4;

/// The context word's born bit (slot 0).
pub(crate) const CTX_BORN: i64 = 1;
/// The context word's wake bit (slot 0).
pub(crate) const CTX_WAKE: i64 = 2;
/// Bit shift of the 62-bit invocation generation in slot 0.
pub(crate) const CTX_GEN_SHIFT: i64 = 2;
/// Mask of the 62-bit invocation generation.
pub(crate) const CTX_GEN_MASK: u64 = (1u64 << 62) - 1;

/// The context word of a run, `born` or not, reading standing values
/// stale or not (`wake`), carrying the kernel's invocation generation
/// (`run_gen`, non-zero on every live run).
pub(crate) fn ctx_word(born: bool, wake: bool, run_gen: u64) -> u64 {
    (born as u64 * CTX_BORN as u64)
        | (wake as u64 * CTX_WAKE as u64)
        | ((run_gen & CTX_GEN_MASK) << CTX_GEN_SHIFT)
}

impl KernelSig {
    /// The parameters in ABI order with their wire-slot offsets; every
    /// ABI site derives its layout from this, never its own order.
    pub fn abi_params(&self) -> impl Iterator<Item = AbiParamDesc<'_>> {
        self.params.iter().enumerate().map(|(i, p)| AbiParamDesc {
            name: &p.name,
            kind: &p.kind,
            wire_slot: CTX_WIRE_SLOTS + 2 * i,
            bind_id: p.bind_id,
        })
    }

    /// Total `u64` wire slots the dispatch packs and the wrapper unpacks:
    /// [`CTX_WIRE_SLOTS`] plus two per param.
    pub fn abi_wire_slots_total(&self) -> usize {
        CTX_WIRE_SLOTS + 2 * self.params.len()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        expr::ModPath,
        typ::{AbstractId, FnType, TVar, TypeRef},
    };
    use arcstr::literal;
    use proptest::prelude::*;
    use triomphe::Arc;

    fn i64_t() -> Type {
        Type::Primitive(Typ::I64.into())
    }

    /// Two nodes whose parts are variants of different tags over one
    /// payload allocation are two nodes.
    #[test]
    fn shallow_same_tells_apart_variants_over_one_payload() {
        let ts: GcSlice<Type> = GcSlice::from_iter([i64_t()]);
        let v = |tag| Type::Variant(tag, ts.clone(), Default::default());
        let a = Type::Tuple(GcSlice::from_iter([v(literal!("A"))]));
        let b = Type::Tuple(GcSlice::from_iter([v(literal!("B"))]));
        assert!(!shallow_same(&a, &b));
    }

    /// A type that shares its parts unfolds exponentially: one 40 levels
    /// of `(t, t)` has 2^40 leaves, past any kernel. The freeze refuses
    /// it at once instead of walking it as a tree.
    #[test]
    fn shared_type_refused_without_unfolding() {
        let mut t = i64_t();
        for _ in 0..40 {
            t = Type::Tuple(GcSlice::from_iter([t.clone(), t.clone()]));
        }
        assert_eq!(try_freeze_for_abi_normalized(&t), Err(FreezeError::Unsupported));
    }

    /// A deeply nested finite type freezes; only expansion identity, not
    /// structural depth, is cycle-checked.
    #[test]
    fn deep_finite_type_freezes() {
        let mut t = i64_t();
        for _ in 0..40 {
            t = Type::Array(Gc::new(t));
        }
        assert!(
            freeze_for_abi(&t).is_some(),
            "a 40-deep nested array is finite and should freeze"
        );
    }

    #[test]
    fn normalized_freeze_preserves_shared_cells() {
        let raw = Type::Set(GcSlice::from_iter([i64_t(), i64_t()]));
        let cell = TVar::named(literal!("payload"), raw.clone());
        let typ = Type::Variant(
            literal!("V"),
            GcSlice::from_iter([Type::TVar(cell.clone())]),
            WrittenAt::NOWHERE,
        );
        assert_eq!(
            freeze_for_abi_normalized(&typ),
            Some(Type::Variant(
                literal!("V"),
                GcSlice::from_iter([i64_t()]),
                WrittenAt::NOWHERE,
            ))
        );
        assert_eq!(Type::TVar(cell).deref_cloned(), Some(raw));
    }

    /// Freezing a union of composites reads whether the normalizer would
    /// collapse it without normalizing the cells its members bind.
    #[test]
    fn composite_union_freeze_preserves_shared_cells() {
        let raw = Type::Tuple(GcSlice::from_iter([Type::Set(GcSlice::from_iter([
            i64_t(),
            i64_t(),
        ]))]));
        let cell = TVar::named(literal!("payload"), raw.clone());
        let pair = Type::Tuple(GcSlice::from_iter([i64_t(), i64_t()]));
        let typ = Type::Set(GcSlice::from_iter([Type::TVar(cell.clone()), pair]));
        assert!(freeze_for_abi(&typ).is_some());
        assert_eq!(Type::TVar(cell).deref_cloned(), Some(raw));
    }

    /// The type `name` in an env holding `defs` at the root, each named
    /// `Name` or `Name<'a, ..>`.
    fn typed(defs: &[(String, String)], name: &str) -> (crate::env::Env, Type) {
        use crate::expr::{TypeDefBody, parser::parse_type};
        let mut env = crate::env::Env::default();
        for (name, body) in defs {
            let (name, params) = name.split_once('<').unwrap_or((name, ""));
            let params = params.trim_end_matches('>').split(',').map(str::trim);
            let params = params.filter(|p| !p.is_empty()).map(|p| {
                (TVar::empty_named(ArcStr::from(p.trim_start_matches('\''))), None)
            });
            env.deftype(
                &ModPath::root(),
                name,
                Arc::from_iter(params),
                &TypeDefBody::Alias(parse_type(body).unwrap()),
                true,
                None,
                Default::default(),
                Default::default(),
                Arc::new(Default::default()),
            )
            .unwrap();
        }
        env.seed_typedef_refs();
        let t = parse_type(name).unwrap().scope_refs(&ModPath::root());
        t.seed_refs(&env);
        (env, t)
    }

    /// A typedef DAG two wide (`A_i` and `B_i` each name `A_{i+1}` and
    /// `B_{i+1}`) freezes each definition once, not once per path.
    #[test]
    fn two_wide_typedef_dag_freezes_once_per_definition() {
        let depth = 22;
        let mut defs = vec![(format!("A{depth}"), "i64".to_string())];
        defs.push((format!("B{depth}"), "f64".into()));
        for i in 0..depth {
            let (a, b) = (format!("A{}", i + 1), format!("B{}", i + 1));
            defs.push((format!("A{i}"), format!("({a}, {b})")));
            defs.push((format!("B{i}"), format!("{{x: {a}, y: {b}}}")));
        }
        let (_env, t) = typed(&defs, "A0");
        let started = std::time::Instant::now();
        let frozen = freeze_for_abi(&t).expect("a finite typedef DAG freezes");
        assert!(started.elapsed() < std::time::Duration::from_secs(2));
        assert!(matches!(frozen, Type::Tuple(ref ts) if ts.len() == 2));
    }

    /// A ref's expansion is the same wherever it is met: over two types
    /// that name each other, `B` in `(A, B)` unrolls as `B` alone does,
    /// whichever site expanded `A` before it.
    #[test]
    fn expansion_is_the_same_wherever_the_ref_is_met() {
        let defs = [
            ("A".to_string(), "[`A, `X(B)]".to_string()),
            ("B".into(), "[`B, `Y(A)]".into()),
        ];
        let expanded = |root: &str| {
            let (env, t) = typed(&defs, root);
            crate::fusion::lowering::expand_refs(&t, &env)
        };
        let ab = expanded("(A, B)");
        let Type::Tuple(ab) = &ab else { panic!("a tuple") };
        let ba = expanded("(B, A)");
        let Type::Tuple(ba) = &ba else { panic!("a tuple") };
        assert_eq!(ab[0].to_string(), expanded("A").to_string());
        assert_eq!(ab[1].to_string(), expanded("B").to_string());
        assert_eq!(ba[0].to_string(), expanded("B").to_string());
        assert_eq!(ba[1].to_string(), expanded("A").to_string());
    }

    /// A ref named twice where no ref encloses it, `(T1, T1)` over
    /// `type T_i = [null, (T_{i+1}, T_{i+1})]`, freezes once too.
    #[test]
    fn typedef_chain_named_twice_at_the_top_freezes_once() {
        let depth = 22;
        let mut defs = vec![(format!("T{depth}"), "i64".to_string())];
        for i in 0..depth {
            defs.push((format!("T{i}"), format!("[null, (T{}, T{})]", i + 1, i + 1)));
        }
        let (_env, t) = typed(&defs, "(T1, T1)");
        let started = std::time::Instant::now();
        assert!(freeze_for_abi_normalized(&t).is_some());
        assert!(started.elapsed() < std::time::Duration::from_secs(2));
    }

    /// Layers of two definitions each naming both of the layer below,
    /// over `X<'y>`, which names the first layer again at `<'y, 'y>`: `X`
    /// recurs inside its own expansion and meets none of the refs above
    /// it, so each application freezes once, not once per path.
    #[test]
    fn layers_over_a_recursive_definition_freeze_each_application_once() {
        let m = 8;
        let mut defs = vec![(
            "X<'y>".to_string(),
            "[`X('y), `XA(A1<'y, 'y>), `XB(B1<'y, 'y>), null]".to_string(),
        )];
        for i in 1..=m {
            for n in ["A", "B"] {
                let below = match i < m {
                    true => format!(
                        "`{n}{i}a(A{j}<'x, 'y>), `{n}{i}b(B{j}<'x, 'y>)",
                        j = i + 1
                    ),
                    false => format!("`{n}{i}x(X<'y>)"),
                };
                defs.push((
                    format!("{n}{i}<'x, 'y>"),
                    format!("[`{n}{i}('x), {below}, null]"),
                ));
            }
        }
        let (_env, t) = typed(&defs, "A1<null, i64>");
        EXPANSIONS.with(|c| c.set(0));
        assert!(freeze_for_abi_normalized(&t).is_some());
        let expansions = EXPANSIONS.with(|c| c.get());
        assert!(expansions <= 4 * m + 1, "{expansions} expansions over {m} layers");
    }

    /// A ref freezes again where the refs open among those its walk met
    /// differ: `C` under `B` holds `B` as a leaf where `C` at the root
    /// expands it, and `A` at the root expands `B` where under `B` it
    /// holds the leaf.
    #[test]
    fn a_ref_freezes_by_the_open_refs_it_meets() {
        let defs = [
            ("A".to_string(), "[`A, `X(B)]".to_string()),
            ("B".into(), "[`B, `Y(A), `Z(C)]".into()),
            ("C".into(), "[`C, `W(A)]".into()),
        ];
        let b = "[`B, `Y([`A, `X(B)]), `Z([`C, `W([`A, `X(B)])])]";
        for (root, frozen) in [
            ("(B, C)", format!("({b}, [`C, `W([`A, `X([`B, `Y(A), `Z(C)])])])")),
            ("(A, B)", format!("([`A, `X([`B, `Y(A), `Z([`C, `W(A)])])], {b})")),
        ] {
            let (_env, t) = typed(&defs, root);
            let f = freeze_for_abi_normalized(&t).expect("a recursive typedef freezes");
            assert_eq!(f.to_string(), frozen, "{root}");
        }
    }

    /// `L<i> = [L<i-1>, M<i-1>]` and `M<i> = [M<i-1>, L<i-1>]` to `L<n>`,
    /// over `L0` and `M0`, each name taking the parameters `params`.
    fn union_dag(n: usize, params: &str, l0: &str, m0: &str) -> Vec<(String, String)> {
        let mut defs = vec![(format!("L0{params}"), l0.into())];
        defs.push((format!("M0{params}"), m0.into()));
        for i in 1..=n {
            let (l, m) = (format!("L{}{params}", i - 1), format!("M{}{params}", i - 1));
            defs.push((format!("L{i}{params}"), format!("[{l}, {m}]")));
            defs.push((format!("M{i}{params}"), format!("[{m}, {l}]")));
        }
        defs
    }

    /// Classifying and freezing a DAG of named unions expands each name
    /// applied to each parameter list a bounded number of times: walked
    /// as a tree, `L<n>` is 2^n paths.
    #[test]
    fn a_dag_of_named_unions_classifies_and_freezes_once_per_name() {
        let freezes = |t: &Type, flat: &str| {
            let (_env, flat) = typed(&[], flat);
            freeze_for_abi_normalized(t) == freeze_for_abi_normalized(&flat)
        };
        for n in [4, 8, 16, 32] {
            for (params, l0, m0, t, flat) in [
                ("", "[i64, string]", "[string, i64]", "L{n}", "[i64, string]"),
                (
                    "",
                    "[i64, Array<i64>]",
                    "[Array<i64>, i64]",
                    "L{n}",
                    "[i64, Array<i64>]",
                ),
                ("", "[`A, `B]", "[`B, `A]", "L{n}", "[`A, `B]"),
                (
                    "<'a>",
                    "['a, string]",
                    "[string, 'a]",
                    "[L{n}<i64>, L{n}<bool>]",
                    "[i64, bool, string]",
                ),
                (
                    "<'a>",
                    "['a, string]",
                    "[string, 'a]",
                    "[L{n}<i64>, M{n}<Array<i64>>]",
                    "[i64, string, Array<i64>]",
                ),
            ] {
                let t = t.replace("{n}", &n.to_string());
                let (_env, typ) = typed(&union_dag(n, params, l0, m0), &t);
                EXPANSIONS.with(|c| c.set(0));
                assert_eq!(abi_kind(&typ), Some(AbiKind::Value), "{t} over {l0}");
                let classified = EXPANSIONS.with(|c| c.replace(0));
                assert!(freezes(&typ, flat), "{t} over {l0} freezes as {flat}");
                let frozen = EXPANSIONS.with(|c| c.get());
                assert!(
                    classified <= 8 * n + 8 && frozen <= 8 * n + 8,
                    "{t} over {l0}: {classified} expansions to classify, {frozen} to freeze"
                );
            }
        }
    }

    /// Deeply nested applications of a single generic alias (`W<W<...<i64>...>>`)
    /// all share one `(scope, name, arity)` and must classify, freeze, and
    /// `expand_refs` without superlinear `TypeRef::eq` blowup.
    #[test]
    fn deeply_nested_generic_alias_expands_classifies_and_freezes_linearly() {
        const N: usize = 400;
        let defs = [("W<'a>".to_string(), "'a".to_string())];
        let mut expr = String::with_capacity(N * 3 + 3);
        for _ in 0..N {
            expr.push_str("W<");
        }
        expr.push_str("i64");
        for _ in 0..N {
            expr.push('>');
        }
        let (env, typ) = typed(&defs, &expr);
        EXPANSIONS.with(|c| c.set(0));
        assert_eq!(abi_kind(&typ), Some(AbiKind::Scalar(PrimType::I64)));
        let classified = EXPANSIONS.with(|c| c.replace(0));
        assert_eq!(freeze_for_abi_normalized(&typ), Some(i64_t()));
        let frozen = EXPANSIONS.with(|c| c.get());
        assert_eq!(classified, N);
        assert_eq!(frozen, N);
        assert_eq!(crate::fusion::lowering::expand_refs(&typ, &env), i64_t());

        // Equal TypeRefs to the same definition at distinct allocations produce
        // identical `TypeFp` fingerprints, while distinct definitions with the
        // same name produce distinct fingerprints.
        let (_, pair) = typed(&defs, "(W<W<i64>>, W<W<i64>>)");
        let Type::Tuple(elts) = &pair else { unreachable!() };
        let (Type::Ref(ra), Type::Ref(rb)) = (&elts[0], &elts[1]) else { unreachable!() };
        assert!(!Gc::ptr_eq(ra, rb));
        assert!(Type::eq_with_defs(&elts[0], &elts[1]));
        let mut fp = TypeFp::default();
        assert_eq!(fp.fp_ref(ra), fp.fp_ref(rb));
        assert!(fp.fp_ref(ra).1);

        let (_, other) = typed(&defs, "W<W<i64>>");
        let Type::Ref(rc) = &other else { unreachable!() };
        assert!(!Type::eq_with_defs(&elts[0], &other));
        assert_ne!(fp.fp_ref(ra).0, fp.fp_ref(rc).0);

        let open_leaf = TVar::empty_named(literal!("a"));
        let alias_open = TVar::named(literal!("b"), Type::TVar(open_leaf.clone()));
        let r_open1 = Gc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from(["W"]),
            GcSlice::from_iter([Type::TVar(open_leaf)]),
        ));
        let r_open2 = Gc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from(["W"]),
            GcSlice::from_iter([Type::TVar(alias_open)]),
        ));
        assert_eq!(r_open1, r_open2);
        assert_eq!(fp.fp_ref(&r_open1), fp.fp_ref(&r_open2));
        assert!(!fp.fp_ref(&r_open1).1);
    }

    /// A union naming union typedefs freezes as the flat union written out.
    #[test]
    fn union_of_named_unions_freezes_flat() {
        let defs = [
            ("L".to_string(), "[`A, `X]".to_string()),
            ("M".into(), "[`B, `Y]".into()),
            ("K".into(), "[`A, i64]".into()),
            ("P".into(), "[`N(i64), `Z]".into()),
            ("T".into(), "[`Nil, `Cons(i64, T)]".into()),
        ];
        for (named, flat) in [
            ("[L, `Y]", "[`A, `X, `Y]"),
            ("[L, M]", "[`A, `B, `X, `Y]"),
            ("[L, `A]", "[`A, `X]"),
            ("[K, string]", "[`A, i64, string]"),
            ("[P, `S(string)]", "[`N(i64), `S(string), `Z]"),
            ("Array<[L, M]>", "Array<[`A, `B, `X, `Y]>"),
        ] {
            let (_env, named_t) = typed(&defs, named);
            let (_env, flat_t) = typed(&defs, flat);
            let frozen = freeze_for_abi_normalized(&named_t);
            assert!(frozen.is_some(), "{named} freezes");
            assert_eq!(frozen, freeze_for_abi_normalized(&flat_t), "{named} as {flat}");
        }
        let (_env, t) = typed(&defs, "[T, `Y]");
        let frozen = freeze_for_abi_normalized(&t).expect("[T, `Y] freezes");
        assert!(
            matches!(&frozen, Type::Set(ms) if ms.len() == 3),
            "[T, `Y] freezes as three members: {frozen}"
        );
    }

    #[test]
    fn constructor_union_normalizes() {
        let typ = Type::App(
            Gc::new(Type::Set(GcSlice::from_iter([Type::Hole, Type::Hole]))),
            Gc::new(i64_t()),
        );
        assert_eq!(freeze_for_abi(&typ), Some(i64_t()));
        assert_eq!(freeze_for_abi_normalized(&typ), Some(i64_t()));
    }

    /// A constructor union one of whose members is a cell bound to the
    /// hole freezes as its normalized form, the union collapsed to the hole.
    #[test]
    fn constructor_union_with_hole_cell_normalizes() {
        let arg = abstract_type(GcSlice::from_iter([]));
        let typ = Type::App(
            Gc::new(Type::Set(GcSlice::from_iter([
                Type::Hole,
                Type::TVar(TVar::named(literal!("a"), Type::Hole)),
            ]))),
            Gc::new(arg.clone()),
        );
        assert_eq!(freeze_for_abi(&typ.resolve_tvars().normalize()), Some(arg.clone()));
        assert_eq!(freeze_for_abi_normalized(&typ), Some(arg));
    }

    fn unresolved_ref(params: GcSlice<Type>) -> Type {
        Type::Ref(Gc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from(["T"]),
            params,
        )))
    }

    fn abstract_type(params: GcSlice<Type>) -> Type {
        Type::Abstract { id: AbstractId::of(&ModPath::root(), "A"), params }
    }

    fn abi_types() -> impl Strategy<Value = Type> {
        prop_oneof![
            Just(unresolved_ref(GcSlice::from_iter([]))),
            Just(abstract_type(GcSlice::from_iter([]))),
            Just(i64_t()),
            Just(Type::Primitive((Typ::I64 | Typ::Null).into())),
            Just(Type::Primitive(Typ::Null.into())),
            Just(Type::Primitive(Typ::String.into())),
            Just(Type::Any),
            Just(Type::Bottom),
            Just(Type::Hole),
            Just(Type::empty_tvar()),
            Just(Type::Fn(Gc::new(FnType::default()))),
        ]
        .prop_recursive(4, 64, 4, |inner| {
            prop_oneof![
                inner.clone().prop_map(|t| Type::Array(Gc::new(t))),
                inner.clone().prop_map(|t| Type::ByRef(
                    crate::typ::Mutability::Shared,
                    Gc::new(t)
                )),
                inner.clone().prop_map(|t| Type::Error(Gc::new(t))),
                inner.clone().prop_map(|t| Type::TVar(TVar::named(literal!("a"), t))),
                inner.clone().prop_map(|t| unresolved_ref(GcSlice::from_iter([t]))),
                inner.clone().prop_map(|t| abstract_type(GcSlice::from_iter([t]))),
                inner.clone().prop_map(|t| {
                    Type::Struct(GcSlice::from_iter([(
                        literal!("f"),
                        t,
                        WrittenAt::NOWHERE,
                    )]))
                }),
                inner.clone().prop_map(|t| {
                    Type::Variant(
                        literal!("V"),
                        GcSlice::from_iter([t]),
                        WrittenAt::NOWHERE,
                    )
                }),
                (inner.clone(), inner.clone()).prop_map(|(a, b)| { Type::map(a, b) }),
                (inner.clone(), inner.clone())
                    .prop_map(|(a, b)| Type::Tuple(GcSlice::from_iter([a, b]))),
                (inner.clone(), inner.clone())
                    .prop_map(|(a, b)| Type::App(Gc::new(a), Gc::new(b))),
                proptest::collection::vec(inner, 0..4)
                    .prop_map(|ts| Type::Set(GcSlice::from_iter(ts))),
            ]
        })
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(512))]
        #[test]
        fn selective_retry_matches_unconditional_retry(typ in abi_types()) {
            let expected = freeze_for_abi(&typ).or_else(|| {
                freeze_for_abi(&typ.resolve_tvars().normalize())
            });
            prop_assert_eq!(freeze_for_abi_normalized(&typ), expected);
        }
    }

    /// A union nested past any thread's stack folds to its primitives:
    /// the depth of a chain of union typedefs is the program's.
    #[test]
    fn deep_union_folds_without_overflow() {
        let mut levels = vec![i64_t()];
        for _ in 0..200_000 {
            let inner = levels.last().unwrap().clone();
            levels.push(Type::Set(GcSlice::from_iter([
                inner,
                Type::Primitive(Typ::I32.into()),
            ])));
        }
        let members =
            [levels.last().unwrap().clone(), Type::Primitive(Typ::String.into())];
        let want = Type::Primitive(Typ::I64 | Typ::I32 | Typ::String);
        assert_eq!(primitive_union(&members, &mut Folds::default()), Some(want));
        drop(members);
        // outermost first, so no drop recurses
        while levels.pop().is_some() {}
    }

    #[test]
    fn same_named_distinct_typedefs_do_not_collide_in_abi_caches() {
        let mut env = crate::env::Env::default();
        let root = ModPath::root();
        let a = ModPath::from(["a"]);
        let b = ModPath::from(["b"]);
        let pos = crate::SourcePosition::default();
        let ori = Arc::new(crate::expr::Origin::default());
        let _ = env
            .deftype(
                &a,
                "T",
                Arc::from_iter([]),
                &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::String.into())),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let _ = env
            .deftype(
                &b,
                "T",
                Arc::from_iter([]),
                &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::I64.into())),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let id_p = TVar::empty_named(literal!("a"));
        let _ = env
            .deftype(
                &root,
                "Id",
                Arc::from_iter([(id_p.clone(), None)]),
                &crate::expr::TypeDefBody::Alias(Type::TVar(id_p)),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let mk_imp = |scope: &ModPath| crate::env::ImportEntry {
            scope: scope.clone(),
            name: "T".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: Arc::new(std::sync::atomic::AtomicBool::new(false)),
        };
        env.import(&root, "T", mk_imp(&a), true).unwrap();
        let id_str = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Id"]),
            GcSlice::from_iter([Type::Ref(Gc::new(TypeRef::synthetic(
                root.clone(),
                ModPath::from(["T"]),
                GcSlice::from_iter([]),
            )))]),
        )));
        id_str.seed_refs(&env);
        env.import(&root, "T", mk_imp(&b), true).unwrap();
        let id_i64 = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Id"]),
            GcSlice::from_iter([Type::Ref(Gc::new(TypeRef::synthetic(
                root,
                ModPath::from(["T"]),
                GcSlice::from_iter([]),
            )))]),
        )));
        id_i64.seed_refs(&env);

        let union = Type::Set(GcSlice::from_iter([id_str.clone(), id_i64.clone()]));
        assert_eq!(
            primitive_union(&[id_str.clone(), id_i64.clone()], &mut Folds::default()),
            Some(Type::Primitive(Typ::String | Typ::I64))
        );
        assert_eq!(abi_kind(&union), Some(AbiKind::Value));
        let frozen = freeze_for_abi_normalized(&union).unwrap();
        assert_eq!(frozen, Type::Primitive(Typ::String | Typ::I64));
        assert_ne!(
            ParamKind::Value { typ: id_str.clone() },
            ParamKind::Value { typ: id_i64.clone() }
        );
        assert_eq!(
            crate::fusion::lowering::expand_refs(&union, &env),
            Type::Set(GcSlice::from_iter([
                Type::Primitive(Typ::String.into()),
                Type::Primitive(Typ::I64.into()),
            ]))
        );
    }
}

/// A self block's layout is an image object: the callers that copied a
/// callee's blocks share its layouts, a DAG the image keeps one.
impl PackTrait for SelfBlock {
    fn encoded_len(&self) -> usize {
        let SelfBlock { rel, stamp, layout } = self;
        rel.encoded_len()
            + stamp.encoded_len()
            + crate::image::object_len(
                &(Arc::as_ptr(layout) as usize),
                |k| (*k, layout.clone()),
                |e| &mut e.ext::<crate::image::Compiled>().layouts,
            )
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let SelfBlock { rel, stamp, layout } = self;
        rel.encode(buf)?;
        stamp.encode(buf)?;
        crate::image::object_encode(
            &(Arc::as_ptr(layout) as usize),
            |k| (*k, layout.clone()),
            |e| &mut e.ext::<crate::image::Compiled>().layouts,
            buf,
            |buf| {
                crate::stack::ensure_sufficient(|| {
                    let ActivationLayout { words, slots, slot_roots, anchors, nested } =
                        &**layout;
                    words.encode(buf)?;
                    crate::image::slice_encode(slots, buf)?;
                    crate::image::slice_encode(slot_roots, buf)?;
                    crate::image::slice_encode(anchors, buf)?;
                    crate::image::slice_encode(nested, buf)
                })
            },
        )
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let rel = u32::decode(buf)?;
        let stamp = Option::<u32>::decode(buf)?;
        Ok(SelfBlock { rel, stamp, layout: activation_layout_decode(buf)? })
    }
}

fn activation_layout_decode(
    buf: &mut impl Buf,
) -> Result<Arc<ActivationLayout>, PackError> {
    graphix_types::image::with_decode_depth(|| {
        crate::image::foreign_decode(
            buf,
            |buf| {
                crate::stack::ensure_sufficient(|| {
                    let words = u32::decode(buf)?;
                    if (words as usize) > MAX_STATE_WORDS {
                        return Err(PackError::InvalidFormat);
                    }
                    let slots: Vec<u32> = PackTrait::decode(buf)?;
                    let slot_roots: Vec<SlotRoots> = PackTrait::decode(buf)?;
                    let anchors: Vec<SiteAnchor> = PackTrait::decode(buf)?;
                    let nested: Vec<SelfBlock> = PackTrait::decode(buf)?;
                    Ok(Arc::new(ActivationLayout {
                        words,
                        slots: slots.into(),
                        slot_roots: slot_roots.into(),
                        anchors: anchors.into(),
                        nested: nested.into(),
                    }))
                })
            },
            |b| activation_layout_decode(b),
        )
    })
}

impl PackTrait for SiteAnchor {
    fn encoded_len(&self) -> usize {
        let SiteAnchor { rel, own_levels, stamp, leaf } = self;
        rel.encoded_len()
            + own_levels.encoded_len()
            + stamp.encoded_len()
            + 1
            + leaf.as_ref().map_or(0, site_leaf_len)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let SiteAnchor { rel, own_levels, stamp, leaf } = self;
        rel.encode(buf)?;
        own_levels.encode(buf)?;
        stamp.encode(buf)?;
        match leaf {
            None => Ok(buf.put_u8(0)),
            Some(l) => {
                buf.put_u8(1);
                site_leaf_encode(l, buf)
            }
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let rel = u32::decode(buf)?;
        let own_levels = u32::decode(buf)?;
        let stamp = Option::<u32>::decode(buf)?;
        let leaf = match u8::decode(buf)? {
            0 => None,
            1 => Some(site_leaf_decode(buf)?),
            _ => return Err(PackError::UnknownTag),
        };
        Ok(SiteAnchor { rel, own_levels, stamp, leaf })
    }
}

/// A slot-chain leaf is an image object: the anchors that own it and
/// the code that names it share one.
pub(crate) fn site_leaf_len(l: &Arc<SiteLeaf>) -> usize {
    crate::image::object_len(
        &(Arc::as_ptr(l) as usize),
        |k| (*k, l.clone()),
        |e| &mut e.ext::<crate::image::Compiled>().site_leaves,
    )
}

pub(crate) fn site_leaf_encode(
    l: &Arc<SiteLeaf>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    crate::image::object_encode(
        &(Arc::as_ptr(l) as usize),
        |k| (*k, l.clone()),
        |e| &mut e.ext::<crate::image::Compiled>().site_leaves,
        buf,
        |buf| {
            l.stride.encode(buf)?;
            crate::image::slice_encode(&l.anchors, buf)?;
            crate::image::slice_encode(&l.self_blocks, buf)?;
            l.key.encode(buf)
        },
    )
}

pub(crate) fn site_leaf_decode(buf: &mut impl Buf) -> Result<Arc<SiteLeaf>, PackError> {
    graphix_types::image::with_decode_depth(|| {
        crate::image::foreign_decode(
            buf,
            |buf| {
                crate::stack::ensure_sufficient(|| {
                    let stride = u32::decode(buf)?;
                    if stride == 0 || (stride as usize) > MAX_STATE_WORDS {
                        return Err(PackError::InvalidFormat);
                    }
                    let anchors: Vec<SiteAnchor> = PackTrait::decode(buf)?;
                    let self_blocks: Vec<SelfBlock> = PackTrait::decode(buf)?;
                    let key = Option::<u32>::decode(buf)?;
                    Ok(Arc::new(SiteLeaf {
                        stride,
                        anchors: anchors.into(),
                        self_blocks: self_blocks.into(),
                        key,
                    }))
                })
            },
            |b| site_leaf_decode(b),
        )
    })
}

/// A kernel signature is an image object shared by the node that
/// dispatches it and the records of its bodies.
pub(crate) fn kernel_sig_encode(
    k: &Arc<KernelSig>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    use std::sync::atomic::Ordering::Relaxed;
    crate::image::object_encode(
        &(Arc::as_ptr(k) as usize),
        |_| (Arc::as_ptr(k) as usize, k.clone()),
        |e| &mut e.ext::<crate::image::Compiled>().kernel_sigs,
        buf,
        |buf| {
            k.fn_name.encode(buf)?;
            k.params.encode(buf)?;
            k.return_type.encode(buf)?;
            k.has_tail_loop.encode(buf)?;
            k.skipped_args.encode(buf)?;
            k.tail_invariant.encode(buf)?;
            Ok(netidx_core::pack::encode_varint(k.site_block_words.load(Relaxed), buf))
        },
    )
}

pub(crate) fn kernel_sig_decode(buf: &mut impl Buf) -> Result<Arc<KernelSig>, PackError> {
    use std::sync::atomic::AtomicU64;
    crate::image::foreign_decode(
        buf,
        |buf| {
            let fn_name = ArcStr::decode(buf)?;
            let params = Vec::<KernelParam>::decode(buf)?;
            let return_type = Type::decode(buf)?;
            let has_tail_loop = bool::decode(buf)?;
            let skipped_args = Vec::<u32>::decode(buf)?;
            let tail_invariant = Vec::<u32>::decode(buf)?;
            let site_block_words = netidx_core::pack::decode_varint(buf)?;
            if site_block_words > MAX_STATE_WORDS as u64 {
                return Err(PackError::InvalidFormat);
            }
            Ok(Arc::new(KernelSig {
                fn_name,
                params,
                return_type,
                has_tail_loop,
                skipped_args,
                tail_invariant,
                site_block_words: AtomicU64::new(site_block_words),
            }))
        },
        |b| kernel_sig_decode(b),
    )
}
