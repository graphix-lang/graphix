use super::{
    Bound, FnType, Lazy, Mutability, PinnedNodeMap, RefTarget, Resolution, Type, TypeRef,
};
use crate::{TypArc, TypSlice, env::Env, stack::ensure_sufficient};
use ahash::{AHashMap, AHashSet};
use poolshark::local::LPooled;
use std::{
    cmp::Ordering,
    hash::{Hash, Hasher},
    sync,
};
use triomphe::Arc;

/// Lazy DAG memoization for structural hashing across shared `Type`/`TypSlice`/`TVar`
/// nodes, allocating nothing for small types (below `EAGER` steps) and staying linear on
/// shared DAGs.
pub(crate) struct HashMemo {
    steps: u32,
    types: Lazy<AHashMap<usize, u64>>,
    slices: Lazy<AHashMap<usize, u64>>,
}

impl HashMemo {
    const EAGER: u32 = 16;

    pub(crate) fn new() -> Self {
        Self { steps: 0, types: Lazy::new(), slices: Lazy::new() }
    }

    pub(crate) fn get_type(&mut self, addr: usize) -> Option<u64> {
        if self.steps < Self::EAGER {
            self.steps += 1;
            return None;
        }
        self.types.get().and_then(|m| m.get(&addr).copied())
    }

    pub(crate) fn insert_type(&mut self, addr: usize, h: u64) {
        if self.steps >= Self::EAGER {
            self.types.get_mut().insert(addr, h);
        }
    }

    pub(crate) fn hasher() -> ahash::AHasher {
        use std::hash::BuildHasher;
        ahash::RandomState::with_seeds(
            0x5157_9e37_79b9_7f4a,
            0x243f_6a88_85a3_08d3,
            0x1319_8a2e_0370_7344,
            0xa409_3822_299f_31d0,
        )
        .build_hasher()
    }

    fn gc_type<R: RefCmp>(&mut self, t: &TypArc<Type>, rc: R) -> u64 {
        let addr = TypArc::as_ptr(t).addr();
        if let Some(h) = self.get_type(addr) {
            return h;
        }
        let h = t.structural_hash(rc, self);
        self.insert_type(addr, h);
        h
    }

    pub(crate) fn slice_hash<R: RefCmp>(&mut self, ts: &TypSlice<Type>, rc: R) -> u64 {
        if ts.is_empty() {
            let mut h = Self::hasher();
            0usize.hash(&mut h);
            return h.finish();
        }
        let addr = (**ts).as_ptr().addr();
        if self.steps < Self::EAGER {
            self.steps += 1;
        } else if let Some(&h) = self.slices.get().and_then(|m| m.get(&addr)) {
            return h;
        }
        let mut h = Self::hasher();
        ts.len().hash(&mut h);
        for t in ts.iter() {
            t.structural_hash(rc, self).hash(&mut h);
        }
        let out = h.finish();
        if self.steps >= Self::EAGER {
            self.slices.get_mut().insert(addr, out);
        }
        out
    }
}

/// Lazy DAG memoization for `eq_with` and `cmp_with`, allocating nothing for
/// small types (below `EAGER` steps) and staying linear on shared DAGs.
pub(crate) struct CmpMemo {
    steps: u32,
    seen: Option<LPooled<AHashSet<(usize, usize)>>>,
    pinned: Lazy<Vec<Type>>,
}

impl CmpMemo {
    const EAGER: u32 = 32;

    pub(crate) fn new() -> Self {
        Self { steps: 0, seen: None, pinned: Lazy::new() }
    }

    pub(crate) fn hit(&mut self, a: usize, b: usize) -> bool {
        if self.steps < Self::EAGER {
            self.steps += 1;
            return false;
        }
        self.seen.as_ref().is_some_and(|s| s.contains(&(a, b)))
    }

    pub(crate) fn mark(&mut self, a: usize, b: usize) {
        if self.steps >= Self::EAGER {
            self.seen.get_or_insert_with(LPooled::take).insert((a, b));
        }
    }

    pub(crate) fn keep_constraints(&mut self, mut c: LPooled<Vec<(Type, Type)>>) {
        if self.seen.is_some() {
            let pinned = self.pinned.get_mut();
            for (tv, t) in c.drain(..) {
                pinned.push(tv);
                pinned.push(t);
            }
        }
    }
}

/// How [`TypeRef`]s compare and hash during `Type`/`FnType`/`TVar` operations.
pub(crate) trait RefCmp: Copy {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool;
    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering;
    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64;
}

#[derive(Clone, Copy)]
pub(crate) struct LexicalRef;

impl RefCmp for LexicalRef {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool {
        a.scope == b.scope
            && a.name == b.name
            && Type::slice_eq_with_memo(&a.params, &b.params, self, memo)
    }

    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering {
        a.scope
            .cmp(&b.scope)
            .then_with(|| a.name.cmp(&b.name))
            .then_with(|| Type::slice_cmp_with_memo(&a.params, &b.params, self, memo))
    }

    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        r.scope.hash(&mut h);
        r.name.hash(&mut h);
        memo.slice_hash(&r.params, self).hash(&mut h);
        h.finish()
    }
}

#[derive(Clone, Copy)]
pub(crate) struct FilledRef;

impl RefCmp for FilledRef {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool {
        let same_target = match (a.target(), b.target()) {
            (RefTarget::Def(d0), RefTarget::Def(d1)) => d0 == d1,
            (RefTarget::Trait(t0), RefTarget::Trait(t1)) => t0 == t1,
            (RefTarget::Open, RefTarget::Open) => a.scope == b.scope && a.name == b.name,
            _ => false,
        };
        same_target && Type::slice_eq_with_memo(&a.params, &b.params, self, memo)
    }

    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering {
        let ta = a.target();
        let tb = b.target();
        ta.cmp(&tb)
            .then_with(|| match (ta, tb) {
                (RefTarget::Open, RefTarget::Open) => {
                    a.scope.cmp(&b.scope).then_with(|| a.name.cmp(&b.name))
                }
                _ => Ordering::Equal,
            })
            .then_with(|| Type::slice_cmp_with_memo(&a.params, &b.params, self, memo))
    }

    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        let t = r.target();
        t.hash(&mut h);
        if matches!(t, RefTarget::Open) {
            r.scope.hash(&mut h);
            r.name.hash(&mut h);
        }
        memo.slice_hash(&r.params, self).hash(&mut h);
        h.finish()
    }
}

#[derive(Clone, Copy)]
pub(crate) struct PeekRef<'a>(pub(crate) &'a Env);

impl RefCmp for PeekRef<'_> {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool {
        let same_target =
            match (a.peek_target_id(Some(self.0)), b.peek_target_id(Some(self.0))) {
                (RefTarget::Def(d0), RefTarget::Def(d1)) => d0 == d1,
                (RefTarget::Trait(t0), RefTarget::Trait(t1)) => t0 == t1,
                (RefTarget::Open, RefTarget::Open) => {
                    a.scope == b.scope && a.name == b.name
                }
                _ => false,
            };
        same_target && Type::slice_eq_with_memo(&a.params, &b.params, self, memo)
    }

    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering {
        let ta = a.peek_target_id(Some(self.0));
        let tb = b.peek_target_id(Some(self.0));
        ta.cmp(&tb)
            .then_with(|| match (ta, tb) {
                (RefTarget::Open, RefTarget::Open) => {
                    a.scope.cmp(&b.scope).then_with(|| a.name.cmp(&b.name))
                }
                _ => Ordering::Equal,
            })
            .then_with(|| Type::slice_cmp_with_memo(&a.params, &b.params, self, memo))
    }

    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        let t = r.peek_target_id(Some(self.0));
        t.hash(&mut h);
        if matches!(t, RefTarget::Open) {
            r.scope.hash(&mut h);
            r.name.hash(&mut h);
        }
        memo.slice_hash(&r.params, self).hash(&mut h);
        h.finish()
    }
}

/// copy-on-write walks share aggressively). Exhaustive on `self` so a
/// new variant fails to compile.
impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        self.eq_with(other, LexicalRef)
    }
}

impl Eq for Type {}

impl Type {
    pub(crate) fn eq_with<R: RefCmp>(&self, other: &Self, rc: R) -> bool {
        self.eq_with_memo(other, rc, &mut CmpMemo::new())
    }

    pub(crate) fn eq_with_memo<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> bool {
        match (self, other) {
            (Type::Bottom, _) => matches!(other, Type::Bottom),
            (Type::Any, _) => matches!(other, Type::Any),
            (Type::Hole, _) => matches!(other, Type::Hole),
            (Type::Bound(Bound::Concrete), _) => {
                matches!(other, Type::Bound(Bound::Concrete))
            }
            (Type::Bound(Bound::Data), _) => matches!(other, Type::Bound(Bound::Data)),
            (Type::Bound(Bound::Function), _) => {
                matches!(other, Type::Bound(Bound::Function))
            }
            (Type::Bound(Bound::Singleton), _) => {
                matches!(other, Type::Bound(Bound::Singleton))
            }
            (Type::Bound(Bound::OneNumber), _) => {
                matches!(other, Type::Bound(Bound::OneNumber))
            }
            (Type::Bound(Bound::NoError), _) => {
                matches!(other, Type::Bound(Bound::NoError))
            }
            (Type::Bound(Bound::NoFun), _) => {
                matches!(other, Type::Bound(Bound::NoFun))
            }
            (Type::Bound(Bound::Discernible), _) => {
                matches!(other, Type::Bound(Bound::Discernible))
            }
            (Type::Bound(Bound::Ordered), _) => {
                matches!(other, Type::Bound(Bound::Ordered))
            }
            (Type::Bound(Bound::PackData), _) => {
                matches!(other, Type::Bound(Bound::PackData))
            }
            (Type::Bound(Bound::JsonData), _) => {
                matches!(other, Type::Bound(Bound::JsonData))
            }
            (Type::Bound(Bound::TomlData), _) => {
                matches!(other, Type::Bound(Bound::TomlData))
            }
            (Type::Primitive(a), _) => matches!(other, Type::Primitive(b) if a == b),
            (Type::Param(a), _) => matches!(other, Type::Param(b) if a == b),
            (Type::Rigid(a), _) => matches!(other, Type::Rigid(b) if a == b),
            (Type::Scheme(_), _) => matches!(other, Type::Scheme(_)),
            (Type::Settled(a), _) => matches!(other, Type::Settled(b) if a.id == b.id),
            (Type::Local(a), _) => matches!(other, Type::Local(b) if a == b),
            _ => ensure_sufficient(|| self.eq_composite_with(other, rc, memo)),
        }
    }

    pub(crate) fn slice_eq_with<R: RefCmp>(
        a: &TypSlice<Type>,
        b: &TypSlice<Type>,
        rc: R,
    ) -> bool {
        Self::slice_eq_with_memo(a, b, rc, &mut CmpMemo::new())
    }

    pub(crate) fn slice_eq_with_memo<R: RefCmp>(
        a: &TypSlice<Type>,
        b: &TypSlice<Type>,
        rc: R,
        memo: &mut CmpMemo,
    ) -> bool {
        if TypSlice::ptr_eq(a, b) {
            return true;
        }
        if a.len() != b.len() {
            return false;
        }
        if a.is_empty() {
            return true;
        }
        let (pa, pb) = ((**a).as_ptr().addr(), (**b).as_ptr().addr());
        if memo.hit(pa, pb) {
            return true;
        }
        let eq = a.iter().zip(b.iter()).all(|(x, y)| x.eq_with_memo(y, rc, memo));
        if eq {
            memo.mark(pa, pb);
        }
        eq
    }

    pub(crate) fn slice_cmp_with<R: RefCmp>(
        a: &TypSlice<Type>,
        b: &TypSlice<Type>,
        rc: R,
    ) -> Ordering {
        Self::slice_cmp_with_memo(a, b, rc, &mut CmpMemo::new())
    }

    pub(crate) fn slice_cmp_with_memo<R: RefCmp>(
        a: &TypSlice<Type>,
        b: &TypSlice<Type>,
        rc: R,
        memo: &mut CmpMemo,
    ) -> Ordering {
        if TypSlice::ptr_eq(a, b) {
            return Ordering::Equal;
        }
        let same_len_nonempty = !a.is_empty() && a.len() == b.len();
        let (pa, pb) = if same_len_nonempty {
            ((**a).as_ptr().addr(), (**b).as_ptr().addr())
        } else {
            (0, 0)
        };
        if same_len_nonempty && memo.hit(pa, pb) {
            return Ordering::Equal;
        }
        for (x, y) in a.iter().zip(b.iter()) {
            let ord = x.cmp_with_memo(y, rc, memo);
            if ord != Ordering::Equal {
                return ord;
            }
        }
        let ord = a.len().cmp(&b.len());
        if same_len_nonempty && ord == Ordering::Equal {
            memo.mark(pa, pb);
        }
        ord
    }

    pub(crate) fn slice_hash_with<H: Hasher, R: RefCmp>(
        ts: &TypSlice<Type>,
        state: &mut H,
        rc: R,
    ) {
        let mut memo = HashMemo::new();
        memo.slice_hash(ts, rc).hash(state);
    }

    fn eq_composite_with<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> bool {
        let mut one_eq = |a: &TypArc<Type>, b: &TypArc<Type>| {
            if TypArc::ptr_eq(a, b) {
                return true;
            }
            let (pa, pb) = (TypArc::as_ptr(a).addr(), TypArc::as_ptr(b).addr());
            if memo.hit(pa, pb) {
                return true;
            }
            let eq = a.eq_with_memo(b, rc, memo);
            if eq {
                memo.mark(pa, pb);
            }
            eq
        };
        match self {
            Type::Bottom => matches!(other, Type::Bottom),
            Type::Any => matches!(other, Type::Any),
            Type::Hole => matches!(other, Type::Hole),
            Type::Bound(Bound::Concrete) => matches!(other, Type::Bound(Bound::Concrete)),
            Type::Bound(Bound::Data) => matches!(other, Type::Bound(Bound::Data)),
            Type::Bound(Bound::Function) => matches!(other, Type::Bound(Bound::Function)),
            Type::Bound(Bound::Singleton) => {
                matches!(other, Type::Bound(Bound::Singleton))
            }
            Type::Bound(Bound::OneNumber) => {
                matches!(other, Type::Bound(Bound::OneNumber))
            }
            Type::Bound(Bound::NoError) => matches!(other, Type::Bound(Bound::NoError)),
            Type::Bound(Bound::NoFun) => matches!(other, Type::Bound(Bound::NoFun)),
            Type::Bound(Bound::Discernible) => {
                matches!(other, Type::Bound(Bound::Discernible))
            }
            Type::Bound(Bound::Ordered) => matches!(other, Type::Bound(Bound::Ordered)),
            Type::Bound(Bound::PackData) => matches!(other, Type::Bound(Bound::PackData)),
            Type::Bound(Bound::JsonData) => matches!(other, Type::Bound(Bound::JsonData)),
            Type::Bound(Bound::TomlData) => matches!(other, Type::Bound(Bound::TomlData)),
            Type::Primitive(a) => matches!(other, Type::Primitive(b) if a == b),
            Type::Param(a) => matches!(other, Type::Param(b) if a == b),
            Type::Rigid(a) => matches!(other, Type::Rigid(b) if a == b),
            Type::Scheme(_) => matches!(other, Type::Scheme(_)),
            Type::Settled(a) => matches!(other, Type::Settled(b) if a.id == b.id),
            Type::Local(a) => matches!(other, Type::Local(b) if a == b),
            Type::Ref(a) => match other {
                Type::Ref(b) => {
                    if TypArc::ptr_eq(a, b) {
                        return true;
                    }
                    let (pa, pb) = (TypArc::as_ptr(a).addr(), TypArc::as_ptr(b).addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq = rc.ref_eq(a, b, memo);
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Fn(a) => match other {
                Type::Fn(b) => {
                    if TypArc::ptr_eq(a, b) {
                        return true;
                    }
                    let (pa, pb) = (TypArc::as_ptr(a).addr(), TypArc::as_ptr(b).addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq = a.eq_with_memo(b, rc, memo);
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Set(a) => {
                matches!(other, Type::Set(b) if Self::slice_eq_with_memo(a, b, rc, memo))
            }
            Type::TVar(a) => {
                matches!(other, Type::TVar(b) if a.eq_with_memo(b, rc, memo))
            }
            Type::Error(a) => matches!(other, Type::Error(b) if one_eq(a, b)),
            Type::Array(a) => matches!(other, Type::Array(b) if one_eq(a, b)),
            Type::List(a) => matches!(other, Type::List(b) if one_eq(a, b)),
            Type::ByRef(m, a) => {
                matches!(other, Type::ByRef(n, b) if m == n && one_eq(a, b))
            }
            Type::Tuple(a) => {
                matches!(other, Type::Tuple(b) if Self::slice_eq_with_memo(a, b, rc, memo))
            }
            Type::Struct(a) => match other {
                Type::Struct(b) => {
                    if TypSlice::ptr_eq(a, b) {
                        return true;
                    }
                    if a.len() != b.len() {
                        return false;
                    }
                    if a.is_empty() {
                        return true;
                    }
                    let (pa, pb) = ((**a).as_ptr().addr(), (**b).as_ptr().addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq =
                        a.iter().zip(b.iter()).all(|((n0, t0, w0), (n1, t1, w1))| {
                            n0 == n1 && t0.eq_with_memo(t1, rc, memo) && w0 == w1
                        });
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Variant(t0, a, _) => {
                matches!(other, Type::Variant(t1, b, _) if t0 == t1 && Self::slice_eq_with_memo(a, b, rc, memo))
            }
            Type::Map(m0) => match other {
                Type::Map(m1) => {
                    if TypArc::ptr_eq(m0, m1) {
                        return true;
                    }
                    let (pa, pb) = (TypArc::as_ptr(m0).addr(), TypArc::as_ptr(m1).addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq = m0.key.eq_with_memo(&m1.key, rc, memo)
                        && m0.value.eq_with_memo(&m1.value, rc, memo);
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Abstract { id: i0, params: p0 } => matches!(
                other,
                Type::Abstract { id: i1, params: p1 } if i0 == i1 && Self::slice_eq_with_memo(p0, p1, rc, memo)
            ),
            Type::App(c0, a0) => matches!(
                other,
                Type::App(c1, a1) if one_eq(c0, c1) && one_eq(a0, a1)
            ),
        }
    }

    /// Definition-aware equality using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn eq_with_defs(&self, other: &Self) -> bool {
        self.eq_with(other, FilledRef)
    }

    /// Definition-aware equality peeking open `TypeRef` cells in `env` without mutating them.
    #[doc(hidden)]
    pub fn eq_with_defs_in(&self, other: &Self, env: &Env) -> bool {
        self.eq_with(other, PeekRef(env))
    }

    /// Definition-aware slice equality using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn slice_eq_with_defs(a: &TypSlice<Type>, b: &TypSlice<Type>) -> bool {
        Self::slice_eq_with(a, b, FilledRef)
    }

    /// Definition-aware slice equality peeking open cells in `env`.
    #[doc(hidden)]
    pub fn slice_eq_with_defs_in(
        a: &TypSlice<Type>,
        b: &TypSlice<Type>,
        env: &Env,
    ) -> bool {
        Self::slice_eq_with(a, b, PeekRef(env))
    }

    /// Definition-aware total ordering using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn cmp_with_defs(&self, other: &Self) -> Ordering {
        self.cmp_with(other, FilledRef)
    }

    /// Definition-aware hash using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn hash_with_defs<H: Hasher>(&self, state: &mut H) {
        self.hash_with(state, FilledRef)
    }

    /// The variant's position in declaration order.
    fn rank(&self) -> u8 {
        match self {
            Type::Bottom => 0,
            Type::Any => 1,
            Type::Primitive(_) => 2,
            Type::Ref(_) => 3,
            Type::Fn(_) => 4,
            Type::Set(_) => 5,
            Type::Param(_) => 6,
            Type::Rigid(_) => 7,
            Type::Scheme(_) => 8,
            Type::Settled(_) => 9,
            Type::Local(_) => 10,
            Type::TVar(_) => 11,
            Type::Error(_) => 12,
            Type::Array(_) => 13,
            Type::List(_) => 14,
            Type::ByRef(Mutability::Shared, _) => 15,
            Type::ByRef(Mutability::Mut, _) => 16,
            Type::Tuple(_) => 17,
            Type::Struct(_) => 18,
            Type::Variant(..) => 19,
            Type::Map { .. } => 20,
            Type::Abstract { .. } => 21,
            Type::App(..) => 22,
            Type::Hole => 23,
            Type::Bound(Bound::Concrete) => 24,
            Type::Bound(Bound::Data) => 25,
            Type::Bound(Bound::Function) => 26,
            Type::Bound(Bound::Singleton) => 27,
            Type::Bound(Bound::OneNumber) => 28,
            Type::Bound(Bound::NoError) => 29,
            Type::Bound(Bound::Discernible) => 30,
            Type::Bound(Bound::Ordered) => 31,
            Type::Bound(Bound::JsonData) => 32,
            Type::Bound(Bound::TomlData) => 33,
            Type::Bound(Bound::PackData) => 34,
            Type::Bound(Bound::NoFun) => 35,
        }
    }

    /// Two types of one variant, field by field in declaration order.
    fn cmp_fields_with<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> Ordering {
        let mut one_cmp = |a: &TypArc<Type>, b: &TypArc<Type>| {
            if TypArc::ptr_eq(a, b) {
                return Ordering::Equal;
            }
            let (pa, pb) = (TypArc::as_ptr(a).addr(), TypArc::as_ptr(b).addr());
            if memo.hit(pa, pb) {
                return Ordering::Equal;
            }
            let ord = a.cmp_with_memo(b, rc, memo);
            if ord == Ordering::Equal {
                memo.mark(pa, pb);
            }
            ord
        };
        match (self, other) {
            (Type::Primitive(a), Type::Primitive(b)) => a.cmp(b),
            (Type::Ref(a), Type::Ref(b)) => {
                if TypArc::ptr_eq(a, b) {
                    return Ordering::Equal;
                }
                let (pa, pb) = (TypArc::as_ptr(a).addr(), TypArc::as_ptr(b).addr());
                if memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                let ord = rc.ref_cmp(a, b, memo);
                if ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (Type::Fn(a), Type::Fn(b)) => {
                if TypArc::ptr_eq(a, b) {
                    return Ordering::Equal;
                }
                let (pa, pb) = (TypArc::as_ptr(a).addr(), TypArc::as_ptr(b).addr());
                if memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                let ord = a.cmp_with_memo(b, rc, memo);
                if ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (Type::Param(a), Type::Param(b)) => a.cmp(b),
            (Type::Rigid(a), Type::Rigid(b)) => a.cmp(b),
            (Type::Scheme(_), Type::Scheme(_)) => Ordering::Equal,
            (Type::Settled(a), Type::Settled(b)) => a.id.cmp(&b.id),
            (Type::Local(a), Type::Local(b)) => a.cmp(b),
            (Type::TVar(a), Type::TVar(b)) => a.cmp_with_memo(b, rc, memo),
            (Type::Set(a), Type::Set(b)) | (Type::Tuple(a), Type::Tuple(b)) => {
                Self::slice_cmp_with_memo(a, b, rc, memo)
            }
            (Type::Error(a), Type::Error(b))
            | (Type::Array(a), Type::Array(b))
            | (Type::List(a), Type::List(b))
            | (Type::ByRef(_, a), Type::ByRef(_, b)) => one_cmp(a, b),
            (Type::Struct(a), Type::Struct(b)) => {
                if TypSlice::ptr_eq(a, b) {
                    return Ordering::Equal;
                }
                let same_len_nonempty = !a.is_empty() && a.len() == b.len();
                let (pa, pb) = if same_len_nonempty {
                    ((**a).as_ptr().addr(), (**b).as_ptr().addr())
                } else {
                    (0, 0)
                };
                if same_len_nonempty && memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                for ((n0, t0, w0), (n1, t1, w1)) in a.iter().zip(b.iter()) {
                    let ord = n0
                        .cmp(n1)
                        .then_with(|| t0.cmp_with_memo(t1, rc, memo))
                        .then_with(|| w0.cmp(w1));
                    if ord != Ordering::Equal {
                        return ord;
                    }
                }
                let ord = a.len().cmp(&b.len());
                if same_len_nonempty && ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (Type::Variant(t0, a, w0), Type::Variant(t1, b, w1)) => t0
                .cmp(t1)
                .then_with(|| Self::slice_cmp_with_memo(a, b, rc, memo))
                .then_with(|| w0.cmp(w1)),
            (Type::Map(m0), Type::Map(m1)) if TypArc::ptr_eq(m0, m1) => Ordering::Equal,
            (Type::Map(m0), Type::Map(m1)) => {
                let (pa, pb) = (TypArc::as_ptr(m0).addr(), TypArc::as_ptr(m1).addr());
                if memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                let ord = m0
                    .key
                    .cmp_with_memo(&m1.key, rc, memo)
                    .then_with(|| m0.value.cmp_with_memo(&m1.value, rc, memo));
                if ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (
                Type::Abstract { id: i0, params: p0 },
                Type::Abstract { id: i1, params: p1 },
            ) => i0.cmp(i1).then_with(|| Self::slice_cmp_with_memo(p0, p1, rc, memo)),
            (Type::App(c0, a0), Type::App(c1, a1)) => {
                one_cmp(c0, c1).then_with(|| one_cmp(a0, a1))
            }
            _ => Ordering::Equal,
        }
    }

    pub(crate) fn cmp_with<R: RefCmp>(&self, other: &Self, rc: R) -> Ordering {
        self.cmp_with_memo(other, rc, &mut CmpMemo::new())
    }

    pub(crate) fn cmp_with_memo<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> Ordering {
        self.rank().cmp(&other.rank()).then_with(|| match self {
            Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::Primitive(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Settled(_)
            | Type::Local(_) => self.cmp_fields_with(other, rc, memo),
            _ => ensure_sufficient(|| self.cmp_fields_with(other, rc, memo)),
        })
    }

    pub(crate) fn structural_hash<R: RefCmp>(&self, rc: R, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        self.rank().hash(&mut h);
        match self {
            Type::Bottom | Type::Any | Type::Hole | Type::Bound(_) | Type::Scheme(_) => {
                return h.finish();
            }
            Type::Primitive(p) => {
                p.hash(&mut h);
                return h.finish();
            }
            Type::Param(n) => {
                n.hash(&mut h);
                return h.finish();
            }
            Type::Rigid(r) => {
                r.hash(&mut h);
                return h.finish();
            }
            Type::Settled(s) => {
                s.id.hash(&mut h);
                return h.finish();
            }
            Type::Local(s) => {
                s.hash(&mut h);
                return h.finish();
            }
            _ => (),
        }
        ensure_sufficient(|| match self {
            Type::Ref(r) => {
                let addr = TypArc::as_ptr(r).addr();
                let rh = if let Some(cached) = memo.get_type(addr) {
                    cached
                } else {
                    let rh = rc.ref_hash_memo(r, memo);
                    memo.insert_type(addr, rh);
                    rh
                };
                rh.hash(&mut h);
            }
            Type::Fn(f) => {
                let addr = TypArc::as_ptr(f).addr();
                let fh = if let Some(cached) = memo.get_type(addr) {
                    cached
                } else {
                    let fh = f.structural_hash(rc, memo);
                    memo.insert_type(addr, fh);
                    fh
                };
                fh.hash(&mut h);
            }
            Type::TVar(tv) => tv.structural_hash(rc, memo).hash(&mut h),
            Type::Set(ts) | Type::Tuple(ts) => memo.slice_hash(ts, rc).hash(&mut h),
            Type::Error(t) | Type::Array(t) | Type::List(t) | Type::ByRef(_, t) => {
                memo.gc_type(t, rc).hash(&mut h);
            }
            Type::Struct(fs) => {
                if fs.is_empty() {
                    0usize.hash(&mut h);
                } else {
                    let addr = (**fs).as_ptr().addr();
                    let sh = if let Some(cached) = memo.get_type(addr) {
                        cached
                    } else {
                        let mut inner = HashMemo::hasher();
                        fs.len().hash(&mut inner);
                        for (n, t, w) in fs.iter() {
                            n.hash(&mut inner);
                            t.structural_hash(rc, memo).hash(&mut inner);
                            w.hash(&mut inner);
                        }
                        let sh = inner.finish();
                        memo.insert_type(addr, sh);
                        sh
                    };
                    sh.hash(&mut h);
                }
            }
            Type::Variant(tag, ts, _) => {
                tag.hash(&mut h);
                memo.slice_hash(ts, rc).hash(&mut h);
            }
            Type::Map(m) => {
                let addr = TypArc::as_ptr(m).addr();
                let mh = if let Some(cached) = memo.get_type(addr) {
                    cached
                } else {
                    let mut inner = HashMemo::hasher();
                    m.key.structural_hash(rc, memo).hash(&mut inner);
                    m.value.structural_hash(rc, memo).hash(&mut inner);
                    let mh = inner.finish();
                    memo.insert_type(addr, mh);
                    mh
                };
                mh.hash(&mut h);
            }
            Type::Abstract { id, params } => {
                id.hash(&mut h);
                memo.slice_hash(params, rc).hash(&mut h);
            }
            Type::App(c, a) => {
                memo.gc_type(c, rc).hash(&mut h);
                memo.gc_type(a, rc).hash(&mut h);
            }
            Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::Primitive(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Settled(_)
            | Type::Local(_) => (),
        });
        h.finish()
    }

    pub(crate) fn hash_with<H: Hasher, R: RefCmp>(&self, state: &mut H, rc: R) {
        match self {
            Type::Bottom | Type::Any | Type::Hole | Type::Bound(_) | Type::Scheme(_) => {
                self.rank().hash(state);
            }
            Type::Primitive(p) => {
                self.rank().hash(state);
                p.hash(state);
            }
            Type::Param(n) => {
                self.rank().hash(state);
                n.hash(state);
            }
            Type::Rigid(r) => {
                self.rank().hash(state);
                r.hash(state);
            }
            Type::Settled(s) => {
                self.rank().hash(state);
                s.id.hash(state);
            }
            Type::Local(s) => {
                self.rank().hash(state);
                s.hash(state);
            }
            _ => {
                let mut memo = HashMemo::new();
                self.structural_hash(rc, &mut memo).hash(state);
            }
        }
    }

    /// Snapshot any open `TypeRef` cells into private cells (resolving in `env`
    /// if provided without mutating the original cells), returning `None` when
    /// every ref in the tree is already settled.
    pub(crate) fn detach_open_refs(&self, env: Option<&Env>) -> Option<Type> {
        let mut memo = DetachMemo::new();
        self.detach_open_refs_memo(env, &mut memo)
    }

    // CR claude for claude: [bug/medium] The Tuple, Set, Variant and Abstract arms
    // (through DetachMemo::detach_slice) and the Settled arm recurse with no
    // ensure_sufficient; only the other arms are guarded. A flat chain of typedefs or
    // lets makes a type as deep as the program is long, so fusing a select over it
    // (DefType::resolve from StructPatternNode::may_admit_memo) overflows the runtime
    // thread's stack and aborts the process, while --check accepts the program and
    // --no-fusion builds it: 8000 typedefs `type A1 = [`N(A0), `Z]`, or 20000 lets `let
    // x1 = (x0, 1)` given to a generic function that selects on its argument. Answer
    // the leaf arms first and guard the rest of the match once instead of arm by arm.
    // The `flattype` pin in deep_nesting.rs cannot catch this at any depth, since it
    // nests arrays, whose arm is guarded: add a tuple and a variant chain of 20000
    // links with a select over the last. probe:
    // design/review-2026-12-26/repro/x-stack-detach-overflow.sh (x-stack-01)
    fn detach_open_refs_memo(
        &self,
        env: Option<&Env>,
        memo: &mut DetachMemo,
    ) -> Option<Type> {
        match self {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => None,
            Type::Settled(s) => s.typ.detach_open_refs_memo(env, memo).map(|nt| {
                Type::Settled(super::Settled::with_parts(
                    s.id,
                    s.name.clone(),
                    nt,
                    s.above.clone(),
                    s.demanded,
                    s.at_input_end,
                ))
            }),
            Type::TVar(tv) => {
                let Some(b) = tv.binding() else { return None };
                let addr = tv.cell_addr();
                if let Some(cached) = memo.types.get_id(addr) {
                    return cached.clone();
                }
                memo.types.insert_id(addr, Some(b.clone()));
                let detached =
                    ensure_sufficient(|| b.detach_open_refs_memo(env, memo).unwrap_or(b));
                let res = Some(detached);
                memo.types.insert_id(addr, res.clone());
                res
            }
            Type::Tuple(ts) => memo.detach_slice(ts, env).map(Type::Tuple),
            Type::Set(ts) => memo.detach_slice(ts, env).map(Type::Set),
            Type::Variant(tag, ts, at) => {
                memo.detach_slice(ts, env).map(|ts| Type::Variant(tag.clone(), ts, *at))
            }
            Type::Abstract { id, params } => memo
                .detach_slice(params, env)
                .map(|params| Type::Abstract { id: *id, params }),
            Type::App(..) => ensure_sufficient(|| {
                self.cow_children(&mut |c| c.detach_open_refs_memo(env, memo))
            }),
            Type::Ref(tr) => {
                if let Some(cached) = memo.types.get_node(self) {
                    return cached.clone();
                }
                let res = ensure_sufficient(|| {
                    let new_params = memo.detach_slice(&tr.params, env);
                    if tr.is_open() {
                        let resolved = std::sync::OnceLock::new();
                        match env.and_then(|e| tr.resolve_open(e)) {
                            Some(crate::env::TypeName::Def(d)) => {
                                let _ = resolved.set(Resolution::Def(
                                    d.def_key(),
                                    sync::Arc::downgrade(&d),
                                ));
                            }
                            Some(crate::env::TypeName::Trait(id)) => {
                                let _ = resolved.set(Resolution::Trait(id));
                            }
                            None => (),
                        }
                        Some(Type::Ref(TypArc::new(TypeRef {
                            scope: tr.scope.clone(),
                            name: tr.name.clone(),
                            params: new_params.unwrap_or_else(|| tr.params.clone()),
                            pos: tr.pos,
                            ori: tr.ori.clone(),
                            resolved: Arc::new(resolved),
                        })))
                    } else {
                        new_params
                            .map(|params| Type::Ref(TypArc::new(tr.with_params(params))))
                    }
                });
                memo.types.insert_node(self, res.clone());
                res
            }
            Type::Struct(_)
            | Type::Fn(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Error(_)
            | Type::ByRef(..)
            | Type::Map(_) => {
                if let Some(cached) = memo.types.get_part(self) {
                    return cached.clone();
                }
                let res = ensure_sufficient(|| {
                    self.cow_children(&mut |c| c.detach_open_refs_memo(env, memo))
                });
                memo.types.insert_part(self, res.clone());
                res
            }
        }
    }
}

struct DetachMemo {
    types: PinnedNodeMap<Option<Type>>,
    slices: LPooled<AHashMap<usize, Option<TypSlice<Type>>>>,
}

impl DetachMemo {
    fn new() -> Self {
        Self { types: PinnedNodeMap::new(), slices: LPooled::take() }
    }

    fn detach_slice(
        &mut self,
        ts: &TypSlice<Type>,
        env: Option<&Env>,
    ) -> Option<TypSlice<Type>> {
        if ts.is_empty() {
            return None;
        }
        let addr = (**ts).as_ptr().addr();
        if let Some(cached) = self.slices.get(&addr) {
            return cached.clone();
        }
        // CR claude for claude: [bug/medium] This recursion has no `ensure_sufficient`,
        // and the tuple, set, variant and abstract arms of `detach_open_refs_memo`
        // reach it without one, so a type nested deeply through them overflows the
        // stack and aborts the process while fusion builds a kernel
        // (`DefFnType::resolve`). The check accepts the program and the same chain of
        // arrays builds. Wrap the call here, which covers all four arms and `DefSlice`,
        // and add a tuple and a variant type chain to deep_nesting.rs. probe:
        // design/review-2026-12-26/repro/x-rerun-4-detach-slice-stack.sh (x-rerun-4-03)
        let res = Type::cow_slice(ts, |t| t.detach_open_refs_memo(env, self));
        self.slices.insert(addr, res.clone());
        res
    }
}

impl PartialOrd for Type {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Type {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_with(other, LexicalRef)
    }
}

impl Hash for Type {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.hash_with(state, LexicalRef)
    }
}

/// A [`Type`] keyed by resolved [`TypeDefId`]/[`TraitId`] identity, with open
/// [`TypeRef`] cells snapshotted into private cells so map/set keys are
/// permanently immutable.
#[derive(Debug, Clone)]
pub struct DefType(Type);

impl DefType {
    /// Resolve `TVar`s, snapshot open `TypeRef`s in `env` without mutating caller
    /// cells, and isolate any unresolved open cells.
    pub fn resolve(t: &Type, env: &Env) -> Self {
        let t = t.resolve_tvars();
        let t = t.detach_open_refs(Some(env)).unwrap_or(t);
        Self(t)
    }

    /// Wrap a type whose `TypeRef` cells are already settled, isolating any
    /// remaining open cells.
    pub fn from_filled(t: Type) -> Self {
        let t = t.detach_open_refs(None).unwrap_or(t);
        Self(t)
    }

    pub fn as_type(&self) -> &Type {
        &self.0
    }
}

impl std::ops::Deref for DefType {
    type Target = Type;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl PartialEq for DefType {
    fn eq(&self, other: &Self) -> bool {
        self.0.eq_with(&other.0, FilledRef)
    }
}

impl Eq for DefType {}

impl PartialOrd for DefType {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for DefType {
    fn cmp(&self, other: &Self) -> Ordering {
        self.0.cmp_with(&other.0, FilledRef)
    }
}

impl Hash for DefType {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.hash_with(state, FilledRef)
    }
}

/// A [`FnType`] keyed by resolved [`TypeDefId`]/[`TraitId`] identity, with open
/// [`TypeRef`] cells snapshotted into private cells.
#[derive(Debug, Clone)]
pub struct DefFnType(FnType);

impl DefFnType {
    /// Resolve `TVar`s and snapshot open `TypeRef`s in `env` into private cells.
    pub fn resolve(ft: &FnType, env: &Env) -> Self {
        let ft = ft.resolve_tvars();
        let mut memo = DetachMemo::new();
        let ft =
            ft.cow_walk(|t| t.detach_open_refs_memo(Some(env), &mut memo)).unwrap_or(ft);
        Self(ft)
    }

    pub fn from_filled(ft: FnType) -> Self {
        let mut memo = DetachMemo::new();
        let ft = ft.cow_walk(|t| t.detach_open_refs_memo(None, &mut memo)).unwrap_or(ft);
        Self(ft)
    }

    pub fn as_fn(&self) -> &FnType {
        &self.0
    }
}

impl std::ops::Deref for DefFnType {
    type Target = FnType;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl PartialEq for DefFnType {
    fn eq(&self, other: &Self) -> bool {
        self.0.eq_with(&other.0, FilledRef)
    }
}

impl Eq for DefFnType {}

impl PartialOrd for DefFnType {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for DefFnType {
    fn cmp(&self, other: &Self) -> Ordering {
        self.0.cmp_with(&other.0, FilledRef)
    }
}

impl Hash for DefFnType {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.hash_with(state, FilledRef)
    }
}

/// A `TypSlice<Type>` keyed by resolved [`TypeDefId`]/[`TraitId`] identity.
#[derive(Debug, Clone)]
pub struct DefSlice(TypSlice<Type>);

impl DefSlice {
    pub fn resolve(ts: &TypSlice<Type>, env: &Env) -> Self {
        let mut memo = DetachMemo::new();
        let ts = memo.detach_slice(ts, Some(env)).unwrap_or_else(|| ts.clone());
        Self(ts)
    }

    pub fn from_filled(ts: TypSlice<Type>) -> Self {
        let mut memo = DetachMemo::new();
        let ts = memo.detach_slice(&ts, None).unwrap_or(ts);
        Self(ts)
    }
}

impl PartialEq for DefSlice {
    fn eq(&self, other: &Self) -> bool {
        Type::slice_eq_with(&self.0, &other.0, FilledRef)
    }
}

impl Eq for DefSlice {}

impl PartialOrd for DefSlice {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for DefSlice {
    fn cmp(&self, other: &Self) -> Ordering {
        Type::slice_cmp_with(&self.0, &other.0, FilledRef)
    }
}

impl Hash for DefSlice {
    fn hash<H: Hasher>(&self, state: &mut H) {
        Type::slice_hash_with(&self.0, state, FilledRef)
    }
}
