use super::super::{Solving, rep, union_of};
use super::{empty, nothing};
use crate::{
    TypSlice,
    env::Env,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{Bound, PinnedNodeSet, TVar, Type, setops::strictly_identical},
};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use smallvec::SmallVec;
use std::{cmp::Ordering, fmt::Write};
use triomphe::Arc;

/// Remaining scrutinee value inside a single select walk.
/// Never escapes `select/`; erase to plain `Type` with [`Rem::erase`].
#[derive(Clone, Debug)]
pub(super) enum Rem {
    /// A plain `Type` with no select-only refinement anywhere inside it.
    Plain(Type),
    /// One boolean half (`true` or `false`). Both halves collapse back to
    /// `Rem::Plain(Type::Primitive(Typ::Bool.into()))` inside [`Rem::union`].
    Bool(bool),
    /// Remaining lengths of an `Array<e>` or `List<e>`: lengths not set in
    /// `taken` (bits 0..63) and strictly below `from`.
    Lengths(Arc<(Type, u64, usize)>),
    /// Remaining payload of a visible `Abstract` type (`whole` is `Type::Abstract`).
    Payload(Arc<(Type, Rem)>),
    /// Remaining subset of a `TVar` (`var` is `Type::TVar`), narrowed inside its bound.
    Within(Arc<(Type, Rem)>),
    /// Composites constructed only when at least one child is non-`Plain`.
    Tuple(Arc<[Rem]>),
    Variant(ArcStr, WrittenAt, Arc<[Rem]>),
    Struct(Arc<[(ArcStr, Rem, WrittenAt)]>),
    /// Union of at least two non-empty members, at least one non-`Plain`.
    Set(Arc<[Rem]>),
}

fn top_has_bool(t: &Type) -> bool {
    match t {
        Type::Primitive(p) => p.contains(Typ::Bool),
        Type::Set(ms) => ms.iter().any(top_has_bool),
        _ => false,
    }
}

fn fmt_underscores(
    open: &str,
    close: &str,
    count: usize,
    trailing_dots: bool,
) -> CompactString {
    let mut s = CompactString::from(open);
    for i in 0..count {
        if i > 0 {
            s.push_str(", ");
        }
        s.push('_');
    }
    if trailing_dots {
        if count > 0 {
            s.push_str(", ");
        }
        s.push_str("..");
    }
    s.push_str(close);
    s
}

pub(super) fn var_no_error(var: &Type) -> bool {
    fn go(t: &Type, seen: &mut SmallVec<[usize; 4]>) -> bool {
        match t {
            Type::TVar(v) => {
                if seen.contains(&v.cell_addr()) {
                    return false;
                }
                seen.push(v.cell_addr());
                v.cell_above()
                    .iter()
                    .any(|b| matches!(b, Type::Bound(Bound::NoError)) || go(b, seen))
            }
            Type::Rigid(v) => {
                if seen.contains(&v.slot_addr()) {
                    return false;
                }
                seen.push(v.slot_addr());
                v.bounds()
                    .iter()
                    .any(|b| matches!(b, Type::Bound(Bound::NoError)) || go(b, seen))
            }
            _ => false,
        }
    }
    go(var, &mut SmallVec::new())
}

impl Rem {
    pub(super) fn empty() -> Self {
        Rem::Plain(Type::Bottom)
    }

    pub(super) fn is_empty(&self) -> bool {
        matches!(self, Rem::Plain(t) if nothing(t))
    }

    pub(super) fn is_large(&self) -> bool {
        match self {
            Rem::Plain(Type::Set(ms)) => ms.len() >= 64,
            Rem::Set(ms) => ms.len() >= 64,
            _ => false,
        }
    }

    pub(super) fn top_len(&self) -> usize {
        match self {
            Rem::Plain(Type::Set(ms)) => ms.len(),
            Rem::Plain(t) if nothing(t) => 0,
            Rem::Set(ms) => ms.iter().map(Rem::top_len).sum(),
            _ => 1,
        }
    }

    pub(super) fn lengths(env: &Env, array: Type, taken: u64, from: usize) -> Self {
        let empty_elem = match &array {
            Type::Array(e) | Type::List(e) => empty(env, e),
            _ => false,
        };
        if empty_elem && (from == 0 || taken & 1 == 1) {
            return Rem::empty();
        }
        let taken = if from < 64 { taken & ((1u64 << from) - 1) } else { taken };
        match (taken, from) {
            (0, usize::MAX) => Rem::Plain(array),
            (taken, from) if from <= 64 && (0..from).all(|n| taken >> n & 1 == 1) => {
                Rem::empty()
            }
            (taken, from) => Rem::Lengths(Arc::new((array, taken, from))),
        }
    }

    pub(super) fn payload(whole: Type, payload: Rem) -> Self {
        if payload.is_empty() {
            Rem::empty()
        } else {
            Rem::Payload(Arc::new((whole, payload)))
        }
    }

    pub(super) fn within(var: Type, inner: Rem) -> Self {
        if inner.is_empty() { Rem::empty() } else { Rem::Within(Arc::new((var, inner))) }
    }

    pub(super) fn tuple(xs: impl IntoIterator<Item = Rem>) -> Self {
        let xs: SmallVec<[Rem; 4]> = xs.into_iter().collect();
        if xs.iter().any(Rem::is_empty) {
            return Rem::empty();
        }
        if xs.iter().all(|r| matches!(r, Rem::Plain(_))) {
            let ts = TypSlice::from_iter(xs.into_iter().map(|r| match r {
                Rem::Plain(t) => t,
                _ => unreachable!(),
            }));
            Rem::Plain(Type::Tuple(ts))
        } else {
            Rem::Tuple(Arc::from_iter(xs))
        }
    }

    pub(super) fn variant(
        name: ArcStr,
        at: WrittenAt,
        xs: impl IntoIterator<Item = Rem>,
    ) -> Self {
        let xs: SmallVec<[Rem; 4]> = xs.into_iter().collect();
        if xs.iter().any(Rem::is_empty) {
            return Rem::empty();
        }
        if xs.iter().all(|r| matches!(r, Rem::Plain(_))) {
            let ts = TypSlice::from_iter(xs.into_iter().map(|r| match r {
                Rem::Plain(t) => t,
                _ => unreachable!(),
            }));
            Rem::Plain(Type::Variant(name, ts, at))
        } else {
            Rem::Variant(name, at, Arc::from_iter(xs))
        }
    }

    pub(super) fn r#struct(
        fs: impl IntoIterator<Item = (ArcStr, Rem, WrittenAt)>,
    ) -> Self {
        let fs: SmallVec<[(ArcStr, Rem, WrittenAt); 4]> = fs.into_iter().collect();
        if fs.iter().any(|(_, r, _)| r.is_empty()) {
            return Rem::empty();
        }
        if fs.iter().all(|(_, r, _)| matches!(r, Rem::Plain(_))) {
            let ts = TypSlice::from_iter(fs.into_iter().map(|(n, r, at)| match r {
                Rem::Plain(t) => (n, t, at),
                _ => unreachable!(),
            }));
            Rem::Plain(Type::Struct(ts))
        } else {
            Rem::Struct(Arc::from_iter(fs))
        }
    }

    pub(super) fn union(ms: impl IntoIterator<Item = Rem>) -> Self {
        fn push(
            m: Rem,
            plain: &mut SmallVec<[Type; 4]>,
            has_true: &mut bool,
            has_false: &mut bool,
            other: &mut SmallVec<[Rem; 4]>,
        ) {
            if m.is_empty() {
                return;
            }
            match m {
                Rem::Set(xs) => {
                    for x in xs.iter() {
                        push(x.clone(), plain, has_true, has_false, other);
                    }
                }
                Rem::Plain(t) => plain.push(t),
                Rem::Bool(true) => *has_true = true,
                Rem::Bool(false) => *has_false = true,
                m => {
                    if !other.iter().any(|o| o.same_as(&m)) {
                        other.push(m);
                    }
                }
            }
        }
        let mut plain: SmallVec<[Type; 4]> = SmallVec::new();
        let mut has_true = false;
        let mut has_false = false;
        let mut other: SmallVec<[Rem; 4]> = SmallVec::new();
        for m in ms {
            push(m, &mut plain, &mut has_true, &mut has_false, &mut other);
        }
        if has_true || has_false {
            let plain_has_bool = plain.iter().any(top_has_bool);
            if (has_true && has_false) || plain_has_bool {
                if !plain_has_bool {
                    plain.push(Type::Primitive(Typ::Bool.into()));
                }
                has_true = false;
                has_false = false;
            }
        }
        let plain_rem = match plain.len() {
            0 => None,
            1 => Some(Rem::Plain(plain.pop().unwrap())),
            _ => {
                let u = union_of(plain);
                (!nothing(&u)).then_some(Rem::Plain(u))
            }
        };
        let total = plain_rem.is_some() as usize
            + has_true as usize
            + has_false as usize
            + other.len();
        match total {
            0 => Rem::empty(),
            1 => {
                if let Some(p) = plain_rem {
                    p
                } else if has_true {
                    Rem::Bool(true)
                } else if has_false {
                    Rem::Bool(false)
                } else {
                    other.pop().unwrap()
                }
            }
            _ => {
                other.sort_by(Rem::cmp_rem);
                let mut all: SmallVec<[Rem; 4]> = SmallVec::with_capacity(total);
                if let Some(p) = plain_rem {
                    all.push(p);
                }
                if has_true {
                    all.push(Rem::Bool(true));
                }
                if has_false {
                    all.push(Rem::Bool(false));
                }
                all.extend(other);
                Rem::Set(Arc::from_iter(all))
            }
        }
    }

    /// Erase all select-only refinements back to a plain `Type`.
    pub(super) fn erase(&self) -> Type {
        ensure_sufficient(|| match self {
            Rem::Plain(t) => t.clone(),
            Rem::Bool(_) => Type::Primitive(Typ::Bool.into()),
            Rem::Lengths(l) => l.0.clone(),
            Rem::Payload(p) => p.0.clone(),
            Rem::Within(w) => w.0.clone(),
            Rem::Tuple(xs) => Type::Tuple(TypSlice::from_iter(xs.iter().map(Rem::erase))),
            Rem::Variant(name, at, xs) => Type::Variant(
                name.clone(),
                TypSlice::from_iter(xs.iter().map(Rem::erase)),
                *at,
            ),
            Rem::Struct(fs) => Type::Struct(TypSlice::from_iter(
                fs.iter().map(|(n, r, at)| (n.clone(), r.erase(), *at)),
            )),
            Rem::Set(ms) => union_of(ms.iter().map(Rem::erase)),
        })
    }

    pub(super) fn same_as(&self, other: &Rem) -> bool {
        ensure_sufficient(|| match (self, other) {
            (Rem::Plain(a), Rem::Plain(b)) => a.same_node(b) || strictly_identical(a, b),
            (Rem::Bool(a), Rem::Bool(b)) => a == b,
            (Rem::Lengths(a), Rem::Lengths(b)) => {
                Arc::ptr_eq(a, b)
                    || (a.1 == b.1 && a.2 == b.2 && strictly_identical(&a.0, &b.0))
            }
            (Rem::Payload(a), Rem::Payload(b)) => {
                Arc::ptr_eq(a, b) || (strictly_identical(&a.0, &b.0) && a.1.same_as(&b.1))
            }
            (Rem::Within(a), Rem::Within(b)) => {
                Arc::ptr_eq(a, b) || (strictly_identical(&a.0, &b.0) && a.1.same_as(&b.1))
            }
            (Rem::Tuple(a), Rem::Tuple(b)) => {
                Arc::ptr_eq(a, b)
                    || (a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(x, y)| x.same_as(y)))
            }
            (Rem::Variant(n1, _, a), Rem::Variant(n2, _, b)) => {
                n1 == n2
                    && (Arc::ptr_eq(a, b)
                        || (a.len() == b.len()
                            && a.iter().zip(b.iter()).all(|(x, y)| x.same_as(y))))
            }
            (Rem::Struct(a), Rem::Struct(b)) => {
                Arc::ptr_eq(a, b)
                    || (a.len() == b.len()
                        && a.iter()
                            .zip(b.iter())
                            .all(|((n1, x, _), (n2, y, _))| n1 == n2 && x.same_as(y)))
            }
            (Rem::Set(a), Rem::Set(b)) => {
                Arc::ptr_eq(a, b)
                    || (a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(x, y)| x.same_as(y)))
            }
            _ => false,
        })
    }

    fn rank(&self) -> u8 {
        match self {
            Rem::Plain(_) => 0,
            Rem::Bool(_) => 1,
            Rem::Lengths(_) => 2,
            Rem::Payload(_) => 3,
            Rem::Within(_) => 4,
            Rem::Tuple(_) => 5,
            Rem::Variant(..) => 6,
            Rem::Struct(_) => 7,
            Rem::Set(_) => 8,
        }
    }

    fn cmp_slice(a: &[Rem], b: &[Rem]) -> Ordering {
        for (x, y) in a.iter().zip(b.iter()) {
            let o = x.cmp_rem(y);
            if o != Ordering::Equal {
                return o;
            }
        }
        a.len().cmp(&b.len())
    }

    fn cmp_rem(&self, other: &Rem) -> Ordering {
        ensure_sufficient(|| {
            let o = self.rank().cmp(&other.rank());
            if o != Ordering::Equal {
                return o;
            }
            match (self, other) {
                (Rem::Plain(a), Rem::Plain(b)) => a.cmp(b),
                (Rem::Bool(a), Rem::Bool(b)) => a.cmp(b),
                (Rem::Lengths(a), Rem::Lengths(b)) => {
                    a.0.cmp(&b.0).then(a.1.cmp(&b.1)).then(a.2.cmp(&b.2))
                }
                (Rem::Payload(a), Rem::Payload(b)) => {
                    a.0.cmp(&b.0).then_with(|| a.1.cmp_rem(&b.1))
                }
                (Rem::Within(a), Rem::Within(b)) => {
                    a.0.cmp(&b.0).then_with(|| a.1.cmp_rem(&b.1))
                }
                (Rem::Tuple(a), Rem::Tuple(b)) | (Rem::Set(a), Rem::Set(b)) => {
                    Self::cmp_slice(a, b)
                }
                (Rem::Variant(n1, _, a), Rem::Variant(n2, _, b)) => {
                    n1.cmp(n2).then_with(|| Self::cmp_slice(a, b))
                }
                (Rem::Struct(a), Rem::Struct(b)) => {
                    for ((n1, x, _), (n2, y, _)) in a.iter().zip(b.iter()) {
                        let o = n1.cmp(n2).then_with(|| x.cmp_rem(y));
                        if o != Ordering::Equal {
                            return o;
                        }
                    }
                    a.len().cmp(&b.len())
                }
                _ => unreachable!(),
            }
        })
    }

    pub(super) fn undecided(&self, out: &mut SmallVec<[TVar; 4]>) {
        fn go(r: &Rem, seen: &mut PinnedNodeSet, out: &mut SmallVec<[TVar; 4]>) {
            ensure_sufficient(|| match r {
                Rem::Plain(t) => super::route::undecided_in(t, seen, out),
                Rem::Bool(_) => (),
                Rem::Lengths(l) => super::route::undecided_in(&l.0, seen, out),
                Rem::Payload(p) => {
                    super::route::undecided_in(&p.0, seen, out);
                    go(&p.1, seen, out);
                }
                Rem::Within(w) => {
                    super::route::undecided_in(&w.0, seen, out);
                    go(&w.1, seen, out);
                }
                Rem::Tuple(xs) | Rem::Variant(_, _, xs) | Rem::Set(xs) => {
                    xs.iter().for_each(|x| go(x, seen, out));
                }
                Rem::Struct(fs) => fs.iter().for_each(|(_, x, _)| go(x, seen, out)),
            })
        }
        let mut seen = PinnedNodeSet::new();
        go(self, &mut seen, out);
    }

    /// Format an unmatched select remainder as the patterns/types that are missing.
    // CR claude for claude: [bug/medium] A select's refusal prints what the arms leave
    // with a plain `{t}`: no Brief cap and no DerefTVars. A type that shares its parts
    // prints as a tree, so `select (y20, true) { (_, true) => 1 }` over a 20-level
    // chain of pairs is refused with 7 MB of text and y24 with 117 MB, while any other
    // mismatch on the same binding stops at Brief::BYTES. Solved cells also print as
    // variables: `let a = 1; let y = (a, a); let z = (y, y); select z { (1, _) => 1 }`
    // says "nothing matches ('_1, '_1)". `dead_arms` prints "the value is .." uncapped
    // the same way. The pin `shared_residual_missing_cases_is_brief` now expects a 720
    // KB message, so it holds the regression in place. Print the parts here and in
    // `dead_arms` through Brief, stop the assembled text at Brief::BYTES, and give the
    // pin its short text back. probe:
    // design/review-2026-12-26/repro/x-typecheck-patterns-refusal-prints-tree.gx Also
    // reported as (x-rerun-4-04) with x-rerun-4-refusal-unbounded.sh.
    // (x-typecheck-patterns-01)
    pub(super) fn format_missing(&self, env: &Env) -> CompactString {
        ensure_sufficient(|| match self {
            Rem::Plain(t) => format_compact!("{t}"),
            Rem::Bool(true) => CompactString::const_new("true"),
            Rem::Bool(false) => CompactString::const_new("false"),
            Rem::Lengths(l) => {
                let (array, taken, from) = (&l.0, l.1, l.2);
                let is_list = matches!(array, Type::List(_));
                let (open, close) = if is_list { ("[<", ">]") } else { ("[", "]") };
                let mut parts: SmallVec<[CompactString; 4]> = SmallVec::new();
                if from == usize::MAX {
                    let tail_start = if taken == 0 {
                        0
                    } else {
                        (64 - taken.leading_zeros()) as usize
                    };
                    if tail_start == 0 {
                        return format_compact!("{array}");
                    }
                    for k in 0..tail_start {
                        if (taken >> k) & 1 == 0 {
                            parts.push(if k <= 8 {
                                fmt_underscores(open, close, k, false)
                            } else {
                                format_compact!("{array} (length {k})")
                            });
                        }
                    }
                    parts.push(if tail_start <= 8 {
                        fmt_underscores(open, close, tail_start, true)
                    } else {
                        format_compact!("{array} (length >= {tail_start})")
                    });
                } else if from <= 64 {
                    for k in 0..from {
                        if (taken >> k) & 1 == 0 {
                            parts.push(if k <= 8 {
                                fmt_underscores(open, close, k, false)
                            } else {
                                format_compact!("{array} (length {k})")
                            });
                        }
                    }
                }
                if parts.is_empty() {
                    return format_compact!("{array}");
                }
                let mut out = CompactString::new("");
                for (i, p) in parts.iter().enumerate() {
                    if i > 0 {
                        out.push_str(" | ");
                    }
                    out.push_str(p);
                }
                out
            }
            Rem::Payload(p) => {
                let (whole, payload) = (&p.0, &p.1);
                if let Type::Abstract { id, .. } = whole
                    && let Some(made) = env.abstract_reps.get(id)
                {
                    return format_compact!(
                        "{}({})",
                        made.name,
                        payload.format_missing(env)
                    );
                }
                format_compact!("{whole}")
            }
            Rem::Within(w) => format_compact!("{}", w.0),
            Rem::Set(ms) => {
                let has_slice = ms.iter().any(|m| matches!(m, Rem::Lengths(_)));
                let mut parts: SmallVec<[CompactString; 4]> = SmallVec::new();
                let mut push_part = |s: CompactString| {
                    if !parts.contains(&s) {
                        parts.push(s);
                    }
                };
                for m in ms.iter() {
                    match m {
                        Rem::Plain(Type::Set(ps)) => {
                            for p in ps.iter() {
                                push_part(format_compact!("{p}"));
                            }
                        }
                        _ => push_part(m.format_missing(env)),
                    }
                }
                if parts.len() == 1 {
                    return parts.pop().unwrap();
                }
                let mut out = CompactString::new("");
                if !has_slice {
                    out.push('[');
                }
                for (i, s) in parts.iter().enumerate() {
                    if i > 0 {
                        out.push_str(if has_slice { " | " } else { ", " });
                    }
                    out.push_str(s);
                }
                if !has_slice {
                    out.push(']');
                }
                out
            }
            Rem::Tuple(ts) => {
                let mut out = CompactString::new("(");
                for (i, m) in ts.iter().enumerate() {
                    if i > 0 {
                        out.push_str(", ");
                    }
                    out.push_str(&m.format_missing(env));
                }
                out.push(')');
                out
            }
            Rem::Variant(name, _, ts) => {
                let mut out = format_compact!("`{name}");
                if !ts.is_empty() {
                    out.push('(');
                    for (i, m) in ts.iter().enumerate() {
                        if i > 0 {
                            out.push_str(", ");
                        }
                        out.push_str(&m.format_missing(env));
                    }
                    out.push(')');
                }
                out
            }
            Rem::Struct(fs) => {
                let mut out = CompactString::new("{ ");
                for (i, (name, m, _)) in fs.iter().enumerate() {
                    if i > 0 {
                        out.push_str(", ");
                    }
                    let _ = write!(out, "{name}: {}", m.format_missing(env));
                }
                out.push_str(" }");
                out
            }
        })
    }
}

impl Solving {
    /// Narrow `a` by plain type `test` (`passes` = passes test, `!passes` = fails).
    pub(super) fn by_test_rem(
        &self,
        env: &Env,
        a: &Rem,
        test: &Type,
        passes: bool,
    ) -> Rem {
        match passes {
            true => self.both_rem(env, true, a, test),
            false => self.less_rem(env, true, a, test),
        }
    }

    pub(super) fn both_rem(&self, env: &Env, test: bool, a: &Rem, b: &Type) -> Rem {
        ensure_sufficient(|| match a {
            Rem::Plain(a) => Rem::Plain(self.both(env, test, a, b)),
            Rem::Bool(val) => {
                let bool_ty = Type::Primitive(Typ::Bool.into());
                match nothing(&self.both(env, test, &bool_ty, b)) {
                    true => Rem::empty(),
                    false => Rem::Bool(*val),
                }
            }
            Rem::Lengths(l) => {
                let (array, taken, from) = (&l.0, l.1, l.2);
                let wrap = |s: &Type| match s {
                    Type::Array(_) | Type::List(_) => {
                        Rem::lengths(env, s.clone(), taken, from)
                    }
                    _ => Rem::Plain(s.clone()),
                };
                match &self.both(env, test, array, b) {
                    t if nothing(t) => Rem::empty(),
                    Type::Set(ms) => Rem::union(ms.iter().map(wrap)),
                    s => wrap(s),
                }
            }
            Rem::Payload(p) => {
                let (whole, payload) = (&p.0, &p.1);
                let wrap = |s: &Type| match s {
                    Type::Abstract { id, params } => {
                        let inner = match rep(env, id, params) {
                            Some(r) => self.both_rem(env, test, payload, &r),
                            None => payload.clone(),
                        };
                        Rem::payload(s.clone(), inner)
                    }
                    _ => Rem::Plain(s.clone()),
                };
                match &self.both(env, test, whole, b) {
                    t if nothing(t) => Rem::empty(),
                    Type::Set(ms) => Rem::union(ms.iter().map(wrap)),
                    s => wrap(s),
                }
            }
            Rem::Within(w) => {
                let (var, inner) = (&w.0, &w.1);
                let mut r = self.both_rem(env, test, inner, b);
                if var_no_error(var) {
                    let errors = Type::Primitive(Typ::Error.into());
                    r = self.less_rem(env, false, &r, &errors);
                }
                if r.is_empty() {
                    return Rem::empty();
                }
                let keeps_var = matches!(self.expand(env, b), Type::Any)
                    || matches!(var, Type::Rigid(v) if test
                        && nothing(&self.less(env, true, &self.bound_of_rigid(env, v), b)));
                match keeps_var {
                    true => Rem::within(var.clone(), r),
                    false => r,
                }
            }
            Rem::Set(ms) => Rem::union(ms.iter().map(|m| self.both_rem(env, test, m, b))),
            Rem::Tuple(xs) => match &self.expand(env, b) {
                Type::Any => a.clone(),
                Type::Set(ms) => {
                    Rem::union(ms.iter().map(|m| self.both_rem(env, test, a, m)))
                }
                Type::TVar(v) => self.both_rem(env, test, a, &self.bound_of(env, v)),
                Type::Rigid(v) => {
                    self.both_rem(env, test, a, &self.bound_of_rigid(env, v))
                }
                Type::Tuple(ys) if xs.len() == ys.len() => Rem::tuple(
                    xs.iter().zip(ys.iter()).map(|(x, y)| self.both_rem(env, test, x, y)),
                ),
                _ => Rem::empty(),
            },
            Rem::Variant(name, at, xs) => match &self.expand(env, b) {
                Type::Any => a.clone(),
                Type::Set(ms) => {
                    Rem::union(ms.iter().map(|m| self.both_rem(env, test, a, m)))
                }
                Type::TVar(v) => self.both_rem(env, test, a, &self.bound_of(env, v)),
                Type::Rigid(v) => {
                    self.both_rem(env, test, a, &self.bound_of_rigid(env, v))
                }
                Type::Variant(bname, ys, _) if name == bname && xs.len() == ys.len() => {
                    Rem::variant(
                        name.clone(),
                        *at,
                        xs.iter()
                            .zip(ys.iter())
                            .map(|(x, y)| self.both_rem(env, test, x, y)),
                    )
                }
                _ => Rem::empty(),
            },
            Rem::Struct(fs) => match &self.expand(env, b) {
                Type::Any => a.clone(),
                Type::Set(ms) => {
                    Rem::union(ms.iter().map(|m| self.both_rem(env, test, a, m)))
                }
                Type::TVar(v) => self.both_rem(env, test, a, &self.bound_of(env, v)),
                Type::Rigid(v) => {
                    self.both_rem(env, test, a, &self.bound_of_rigid(env, v))
                }
                Type::Struct(gs)
                    if fs.len() == gs.len()
                        && fs.iter().zip(gs.iter()).all(|(f, g)| f.0 == g.0) =>
                {
                    Rem::r#struct(fs.iter().zip(gs.iter()).map(
                        |((n, x, at), (_, y, _))| {
                            (n.clone(), self.both_rem(env, test, x, y), *at)
                        },
                    ))
                }
                _ => Rem::empty(),
            },
        })
    }

    pub(super) fn less_rem(&self, env: &Env, test: bool, a: &Rem, b: &Type) -> Rem {
        let product_less =
            |xs: &[Rem], ys: &[Type], wrap: &dyn Fn(SmallVec<[Rem; 4]>) -> Rem| {
                let mut out: SmallVec<[Rem; 4]> = SmallVec::new();
                for i in 0..xs.len() {
                    let left = self.less_rem(env, test, &xs[i], &ys[i]);
                    if !left.is_empty() {
                        let mut ts: SmallVec<[Rem; 4]> = xs[..i]
                            .iter()
                            .zip(ys)
                            .map(|(x, y)| self.both_rem(env, test, x, y))
                            .collect();
                        ts.push(left);
                        ts.extend(xs[i + 1..].iter().cloned());
                        if !ts.iter().any(Rem::is_empty) {
                            out.push(wrap(ts));
                        }
                    }
                }
                Rem::union(out)
            };
        ensure_sufficient(|| match a {
            Rem::Plain(a) => Rem::Plain(self.less(env, test, a, b)),
            Rem::Bool(val) => {
                let bool_ty = Type::Primitive(Typ::Bool.into());
                match nothing(&self.less(env, test, &bool_ty, b)) {
                    true => Rem::empty(),
                    false => Rem::Bool(*val),
                }
            }
            Rem::Lengths(l) => {
                let (array, taken, from) = (&l.0, l.1, l.2);
                let wrap = |s: &Type| match s {
                    Type::Array(_) | Type::List(_) => {
                        Rem::lengths(env, s.clone(), taken, from)
                    }
                    _ => Rem::Plain(s.clone()),
                };
                match &self.less(env, test, array, b) {
                    t if nothing(t) => Rem::empty(),
                    Type::Set(ms) => Rem::union(ms.iter().map(wrap)),
                    s => wrap(s),
                }
            }
            Rem::Payload(p) => {
                let (whole, payload) = (&p.0, &p.1);
                let wrap = |s: &Type| match s {
                    Type::Abstract { id, params } => {
                        let inner = match rep(env, id, params) {
                            Some(r) => self.both_rem(env, test, payload, &r),
                            None => payload.clone(),
                        };
                        Rem::payload(s.clone(), inner)
                    }
                    _ => Rem::Plain(s.clone()),
                };
                match &self.less(env, test, whole, b) {
                    t if nothing(t) => Rem::empty(),
                    Type::Set(ms) => Rem::union(ms.iter().map(wrap)),
                    s => wrap(s),
                }
            }
            Rem::Within(w) => {
                let (var, inner) = (&w.0, &w.1);
                let errors = Type::Primitive(Typ::Error.into());
                let no_error = var_no_error(var);
                if no_error && nothing(&self.less(env, false, b, &errors)) {
                    return a.clone();
                }
                let mut rem = self.less_rem(env, test, inner, b);
                if no_error {
                    rem = self.less_rem(env, false, &rem, &errors);
                }
                Rem::within(var.clone(), rem)
            }
            Rem::Set(ms) => Rem::union(ms.iter().map(|m| self.less_rem(env, test, m, b))),
            Rem::Tuple(xs) => match &self.expand(env, b) {
                Type::Any => Rem::empty(),
                Type::Set(ms) => {
                    ms.iter().fold(a.clone(), |acc, m| self.less_rem(env, test, &acc, m))
                }
                Type::Tuple(ys) if xs.len() == ys.len() => {
                    product_less(xs, ys, &Rem::tuple)
                }
                _ => a.clone(),
            },
            Rem::Variant(name, at, xs) => match &self.expand(env, b) {
                Type::Any => Rem::empty(),
                Type::Set(ms) => {
                    ms.iter().fold(a.clone(), |acc, m| self.less_rem(env, test, &acc, m))
                }
                Type::Variant(bname, ys, _) if name == bname && xs.len() == ys.len() => {
                    product_less(xs, ys, &|ts| Rem::variant(name.clone(), *at, ts))
                }
                _ => a.clone(),
            },
            Rem::Struct(fs) => match &self.expand(env, b) {
                Type::Any => Rem::empty(),
                Type::Set(ms) => {
                    ms.iter().fold(a.clone(), |acc, m| self.less_rem(env, test, &acc, m))
                }
                Type::Struct(gs)
                    if fs.len() == gs.len()
                        && fs.iter().zip(gs.iter()).all(|(f, g)| f.0 == g.0) =>
                {
                    let xs: SmallVec<[Rem; 4]> =
                        fs.iter().map(|(_, r, _)| r.clone()).collect();
                    let ys: SmallVec<[Type; 4]> =
                        gs.iter().map(|(_, t, _)| t.clone()).collect();
                    product_less(&xs, &ys, &|ts| {
                        Rem::r#struct(
                            fs.iter().zip(ts).map(|((n, _, at), r)| (n.clone(), r, *at)),
                        )
                    })
                }
                _ => a.clone(),
            },
        })
    }
}
