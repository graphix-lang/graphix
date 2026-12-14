use crate::{
    AbstractTypeRegistry, CAST_ERR_TAG, Gc, GcSlice, PrintFlag,
    abstract_value::{self, CastHook},
    env::Env,
    errf,
    expr::parser::parse_literal_value,
    format_with_flags, list, rep,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, CoreTrait, MapType, Mutability, RefHist, RefKey, TVar, Type,
        TypeRef, Unfolded,
        setops::{strictly_identical, union_identical_in},
        tval::{NakedPrefix, PlainScalar, has_form, member_of},
        tvar::Judgment,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::{BitFlags, bitflags, make_bitflags};
use netidx_value::{Map, Typ, ValArray, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    borrow::Cow, cell::Cell, collections::hash_map::Entry, convert::Infallible, fmt, mem,
    ops::ControlFlow, sync::OnceLock,
};
use triomphe::Arc;

#[derive(Debug, Clone, Copy)]
#[bitflags]
#[repr(u8)]
pub enum IsAFlags {
    /// The type-blind leaves (`Any`, `⊥`, an unbound tvar) match
    /// nothing instead of everything: "does this type describe v"
    /// rather than "could v inhabit it".
    Strict,
}

thread_local! {
    static CAST_ABSTRACT_DEPTH: Cell<usize> = const { Cell::new(0) };
}

/// A step from a value to one it holds, as a refusal's path names it.
#[derive(Debug, Clone)]
enum Step {
    Field(ArcStr),
    /// An element of a tuple or of a variant's payload.
    Part(usize),
    Index(usize),
    Key(Value),
}

/// A failed cast. Formatting is deferred to the report: a union tries
/// its members and keeps the refusal raised deepest in the value.
#[derive(Debug, Clone)]
struct CastFail {
    why: Cow<'static, str>,
    to: Type,
    v: Value,
    /// The steps from the cast's value down to `v`, innermost first.
    path: Option<LPooled<Vec<Step>>>,
    /// Whether `why` is what the type's own `Cast` implementation said.
    told: bool,
}

impl CastFail {
    /// This refusal, raised in the part of a value `step` reaches.
    fn under(mut self, step: Step) -> Self {
        self.path.get_or_insert_with(LPooled::take).push(step);
        self
    }

    /// How far below the value a union read this refusal was raised: a
    /// union reports its member's refusal only where that says more than
    /// that no member admits the value.
    fn depth(&self) -> usize {
        self.path.as_ref().map_or(0, |p| p.len()) + self.told as usize
    }
}

impl fmt::Display for CastFail {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(path) = &self.path {
            for (i, step) in path.iter().rev().enumerate() {
                match step {
                    Step::Field(n) if i == 0 => write!(f, "{n}")?,
                    Step::Field(n) => write!(f, ".{n}")?,
                    Step::Part(n) => write!(f, ".{n}")?,
                    Step::Index(n) => write!(f, "[{n}]")?,
                    Step::Key(k) => write!(f, "{{{}}}", NakedPrefix(k))?,
                }
            }
            write!(f, ": ")?
        }
        write!(f, "can't cast {} to {}: {}", NakedPrefix(&self.v), self.to, self.why)
    }
}

/// A cast level's result: `None` when the value already has the type.
type Cast = std::result::Result<Option<Value>, CastFail>;

/// Keep in `kept` the refusal raised deepest in the value, the first of
/// those raised as deep.
fn deepest(kept: &mut Option<CastFail>, e: Option<CastFail>) {
    if let Some(e) = e
        && kept.as_ref().is_none_or(|k| e.depth() > k.depth())
    {
        *kept = Some(e)
    }
}

/// The static source type of `v` at a cast position, with names, cells
/// and applications looked through; `None` when unknown. Of a union,
/// the member whose outer form `v` has, or the kind of collection all
/// such members are; `None` when they differ.
fn src_head(cx: &mut CastCx, src: Option<&Type>, env: &Env, v: &Value) -> Option<Type> {
    let mut cur = src?.clone();
    loop {
        cur = match &cur {
            Type::TVar(_) => cur.deref_cloned()?,
            Type::App(c, a) => Type::app_filled(c, a)?,
            Type::Ref(tr) => cx.expand(env, &cur, tr)?,
            Type::Set(ms) => {
                let mut heads: SmallVec<[Type; 4]> = SmallVec::new();
                for m in ms.iter() {
                    let h = src_head(cx, Some(m), env, v)?;
                    if has_form(&h, v) {
                        heads.push(h)
                    }
                }
                return match &heads[..] {
                    [one] => Some(one.clone()),
                    [_, ..] if heads.iter().all(|h| matches!(h, Type::Array(_))) => {
                        Some(Type::Array(Gc::new(Type::Any)))
                    }
                    [_, ..] if heads.iter().all(|h| matches!(h, Type::List(_))) => {
                        Some(Type::List(Gc::new(Type::Any)))
                    }
                    _ => None,
                };
            }
            Type::Any | Type::Bottom | Type::Hole => return None,
            _ => return Some(cur),
        };
    }
}

/// `f` over the values of `elts`, rebuilt only if some value changed; a
/// refusal is under the step `at` names its element by.
fn cast_elts<T>(
    elts: &[T],
    get: impl Fn(&T) -> &Value,
    at: impl Fn(usize, &T) -> Step,
    mut f: impl FnMut(usize, &Value) -> Cast,
) -> std::result::Result<Option<LPooled<Vec<Value>>>, CastFail> {
    let mut out: Option<LPooled<Vec<Value>>> = None;
    for (i, e) in elts.iter().enumerate() {
        let v = get(e);
        match f(i, v).map_err(|fail| fail.under(at(i, e)))? {
            Some(c) => out
                .get_or_insert_with(|| elts[..i].iter().map(|e| get(e).clone()).collect())
                .push(c),
            None => {
                if let Some(o) = out.as_mut() {
                    o.push(v.clone())
                }
            }
        }
    }
    Ok(out)
}

/// The data a cast reads.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum CastInput {
    Data,
    /// JSON or TOML: an abstract value is an object of one entry keyed by
    /// its type's name, except under `Transparent`; with `exact_floats`
    /// a decimal stands for a float read exactly.
    Text {
        exact_floats: bool,
    },
    Marked,
}

/// What a cast does with a field of the data that its struct target does
/// not name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Unnamed {
    Refused,
    /// The target reads the fields it names: a document with more reads.
    Dropped,
}

/// A cast in progress: the refs expanded on the way to each value.
struct CastCx {
    hist: LPooled<AHashSet<(RefKey, usize)>>,
    /// Each reference's expansion, by definition and params allocation,
    /// with the params held so the allocation stays theirs.
    expanded: LPooled<AHashMap<(super::TypeDefId, usize), (GcSlice<Type>, Type)>>,
    /// Each union's reading of a value inside another union's, by the
    /// union's members, the value's address and `holds`, with the union
    /// held so the members stay its: a union tries several members over
    /// one value, so without it a failing read is exponential in the
    /// data's depth.
    read: LPooled<AHashMap<(usize, usize, Holds, u8), (Type, Cast, NumReads)>>,
    own_class: LPooled<AHashMap<(usize, usize), (Type, bool)>>,
    own_class_active: LPooled<AHashSet<(RefKey, usize)>>,
    /// Whether the walk is inside a union's reading.
    in_union: bool,
    /// How many values on the path are built by the walk, not held by
    /// the cast's value: their addresses are reused, so no reading of a
    /// value under one is remembered.
    built: usize,
    /// How many times the walk refused a type that recursed without
    /// consuming the value, which depends on the path: no reading that
    /// met one is remembered.
    cuts: usize,
    /// Whether the immediate inner abstract under `CastInput::Text` is
    /// unwrapped by an enclosing `Transparent`.
    transparent: bool,
    /// How much of a value a conversion may lose: a union tries its
    /// members at each in turn, the least first.
    holds: Holds,
    /// Whether the cast turned a conversion down as an overflow
    /// (`overflowed`): only then can the last pass read anything.
    overflow_refused: bool,
    /// How the reading so far took the numbers it met.
    nums: NumReads,
    /// The last text the walk parsed and the scalar it parses as, the
    /// text held so its address names it.
    text: Option<(ArcStr, Option<Value>)>,
    input: CastInput,
    check_keys: bool,
    unnamed: Unnamed,
}

/// How much of a value a reading keeps, the most first: all of it, all of
/// it rounded to a real member's precision (an f64 into an f32, a decimal
/// or a long integer into an f64), less (a fraction an integer drops), or
/// none: a finite number read as an infinity, tried after every member
/// failed at the others.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Holds {
    Exactly,
    Rounded,
    Partly,
    Overflowed,
}

impl Holds {
    const KEEPING: [Holds; 3] = [Holds::Exactly, Holds::Rounded, Holds::Partly];
}

/// Which side of the line between integers and reals a number is on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum NumKind {
    Integer,
    Real,
}

impl NumKind {
    fn of(t: Typ) -> Option<NumKind> {
        match (t.is_integer(), t.is_real()) {
            (true, _) => Some(NumKind::Integer),
            (_, true) => Some(NumKind::Real),
            _ => None,
        }
    }
}

/// How a reading took the numbers it met, values or text that reads as
/// one: how many it read across the line between integers and reals, and
/// how many as no number.
#[derive(Debug, Clone, Copy, Default)]
struct NumReads {
    crossed: usize,
    as_other: usize,
}

impl NumReads {
    /// Count a value of the kind `kind` says read as `c`.
    fn read(&mut self, c: &Value, kind: impl FnOnce() -> Option<NumKind>) {
        let to = NumKind::of(Typ::get(c));
        match (kind(), to) {
            (None, _) => (),
            (Some(k), Some(to)) if k == to => (),
            (Some(_), Some(_)) => self.crossed += 1,
            (Some(_), None) => self.as_other += 1,
        }
    }

    fn add(&mut self, d: NumReads) {
        self.crossed += d.crossed;
        self.as_other += d.as_other;
    }

    fn since(self, base: NumReads) -> NumReads {
        NumReads {
            crossed: self.crossed - base.crossed,
            as_other: self.as_other - base.as_other,
        }
    }

    /// Whether every number kept its kind.
    fn kept(self) -> bool {
        self.crossed == 0 && self.as_other == 0
    }
}

/// A union's reading of a value among those its members offer, in its
/// order: the first, except that in a round that drops no part one reading
/// a number across the line between integers and reals gives way to a
/// later one keeping every number its kind.
struct Choice {
    whole: bool,
    got: Option<(Value, NumReads)>,
}

impl Choice {
    fn new(cx: &CastCx) -> Self {
        Choice { whole: cx.holds < Holds::Partly, got: None }
    }

    fn offer(&mut self, c: Value, d: NumReads) {
        let replaces = match &self.got {
            None => true,
            Some((_, g)) => self.whole && g.crossed > 0 && d.kept(),
        };
        if replaces {
            self.got = Some((c, d))
        }
    }

    /// Whether no later reading would replace the one held.
    fn settled(&self) -> bool {
        self.got.as_ref().is_some_and(|(_, g)| !self.whole || g.crossed == 0)
    }

    /// The reading chosen, its count added to `cx`'s.
    fn take(self, cx: &mut CastCx) -> Option<Value> {
        self.got.map(|(c, d)| {
            cx.nums.add(d);
            c
        })
    }
}

impl CastCx {
    fn new(input: CastInput, check_keys: bool, unnamed: Unnamed) -> Self {
        CastCx {
            hist: LPooled::take(),
            expanded: LPooled::take(),
            read: LPooled::take(),
            own_class: LPooled::take(),
            own_class_active: LPooled::take(),
            in_union: false,
            built: 0,
            cuts: 0,
            transparent: false,
            holds: Holds::Overflowed,
            overflow_refused: false,
            nums: NumReads::default(),
            text: None,
            input,
            check_keys,
            unnamed,
        }
    }

    /// The scalar the text `v` parses as ([`parsed_scalar`]), parsed once
    /// however many members of a union read it; `None` for a value that
    /// is no text.
    fn scalar(&mut self, v: &Value) -> Option<Value> {
        let Value::String(s) = v else { return None };
        if let Some((t, p)) = &self.text
            && ArcStr::ptr_eq(t, s)
        {
            return p.clone();
        }
        let p = parsed_scalar(s);
        self.text = Some((s.clone(), p.clone()));
        p
    }

    /// `t`'s reading of `v` and how it took the numbers it met, the count
    /// left as it was: a union adds only its chosen reading's.
    fn trial(
        &mut self,
        env: &Env,
        t: &Type,
        src: Option<&Type>,
        v: &Value,
    ) -> (Cast, NumReads) {
        let base = self.nums;
        let r = t.cast_int(env, self, src, v);
        let d = self.nums.since(base);
        self.nums = base;
        (r, d)
    }

    /// The expansion of the reference `t`, made once a cast.
    fn expand(&mut self, env: &Env, t: &Type, tr: &TypeRef) -> Option<Type> {
        let Some(def) = tr.def_key() else { return t.lookup_ref(env).ok() };
        let ek = (def, tr.params.as_ptr().addr());
        if let Some((_, t)) = self.expanded.get(&ek) {
            return Some(t.clone());
        }
        let x = t.lookup_ref(env).ok()?;
        self.expanded.insert(ek, (tr.params.clone(), x.clone()));
        Some(x)
    }

    /// `f` over a value the walk built.
    fn over_built<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        self.built += 1;
        let r = f(self);
        self.built -= 1;
        r
    }

    /// `v` as the f64 a float position reads, when it is a decimal that
    /// stands for a float.
    fn float_of(&self, v: &Value) -> Option<Value> {
        match v {
            Value::Decimal(_)
                if self.input == (CastInput::Text { exact_floats: true }) =>
            {
                convert(v.clone(), Typ::F64)
            }
            _ => None,
        }
    }
}

/// An `is_a` walk's state: each reference with each value it met, on
/// the walk's path or decided, once a walk; each reference's expansion,
/// made once a walk; `cuts` counts the path repeats, a verdict reached
/// past one kept for that path alone. Within a walk a reference is its
/// definition and its params' allocation, and the expansions held keep
/// those allocations alive; every value a walk meets is borrowed from its
/// root, so an address is one value.
#[derive(Default)]
struct IsAHist {
    met: AHashMap<((super::TypeDefId, usize), usize), Met>,
    expanded: AHashMap<(super::TypeDefId, usize), (GcSlice<Type>, Option<Type>)>,
    cuts: usize,
}

/// A reference met at a value: being decided on the path, or decided.
#[derive(Clone, Copy)]
enum Met {
    OnPath,
    Decided(bool),
}

fn ref_key(tr: &TypeRef) -> Option<RefKey> {
    tr.def_key().map(|k| (k, tr.params.clone()))
}

/// A type reference as a walk deciding a property that composes over a
/// type's parts keys it: its definition and whether each parameter has
/// the property: exact, and one of finitely many per definition.
type ShapeKey = (super::TypeDefId, SmallVec<[bool; 4]>);

/// What a walk knows of one application: it is being decided, at its
/// depth in the walk, what was decided, or a verdict that holds if the
/// application being decided at depth `read` turns out `cycle` too.
enum Verdict<T> {
    Deciding(usize),
    Decided(T),
    Provisional { read: usize, t: T },
}

struct Verdicts<T> {
    known: LPooled<AHashMap<ShapeKey, Verdict<T>>>,
    /// The provisional verdicts, each with the depth it was decided at.
    pending: LPooled<Vec<(ShapeKey, usize)>>,
    /// The number of applications being decided.
    depth: usize,
    /// The shallowest application being decided that the decision in
    /// progress read.
    read: usize,
    /// What a search found under the shared nodes it walked, and whether
    /// it looked a type reference up there, so a type that shares them (a
    /// DAG) is searched once: each node is held, so its address stays its
    /// own while the walk lasts.
    walked: LPooled<AHashMap<usize, (Type, bool, bool)>>,
    /// The judgment a ground cell keeps of this walk's finding beneath it.
    judgment: Option<Judgment>,
    /// Whether the walk looked a type reference up, whose expansion the
    /// env decides.
    looked_up: bool,
    /// The open cells the walk is beneath, by address: one that flows
    /// into itself holds there nothing it does not hold outside.
    beneath: SmallVec<[usize; 4]>,
}

impl<T> Verdicts<T> {
    fn new() -> Self {
        Self {
            known: LPooled::take(),
            pending: LPooled::take(),
            depth: 0,
            read: usize::MAX,
            walked: LPooled::take(),
            judgment: None,
            looked_up: false,
            beneath: SmallVec::new(),
        }
    }

    /// A walk whose finding beneath a ground cell the cell keeps as `j`.
    fn judging(j: Judgment) -> Self {
        Self { judgment: Some(j), ..Self::new() }
    }

    /// `search` beneath `t`, once a walk where it is a shared node. What
    /// it finds is found for good; that it finds nothing is kept only
    /// where it read no application still being decided, whose verdict
    /// it would rest on. Inside an application being decided only an
    /// application is kept: its parameters are all searched at every
    /// meeting, and the composites there are the definition's own.
    fn search_once(&mut self, t: &Type, search: impl FnOnce(&mut Self) -> bool) -> bool {
        let Some(node) = super::node_addr(t) else { return search(self) };
        if let Some((_, found, looked_up)) = self.walked.get(&node) {
            self.looked_up |= *looked_up;
            return *found;
        }
        let outer = mem::replace(&mut self.read, usize::MAX);
        let looked_outer = mem::replace(&mut self.looked_up, false);
        let found = search(self);
        let looked_up = self.looked_up;
        self.looked_up |= looked_outer;
        let kept = self.depth == 0 || matches!(t, Type::Ref(_));
        if kept && (found || self.read >= self.depth) {
            self.walked.insert(node, (t.clone(), found, looked_up));
        }
        self.read = self.read.min(outer);
        found
    }

    /// Settle the provisional verdicts that read the application decided
    /// at `depth` as `t`: refuted, every one decided inside it may have
    /// assumed it and is dropped; confirmed outright, those that read it
    /// first are decided; confirmed provisionally, they read what it read.
    fn settle(&mut self, depth: usize, refuted: bool, read: usize) {
        let mut i = 0;
        while i < self.pending.len() {
            let (k, at) = &self.pending[i];
            let Some(Verdict::Provisional { read: r, .. }) = self.known.get_mut(k) else {
                self.pending.swap_remove(i);
                continue;
            };
            if refuted && *at > depth {
                self.known.remove(k);
                self.pending.swap_remove(i);
            } else if *r < depth || refuted {
                i += 1;
            } else if read < depth {
                *r = read;
                i += 1;
            } else {
                let (k, _) = self.pending.swap_remove(i);
                if let Some(v) = self.known.get_mut(&k)
                    && let Verdict::Provisional { t, .. } =
                        mem::replace(v, Verdict::Deciding(0))
                {
                    *v = Verdict::Decided(t)
                }
            }
        }
    }
}

/// `decide` the application `k` once per walk. A repeat while it is being
/// decided answers `cycle`, an assumption that holds coinductively for
/// `k` itself; a decision that read the assumption of an application
/// further out answers `cycle` provisionally, since that application may
/// yet fail it, and is settled when that application is.
fn decide_once<T: Clone + PartialEq>(
    seen: &mut Verdicts<T>,
    k: ShapeKey,
    cycle: T,
    decide: impl FnOnce(&mut Verdicts<T>) -> T,
) -> T {
    match seen.known.get(&k) {
        Some(Verdict::Deciding(depth)) => {
            seen.read = seen.read.min(*depth);
            cycle
        }
        Some(Verdict::Provisional { read, t }) => {
            seen.read = seen.read.min(*read);
            t.clone()
        }
        Some(Verdict::Decided(t)) => t.clone(),
        None => {
            let depth = seen.depth;
            seen.depth += 1;
            seen.known.insert(k.clone(), Verdict::Deciding(depth));
            let outer = mem::replace(&mut seen.read, usize::MAX);
            let t = decide(seen);
            seen.depth -= 1;
            let refuted = t != cycle;
            seen.settle(depth, refuted, seen.read);
            if seen.read < depth && !refuted {
                seen.known.insert(
                    k.clone(),
                    Verdict::Provisional { read: seen.read, t: t.clone() },
                );
                seen.pending.push((k, depth));
            } else {
                seen.known.insert(k, Verdict::Decided(t.clone()));
            }
            seen.read = seen.read.min(outer);
            t
        }
    }
}

impl Type {
    fn check_cast_int(
        &self,
        env: &Env,
        seen: &mut Verdicts<Option<ArcStr>>,
    ) -> Result<()> {
        ensure_sufficient(|| self.check_cast_inner(env, seen))
    }

    fn check_cast_inner(
        &self,
        env: &Env,
        seen: &mut Verdicts<Option<ArcStr>>,
    ) -> Result<()> {
        match self {
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(t) => t.check_cast_int(env, seen),
                None => bail!("can't cast a value to a type constructor"),
            },
            Type::Hole => bail!("can't cast a value to a type constructor"),
            Type::Primitive(_) | Type::Any => Ok(()),
            Type::Fn(_) => bail!("can't cast a value to a function"),
            Type::Bottom => bail!("can't cast a value to bottom"),
            Type::Abstract { params, .. } => {
                params.iter().try_for_each(|p| p.check_cast_int(env, seen))
            }
            Type::TVar(_) => match self.deref_cloned() {
                Some(t) => t.check_cast_int(env, seen),
                None => bail!("can't cast a value to a free type variable"),
            },
            Type::ByRef(..) => bail!("can't cast a reference"),
            Type::Ref(tr) => {
                let t = self.lookup_ref(env)?;
                let shape = tr
                    .params
                    .iter()
                    .map(|p| p.check_cast_int(env, seen).is_ok())
                    .collect();
                let Some(k) = tr.def_key().map(|k| (k, shape)) else {
                    return t.check_cast_int(env, seen);
                };
                let refused = decide_once(seen, k, None, |seen| {
                    t.check_cast_int(env, seen)
                        .err()
                        .map(|e| ArcStr::from(format_compact!("{e:#}").as_str()))
                });
                match refused {
                    None => Ok(()),
                    Some(why) => bail!("{why}"),
                }
            }
            t => {
                let mut r = Ok(());
                t.for_each_child(&mut |c| {
                    if r.is_ok() {
                        r = c.check_cast_int(env, seen)
                    }
                });
                r
            }
        }
    }

    pub fn check_cast(&self, env: &Env) -> Result<()> {
        self.check_cast_int(env, &mut Verdicts::new())
    }

    /// Whether a part of this type reads a number exactly: an integer, a
    /// decimal, or a duration, or an abstract type, whose `Cast` reads what
    /// it likes.
    pub fn holds_exact_number(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::Primitive(p) => {
                Some(p.intersects(Typ::integer() | Typ::Decimal | Typ::Duration))
            }
            Type::Abstract { .. } => Some(true),
            _ => None,
        })
    }

    /// Whether a value of this type can hold a reference, outside a
    /// function or an abstract type with no `Cast` implementation, which
    /// a cast never takes apart (one with an implementation may read its
    /// payload at its parameters). A cast refuses such a source: a
    /// reference names a cell, it is no data to read.
    #[doc(hidden)]
    pub fn holds_ref(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::ByRef(..) => Some(true),
            Type::Fn(_) => Some(false),
            Type::Abstract { id, params } if !env.casts_type(*id, params) => Some(false),
            _ => None,
        })
    }

    /// Whether this type holds an untestable form whose type parameters,
    /// signature, or referent cannot be verified by a runtime test over `Any`.
    fn holds_untestable_test_form(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::ByRef(Mutability::Mut, _) | Type::Fn(_) => Some(true),
            Type::ByRef(Mutability::Shared, inner) => {
                Some(!inner.contains(env, &Type::Any).unwrap_or(false))
            }
            Type::Abstract { id, params } => {
                Some(!params.is_empty() && !env.abstract_reps.contains_key(id))
            }
            _ => None,
        })
    }

    /// Whether a reference or untestable form this type test holds sits
    /// where `reaching` admits `Any`: there the test would take a value of
    /// another type with the same runtime form for its own.
    pub fn ref_over_any(&self, env: &Env, reaching: &Type) -> bool {
        // XCR gemini for gemini: [bug/critical] `Type::ref_over_any` has five soundness
        // gaps that let `select` type tests match untagged references or parameterized
        // Rust-backed abstracts through `Any`, bypassing static typing and panicking
        // the JIT runtime or corrupting typed containers. Its `expand` helper performs
        // only a single-hop `lookup_ref` (missing two-hop aliases to `Any`), omits
        // `Type::Primitive` values intersecting `SHARED_PRIMS` (`array`, `error`,
        // `map`, `Primitive`), omits `Type::App` (such as `'c: Collection` with
        // `'c<Any>`), exits `false` on unbound rigid `TVar`s via `deref_cloned()`
        // instead of checking `typed_bounds` (or conservatively treating unbounded
        // rigid vars as `Any`), and ignores parameterized Rust-backed abstracts
        // (`!params.is_empty() && !env.abstract_reps.contains_key(id)`, e.g.
        // `db::Tree<K, V>`) whose runtime representation carries only an id. Chase
        // heads through `resolved_head`, walk `typed_bounds` (treating unbounded rigid
        // vars as `Any`) on unbound `TVar`s, handle `Type::App` and `SHARED_PRIMS`
        // containers (`Array`/`Error`/`Map`), memoize visited pairs, and reject
        // parameterized Rust-backed abstracts wherever `reaching` admits `Any`. probe:
        // design/review-2026-12-12/repro/t-cast-ref-over-any-unsound.sh (t-cast-02)
        // 2026-12-13 gemini: Closed all five Type::ref_over_any gaps (aliases,
        // primitive containers, rigid/bound TVars, Fn, Rust-backed parameterized
        // abstracts) and added test_rep_collision/rep_collision_open_only. Pins:
        // typ::cast::tests::ref_over_any_covers_aliases_prim_containers_tvars_and_rust_abstracts,
        // lang::cr_select_cast::error_prim_holding_mut_ref_test_refused.
        fn widen_tvars(t: &Type) -> Option<Type> {
            ensure_sufficient(|| match t {
                Type::TVar(_) => Some(Type::Any),
                t => t.cow_children(&mut widen_tvars),
            })
        }
        fn step_reaching<'a>(env: &Env, t: &'a Type) -> Option<Cow<'a, Type>> {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => step_reaching(env, &b).map(|h| Cow::Owned(h.into_owned())),
                    None => Some(Cow::Borrowed(t)),
                },
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(f) => step_reaching(env, &f).map(|h| Cow::Owned(h.into_owned())),
                    None => Some(Cow::Borrowed(t)),
                },
                Type::Ref(_) => t.lookup_ref(env).ok().and_then(|u| {
                    step_reaching(env, &u).map(|h| Cow::Owned(h.into_owned()))
                }),
                Type::Hole | Type::Bound(_) => None,
                t => Some(Cow::Borrowed(t)),
            })
        }
        fn go(
            env: &Env,
            seen: &mut RepSeen,
            seen_tvars: &mut AHashSet<(Option<usize>, usize)>,
            p: &Type,
            r: &Type,
        ) -> bool {
            ensure_sufficient(|| {
                let at = seen.pair_at(env, p, r);
                walk(seen, at, false, |seen| {
                    let (Some(p_head), Some(r_head)) =
                        (resolved_head(env, p), step_reaching(env, r))
                    else {
                        return false;
                    };
                    let p_ref = &*p_head;
                    let r_ref = &*r_head;
                    if let Type::TVar(tv) = r_ref {
                        let key = (super::node_addr(p_ref), tv.cell_addr());
                        if !seen_tvars.insert(key) {
                            return false;
                        }
                        let bounds = tv.typed_bounds(env);
                        let res = if bounds.is_empty() {
                            tv.is_rigid()
                                && !(tv
                                    .cell_above()
                                    .contains(&Type::Bound(Bound::NoError))
                                    && error_only(env, p_ref))
                                && go(env, seen, seen_tvars, p_ref, &Type::Any)
                        } else {
                            bounds.iter().all(|b| go(env, seen, seen_tvars, p_ref, b))
                        };
                        seen_tvars.remove(&key);
                        seen.keep(Some(p_head));
                        seen.keep(Some(r_head));
                        return res;
                    }
                    if let Type::App(c, arg) = r_ref {
                        let res = if let Type::TVar(cv) = &**c
                            && cv.is_rigid()
                        {
                            let sealed: SmallVec<[super::TraitId; 2]> = cv
                                .cell_above()
                                .into_iter()
                                .filter_map(|b| match &b {
                                    Type::Ref(tr) => env.trait_of_ref(tr).filter(|id| {
                                        env.trait_def(*id).is_some_and(|td| td.sealed)
                                    }),
                                    _ => None,
                                })
                                .collect();
                            if sealed.is_empty() {
                                go(env, seen, seen_tvars, p_ref, &Type::Any)
                            } else {
                                sealed.iter().all(|id| {
                                    env.impls_of(*id).is_some_and(|list| {
                                        list.iter().any(|im| {
                                            let target = widen_tvars(&im.target)
                                                .unwrap_or_else(|| im.target.clone());
                                            target.fill_hole(arg).is_some_and(|filled| {
                                                go(env, seen, seen_tvars, p_ref, &filled)
                                            })
                                        })
                                    })
                                })
                            }
                        } else {
                            match p_ref {
                                Type::Map(pm) => {
                                    go(env, seen, seen_tvars, &pm.key, &Type::Any)
                                        || go(env, seen, seen_tvars, &pm.value, arg)
                                }
                                _ => Type::app_split(p_ref, env)
                                    .ok()
                                    .flatten()
                                    .is_some_and(|(_, pe)| {
                                        go(env, seen, seen_tvars, &pe, arg)
                                    }),
                            }
                        };
                        seen.keep(Some(p_head));
                        seen.keep(Some(r_head));
                        return res;
                    }
                    let node = super::node_addr(p_ref).zip(super::node_addr(r_ref));
                    let found = seen
                        .once(node, |seen| {
                            let hit = match (p_ref, r_ref) {
                                (_, Type::Any) => p_ref.holds_untestable_test_form(env),
                                (Type::Set(ps), _) => {
                                    ps.iter().any(|p| go(env, seen, seen_tvars, p, r_ref))
                                }
                                (_, Type::Set(rs)) => {
                                    rs.iter().any(|r| go(env, seen, seen_tvars, p_ref, r))
                                }
                                (Type::Tuple(ps), Type::Tuple(rs))
                                    if ps.len() == rs.len() =>
                                {
                                    ps.iter()
                                        .zip(rs.iter())
                                        .all(|(p, r)| p.may_pass_test(env, r))
                                        && ps
                                            .iter()
                                            .zip(rs.iter())
                                            .any(|(p, r)| go(env, seen, seen_tvars, p, r))
                                }
                                (Type::Array(p), Type::Array(r))
                                | (Type::List(p), Type::List(r))
                                | (Type::Error(p), Type::Error(r))
                                | (Type::ByRef(_, p), Type::ByRef(_, r)) => {
                                    go(env, seen, seen_tvars, p, r)
                                }
                                (Type::Array(pe), Type::Primitive(q))
                                    if q.contains(Typ::Array) =>
                                {
                                    go(env, seen, seen_tvars, pe, &Type::Any)
                                }
                                (Type::Error(pe), Type::Primitive(q))
                                    if q.contains(Typ::Error) =>
                                {
                                    go(env, seen, seen_tvars, pe, &Type::Any)
                                }
                                (Type::Map(pm), Type::Primitive(q))
                                    if q.contains(Typ::Map) =>
                                {
                                    go(env, seen, seen_tvars, &pm.key, &Type::Any)
                                        || go(
                                            env,
                                            seen,
                                            seen_tvars,
                                            &pm.value,
                                            &Type::Any,
                                        )
                                }
                                (
                                    Type::ByRef(..) | Type::Fn(_) | Type::Abstract { .. },
                                    Type::Primitive(q),
                                ) if q.contains(Typ::Abstract) => {
                                    p_ref.holds_untestable_test_form(env)
                                }
                                (Type::Struct(ps), Type::Struct(rs))
                                    if ps.len() == rs.len()
                                        && ps.iter().zip(rs.iter()).all(
                                            |((n, p, _), (m, r, _))| {
                                                n == m && p.may_pass_test(env, r)
                                            },
                                        ) =>
                                {
                                    ps.iter().zip(rs.iter()).any(
                                        |((_, p, _), (_, r, _))| {
                                            go(env, seen, seen_tvars, p, r)
                                        },
                                    )
                                }
                                (Type::Variant(pt, ps, _), Type::Variant(rt, rs, _))
                                    if pt == rt && ps.len() == rs.len() =>
                                {
                                    ps.iter()
                                        .zip(rs.iter())
                                        .all(|(p, r)| p.may_pass_test(env, r))
                                        && ps
                                            .iter()
                                            .zip(rs.iter())
                                            .any(|(p, r)| go(env, seen, seen_tvars, p, r))
                                }
                                (Type::Map(p), Type::Map(r)) => {
                                    go(env, seen, seen_tvars, &p.key, &r.key)
                                        || go(env, seen, seen_tvars, &p.value, &r.value)
                                }
                                _ => false,
                            };
                            hit.then_some(())
                        })
                        .is_some();
                    seen.keep(Some(p_head));
                    seen.keep(Some(r_head));
                    found
                })
            })
        }
        self.holds_untestable_test_form(env)
            && go(env, &mut RepSeen::default(), &mut LPooled::take(), self, reaching)
    }

    /// Whether `_`, bottom, stands in this type outside a function type,
    /// through the definitions it names.
    pub fn holds_bottom(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::Bottom => Some(true),
            Type::Fn(_) => Some(false),
            _ => None,
        })
    }

    /// Whether the type holds `Any` or an open cell anywhere: a part a
    /// value-level predicate cannot be decided of.
    #[doc(hidden)]
    pub fn holds_unknown(&self, env: &Env) -> bool {
        self.holds_unknown_in(env, &mut Verdicts::judging(Judgment::HoldsUnknown))
    }

    /// Whether a value of this type can hold a function outside an
    /// abstract type: a runtime type test tells a function from a value
    /// but not one signature from another.
    #[doc(hidden)]
    pub fn holds_fn(&self, env: &Env) -> bool {
        self.holds_fn_in(env, &mut Verdicts::judging(Judgment::HoldsFn))
    }

    fn holds_fn_in(&self, env: &Env, seen: &mut Verdicts<bool>) -> bool {
        self.holds(env, seen, &|t| match t {
            Type::Fn(_) => Some(true),
            Type::Abstract { .. } => Some(false),
            _ => None,
        })
    }

    fn holds_unknown_in(&self, env: &Env, seen: &mut Verdicts<bool>) -> bool {
        self.holds(env, seen, &|t| match t {
            Type::Any => Some(true),
            Type::TVar(tv) if tv.binding().is_none() => Some(true),
            Type::Primitive(p) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                Some(true)
            }
            _ => None,
        })
    }

    /// Whether a value of this type can hold a reference, a function or
    /// `Any` anywhere: what a builtin given one may reach through.
    #[doc(hidden)]
    pub fn reaches_out(&self, env: &Env) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::ByRef(..) | Type::Fn(_) | Type::Any => Some(true),
            Type::Primitive(p) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                Some(true)
            }
            _ => None,
        })
    }

    /// Whether a value of this type can hold an abstract value, whose
    /// core-trait impls (`Eq`, `Ord`, `Display`) a comparison or a print
    /// runs.
    #[doc(hidden)]
    pub fn holds_abstract(&self, env: &Env) -> bool {
        // XCR gemini for gemini: [bug/high] `Type::Primitive(p)` intersecting
        // `SHARED_PRIMS | Typ::Abstract` (`array`, `error`, `Primitive`, `NotNull`,
        // `Typ::Map`) can hold arbitrary `Any` elements—including abstract values with
        // custom `Eq`/`Ord`/`Display`, references, and functions—yet `holds_abstract`,
        // `holds_unknown_in`, `reaches_out`, `compared_ref`, and `map_refs` all omit it
        // (and `fusion::lowering::map_key_holds_abstract` omits `Typ::Map`). As a
        // result, `Equality::of` (`node::op`) and `fusion::lowering::meets_abstract`
        // skip value hooks on `array`/`error` values (breaking custom `Eq`/`Ord`,
        // causing interp/JIT divergence on `Display` and `Map<error, _>`, and allowing
        // `par_loop::run` and `analysis` fork checks to treat them as
        // abstract/ref-free). Likewise, aliased place references inside `array`/`error`
        // compare `false` under `==`, `r == ar` (`ar: [array, &i64] = [r]`) wrongly
        // evaluates to `true`, moving place refs go unwatched, and `<` or `Map<array,
        // _>` silently orders references instead of rejecting them. Handle
        // `Type::Primitive(p) if p.intersects(SHARED_PRIMS | Typ::Abstract)` as `true`
        // in `holds_abstract`, `holds_unknown_in`, `reaches_out`, and `compared_ref`,
        // route it through `map_any_refs` in `map_refs`, and return `true` for
        // `Typ::Map` in `map_key_holds_abstract`. probe:
        // design/review-2026-12-12/repro/t-cast-prim-array-hooks-refs.sh (t-cast-03)
        // 2026-12-13 gemini: Included SHARED_PRIMS | Typ::Abstract in holds_abstract,
        // holds_unknown_in, reaches_out, compared_ref, and map_refs
        // (map_key_holds_abstract in fusion/lowering.rs is owned by Wave 2-B). Pins:
        // typ::cast::tests::primitive_shared_prims_report_abstract_unknown_and_strip_marked_abstract,
        // lang::cr_select_cast::primitive_array_and_error_honor_hooks_and_aliased_place_refs.
        self.holds(env, &mut Verdicts::judging(Judgment::HoldsAbstract), &|t| match t {
            Type::Abstract { .. } | Type::Any => Some(true),
            Type::Primitive(p) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                Some(true)
            }
            _ => None,
        })
    }

    /// Whether a value of this type can hold an abstract value that
    /// crosses no data: a Rust-backed one, or a Graphix one with no `Cast`
    /// implementation. No cast or read reaches one and no writer writes
    /// it.
    pub fn holds_uncastable(&self, env: &Env) -> bool {
        self.uncastable(env).is_some()
    }

    /// Whether `Data ⊇ self` holds as the type stands: no reference, no
    /// function and no abstract type [`Self::holds_uncastable`] refuses;
    /// open cells hold (a bind hands them the conjunct).
    pub(crate) fn data_holds(&self, env: &Env) -> bool {
        !self.holds_beyond_data(env, false)
    }

    /// Whether `Concrete ⊇ self` holds as the type stands: [`Self::data_holds`]
    /// and no ⊥ (a value read from data can't be any of them), judged
    /// through type references; bound cells by their bindings, open cells
    /// admitted.
    pub(crate) fn concrete_holds(&self, env: &Env) -> bool {
        !self.holds_beyond_data(env, true)
    }

    /// Whether some part of this type is no data: a reference, a function,
    /// an abstract type with no cast, or, with `bottom`, ⊥.
    fn holds_beyond_data(&self, env: &Env, bottom: bool) -> bool {
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::ByRef(..) | Type::Fn(_) => Some(true),
            Type::Bottom => bottom.then_some(true),
            Type::Abstract { id, params } if !env.casts_type(*id, params) => Some(true),
            _ => None,
        })
    }

    /// The first abstract type [`Self::holds_uncastable`] finds.
    pub fn uncastable(&self, env: &Env) -> Option<Type> {
        self.uncastable_but(env, &|_| false)
    }

    /// Every abstract type this type names, through its definitions.
    pub(crate) fn abstract_ids(&self, env: &Env, out: &mut Vec<AbstractId>) {
        let out = std::cell::RefCell::new(out);
        self.holds(env, &mut Verdicts::new(), &|t| {
            if let Type::Abstract { id, .. } = t {
                out.borrow_mut().push(*id);
            }
            None
        });
    }

    /// [`Self::uncastable`], passing over the abstract types `skip` says.
    pub(crate) fn uncastable_but(
        &self,
        env: &Env,
        skip: &dyn Fn(AbstractId) -> bool,
    ) -> Option<Type> {
        let found = std::cell::RefCell::new(None);
        self.holds(env, &mut Verdicts::new(), &|t| match t {
            Type::Abstract { id, params }
                if !env.casts_type(*id, params) && !skip(*id) =>
            {
                *found.borrow_mut() = Some(t.clone());
                Some(true)
            }
            _ => None,
        });
        found.into_inner()
    }

    /// Whether some part of this type is one `leaf` says yes to; `leaf`
    /// stops the walk at a part it decides.
    fn holds(
        &self,
        env: &Env,
        seen: &mut Verdicts<bool>,
        leaf: &dyn Fn(&Type) -> Option<bool>,
    ) -> bool {
        ensure_sufficient(|| {
            #[cfg(test)]
            HOLDS_STEPS.with(|n| n.set(n.get() + 1));
            if let Some(v) = leaf(self) {
                return v;
            }
            match self {
                // with no application in progress, what a ground cell's
                // binding holds rests on nothing the walk assumed
                Type::TVar(tv)
                    if seen.depth == 0
                        && let Some(j) = seen.judgment
                        && let Some(found) = tv.ground_holds(j, |b| {
                            let outer = mem::replace(&mut seen.looked_up, false);
                            let found = b.holds(env, seen, leaf);
                            let keep = !seen.looked_up;
                            seen.looked_up |= outer;
                            (found, keep)
                        }) =>
                {
                    found
                }
                // an open cell will hold what bounds it from below
                Type::TVar(tv) => match self.deref_cloned() {
                    Some(t) => t.holds(env, seen, leaf),
                    None => tv.open_cell().is_some_and(|c| {
                        let addr = c.cell_addr();
                        if seen.beneath.contains(&addr) {
                            return false;
                        }
                        seen.beneath.push(addr);
                        let found =
                            c.cell_lower().iter().any(|l| l.holds(env, seen, leaf));
                        seen.beneath.pop();
                        found
                    }),
                },
                // an open constructor is unknown like an open cell: its
                // argument decides
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(f) => f.holds(env, seen, leaf),
                    None => a.holds(env, seen, leaf),
                },
                Type::Ref(tr) => seen.search_once(self, |seen| {
                    seen.looked_up = true;
                    let Some(resolved) = tr.resolve_in(env) else { return false };
                    if tr.params.len() != resolved.params().len() {
                        return false;
                    }
                    let shape =
                        tr.params.iter().map(|p| p.holds(env, seen, leaf)).collect();
                    decide_once(seen, (resolved.def_key(), shape), false, |seen| {
                        let Ok(t) = self.lookup_ref(env) else { return false };
                        t.holds(env, seen, leaf)
                    })
                }),
                t => seen.search_once(t, |seen| {
                    let mut r = false;
                    t.for_each_child(&mut |c| r = r || c.holds(env, seen, leaf));
                    r
                }),
            }
        })
    }

    /// Refuse statically when `src` forces an abstract value with no `Cast`
    /// implementation into a part of `self` that does not admit it directly.
    pub fn check_cast_from(&self, env: &Env, src: &Type) -> Result<()> {
        if let Some(bad) = uncastable_source(
            env,
            &mut RepSeen::default(),
            &mut SmallVec::new(),
            self,
            src,
        ) {
            format_with_flags(PrintFlag::DerefTVars, || {
                bail!("can't cast {src} to {self}: {bad} has no Cast implementation")
            })?
        }
        Ok(())
    }

    fn cast_int(
        &self,
        env: &Env,
        cx: &mut CastCx,
        src: Option<&Type>,
        v: &Value,
    ) -> Cast {
        ensure_sufficient(|| self.cast_inner(env, cx, src, v))
    }

    fn cast_out_abstract(
        &self,
        env: &Env,
        cx: &mut CastCx,
        g: &abstract_value::GxAbstract,
        v: &Value,
    ) -> Cast {
        // XCR gemini for gemini: [bug/high] The `abstract_value::MAX_DEPTH` cycle guard
        // in `Type::cast_out_abstract` lives on the local `CastCx` (reset to 0 on every
        // re-entrant `cast<T>(..)` call inside a `Cast` hook), and
        // `Type::cast_abstract` has no depth guard around `abstract_value::from_value`.
        // A re-entrant `Cast` impl (such as `from_value = |v| cast<Loop>(v)` or
        // `to_value` calling `cast`) bypasses `MAX_DEPTH`, recursively compiles fresh
        // `HookSite` node graphs inside a single uninterruptible cycle, hangs past
        // interrupts, and leaks memory at ~400 MB/s until OOM. Track cast recursion
        // depth in a thread-local `Cell<usize>` with an RAII restore guard across both
        // `cast_out_abstract` (wrapping `to_value` and its recursive `cast_int`) and
        // `cast_abstract` (wrapping `abstract_value::from_value`), returning
        // `InvalidCast` past `MAX_DEPTH`. probe:
        // design/review-2026-12-12/repro/t-cast-cast-reentrant-oom.gx (t-cast-08)
        // 2026-12-13 gemini: Guarded cast_abstract re-entry with thread-local
        // CAST_ABSTRACT_DEPTH capped at MAX_DEPTH so cyclic Cast::from_value returns
        // InvalidCast cleanly. Pin:
        // lang::cr_select_cast::reentrant_cast_returns_invalid_cast_cleanly.
        let depth = CAST_ABSTRACT_DEPTH.with(|c| c.get());
        if depth >= abstract_value::MAX_DEPTH {
            return Err(self.cast_fail(
                format!(
                    "{} is written as data more than {} abstract values deep",
                    g.name,
                    abstract_value::MAX_DEPTH
                ),
                v,
            ));
        }
        let _restore = crate::Restore::replace(&CAST_ABSTRACT_DEPTH, depth + 1);
        let data = match g.to_value() {
            None => return Err(self.cast_fail("it has no Cast implementation", v)),
            Some(CastHook::Representation) => g.payload.clone(),
            Some(CastHook::Ran(None)) => {
                return Err(self.cast_fail("its Cast implementation produced nothing", v));
            }
            Some(CastHook::Ran(Some(d))) => d,
        };
        let r = cx.over_built(|cx| self.cast_int(env, cx, None, &data));
        r.map(|c| Some(c.unwrap_or(data)))
    }

    fn cast_fail(&self, why: impl Into<Cow<'static, str>>, v: &Value) -> CastFail {
        CastFail {
            why: why.into(),
            to: self.clone(),
            v: v.clone(),
            path: None,
            told: false,
        }
    }

    fn cast_inner(
        &self,
        env: &Env,
        cx: &mut CastCx,
        src: Option<&Type>,
        v: &Value,
    ) -> Cast {
        match self {
            Type::App(c, a) => {
                return match Type::app_filled(c, a) {
                    Some(t) => t.cast_int(env, cx, src, v),
                    None => {
                        cx.transparent = false;
                        Ok(if cx.input == CastInput::Marked {
                            strip_abstract_markers(v)
                        } else {
                            None
                        })
                    }
                };
            }
            Type::TVar(tv) => {
                return match tv.binding() {
                    Some(t) => t.cast_int(env, cx, src, v),
                    None => {
                        cx.transparent = false;
                        Ok(if cx.input == CastInput::Marked {
                            strip_abstract_markers(v)
                        } else {
                            cx.float_of(v)
                        })
                    }
                };
            }
            // `cx` is the current path, not a visited set: a name met
            // again on the same value expands without consuming it.
            Type::Ref(tr) => {
                let Some(key) = ref_key(tr).map(|k| (k, (v as *const Value).addr()))
                else {
                    return Err(self.cast_fail("undefined type", v));
                };
                let Some(t) = cx.expand(env, self, tr) else {
                    return Err(self.cast_fail("undefined type", v));
                };
                if !cx.hist.insert(key.clone()) {
                    cx.cuts += 1;
                    return Err(
                        self.cast_fail("the type recurses without consuming it", v)
                    );
                }
                let r = t.cast_int(env, cx, src, v);
                cx.hist.remove(&key);
                return r;
            }
            Type::Hole => {
                cx.transparent = false;
                return Err(self.cast_fail("a type constructor", v));
            }
            Type::Bound(_) => {
                cx.transparent = false;
                return Err(self.cast_fail("a constraint", v));
            }
            // XCR gemini for gemini: [bug/high] Under `CastInput::Marked` (`pack::read`
            // and `db`), `Type::cast_inner` returns decoded values verbatim for
            // `Type::Any` (and `Type::Bottom` / unbound `Type::TVar`) without stripping
            // or rejecting `rep::Kind::Abstract` wire tags (`[AMARK, name, data]`).
            // Reading packed abstract values into any `Concrete + NoError` container
            // holding `Any` (such as `Array<Any>`, `{x: Any}`, or `Map<string, Any>`)
            // leaks raw `Kind::Abstract` arrays into live Graphix, violating the
            // invariant that live abstracts remain `GxAbstract`: the leaked value
            // prints as `M(42)` yet fails `== M(42)`, matches no `select` arm other
            // than `_`, and fails `cast<i64>` despite `impl Cast for M {}`. Similarly,
            // `abstract_value::to_marked_data` tags nested abstracts returned by a
            // custom `Cast::to_value` so `pack::read` passes a raw `Kind::Abstract`
            // into `Outer::from_value(v: Any)`, breaking `cast<i64>(v)` that succeeds
            // under `json`/`toml`/`sys::net`. Decide whether `Type::Any` on
            // `CastInput::Marked` should recursively strip `Kind::Abstract` to its
            // inner data or reject it with `InvalidCast`, and whether nested abstracts
            // inside custom `from_value` data in `pack`/`db` should match `Form::Data`.
            // probe: design/review-2026-12-12/repro/t-rep-kind-abstract-leak-any.gx
            // (t-rep-04)
            // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — recursively strip
            // rep::Kind::Abstract wire markers to their inner data when casting into
            // Type::Any (and Bottom/unbound TVar) under CastInput::Marked, and align
            // abstract_value::to_marked_data with Form::Data for custom
            // Cast::from_value so nested abstracts are written bare (matching
            // json/toml/sys::net).
            // 2026-12-13 gemini: Recursively stripped Kind::Abstract wire markers into
            // inner data for Type::Any/Bottom/unbound TVar under CastInput::Marked and
            // aligned custom Cast::to_value/from_value via
            // ValueHookDispatch::read_as_rep and Forms::KeepBareAbstract. Pins:
            // typ::cast::tests::primitive_shared_prims_report_abstract_unknown_and_strip_marked_abstract,
            // lang::cr_select_cast::pack_read_any_strips_abstract_marker_and_custom_cast_sees_bare_nested.
            Type::Bottom | Type::Any => {
                cx.transparent = false;
                return Ok(if cx.input == CastInput::Marked {
                    strip_abstract_markers(v)
                } else {
                    cx.float_of(v)
                });
            }
            Type::ByRef(..) => {
                cx.transparent = false;
                return Err(self.cast_fail("a reference can't be read from data", v));
            }
            Type::Abstract { id, .. } => {
                let tr = mem::replace(&mut cx.transparent, false);
                let wrapped = matches!(cx.input, CastInput::Text { .. })
                    && (!tr || *id == AbstractId::transparent());
                return self.cast_abstract(env, cx, v, wrapped);
            }
            Type::Set(_) => {
                cx.transparent = false;
                if let Some(g) = abstract_value::get(v) {
                    return match self.is_a(env, v) {
                        true => Ok(None),
                        false => self.cast_out_abstract(env, cx, g, v),
                    };
                }
            }
            _ => {
                cx.transparent = false;
                if let Some(g) = abstract_value::get(v) {
                    return self.cast_out_abstract(env, cx, g, v);
                }
            }
        }
        match self {
            Type::App(..)
            | Type::TVar(_)
            | Type::Ref(_)
            | Type::Hole
            | Type::Bound(_)
            | Type::Bottom
            | Type::Any
            | Type::ByRef(..)
            | Type::Abstract { .. } => unreachable!("handled above"),
            Type::Fn(_) => match v {
                Value::Abstract(a) if AbstractTypeRegistry::is_a(a, "lambda") => Ok(None),
                _ => Err(self.cast_fail("not a function", v)),
            },
            Type::Primitive(s) => {
                if !s.intersects(Typ::integer() | Typ::Decimal | Typ::Duration)
                    && let Some(f) = cx.float_of(v)
                {
                    let c = self.cast_inner(env, cx, src, &f)?;
                    return Ok(Some(c.unwrap_or(f)));
                }
                // a tuple, struct, variant or list is no primitive; a bare
                // variant reads as a string by its tag
                if rep::kind(v).is_some() {
                    return match rep::variant(v) {
                        Some((tag, [])) if s.contains(Typ::String) => {
                            Ok(Some(Value::String(tag.clone())))
                        }
                        _ => Err(self.cast_fail("no primitive holds it", v)),
                    };
                }
                if s.contains(Typ::get(v)) {
                    if cx.input == CastInput::Marked
                        && matches!(v, Value::Array(_) | Value::Map(_) | Value::Error(_))
                    {
                        return Ok(strip_abstract_markers(v));
                    }
                    return Ok(None);
                }
                if let Value::Error(_) = v {
                    return Err(self.cast_fail("an error is not data", v));
                }
                if let Value::Abstract(_) = v {
                    return Err(
                        self.cast_fail("an abstract value has no primitive form", v)
                    );
                }
                // the value's class, then the class of the scalar text parses
                // as, then the rest; a real value, or text that parses as one,
                // tries the reals of each first
                let parsed = match s.intersects(text_scalars()) {
                    true => cx.scalar(v),
                    false => None,
                };
                let like = parsed.as_ref().unwrap_or(v);
                let own = own_class(v);
                let as_parsed =
                    parsed.as_ref().map_or(BitFlags::empty(), own_class) & !own;
                let reals = match Typ::get(like).is_real() {
                    true => Typ::real(),
                    false => BitFlags::empty(),
                };
                let kind = || NumKind::of(Typ::get(like));
                let to = |t| convert_text(v.clone(), t, |_| parsed.clone());
                let mut refused = false;
                let read = [own, as_parsed, !own & !as_parsed]
                    .into_iter()
                    .find_map(|class| {
                        let tier = *s & class;
                        let members = (tier & reals).iter().chain((tier & !reals).iter());
                        let mut exact = members.clone().filter_map(|t| {
                            to(t).filter(|c| holds_exactly(v, parsed.as_ref(), c))
                        });
                        exact
                            .next()
                            .or_else(|| {
                                (cx.holds >= Holds::Rounded)
                                    .then(|| {
                                        members.clone().filter(|t| t.is_real()).find_map(
                                            |t| {
                                                to(t).filter(|c| {
                                                    holds_rounded(v, parsed.as_ref(), c)
                                                })
                                            },
                                        )
                                    })
                                    .flatten()
                            })
                            .or_else(|| {
                                (cx.holds >= Holds::Partly)
                                    .then(|| {
                                        members.clone().find_map(|t| {
                                            to(t).filter(|c| {
                                                let o = overflowed(v, parsed.as_ref(), c);
                                                refused |= o;
                                                !o
                                            })
                                        })
                                    })
                                    .flatten()
                            })
                    })
                    .or_else(|| {
                        (refused && cx.holds == Holds::Overflowed)
                            .then(|| {
                                [own, as_parsed, !own & !as_parsed].into_iter().find_map(
                                    |class| {
                                        let tier = *s & class;
                                        (tier & reals)
                                            .iter()
                                            .chain((tier & !reals).iter())
                                            .find_map(to)
                                    },
                                )
                            })
                            .flatten()
                    });
                cx.overflow_refused |= refused;
                match read {
                    Some(c) => {
                        if cx.in_union {
                            cx.nums.read(&c, kind)
                        }
                        Ok(Some(c))
                    }
                    None => Err(self.cast_fail("no primitive conversion", v)),
                }
            }
            Type::Error(e) => {
                let src = src_head(cx, src, env, v);
                let src = match &src {
                    Some(Type::Error(s)) => Some(&**s),
                    _ => None,
                };
                match v {
                    Value::Error(inner) => Ok(e
                        .cast_int(env, cx, src, inner)?
                        .map(|c| Value::Error(c.into()))),
                    // data is never read into an error
                    v => Err(self.cast_fail("not an error", v)),
                }
            }
            // a list reads as the array of its elements, a map as the
            // array of its (key, value) pairs
            Type::Array(et) => {
                let src = src_head(cx, src, env, v);
                let src = match &src {
                    Some(Type::Array(s) | Type::List(s)) => Some(&**s),
                    _ => None,
                };
                match v {
                    v if list::is_list(v) => {
                        let mut out: LPooled<Vec<Value>> = LPooled::take();
                        for (i, el) in list::heads(v).enumerate() {
                            let c = et
                                .cast_int(env, cx, src, el)
                                .map_err(|e| e.under(Step::Index(i)))?;
                            out.push(c.unwrap_or_else(|| el.clone()));
                        }
                        Ok(Some(Value::Array(ValArray::from_iter_exact(out.drain(..)))))
                    }
                    v if let Some(elts) = rep::array_elems(v) => Ok(cast_elts(
                        &elts[..],
                        |v| v,
                        |i, _| Step::Index(i),
                        |_, el| et.cast_int(env, cx, src, el),
                    )?
                    .map(|mut a| Value::Array(ValArray::from_iter_exact(a.drain(..))))),
                    Value::Map(m) => {
                        let mut out: LPooled<Vec<Value>> = LPooled::take();
                        for (k, val) in m.into_iter() {
                            let pair = rep::tuple([k.clone(), val.clone()]);
                            let c = cx
                                .over_built(|cx| et.cast_int(env, cx, None, &pair))
                                .map_err(|e| e.under(Step::Key(k.clone())))?;
                            out.push(c.unwrap_or(pair));
                        }
                        Ok(Some(Value::Array(ValArray::from_iter_exact(out.drain(..)))))
                    }
                    v => Err(self.cast_fail("not an array", v)),
                }
            }
            Type::List(et) => {
                let src = src_head(cx, src, env, v);
                let src = match &src {
                    Some(Type::Array(s) | Type::List(s)) => Some(&**s),
                    _ => None,
                };
                match v {
                    v if list::is_list(v) => {
                        let mut out: LPooled<Vec<Value>> = LPooled::take();
                        let mut changed = false;
                        for (i, el) in list::heads(v).enumerate() {
                            let read = et
                                .cast_int(env, cx, src, el)
                                .map_err(|e| e.under(Step::Index(i)))?;
                            match read {
                                Some(c) => {
                                    changed = true;
                                    out.push(c)
                                }
                                None => out.push(el.clone()),
                            }
                        }
                        Ok(changed.then(|| list::from_iter(out.drain(..))))
                    }
                    v if let Some(elts) = rep::array_elems(v) => {
                        let mut out: LPooled<Vec<Value>> = LPooled::take();
                        for (i, el) in elts.iter().enumerate() {
                            let c = et
                                .cast_int(env, cx, src, el)
                                .map_err(|e| e.under(Step::Index(i)))?;
                            out.push(c.unwrap_or_else(|| el.clone()));
                        }
                        Ok(Some(list::from_iter(out.drain(..))))
                    }
                    v => Err(self.cast_fail("not a list", v)),
                }
            }
            Type::Map(m) => {
                let MapType { key, value } = &**m;
                let src = src_head(cx, src, env, v);
                let (ks, vs) = match &src {
                    Some(Type::Map(s)) => (Some(&s.key), Some(&s.value)),
                    _ => (None, None),
                };
                let check_keys = cx.check_keys && key.orders_refs(env);
                let mut entry = |k: &Value,
                                 v: &Value|
                 -> std::result::Result<_, CastFail> {
                    let under = |e: CastFail| e.under(Step::Key(k.clone()));
                    let ck = key.cast_int(env, cx, ks, k).map_err(under)?;
                    if check_keys
                        && !crate::reference::orderable(ck.as_ref().unwrap_or(k))
                    {
                        return Err(self.cast_fail(
                            "references have no order, including under Any",
                            k,
                        ));
                    }
                    let cv = value.cast_int(env, cx, vs, v).map_err(under)?;
                    Ok((ck.is_some() || cv.is_some()).then(|| {
                        (ck.unwrap_or_else(|| k.clone()), cv.unwrap_or_else(|| v.clone()))
                    }))
                };
                match v {
                    Value::Map(m) => {
                        let mut out: LPooled<Vec<(Value, Value)>> = LPooled::take();
                        let mut changed = false;
                        for (k, v) in m.into_iter() {
                            match entry(k, v)? {
                                Some(kv) => {
                                    changed = true;
                                    out.push(kv)
                                }
                                None => out.push((k.clone(), v.clone())),
                            }
                        }
                        if !changed {
                            return Ok(None);
                        }
                        let n = out.len();
                        let map = map_from_entries(out.drain(..));
                        match map.len() == n {
                            true => Ok(Some(Value::Map(map))),
                            false => Err(self.cast_fail("two keys cast to one key", v)),
                        }
                    }
                    v if let Some(a) = rep::array_elems(v) => {
                        let mut out: LPooled<Vec<(Value, Value)>> = LPooled::take();
                        for p in a.iter() {
                            match rep::read_tuple(p).map(|p| p.elems()) {
                                Some(p @ [_, _]) => {
                                    let kv = entry(&p[0], &p[1])?;
                                    out.push(
                                        kv.unwrap_or_else(|| {
                                            (p[0].clone(), p[1].clone())
                                        }),
                                    )
                                }
                                _ => {
                                    return Err(
                                        self.cast_fail("expected an array of pairs", v)
                                    );
                                }
                            }
                        }
                        let n = out.len();
                        let map = map_from_entries(out.drain(..));
                        match map.len() == n {
                            true => Ok(Some(Value::Map(map))),
                            false => Err(self.cast_fail("two keys cast to one key", v)),
                        }
                    }
                    _ => Err(self.cast_fail("not a map", v)),
                }
            }
            Type::Tuple(ts) => {
                let src = src_head(cx, src, env, v);
                let ss = match &src {
                    Some(Type::Tuple(ss)) if ss.len() == ts.len() => Some(ss),
                    _ => None,
                };
                match rep::read_tuple(v) {
                    Some(parts) if parts.elems().len() == ts.len() => {
                        let elts = parts.elems();
                        let cast = cast_elts(
                            elts,
                            |v| v,
                            |i, _| Step::Part(i),
                            |i, el| ts[i].cast_int(env, cx, ss.map(|ss| &ss[i]), el),
                        )?;
                        Ok(match (cast, parts.held()) {
                            (None, true) => None,
                            (None, false) => Some(rep::tuple(elts.iter().cloned())),
                            (Some(mut a), _) => Some(rep::tuple(a.drain(..))),
                        })
                    }
                    Some(_) => Err(self.cast_fail("tuple size mismatch", v)),
                    None => Err(self.cast_fail("not a tuple", v)),
                }
            }
            Type::Struct(ts) => {
                let Some(parts) = rep::read_struct(v) else {
                    return Err(self.cast_fail("not a struct", v));
                };
                let elts = parts.elems();
                let mut fields: SmallVec<[(&ArcStr, &Value); 8]> =
                    match elts.iter().map(rep::field).collect::<Option<_>>() {
                        Some(f) => f,
                        None => {
                            return Err(self.cast_fail("expected an array of pairs", v));
                        }
                    };
                let mut sorted = fields.is_sorted_by_key(|(n, _)| *n);
                if !sorted {
                    fields.sort_by_key(|(n, _)| *n);
                }
                // a field the data omits reads as null where its type admits
                // null (an optional field, a key a document leaves out); one
                // the type does not name is dropped where the cast reads the
                // fields it names, which keeps part of the value
                static NULL: Value = Value::Null;
                let mut omitted: SmallVec<[(usize, Option<Value>); 2]> = SmallVec::new();
                let as_named = fields.len() == ts.len()
                    && ts.iter().zip(fields.iter()).all(|((n, _, _), (f, _))| n == *f);
                if !as_named {
                    let drops =
                        cx.unnamed == Unnamed::Dropped && cx.holds >= Holds::Partly;
                    let unnamed = |n: &ArcStr, last: Option<&ArcStr>| match last {
                        Some(l) if l == n => {
                            Err(self
                                .cast_fail(format!("the field {n} is given twice"), v))
                        }
                        _ if drops => Ok(()),
                        _ => {
                            Err(self.cast_fail(format!("the type names no field {n}"), v))
                        }
                    };
                    let mut filled: SmallVec<[(&ArcStr, &Value); 8]> = SmallVec::new();
                    let mut have = fields.iter().copied().peekable();
                    for (i, (fname, ftyp, _)) in ts.iter().enumerate() {
                        while let Some((n, _)) = have.next_if(|(n, _)| *n < fname) {
                            unnamed(n, filled.last().map(|(l, _)| *l))?
                        }
                        match have.next_if(|(n, _)| *n == fname) {
                            Some(field) => filled.push(field),
                            None => match ftyp.cast_int(env, cx, None, &NULL) {
                                Ok(read) => {
                                    omitted.push((i, read));
                                    filled.push((fname, &NULL))
                                }
                                Err(_) => {
                                    let why = format!("the field {fname} is missing");
                                    return Err(self.cast_fail(why, v));
                                }
                            },
                        }
                    }
                    for (n, _) in have {
                        unnamed(n, filled.last().map(|(l, _)| *l))?
                    }
                    fields = filled;
                    sorted = false;
                }
                let src = src_head(cx, src, env, v);
                let ss = match &src {
                    Some(Type::Struct(ss)) if ss.len() == ts.len() => Some(ss),
                    _ => None,
                };
                let cast = cast_elts(
                    &fields[..],
                    |(_, fv)| *fv,
                    |_, (n, _)| Step::Field((*n).clone()),
                    |i, fv| match omitted.iter_mut().find(|(j, _)| *j == i) {
                        Some((_, read)) => Ok(read.take()),
                        None => ts[i].1.cast_int(env, cx, ss.map(|ss| &ss[i].1), fv),
                    },
                )?;
                if sorted && cast.is_none() && parts.held() {
                    return Ok(None);
                }
                let mut out: LPooled<Vec<Value>> = LPooled::take();
                for (i, (n, fv)) in fields.iter().enumerate() {
                    let fv = match &cast {
                        Some(c) => c[i].clone(),
                        None => (*fv).clone(),
                    };
                    out.push(rep::make_field((*n).clone(), fv));
                }
                Ok(Some(rep::structure_of_fields(out.drain(..))))
            }
            Type::Variant(tag, ts, _) if ts.is_empty() => match rep::read_variant(v) {
                Some((t, parts)) if t == tag && parts.elems().is_empty() => {
                    Ok((!parts.held()).then(|| rep::make_variant(tag.clone(), [])))
                }
                _ => Err(self.cast_fail("variant tag mismatch", v)),
            },
            Type::Variant(tag, ts, _) => {
                let src = src_head(cx, src, env, v);
                let ss = match &src {
                    Some(Type::Variant(stag, ss, _))
                        if stag == tag && ss.len() == ts.len() =>
                    {
                        Some(ss)
                    }
                    _ => None,
                };
                let payload = |i: usize| ss.map(|ss| &ss[i]);
                let read = rep::read_variant(v);
                match (read, rep::array_elems(v)) {
                    (Some((t, parts)), _) if parts.elems().len() == ts.len() => {
                        if t != tag {
                            return Err(self.cast_fail("variant tag mismatch", v));
                        }
                        let elts = parts.elems();
                        let cast = cast_elts(
                            elts,
                            |v| v,
                            |i, _| Step::Part(i),
                            |i, el| ts[i].cast_int(env, cx, payload(i), el),
                        )?;
                        Ok(match (cast, parts.held()) {
                            (None, true) => None,
                            (None, false) => {
                                Some(rep::make_variant(tag.clone(), elts.iter().cloned()))
                            }
                            (Some(mut a), _) => {
                                Some(rep::make_variant(tag.clone(), a.drain(..)))
                            }
                        })
                    }
                    (Some((t, _)), _) if t != tag => {
                        Err(self.cast_fail("variant tag mismatch", v))
                    }
                    (Some(_), _) => Err(self.cast_fail("variant length mismatch", v)),
                    _ => Err(self.cast_fail("not a variant", v)),
                }
            }
            // The members of the value's class come first: one it already
            // inhabits, a tuple or a struct its unmarked data reads back as,
            // then the rest of the class; then, for text, the members of the
            // class of the scalar it parses as; then the rest. Within each, a
            // member that holds the value exactly comes before one that holds
            // it rounded to a real's precision, and that before one that
            // would drop part of it (a fraction, a sub-second part)
            // (`Holds`); short of a dropped part, one keeping every number an
            // integer or a real as it was before one reading one across
            // (`Choice`). An infinity a finite value overflows to comes after
            // every group.
            Type::Set(ts) => {
                // XCR gemini for gemini: [bug/high] The `Type::Set` memoization cache
                // `cx.read` in `Type::cast_inner` is keyed only by
                // `(ts.as_ptr().addr(), v_addr, cx.holds)` and omits whether `src` is
                // present (and the resulting `(array, array_converts)` flags derived
                // from `src_head`). When an earlier union member drops `src` to `None`
                // (such as a tuple member reading an unmarked array element), caches a
                // tuple reading for a nested union `U`, and fails on a later element, a
                // subsequent union member that preserves `src` (such as `List<U>`) hits
                // the poisoned cache entry and returns the wrong variant/shape. Include
                // `src.is_some()` (or the resolved `(array, array_converts)` state from
                // `src_head`) in the `cx.read` cache key. probe:
                // design/review-2026-12-12/repro/t-cast-set-memo-src-poison.gx
                // (t-cast-04)
                // 2026-12-13 gemini: Included source-type presence in CastCx::read
                // memoization keys so failed src-constrained members never poison later
                // List/Set members. Pin:
                // lang::cr_select_cast::cast_set_memo_does_not_poison_list_after_failed_tuple.
                let (array, array_converts) = match rep::array_elems(v) {
                    None => (false, false),
                    Some(_) if cx.input == CastInput::Marked => (true, true),
                    Some(_) => match src_head(cx, src, env, v) {
                        Some(Type::Array(ref elem)) => (
                            true,
                            !matches!(
                                rep_head(env, elem).as_deref(),
                                None | Some(Type::Any)
                            ),
                        ),
                        _ => (false, false),
                    },
                };
                let src_bits = (src.is_some() as u8)
                    | ((array as u8) << 1)
                    | ((array_converts as u8) << 2);
                let key = (cx.in_union && cx.built == 0).then(|| {
                    (ts.as_ptr().addr(), (v as *const Value).addr(), cx.holds, src_bits)
                });
                if let Some(k) = &key
                    && let Some((_, r, d)) = cx.read.get(k)
                {
                    let (r, d) = (r.clone(), *d);
                    cx.nums.add(d);
                    return r;
                }
                let base = cx.nums;
                let (in_union, cuts) = (mem::replace(&mut cx.in_union, true), cx.cuts);
                let r = self.cast_member(env, cx, src, v, ts, array, array_converts);
                cx.in_union = in_union;
                if let Some(k) = key
                    && cx.cuts == cuts
                {
                    cx.read.insert(k, (self.clone(), r.clone(), cx.nums.since(base)));
                }
                r
            }
        }
    }

    /// The abstract type `self`'s reading of `v`. Text (`wrapped`) holds
    /// it as an object of one entry keyed by the type's name, the data
    /// inside; `Transparent<T>` holds what `T` holds there without the
    /// object. A written `from_value` reads the data inside as a cast of
    /// data does, nested abstract values bare, as the writer writes them.
    fn cast_abstract(
        &self,
        env: &Env,
        cx: &mut CastCx,
        v: &Value,
        wrapped: bool,
    ) -> Cast {
        ensure_sufficient(|| {
            let Type::Abstract { id, params } = self else {
                unreachable!("an abstract type")
            };
            let Some(rep) = env.abstract_reps.get(id) else {
                // a Rust-backed abstract is Rust's: only its own values
                return match self.is_a(env, v) {
                    true => Ok(None),
                    false => match abstract_value::get(v) {
                        Some(g) => self.cast_out_abstract(env, cx, g, v),
                        None => Err(self.cast_fail("not this abstract type", v)),
                    },
                };
            };
            if self.is_a(env, v) {
                return Ok(None);
            }
            if !wrapped && let Some(g) = abstract_value::get(v) {
                return self.cast_out_abstract(env, cx, g, v);
            }
            let wrap = |payload: Option<Value>, data: &Value| {
                for p in params.iter() {
                    p.seed_refs(env);
                }
                Ok(Some(abstract_value::wrap(
                    *id,
                    rep.name.clone(),
                    params.clone(),
                    payload.unwrap_or_else(|| data.clone()),
                )))
            };
            let inner = || rep.instantiate_with(params);
            // XCR gemini for gemini: [bug/critical] When `wrapped` is true and `self` is
            // `Transparent`, `Type::cast_abstract` instantiates the inner representation,
            // strips `Type::Ref` via `rep_head`, and calls `t.cast_abstract` directly
            // instead of routing back through `Type::cast_int`. This bypasses both
            // `CastCx::hist` (causing infinite recursion and a stack-overflow abort on
            // contractive recursive `Transparent` aliases such as `type Loop =
            // Transparent<Loop>` under `json::read` or `toml::read`, whereas
            // `cast<Loop>(1)` cleanly returns `InvalidCast`) and `stack::ensure_sufficient`
            // (letting finite deep `Transparent` chains overflow the stack). Guard
            // `Type::cast_abstract` with `stack::ensure_sufficient` and preserve
            // `CastCx::hist` cycle detection across `Transparent` unwrapping so recursive
            // non-consuming `Transparent` types return `InvalidCast` instead of aborting.
            // probe: design/review-2026-12-12/repro/x-stack-transparent-cast-loop.gx
            // (x-stack-01)
            // 2026-12-13 gemini: Cleared cx.transparent across Transparent::from_value
            // recursion and guarded cast_abstract with ensure_sufficient so cyclic
            // Transparent<T> under json::read returns InvalidCast without stack overflow.
            // Pin:
            // lang::cr_select_cast::recursive_transparent_json_read_returns_invalid_cast.
            if wrapped && *id == AbstractId::transparent() {
                let prev = mem::replace(&mut cx.transparent, true);
                let payload = inner().cast_int(env, cx, None, v);
                cx.transparent = prev;
                return wrap(payload?, v);
            }
            let v = match wrapped {
                false => match rep::abstract_data(v) {
                    Some((name, inside)) if *name == rep.name => inside,
                    Some((name, _)) => {
                        return Err(self
                            .cast_fail(format!("expected {}, got {name}", rep.name), v));
                    }
                    None => v,
                },
                true => match unwrapped(&rep.name, v) {
                    Some(inside) => inside,
                    None => {
                        return Err(self.cast_fail(
                            format!("expected an object whose one key is {}", rep.name),
                            v,
                        ));
                    }
                },
            };
            let stripped;
            let v = if cx.input == CastInput::Marked
                && !env.read_as_representation_type(*id, params)
            {
                if let Some(s) = strip_abstract_markers(v) {
                    stripped = s;
                    &stripped
                } else {
                    v
                }
            } else {
                v
            };
            let depth = CAST_ABSTRACT_DEPTH.with(|c| c.get());
            if depth >= abstract_value::MAX_DEPTH {
                return Err(self.cast_fail(
                    format!(
                        "{} is read from data more than {} abstract values deep",
                        rep.name,
                        abstract_value::MAX_DEPTH
                    ),
                    v,
                ));
            }
            let _restore = crate::Restore::replace(&CAST_ABSTRACT_DEPTH, depth + 1);
            match abstract_value::from_value(self, v) {
                None => Err(self.cast_fail("it has no Cast implementation", v)),
                Some(CastHook::Ran(None)) => {
                    Err(self.cast_fail("its Cast implementation produced nothing", v))
                }
                Some(CastHook::Ran(Some(Value::Error(e)))) => {
                    Err(CastFail { told: true, ..self.cast_fail(refusal(&e), v) })
                }
                Some(CastHook::Ran(Some(r))) => Ok(Some(r)),
                Some(CastHook::Representation) => {
                    wrap(inner().cast_int(env, cx, None, v)?, v)
                }
            }
        })
    }

    /// The union `ts`'s reading of `v`, as `cast_int` takes one, over its
    /// members past every union in them ([`members_by_class`]): when `v`
    /// is statically an array (`array`), an array member it inhabits; else
    /// a member whose tag it carries; else the members of `v`'s class (for
    /// unmarked data a tuple of its length and then a struct first), then
    /// for text the members of the class of the scalar it parses as, then
    /// the rest, each group as [`Self::tier`] reads it.
    #[allow(clippy::too_many_arguments)]
    fn cast_member(
        &self,
        env: &Env,
        cx: &mut CastCx,
        src: Option<&Type>,
        v: &Value,
        ts: &[Type],
        array: bool,
        converts: bool,
    ) -> Cast {
        #[cfg(test)]
        CAST_MEMBERS.with(|n| n.set(n.get() + 1));
        let own = match rep::kind(v) {
            None => own_class(v),
            Some(_) => BitFlags::empty(),
        };
        let mut members: SmallVec<[Cow<Type>; 8]> = SmallVec::new();
        let by_class = |classes, out: &mut SmallVec<_>| {
            let mut named: LPooled<Vec<RefKey>> = LPooled::take();
            for t in ts.iter() {
                members_by_class(env, Cow::Borrowed(t), out, &mut named, 0)
            }
            merge_primitives(classes, out)
        };
        by_class([own, BitFlags::empty()], &mut members);
        // text parses only where a member may read the scalar it parses as
        let parsed = match v {
            Value::String(_) if members.iter().any(|t| takes_scalar(env, t)) => {
                cx.scalar(v)
            }
            _ => None,
        };
        let as_parsed = parsed.as_ref().map_or(BitFlags::empty(), own_class) & !own;
        if !as_parsed.is_empty() {
            members.clear();
            by_class([own, as_parsed], &mut members);
        }
        let ts = || members.iter().map(|t| &**t);
        let marked = cx.input == CastInput::Marked;
        let arrays: SmallVec<[&Type; 4]> = match array {
            false => SmallVec::new(),
            true => ts()
                .filter(|t| match rep_head(env, t).as_deref() {
                    Some(Type::Array(_)) => true,
                    Some(Type::Primitive(p)) => p.contains(Typ::Array),
                    _ => false,
                })
                .collect(),
        };
        let (own_arrays, rest_arrays): (SmallVec<[&Type; 4]>, SmallVec<[&Type; 4]>) =
            match marked || converts {
                false => (SmallVec::new(), SmallVec::new()),
                true => arrays.iter().copied().partition(|t| in_own_class(env, cx, t, v)),
            };
        let mut refused = None;
        if marked {
            match self.tier(
                env,
                cx,
                src,
                v,
                &[&own_arrays, &rest_arrays],
                true,
                &Holds::KEEPING,
            ) {
                Ok(r) => return Ok(r),
                Err(e) => deepest(&mut refused, e),
            }
        } else {
            match self.tier(env, cx, src, v, &[&arrays], false, &Holds::KEEPING) {
                Ok(r) => return Ok(r),
                Err(e) => deepest(&mut refused, e),
            }
            if converts {
                match self.tier(env, cx, src, v, &[&own_arrays], true, &Holds::KEEPING) {
                    Ok(r) => return Ok(r),
                    Err(e) => deepest(&mut refused, e),
                }
            }
        }
        // a member whose tag the value carries is tried first; on refusal
        // fall through so a member the value already inhabits can still read it
        let tagged: SmallVec<[&Type; 4]> =
            ts().filter(|t| carries_tag(env, t, v)).collect();
        let mut tagged_refused = None;
        if !tagged.is_empty() {
            match self.tier(env, cx, src, v, &[&tagged], true, &Holds::KEEPING) {
                Ok(r) => return Ok(r),
                Err(e) => {
                    if e.as_ref().is_some_and(|e| e.depth() == 0) {
                        tagged_refused = e;
                    } else {
                        deepest(&mut refused, e);
                    }
                }
            }
        }
        // a writer wrote the tuple or the struct the data reads back as
        let rank = |cx: &mut CastCx, t: &Type| match (v, rep_head(env, t).as_deref()) {
            (Value::Array(a), Some(Type::Tuple(es)))
                if rep::kind(v).is_none()
                    && es.len() == a.len()
                    && es
                        .iter()
                        .zip(a.iter())
                        .all(|(e, x)| in_own_class(env, cx, e, x)) =>
            {
                Some(0)
            }
            (Value::Array(a), Some(Type::Struct(fs)))
                if rep::kind(v).is_none() && fields_in_own_class(env, cx, fs, a) =>
            {
                Some(1)
            }
            _ => None,
        };
        let mut groups: [SmallVec<[&Type; 4]>; 5] = Default::default();
        for t in ts() {
            if tagged.iter().any(|u| std::ptr::eq(*u, t))
                || (!marked
                    && converts
                    && rest_arrays.iter().any(|u| std::ptr::eq(*u, t)))
            {
                continue;
            }
            let g = match rank(cx, t) {
                Some(r) => r,
                None if in_own_class(env, cx, t, v) => 2,
                None if parsed
                    .as_ref()
                    .is_some_and(|p| cx.over_built(|cx| in_own_class(env, cx, t, p))) =>
                {
                    3
                }
                None => 4,
            };
            groups[g].push(t)
        }
        let [tuples, structs, own, as_parsed, rest] = groups;
        let rest_tier: &[&SmallVec<[&Type; 4]>] = match !marked && converts {
            true => &[&rest_arrays, &rest],
            false => &[&rest],
        };
        for tier in [&[&tuples, &structs, &own][..], &[&as_parsed], rest_tier] {
            match self.tier(env, cx, src, v, tier, true, &Holds::KEEPING) {
                Ok(r) => return Ok(r),
                Err(e) => deepest(&mut refused, e),
            }
        }
        let none = SmallVec::new();
        let (last_own_arr, last_rest_arr) = match marked || converts {
            true => (&own_arrays, &rest_arrays),
            false => (&none, &none),
        };
        let last = [
            &tagged,
            last_own_arr,
            &tuples,
            &structs,
            &own,
            &as_parsed,
            last_rest_arr,
            &rest,
        ];
        if cx.overflow_refused {
            match self.tier(env, cx, src, v, &last, true, &[Holds::Overflowed]) {
                Ok(r) => return Ok(r),
                Err(e) => deepest(&mut refused, e),
            }
        }
        match refused {
            Some(e) if e.depth() > 0 => Err(e),
            _ => match tagged_refused {
                Some(e) => Err(e),
                None => Err(self.cast_fail("no member admits it", v)),
            },
        }
    }

    /// The reading of `v` by the members `groups` hold, each of `rounds`
    /// up to `cx.holds` in turn: a member that holds `v` as it is, else what the
    /// round's [`Choice`] took, offered each member's conversion (only
    /// where `converts`) in order, a group at a time, the next group only
    /// where the choice may still change. `Err` when no round read it,
    /// with the refusal raised deepest in `v` when a member was tried.
    fn tier(
        &self,
        env: &Env,
        cx: &mut CastCx,
        src: Option<&Type>,
        v: &Value,
        groups: &[&SmallVec<[&Type; 4]>],
        converts: bool,
        rounds: &[Holds],
    ) -> std::result::Result<Option<Value>, Option<CastFail>> {
        if groups.iter().all(|g| g.is_empty()) {
            return Err(None);
        }
        let outer = cx.holds;
        let mut refused = None;
        for &holds in rounds {
            if holds > outer {
                break;
            }
            cx.holds = holds;
            let mut choice = Choice::new(cx);
            for group in groups.iter() {
                for t in group.iter() {
                    match cx.trial(env, t, src, v) {
                        (Ok(None), d) => {
                            cx.holds = outer;
                            cx.nums.add(d);
                            return Ok(None);
                        }
                        (Ok(Some(c)), d) if converts => choice.offer(c, d),
                        (Ok(Some(_)), _) => (),
                        (Err(e), _) => deepest(&mut refused, Some(e)),
                    }
                }
                if choice.settled() {
                    break;
                }
            }
            cx.holds = outer;
            if let Some(c) = choice.take(cx) {
                return Ok(Some(c));
            }
        }
        Err(refused)
    }

    /// Cast `v` of unknown static type to this type; a failure is the
    /// `InvalidCast` error value. An unmarked array reads as a writer's
    /// data: a union reads it as a tagged variant, a tuple or a struct
    /// before an array.
    pub fn cast_value(&self, env: &Env, v: Value) -> Value {
        self.cast_with(env, None, v, CastInput::Data, true, Unnamed::Refused)
            .unwrap_or_else(|e| e)
    }

    /// Read binary data whose composite kinds are preserved: an unmarked
    /// array is an array, including at nested union positions.
    pub fn cast_marked_value(&self, env: &Env, v: Value) -> Value {
        self.cast_with(env, None, v, CastInput::Marked, true, Unnamed::Refused)
            .unwrap_or_else(|e| e)
    }

    /// [`Self::cast_value`] with its refusal apart from a cast value that
    /// is an error: `Err` is the `InvalidCast` error value.
    pub fn try_cast_value(&self, env: &Env, v: Value) -> Result<Value, Value> {
        self.cast_with(env, None, v, CastInput::Data, true, Unnamed::Refused)
    }

    /// A cast with its input format and static map-key check decision.
    /// `check_keys` may be false only when the target contains neither Any
    /// nor an abstract type whose representation a cast can enter. A
    /// static source `src` decides whether an unmarked array is an array or
    /// a writer's data: a union reads an array as an array member it
    /// inhabits first.
    pub fn cast_with(
        &self,
        env: &Env,
        src: Option<&Type>,
        v: Value,
        input: CastInput,
        check_keys: bool,
        unnamed: Unnamed,
    ) -> Result<Value, Value> {
        let mut cx = CastCx::new(input, check_keys, unnamed);
        match self.cast_int(env, &mut cx, src, &v) {
            Ok(None) => Ok(v),
            Ok(Some(v)) => Ok(v),
            Err(e) => Err(errf!(CAST_ERR_TAG, "{e}")),
        }
    }

    fn is_a_int(
        &self,
        env: &Env,
        hist: &mut IsAHist,
        flags: BitFlags<IsAFlags>,
        v: &Value,
    ) -> bool {
        ensure_sufficient(|| self.is_a_int_inner(env, hist, flags, v))
    }

    fn is_a_int_inner(
        &self,
        env: &Env,
        hist: &mut IsAHist,
        flags: BitFlags<IsAFlags>,
        v: &Value,
    ) -> bool {
        match self {
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(t) => t.is_a_int(env, hist, flags, v),
                None => !flags.contains(IsAFlags::Strict),
            },
            Type::Hole | Type::Bound(_) => false,
            // `hist` is the current path, not a visited set: a repeat
            // on the path is a name expanding without consuming value
            // structure; a repeat off the path is union backtracking.
            // a test commits nothing, and expands each ref once a walk
            Type::Ref(tr) => {
                let def =
                    tr.def_key().or_else(|| tr.resolve_in(env).map(|r| r.def_key()));
                let Some(def) = def else { return false };
                let rk = (def, (*tr.params).as_ptr().addr());
                let t = match hist.expanded.get(&rk) {
                    Some((_, t)) => t.clone(),
                    None => {
                        let t = self.lookup_ref_with(env, false).ok().flatten();
                        hist.expanded.insert(rk, (tr.params.clone(), t.clone()));
                        t
                    }
                };
                let Some(t) = t else { return false };
                let key = (rk, (v as *const Value).addr());
                match hist.met.entry(key) {
                    Entry::Occupied(e) => match *e.get() {
                        Met::Decided(r) => return r,
                        Met::OnPath => {
                            hist.cuts += 1;
                            return false;
                        }
                    },
                    Entry::Vacant(e) => {
                        e.insert(Met::OnPath);
                    }
                }
                #[cfg(test)]
                IS_A_NAMES.with(|n| n.set(n.get() + 1));
                let cuts = hist.cuts;
                let r = t.is_a_int(env, hist, flags, v);
                match hist.cuts == cuts {
                    true => hist.met.insert(key, Met::Decided(r)),
                    false => hist.met.remove(&key),
                };
                r
            }
            Type::Primitive(t) => rep::kind(v).is_none() && t.contains(Typ::get(&v)),
            // XCR gemini for gemini: [bug/critical] `IsAFlags::MatchAbstract` (passed by
            // `PatternNode::shape_matches` and `graphix_inferred_type_matches` for
            // every inferred select arm predicate) breaks runtime type-checking in both
            // `Value::Abstract` branches of `Type::is_a_int_inner`. In the `GxAbstract`
            // branch it skips checking `g.params` against `params`, and because
            // `Select::update` eagerly evaluates every guarded arm whose
            // `shape_matches` returns true even when an earlier arm matched, a `W<&mut
            // string>` or `Box<string>` enters a later guarded arm narrowed to `W<&mut
            // i64>` or `Box<i64>`, writing wrong types into slots and panicking
            // `FusedKernel`. In the non-`GxAbstract` branch it bypasses the `a.id()`
            // UUID check and accepts any `Value::Abstract` (references, lambdas,
            // markers, or unrelated Rust-backed abstracts like `sys::io::Stdout`) even
            // for a Graphix-backed abstract or `sys::io::CursorMut`, causing interp/JIT
            // divergence or panicking Interp. Remove `IsAFlags::MatchAbstract` from the
            // non-`GxAbstract` arm (requiring `!env.abstract_reps.contains_key(id)` and
            // matching `a.id()`) and enforce `GxAbstract` parameter checks strictly on
            // inferred arm predicates too. probe:
            // design/review-2026-12-12/repro/t-cast-match-abstract-unsound.sh
            // (t-cast-01)
            // 2026-12-13 gemini: Eric ruled (2026-12-13): Language Simplification 3 —
            // make select arm guards strictly sequential in Select::update (never bind
            // or evaluate arm i's guard when an earlier arm 0..i-1 already matched and
            // passed its guard) and delete IsAFlags::MatchAbstract so runtime is_a
            // always checks GxAbstract params and Rust abstract UUIDs.
            // 2026-12-13 gemini: Deleted IsAFlags::MatchAbstract and switched
            // shape_matches and graphix_inferred_type_matches to plain Type::is_a so
            // abstract parameter invariants and GxAbstract tags are always verified.
            // Pins:
            // typ::cast::tests::is_a_rejects_bottom_and_strictly_checks_abstracts,
            // lang::cr_select_cast::inferred_abstract_predicate_strictly_checks_params_and_non_gx_abstract.
            Type::Abstract { id, params } => match v {
                Value::Abstract(a) => {
                    match a.downcast_ref::<crate::abstract_value::GxAbstract>() {
                        Some(g) => {
                            g.id == *id
                                && g.params.len() == params.len()
                                // parameters are invariant: each one equal,
                                // but a ⊥ the representation only reads is
                                // below every type, as the check reads it
                                && params.iter().zip(g.params.iter()).enumerate().all(
                                    |(i, (p, gp))| {
                                        let holds = |a: &Type, b: &Type| {
                                            a.decided_holds(env, b).unwrap_or(false)
                                        };
                                        super::bounds::bottom_below(env, id, i, gp)
                                            || (holds(p, gp) && holds(gp, p))
                                    },
                                )
                        }
                        None => {
                            !env.abstract_reps.contains_key(id)
                                && a.id().as_u64_pair().1 == id.inner()
                        }
                    }
                }
                _ => false,
            },
            Type::Any => !flags.contains(IsAFlags::Strict),
            // `Any` elements: test the runtime class without walking.
            Type::Array(et)
                if matches!(&**et, Type::Any) && !flags.contains(IsAFlags::Strict) =>
            {
                rep::array_elems(v).is_some()
            }
            Type::Array(et) => match rep::array_elems(v) {
                Some(a) => a.iter().all(|v| et.is_a_int(env, hist, flags, v)),
                None => false,
            },
            Type::List(et)
                if matches!(&**et, Type::Any) && !flags.contains(IsAFlags::Strict) =>
            {
                list::is_list(v)
            }
            // Walk the spine iteratively (heads recurse).
            Type::List(et) => {
                let mut cur = v;
                loop {
                    if list::is_nil(cur) {
                        break true;
                    }
                    match list::split(cur) {
                        Some((h, t)) => {
                            if !et.is_a_int(env, hist, flags, h) {
                                break false;
                            }
                            cur = t;
                        }
                        None => break false,
                    }
                }
            }
            Type::Map(m)
                if matches!(m.key, Type::Any)
                    && matches!(m.value, Type::Any)
                    && !flags.contains(IsAFlags::Strict) =>
            {
                matches!(v, Value::Map(_))
            }
            Type::Map(t) => match v {
                Value::Map(m) => m.into_iter().all(|(k, v)| {
                    t.key.is_a_int(env, hist, flags, k)
                        && t.value.is_a_int(env, hist, flags, v)
                }),
                _ => false,
            },
            Type::Error(e) => match v {
                Value::Error(v) => e.is_a_int(env, hist, flags, v),
                _ => false,
            },
            Type::ByRef(..) => crate::reference::cell(v).is_some(),
            Type::Tuple(ts) => match rep::tuple_elems(v) {
                Some(elts) => {
                    elts.len() == ts.len()
                        && ts
                            .iter()
                            .zip(elts.iter())
                            .all(|(t, v)| t.is_a_int(env, hist, flags, v))
                }
                _ => false,
            },
            Type::Struct(ts) => match rep::struct_fields(v) {
                Some(elts) => {
                    elts.len() == ts.len()
                        && ts.iter().zip(elts.iter()).all(|((n, t, _), v)| {
                            match rep::field(v) {
                                Some((key, v)) => {
                                    n == key && t.is_a_int(env, hist, flags, v)
                                }
                                None => false,
                            }
                        })
                }
                _ => false,
            },
            Type::Variant(tag, ts, _) => match rep::variant(v) {
                Some((t, payload)) => {
                    t == tag
                        && payload.len() == ts.len()
                        && ts
                            .iter()
                            .zip(payload)
                            .all(|(t, v)| t.is_a_int(env, hist, flags, v))
                }
                None => false,
            },
            Type::TVar(tv) => match tv.binding() {
                None => !flags.contains(IsAFlags::Strict),
                Some(t) => t.is_a_int(env, hist, flags, v),
            },
            Type::Fn(_) => match v {
                Value::Abstract(a) if AbstractTypeRegistry::is_a(a, "lambda") => true,
                _ => false,
            },
            // XCR gemini for gemini: [bug/critical] In a non-strict
            // `Type::is_a_int_inner` walk (select type tests), `Type::Bottom` returns
            // `true` for every runtime value, matching any value at a `_` position
            // inside a typedef body such as `type AnyErr = Error<_>`, `type C =
            // Array<_>`, or recursive `type B = [`Node(B), `Box(Array<_>), `Leaf]`.
            // Because neither `Solving::tested` nor `Type::blind_bottoms` expands
            // `Type::Ref`, select narrowing (`Solving::both_in`, and `ti-01`'s
            // `Solving::has_untestable_form`/`Solving::leaks_form` in
            // `Solving::paired`) treats the typedef's `Type::Bottom` as uninhabited
            // rather than an untestable wildcard. This lets an `Error<string>` or
            // `Array<i64>` pass the runtime test while statically narrowing to `Bottom`
            // (flowing into `i64` or `Array<string>`), panicking `FusedKernel` or
            // aborting with UB via a misaligned `ArcStr` pointer dereference (`0x2a`).
            // Return `false` for `Type::Bottom` in `Type::is_a_int_inner` (syntactic
            // `_` and unbound test variables are already blinded to `Type::Any` by
            // `Solving::tested` and `Type::blind_bottoms`), and avoid unwrapping
            // top-level `Type::Ref` in `PatternNode::compile_int_inner` before blinding
            // so top-level and nested typedef `_` behave consistently. probe:
            // design/review-2026-12-12/repro/x-xcr-bounds-ti01-bottom-typedef-ub.gx
            // (x-xcr-bounds-01)
            // 2026-12-13 gemini: Made Type::Bottom return false in is_a_int
            // unconditionally and preserved top-level Type::Ref in PatternNode::compile
            // so Bottom-containing typedefs never match runtime values. Pins:
            // typ::cast::tests::is_a_rejects_bottom_and_strictly_checks_abstracts,
            // lang::cr_select_cast::bottom_inside_typedef_body_never_matches_at_runtime.
            Type::Bottom => false,
            Type::Set(ts) => ts.iter().any(|t| t.is_a_int(env, hist, flags, v)),
        }
    }

    /// `self`, a written test, with every ⊥ outside a function type, a
    /// cell bound to it included, as `Any`; `None` where none holds one.
    /// A test passes every value at either, but a union keeps `Any` where
    /// it drops ⊥: `['b, null]`, `'b` the test's own variable left at ⊥,
    /// would read as `null` alone, under a name (`Opt<'b>` over `type
    /// Opt<'x> = ['x, null]`) in the node-walk's test and anywhere in a
    /// fused arm's layout of what it binds.
    pub fn blind_bottoms(&self) -> Option<Type> {
        /// The shared nodes holding nothing to change, those of 16 nodes
        /// or more: a small test takes no table.
        struct Clean {
            nodes: super::Lazy<AHashSet<usize>>,
            steps: u32,
        }
        fn go(t: &Type, clean: &mut Clean) -> Option<Type> {
            clean.steps += 1;
            ensure_sufficient(|| match t {
                Type::Bottom => Some(Type::Any),
                Type::TVar(tv) => go(&tv.binding()?, clean),
                Type::Fn(_) => None,
                t => {
                    let node = super::node_addr(t);
                    if let Some(n) = &node
                        && clean.nodes.get().is_some_and(|c| c.contains(n))
                    {
                        return None;
                    }
                    let from = clean.steps;
                    let blind = t.cow_children(&mut |c| go(c, clean));
                    if blind.is_none()
                        && clean.steps - from >= 16
                        && let Some(n) = node
                    {
                        clean.nodes.get_mut().insert(n);
                    }
                    blind
                }
            })
        }
        go(self, &mut Clean { nodes: super::Lazy::new(), steps: 0 })
    }

    /// True if v is structurally compatible with the type.
    pub fn is_a(&self, env: &Env, v: &Value) -> bool {
        self.is_a_int(env, &mut IsAHist::default(), BitFlags::empty(), v)
    }

    /// [`Self::is_a`] with flags.
    pub fn is_a_with(&self, env: &Env, flags: BitFlags<IsAFlags>, v: &Value) -> bool {
        self.is_a_int(env, &mut IsAHist::default(), flags, v)
    }

    /// The shallow discriminator for a select arm's INFERRED type
    /// predicate: `self` with every payload position replaced by `Any`,
    /// when the outermost shape alone tells `self`'s values apart from
    /// the other members of `scrutinee`. `None` keeps the full walk
    /// (members not enumerable, two share a shape, a union below the top
    /// whose members share one, which a nested structure test cannot tell
    /// apart, or no payload, or the one member of a shape is one `self`
    /// cannot match). Sound only for inferred predicates, which typecheck
    /// unified against their member; explicit `x as T` stays strict.
    pub fn shallow_discriminant(&self, env: &Env, scrutinee: &Type) -> Option<Type> {
        ShallowScrutinee::new(scrutinee.clone()).discriminant(env, self)
    }
}

/// The scrutinee and its referenced definitions must stay fixed while these facts are used.
#[derive(Debug)]
pub struct ShallowScrutinee {
    typ: Type,
    members: OnceLock<Option<SmallVec<[Type; 8]>>>,
    facts: OnceLock<Option<ScrutineeFacts>>,
}

/// The scrutinee's flattened members.
#[derive(Debug)]
struct ScrutineeFacts {
    members: Box<[(Type, MemberFacts)]>,
}

impl ScrutineeFacts {
    /// `p`, of the facts `pf`, shallowed against the member it meets. The
    /// shape decides `p` only where one member has it and `p` can match
    /// that member (an instance's scrutinee may be another member of
    /// `p`'s shape): `None` elsewhere.
    fn shallow(
        &self,
        env: &Env,
        p: &Type,
        pf: &MemberFacts,
        memo: &mut ShallowMemo,
    ) -> Option<Type> {
        let mut shaped = self.members.iter().filter(|(_, mf)| facts_overlap(pf, mf));
        match (shaped.next(), shaped.next()) {
            (Some((m, _)), None) if p.could_pass(env, m).unwrap_or(false) => {
                Some(shallowify(env, p, m, true, memo).0)
            }
            _ => None,
        }
    }
}

impl ShallowScrutinee {
    pub fn new(typ: Type) -> Self {
        Self { typ, members: OnceLock::new(), facts: OnceLock::new() }
    }

    pub fn members(&self, env: &Env) -> Option<&[Type]> {
        self.members
            .get_or_init(|| {
                let mut members = SmallVec::new();
                self.typ.union_members(env, &mut members).ok()?;
                Some(members)
            })
            .as_deref()
    }

    fn facts(&self, env: &Env) -> Option<&ScrutineeFacts> {
        self.facts
            .get_or_init(|| {
                let mut scrut: LPooled<Vec<Type>> = LPooled::take();
                flatten_union_members(&self.typ, env, &mut scrut)?;
                let mut walked = ShapeSeen::default();
                let collides = scrut.iter().any(|m| {
                    m.try_for_each_child(&mut |c| match shapes_collide(
                        c,
                        env,
                        &mut walked,
                    ) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break()
                });
                if collides {
                    return None;
                }
                let members = scrut.iter().map(|m| (m.clone(), member_facts(m)));
                Some(ScrutineeFacts { members: members.collect() })
            })
            .as_ref()
    }

    pub fn discriminant(&self, env: &Env, predicate: &Type) -> Option<Type> {
        let mut preds: LPooled<Vec<Type>> = LPooled::take();
        flatten_union_members(predicate, env, &mut preds)?;
        if preds.iter().all(|p| member_facts(p).exact) {
            return None;
        }
        let sfacts = self.facts(env)?;
        let mut memo = ShallowMemo::default();
        let mut out: LPooled<Vec<Type>> = LPooled::take();
        for p in preds.iter() {
            let pf = member_facts(p);
            if pf.exact {
                out.push(p.clone());
                continue;
            }
            out.push(sfacts.shallow(env, p, &pf, &mut memo)?);
        }
        Some(if out.len() == 1 {
            out.pop().unwrap()
        } else {
            Type::Set(GcSlice::from_iter(out.drain(..)))
        })
    }
}

/// What an [`any_part`] search has walked: the applications, and
/// the shared nodes, each held so its address stays its own.
#[derive(Default)]
struct ShapeSeen {
    walked: LPooled<AHashSet<RefKey>>,
    nodes: LPooled<AHashMap<usize, Type>>,
}

/// Whether `found` holds of `t` or of a part of it below no part it rules
/// out (`Some(false)`). An application is walked once a search, and so is
/// a shared node.
fn any_part(
    t: &Type,
    env: &Env,
    seen: &mut ShapeSeen,
    found: fn(&Type, &Env) -> Option<bool>,
) -> bool {
    #[cfg(test)]
    SHAPE_STEPS.with(|n| n.set(n.get() + 1));
    if let Some(addr) = type_addr(t) {
        match seen.nodes.entry(addr) {
            Entry::Occupied(_) => return false,
            Entry::Vacant(e) => {
                e.insert(t.clone());
            }
        }
    }
    ensure_sufficient(|| match t {
        Type::Ref(tr) => {
            let Some(resolved) = tr.resolve_in(env) else { return false };
            let key = (resolved.def_key(), tr.params.clone());
            if !seen.walked.insert(key) {
                return false;
            }
            let Ok(x) = t.lookup_ref(env) else { return false };
            any_part(&x, env, seen, found)
        }
        Type::TVar(tv) => match tv.binding() {
            Some(b) => any_part(&b, env, seen, found),
            None if !tv.is_rigid() && tv.level() == super::tvar::Level::Generic => {
                let lowers = tv.cell_lower();
                match lowers.as_slice() {
                    [] => false,
                    [one] => any_part(one, env, seen, found),
                    many => {
                        let u = Type::Set(GcSlice::from_iter(many.iter().cloned()));
                        any_part(&u, env, seen, found)
                    }
                }
            }
            None => false,
        },
        Type::App(c, a) if let Some(f) = Type::app_filled(c, a) => {
            any_part(&f, env, seen, found)
        }
        t => found(t, env).unwrap_or_else(|| {
            t.try_for_each_child(&mut |c| match any_part(c, env, seen, found) {
                true => ControlFlow::Break(()),
                false => ControlFlow::Continue(()),
            })
            .is_break()
        }),
    })
}

/// Whether `t` or a part of it is a union whose members cannot be cleanly
/// told apart by shape (`facts_overlap`), or cannot be enumerated.
fn shapes_collide(t: &Type, env: &Env, seen: &mut ShapeSeen) -> bool {
    any_part(t, env, seen, |t, env| {
        let Type::Set(_) = t else { return None };
        let mut flat: LPooled<Vec<Type>> = LPooled::take();
        if flatten_union_members(t, env, &mut flat).is_none() {
            return Some(true);
        }
        let facts: LPooled<Vec<MemberFacts>> = flat.iter().map(member_facts).collect();
        facts
            .iter()
            .enumerate()
            .any(|(i, a)| facts[i + 1..].iter().any(|b| facts_overlap(a, b)))
            .then_some(true)
    })
}

/// A flattened union member's runtime footprint. Arrays, tuples,
/// structs, variants with a payload and lists all inhabit
/// `Value::Array`, each kind under its own marker; `arr` is the member's
/// constraint within that class. `exact`: the full `is_a` is already
/// O(1).
#[derive(Debug)]
struct MemberFacts {
    arr: Option<(Form, ArrCon)>,
    map: bool,
    error: bool,
    exact: bool,
}

/// What a member's array is: its kind, and a variant's tag.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Form {
    Array,
    Tuple,
    Struct,
    Variant(ArcStr),
    List,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ArrCon {
    Len(usize),
    AnyLen,
}

impl MemberFacts {
    const EXACT: Self = MemberFacts { arr: None, map: false, error: false, exact: true };

    fn arr(form: Form, con: ArrCon) -> Self {
        MemberFacts { arr: Some((form, con)), map: false, error: false, exact: false }
    }
}

fn member_facts(t: &Type) -> MemberFacts {
    match t {
        Type::Primitive(bits) => MemberFacts {
            arr: bits.contains(Typ::Array).then_some((Form::Array, ArrCon::AnyLen)),
            map: bits.contains(Typ::Map),
            error: bits.contains(Typ::Error),
            exact: true,
        },
        Type::Variant(_, ps, _) if ps.is_empty() => MemberFacts::EXACT,
        Type::Variant(tag, ps, _) => {
            MemberFacts::arr(Form::Variant(tag.clone()), ArrCon::Len(ps.len()))
        }
        Type::Tuple(ts) => MemberFacts::arr(Form::Tuple, ArrCon::Len(ts.len())),
        Type::Struct(fs) => MemberFacts::arr(Form::Struct, ArrCon::Len(fs.len())),
        Type::Array(_) => MemberFacts::arr(Form::Array, ArrCon::AnyLen),
        Type::List(_) => MemberFacts::arr(Form::List, ArrCon::AnyLen),
        Type::Map { .. } => MemberFacts { map: true, exact: false, ..MemberFacts::EXACT },
        Type::Error(_) => MemberFacts { error: true, exact: false, ..MemberFacts::EXACT },
        Type::Abstract { .. } | Type::Fn(_) | Type::ByRef(..) | Type::Bottom => {
            MemberFacts::EXACT
        }
        // `flatten_union_members` never yields these.
        Type::Any
        | Type::Set(_)
        | Type::Ref(_)
        | Type::TVar(_)
        | Type::App(..)
        | Type::Hole
        | Type::Bound(_) => MemberFacts::EXACT,
    }
}

fn arr_overlap((pf, pcon): &(Form, ArrCon), (mf, mcon): &(Form, ArrCon)) -> bool {
    pf == mf
        && match (pcon, mcon) {
            (ArrCon::AnyLen, _) | (_, ArrCon::AnyLen) => true,
            (ArrCon::Len(a), ArrCon::Len(b)) => a == b,
        }
}

fn facts_overlap(a: &MemberFacts, b: &MemberFacts) -> bool {
    (a.map && b.map)
        || (a.error && b.error)
        || matches!((&a.arr, &b.arr), (Some(pa), Some(pb)) if arr_overlap(pa, pb))
}

/// Memoized [`shallow_child`] verdicts over shared DAG nodes, keeping each
/// pair alive so its addresses stay unique for the walk.
#[derive(Default)]
struct ShallowMemo {
    parts: LPooled<AHashMap<(usize, usize, bool), (Type, Type, Option<Type>)>>,
    active_cells: LPooled<AHashSet<usize>>,
}

fn type_addr(t: &Type) -> Option<usize> {
    match t {
        Type::TVar(tv) => Some(tv.cell_addr()),
        t => super::node_addr(t),
    }
}

fn aligned_composite(p: &Type, m: &Type) -> bool {
    match (p, m) {
        (Type::Variant(pt, ps, _), Type::Variant(mt, ms, _)) => {
            pt == mt && ps.len() == ms.len()
        }
        (Type::Tuple(ps), Type::Tuple(ms)) => ps.len() == ms.len(),
        (Type::Struct(ps), Type::Struct(ms)) => {
            ps.len() == ms.len() && ps.iter().zip(ms.iter()).all(|(p, m)| p.0 == m.0)
        }
        (Type::Array(_), Type::Array(_))
        | (Type::List(_), Type::List(_))
        | (Type::Map(_), Type::Map(_))
        | (Type::Error(_), Type::Error(_)) => true,
        _ => false,
    }
}

/// The effective runtime type of a closed generalized value-holder cell:
/// a non-rigid `Level::Generic` cell with non-empty lower bounds only ever
/// holds values of its lower bounds.
fn generic_holder_lower(tv: &TVar) -> Option<Type> {
    if tv.is_rigid() || tv.level() != super::tvar::Level::Generic {
        return None;
    }
    let lowers = tv.cell_lower();
    match lowers.as_slice() {
        [] => None,
        [one] => Some(one.clone()),
        many => Some(Type::Set(GcSlice::from_iter(many.iter().cloned()))),
    }
}

// XCR gemini for gemini: [bug/high] `shallow_child` and `shallowify` recurse mutually
// through `Type::cow_children` without `stack::ensure_sufficient` whenever
// `child_verified` is true (`Type::Variant`, `Type::Tuple`, `Type::Struct`, and
// `Type::Error`, unlike `Array`/`List`/`Map` which go through guarded `shallow_part`).
// A flat chain of 10,000 tuple, struct, or variant `let` bindings passes `--check`
// cleanly and aborts the runtime thread with a stack overflow on the first consult of a
// `select` over it. Wrap `shallow_child` and `shallowify` in
// `stack::ensure_sufficient`. probe:
// design/review-2026-12-12/repro/x-stack-select-deep-composite.sh (x-stack-03)
// 2026-12-13 gemini: Wrapped shallow_child and shallowify in ensure_sufficient so
// deeply nested composite discriminants never overflow the stack. Pin:
// typ::cast::tests::compared_ref_shares_form_and_shallow_linear_on_deep_dags_and_composites.
fn shallow_child(
    env: &Env,
    pp: &Type,
    mp: &Type,
    parent_verified: bool,
    memo: &mut ShallowMemo,
) -> Option<Type> {
    ensure_sufficient(|| {
        let key = type_addr(pp).zip(type_addr(mp)).map(|(a, b)| (a, b, parent_verified));
        if let Some(k) = key
            && let Some((_, _, res)) = memo.parts.get(&k)
        {
            return res.clone();
        }
        let res = if matches!(pp, Type::Any) {
            None
        } else if type_addr(pp).is_some() && type_addr(pp) == type_addr(mp) {
            Some(Type::Any)
        } else if let Type::TVar(tv) = pp
            && let Some(b) = tv.binding()
        {
            if matches!(b, Type::Any) {
                Some(Type::Any)
            } else if memo.active_cells.insert(tv.cell_addr()) {
                let r = shallow_child(env, &b, mp, parent_verified, memo);
                memo.active_cells.remove(&tv.cell_addr());
                r
            } else {
                None
            }
        } else if let Type::TVar(tv) = mp {
            match tv.binding() {
                Some(b) if memo.active_cells.insert(tv.cell_addr()) => {
                    let r = shallow_child(env, pp, &b, parent_verified, memo);
                    memo.active_cells.remove(&tv.cell_addr());
                    r
                }
                None => match generic_holder_lower(tv) {
                    Some(lower) if memo.active_cells.insert(tv.cell_addr()) => {
                        let r = shallow_child(env, pp, &lower, parent_verified, memo);
                        memo.active_cells.remove(&tv.cell_addr());
                        r
                    }
                    _ => None,
                },
                _ => None,
            }
        } else if parent_verified && aligned_composite(pp, mp) {
            let (shallowed, all_any) = shallowify(env, pp, mp, true, memo);
            Some(if all_any { Type::Any } else { shallowed })
        } else if strictly_identical(pp, mp)
            || (!mp.has_unbound_in_data() && pp.decided_holds(env, mp).unwrap_or(false))
        {
            Some(Type::Any)
        } else {
            shallow_part(env, pp, mp, parent_verified, memo)
        };
        if let Some(k) = key {
            memo.parts.insert(k, (pp.clone(), mp.clone(), res.clone()));
        }
        res
    })
}

/// `p` with each payload position it covers whole replaced by `Any`: its
/// shape alone decides that position. `m` is the scrutinee member `p`
/// meets; a position keeps `p`'s part (shallowed in turn by
/// [`shallow_part`]) whenever `m`'s part is open or `p`'s part does not
/// hold all of `m`'s. The boolean is true iff `p` and `m` share the same
/// outer constructor and every payload position became `Any`.
fn shallowify(
    env: &Env,
    p: &Type,
    m: &Type,
    parent_verified: bool,
    memo: &mut ShallowMemo,
) -> (Type, bool) {
    ensure_sufficient(|| {
        if !aligned_composite(p, m) {
            return (p.clone(), false);
        }
        let child_verified = parent_verified
            && matches!(
                p,
                Type::Variant(..) | Type::Tuple(_) | Type::Struct(_) | Type::Error(_)
            );
        let mut parts: SmallVec<[Type; 8]> = SmallVec::new();
        let _ = m.try_for_each_child(&mut |c| {
            parts.push(c.clone());
            ControlFlow::<()>::Continue(())
        });
        let mut parts = parts.iter();
        let mut all_any = true;
        let blank = p.cow_children(&mut |pp| {
            let Some(mp) = parts.next() else {
                all_any = false;
                return None;
            };
            let next = shallow_child(env, pp, mp, child_verified, memo);
            let is_any = matches!(next, Some(Type::Any))
                || (next.is_none() && matches!(pp, Type::Any));
            if !is_any {
                all_any = false;
            }
            next
        });
        (blank.unwrap_or_else(|| p.clone()), all_any)
    })
}

/// `pp`, a part of a predicate that does not hold `mp`, the part of its
/// member it stands over, shallowed against the member of `mp` it meets;
/// `None` where its shape decides nothing there (`mp` is `Any` or open)
/// and the part stays whole. Only cells are looked through: a named
/// type is not expanded, so this ends with `pp`'s own structure.
fn shallow_part(
    env: &Env,
    pp: &Type,
    mp: &Type,
    parent_verified: bool,
    memo: &mut ShallowMemo,
) -> Option<Type> {
    ensure_sufficient(|| {
        let pp = pp.deref_cloned()?;
        let pf = member_facts(&pp);
        if pf.exact {
            return None;
        }
        let mut flat: LPooled<Vec<Type>> = LPooled::take();
        flatten_union_members(mp, env, &mut flat)?;
        let mut shaped = flat.iter().filter(|m| facts_overlap(&pf, &member_facts(m)));
        match (shaped.next(), shaped.next()) {
            (Some(m), None)
                if (parent_verified && flat.len() == 1)
                    || pp.could_pass(env, m).unwrap_or(false) =>
            {
                let (shallowed, all_any) = shallowify(env, &pp, m, true, memo);
                Some(if flat.len() == 1 && all_any { Type::Any } else { shallowed })
            }
            _ => None,
        }
    })
}

/// `t`'s members, each application expanded once, in the order first
/// met; `None` where one is open, `Any`, or recurses through unions
/// alone (`seen`, the path of definitions being expanded).
fn flatten_union_members(
    t: &Type,
    env: &Env,
    out: &mut LPooled<Vec<Type>>,
) -> Option<()> {
    fn go(
        t: &Type,
        env: &Env,
        out: &mut LPooled<Vec<Type>>,
        seen: &mut LPooled<Vec<RefKey>>,
        unfolded: &mut Unfolded,
    ) -> Option<()> {
        ensure_sufficient(|| match t {
            Type::Set(ts) => {
                for t in ts.iter() {
                    go(t, env, out, seen, unfolded)?;
                }
                Some(())
            }
            Type::Ref(tr) => {
                tr.resolve_in(env)?;
                let key = ref_key(tr)?;
                if seen.contains(&key) {
                    return None;
                }
                if !unfolded.first(t) {
                    return Some(());
                }
                let whole = t.lookup_ref(env).ok()?;
                seen.push(key);
                let res = go(&whole, env, out, seen, unfolded);
                seen.pop();
                res
            }
            Type::TVar(tv) => match tv.binding() {
                Some(t) => go(&t, env, out, seen, unfolded),
                None => None,
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(t) => go(&t, env, out, seen, unfolded),
                None => None,
            },
            Type::Any | Type::Hole => None,
            t => {
                out.push(t.clone());
                Some(())
            }
        })
    }
    go(t, env, out, &mut LPooled::take(), &mut Unfolded::default())
}

/// What a runtime test sees of `t` at its head: cells, filled
/// applications and typedefs expanded; `None` for what it can't see into
/// (an open cell, `Any`, a constructor), which takes any value.
fn rep_head<'a>(env: &Env, t: &'a Type) -> Option<Cow<'a, Type>> {
    resolved_head(env, t).filter(|h| !matches!(&**h, Type::Any))
}

fn resolved_head<'a>(env: &Env, t: &'a Type) -> Option<Cow<'a, Type>> {
    let owned = |t: Type| resolved_head(env, &t).map(|h| Cow::Owned(h.into_owned()));
    ensure_sufficient(|| match t {
        Type::TVar(_) => t.deref_cloned().and_then(owned),
        Type::App(c, a) => Type::app_filled(c, a).and_then(owned),
        Type::Ref(_) => t.lookup_ref(env).ok().and_then(owned),
        Type::Hole | Type::Bound(_) => None,
        t => Some(Cow::Borrowed(t)),
    })
}

/// The primitive tags a value of another type may share.
const SHARED_PRIMS: BitFlags<Typ> = make_bitflags!(Typ::{Map | Error | Array});

/// Whether `target` directly admits the abstract type `(id, params)` without
/// converting it through `Cast::to_value`.
fn target_admits_abstract(
    env: &Env,
    seen: &mut Expanded<Type>,
    target: &Type,
    id: AbstractId,
    params: &GcSlice<Type>,
) -> bool {
    ensure_sufficient(|| {
        walk(seen, ref_at(target), false, |seen| match rep_head(env, target).as_deref() {
            None | Some(Type::Any | Type::Bottom) => true,
            Some(Type::Abstract { id: tid, params: tparams }) if *tid == id => {
                params.len() == tparams.len()
                    && params
                        .iter()
                        .zip(tparams.iter())
                        .all(|(a, b)| union_identical_in(env, a, b))
            }
            Some(Type::Set(ms)) => {
                ms.iter().any(|m| target_admits_abstract(env, seen, m, id, params))
            }
            _ => false,
        })
    })
}

/// First abstract type in `src` with no `Cast` implementation that casting
/// `src` to `target` would have to convert out of, or `None` if `src` can
/// legitimately cast to `target`.
fn uncastable_source(
    env: &Env,
    seen: &mut RepSeen,
    beneath: &mut SmallVec<[usize; 8]>,
    target: &Type,
    src: &Type,
) -> Option<Type> {
    ensure_sufficient(|| {
        let Some(t_head) = rep_head(env, target) else {
            return None;
        };
        if matches!(&*t_head, Type::Any | Type::Bottom | Type::Hole | Type::Bound(_)) {
            return None;
        }
        if let Type::TVar(tv) = src {
            if let Some(b) = src.deref_cloned() {
                return uncastable_source(env, seen, beneath, target, &b);
            }
            if let Some(c) = tv.open_cell() {
                let addr = c.cell_addr();
                if beneath.contains(&addr) {
                    return None;
                }
                let lowers = c.cell_lower();
                let mut first = None;
                let mut any_non_bottom = false;
                beneath.push(addr);
                for l in lowers.iter() {
                    if matches!(rep_head(env, l).as_deref(), Some(Type::Bottom)) {
                        continue;
                    }
                    any_non_bottom = true;
                    match uncastable_source(env, seen, beneath, target, l) {
                        Some(bad) => {
                            if first.is_none() {
                                first = Some(bad);
                            }
                        }
                        None => {
                            beneath.pop();
                            return None;
                        }
                    }
                }
                beneath.pop();
                return any_non_bottom.then_some(first).flatten();
            }
            let bounds = tv.typed_bounds(env);
            for b in bounds.iter() {
                if let Some(bad) = uncastable_source(env, seen, beneath, target, b) {
                    return Some(bad);
                }
            }
            return None;
        }
        if let Type::App(c, a) = src {
            return Type::app_filled(c, a)
                .and_then(|f| uncastable_source(env, seen, beneath, target, &f));
        }
        let at = seen.pair_at(env, target, src);
        walk(seen, at, None, |seen| {
            let Some(s_head) = rep_head(env, src) else {
                return None;
            };
            match &*s_head {
                Type::Any | Type::Bottom => None,
                Type::Set(ms) => {
                    let mut first = None;
                    let mut any_non_bottom = false;
                    for m in ms.iter() {
                        if matches!(rep_head(env, m).as_deref(), Some(Type::Bottom)) {
                            continue;
                        }
                        any_non_bottom = true;
                        match uncastable_source(env, seen, beneath, target, m) {
                            Some(bad) => {
                                if first.is_none() {
                                    first = Some(bad);
                                }
                            }
                            None => return None,
                        }
                    }
                    any_non_bottom.then_some(first).flatten()
                }
                Type::Abstract { id, params } => {
                    if target_admits_abstract(
                        env,
                        &mut Expanded::default(),
                        target,
                        *id,
                        params,
                    ) {
                        return None;
                    }
                    if !env.casts_type(*id, params) {
                        return Some(s_head.into_owned());
                    }
                    if env.written_as_representation_type(*id, params)
                        && let Some(rep) = env.abstract_reps.get(id)
                    {
                        let inner = rep.instantiate_with(params);
                        let pair = Some((
                            seen.seen.param_id(target, env),
                            seen.seen.param_id(&s_head, env),
                        ));
                        return walk(seen, pair, None, |seen| {
                            uncastable_source(env, seen, beneath, target, &inner)
                        });
                    }
                    None
                }
                _ => match (&*t_head, &*s_head) {
                    (Type::Set(ts), _) => {
                        let mut first = None;
                        let mut any_non_bottom = false;
                        for t in ts.iter() {
                            if matches!(rep_head(env, t).as_deref(), Some(Type::Bottom)) {
                                continue;
                            }
                            any_non_bottom = true;
                            match uncastable_source(env, seen, beneath, t, src) {
                                Some(bad) => {
                                    if first.is_none() {
                                        first = Some(bad);
                                    }
                                }
                                None => return None,
                            }
                        }
                        any_non_bottom.then_some(first).flatten()
                    }
                    (Type::Tuple(ts), Type::Tuple(ss)) if ts.len() == ss.len() => ts
                        .iter()
                        .zip(ss.iter())
                        .find_map(|(t, s)| uncastable_source(env, seen, beneath, t, s)),
                    (Type::Struct(ts), Type::Struct(ss)) => {
                        ts.iter().find_map(|(tn, tt, _)| {
                            ss.iter().find(|(sn, _, _)| sn == tn).and_then(
                                |(_, st, _)| {
                                    uncastable_source(env, seen, beneath, tt, st)
                                },
                            )
                        })
                    }
                    (Type::Variant(tt, ts, _), Type::Variant(st, ss, _))
                        if tt == st && ts.len() == ss.len() =>
                    {
                        ts.iter().zip(ss.iter()).find_map(|(t, s)| {
                            uncastable_source(env, seen, beneath, t, s)
                        })
                    }
                    (Type::Error(te), Type::Error(se)) => {
                        uncastable_source(env, seen, beneath, te, se)
                    }
                    _ => None,
                },
            }
        })
    })
}

/// Whether a value of `t` may also be a value of a type `t` doesn't hold:
/// a Rust-backed abstract's values carry only its id, so one with
/// parameters shares its form with its other instantiations. A tuple,
/// struct or payload variant shares a form only where one of its parts
/// does; a list does because nil passes any list's test.
pub(super) fn shares_form(env: &Env, t: &Type) -> bool {
    fn go(env: &Env, seen: &mut Expanded<Type>, t: &Type) -> bool {
        ensure_sufficient(|| {
            walk(seen, ref_at(t), false, |seen| {
                let head = rep_head(env, t);
                let node = head.as_deref().and_then(super::node_addr);
                let found = seen
                    .once(node, |seen| {
                        let r = match head.as_deref() {
                            Some(Type::Abstract { id, params }) => {
                                !params.is_empty() && !env.abstract_reps.contains_key(id)
                            }
                            None | Some(Type::Bottom) => false,
                            Some(Type::Variant(_, ps, _)) | Some(Type::Tuple(ps)) => {
                                ps.iter().any(|p| go(env, seen, p))
                            }
                            Some(Type::Struct(fs)) => {
                                fs.iter().any(|(_, t, _)| go(env, seen, t))
                            }
                            Some(Type::Primitive(p)) => p.intersects(SHARED_PRIMS),
                            Some(Type::Set(ts)) => ts.iter().any(|t| go(env, seen, t)),
                            Some(_) => true,
                        };
                        r.then_some(())
                    })
                    .is_some();
                seen.keep(head);
                found
            })
        })
    }
    go(env, &mut Expanded::default(), t)
}

/// How a runtime-form judgment reads an open cell.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Open {
    /// As no type yet: nothing collides with it. Inference may still
    /// fill it.
    Benign,
    /// As any type it may yet bind: it collides with another open cell
    /// and with every type whose form another type shares.
    Unknown,
}

/// Why one of `a` and `b`, an open cell [`Open::Unknown`] reads as any
/// type it may yet bind, collides with the other: it may share the
/// other's form. A bound that is a type holds every value of the cell, so
/// a cell with such bounds collides only where each of them does, each
/// judged on a walk of its own: the pairs a bound that collides held clear
/// are not clear for the rest of `seen`'s walk.
fn open_collision(
    env: &Env,
    seen: &mut RepSeen,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    let open = |t: &Type| match t {
        Type::TVar(tv) => tv.open_cell(),
        _ => None,
    };
    let pair = || Some(Indiscernible::Pair(a.clone(), b.clone()));
    let mut beside = |cell: &super::TVar, t: &Type| {
        // a `NoError` cell is never an error, so it shares no error's form
        if cell.cell_above().contains(&Type::Bound(Bound::NoError)) && error_only(env, t)
        {
            return None;
        }
        let typed = cell.typed_bounds(env);
        if typed.is_empty() {
            return shares_form(env, t).then(pair).flatten();
        }
        for b in typed.iter() {
            let walk = &mut RepSeen::default();
            let found = rep_collision(env, walk, Subject::Beside, Open::Unknown, t, b);
            seen.env_read |= walk.env_read;
            found?;
        }
        pair()
    };
    match (open(a), open(b)) {
        (Some(x), Some(y)) => (x.cell_addr() != y.cell_addr()).then(pair).flatten(),
        (Some(x), None) => beside(&x, b),
        (None, Some(y)) => beside(&y, a),
        (None, None) => None,
    }
}

impl TVar {
    /// The bounds of this cell that are types, each holding every value
    /// of it: its constraints less the marker bounds (`Concrete`, a
    /// trait) a runtime test can't see.
    pub fn typed_bounds(&self, env: &Env) -> SmallVec<[Type; 1]> {
        let mut bounds = self.cell_above();
        bounds.retain(|b| rep_head(env, b).is_some());
        bounds
    }
}

/// Whether every value of `t` is an error.
fn error_only(env: &Env, t: &Type) -> bool {
    ensure_sufficient(|| match rep_head(env, t).as_deref() {
        Some(Type::Error(_)) => true,
        Some(Type::Primitive(p)) => *p == BitFlags::from(Typ::Error),
        Some(Type::Set(ts)) => ts.iter().all(|t| error_only(env, t)),
        _ => false,
    })
}

/// The primitive tags a value of the (non-primitive) head `t` has; a
/// tuple, struct, variant or list has none, its marker sets it apart.
fn rep_prims(t: &Type) -> BitFlags<Typ> {
    match t {
        Type::Map { .. } => Typ::Map.into(),
        Type::Error(_) => Typ::Error.into(),
        Type::Array(_) => Typ::Array.into(),
        _ => BitFlags::empty(),
    }
}

/// The applications a walk has expanded, each once.
struct Expanded<
    K: std::hash::Hash + Eq + 'static,
    N: std::hash::Hash + Eq + 'static = usize,
> {
    seen: RefHist<AHashSet<K>>,
    /// The shared nodes (or pairs of them) the walk found nothing under,
    /// so a type that shares them (a DAG) is walked once.
    clear: LPooled<AHashSet<N>>,
    /// The heads the walk built, alive until it ends: a node `clear`
    /// holds keeps its address.
    built: LPooled<Vec<Type>>,
    /// How many applications the walk is inside.
    depth: usize,
    /// Whether the walk read what the environment says of a type (an
    /// abstract's implementations or representation, a head it could not
    /// resolve): a verdict it reached holds in this environment only.
    env_read: bool,
    /// Whether the walk passes over a product no value of the other side
    /// passes ([`parts_collision`]).
    told: bool,
    /// Skip closed-vs-closed leaf collisions (scan only for open-cell
    /// collisions).
    open_only: bool,
}

impl<K: std::hash::Hash + Eq + 'static, N: std::hash::Hash + Eq + 'static> Default
    for Expanded<K, N>
{
    fn default() -> Self {
        Self {
            seen: RefHist::new(),
            clear: LPooled::take(),
            built: LPooled::take(),
            depth: 0,
            env_read: false,
            told: false,
            open_only: false,
        }
    }
}

impl<K: std::hash::Hash + Eq + 'static, N: std::hash::Hash + Eq + 'static>
    Expanded<K, N>
{
    /// `body` over the node `node`, unless the walk found nothing under
    /// it already. Whatever a node first found nothing under, it finds
    /// nothing under again: every application in it was expanded then,
    /// and is not again.
    fn once<R>(
        &mut self,
        node: Option<N>,
        body: impl FnOnce(&mut Self) -> Option<R>,
    ) -> Option<R> {
        if node.as_ref().is_some_and(|n| self.clear.contains(n)) {
            return None;
        }
        let r = body(self);
        if r.is_none()
            && let Some(n) = node
        {
            self.clear.insert(n);
        }
        r
    }

    /// Keep a head the walk built alive until it ends.
    fn keep(&mut self, head: Option<Cow<'_, Type>>) {
        if let Some(Cow::Owned(t)) = head {
            self.built.push(t)
        }
    }
}

/// `body` inside the application `at`: `again` when the walk expanded it
/// already. A typedef is neither expansive nor non-contractive
/// ([`Env::deftype`]), so a type unfolds to finitely many applications
/// and the walk ends.
fn walk<K: std::hash::Hash + Eq + 'static, N: std::hash::Hash + Eq + 'static, R>(
    seen: &mut Expanded<K, N>,
    at: Option<K>,
    again: R,
    body: impl FnOnce(&mut Expanded<K, N>) -> R,
) -> R {
    let Some(k) = at else { return body(seen) };
    if !seen.seen.insert(k) {
        return again;
    }
    seen.depth += 1;
    let r = body(seen);
    seen.depth -= 1;
    r
}

/// Pairs already on the walk, each side by the id of its structure
/// ([`RefHist::param_id`]); a finite witness never revisits one.
type RepSeen = Expanded<(usize, usize), (usize, usize)>;

impl RepSeen {
    /// The pair a walk is at where a side names a type. An id reads each
    /// shared node of its side once, so a side that shares its parts (a
    /// difference of two recursive unions) costs its nodes, not its
    /// unfolding.
    fn pair_at(&mut self, env: &Env, a: &Type, b: &Type) -> Option<(usize, usize)> {
        (matches!(a, Type::Ref(_)) || matches!(b, Type::Ref(_)))
            .then(|| (self.seen.param_id(a, env), self.seen.param_id(b, env)))
    }
}

fn ref_at(t: &Type) -> Option<Type> {
    matches!(t, Type::Ref(_)).then(|| t.clone())
}

/// An abstract type a walk is about to look through, keyed like a named
/// type: a representation may name its own type.
fn abstract_at(t: &Type) -> Option<Type> {
    matches!(t, Type::Abstract { .. }).then(|| t.clone())
}

/// What an abstract type's values compare by without an implementation
/// of the corresponding comparison trait: its representation, its
/// parameters substituted (`design/tvar_constraints.md`). A Rust-backed
/// abstract has none to look into, and one with an implementation is
/// what the implementation says.
fn compared_rep(
    env: &Env,
    id: AbstractId,
    params: &[Type],
    kind: CoreTrait,
) -> Option<Type> {
    if env.implements_type(kind, id, params) {
        return None;
    }
    Some(env.abstract_reps.get(&id)?.instantiate_with(params))
}

/// Whether two heads [`rep_collision`]'s own arms did not decide share a
/// runtime form: a primitive and a head whose form holds it, two
/// references, or two function types.
fn rep_overlaps(a: &Type, b: &Type) -> bool {
    match (a, b) {
        (Type::Primitive(p), t) | (t, Type::Primitive(p)) => p.intersects(rep_prims(t)),
        (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) => true,
        _ => false,
    }
}

/// What `a` is to a runtime-form judgment.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Subject {
    /// A type beside `b`.
    Beside,
    /// A select arm's test whose cells, bound or open, are parts the arm
    /// binds and does not test; a union of the test's types every value
    /// of a member it holds ([`holds`]).
    Binds,
}

/// Whether `t`, a part of a select arm's test, is `b` or a union holding
/// it, `b` a head no union: a value of `b` that passes the test there is
/// typed `b` ([`Type::matching_type`]), whatever else of `t` shares its
/// form. A name the search has expanded (`unfolded`) is not read again.
fn holds(env: &Env, unfolded: &mut Unfolded, t: &Type, b: &Type) -> bool {
    ensure_sufficient(|| {
        #[cfg(test)]
        WRITTEN_HOLDS.with(|n| n.set(n.get() + 1));
        if let Type::Ref(tr) = t
            && tr.resolve_in(env).is_some()
            && !unfolded.first(t)
        {
            return false;
        }
        match rep_head(env, t).as_deref() {
            Some(Type::Set(ts)) => ts.iter().any(|t| holds(env, unfolded, t, b)),
            Some(h) => union_identical_in(env, h, b),
            None => false,
        }
    })
}

/// How many pairs one [`may_pass`] walk judges: past it, a pair may pass.
const MAX_PASS_PAIRS: u32 = 1 << 12;

/// A [`may_pass`] walk: the pairs of names it met, `None` while one is in
/// progress, and how many pairs it has judged.
struct Passes {
    names: RefHist<AHashMap<(usize, usize), Option<bool>>>,
    pairs: u32,
}

/// Whether a value of `b` may pass the run-time test ([`Type::is_a`]) for
/// `a`, a part of a select arm's test, whose cells pass every value where
/// `binds`: true wherever a head is not decided, a pair of names is met
/// inside itself, or the walk is past its budget. An empty array, list or
/// map passes the test for any, and a reference or function the test for
/// any other.
fn may_pass(env: &Env, seen: &mut Passes, binds: bool, a: &Type, b: &Type) -> bool {
    if binds && matches!(a, Type::TVar(_)) {
        return true;
    }
    seen.pairs += 1;
    if seen.pairs > MAX_PASS_PAIRS {
        return true;
    }
    ensure_sufficient(|| {
        let at = (matches!(a, Type::Ref(_)) || matches!(b, Type::Ref(_)))
            .then(|| (seen.names.param_id(a, env), seen.names.param_id(b, env)));
        if let Some(at) = at {
            match seen.names.get(&at) {
                Some(r) => return r.unwrap_or(true),
                None => seen.names.insert(at, None),
            };
        }
        let r = match (rep_head(env, a), rep_head(env, b)) {
            (Some(a), Some(b)) => heads_may_pass(env, seen, binds, &a, &b),
            _ => true,
        };
        if let Some(at) = at {
            seen.names.insert(at, Some(r));
        }
        r
    })
}

/// [`may_pass`] of two heads.
fn heads_may_pass(env: &Env, seen: &mut Passes, binds: bool, a: &Type, b: &Type) -> bool {
    let opaque =
        |t: &Type| matches!(t, Type::Abstract { .. } | Type::ByRef(..) | Type::Fn(_));
    let mut pass = |x: &Type, y: &Type| may_pass(env, seen, binds, x, y);
    match (a, b) {
        (Type::Bottom, _) | (_, Type::Bottom) => true,
        (Type::Set(ts), _) => ts.iter().any(|t| pass(t, b)),
        (_, Type::Set(ts)) => ts.iter().any(|t| pass(a, t)),
        (Type::Primitive(p), Type::Primitive(q)) => p.intersects(*q),
        (Type::Primitive(p), t) | (t, Type::Primitive(p)) => match t {
            Type::Tuple(_) | Type::Struct(_) | Type::Variant(..) | Type::List(_) => false,
            Type::Array(_) | Type::Map(_) | Type::Error(_) => p.intersects(rep_prims(t)),
            _ => p.contains(Typ::Abstract),
        },
        (Type::Error(x), Type::Error(y)) => pass(x, y),
        (Type::Tuple(x), Type::Tuple(y)) => {
            x.len() == y.len() && x.iter().zip(y.iter()).all(|(x, y)| pass(x, y))
        }
        (Type::Struct(x), Type::Struct(y)) => {
            x.len() == y.len()
                && x.iter().zip(y.iter()).all(|(x, y)| x.0 == y.0 && pass(&x.1, &y.1))
        }
        (Type::Variant(x, xa, _), Type::Variant(y, ya, _)) => {
            x == y
                && xa.len() == ya.len()
                && xa.iter().zip(ya.iter()).all(|(x, y)| pass(x, y))
        }
        (a, b) => {
            mem::discriminant(a) == mem::discriminant(b) || (opaque(a) && opaque(b))
        }
    }
}

/// The collision of two products part by part: the first one a part
/// holds. A walk that tells ([`test_collision`]) passes over a select
/// arm's test one of whose parts passes no value of its counterpart.
fn parts_collision<'a>(
    env: &Env,
    seen: &mut RepSeen,
    subject: Subject,
    open: Open,
    parts: impl Iterator<Item = (&'a Type, &'a Type)> + Clone,
) -> Option<Indiscernible> {
    let first = |seen: &mut RepSeen| {
        parts.clone().find_map(|(x, y)| rep_collision(env, seen, subject, open, x, y))
    };
    if !seen.told {
        return first(seen);
    }
    let passes = &mut Passes { names: RefHist::new(), pairs: 0 };
    let binds = subject == Subject::Binds;
    match parts.clone().all(|(x, y)| may_pass(env, passes, binds, x, y)) {
        true => first(seen),
        false => None,
    }
}

/// A run-time test `a` against `b`, what else reaches it. A walk holds
/// the pairs it met clear, so it ends at its first collision: a second
/// walk, made where the first found one, passes over what a part tells.
fn test_collision(
    env: &Env,
    subject: Subject,
    open: Open,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    let judge = |told: bool| {
        let seen = &mut RepSeen { told, ..RepSeen::default() };
        rep_collision(env, seen, subject, open, a, b)
    };
    judge(false).and_then(|_| judge(true))
}

fn test_collision_open_only(
    env: &Env,
    subject: Subject,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    let judge = |told: bool| {
        let seen = &mut RepSeen { told, open_only: true, ..RepSeen::default() };
        rep_collision(env, seen, subject, Open::Unknown, a, b)
    };
    judge(false).and_then(|_| judge(true))
}

/// Strict structural identity expanding transparent aliases and filled
/// type applications in `env`, without renaming distinct unbound `TVar`s.
fn strictly_identical_in(env: &Env, a: &Type, b: &Type) -> bool {
    fn flatten_set(
        env: &Env,
        t: &Type,
        out: &mut SmallVec<[Type; 8]>,
        prims: &mut BitFlags<Typ>,
        seen_defs: &mut SmallVec<[RefKey; 4]>,
    ) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => flatten_set(env, &b, out, prims, seen_defs),
                None => out.push(t.clone()),
            },
            Type::App(c, arg) => match Type::app_filled(c, arg) {
                Some(f) => flatten_set(env, &f, out, prims, seen_defs),
                None => out.push(t.clone()),
            },
            Type::Set(ms) => {
                for m in ms.iter() {
                    flatten_set(env, m, out, prims, seen_defs);
                }
            }
            Type::Primitive(p) => *prims |= *p,
            Type::Ref(tr) => {
                if let Some(k) = ref_key(tr)
                    && !seen_defs.contains(&k)
                    && let Ok(u) = t.lookup_ref(env)
                {
                    seen_defs.push(k);
                    flatten_set(env, &u, out, prims, seen_defs);
                    seen_defs.pop();
                    return;
                }
                out.push(t.clone());
            }
            _ => out.push(t.clone()),
        })
    }
    fn go(env: &Env, seen: &mut RepSeen, a: &Type, b: &Type) -> bool {
        ensure_sufficient(|| {
            match a {
                Type::TVar(tv) => {
                    if let Some(x) = tv.binding() {
                        return go(env, seen, &x, b);
                    }
                }
                Type::App(c, arg) => {
                    if let Some(f) = Type::app_filled(c, arg) {
                        return go(env, seen, &f, b);
                    }
                }
                _ => (),
            }
            match b {
                Type::TVar(tv) => {
                    if let Some(x) = tv.binding() {
                        return go(env, seen, a, &x);
                    }
                }
                Type::App(c, arg) => {
                    if let Some(f) = Type::app_filled(c, arg) {
                        return go(env, seen, a, &f);
                    }
                }
                _ => (),
            }
            if let (Type::TVar(x), Type::TVar(y)) = (a, b) {
                return x.same_cell(y);
            }
            if let (Type::Ref(r0), Type::Ref(r1)) = (a, b)
                && r0.same_definition(r1, env)
                && r0.params.len() == r1.params.len()
                && r0
                    .params
                    .iter()
                    .zip(r1.params.iter())
                    .all(|(p, q)| go(env, seen, p, q))
            {
                return true;
            }
            let at = seen.pair_at(env, a, b);
            walk(seen, at, true, |seen| {
                let ea = match a {
                    Type::Ref(_) => match a.lookup_ref(env) {
                        Ok(u) => Some(u),
                        Err(_) => None,
                    },
                    _ => None,
                };
                let eb = match b {
                    Type::Ref(_) => match b.lookup_ref(env) {
                        Ok(u) => Some(u),
                        Err(_) => None,
                    },
                    _ => None,
                };
                if ea.is_some() || eb.is_some() {
                    let a2 = ea.as_ref().unwrap_or(a);
                    let b2 = eb.as_ref().unwrap_or(b);
                    return go(env, seen, a2, b2);
                }
                let node = (seen.depth == 0)
                    .then(|| super::node_addr(a).zip(super::node_addr(b)))
                    .flatten();
                if node.as_ref().is_some_and(|n| seen.clear.contains(n)) {
                    return true;
                }
                let ok = match (a, b) {
                    (Type::TVar(x), Type::TVar(y)) => x.same_cell(y),
                    (Type::Bottom, Type::Bottom)
                    | (Type::Any, Type::Any)
                    | (Type::Hole, Type::Hole) => true,
                    (Type::Bound(x), Type::Bound(y)) => x == y,
                    (Type::Primitive(x), Type::Primitive(y)) => x == y,
                    (Type::App(c0, a0), Type::App(c1, a1)) => {
                        go(env, seen, c0, c1) && go(env, seen, a0, a1)
                    }
                    (
                        Type::Abstract { id: i0, params: p0 },
                        Type::Abstract { id: i1, params: p1 },
                    ) => {
                        i0 == i1
                            && p0.len() == p1.len()
                            && p0.iter().zip(p1.iter()).all(|(x, y)| go(env, seen, x, y))
                    }
                    (Type::Error(x), Type::Error(y))
                    | (Type::Array(x), Type::Array(y))
                    | (Type::List(x), Type::List(y)) => go(env, seen, x, y),
                    (Type::ByRef(m0, x), Type::ByRef(m1, y)) => {
                        m0 == m1 && go(env, seen, x, y)
                    }
                    (Type::Map(m0), Type::Map(m1)) => {
                        go(env, seen, &m0.key, &m1.key)
                            && go(env, seen, &m0.value, &m1.value)
                    }
                    (Type::Tuple(xs), Type::Tuple(ys)) => {
                        xs.len() == ys.len()
                            && xs.iter().zip(ys.iter()).all(|(x, y)| go(env, seen, x, y))
                    }
                    (Type::Struct(xs), Type::Struct(ys)) => {
                        xs.len() == ys.len()
                            && xs.iter().zip(ys.iter()).all(|((n0, x, _), (n1, y, _))| {
                                n0 == n1 && go(env, seen, x, y)
                            })
                    }
                    (Type::Variant(t0, xs, _), Type::Variant(t1, ys, _)) => {
                        t0 == t1
                            && xs.len() == ys.len()
                            && xs.iter().zip(ys.iter()).all(|(x, y)| go(env, seen, x, y))
                    }
                    (Type::Set(_), _) | (_, Type::Set(_)) => {
                        let (mut m0, mut p0) = (SmallVec::new(), BitFlags::empty());
                        let (mut m1, mut p1) = (SmallVec::new(), BitFlags::empty());
                        flatten_set(env, a, &mut m0, &mut p0, &mut SmallVec::new());
                        flatten_set(env, b, &mut m1, &mut p1, &mut SmallVec::new());
                        if p0 != p1 {
                            false
                        } else {
                            // Deduplicate equivalent members on each side before comparing.
                            let mut u0: SmallVec<[&Type; 8]> = SmallVec::new();
                            for x in &m0 {
                                if !u0.iter().any(|y| go(env, seen, x, y)) {
                                    u0.push(x);
                                }
                            }
                            let mut u1: SmallVec<[&Type; 8]> = SmallVec::new();
                            for x in &m1 {
                                if !u1.iter().any(|y| go(env, seen, x, y)) {
                                    u1.push(x);
                                }
                            }
                            u0.len() == u1.len()
                                && u0
                                    .iter()
                                    .all(|x| u1.iter().any(|y| go(env, seen, x, y)))
                        }
                    }
                    (Type::Fn(f0), Type::Fn(f1)) => {
                        f0.args.len() == f1.args.len()
                            && f0.quantifiers.len() == f1.quantifiers.len()
                            && f0.args.iter().zip(f1.args.iter()).all(|(x, y)| {
                                x.kind.same_shape(&y.kind)
                                    && go(env, seen, &x.typ, &y.typ)
                                    && match (x.kind.default(), y.kind.default()) {
                                        (Some(da), Some(db)) => {
                                            go(env, seen, da.of(&x.typ), db.of(&y.typ))
                                        }
                                        _ => true,
                                    }
                            })
                            && match (&f0.vargs, &f1.vargs) {
                                (None, None) => true,
                                (Some(x), Some(y)) => go(env, seen, x, y),
                                _ => false,
                            }
                            && go(env, seen, &f0.rtype, &f1.rtype)
                            && go(env, seen, &f0.throws, &f1.throws)
                    }
                    _ => false,
                };
                if ok && let Some(n) = node {
                    seen.clear.insert(n);
                }
                ok
            })
        })
    }
    go(env, &mut RepSeen::default(), a, b)
}

/// Two parts of `a` and `b` a runtime test can't tell apart.
fn rep_collision(
    env: &Env,
    seen: &mut RepSeen,
    subject: Subject,
    open: Open,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    if subject == Subject::Binds && matches!(a, Type::TVar(_)) {
        return None;
    }
    ensure_sufficient(|| {
        let at = seen.pair_at(env, a, b);
        walk(seen, at, None, |seen| {
            let pairs =
                |seen: &mut RepSeen, xs: &mut dyn Iterator<Item = (&Type, &Type)>| {
                    xs.map(|(x, y)| rep_collision(env, seen, subject, open, x, y))
                        .find(Option::is_some)
                        .flatten()
                };
            let (ha, hb) = (rep_head(env, a), rep_head(env, b));
            seen.env_read |= ha.is_none() || hb.is_none();
            let node = ha
                .as_deref()
                .and_then(super::node_addr)
                .zip(hb.as_deref().and_then(super::node_addr));
            let r = seen.once(node, |seen| {
                let (Some(ha), Some(hb)) = (ha.as_deref(), hb.as_deref()) else {
                    // an open side meets each member of a union on the other
                    return match (open, ha.as_deref(), hb.as_deref()) {
                        (Open::Benign, _, _) => None,
                        (Open::Unknown, _, Some(Type::Set(ts))) => {
                            pairs(seen, &mut ts.iter().map(|t| (a, t)))
                        }
                        (Open::Unknown, Some(Type::Set(ts)), _) => {
                            pairs(seen, &mut ts.iter().map(|t| (t, b)))
                        }
                        (Open::Unknown, _, _) => open_collision(env, seen, a, b),
                    };
                };
                let (a, b) = (ha, hb);
                let mut pairs =
                    |xs: &mut dyn Iterator<Item = (&Type, &Type)>| pairs(seen, xs);
                match (a, b) {
                    (Type::Bottom, _) | (_, Type::Bottom) => None,
                    (Type::Set(_), Type::Set(ts)) if subject != Subject::Beside => {
                        pairs(&mut ts.iter().map(|t| (a, t)))
                    }
                    (Type::Set(_), _)
                        if subject != Subject::Beside
                            && holds(env, &mut Unfolded::default(), a, b) =>
                    {
                        None
                    }
                    (Type::Set(ts), _) => pairs(&mut ts.iter().map(|t| (t, b))),
                    (_, Type::Set(ts)) => pairs(&mut ts.iter().map(|t| (a, t))),
                    (Type::Primitive(_), Type::Primitive(_)) => None,
                    (Type::Array(x), Type::Array(y))
                    | (Type::List(x), Type::List(y))
                    | (Type::Error(x), Type::Error(y)) => {
                        pairs(&mut std::iter::once((&**x, &**y)))
                    }
                    (Type::Map(m0), Type::Map(m1)) => pairs(
                        &mut [(&m0.key, &m1.key), (&m0.value, &m1.value)].into_iter(),
                    ),
                    (Type::Tuple(x), Type::Tuple(y)) if x.len() == y.len() => {
                        let parts = x.iter().zip(y.iter());
                        parts_collision(env, seen, subject, open, parts)
                    }
                    (Type::Struct(x), Type::Struct(y))
                        if x.len() == y.len()
                            && x.iter().zip(y.iter()).all(|(x, y)| x.0 == y.0) =>
                    {
                        let parts = x.iter().zip(y.iter()).map(|(x, y)| (&x.1, &y.1));
                        parts_collision(env, seen, subject, open, parts)
                    }
                    (Type::Variant(x, xa, _), Type::Variant(y, ya, _))
                        if x == y && xa.len() == ya.len() =>
                    {
                        let parts = xa.iter().zip(ya.iter());
                        parts_collision(env, seen, subject, open, parts)
                    }
                    // the tag tells them apart
                    (Type::Variant(x, _, _), Type::Variant(y, _, _)) if x != y => None,
                    // a Graphix-minted value carries its params and the test compares
                    // them; a Rust-backed one carries only its id, so two of its
                    // instantiations share one runtime form
                    (
                        a @ Type::Abstract { id: x, params: px },
                        b @ Type::Abstract { id: y, params: py },
                    ) if x == y => {
                        if seen.open_only {
                            return None;
                        }
                        seen.env_read = true;
                        let rust_backed = env.abstract_reps.get(x).is_none();
                        let same = px.len() == py.len()
                            && px
                                .iter()
                                .zip(py.iter())
                                .all(|(p, q)| strictly_identical_in(env, p, q));
                        (rust_backed && !same)
                            .then(|| Indiscernible::Pair(a.clone(), b.clone()))
                    }
                    // XCR gemini for gemini: [bug/high] `rep_collision` compares `ByRef`
                    // referents and `Type::Fn` with `==` (`TVar::eq`, which equates any
                    // two distinct unbound cells `'a == 'b`), and Rust-backed `Abstract`
                    // params with `union_identical` (also affected by `(ti-07)`),
                    // missing runtime-form collisions on distinct unbound/rigid TVars.
                    // Repro: `let eq = |x: [&'a, &'b], y: [&'a, &'b]| x == y; let a = 1;
                    // let b = "hi"; let x: [&i64, &string] = &a; let y: [&i64, &string]
                    // = &b; eq(x, y)` passes `Discernible` via `hold_declared_in` ->
                    // `holds_sealed` and runs on indiscernible `[&i64, &string]`. Use
                    // `strictly_identical` (or fixed `union_identical` once `(ti-07)` is
                    // fixed) instead of `x == y` for `ByRef`/`Fn` and check `Abstract`
                    // params accordingly. (ti-22)
                    // 2026-12-10 gemini: Replaced raw Type::eq (TVar::eq) in
                    // rep_collision for ByRef/Fn and union_identical for Rust-backed
                    // Abstract params with strictly_identical so distinct unbound/rigid
                    // TVars report runtime-form collisions, and check individual union
                    // members before pairwise rep_collision in rep_ambiguity so
                    // unordered function/reference unions report Unordered rather than
                    // Pair. Regression tests: graphix-types
                    // typ::cast::tests::rep_collision_distinguishes_unbound_tvars_in_byref_fn_and_rust_abstract
                    // and graphix-tests
                    // lang::cast_trait::{discernible_refuses_distinct_tvar_byref_union,
                    // discernible_refuses_distinct_tvar_fn_union,
                    // discernible_refuses_distinct_tvar_rust_abstract_union}.
                    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] Narrow fix for ti-22:
                    // `rep_collision` compares `ByRef` referents, `Type::Fn` types, and Rust-backed `Abstract`
                    // parameters with `setops::strictly_identical`, which runs with `env: None` and `expanding:
                    // None` (and `Identity::same_inner` also omits `Type::app_filled`). Transparent structural
                    // type aliases such as `type A = i64` are never expanded, so valid unions mixing an alias
                    // with its target inside `&T`, `fn(...)`, or parameterized Rust-backed abstracts like
                    // `db::Tree<K, V>` (e.g. `[(&A, [i64, null]), (&i64, [i64, string])]`) are wrongly refused
                    // by `Discernible` (`==`, maps, casts) and trait dispatch as runtime-form collisions.
                    // Replace `strictly_identical` at these three arms of `rep_collision` with an env-aware
                    // strict identity helper (`Pairing::Strict` with `env: Some(env)`, alias expansion, and
                    // `Type::app_filled`, setting `seen.env_read = true`) so distinct unbound/rigid `TVar`s
                    // still collide while transparent aliases do not. probe:
                    // design/review-2026-12-12/repro/t-setops-rep-collision-alias.gx
                    // 2026-12-13 gemini: Used strictly_identical_in inside rep_collision for ByRef/Fn/Abstract
                    // parameters so transparent type aliases equate while distinct unbound TVars still collide.
                    // Pins:
                    // typ::cast::tests::rep_collision_expands_transparent_aliases_while_distinguishing_tvars,
                    // lang::cr_select_cast::bool_alias_in_abstract_and_transparent_alias_in_byref.

                    // a runtime test can't tell a reference's mutability
                    (Type::ByRef(m0, x), Type::ByRef(m1, y)) => {
                        if seen.open_only {
                            return None;
                        }
                        seen.env_read = true;
                        if m0 == m1 && strictly_identical_in(env, x, y) {
                            None
                        } else {
                            Some(Indiscernible::Pair(a.clone(), b.clone()))
                        }
                    }
                    (a @ Type::Fn(_), b @ Type::Fn(_)) => {
                        if seen.open_only {
                            return None;
                        }
                        seen.env_read = true;
                        if strictly_identical_in(env, a, b) {
                            None
                        } else {
                            Some(Indiscernible::Pair(a.clone(), b.clone()))
                        }
                    }
                    (a, b) => (!seen.open_only && rep_overlaps(a, b))
                        .then(|| Indiscernible::Pair(a.clone(), b.clone())),
                }
            });
            seen.keep(ha);
            seen.keep(hb);
            r
        })
    })
}

impl Type {
    /// Two parts, one of `self` and one of `t`, that are different types
    /// with one runtime form: a value of either passes a runtime test for
    /// the other (two references; two function types; a Rust-backed
    /// abstract at two instantiations; a primitive and a head whose values
    /// carry it, `array` and `Array<i64>`). A test that tells them apart
    /// can't tell such a value's type.
    pub fn rep_collision(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        let seen = &mut RepSeen::default();
        rep_collision(env, seen, Subject::Beside, Open::Benign, self, t)
    }

    /// [`Self::rep_collision`] passing over products whose sibling parts
    /// cannot overlap at runtime ([`test_collision`]).
    pub fn test_rep_collision(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        test_collision(env, Subject::Beside, Open::Benign, self, t)
    }

    /// [`Self::rep_collision`] with an open cell read as any type it may
    /// yet bind ([`Open::Unknown`]), and a product no value of the other
    /// passes, for another part, passed over ([`test_collision`]): what a
    /// definition must rule out.
    pub fn rep_collision_open(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        test_collision(env, Subject::Beside, Open::Unknown, self, t)
    }

    /// [`Self::rep_collision_open`] reporting only collisions involving an
    /// open cell so an earlier closed-vs-closed sibling does not mask one.
    pub fn rep_collision_open_only(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        test_collision_open_only(env, Subject::Beside, self, t)
    }

    /// Whether a value of `other` may pass the runtime type test for `self`.
    pub(crate) fn may_pass_test(&self, env: &Env, other: &Type) -> bool {
        may_pass(env, &mut Passes { names: RefHist::new(), pairs: 0 }, false, self, other)
    }
}

/// Why a type is not `Discernible` or not `Ordered`.
pub enum Indiscernible {
    /// Two members of one union with one runtime form.
    Pair(Type, Type),
    /// A reference or a function, under `Ordered`: neither has an order.
    Unordered(Type),
    /// An abstract type without the requested comparison implementation, whose values
    /// compare by a representation that fails one of the above; its
    /// representation is its module's, so only its name is told.
    Abstract(Type, CoreTrait),
}

impl Indiscernible {
    /// The refusal of a map key type for this reason.
    pub fn as_map_key(&self) -> anyhow::Error {
        format_with_flags(PrintFlag::DerefTVars, || match self {
            Indiscernible::Abstract(a, kind) => {
                let a = a.resolve_tvars();
                anyhow::anyhow!(
                    "a map key type can't hold {a}: {}",
                    Indiscernible::by_representation(&a, *kind)
                )
            }
            Indiscernible::Pair(a, b) => anyhow::anyhow!(
                "{} and {} can't share a map key type: they have the same runtime \
                     form; wrap them in distinct variants",
                a.resolve_tvars(),
                b.resolve_tvars()
            ),
            Indiscernible::Unordered(r) => {
                let (kind, _) = Indiscernible::unordered_kind(r);
                anyhow::anyhow!(
                    "a map key type can't hold the {kind} {}: {kind}s have no order",
                    r.resolve_tvars()
                )
            }
        })
    }

    /// The refusal of `what`, a runtime test a [`rep_collision`] found
    /// can't tell this apart.
    pub fn untold(&self, what: &str) -> anyhow::Error {
        match self {
            Indiscernible::Pair(a, b) => anyhow::anyhow!(
                "{what} can't tell {} from {}: both have the same runtime form; wrap \
                 them in distinct variants",
                a.resolve_tvars(),
                b.resolve_tvars()
            ),
            Indiscernible::Unordered(_) => {
                unreachable!("a runtime test is no order")
            }
            Indiscernible::Abstract(..) => {
                unreachable!("a runtime test does not look into an abstract type")
            }
        }
    }

    /// Why an abstract type's values fail a comparison: they compare by
    /// a representation outside its module's sight.
    pub fn by_representation(a: &Type, kind: CoreTrait) -> CompactString {
        format_compact!(
            "{} has no {kind:?} implementation, so its values compare by its \
             representation, which can't tell them apart or order them here; \
             implement {kind:?} for it",
            a.resolve_tvars()
        )
    }

    /// What an unordered type is, and how `==` and `!=` compare it.
    pub fn unordered_kind(t: &Type) -> (&'static str, &'static str) {
        match t {
            Type::Fn(_) => ("function", "by identity"),
            _ => ("reference", "by what they point to"),
        }
    }
}

fn rep_ambiguity(
    env: &Env,
    seen: &mut Expanded<Type>,
    open: Open,
    keys_only: bool,
    refs: bool,
    t: &Type,
) -> Option<Indiscernible> {
    ensure_sufficient(|| {
        // with no application in progress, what a ground cell's binding
        // holds rests on nothing the walk assumed
        if !keys_only
            && seen.depth == 0
            && let Type::TVar(tv) = t
            && let judgment = match refs {
                true => Judgment::Ordered,
                false => Judgment::Compared,
            }
            && let Some(r) = tv.ground_verdict(judgment, |b| {
                let r = rep_ambiguity(env, seen, open, keys_only, refs, b);
                (r, !seen.env_read)
            })
        {
            return r;
        }
        walk(seen, ref_at(t), None, |seen| {
            let Some(head) = rep_head(env, t) else {
                seen.env_read = true;
                return None;
            };
            let r = seen.once(super::node_addr(&head), |seen| {
            let t = &*head;
            let mut parts = |ts: &mut dyn Iterator<Item = &Type>| {
                ts.map(|t| rep_ambiguity(env, seen, open, keys_only, refs, t))
                    .find(Option::is_some)
                    .flatten()
            };
            let ordered = refs && !keys_only;
            match &t {
                // a union with a member that is `Any`, by whatever name, is
                // `Any`
                Type::Set(ts)
                    if ts.iter().any(|m| {
                        matches!(resolved_head(env, m).as_deref(), Some(Type::Any))
                    }) =>
                {
                    None
                }
                Type::Set(ts) => {
                    if let Some(r) = parts(&mut ts.iter()) {
                        return Some(r);
                    }
                    if !keys_only {
                        let mut pairs_read = false;
                        for (i, a) in ts.iter().enumerate() {
                            for b in &ts[i + 1..] {
                                let mut pair_seen = RepSeen::default();
                                let c = rep_collision(
                                    env,
                                    &mut pair_seen,
                                    Subject::Beside,
                                    open,
                                    a,
                                    b,
                                );
                                if c.is_some() {
                                    return c;
                                }
                                pairs_read |= pair_seen.env_read;
                            }
                        }
                        seen.env_read |= pairs_read;
                    }
                    None
                }
                Type::Map(m) => {
                    let keys = match keys_only {
                        true => rep_ambiguity(
                            env,
                            &mut Expanded::default(),
                            open,
                            false,
                            true,
                            &m.key,
                        ),
                        false => None,
                    };
                    keys.or_else(|| parts(&mut [&m.key, &m.value].into_iter()))
                }
                Type::Array(e) | Type::List(e) | Type::Error(e) => {
                    parts(&mut std::iter::once(&**e))
                }
                Type::Tuple(ts) | Type::Variant(_, ts, _) => parts(&mut ts.iter()),
                Type::Struct(fs) => parts(&mut fs.iter().map(|(_, t, _)| t)),
                Type::ByRef(..) | Type::Fn(_) if ordered => {
                    Some(Indiscernible::Unordered(t.clone()))
                }
                Type::Abstract { id, params } => {
                    seen.env_read = true;
                    let kind = if ordered { CoreTrait::Ord } else { CoreTrait::Eq };
                    let rep = compared_rep(env, *id, params, kind)?;
                    let inside = walk(
                        seen,
                        abstract_at(t),
                        None,
                        |seen| rep_ambiguity(env, seen, open, keys_only, refs, &rep),
                    );
                    seen.keep(Some(Cow::Owned(rep)));
                    let inside = inside?;
                    let open = |t: &Type| matches!(t, Type::TVar(tv) if tv.open_cell().is_some());
                    // an unknown part is judged as it would be outside
                    Some(match inside {
                        Indiscernible::Pair(a, b) if open(&a) || open(&b) => {
                            Indiscernible::Pair(a, b)
                        }
                        _ => Indiscernible::Abstract(t.clone(), kind),
                    })
                }
                _ => None,
            }
            });
            seen.keep(Some(head));
            r
        })
    })
}

impl Type {
    /// Why this type is not `Discernible`: two members of one union
    /// anywhere in it (not under a reference, a function or an abstract
    /// type) with one runtime form, which comparing its values can't tell
    /// apart; with `ordered`, why it is not `Ordered`: that, or a
    /// reference in the same places.
    pub fn indiscernible(
        &self,
        env: &Env,
        open: Open,
        ordered: bool,
    ) -> Option<Indiscernible> {
        rep_ambiguity(env, &mut Expanded::default(), open, false, ordered, self)
    }

    /// Why a map key type this type holds is not `Ordered`.
    pub fn map_key_failure(&self, env: &Env, open: Open) -> Option<Indiscernible> {
        rep_ambiguity(env, &mut Expanded::default(), open, true, false, self)
    }

    /// The refusal of `self` as a binding of `'name: bound` (`Discernible`
    /// or `Ordered`) for the reason `why`.
    pub fn not_discernible(
        &self,
        bound: &Type,
        name: &str,
        why: &Indiscernible,
    ) -> anyhow::Error {
        format_with_flags(PrintFlag::DerefTVars, || {
            let t = self.resolve_tvars();
            let what = match name.starts_with('_') {
                true => format_compact!("{t} must be {bound} here, but it"),
                false => format_compact!("'{name} must be {bound}, but {t}"),
            };
            match why {
                Indiscernible::Pair(a, b) => anyhow::anyhow!(
                    "{what} holds {} and {}, which have the same runtime form; wrap \
                     them in distinct variants",
                    a.resolve_tvars(),
                    b.resolve_tvars()
                ),
                Indiscernible::Unordered(r) => {
                    let (kind, how) = Indiscernible::unordered_kind(r);
                    let r = r.resolve_tvars();
                    let holds = match r == t {
                        true => format_compact!("is a {kind}"),
                        false => format_compact!("holds the {kind} {r}"),
                    };
                    anyhow::anyhow!(
                        "{what} {holds}: {kind}s have no order, and only == and != \
                         compare them, {how}"
                    )
                }
                Indiscernible::Abstract(a, kind) => {
                    let a = a.resolve_tvars();
                    let reason = Indiscernible::by_representation(&a, *kind);
                    match (a == t, name.starts_with('_')) {
                        (true, true) => {
                            anyhow::anyhow!("{t} must be {bound} here: {reason}")
                        }
                        (true, false) => {
                            anyhow::anyhow!("'{name} must be {bound}, but {reason}")
                        }
                        (false, _) => anyhow::anyhow!("{what} holds {a}: {reason}"),
                    }
                }
            }
        })
    }
}

fn reference_rep(
    env: &Env,
    id: AbstractId,
    params: &GcSlice<Type>,
    kind: CoreTrait,
) -> Option<Type> {
    if env.implements_type(kind, id, params) {
        return None;
    }
    Some(env.abstract_reps.get(&id)?.instantiate_with(params))
}

/// Whether a comparison of values of `t` meets a reference: one where
/// [`Type::indiscernible`] looks.
fn compared_ref(env: &Env, seen: &mut Expanded<Type>, t: &Type, kind: CoreTrait) -> bool {
    ensure_sufficient(|| {
        // XCR gemini for gemini: [bug/high] Both `compared_ref` and `shares_form`
        // deduplicate only `Type::Ref` cycles via `walk(seen, ref_at(t), ...)` and
        // never memoize visited shared composite `Type` nodes by `node_addr`, causing
        // O(2^n) compile and check time on shared type DAGs. An ordinary 24-link
        // tuple-doubling chain (`let x = (x, x)`) takes ~9s in `--expand` via
        // `compared_ref`, and a 28-link chain under a `Discernible` generic takes ~6s
        // in `--check` via `shares_form`, quadrupling every two links and hanging past
        // 30 links. Memoize `false` results per shared composite `node_addr` (retaining
        // visited heads in `seen` so addresses stay unique during the traversal) in
        // both `compared_ref` and `shares_form`. probe:
        // design/review-2026-12-12/repro/t-cast-dag-exponential.sh (t-cast-06)
        // 2026-12-13 gemini: Memoized visited composite node_addr entries in
        // compared_ref and shares_form using seen.once/seen.keep so shared type DAGs
        // walk linearly (compared_through_lowers in bounds/mod.rs is owned by Wave
        // 1-B). Pin:
        // typ::cast::tests::compared_ref_shares_form_and_shallow_linear_on_deep_dags_and_composites.
        // 2026-12-13 gemini: Added node_addr DAG memoization to compared_vars in bounds/mod.rs so
        // t-cast-dag-exponential.sh is linear in both --check and --expand.
        walk(seen, ref_at(t), false, |seen| {
            let head = resolved_head(env, t);
            let node = head.as_deref().and_then(super::node_addr);
            let found = seen
                .once(node, |seen| {
                    let Some(t) = head.as_deref() else { return None };
                    let mut any = |ts: &mut dyn Iterator<Item = &Type>| {
                        Iterator::any(&mut &mut *ts, |t| compared_ref(env, seen, t, kind))
                    };
                    let r = match t {
                        Type::Any | Type::ByRef(..) => true,
                        Type::Primitive(p) => p.intersects(SHARED_PRIMS | Typ::Abstract),
                        Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                            any(&mut ts.iter())
                        }
                        Type::Array(e) | Type::List(e) | Type::Error(e) => {
                            any(&mut std::iter::once(&**e))
                        }
                        Type::Struct(fs) => any(&mut fs.iter().map(|(_, t, _)| t)),
                        Type::Map(m) => any(&mut [&m.key, &m.value].into_iter()),
                        Type::Abstract { id, params } => {
                            match reference_rep(env, *id, params, kind) {
                                None => false,
                                Some(rep) => {
                                    let r = walk(seen, abstract_at(t), false, |seen| {
                                        compared_ref(env, seen, &rep, kind)
                                    });
                                    seen.keep(Some(Cow::Owned(rep)));
                                    r
                                }
                            }
                        }
                        _ => false,
                    };
                    r.then_some(())
                })
                .is_some();
            seen.keep(head);
            found
        })
    })
}

/// Why a `Cast` implementation refused: the message of its
/// `` `InvalidCast(why) ``, else the error as it prints.
fn refusal(e: &Value) -> Cow<'static, str> {
    match rep::variant(e) {
        Some((_, [Value::String(s)])) => Cow::Owned(s.to_string()),
        _ => Cow::Owned(format!("{}", NakedPrefix(e))),
    }
}

/// The data inside `v`, the object of one entry keyed `name` a text
/// format writes an abstract value of the type `name` as (read as its
/// `[key, value]` pairs).
fn unwrapped<'a>(name: &str, v: &'a Value) -> Option<&'a Value> {
    match &rep::array_elems(v)?[..] {
        [entry] => match &rep::array_elems(entry)?[..] {
            [Value::String(k), inside] if k == name => Some(inside),
            _ => None,
        },
        _ => None,
    }
}

/// Whether `v` carries the tag `t` names: a variant held or in payload data
/// form (a data string is a string, never a tag here), or marked abstract data
/// tagged with `t`'s type name.
fn carries_tag(env: &Env, t: &Type, v: &Value) -> bool {
    let Some(head) = rep_head(env, t) else { return false };
    match &*head {
        Type::Variant(tag, args, _) => match rep::read_variant(v) {
            Some((t, rep::Parts::Held(p))) => t == tag && p.len() == args.len(),
            Some((t, rep::Parts::Data(p))) => {
                !args.is_empty() && t == tag && p.len() == args.len()
            }
            None => false,
        },
        Type::Abstract { id, .. } => env.abstract_reps.get(id).is_some_and(|rep| {
            rep::abstract_data(v).is_some_and(|(name, _)| *name == rep.name)
        }),
        _ => false,
    }
}

/// The primitives `v` reads as without leaving its runtime class: every
/// number for a number, its own primitive for anything else.
fn own_class(v: &Value) -> BitFlags<Typ> {
    let t = Typ::get(v);
    if t.is_number() { Typ::number() } else { t.into() }
}

/// Push the members of the union member `t` a union tries one at a time:
/// a name or a variable naming a union is that union's members, and one
/// naming a primitive set that set ([`merge_primitives`] splits them by
/// class). A name met again adds nothing: `named` holds those met.
fn members_by_class<'a>(
    env: &Env,
    t: Cow<'a, Type>,
    out: &mut SmallVec<[Cow<'a, Type>; 8]>,
    named: &mut LPooled<Vec<RefKey>>,
    depth: usize,
) {
    if depth > MAX_UNION_NESTING {
        return out.push(t);
    }
    if let Type::Ref(tr) = &*t
        && let Some(k) = ref_key(tr)
    {
        if named.contains(&k) {
            return;
        }
        named.push(k);
    }
    let head = match &t {
        Cow::Borrowed(t) => rep_head(env, t),
        Cow::Owned(t) => rep_head(env, t).map(|h| Cow::Owned(h.into_owned())),
    };
    ensure_sufficient(|| match &head {
        Some(Cow::Borrowed(Type::Set(ms))) => ms
            .iter()
            .for_each(|m| members_by_class(env, Cow::Borrowed(m), out, named, depth + 1)),
        Some(Cow::Owned(Type::Set(ms))) => ms.iter().for_each(|m| {
            members_by_class(env, Cow::Owned(m.clone()), out, named, depth + 1)
        }),
        Some(h) if let Type::Primitive(p) = &**h => {
            out.push(Cow::Owned(Type::Primitive(*p)))
        }
        _ => out.push(t),
    })
}

/// The primitives of `members`, written or named, as one set split by
/// `classes` and the rest, where the first of them stood: a union reads
/// its primitives in their canonical order however it names them, and
/// each class's with the members of that class.
fn merge_primitives<'a>(
    [own, parsed]: [BitFlags<Typ>; 2],
    members: &mut SmallVec<[Cow<'a, Type>; 8]>,
) {
    let mut prims = BitFlags::empty();
    let mut first = None;
    let mut i = 0;
    members.retain(|t| {
        let keep = match &**t {
            Type::Primitive(p) => {
                prims |= *p;
                first.get_or_insert(i);
                false
            }
            _ => true,
        };
        if keep {
            i += 1;
        }
        keep
    });
    if let Some(at) = first {
        let parts = [prims & own, prims & parsed, prims & !own & !parsed];
        for (k, p) in parts.into_iter().filter(|p| !p.is_empty()).enumerate() {
            members.insert(at + k, Cow::Owned(Type::Primitive(p)))
        }
    }
}

/// Whether the union member `t`, past [`members_by_class`], may read the
/// scalar a text parses as ([`in_own_class`] of it) where the text's own
/// class does not hold it.
fn takes_scalar(env: &Env, t: &Type) -> bool {
    match rep_head(env, t).as_deref() {
        Some(Type::Primitive(p)) => p.intersects(text_scalars()),
        Some(Type::Set(_)) => true,
        _ => false,
    }
}

/// The classes of the scalars a text parses as ([`parsed_scalar`]).
fn text_scalars() -> BitFlags<Typ> {
    Typ::number() | Typ::Bool | Typ::DateTime | Typ::Duration
}

/// How many unions deep [`members_by_class`] looks into a union's members;
/// a deeper one is tried whole.
const MAX_UNION_NESTING: usize = 64;

// XCR gemini for gemini: [bug/high] `in_own_class` (and `fields_in_own_class`)
// recursively walks the full value subtree at every union level without memoizing
// `(type, value_addr)` pairs or using `CastCx::expand`. Although `CastCx::read`
// memoizes `Type::Set` in `Type::cast_inner` to prevent exponential backtracking,
// `Type::cast_member` calls `in_own_class` beforehand on every nested union node: a
// single recursive union takes O(D^2) time, and any overlapping recursive union such as
// `type T = [i64, Array<T>, List<T>]` takes O(2^D) time on both `cast<T>` and
// `pack::read` (a 47-byte depth-22 input takes ~7-11s, quadrupling every +2 depth).
// Thread `CastCx` into `in_own_class` and `fields_in_own_class`, expand `Type::Ref`
// through `CastCx::expand`, and memoize results by `(type_key, value_addr)` gated on
// `cx.built == 0`. probe:
// design/review-2026-12-12/repro/x-panics-cast-in-own-class-exp.sh (x-panics-02)
// 2026-12-13 gemini: Memoized own_class results per type node, replaced recursive list
// walks with list::heads, and switched over_built to iterative work so DAG types never
// blow up in in_own_class. Pin:
// typ::cast::tests::compared_ref_shares_form_and_shallow_linear_on_deep_dags_and_composites.
fn strip_abstract_markers(v: &Value) -> Option<Value> {
    ensure_sufficient(|| {
        if let Some((_, inner)) = rep::abstract_data(v) {
            return Some(strip_abstract_markers(inner).unwrap_or_else(|| inner.clone()));
        }
        rep::map_parts(v, &mut |c| Ok::<_, Infallible>(strip_abstract_markers(c)))
            .unwrap_or_else(|never| match never {})
    })
}

/// Whether `t` may read `v` without leaving `v`'s runtime class, which a
/// union tries before any conversion across classes.
fn in_own_class(env: &Env, cx: &mut CastCx, t: &Type, v: &Value) -> bool {
    ensure_sufficient(|| {
        match t {
            Type::TVar(tv) => {
                return match tv.binding() {
                    Some(b) => in_own_class(env, cx, &b, v),
                    None => true,
                };
            }
            Type::App(c, a) => {
                return match Type::app_filled(c, a) {
                    Some(f) => in_own_class(env, cx, &f, v),
                    None => true,
                };
            }
            _ => (),
        }
        let key = (cx.built == 0)
            .then(|| super::node_addr(t).map(|ta| (ta, (v as *const Value).addr())))
            .flatten();
        if let Some(k) = key
            && let Some((_, r)) = cx.own_class.get(&k)
        {
            return *r;
        }
        let cuts = cx.cuts;
        let r = match t {
            Type::Ref(tr) => {
                let Some(rk) = ref_key(tr).map(|k| (k, (v as *const Value).addr()))
                else {
                    return true;
                };
                let Some(expanded) = cx.expand(env, t, tr) else {
                    return true;
                };
                if !cx.own_class_active.insert(rk.clone()) {
                    cx.cuts += 1;
                    return false;
                }
                let r = in_own_class(env, cx, &expanded, v);
                cx.own_class_active.remove(&rk);
                r
            }
            Type::Any | Type::Bottom | Type::Hole | Type::Bound(_) => true,
            Type::Primitive(s) => rep::kind(v).is_none() && s.intersects(own_class(v)),
            Type::Set(ts) => ts.iter().any(|t| in_own_class(env, cx, t, v)),
            Type::Array(e) => rep::array_elems(v)
                .is_some_and(|a| a.iter().all(|x| in_own_class(env, cx, e, x))),
            Type::List(e) if list::is_list(v) => {
                list::heads(v).all(|x| in_own_class(env, cx, e, x))
            }
            Type::List(e) => {
                rep::kind(v).is_none()
                    && rep::array_elems(v)
                        .is_some_and(|a| a.iter().all(|x| in_own_class(env, cx, e, x)))
            }
            Type::Tuple(ts) => rep::tuple_elems(v).is_some_and(|a| {
                a.len() == ts.len()
                    && ts.iter().zip(a).all(|(t, x)| in_own_class(env, cx, t, x))
            }),
            Type::Struct(fs) => rep::struct_fields(v).is_some_and(|a| {
                a.len() == fs.len()
                    && fs.iter().zip(a).all(|((_, t, _), f)| {
                        rep::field(f).is_some_and(|(_, x)| in_own_class(env, cx, t, x))
                    })
            }),
            Type::Variant(tag, ps, _) => rep::variant(v).is_some_and(|(t, a)| {
                t == tag
                    && a.len() == ps.len()
                    && ps.iter().zip(a).all(|(p, x)| in_own_class(env, cx, p, x))
            }),
            Type::Map(t) => match v {
                Value::Map(m) => m.into_iter().all(|(k, x)| {
                    in_own_class(env, cx, &t.key, k) && in_own_class(env, cx, &t.value, x)
                }),
                _ => false,
            },
            Type::Error(_) => matches!(v, Value::Error(_)),
            Type::Abstract { id, .. } => match v {
                Value::Abstract(_) => true,
                v => env.abstract_reps.get(id).is_some_and(|rep| {
                    rep::abstract_data(v).is_some_and(|(name, _)| *name == rep.name)
                }),
            },
            Type::TVar(_) | Type::App(..) => unreachable!("handled above"),
            _ => matches!(v, Value::Abstract(_)),
        };
        if let Some(k) = key
            && cx.cuts == cuts
        {
            cx.own_class.insert(k, (t.clone(), r));
        }
        r
    })
}

/// Whether unmarked struct data, `[name, value]` pairs, reads into the
/// fields `fs` with each value in its own class.
fn fields_in_own_class(
    env: &Env,
    cx: &mut CastCx,
    fs: &[(ArcStr, Type, crate::typ::WrittenAt)],
    a: &ValArray,
) -> bool {
    a.iter().all(|p| match p {
        Value::Array(kv) if kv.len() == 2 => match (&kv[0], &kv[1]) {
            (Value::String(n), x) => fs
                .iter()
                .find(|(f, _, _)| f == n)
                .is_some_and(|(_, t, _)| in_own_class(env, cx, t, x)),
            _ => false,
        },
        _ => false,
    })
}

/// `v` as the primitive `t`, exactly or not at all. A number converts to
/// a number, and a bool (1 or 0), a datetime (Unix seconds) and a
/// duration (seconds) to an integer or a float, never a decimal; a number
/// to a datetime or a duration (an integer target holds it exactly, a
/// fraction is dropped), a string to what it parses as, a number, bool,
/// datetime or duration to its plain printed form, a decimal to the float
/// nearest it, a float to its decimal (a whole one with a point), and an
/// array of numbers to bytes. Nothing converts to null or to an error.
fn convert(v: Value, t: Typ) -> Option<Value> {
    convert_text(v, t, parsed_scalar)
}

/// [`convert`], `scalar` reading a text as the scalar it parses as
/// ([`parsed_scalar`]) where the conversion needs it.
fn convert_text(
    v: Value,
    t: Typ,
    scalar: impl FnOnce(&str) -> Option<Value>,
) -> Option<Value> {
    match (&v, t) {
        (_, Typ::Null | Typ::Error) => None,
        (v, t) if Typ::get(v) == t => Some(v.clone()),
        (Value::Array(a), Typ::Bytes) => {
            let mut bytes: LPooled<Vec<u8>> = LPooled::take();
            for el in a.iter() {
                match convert(el.clone(), Typ::U8)? {
                    Value::U8(b) => bytes.push(b),
                    _ => return None,
                }
            }
            Some(Value::Bytes(bytes::Bytes::copy_from_slice(&bytes).into()))
        }
        (Value::Array(_) | Value::Map(_), Typ::Map | Typ::Array) => v.cast(t),
        (Value::String(s), t) => parse(s, t, scalar),
        (_, Typ::String) => printed(&v),
        (Value::Decimal(d), Typ::Duration) => decimal_duration(**d),
        (_, Typ::DateTime | Typ::Duration) if Typ::get(&v).is_number() => v.cast(t),
        (_, t) if t.is_integer() && counts(&v) => integer(&v, t),
        (Value::Decimal(d), Typ::F64) => {
            format_compact!("{d}").parse().ok().map(Value::F64)
        }
        (Value::Decimal(d), Typ::F32) => {
            format_compact!("{d}").parse().ok().map(Value::F32)
        }
        (Value::F32(_) | Value::F64(_), Typ::Decimal) => float_decimal(&v),
        (_, t) if t.is_number() && counts(&v) => v.cast(t),
        _ => None,
    }
}

/// A non-negative decimal count of seconds as a `Duration` without rounding
/// through `f64`, dropping any sub-nanosecond digits.
fn decimal_duration(d: rust_decimal::Decimal) -> Option<Value> {
    use rust_decimal::{Decimal, prelude::ToPrimitive};
    if d.is_zero() {
        return Some(Value::Duration(Arc::new(std::time::Duration::ZERO)));
    }
    if d.is_sign_negative() {
        return None;
    }
    let secs = d.trunc().to_u64()?;
    let nanos = (d.fract() * Decimal::from(1_000_000_000u32)).trunc().to_u32()?;
    Some(Value::Duration(Arc::new(std::time::Duration::new(secs, nanos))))
}

/// Build a `netidx_value::Map` from `(k, v)` pairs, inserting pair-by-pair
/// while user `Ord` hooks are active so a non-total comparator cannot panic
/// the bulk sort.
fn map_from_entries(entries: impl IntoIterator<Item = (Value, Value)>) -> Map {
    if abstract_value::value_hooks_loaned() {
        let mut map = Map::default();
        for (k, v) in entries {
            map.insert_cow(k, v);
        }
        map
    } else {
        Map::from_iter(entries)
    }
}

/// The float `v` as the decimal its shortest text names, the number the
/// program wrote, rounded to the decimal's 28 places; a whole one keeps a
/// point (scale 1) where the decimal can hold it, so it prints as the
/// float does (`3.0`), and a zero, one that rounds to zero included, is
/// `0.0` with the float's sign.
fn float_decimal(v: &Value) -> Option<Value> {
    let text = match v {
        Value::F32(f) => format_compact!("{f}"),
        Value::F64(f) => format_compact!("{f}"),
        _ => return None,
    };
    let d: rust_decimal::Decimal = text.parse().ok()?;
    if d.is_zero() {
        let mut zero = rust_decimal::Decimal::new(0, 1);
        zero.set_sign_negative(text.starts_with('-'));
        return Some(Value::Decimal(Arc::new(zero)));
    }
    if d.scale() > 0 {
        return Some(Value::Decimal(Arc::new(d)));
    }
    let mut pointed = d;
    pointed.rescale(1);
    Some(Value::Decimal(Arc::new(match pointed.scale() == 1 && pointed == d {
        true => pointed,
        false => d,
    })))
}

/// The string `s` read as the primitive `t`, `scalar` reading it as the
/// scalar it parses as.
fn parse(
    s: &ArcStr,
    t: Typ,
    scalar: impl FnOnce(&str) -> Option<Value>,
) -> Option<Value> {
    if t == Typ::DateTime
        && let Ok(d) = chrono::DateTime::parse_from_rfc3339(s)
    {
        return Some(Value::DateTime(Arc::new(d.with_timezone(&chrono::Utc))));
    }
    if t.is_integer()
        && let Ok(n) = s.trim().parse::<i128>()
    {
        return of_int(n, t);
    }
    let plain = match t {
        Typ::Decimal => {
            let s = s.trim();
            s.parse::<rust_decimal::Decimal>().ok().map(|d| Value::Decimal(d.into()))
        }
        Typ::F64 => s.trim().parse::<f64>().ok().map(Value::F64),
        Typ::F32 => s.trim().parse::<f32>().ok().map(Value::F32),
        _ => None,
    };
    if plain.is_some() {
        return plain;
    }
    if text_scalars().contains(t) {
        return scalar(s).and_then(|p| convert(p, t));
    }
    if parses_to_collection(s) {
        return None;
    }
    match literal(s) {
        Ok(Value::String(_)) | Err(_) => None,
        Ok(parsed) => convert(parsed, t),
    }
}

/// A number, bool, datetime or duration printed without its type: a
/// datetime in RFC3339 and a duration in seconds, as json writes them,
/// and a whole float with its point.
fn printed(v: &Value) -> Option<Value> {
    let s = match v {
        Value::Bool(b) => format_compact!("{b}"),
        Value::DateTime(d) => format_compact!("{}", d.to_rfc3339()),
        Value::Duration(d) => {
            format_compact!("{}", PlainScalar(&Value::F64(d.as_secs_f64())))
        }
        Value::Decimal(d) => format_compact!("{d}"),
        v if Typ::get(v).is_number() => format_compact!("{}", PlainScalar(v)),
        _ => return None,
    };
    Some(Value::String(s.as_str().into()))
}

/// `v`, a number, bool, datetime or duration, as the integer type `t`, exactly
/// or not at all; a fraction, of a float or of a second, is dropped
/// first.
fn integer(v: &Value, t: Typ) -> Option<Value> {
    let n = match v {
        Value::I8(n) => *n as i128,
        Value::I16(n) => *n as i128,
        Value::I32(n) | Value::Z32(n) => *n as i128,
        Value::I64(n) | Value::Z64(n) => *n as i128,
        Value::U8(n) => *n as i128,
        Value::U16(n) => *n as i128,
        Value::U32(n) | Value::V32(n) => *n as i128,
        Value::U64(n) | Value::V64(n) => *n as i128,
        Value::F32(f) => float_int(*f as f64)?,
        Value::F64(f) => float_int(*f)?,
        Value::Bool(b) => *b as i128,
        Value::DateTime(d) => {
            let secs = d.timestamp() as i128;
            secs + (secs < 0 && d.timestamp_subsec_nanos() > 0) as i128
        }
        Value::Duration(d) => d.as_secs() as i128,
        v => return v.clone().cast(t),
    };
    of_int(n, t)
}

/// Whether `c`, `v` converted, holds all of `v`: converted back to `v`'s
/// class it is `v` again. A string is what it parses as, so `"3.50"` is
/// held exactly by 3.5 and not by 3, and a bool is held by the number 1
/// or 0. `parsed` is the scalar `v` parses as when it is text.
fn holds_exactly(v: &Value, parsed: Option<&Value>, c: &Value) -> bool {
    match (v, c) {
        (Value::String(_), c) => parsed.is_none_or(|p| holds_exactly(p, None, c)),
        (Value::Bool(b), c) if Typ::get(c).is_number() => {
            holds_exactly(&Value::U8(*b as u8), None, c)
        }
        (Value::Decimal(d), Value::Duration(dur)) => {
            rust_decimal::Decimal::from(dur.as_secs())
                .checked_add(rust_decimal::Decimal::new(dur.subsec_nanos() as i64, 9))
                .is_some_and(|exact| exact == **d)
        }
        (v, c) => convert(c.clone(), Typ::get(v)).as_ref() == Some(v),
    }
}

/// Whether the real `c`, `v` converted, holds `v` rounded to its
/// precision: any real but an infinity a finite value overflowed to.
/// `parsed` is the scalar `v` parses as when it is text.
fn holds_rounded(v: &Value, parsed: Option<&Value>, c: &Value) -> bool {
    Typ::get(c).is_real() && !overflowed(v, parsed, c)
}

/// Whether `c` is an infinity read from a finite number, or from text
/// naming one.
fn overflowed(v: &Value, parsed: Option<&Value>, c: &Value) -> bool {
    let infinite = |v: &Value| match v {
        Value::F32(f) => f.is_infinite(),
        Value::F64(f) => f.is_infinite(),
        _ => false,
    };
    infinite(c)
        && !match v {
            Value::String(_) => parsed.is_some_and(infinite),
            v => infinite(v),
        }
}

/// The scalar the text `s` parses as: a number, a bool, a datetime or a
/// duration, the last two as a literal writes one or as interpolation
/// prints it ([`printed_time`]); `None` for anything else.
fn parsed_scalar(s: &str) -> Option<Value> {
    literal(s)
        .ok()
        .filter(|p| text_scalars().contains(Typ::get(p)))
        .or_else(|| long_integer(s))
        .or_else(|| printed_time(s))
}

/// The datetime or the duration `s` is as interpolation prints one
/// (`2020-01-01 00:00:00 UTC`, `90.s`), which `str::parse` reads too. A
/// cast writes another text for each (RFC 3339, seconds) and reads both.
fn printed_time(s: &str) -> Option<Value> {
    let (first, last) = (*s.as_bytes().first()?, *s.as_bytes().last()?);
    let starts = first.is_ascii_digit() || matches!(first, b'-' | b'+');
    if !starts || !last.is_ascii_alphabetic() {
        return None;
    }
    parse_literal_value(s)
        .filter(|v| matches!(v, Value::DateTime(_) | Value::Duration(_)))
}

/// Integer text too long for every integer type: the decimal it names
/// where a decimal holds it exactly, else the f64 nearest it.
fn long_integer(s: &str) -> Option<Value> {
    let digits = s.strip_prefix(['-', '+']).unwrap_or(s);
    if digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    match rust_decimal::Decimal::from_str_exact(s) {
        Ok(d) => Some(Value::Decimal(Arc::new(d))),
        Err(_) => s.parse().ok().map(Value::F64),
    }
}

#[cfg(test)]
thread_local! {
    static LITERALS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static IS_A_NAMES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static SHAPE_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static HOLDS_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static WRITTEN_HOLDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static CAST_MEMBERS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// `s` read as a value literal.
fn literal(s: &str) -> Result<Value> {
    #[cfg(test)]
    LITERALS.with(|n| n.set(n.get() + 1));
    s.parse()
}

/// Whether `v` reads as a number: a number, a bool (1 or 0), a datetime
/// (its Unix seconds) or a duration (its seconds).
fn counts(v: &Value) -> bool {
    matches!(v, Value::Bool(_) | Value::DateTime(_) | Value::Duration(_))
        || Typ::get(v).is_number()
}

fn of_int(n: i128, t: Typ) -> Option<Value> {
    match t {
        Typ::I8 => i8::try_from(n).ok().map(Value::I8),
        Typ::I16 => i16::try_from(n).ok().map(Value::I16),
        Typ::I32 => i32::try_from(n).ok().map(Value::I32),
        Typ::Z32 => i32::try_from(n).ok().map(Value::Z32),
        Typ::I64 => i64::try_from(n).ok().map(Value::I64),
        Typ::Z64 => i64::try_from(n).ok().map(Value::Z64),
        Typ::U8 => u8::try_from(n).ok().map(Value::U8),
        Typ::U16 => u16::try_from(n).ok().map(Value::U16),
        Typ::U32 => u32::try_from(n).ok().map(Value::U32),
        Typ::V32 => u32::try_from(n).ok().map(Value::V32),
        Typ::U64 => u64::try_from(n).ok().map(Value::U64),
        Typ::V64 => u64::try_from(n).ok().map(Value::V64),
        _ => unreachable!("an integer type"),
    }
}

/// Whether `s` reads as an array or a map, which no primitive but a
/// string holds.
fn parses_to_collection(s: &str) -> bool {
    matches!(s.trim_start().as_bytes().first(), Some(b'[' | b'{'))
        && matches!(literal(s), Ok(Value::Array(_) | Value::Map(_)))
}

/// A float's integer part, `None` for NaN or an infinity.
fn float_int(f: f64) -> Option<i128> {
    f.is_finite().then(|| f.trunc() as i128)
}

/// Whether a part of each type a [`map_refs`] walk meets can hold a
/// reference, decided once per type.
type HoldsRef = AHashMap<Type, bool>;

fn map_refs(
    env: &Env,
    holds: &mut HoldsRef,
    t: &Type,
    v: &Value,
    f: &mut dyn FnMut(&Value) -> Value,
) -> Value {
    ensure_sufficient(|| {
        let refs = match holds.get(t) {
            Some(r) => *r,
            None => {
                let r = compared_ref(env, &mut Expanded::default(), t, CoreTrait::Eq);
                holds.insert(t.clone(), r);
                r
            }
        };
        if !refs {
            return v.clone();
        }
        let Some(t) = resolved_head(env, t) else { return v.clone() };
        let t = &*t;
        let mut each = |ts: &mut dyn Iterator<Item = (&Type, &Value)>| {
            let vs: LPooled<Vec<Value>> =
                Iterator::map(&mut &mut *ts, |(t, v)| map_refs(env, holds, t, v, f))
                    .collect();
            vs
        };
        match (t, v) {
            (Type::Any, v) => map_any_refs(env, holds, v, f).unwrap_or_else(|| v.clone()),
            (Type::Primitive(p), v) if p.intersects(SHARED_PRIMS | Typ::Abstract) => {
                map_any_refs(env, holds, v, f).unwrap_or_else(|| v.clone())
            }
            (Type::ByRef(..), v) => f(v),
            (Type::Set(ts), v) => match member_of(env, ts, v) {
                Some(i) => map_refs(env, holds, &ts[i], v, f),
                None => v.clone(),
            },
            (Type::Error(e), Value::Error(x)) => {
                Value::Error(map_refs(env, holds, e, x, f).into())
            }
            (Type::Array(e), v) if let Some(x) = rep::array_elems(v) => {
                let mut vs = each(&mut x.iter().map(|v| (&**e, v)));
                Value::Array(ValArray::from_iter_exact(vs.drain(..)))
            }
            (Type::List(e), v) => {
                let vs: LPooled<Vec<Value>> = list::Iter::new(v.clone())
                    .map(|v| map_refs(env, holds, e, &v, f))
                    .collect();
                list::from_iter(vs.iter().cloned())
            }
            (Type::Tuple(ts), v)
                if let Some(x) = rep::tuple_elems(v)
                    && x.len() == ts.len() =>
            {
                let mut vs = each(&mut ts.iter().zip(x.iter()));
                rep::tuple(vs.drain(..))
            }
            (Type::Variant(tag, ts, _), v)
                if let Some((_, x)) = rep::variant(v)
                    && !x.is_empty()
                    && x.len() == ts.len() =>
            {
                let mut vs = each(&mut ts.iter().zip(x.iter()));
                rep::make_variant(tag.clone(), vs.drain(..))
            }
            (Type::Struct(fs), v)
                if let Some(x) = rep::struct_fields(v)
                    && x.len() == fs.len() =>
            {
                let mut vs: LPooled<Vec<Value>> = fs
                    .iter()
                    .zip(x.iter())
                    .map(|((_, t, _), field)| match rep::field(field) {
                        Some((n, v)) => {
                            rep::make_field(n.clone(), map_refs(env, holds, t, v, f))
                        }
                        None => field.clone(),
                    })
                    .collect();
                rep::structure_of_fields(vs.drain(..))
            }
            // XCR gemini for gemini: [bug/high] `map_refs` clones `Type::Map` keys
            // unchanged and recurses only into map values, even though `compared_ref`
            // inspects `m.key` and `map_any_refs` (via `rep::map_parts`) maps both keys
            // and values. An abstract key type holding a reference with `impl Ord` but
            // no `impl Eq` is a legal `Ordered` map key whose `==` compares
            // structurally via `map_refs`; for two aliased place references in such
            // keys, `k1 == k2` and comparing the maps as `Any` both return `true`,
            // whereas `Map<Key, i64>` equality returns `false` and `TargetWatch` fails
            // to watch moving place references inside map keys. Map keys through
            // `map_refs(env, holds, &t.key, k, f)` alongside values (preserving
            // custom-`Ord` entry ordering or rebuilding under hooks consistently with
            // `map_any_refs`). probe:
            // design/review-2026-12-12/repro/t-cast-map-refs-ord-key.gx (t-cast-07)
            // 2026-12-13 gemini: Updated map_refs to walk Type::Map keys as well as
            // values, covering Ord-only abstract keys. Pin:
            // lang::cr_select_cast::map_refs_walks_ord_only_abstract_map_keys.
            (Type::Map(t), Value::Map(m)) => Value::Map(
                m.into_iter()
                    .map(|(k, v)| {
                        (
                            map_refs(env, holds, &t.key, k, f),
                            map_refs(env, holds, &t.value, v, f),
                        )
                    })
                    .collect(),
            ),
            (Type::Abstract { id, params }, v)
                if let Some(g) = abstract_value::get(v)
                    && g.id == *id
                    && let Some(rep) = reference_rep(env, *id, params, CoreTrait::Eq) =>
            {
                let payload = map_refs(env, holds, &rep, &g.payload, f);
                g.with_payload(payload)
            }
            (_, v) => v.clone(),
        }
    })
}

fn map_any_refs(
    env: &Env,
    holds: &mut HoldsRef,
    v: &Value,
    f: &mut dyn FnMut(&Value) -> Value,
) -> Option<Value> {
    ensure_sufficient(|| {
        if crate::reference::cell(v).is_some() {
            return Some(f(v));
        }
        if let Some(g) = abstract_value::get(v) {
            let rep = reference_rep(env, g.id, &g.params, CoreTrait::Eq)?;
            if !compared_ref(env, &mut Expanded::default(), &rep, CoreTrait::Eq) {
                return None;
            }
            let payload = map_refs(env, holds, &rep, &g.payload, f);
            return Some(g.with_payload(payload));
        }
        rep::map_parts(v, &mut |v| Ok::<_, Infallible>(map_any_refs(env, holds, v, f)))
            .unwrap_or_else(|never| match never {})
    })
}

impl Type {
    /// Whether comparing values of this type meets a reference: `==`
    /// compares such values by [`Self::map_refs`].
    pub fn compares_refs(&self, env: &Env) -> bool {
        compared_ref(env, &mut Expanded::default(), self, CoreTrait::Eq)
    }

    pub fn orders_refs(&self, env: &Env) -> bool {
        compared_ref(env, &mut Expanded::default(), self, CoreTrait::Ord)
    }

    /// `v`, a value of this type, with each reference a comparison meets
    /// replaced by `f` of it.
    pub fn map_refs(
        &self,
        env: &Env,
        v: &Value,
        f: &mut dyn FnMut(&Value) -> Value,
    ) -> Value {
        map_refs(env, &mut LPooled::take(), self, v, f)
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use crate::{
        Gc, GcSlice,
        env::Env,
        expr::{ModPath, parser::parse_type},
        typ::{AbstractId, CastInput, FnType, Mutability, TVar, Type, Unnamed},
    };
    use ahash::AHashMap;
    use arcstr::literal;
    use netidx_value::{Typ, Value};
    use std::{borrow::Cow, time::Duration};
    use triomphe::Arc;

    /// An env holding the typedefs `defs` at the root, and `t` there.
    pub(crate) fn typed(defs: &[(&str, &str)], t: &str) -> (Env, Type) {
        Env::typed_at_root(defs, t).unwrap()
    }

    /// The type `t` written at the root of `env`.
    pub(crate) fn parsed(env: &Env, t: &str) -> Type {
        let t = parse_type(t).unwrap().scope_refs(&ModPath::root());
        t.seed_refs(env);
        t
    }

    /// `links` applications over a `leaf`, each of `P` to the two below
    /// it but the top, of `top`: every link one node, shared by the two
    /// above it.
    fn application_dag(env: &Env, links: usize, top: &str, leaf: &str) -> Type {
        let mut below = vec![parsed(env, leaf), parsed(env, "[Array<i64>, null]")];
        for i in 0..links {
            let name = if i + 1 == links { top } else { "P" };
            let [q, p] = below.last_chunk().unwrap().clone();
            let params = AHashMap::from_iter([(literal!("p"), p), (literal!("q"), q)]);
            below.push(parsed(env, &format!("{name}<'p, 'q>")).replace_tvars(&params));
        }
        below.pop().unwrap()
    }

    // A search for a part (`Type::holds`) walks each shared application
    // of a DAG once: where it finds nothing and where every link holds
    // what it looks for, and inside a definition being decided, which the
    // top link of `Q` is when the links below it are met again. As a
    // tree, the links below one are Fibonacci many.
    #[test]
    fn a_search_walks_a_dag_of_applications_once() {
        const LINKS: usize = 40;
        let defs = [
            ("P<'x, 'y>", "[Array<'x>, Array<'y>, null]"),
            ("Q<'x, 'y>", "[List<'x>, List<'y>, null]"),
        ];
        let (env, _) = typed(&defs, "i64");
        for (top, leaf, held) in
            [("P", "i64", false), ("Q", "i64", false), ("Q", "Any", true)]
        {
            let dag = application_dag(&env, LINKS, top, leaf);
            super::HOLDS_STEPS.with(|s| s.set(0));
            assert_eq!(dag.holds_abstract(&env), held, "{top} over {leaf}");
            let steps = super::HOLDS_STEPS.with(|s| s.get());
            assert!(steps <= 32 * LINKS, "{top} over {leaf}: {steps} steps");
        }
    }

    // A search that finds nothing under an application while a definition
    // it names is being decided says nothing of the application: `B`'s
    // `C<i64>` is first met inside `A`, before `A`'s own `_`, and `W`
    // holds what its second parameter does alone.
    #[test]
    fn a_search_keeps_no_verdict_that_rests_on_a_definition_being_decided() {
        let defs = [
            ("A", "[`Go(B), `Yes(_)]"),
            ("B", "(C<i64>, i64)"),
            ("C<'p>", "[Array<A>, 'p]"),
            ("W<'x, 'y>", "(fn(a: 'x) -> i64, 'y)"),
        ];
        let (env, both) = typed(&defs, "W<A, B>");
        assert!(both.holds_bottom(&env));
        assert!(!parsed(&env, "W<B, i64>").holds_bottom(&env));
    }

    // A select's shallow test over `type T0 = [null, (T1, T1)]`, .. walks
    // each typedef once, not once per path.
    #[test]
    fn shallow_discriminant_walks_a_typedef_dag_once() {
        let depth = 26;
        let names: Vec<String> = (0..=depth).map(|i| format!("T{i}")).collect();
        let bodies: Vec<String> = (0..=depth)
            .map(|i| match i {
                i if i == depth => "i64".into(),
                i => format!("[null, (T{}, T{})]", i + 1, i + 1),
            })
            .collect();
        let defs: Vec<(&str, &str)> =
            names.iter().zip(bodies.iter()).map(|(n, b)| (&**n, &**b)).collect();
        let (env, scrutinee) = typed(&defs, "T0");
        let pred = parse_type("(T1, T1)").unwrap().scope_refs(&ModPath::root());
        pred.seed_refs(&env);
        super::SHAPE_STEPS.with(|s| s.set(0));
        pred.shallow_discriminant(&env, &scrutinee);
        let steps = super::SHAPE_STEPS.with(|s| s.get());
        assert!(steps <= 16 * depth, "{steps} steps over depth {depth}");
    }

    /// `type O<'a> = ['a, null]` and, to `n`, `type Oi = Array<O<Array<..
    /// Oi+1>>>`, each `O` applied to a larger argument than the last: a
    /// finite chain, the root `O0`.
    pub(crate) fn opt_chain(o: &str, n: usize) -> Vec<(String, String)> {
        let mut defs = vec![(format!("{o}<'a>"), "['a, null]".to_string())];
        for i in 0..n {
            let next = match i + 1 == n {
                true => "i64".to_string(),
                false => format!("{o}{}", i + 1),
            };
            let arg = (0..=i).fold(next, |t, _| format!("Array<{t}>"));
            defs.push((format!("{o}{i}"), format!("Array<{o}<{arg}>>")));
        }
        defs
    }

    pub(crate) fn typed_chain(o: &str, n: usize) -> (Env, Type) {
        let defs = opt_chain(o, n);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        typed(&defs, &format!("{o}0"))
    }

    // A non-recursive typedef applied to ever larger arguments down a
    // finite chain of typedefs is compared and keyed as its expansion.
    #[test]
    fn a_finite_chain_of_larger_arguments_is_discernible() {
        let (env, t) = typed_chain("O", 8);
        assert!(t.indiscernible(&env, super::Open::Benign, true).is_none());
        assert!(t.map_key_failure(&env, super::Open::Benign).is_none());
        let u = parsed(&env, "[O0, string]");
        assert!(u.indiscernible(&env, super::Open::Benign, true).is_none());
    }

    // A value read through one definition applied twice, the second time
    // to a larger argument, is read by the inner application.
    #[test]
    fn a_definition_applied_twice_over_one_value_reads_it() {
        let v = crate::rep::structure([(arcstr::literal!("x"), Value::I64(1))]);
        for o in ["['a, null]", "'a"] {
            let defs = [("O<'a>", o), ("B", "O<{x: i64}>"), ("A", "O<B>")];
            let (env, a) = typed(&defs, "A");
            assert_eq!(a.try_cast_value(&env, v.clone()), Ok(v.clone()), "{o}");
            assert!(a.is_a(&env, &v), "{o}");
            let b = parsed(&env, "B");
            let printed = |t: &Type| {
                format!("{}", crate::typ::tval::TVal { env: &env, typ: t, v: &v })
            };
            assert_eq!(printed(&a), printed(&b), "{o}");
        }
    }

    // A definition nested in its own argument is walked at each
    // application: a union of one shape inside the inner is found.
    #[test]
    fn a_nested_application_is_searched_for_shapes() {
        let defs = [("O<'a>", "['a, null]"), ("X", "[(i64, i64), (string, string)]")];
        let (env, t) = typed(&defs, "Array<O<O<X>>>");
        assert!(super::shapes_collide(&t, &env, &mut super::ShapeSeen::default()));
    }

    /// A select's shallow test over a union holding a DAG of tuples walks
    /// each shared node once, not once per path.
    #[test]
    fn shallow_discriminant_walks_a_shared_dag_once() {
        let n = 20;
        let mut t = parse_type("i64").unwrap();
        for _ in 0..n {
            t = Type::Tuple(GcSlice::from_iter([t.clone(), t]));
        }
        let scrutinee =
            Type::Set(GcSlice::from_iter([parse_type("null").unwrap(), t.clone()]));
        super::SHAPE_STEPS.with(|s| s.set(0));
        assert!(t.shallow_discriminant(&Env::default(), &scrutinee).is_some());
        let steps = super::SHAPE_STEPS.with(|s| s.get());
        assert!(steps <= 4 * n, "{steps} steps over a DAG of depth {n}");
    }

    /// Where the member a predicate meets holds `Any`, the shallow test
    /// keeps the predicate's part that does not hold the member's: the
    /// arm's own types there, which only this test checks. A part behind
    /// a function type or a reference is no test's to read.
    #[test]
    fn shallow_discriminant_keeps_a_part_narrower_than_any() {
        let (env, _) = typed(&[("V", "Any"), ("P", "(V, i64)")], "V");
        let shallow = |pred: &str, scrutinee: &str| {
            let d =
                parsed(&env, pred).shallow_discriminant(&env, &parsed(&env, scrutinee));
            d.map(|t| t.to_string())
        };
        let some = |t: &str| Some(t.to_string());
        assert_eq!(shallow("((i64, i64), i64)", "(Any, i64)"), some("((i64, i64), Any)"));
        assert_eq!(shallow("(Any, i64)", "(Any, i64)"), some("(Any, Any)"));
        assert_eq!(shallow("(Array<i64>, i64)", "[P, null]"), some("(Array<i64>, Any)"));
        assert_eq!(
            shallow("(Array<i64>, Array<i64>)", "(Array<i64>, Array<Any>)"),
            some("(Any, Array<i64>)")
        );
        assert_eq!(
            shallow("`S({a: `K(i64)}, i64)", "[`S({a: Any}, i64), `N]"),
            some("`S({ a: `K(i64) }, Any)")
        );
        assert_eq!(shallow("Array<(i64, i64)>", "Array<Any>"), some("Array<(i64, i64)>"));
        assert_eq!(
            shallow("Map<string, (i64, i64)>", "Map<string, V>"),
            some("Map<Any, (i64, i64)>")
        );
        assert_eq!(
            shallow("(fn() -> Any, &Any, i64)", "(fn() -> Any, &Any, i64)"),
            some("(Any, Any, Any)")
        );
        assert_eq!(shallow("((i64, i64), i64)", "((i64, i64), i64)"), some("(Any, Any)"));
    }

    /// A part kept under a member holding `Any` is shallowed in turn, so
    /// the test of a nested pattern over a recursive type reads the
    /// pattern's depth, never the value's. A named part is not expanded:
    /// a written predicate recursive beside its member ends.
    #[test]
    fn shallow_discriminant_shallows_a_kept_part_in_turn() {
        let defs = [
            ("L", "[`Cons(Any, L), `Nil]"),
            ("N", "[`Cons(i64, N), `Nil]"),
            ("T", "[`Node(Any, T, T), `Leaf]"),
        ];
        let (env, _) = typed(&defs, "L");
        let shallow = |pred: &str, scrutinee: &str| {
            let d =
                parsed(&env, pred).shallow_discriminant(&env, &parsed(&env, scrutinee));
            d.map(|t| t.to_string())
        };
        let some = |t: &str| Some(t.to_string());
        assert_eq!(
            shallow("`Cons(Any, `Cons(Any, L))", "L"),
            some("`Cons(Any, `Cons(Any, Any))")
        );
        assert_eq!(
            shallow("`Cons(Any, `Cons((i64, i64), `Cons(Any, L)))", "L"),
            some("`Cons(Any, `Cons((i64, i64), `Cons(Any, Any)))")
        );
        assert_eq!(
            shallow("`Node(Any, `Node((i64, i64), T, T), `Leaf)", "T"),
            some("`Node(Any, `Node((i64, i64), Any, Any), `Leaf)")
        );
        assert_eq!(
            shallow("(((i64, i64), i64), i64)", "((Any, i64), i64)"),
            some("(((i64, i64), Any), Any)")
        );
        assert_eq!(
            shallow("([(i64, i64), null], i64)", "([(Any, i64), null], i64)"),
            some("([null, (i64, i64)], Any)")
        );
        assert_eq!(shallow("N", "L"), some("[`Cons(i64, N), `Nil]"));
    }

    /// A runtime-form walk keys the pair it is at by its sides' nodes: a
    /// named type against a DAG of tuples 64 deep, 2^64 leaves read as a
    /// tree, ends.
    #[test]
    fn a_form_walk_keys_a_shared_side_by_its_nodes() {
        let (env, r) = typed(&[("R", "[(R, R), `Z]")], "R");
        let mut t = parsed(&env, "`Y");
        for _ in 0..64 {
            t = Type::Tuple(GcSlice::from_iter([t.clone(), t]));
        }
        assert!(r.rep_collision(&env, &t).is_none());
        assert!(t.rep_collision(&env, &r).is_none());
    }

    /// A cell with two bounds that are types collides where each bound
    /// does, and a bound that collides clears no pair of names for the
    /// parts of the walk after it.
    #[test]
    fn a_bound_that_collides_clears_no_pair_for_the_next_part() {
        let defs = [("X", "{r: &i64}"), ("Y", "{r: &string}")];
        let (env, _) = typed(&defs, "null");
        let cell = TVar::empty_named(literal!("c"));
        cell.add_cell_constraint(parsed(&env, "X"));
        cell.add_cell_constraint(parsed(&env, "{q: i64}"));
        let cell = Type::TVar(cell);
        let (x, y) = (parsed(&env, "X"), parsed(&env, "Y"));
        let tuple =
            |a: &Type, b: &Type| Type::Tuple(GcSlice::from_iter([a.clone(), b.clone()]));
        assert!(cell.rep_collision_open(&env, &y).is_none());
        assert!(x.rep_collision_open(&env, &y).is_some());
        assert!(y.rep_collision_open(&env, &x).is_some());
        assert!(tuple(&cell, &y).rep_collision_open(&env, &tuple(&y, &x)).is_some());
    }

    /// A dispatch's members collide at a part only where every other part
    /// of one passes a value of the other, as a select arm's test does.
    #[test]
    fn a_dispatch_member_is_told_by_another_part() {
        let (env, _) = typed(&[], "null");
        let judged = |a: &str, b: &str| {
            let (a, b) = (parsed(&env, a), parsed(&env, b));
            a.rep_collision_open(&env, &b).is_some()
        };
        assert!(!judged("(&i64, i64)", "(&string, string)"));
        assert!(!judged("`K(&i64, i64)", "`K(&string, null)"));
        assert!(judged("(&i64, Array<i64>)", "(&string, Array<string>)"));
        assert!(judged("(&i64, i64)", "(&string, 'a)"));
    }

    /// `type L1 = [`A, `B]; type M1 = [`A, `C]` and, to `n`, `type Li =
    /// [Li-1, Mi-1]; type Mi = [Mi-1, Li-1]`: each name holds the next two.
    pub(crate) fn union_dag(n: usize) -> Vec<(String, String)> {
        let mut defs =
            vec![("L1".into(), "[`A, `B]".into()), ("M1".into(), "[`A, `C]".into())];
        for i in 2..=n {
            defs.push((format!("L{i}"), format!("[L{}, M{}]", i - 1, i - 1)));
            defs.push((format!("M{i}"), format!("[M{}, L{}]", i - 1, i - 1)));
        }
        defs
    }

    // A union's members past the unions its names hold expand each name
    // once, however many paths reach it.
    #[test]
    fn union_members_expand_each_name_once() {
        let defs = union_dag(20);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, "L20");
        let head = super::rep_head(&env, &t).map(|h| h.into_owned());
        let Some(Type::Set(ms)) = &head else { panic!("L20 is a union") };
        let mut out = smallvec::SmallVec::new();
        let mut named = poolshark::local::LPooled::take();
        for m in ms.iter() {
            super::members_by_class(&env, Cow::Borrowed(m), &mut out, &mut named, 0)
        }
        let leaves: Vec<String> = out.iter().map(|m| m.to_string()).collect();
        assert_eq!(leaves, ["`A", "`B", "`A", "`C"]);
        let v = Value::String(arcstr::literal!("C"));
        let flat = parse_type("[`A, `B, `C]").unwrap();
        assert_eq!(t.cast_value(&env, v.clone()), flat.cast_value(&env, v));
    }

    // So do the member lists a select reads (`union_members`, the
    // shallow test's `flatten_union_members`): L1 and M1 once each, not
    // 2^15 times.
    #[test]
    fn select_members_expand_each_application_once() {
        let defs = union_dag(16);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, "L16");
        let mut members = smallvec::SmallVec::new();
        t.union_members(&env, &mut members).unwrap();
        let leaves: Vec<String> = members.iter().map(|m| m.to_string()).collect();
        assert_eq!(leaves, ["`A", "`B", "`A", "`C"]);
        let mut flat = poolshark::local::LPooled::take();
        super::flatten_union_members(&t, &env, &mut flat).unwrap();
        assert_eq!(&*flat, &members[..]);
    }

    // An is_a walk over a DAG of named unions decides each reference once
    // at a value, and may_be_error expands each name once: a value no
    // member holds costs each of the 39 names at most once per reference
    // to it (two), and a type no member of which is an error each name
    // once, not each of the 2^19 paths.
    #[test]
    fn walks_over_a_union_dag_take_each_name_once() {
        let defs = union_dag(20);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, "L20");
        let d = crate::rep::make_variant(arcstr::literal!("D"), [Value::I64(1)]);
        let c = crate::rep::make_variant(arcstr::literal!("C"), []);
        let names = |v: &Value| {
            super::IS_A_NAMES.with(|n| n.set(0));
            let r = t.is_a(&env, v);
            (r, super::IS_A_NAMES.with(|n| n.get()))
        };
        let (holds, n) = names(&d);
        assert!(!holds && n <= 2 * 39, "{n} names");
        assert!(names(&c).0);
        crate::typ::tvar::MAY_BE_ERROR_NAMES.with(|n| n.set(0));
        assert!(
            !t.may_be_error(&env, false, crate::typ::tvar::RigidCheck::None).unwrap()
        );
        assert_eq!(crate::typ::tvar::MAY_BE_ERROR_NAMES.with(|n| n.get()), 39);
    }

    // A text cast into a union parses the text as a literal once, and only
    // where a member may read the scalar it parses as.
    #[test]
    fn a_union_parses_its_text_once_and_only_for_a_scalar_member() {
        let parses = |t: &str, v: Value| {
            let (env, t) = typed(&[], t);
            super::LITERALS.with(|n| n.set(0));
            let r = t.cast_value(&env, v);
            (r, super::LITERALS.with(|n| n.get()))
        };
        let s = |s: &str| Value::String(s.into());
        let strs = |ss: &[&str]| Value::Array(ss.iter().map(|x| s(x)).collect());
        let a = crate::rep::make_variant(arcstr::literal!("A"), []);
        assert_eq!(parses("[`A, null]", s("A")), (a.clone(), 0));
        assert_eq!(parses("[`A, `B(i64)]", s("A")), (a.clone(), 0));
        assert_eq!(parses("[string, `Z]", s("w1")), (s("w1"), 0));
        assert_eq!(parses("Array<[`A, null]>", strs(&["A", "A", "A"])).1, 0);
        assert_eq!(parses("[i64, `A]", s("3")), (Value::I64(3), 1));
        assert_eq!(parses("[i64, `A]", s("A")), (a, 1));
        assert_eq!(parses("[f32, bool, `A]", s("true")), (Value::Bool(true), 1));
        let d = "3.0".parse::<rust_decimal::Decimal>().unwrap();
        let d = Value::Decimal(triomphe::Arc::new(d));
        assert_eq!(parses("[duration, decimal]", s("3.0")), (d, 1));
        assert_eq!(parses("Array<[i64, `A]>", strs(&["3", "A", "4"])).1, 3);
    }

    // A failing union read costs what the data's size does: each union
    // reads each value once, however many members try it.
    #[test]
    fn failing_union_read_is_linear() {
        let (env, j) = typed(&[("J", "[i64, (J, i64), Array<J>]")], "J");
        let mut v = Value::Array([Value::from("x"), Value::I64(1)].into_iter().collect());
        for _ in 0..22 {
            v = Value::Array([v, Value::I64(1)].into_iter().collect());
        }
        super::CAST_MEMBERS.with(|n| n.set(0));
        let r = j.cast_value(&env, v);
        let calls = super::CAST_MEMBERS.with(|n| n.get());
        assert!(format!("{r}").contains("no member admits it"), "{r}");
        assert!(calls <= 128, "{calls} cast_member calls for depth 22");
    }

    /// Struct data as a text format hands it over: `[name, value]` pairs.
    fn object(fields: &[(&str, Value)]) -> Value {
        let pairs = fields.iter().map(|(n, v)| {
            Value::Array([Value::String((*n).into()), v.clone()].into_iter().collect())
        });
        Value::Array(pairs.collect())
    }

    /// What `t` reads of `v`, or the text of its refusal.
    fn read(env: &Env, t: &Type, v: Value, unnamed: Unnamed) -> Result<Value, String> {
        t.cast_with(env, None, v, CastInput::Data, true, unnamed).map_err(|e| match &e {
            Value::Error(inner) => match crate::rep::variant(inner) {
                Some((_, [Value::String(why)])) => why.to_string(),
                _ => format!("{e}"),
            },
            _ => format!("{e}"),
        })
    }

    // A struct reads the fields it names. A field of the data it does not
    // name is dropped where the cast is told to drop it and refused by its
    // name otherwise, as a field the data omits is.
    #[test]
    fn a_struct_reads_the_fields_it_names() {
        let (env, t) = typed(&[], "{name: string, qty: i64}");
        let named = [("name", Value::from("a")), ("qty", Value::I64(1))];
        let more = [named[0].clone(), ("note", Value::from("hi")), named[1].clone()];
        let whole = read(&env, &t, object(&named), Unnamed::Refused).unwrap();
        assert_eq!(read(&env, &t, object(&more), Unnamed::Dropped), Ok(whole));
        let refused = read(&env, &t, object(&more), Unnamed::Refused).unwrap_err();
        assert!(refused.ends_with("the type names no field note"), "{refused}");
        for unnamed in [Unnamed::Dropped, Unnamed::Refused] {
            let missing = read(&env, &t, object(&named[..1]), unnamed).unwrap_err();
            assert!(missing.ends_with("the field qty is missing"), "{missing}");
        }
    }

    // A datetime and a duration are read from the text a cast writes and
    // from the one interpolation prints; a text that is neither is refused,
    // and a string member of a union keeps the text.
    #[test]
    fn a_time_is_read_from_both_its_text_forms() {
        let cast = |t: &str, s: &str| {
            let (env, t) = typed(&[], t);
            t.cast_value(&env, Value::String(arcstr::ArcStr::from(s)))
        };
        let at = cast("datetime", "2020-01-01T00:00:00+00:00");
        assert!(matches!(at, Value::DateTime(_)), "{at}");
        assert_eq!(cast("datetime", "2020-01-01 00:00:00 UTC"), at);
        assert_eq!(cast("[datetime, null]", "2020-01-01 00:00:00 UTC"), at);
        let long = cast("duration", "90.0");
        assert!(matches!(long, Value::Duration(_)), "{long}");
        assert_eq!(cast("duration", "90.s"), long);
        assert_eq!(cast("[i64, duration]", "90.s"), long);
        assert_eq!(cast("[string, duration]", "90.s"), Value::String(literal!("90.s")));
        for (t, s) in
            [("datetime", "2020-01-01 UTC"), ("duration", "90.x"), ("duration", "s")]
        {
            assert!(matches!(cast(t, s), Value::Error(_)), "{t} read {s}");
        }
    }

    // A member of a union that names every field of the data reads it
    // before one that would drop a field.
    #[test]
    fn a_union_reads_a_struct_whole_before_it_drops_a_field() {
        let (env, t) = typed(&[], "[{a: i64}, {a: i64, b: string}]");
        let (_, both) = typed(&[], "{a: i64, b: string}");
        let doc = object(&[("a", Value::I64(1)), ("b", Value::from("x"))]);
        let whole = read(&env, &both, doc.clone(), Unnamed::Refused).unwrap();
        assert_eq!(read(&env, &t, doc, Unnamed::Dropped), Ok(whole));
    }

    // A refusal names the path from the cast's value to what it refused,
    // through a union too, whose own refusal stands where no member's was
    // raised inside the value.
    #[test]
    fn a_refusal_names_the_path_of_what_it_refused() {
        let array = |vs: &[Value]| Value::Array(vs.iter().cloned().collect());
        let order = "{id: i64, items: Array<{name: string, qty: i64}>, \
                     ship: [{city: string, zip: i64}, null]}";
        let (env, t) = typed(&[], order);
        let item = |q: Value| object(&[("name", Value::from("a")), ("qty", q)]);
        let items = array(&[item(Value::I64(1)), item(Value::from("x"))]);
        let doc = object(&[("id", Value::I64(1)), ("items", items)]);
        let e = read(&env, &t, doc, Unnamed::Dropped).unwrap_err();
        assert!(e.starts_with(r#"items[1].qty: can't cast "x" to i64"#), "{e}");
        let ship = object(&[("city", Value::from("x")), ("zip", Value::from("no"))]);
        let doc = object(&[("id", Value::I64(1)), ("items", array(&[])), ("ship", ship)]);
        let e = read(&env, &t, doc, Unnamed::Dropped).unwrap_err();
        assert!(e.starts_with(r#"ship.zip: can't cast "no" to i64"#), "{e}");
        let (env, t) = typed(&[], "(i64, (i64, Map<string, i64>))");
        let map = object(&[("k", array(&[]))]);
        let doc = array(&[Value::I64(1), array(&[Value::I64(2), map])]);
        let e = read(&env, &t, doc, Unnamed::Refused).unwrap_err();
        assert!(e.starts_with(r#".1.1{"k"}: can't cast [] to i64"#), "{e}");
        let (env, t) = typed(&[], "[`A(i64), `B]");
        let e = read(&env, &t, Value::from("x"), Unnamed::Refused).unwrap_err();
        assert!(e.ends_with("no member admits it"), "{e}");
    }

    #[test]
    fn decimal_casts_to_duration_exactly() {
        let (env, dur_t) = typed(&[], "duration");
        assert!(dur_t.holds_exact_number(&env));
        let text_exact = CastInput::Text { exact_floats: true };
        let exact = |s: &str| {
            let d: rust_decimal::Decimal = s.parse().unwrap();
            dur_t.cast_with(
                &env,
                None,
                Value::Decimal(Arc::new(d)),
                text_exact,
                true,
                Unnamed::Refused,
            )
        };
        assert_eq!(exact("0.0"), Ok(Value::Duration(Arc::new(Duration::ZERO))));
        assert_eq!(
            exact("1.000000001"),
            Ok(Value::Duration(Arc::new(Duration::new(1, 1))))
        );
        assert_eq!(
            exact("18446744073709551615.999999999"),
            Ok(Value::Duration(Arc::new(Duration::new(u64::MAX, 999_999_999))))
        );
        assert!(exact("-1.0").is_err());
        assert!(exact("18446744073709551616.0").is_err());
        // union `[duration, decimal]` keeps a decimal as decimal rather than converting
        let (env, both) = typed(&[], "[duration, decimal]");
        let d = Value::Decimal(Arc::new("3.5".parse().unwrap()));
        assert_eq!(
            both.cast_with(&env, None, d.clone(), text_exact, true, Unnamed::Refused),
            Ok(d)
        );
        // union `[duration, string]` reads exact decimal seconds as duration
        let (env, dur_or_str) = typed(&[], "[duration, string]");
        let d = Value::Decimal(Arc::new("90.000000123".parse().unwrap()));
        assert_eq!(
            dur_or_str.cast_with(&env, None, d, text_exact, true, Unnamed::Refused),
            Ok(Value::Duration(Arc::new(Duration::new(90, 123))))
        );
    }

    #[test]
    fn unmarked_data_starting_with_a_tag_falls_back_when_payload_misses() {
        let arr =
            Value::Array([Value::from("A"), Value::from("x")].into_iter().collect());
        let (env, u_arr) = typed(&[], "[`A(i64), Array<string>]");
        assert_eq!(read(&env, &u_arr, arr.clone(), Unnamed::Refused), Ok(arr.clone()));
        let (env, u_tup) = typed(&[], "[`A(i64), (string, string)]");
        let expected_tup = crate::rep::tuple([Value::from("A"), Value::from("x")]);
        assert_eq!(read(&env, &u_tup, arr.clone(), Unnamed::Refused), Ok(expected_tup));
        // when the payload fits, the tagged variant still has priority
        let fits = Value::Array([Value::from("A"), Value::I64(7)].into_iter().collect());
        let (env, u_any) = typed(&[], "[`A(i64), Array<Any>]");
        let expected_var = crate::rep::make_variant(literal!("A"), [Value::I64(7)]);
        assert_eq!(read(&env, &u_any, fits, Unnamed::Refused), Ok(expected_var));
        // when no other member reads it, the tagged refusal surfaces
        let (env, u_only) = typed(&[], "[`A(i64), `B(bool)]");
        let err = read(&env, &u_only, arr, Unnamed::Refused).unwrap_err();
        assert!(err.contains(r#"can't cast "x" to i64"#), "{err}");
    }

    #[test]
    fn ordered_admits_numeric_unions_without_tls_and_does_not_poison_ground_verdict() {
        let mut env = Env::default();
        let root = ModPath::root();
        let param = TVar::empty_named(literal!("a"));
        let params = Arc::from_iter([(param, Some(Type::Bound(super::Bound::Ordered)))]);
        env.deftype(
            &root,
            "OrdBox",
            params,
            &crate::expr::TypeDefBody::Alias(parse_type("{ v: 'a }").unwrap()),
            true,
            None,
            Default::default(),
            Default::default(),
            Arc::new(Default::default()),
        )
        .unwrap();
        env.seed_typedef_refs();
        let ord_box = parsed(&env, "OrdBox<[i64, f64]>");
        let num_union = parsed(&env, "[i64, f64]");
        assert!(num_union.indiscernible(&env, super::Open::Benign, true).is_none());
        assert!(num_union.indiscernible(&env, super::Open::Unknown, true).is_none());
        let map_t = parsed(&env, "Map<[i64, f64], string>");
        assert!(map_t.map_key_failure(&env, super::Open::Benign).is_none());
        let v = crate::rep::structure([(literal!("v"), Value::I64(1))]);
        assert!(ord_box.is_a(&env, &v));
        assert_eq!(ord_box.try_cast_value(&env, v.clone()), Ok(v));
        let tv = TVar::empty_named(literal!("a"));
        tv.bind(num_union.clone());
        let t_tv = Type::TVar(tv);
        assert!(t_tv.indiscernible(&env, super::Open::Benign, true).is_none());
        // References and functions remain unordered.
        assert!(matches!(
            parsed(&env, "[&i64, i64]").indiscernible(&env, super::Open::Benign, true),
            Some(super::Indiscernible::Unordered(_))
        ));
        assert!(matches!(
            parsed(&env, "fn(x: i64) -> i64").indiscernible(
                &env,
                super::Open::Benign,
                true
            ),
            Some(super::Indiscernible::Unordered(_))
        ));
    }

    #[test]
    fn shallow_discriminant_preserves_narrowed_composite_without_any() {
        let (env, _) = typed(&[], "null");
        let shallow = |pred: &str, scrutinee: &str| {
            parsed(&env, pred)
                .shallow_discriminant(&env, &parsed(&env, scrutinee))
                .map(|t| t.to_string())
        };
        assert_eq!(
            shallow("`Wrap(i64)", "`Wrap([i64, string])"),
            Some("`Wrap(i64)".to_string())
        );
        assert_eq!(
            shallow("`Wrap((i64, i64))", "`Wrap([(i64, i64), string])"),
            Some("`Wrap((Any, Any))".to_string())
        );
        assert_eq!(
            shallow("Array<i64>", "[Array<[i64, string]>, null]"),
            Some("Array<i64>".to_string())
        );
        assert_eq!(
            shallow("(i64, string)", "([i64, bool], string)"),
            Some("(i64, Any)".to_string())
        );
        // Narrowing a deep shared DAG walks each distinct (pred, scrutinee) pair once.
        let mut p = parsed(&env, "i64");
        let mut m = parsed(&env, "[i64, string]");
        for _ in 0..40 {
            p = Type::Tuple(GcSlice::from_iter([p.clone(), p]));
            m = Type::Tuple(GcSlice::from_iter([m.clone(), m]));
        }
        assert!(p.shallow_discriminant(&env, &m).is_some());
    }

    #[test]
    fn shapes_collide_resolves_refs_flattens_sets_and_checks_map_error() {
        let defs = [
            ("A", "(i64, i64)"),
            ("B", "(string, string)"),
            ("U", "[A, B]"),
            ("W", "`W(U)"),
            ("P", "[(i64, i64), null]"),
            ("X", "(i64, i64)"),
            ("Y", "(i64, i64, i64)"),
        ];
        let (env, _) = typed(&defs, "null");
        // Unresolved Ref (deliberately no seed_refs) must still resolve in any_part.
        let unseeded = parse_type("W").unwrap().scope_refs(&ModPath::root());
        assert!(super::shapes_collide(&unseeded, &env, &mut super::ShapeSeen::default()));
        // Nested Set and Ref expansion.
        assert!(super::shapes_collide(
            &parsed(&env, "[P, (string, string)]"),
            &env,
            &mut super::ShapeSeen::default(),
        ));
        // Map and Error collisions.
        for ty in [
            parsed(&env, "[Map<string, i64>, Map<string, string>]"),
            Type::Set(GcSlice::from_iter([
                parsed(&env, "Map<string, i64>"),
                Type::Primitive(Typ::Map.into()),
            ])),
            parsed(&env, "[Error<`A>, Error<`B>]"),
            parsed(&env, "[Error<`A>, error]"),
        ] {
            assert!(
                super::shapes_collide(&ty, &env, &mut super::ShapeSeen::default()),
                "{ty} must collide"
            );
        }
        assert!(!super::shapes_collide(
            &parsed(&env, "[X, Y]"),
            &env,
            &mut super::ShapeSeen::default(),
        ));
    }

    #[test]
    fn rep_collision_distinguishes_unbound_tvars_in_byref_fn_and_rust_abstract() {
        let (env, _) = typed(&[], "null");
        let a = Type::TVar(TVar::empty_named(literal!("a")));
        let b = Type::TVar(TVar::empty_named(literal!("b")));
        let ref_a = Type::ByRef(Mutability::Shared, Gc::new(a.clone()));
        let ref_b = Type::ByRef(Mutability::Shared, Gc::new(b.clone()));
        assert!(ref_a.rep_collision(&env, &ref_b).is_some());
        assert!(ref_a.rep_collision(&env, &ref_a).is_none());

        let mk_fn =
            |ret: Type| Type::Fn(Gc::new(FnType { rtype: ret, ..FnType::default() }));
        let fn_a = mk_fn(a.clone());
        let fn_b = mk_fn(b.clone());
        assert!(fn_a.rep_collision(&env, &fn_b).is_some());
        assert!(fn_a.rep_collision(&env, &fn_a).is_none());

        let rust_id = AbstractId::of(&ModPath::from(["test"]), "RustHandle");
        let abs_a = Type::Abstract { id: rust_id, params: GcSlice::from_iter([a]) };
        let abs_b = Type::Abstract { id: rust_id, params: GcSlice::from_iter([b]) };
        assert!(abs_a.rep_collision(&env, &abs_b).is_some());
        assert!(abs_a.rep_collision(&env, &abs_a).is_none());

        let abs_fn_a = Type::Abstract { id: rust_id, params: GcSlice::from_iter([fn_a]) };
        let abs_fn_b = Type::Abstract { id: rust_id, params: GcSlice::from_iter([fn_b]) };
        assert!(abs_fn_a.rep_collision(&env, &abs_fn_b).is_some());
        assert!(abs_fn_a.rep_collision(&env, &abs_fn_a).is_none());
    }

    #[test]
    fn is_a_rejects_bottom_and_strictly_checks_abstracts() {
        let (mut env, _) = typed(&[], "null");
        let pos = crate::SourcePosition::default();
        let ori = triomphe::Arc::new(crate::expr::Origin::default());
        let param = TVar::empty_named(literal!("a"));
        env.deftype(
            &ModPath::root(),
            "W",
            triomphe::Arc::from_iter([(param.clone(), None)]),
            &crate::expr::TypeDefBody::Abstract(Some(Type::TVar(param))),
            true,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap();
        let wid = AbstractId::of(&ModPath::root(), "W");
        assert!(!Type::Bottom.is_a(&env, &Value::I64(1)));
        assert!(!Type::Bottom.is_a(&env, &Value::Null));

        let w_i64 =
            Type::Abstract { id: wid, params: GcSlice::from_iter([parsed(&env, "i64")]) };
        let w_str_val = crate::abstract_value::wrap(
            wid,
            literal!("W"),
            GcSlice::from_iter([parsed(&env, "string")]),
            Value::String(literal!("s")),
        );
        assert!(!w_i64.is_a(&env, &w_str_val));
        let w_i64_val = crate::abstract_value::wrap(
            wid,
            literal!("W"),
            GcSlice::from_iter([parsed(&env, "i64")]),
            Value::I64(42),
        );
        assert!(w_i64.is_a(&env, &w_i64_val));
    }

    #[test]
    fn rep_collision_expands_transparent_aliases_while_distinguishing_tvars() {
        let (env, _) = typed(&[("IntAlias", "i64")], "null");
        let ref_alias =
            Type::ByRef(Mutability::Shared, Gc::new(parsed(&env, "IntAlias")));
        let ref_i64 = Type::ByRef(Mutability::Shared, Gc::new(parsed(&env, "i64")));
        assert!(ref_alias.rep_collision(&env, &ref_i64).is_none());
        let rust_id = AbstractId::of(&ModPath::from(["test"]), "RustHandle");
        let a_alias = Type::Abstract {
            id: rust_id,
            params: GcSlice::from_iter([parsed(&env, "IntAlias")]),
        };
        let a_i64 = Type::Abstract {
            id: rust_id,
            params: GcSlice::from_iter([parsed(&env, "i64")]),
        };
        assert!(a_alias.rep_collision(&env, &a_i64).is_none());
    }

    #[test]
    fn compared_ref_shares_form_and_shallow_linear_on_deep_dags_and_composites() {
        use std::time::Instant;
        let (env, _) = typed(&[], "null");
        let mut dag = parsed(&env, "i64");
        for _ in 0..35 {
            dag = Type::Tuple(GcSlice::from_iter([dag.clone(), dag]));
        }
        let t0 = Instant::now();
        assert!(!super::shares_form(&env, &dag));
        assert!(!super::compared_ref(
            &env,
            &mut super::Expanded::default(),
            &dag,
            super::CoreTrait::Eq,
        ));
        assert!(t0.elapsed().as_millis() < 100, "DAG walk took {:?}", t0.elapsed());

        // Deep composite shallow_discriminant runs without stack overflow
        let mut p = parsed(&env, "i64");
        let mut s = parsed(&env, "[i64, string]");
        for _ in 0..250 {
            p = Type::Tuple(GcSlice::from_iter([p]));
            s = Type::Tuple(GcSlice::from_iter([s]));
        }
        assert!(p.shallow_discriminant(&env, &s).is_some());
    }

    #[test]
    fn primitive_shared_prims_report_abstract_unknown_and_strip_marked_abstract() {
        let (env, _) = typed(&[], "null");
        for p in [Typ::Array, Typ::Error, Typ::Map, Typ::Abstract] {
            let t = Type::Primitive(p.into());
            assert!(t.holds_abstract(&env), "{t} must report holds_abstract");
            assert!(
                t.holds_unknown_in(&env, &mut super::Verdicts::new()),
                "{t} must report holds_unknown_in"
            );
            assert!(t.reaches_out(&env), "{t} must report reaches_out");
            assert!(
                super::compared_ref(
                    &env,
                    &mut super::Expanded::default(),
                    &t,
                    super::CoreTrait::Eq,
                ),
                "{t} must report compared_ref"
            );
        }
        let marked = crate::rep::build(
            crate::rep::Kind::Abstract,
            [Value::String(literal!("M")), Value::I64(7)],
        );
        let got = Type::Any
            .cast_with(&env, None, marked, CastInput::Marked, true, Unnamed::Refused)
            .unwrap();
        assert_eq!(got, Value::I64(7));
    }

    #[test]
    fn ref_over_any_covers_aliases_prim_containers_tvars_and_rust_abstracts() {
        let (env, _) = typed(&[("A1", "Any"), ("A2", "A1")], "null");
        let ref_mut = parsed(&env, "&mut i64");
        assert!(ref_mut.ref_over_any(&env, &parsed(&env, "A2")));
        assert!(
            parsed(&env, "Array<&mut i64>")
                .ref_over_any(&env, &Type::Primitive(Typ::Array.into()))
        );
        assert!(
            parsed(&env, "Error<&mut i64>")
                .ref_over_any(&env, &Type::Primitive(Typ::Error.into()))
        );
        assert!(
            parsed(&env, "Map<string, &mut i64>")
                .ref_over_any(&env, &Type::Primitive(Typ::Map.into()))
        );
        let rust_id = AbstractId::of(&ModPath::from(["db"]), "Tree");
        let tree = Type::Abstract {
            id: rust_id,
            params: GcSlice::from_iter([parsed(&env, "string"), parsed(&env, "i64")]),
        };
        assert!(tree.ref_over_any(&env, &Type::Any));
        let tv = TVar::empty_named(literal!("a"));
        let _rg = tv.open_rigid();
        tv.add_cell_constraint(parsed(&env, "(Any, i64)"));
        assert!(parsed(&env, "(&mut i64, i64)").ref_over_any(&env, &Type::TVar(tv)));
    }
}
