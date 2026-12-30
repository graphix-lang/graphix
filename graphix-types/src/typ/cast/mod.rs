mod check;
mod convert;
mod shape;
#[cfg(test)]
#[path = "test.rs"]
pub(crate) mod tests;

use convert::{
    Form, OwnClass, all_own_class, carries_tag, convert, convert_text,
    fields_in_own_class, holds_exactly, holds_rounded, in_own_class, lacks_field,
    map_from_entries, members_by_class, merge_primitives, names_tag, overflowed,
    own_class, parsed_scalar, refusal, strip_abstract_markers, takes_array, takes_scalar,
    text_scalars, unwrapped,
};
use shape::{FieldsChanged, fields_changed, rep_head};

pub use check::HoldsMemo;
pub use shape::{Indiscernible, Open, ShallowScrutinee};

use crate::{
    AbstractTypeRegistry, CAST_ERR_TAG, TypSlice,
    abstract_value::{self, CastHook},
    env::Env,
    errf, list, rep,
    stack::ensure_sufficient,
    typ::{
        AbstractId, DefSlice, MapType, NodeKey, PinnedNodeSet, RefKey, Type, TypeDefId,
        TypeRef,
        tval::{MemberHist, NakedPrefix, has_form, member_of_in},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use arcstr::ArcStr;
use enumflags2::{BitFlags, bitflags};
use netidx_value::{Typ, ValArray, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{borrow::Cow, cell::Cell, collections::hash_map::Entry, fmt, mem};
use triomphe::Arc;

#[derive(Debug, Clone, Copy)]
#[bitflags]
#[repr(u8)]
pub enum IsAFlags {
    /// The type-blind leaves (`Any`, `⊥`, an unbound tvar) match
    /// nothing instead of everything: "does this type describe v"
    /// rather than "could v inhabit it".
    Strict,
    /// `v` is marked data, in which an abstract value is data tagged with
    /// its type's name: an abstract type holds what carries its tag, and
    /// under `Strict` an open type (`Any`, `array`) holds what has none in it.
    Stored,
    /// A struct also holds the record an older or a newer declaration of it
    /// wrote: one that shares a field with it, may have others, and lacks only
    /// fields that admit null.
    Changed,
}

thread_local! {
    static CAST_ABSTRACT_DEPTH: Cell<usize> = const { Cell::new(0) };
    // CR claude for claude: [bug/high] `pack` and `db` take a type, store it, and read
    // it back as another member. A `Contact` with a `from_value` and `place: [Zip,
    // i64]`, where `Zip` is a string with one of its own, gives zip code "02139" back
    // as `2139`; `[On, bool]` gives `On("true")` back as `true`. 3d48d1413 gets both
    // right and a09a539e8 refuses the types. The union tries the number the text parses
    // as before a member with its own `from_value`. The switch this fix added for the
    // inside of a `from_value` does not help, and has two faults of its own: one cast
    // of one value gives two answers, by whether a `from_value` is running, even in a
    // `Display` it calls; and it is a thread-local that other threads do not see, so
    // under `GRAPHIX_PAR=force` 1000 of 1000 rows read as the other member. My
    // (rev1231-09) asked for the switch; it was bad advice. Nothing needs it: with it
    // off, all cast and pack tests pass and the same 8 of 3,492 random round trips are
    // wrong, each a text beside a number. Tried, in rev1232-trial-fixes.diff beside the
    // probes: delete the switch, so the order in `data.md` holds everywhere, and refuse
    // in `pack` a member that reads text by its own code beside a number or a bool, as
    // (D107) has it. Then nothing `pack` accepts reads back wrong in 520 random unions,
    // and nothing a09a539e8 accepts is refused. Pin the refusal of `[Zip, i64]` and of
    // two such types, `[Cnt, Nm]`. probe:
    // design/review-2026-12-26/repro/rev1232-02-zip-code-becomes-number.gx,
    // rev1232-02-two-answers-for-one-cast.gx, rev1232-02-parallel-reads-differently.gx
    // (rev1232-02)
    static IN_FROM_VALUE: Cell<bool> = const { Cell::new(false) };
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

/// The static source type of `v` at a cast position, with names, cells,
/// applications and unions looked through; `None` when unknown. Of a union,
/// the member `v` belongs to ([`member_of_in`]).
fn src_head(cx: &mut CastCx, src: Option<&Type>, env: &Env, v: &Value) -> Option<Type> {
    let mut heads: SmallVec<[Type; 4]> = SmallVec::new();
    src_heads(cx, env, src?.clone(), v, &mut SmallVec::new(), &mut heads)?;
    let i = member_of_in(env, &heads, v, &mut cx.src_hist)?;
    Some(heads.swap_remove(i))
}

/// Push each type `t` names that has `v`'s outer form, a union giving those
/// of every member; a name met again adds none. `None` where a part of `t`
/// says nothing about `v`.
fn src_heads(
    cx: &mut CastCx,
    env: &Env,
    mut t: Type,
    v: &Value,
    seen: &mut SmallVec<[RefKey; 4]>,
    heads: &mut SmallVec<[Type; 4]>,
) -> Option<()> {
    loop {
        t = match &t {
            Type::Settled(s) => s.typ.clone(),
            Type::TVar(_) => t.deref_cloned()?,
            Type::App(c, a) => Type::app_filled(c, a)?,
            Type::Ref(tr) => {
                if let Some(k) = ref_key(tr) {
                    if seen.contains(&k) {
                        return Some(());
                    }
                    seen.push(k);
                }
                cx.expand(env, &t, tr)?
            }
            Type::Set(ms) => {
                return ms.iter().try_for_each(|m| {
                    ensure_sufficient(|| src_heads(cx, env, m.clone(), v, seen, heads))
                });
            }
            Type::Bottom => return Some(()),
            Type::Any
            | Type::Hole
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_) => return None,
            _ => {
                if has_form(&t, v) {
                    heads.push(t)
                }
                return Some(());
            }
        };
    }
}

/// The source type the source head gives part `i` of a value: a tuple's or
/// a variant's own, else an element's.
fn part_src(head: &Option<Type>, i: usize) -> Option<&Type> {
    match head {
        Some(Type::Tuple(ss) | Type::Variant(_, ss, _)) => ss.get(i),
        Some(Type::Array(e) | Type::List(e)) => Some(e),
        _ => None,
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

/// Identity of a value for memoizing cast walks across shared subvalues.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum ValKey {
    Slot(usize),
    Array(usize, usize),
    Abstract(usize),
}

pub(super) fn val_key(v: &Value) -> ValKey {
    match v {
        Value::Array(a) => match a.is_empty() {
            true => ValKey::Array(0, 0),
            false => ValKey::Array(a.as_ptr().addr(), a.len()),
        },
        Value::Abstract(_) => match abstract_value::get(v) {
            Some(g) => ValKey::Abstract((g as *const abstract_value::GxAbstract).addr()),
            None => ValKey::Slot((v as *const Value).addr()),
        },
        _ => ValKey::Slot((v as *const Value).addr()),
    }
}

/// Identity of the static source type `src` for keying [`CastCx::read`].
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum SrcKey {
    None,
    Node(NodeKey),
    Prim(u64),
    Abstract(AbstractId),
    AbstractApp(AbstractId, u32),
    Def(TypeDefId),
    Ref(TypeDefId, u32),
}

fn src_key(cx: &mut CastCx, env: &Env, src: Option<&Type>) -> (SrcKey, Option<Type>) {
    let Some(s) = src else { return (SrcKey::None, None) };
    ensure_sufficient(|| match s {
        Type::Any
        | Type::Bottom
        | Type::Hole
        | Type::Bound(_)
        | Type::Param(_)
        | Type::Local(_) => (SrcKey::None, None),
        Type::Settled(st) => src_key(cx, env, Some(&st.typ)),
        Type::TVar(tv) => match tv.binding() {
            Some(b) => src_key(cx, env, Some(&b)),
            None => (SrcKey::None, None),
        },
        Type::Primitive(p) => (SrcKey::Prim(p.bits() as u64), None),
        Type::Abstract { id, params } if params.is_empty() => {
            (SrcKey::Abstract(*id), None)
        }
        Type::Abstract { id, params } => {
            (SrcKey::AbstractApp(*id, cx.src_params_id(env, params)), None)
        }
        Type::Ref(tr) => match tr.def_key().or_else(|| tr.def_key_peek(env)) {
            Some(def) if tr.params.is_empty() => (SrcKey::Def(def), None),
            Some(def) => (SrcKey::Ref(def, cx.src_params_id(env, &tr.params)), None),
            None => match s.node_key() {
                Some(nk) => (SrcKey::Node(nk), Some(s.clone())),
                None => (SrcKey::None, None),
            },
        },
        Type::Variant(_, params, _) if params.is_empty() => (SrcKey::None, None),
        Type::App(c, a) => match Type::app_filled(c, a) {
            Some(f) => src_key(cx, env, Some(&f)),
            None => (SrcKey::None, None),
        },
        s => match s.node_key() {
            Some(nk) => (SrcKey::Node(nk), Some(s.clone())),
            None => (SrcKey::None, None),
        },
    })
}

/// A cast in progress: the refs expanded on the way to each value.
pub(super) struct CastCx {
    hist: LPooled<AHashSet<(RefKey, ValKey)>>,
    /// Each reference's expansion, by definition and params allocation,
    /// with the params held so the allocation stays theirs.
    expanded: LPooled<AHashMap<(TypeDefId, usize), (TypSlice<Type>, Type)>>,
    /// Generic reference expansions shared across fresh parameter slices with
    /// identical content, keyed by interned parameter slice id.
    expanded_by_params: LPooled<AHashMap<(TypeDefId, u32), Type>>,
    /// Interned parameter slice ids keyed by slice allocation, holding each
    /// slice alive so its address remains unique for this cast.
    src_params_by_ptr: LPooled<AHashMap<(usize, usize), (TypSlice<Type>, u32)>>,
    src_params_ids: LPooled<AHashMap<DefSlice, u32>>,
    /// Cached `ParamsKey` (and strong `ResolvedRef` owners) per abstract
    /// params allocation, holding the slice so its address stays theirs.
    params_keys:
        LPooled<AHashMap<(usize, usize), (TypSlice<Type>, abstract_value::ParamsKey)>>,
    /// Each union's reading of a value inside another union's, by the
    /// union's members, the value's identity, `holds`, array flags, and source
    /// type identity, with both union and source type held so their addresses
    /// stay theirs: a union tries several members over one value, so without
    /// it a failing read is exponential in the data's depth.
    read: LPooled<
        AHashMap<
            (usize, ValKey, Holds, u8, SrcKey),
            (Type, Option<Type>, Cast, NumReads),
        >,
    >,
    own_class: LPooled<AHashMap<(NodeKey, ValKey, Form), (Type, OwnClass)>>,
    own_class_active: LPooled<AHashSet<(RefKey, ValKey)>>,
    /// The abstract types whose representation `own_class` is judging,
    /// with their parameters and the value.
    abstracts_active: LPooled<AHashSet<(AbstractId, TypSlice<Type>, ValKey)>>,
    /// Memoized `fields_changed` results for marked-data schema evolution,
    /// pinning each visited type node so its `NodeKey` stays unique.
    fields_changed: LPooled<AHashMap<(NodeKey, ValKey), (Type, Option<FieldsChanged>)>>,
    fields_changed_active: LPooled<AHashSet<(NodeKey, ValKey)>>,
    fields_changed_cuts: usize,
    /// Which members marked data was written as, each name decided once a
    /// value.
    stored: IsAHist,
    /// Whether the walk is inside a union's reading.
    in_union: bool,
    /// The values the walk built, kept to the end of the cast: the walk
    /// remembers its answers by a value's address.
    kept: LPooled<Vec<Arc<Value>>>,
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
    /// The tests that place a value in a member of its source union, each
    /// decided once a cast.
    src_hist: MemberHist,
    /// The last text the walk parsed and the scalar it parses as, the
    /// text held so its address names it.
    text: Option<(ArcStr, Option<Value>)>,
    input: CastInput,
    in_from_value: bool,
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
    const ALL: [Holds; 4] =
        [Holds::Exactly, Holds::Rounded, Holds::Partly, Holds::Overflowed];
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
/// one: how many it read across the line between integers and reals, how
/// many as a different numeric type within the same kind, and how many as
/// no number.
#[derive(Debug, Clone, Copy, Default)]
struct NumReads {
    crossed: usize,
    converted: usize,
    as_other: usize,
}

impl NumReads {
    /// Count a value of primitive type `from` read as `c`.
    fn read(&mut self, c: &Value, from: Typ) {
        let to_typ = Typ::get(c);
        match (NumKind::of(from), NumKind::of(to_typ)) {
            (None, _) => (),
            (Some(k), Some(to)) if k == to => {
                if from != to_typ {
                    self.converted += 1;
                }
            }
            (Some(_), Some(_)) => self.crossed += 1,
            (Some(_), None) => self.as_other += 1,
        }
    }

    fn add(&mut self, d: NumReads) {
        self.crossed += d.crossed;
        self.converted += d.converted;
        self.as_other += d.as_other;
    }

    fn since(self, base: NumReads) -> NumReads {
        NumReads {
            crossed: self.crossed - base.crossed,
            converted: self.converted - base.converted,
            as_other: self.as_other - base.as_other,
        }
    }

    /// Whether every number kept its kind.
    fn kept(self) -> bool {
        self.crossed == 0 && self.as_other == 0
    }

    /// Whether every number kept its exact numeric type.
    fn exact(self) -> bool {
        self.kept() && self.converted == 0
    }
}

/// A union's reading of a value among those its members offer, in its
/// order: the first, except that in a round that drops no part one reading
/// a number across the line between integers and reals gives way to a
/// later one keeping every number its kind, and inside an abstract
/// `from_value` one converting a number's width within its kind gives way
/// to one keeping every number's exact type.
struct Choice {
    whole: bool,
    exact_width: bool,
    got: Option<(Value, NumReads)>,
}

impl Choice {
    fn new(cx: &CastCx) -> Self {
        Choice {
            whole: cx.holds < Holds::Partly,
            exact_width: cx.in_from_value,
            got: None,
        }
    }

    fn offer(&mut self, c: Value, d: NumReads) {
        let replaces = match &self.got {
            None => true,
            Some((_, g)) if !self.whole => false,
            Some((_, g)) if g.crossed > 0 => d.kept(),
            Some((_, g)) if self.exact_width => {
                g.as_other == 0 && g.converted > 0 && d.exact()
            }
            Some(_) => false,
        };
        if replaces {
            self.got = Some((c, d))
        }
    }

    /// Whether no later reading would replace the one held.
    fn settled(&self) -> bool {
        self.got.as_ref().is_some_and(|(_, g)| {
            !self.whole
                || (g.crossed == 0
                    && (!self.exact_width || g.as_other > 0 || g.converted == 0))
        })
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
            expanded_by_params: LPooled::take(),
            src_params_by_ptr: LPooled::take(),
            src_params_ids: LPooled::take(),
            params_keys: LPooled::take(),
            read: LPooled::take(),
            own_class: LPooled::take(),
            own_class_active: LPooled::take(),
            abstracts_active: LPooled::take(),
            fields_changed: LPooled::take(),
            fields_changed_active: LPooled::take(),
            fields_changed_cuts: 0,
            stored: IsAHist::default(),
            in_union: false,
            kept: LPooled::take(),
            cuts: 0,
            transparent: false,
            holds: Holds::Overflowed,
            overflow_refused: false,
            nums: NumReads::default(),
            src_hist: MemberHist::default(),
            text: None,
            input,
            in_from_value: IN_FROM_VALUE.with(|c| c.get()),
            check_keys,
            unnamed,
        }
    }

    fn src_params_id(&mut self, env: &Env, params: &TypSlice<Type>) -> u32 {
        let ptr_key = (params.as_ptr().addr(), params.len());
        if let Some(&(_, id)) = self.src_params_by_ptr.get(&ptr_key) {
            return id;
        }
        #[cfg(test)]
        SRC_DEF_SLICE_RESOLVES.with(|n| n.set(n.get() + 1));
        let ds = DefSlice::resolve(params, env);
        let next = self.src_params_ids.len() as u32;
        let id = *self.src_params_ids.entry(ds).or_insert(next);
        self.src_params_by_ptr.insert(ptr_key, (params.clone(), id));
        id
    }

    fn params_key(
        &mut self,
        env: &Env,
        params: &TypSlice<Type>,
    ) -> abstract_value::ParamsKey {
        if params.is_empty() {
            return abstract_value::params_key_for(&[]);
        }
        let key = (params.as_ptr().addr(), params.len());
        if let Some((_, pk)) = self.params_keys.get(&key) {
            return pk.clone();
        }
        for p in params.iter() {
            p.seed_refs(env);
        }
        let pk = abstract_value::params_key_for(params);
        self.params_keys.insert(key, (params.clone(), pk.clone()));
        pk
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
    pub(super) fn expand(&mut self, env: &Env, t: &Type, tr: &TypeRef) -> Option<Type> {
        let def = tr.def_key().or_else(|| tr.resolve_in(env).map(|r| r.def_key()))?;
        let ek = (def, tr.params.as_ptr().addr());
        if let Some((_, t)) = self.expanded.get(&ek) {
            return Some(t.clone());
        }
        // one expansion for both, so what `stored` decided of its parts holds
        if let Some((_, Some(x))) = self.stored.expanded.get(&ek) {
            let x = x.clone();
            self.expanded.insert(ek, (tr.params.clone(), x.clone()));
            return Some(x);
        }
        let by_params =
            (!tr.params.is_empty()).then(|| (def, self.src_params_id(env, &tr.params)));
        if let Some(pk) = by_params
            && let Some(x) = self.expanded_by_params.get(&pk)
        {
            let x = x.clone();
            self.expanded.insert(ek, (tr.params.clone(), x.clone()));
            return Some(x);
        }
        let x = t.lookup_ref(env).ok()?;
        if let Some(pk) = by_params {
            self.expanded_by_params.insert(pk, x.clone());
        }
        self.expanded.insert(ek, (tr.params.clone(), x.clone()));
        Some(x)
    }

    /// Whether the marked data `v` may be what a value of `t` was written
    /// as; under `Strict`, where `t` reads it back whole.
    fn written_as(
        &mut self,
        env: &Env,
        t: &Type,
        v: &Value,
        flags: BitFlags<IsAFlags>,
    ) -> bool {
        t.is_a_int(env, &mut self.stored, flags | IsAFlags::Stored, v)
    }

    /// Keep `v`, a value the walk built, at an address no other value takes
    /// before the cast ends.
    fn keep(&mut self, v: Value) -> Arc<Value> {
        let v = Arc::new(v);
        self.kept.push(v.clone());
        v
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
pub(super) struct IsAHist {
    met: AHashMap<((super::TypeDefId, usize), usize, BitFlags<IsAFlags>), Met>,
    expanded: AHashMap<(super::TypeDefId, usize), (TypSlice<Type>, Option<Type>)>,
    cuts: usize,
    /// Whether a composite of marked data holds an abstract value, each
    /// decided once a walk.
    abstracts: AHashMap<usize, bool>,
}

impl IsAHist {
    /// Whether a type that says nothing of what it holds may hold `v`.
    fn open_holds(&mut self, flags: BitFlags<IsAFlags>, v: &Value) -> bool {
        !flags.contains(IsAFlags::Strict)
            || (flags.contains(IsAFlags::Stored) && !self.holds_abstract(v))
    }

    fn holds_abstract(&mut self, v: &Value) -> bool {
        if !matches!(v, Value::Array(_) | Value::Map(_) | Value::Error(_)) {
            return false;
        }
        let at = (v as *const Value).addr();
        if let Some(r) = self.abstracts.get(&at) {
            return *r;
        }
        #[cfg(test)]
        IS_A_STEPS.with(|n| n.set(n.get() + 1));
        let r = rep::abstract_data(v).is_some()
            || rep::map_parts(v, &mut |c| match self.holds_abstract(c) {
                true => Err(()),
                false => Ok(None),
            })
            .is_err();
        self.abstracts.insert(at, r);
        r
    }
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

impl Type {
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
        match g.to_value() {
            None => Err(self.cast_fail("it has no Cast implementation", v)),
            Some(CastHook::Representation) => {
                let src =
                    env.abstract_reps.get(&g.id).map(|r| r.instantiate_with(&g.params));
                let r = self.cast_int(env, cx, src.as_ref(), &g.payload);
                r.map(|c| Some(c.unwrap_or_else(|| g.payload.clone())))
            }
            Some(CastHook::Ran(None)) => {
                Err(self.cast_fail("its Cast implementation produced nothing", v))
            }
            Some(CastHook::Ran(Some(d))) => {
                let data = cx.keep(d);
                let r = self.cast_int(env, cx, None, &data);
                r.map(|c| Some(c.unwrap_or_else(|| (*data).clone())))
            }
        }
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
                let Some(key) = ref_key(tr).map(|k| (k, val_key(v))) else {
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
            Type::Settled(s) => return s.typ.cast_int(env, cx, src, v),
            Type::Param(_) | Type::Rigid(_) | Type::Scheme(_) | Type::Local(_) => {
                cx.transparent = false;
                return Err(self.cast_fail("a type parameter", v));
            }
            Type::Hole => {
                cx.transparent = false;
                return Err(self.cast_fail("a type constructor", v));
            }
            Type::Bound(_) => {
                cx.transparent = false;
                return Err(self.cast_fail("a constraint", v));
            }
            Type::Bottom => {
                cx.transparent = false;
                return Err(self.cast_fail("can't cast a value to bottom", v));
            }
            Type::Any => {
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
                return self.cast_abstract(env, cx, src, v, wrapped);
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
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Settled(_)
            | Type::Local(_)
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
                let from_typ = Typ::get(like);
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
                            cx.nums.read(&c, from_typ)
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
                let head = src_head(cx, src, env, v);
                let src = part_src(&head, 0);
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
                        let pair_src = match &head {
                            Some(Type::Map(s)) => {
                                Some(Type::Tuple(TypSlice::from_iter([
                                    s.key.clone(),
                                    s.value.clone(),
                                ])))
                            }
                            _ => None,
                        };
                        let mut out: LPooled<Vec<Value>> = LPooled::take();
                        for (k, val) in m.into_iter() {
                            let pair = cx.keep(rep::tuple([k.clone(), val.clone()]));
                            let c = et
                                .cast_int(env, cx, pair_src.as_ref(), &pair)
                                .map_err(|e| e.under(Step::Key(k.clone())))?;
                            out.push(c.unwrap_or_else(|| (*pair).clone()));
                        }
                        Ok(Some(Value::Array(ValArray::from_iter_exact(out.drain(..)))))
                    }
                    v => Err(self.cast_fail("not an array", v)),
                }
            }
            Type::List(et) => {
                let head = src_head(cx, src, env, v);
                let src = part_src(&head, 0);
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
                let head = src_head(cx, src, env, v);
                let check_keys = cx.check_keys && key.orders_refs(env);
                let entry = |cx: &mut CastCx,
                             ks: Option<&Type>,
                             vs: Option<&Type>,
                             k: &Value,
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
                        let (ks, vs) = match &head {
                            Some(Type::Map(s)) => (Some(&s.key), Some(&s.value)),
                            _ => (None, None),
                        };
                        let mut out: LPooled<Vec<(Value, Value)>> = LPooled::take();
                        let mut changed = false;
                        for (k, v) in m.into_iter() {
                            match entry(cx, ks, vs, k, v)? {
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
                                Some([k, v]) => {
                                    let pair = src_head(cx, part_src(&head, 0), env, p);
                                    let (ks, vs) =
                                        (part_src(&pair, 0), part_src(&pair, 1));
                                    let kv = entry(cx, ks, vs, k, v)?;
                                    out.push(kv.unwrap_or_else(|| (k.clone(), v.clone())))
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
                let head = src_head(cx, src, env, v);
                match rep::read_tuple(v) {
                    Some(parts) if parts.elems().len() == ts.len() => {
                        let elts = parts.elems();
                        let cast = cast_elts(
                            elts,
                            |v| v,
                            |i, _| Step::Part(i),
                            |i, el| ts[i].cast_int(env, cx, part_src(&head, i), el),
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
                let head = src_head(cx, src, env, v);
                let cast = cast_elts(
                    &fields[..],
                    |(_, fv)| *fv,
                    |_, (n, _)| Step::Field((*n).clone()),
                    |i, fv| {
                        if let Some((_, read)) = omitted.iter_mut().find(|(j, _)| *j == i)
                        {
                            return Ok(read.take());
                        }
                        let n = fields[i].0;
                        let pair = match &head {
                            Some(Type::Array(e)) => elts
                                .iter()
                                .find(|p| rep::field(p).is_some_and(|(f, _)| f == n))
                                .and_then(|p| src_head(cx, Some(e), env, p)),
                            _ => None,
                        };
                        let src = match &head {
                            Some(Type::Struct(ss)) => ss
                                .binary_search_by(|(f, _, _)| f.cmp(n))
                                .ok()
                                .map(|j| &ss[j].1),
                            _ => part_src(&pair, 1),
                        };
                        ts[i].1.cast_int(env, cx, src, fv)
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
                let head = src_head(cx, src, env, v);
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
                            |i, el| ts[i].cast_int(env, cx, part_src(&head, i), el),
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
            // inhabits, one its unmarked data is written as ([`Form`]),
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
                // CR claude for claude: [risk/low] A source typed `array` (or a
                // primitive union holding it, `Primitive`, `[string, array]`) does not
                // count as one that says the value is an array, so `let a: array = [1,
                // 2]; cast<[(i64, i64), Array<i64>]>(a)$` is the tuple `(1, 2)`, where
                // an `Array<i64>` source gives `[1, 2]`. The same on every build before
                // the 2026-12-27 round. Counting it (no conversion, as an array of
                // unknown elements) also changes what a `Primitive`-typed netidx value
                // casts to: a writer's `["A", "x"]` would read as `Array<string>`
                // before the variant `` `A(string) ``. probe:
                // design/review-2026-12-26/repro/fix27-g-array-source-read-as-data.gx
                // (fix27-g-01)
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
                let src_bits = (array as u8) | ((array_converts as u8) << 1);
                let (sk, src_pin) = if cx.in_union {
                    src_key(cx, env, src)
                } else {
                    (SrcKey::None, None)
                };
                let key = cx
                    .in_union
                    .then(|| (ts.as_ptr().addr(), val_key(v), cx.holds, src_bits, sk));
                if let Some(k) = &key
                    && let Some((_, _, r, d)) = cx.read.get(k)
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
                    cx.read.insert(
                        k,
                        (self.clone(), src_pin, r.clone(), cx.nums.since(base)),
                    );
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
        src: Option<&Type>,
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
            let wrap = |cx: &mut CastCx, payload: Option<Value>, data: &Value| {
                let params_key = cx.params_key(env, params);
                Ok(Some(abstract_value::wrap_with_key(
                    *id,
                    rep.name.clone(),
                    params.clone(),
                    params_key,
                    payload.unwrap_or_else(|| data.clone()),
                )))
            };
            let inner = || rep.instantiate_with(params);
            if wrapped && *id == AbstractId::transparent() {
                let prev = mem::replace(&mut cx.transparent, true);
                let payload = inner().cast_int(env, cx, src, v);
                cx.transparent = prev;
                return wrap(cx, payload?, v);
            }
            // `src` types `v`, not the data inside a wrapper
            let (v, src) = match wrapped {
                false => match rep::abstract_data(v) {
                    Some((name, inside)) if *name == rep.name => (inside, None),
                    Some((name, _)) => {
                        return Err(self
                            .cast_fail(format!("expected {}, got {name}", rep.name), v));
                    }
                    None => (v, src),
                },
                true => match unwrapped(&rep.name, v) {
                    Some(inside) => (inside, None),
                    None => {
                        return Err(self.cast_fail(
                            format!("expected an object whose one key is {}", rep.name),
                            v,
                        ));
                    }
                },
            };
            let stripped;
            let mut v = v;
            if cx.input == CastInput::Marked
                && !env.read_as_representation_type(*id, params)
                && let Some(s) = strip_abstract_markers(v)
            {
                stripped = cx.keep(s);
                v = &stripped;
            }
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
            let hook = {
                let _in_from = crate::Restore::replace(&IN_FROM_VALUE, true);
                abstract_value::from_value(self, v)
            };
            match hook {
                None => Err(self.cast_fail("it has no Cast implementation", v)),
                Some(CastHook::Ran(None)) => {
                    Err(self.cast_fail("its Cast implementation produced nothing", v))
                }
                Some(CastHook::Ran(Some(Value::Error(e)))) => {
                    Err(CastFail { told: true, ..self.cast_fail(refusal(&e), v) })
                }
                Some(CastHook::Ran(Some(r))) => Ok(Some(r)),
                Some(CastHook::Representation) => {
                    let read = inner().cast_int(env, cx, src, v)?;
                    wrap(cx, read, v)
                }
            }
        })
    }

    /// The union `ts`'s reading of `v`, as `cast_int` takes one, over its
    /// members past every union in them ([`members_by_class`]): marked
    /// data by a member it was written as ([`CastCx::written_as`]), else by
    /// the one that drops the fewest fields where an older or a newer
    /// declaration of some member wrote it (`IsAFlags::Changed`), and as other
    /// data only where it was written as none; when `v` is statically
    /// an array (`array`), an array member it inhabits; else a member whose
    /// tag it carries and whose payload it is written as; else the members
    /// it is written as ([`Form`]; for unmarked data a tuple of its length
    /// and then a struct first), then the other tagged members, then for
    /// text the members of the class of the scalar it parses as, then the
    /// rest, each group as [`Self::tier`] reads it.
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
        let mut strict_dropped: Option<&Type> = None;
        if marked {
            let strict = BitFlags::from(IsAFlags::Strict);
            for flags in [strict, BitFlags::empty()] {
                let mut written = false;
                let mut refused = None;
                for t in ts() {
                    if !cx.written_as(env, t, v, flags) {
                        continue;
                    }
                    written = true;
                    let one = SmallVec::from_iter([t]);
                    match self.tier(env, cx, src, v, &[&one], true, &Holds::ALL) {
                        Ok(r) => return Ok(r),
                        Err(e) => deepest(&mut refused, e),
                    }
                }
                if written {
                    return Err(refused
                        .unwrap_or_else(|| self.cast_fail("no member admits it", v)));
                }
            }
            let changed = BitFlags::from(IsAFlags::Changed);
            let (as_changed, others): (SmallVec<[&Type; 4]>, SmallVec<[&Type; 4]>) =
                ts().partition(|t| cx.written_as(env, t, v, changed));
            if !as_changed.is_empty() {
                let mut as_changed: SmallVec<[_; 4]> = as_changed
                    .into_iter()
                    .filter_map(|t| {
                        let fc = fields_changed(env, cx, t, v)?;
                        let loose = !cx.written_as(env, t, v, strict | changed);
                        Some(((fc.dropped, loose, fc.filled), t))
                    })
                    .collect();
                as_changed.sort_by(|a, b| a.0.cmp(&b.0));
                if cx.unnamed == Unnamed::Refused {
                    let best = as_changed
                        .iter()
                        .find(|((d, _, _), _)| !d.is_zero())
                        .map(|(_, t)| *t);
                    as_changed.retain(|((d, _, _), _)| d.is_zero());
                    if as_changed.is_empty() {
                        strict_dropped = best;
                    }
                }
                if !as_changed.is_empty() {
                    let fewest = &as_changed[0].0.0;
                    let mut others: SmallVec<[_; 4]> = others
                        .into_iter()
                        .filter_map(|t| Some((fields_changed(env, cx, t, v)?.dropped, t)))
                        .filter(|(dropped, _)| dropped < fewest)
                        .collect();
                    others.sort_by(|a, b| a.0.cmp(&b.0));
                    let outer = cx.holds;
                    cx.holds = outer.min(Holds::Partly);
                    for even in others.chunk_by(|a, b| a.0 == b.0) {
                        let even: SmallVec<[Type; 4]> =
                            even.iter().map(|(_, t)| (*t).clone()).collect();
                        let r = self.cast_member(env, cx, src, v, &even, array, converts);
                        if r.is_ok() {
                            cx.holds = outer;
                            return r;
                        }
                    }
                    cx.holds = outer;
                    let mut refused = None;
                    for (_, t) in &as_changed {
                        let one = SmallVec::from_iter([*t]);
                        match self.tier(env, cx, src, v, &[&one], true, &Holds::KEEPING) {
                            Ok(r) => return Ok(r),
                            Err(e) => deepest(&mut refused, e),
                        }
                    }
                    if cx.overflow_refused && outer == Holds::Overflowed {
                        for even in others.chunk_by(|a, b| a.0 == b.0) {
                            let even: SmallVec<[Type; 4]> =
                                even.iter().map(|(_, t)| (*t).clone()).collect();
                            let r =
                                self.cast_member(env, cx, src, v, &even, array, converts);
                            if r.is_ok() {
                                return r;
                            }
                        }
                        for (_, t) in as_changed {
                            let one = SmallVec::from_iter([t]);
                            match self.tier(
                                env,
                                cx,
                                src,
                                v,
                                &[&one],
                                true,
                                &[Holds::Overflowed],
                            ) {
                                Ok(r) => return Ok(r),
                                Err(e) => deepest(&mut refused, e),
                            }
                        }
                    }
                    return Err(refused
                        .unwrap_or_else(|| self.cast_fail("no member admits it", v)));
                }
            }
        }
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
                true => arrays
                    .iter()
                    .copied()
                    .partition(|t| in_own_class(env, cx, t, v, Form::Held).is_yes()),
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
        // The parts of `v` are a writer's data unless it is marked data or
        // its source says it is an array.
        let data = !marked && !converts;
        let in_from_value = cx.in_from_value;
        let forms: &[Form] = match data {
            true => &[Form::Data, Form::Loose],
            false => &[Form::Held],
        };
        // a writer wrote the tuple or the struct the data reads back as
        enum Fit {
            Class(usize),
            Custom,
        }
        let fit = |cx: &mut CastCx, t: &Type, form: Form| match (
            v,
            rep_head(env, t).as_deref(),
        ) {
            (Value::Array(a), Some(Type::Tuple(es)))
                if rep::kind(v).is_none() && es.len() == a.len() =>
            {
                match all_own_class(es.iter().zip(a.iter()), |(e, x)| {
                    in_own_class(env, cx, e, x, form)
                }) {
                    OwnClass::Yes => Some(Fit::Class(CLASS_TUPLE)),
                    OwnClass::Custom => Some(Fit::Custom),
                    OwnClass::No => None,
                }
            }
            (Value::Array(a), Some(Type::Struct(fs)))
                if rep::kind(v).is_none() && !a.is_empty() =>
            {
                match fields_in_own_class(env, cx, fs, a, form) {
                    OwnClass::Yes => Some(Fit::Class(if lacks_field(fs, a) {
                        CLASS_FILLED
                    } else {
                        CLASS_STRUCT
                    })),
                    OwnClass::Custom => Some(Fit::Custom),
                    OwnClass::No => None,
                }
            }
            _ => {
                if in_from_value {
                    match in_own_class(env, cx, t, v, form.held_child()) {
                        OwnClass::Yes => return Some(Fit::Class(CLASS_HELD)),
                        OwnClass::Custom => return Some(Fit::Custom),
                        OwnClass::No => (),
                    }
                    if form.held_child() == form {
                        return None;
                    }
                }
                match in_own_class(env, cx, t, v, form) {
                    OwnClass::Yes => Some(Fit::Class(CLASS_DATA)),
                    OwnClass::Custom => Some(Fit::Custom),
                    OwnClass::No => None,
                }
            }
        };

        // The groups: tagged members by form; then by form tuples, structs,
        // structs with a field to fill, native/marked class members (inside
        // `from_value`), and class members; tagged custom `Cast` members;
        // tagged members no form fits; the parsed scalar's class; untagged
        // custom `Cast` members.
        const CLASS: usize = 2;
        // CR claude for claude: [bug/medium] A variant whose payload type has its own
        // `from_value` is read behind the arrays its data also fits: ``
        // `Named(Name("ann")) `` over ``[`Named(Name), Array<string>]`` comes back from
        // netidx as `["Named", "ann"]`. 3d48d1413 gives the variant; a09a539e8 the
        // array. By step 1 of `data.md` the tag decides. Tried, in
        // rev1232-trial-fixes.diff beside the probes: try this group right after the
        // tagged members that hold the data. The groups for types that read by their
        // own code are also missing from `data.md` and
        // `design/distinct_composite_forms.md`; say there where they come. probe:
        // design/review-2026-12-26/repro/rev1232-08-variant-behind-arrays.gx
        // (rev1232-08)
        const TAGGED_CUSTOM: usize = CLASS + 2 * CLASS_KINDS;
        const UNFIT: usize = TAGGED_CUSTOM + 1;
        const PARSED: usize = UNFIT + 1;
        const CUSTOM: usize = PARSED + 1;
        let mut groups: [SmallVec<[&Type; 4]>; CUSTOM + 1] = Default::default();
        let mut rest: SmallVec<[&Type; 4]> = SmallVec::new();
        // where one member alone can read an array the order decides
        // nothing, and no walk of the data is owed
        let sole = data
            && matches!(v, Value::Array(_))
            && ts().filter(|t| takes_array(env, t)).nth(1).is_none();
        for t in ts() {
            let tagged = carries_tag(env, t, v);
            if !tagged
                && !marked
                && converts
                && rest_arrays.iter().any(|u| std::ptr::eq(*u, t))
            {
                continue;
            }
            // marked data and a typed array try every tagged member first
            let fits = match (tagged && !data) || sole {
                true => Some((0, Fit::Class(CLASS_HELD))),
                false => forms
                    .iter()
                    .enumerate()
                    .find_map(|(i, f)| fit(cx, t, *f).map(|k| (i, k))),
            };
            let group = match fits {
                Some((i, Fit::Class(_))) if tagged => i,
                Some((i, Fit::Class(k))) => CLASS + i * CLASS_KINDS + k,
                Some((_, Fit::Custom)) if tagged => TAGGED_CUSTOM,
                None if tagged => UNFIT,
                _ if parsed.as_ref().is_some_and(|p| {
                    in_own_class(env, cx, t, p, Form::Held).is_yes()
                }) =>
                {
                    PARSED
                }
                Some((_, Fit::Custom)) => CUSTOM,
                // CR claude for claude: [risk/low] The members no form fits are
                // told apart by canonical order alone, however much of the data
                // each would have to convert. Data `[["on", "true"], ["s", "007"],
                // ["t", "008"]]` over `[{on: bool, s: i64, t: i64}, {on: bool, s:
                // string, t: string}]` reads as `{on: true, s: 7, t: 8}`: both
                // convert `on`, and the first also converts the strings the second
                // keeps. The same on every build before the 2026-12-27 round.
                // probe:
                // design/review-2026-12-26/repro/fix27-g-conversion-order-over-parts.gx
                // (fix27-g-02)
                // 2026-12-28 claude: t-cast-04 orders a struct that fills a field
                // behind one that fills nothing only where the two are members of the
                // union itself. Under a tag or a field, among members no form fits,
                // canonical order still decides: with `type S = [`A({b: i64}), `A({a:
                // [i64, null], b: i64})]`, cast<S> of ["A", [["b", "7"]]] is `A({a:
                // null, b: 7}), and [["p", [["b", "7"]]]] over [{p: {b: i64}}, {p: {a:
                // [i64, null], b: i64}}] is {p: {a: null, b: 7}}. Counting what a
                // reading fills and converts, as Choice counts its numbers, would
                // answer both.
                None => {
                    rest.push(t);
                    continue;
                }
            };
            groups[group].push(t)
        }

        // Among converting members, exact structs precede any earlier filling
        // struct; all other relative order stays canonical.
        let fills = |t: &Type| match (v, rep_head(env, t).as_deref()) {
            (Value::Array(a), Some(Type::Struct(fs))) if rep::kind(v).is_none() => {
                Some(lacks_field(fs, a))
            }
            _ => None,
        };
        if let Some(first_fill) = rest.iter().position(|t| fills(t) == Some(true)) {
            rest[first_fill..].sort_by_key(|t| fills(t) != Some(false));
        }
        // a tagged member that refuses the whole value falls through, so a
        // member that already holds the value can still read it
        let mut tagged_refused = None;
        let groups = groups.each_ref();
        let class: &[&SmallVec<[&Type; 4]>; 2 * CLASS_KINDS] =
            groups[CLASS..TAGGED_CUSTOM].try_into().expect("class groups");
        for step in 0..6 {
            let (res, tagged) = match step {
                0 => (
                    self.tier(env, cx, src, v, &groups[0..CLASS], true, &Holds::KEEPING),
                    true,
                ),
                1 => (self.tier_class(env, cx, src, v, class, &Holds::KEEPING), false),
                2 => (
                    self.tier(
                        env,
                        cx,
                        src,
                        v,
                        &groups[TAGGED_CUSTOM..UNFIT],
                        true,
                        &Holds::KEEPING,
                    ),
                    true,
                ),
                3 => (
                    self.tier(
                        env,
                        cx,
                        src,
                        v,
                        &groups[UNFIT..PARSED],
                        true,
                        &Holds::KEEPING,
                    ),
                    true,
                ),
                4 => (
                    self.tier(
                        env,
                        cx,
                        src,
                        v,
                        &groups[PARSED..CUSTOM],
                        true,
                        &Holds::KEEPING,
                    ),
                    false,
                ),
                _ => (
                    self.tier(
                        env,
                        cx,
                        src,
                        v,
                        &groups[CUSTOM..CUSTOM + 1],
                        true,
                        &Holds::KEEPING,
                    ),
                    false,
                ),
            };
            match res {
                Ok(r) => return Ok(r),
                Err(Some(e)) if tagged && e.depth() == 0 => tagged_refused = Some(e),
                Err(e) => deepest(&mut refused, e),
            }
        }
        let rest_tier: &[&SmallVec<[&Type; 4]>] = match !marked && converts {
            true => &[&rest_arrays, &rest],
            false => &[&rest],
        };
        match self.tier(env, cx, src, v, rest_tier, true, &Holds::KEEPING) {
            Ok(r) => return Ok(r),
            Err(e) => deepest(&mut refused, e),
        }
        let none = SmallVec::new();
        let (last_own_arr, last_rest_arr) = match marked || converts {
            true => (&own_arrays, &rest_arrays),
            false => (&none, &none),
        };
        if cx.overflow_refused {
            let overflow = [Holds::Overflowed];
            let head: [&SmallVec<[&Type; 4]>; 3] = [groups[0], groups[1], last_own_arr];
            match self.tier(env, cx, src, v, &head, true, &overflow) {
                Ok(r) => return Ok(r),
                Err(e) => deepest(&mut refused, e),
            }
            match self.tier_class(env, cx, src, v, class, &overflow) {
                Ok(r) => return Ok(r),
                Err(e) => deepest(&mut refused, e),
            }
            let tail: [&SmallVec<[&Type; 4]>; 6] = [
                groups[TAGGED_CUSTOM],
                groups[UNFIT],
                groups[PARSED],
                groups[CUSTOM],
                last_rest_arr,
                &rest,
            ];
            match self.tier(env, cx, src, v, &tail, true, &overflow) {
                Ok(r) => return Ok(r),
                Err(e) => deepest(&mut refused, e),
            }
        }
        match refused {
            Some(e) if e.depth() > 0 => Err(e),
            _ => match tagged_refused {
                Some(e) => Err(e),
                None => {
                    if strict_dropped.is_none() && cx.unnamed == Unnamed::Refused {
                        strict_dropped = strict_dropped_struct(env, cx, v, ts());
                    }
                    match strict_dropped.and_then(|t| {
                        let one = SmallVec::from_iter([t]);
                        self.tier(env, cx, src, v, &[&one], true, &Holds::KEEPING)
                            .err()
                            .flatten()
                    }) {
                        Some(e) => Err(e),
                        None => Err(self.cast_fail("no member admits it", v)),
                    }
                }
            },
        }
    }

    /// The class tier (`Form::Data`, then `Form::Loose`): a struct with a field
    /// to fill comes before the arrays of its form, except in rounds where a
    /// tuple, exact struct, or abstract member actually reads `v`, where it
    /// waits until both forms are done.
    fn tier_class(
        &self,
        env: &Env,
        cx: &mut CastCx,
        src: Option<&Type>,
        v: &Value,
        class: &[&SmallVec<[&Type; 4]>; 2 * CLASS_KINDS],
        rounds: &[Holds],
    ) -> std::result::Result<Option<Value>, Option<CastFail>> {
        if class[CLASS_FILLED].is_empty() && class[CLASS_KINDS + CLASS_FILLED].is_empty()
        {
            return self.tier(env, cx, src, v, class, true, rounds);
        }
        let is_abstract =
            |t: &Type| matches!(rep_head(env, t).as_deref(), Some(Type::Abstract { .. }));
        let has_later_whole = !class[CLASS_KINDS + CLASS_TUPLE].is_empty()
            || !class[CLASS_KINDS + CLASS_STRUCT].is_empty()
            || class[CLASS_HELD].iter().any(|t| is_abstract(t))
            || class[CLASS_DATA].iter().any(|t| is_abstract(t))
            || class[CLASS_KINDS + CLASS_HELD].iter().any(|t| is_abstract(t))
            || class[CLASS_KINDS + CLASS_DATA].iter().any(|t| is_abstract(t));
        let outer = cx.holds;
        let mut refused = None;
        for &holds in rounds {
            if holds > outer {
                break;
            }
            cx.holds = holds;
            let mut choice = Choice::new(cx);
            let run = |group: &[&Type],
                       cx: &mut CastCx,
                       choice: &mut Choice,
                       refused: &mut Option<CastFail>| {
                for t in group.iter() {
                    match cx.trial(env, t, src, v) {
                        (Ok(None), d) => {
                            cx.nums.add(d);
                            return Some(None);
                        }
                        (Ok(Some(c)), d) => choice.offer(c, d),
                        (Err(e), _) => deepest(refused, Some(e)),
                    }
                }
                None
            };
            for idx in [CLASS_TUPLE, CLASS_STRUCT] {
                if let Some(r) = run(class[idx], cx, &mut choice, &mut refused) {
                    cx.holds = outer;
                    return Ok(r);
                }
                if choice.settled() {
                    break;
                }
            }
            if !choice.settled() {
                let whole_ok = choice.got.is_some()
                    || (has_later_whole && {
                        let mut ok = false;
                        let probes = class[CLASS_HELD]
                            .iter()
                            .chain(class[CLASS_DATA].iter())
                            .filter(|t| is_abstract(t))
                            .chain(class[CLASS_KINDS + CLASS_TUPLE].iter())
                            .chain(class[CLASS_KINDS + CLASS_STRUCT].iter())
                            .chain(
                                class[CLASS_KINDS + CLASS_HELD]
                                    .iter()
                                    .chain(class[CLASS_KINDS + CLASS_DATA].iter())
                                    .filter(|t| is_abstract(t)),
                            );
                        for t in probes {
                            match cx.trial(env, t, src, v) {
                                (Ok(_), _) => {
                                    ok = true;
                                    break;
                                }
                                (Err(e), _) => deepest(&mut refused, Some(e)),
                            }
                        }
                        ok
                    });
                let order: [usize; 8] = match whole_ok {
                    true => [
                        CLASS_HELD,
                        CLASS_DATA,
                        CLASS_KINDS + CLASS_TUPLE,
                        CLASS_KINDS + CLASS_STRUCT,
                        CLASS_KINDS + CLASS_HELD,
                        CLASS_KINDS + CLASS_DATA,
                        CLASS_FILLED,
                        CLASS_KINDS + CLASS_FILLED,
                    ],
                    false => [
                        CLASS_FILLED,
                        CLASS_HELD,
                        CLASS_DATA,
                        CLASS_KINDS + CLASS_TUPLE,
                        CLASS_KINDS + CLASS_STRUCT,
                        CLASS_KINDS + CLASS_FILLED,
                        CLASS_KINDS + CLASS_HELD,
                        CLASS_KINDS + CLASS_DATA,
                    ],
                };
                for idx in order {
                    if let Some(r) = run(class[idx], cx, &mut choice, &mut refused) {
                        cx.holds = outer;
                        return Ok(r);
                    }
                    if choice.settled() {
                        break;
                    }
                }
            }
            cx.holds = outer;
            if let Some(c) = choice.take(cx) {
                return Ok(Some(c));
            }
        }
        Err(refused)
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

    pub(super) fn is_a_int(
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
                None => hist.open_holds(flags, v),
            },
            Type::Settled(s) => s.typ.is_a_int(env, hist, flags, v),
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
                let key = (rk, (v as *const Value).addr(), flags);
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
                IS_A_STEPS.with(|n| n.set(n.get() + 1));
                let cuts = hist.cuts;
                let r = t.is_a_int(env, hist, flags, v);
                match hist.cuts == cuts {
                    true => hist.met.insert(key, Met::Decided(r)),
                    false => hist.met.remove(&key),
                };
                r
            }
            Type::Primitive(t) => {
                rep::kind(v).is_none()
                    && t.contains(Typ::get(&v))
                    // `array`, `map` and `error` say nothing of what `v` holds
                    && (!flags.contains(IsAFlags::Stored) || hist.open_holds(flags, v))
            }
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
                v => flags.contains(IsAFlags::Stored) && names_tag(env, id, v),
            },
            Type::Any => hist.open_holds(flags, v),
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
                    static NULL: Value = Value::Null;
                    let changed = flags.contains(IsAFlags::Changed);
                    let mut have = elts.iter().map(rep::field).peekable();
                    let mut more = 0;
                    let mut shared = 0;
                    ts.iter().all(|(n, t, _)| {
                        while have.next_if(|f| f.is_some_and(|(k, _)| k < n)).is_some() {
                            more += 1
                        }
                        match have.next_if(|f| f.is_some_and(|(k, _)| k == n)) {
                            Some(Some((_, v))) => {
                                shared += 1;
                                t.is_a_int(env, hist, flags, v)
                            }
                            _ => changed && t.is_a_int(env, hist, flags, &NULL),
                        }
                    }) && (changed || more + have.count() == 0)
                        && (shared > 0 || ts.is_empty())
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
            Type::Param(_) | Type::Rigid(_) | Type::Scheme(_) | Type::Local(_) => {
                hist.open_holds(flags, v)
            }
            Type::TVar(tv) => match tv.binding() {
                None => hist.open_holds(flags, v),
                Some(t) => t.is_a_int(env, hist, flags, v),
            },
            Type::Fn(_) => match v {
                Value::Abstract(a) if AbstractTypeRegistry::is_a(a, "lambda") => true,
                _ => false,
            },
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
            nodes: PinnedNodeSet,
            steps: u32,
        }
        fn go(t: &Type, clean: &mut Clean) -> Option<Type> {
            clean.steps += 1;
            ensure_sufficient(|| match t {
                Type::Bottom => Some(Type::Any),
                Type::Settled(s) => match s.is_bottom() {
                    true => Some(Type::Any),
                    false => go(&s.typ, clean),
                },
                Type::TVar(tv) => go(&tv.binding()?, clean),
                Type::Fn(_) => None,
                t => {
                    if clean.nodes.contains_part(t) {
                        return None;
                    }
                    let from = clean.steps;
                    let blind = t.cow_children(&mut |c| go(c, clean));
                    if blind.is_none() && clean.steps - from >= 16 {
                        clean.nodes.visit_part(t);
                    }
                    blind
                }
            })
        }
        go(self, &mut Clean { nodes: PinnedNodeSet::new(), steps: 0 })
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

const CLASS_TUPLE: usize = 0;
const CLASS_STRUCT: usize = 1;
const CLASS_FILLED: usize = 2;
const CLASS_HELD: usize = 3;
const CLASS_DATA: usize = 4;
const CLASS_KINDS: usize = 5;

/// When a strict union cast (`Unnamed::Refused`) fails with no deeper refusal,
/// pick the struct member that shares a field with `v` (with all missing fields
/// admitting null) and drops the fewest unnamed fields, so the error names the
/// unexpected field instead of saying "no member admits it".
fn strict_dropped_struct<'a>(
    env: &Env,
    cx: &mut CastCx,
    v: &Value,
    members: impl Iterator<Item = &'a Type>,
) -> Option<&'a Type> {
    static NULL: Value = Value::Null;
    let parts = rep::read_struct(v)?;
    let elts = parts.elems();
    if elts.is_empty() {
        return None;
    }
    let have: SmallVec<[(&ArcStr, &Value); 8]> =
        elts.iter().map(rep::field).collect::<Option<_>>()?;
    let mut best: Option<((usize, bool, usize), &'a Type)> = None;
    for t in members {
        let Some(head) = rep_head(env, t) else { continue };
        let Type::Struct(fs) = &*head else { continue };
        let mut shared = 0usize;
        let mut filled = 0usize;
        let mut converts = false;
        let mut missing_req = false;
        for (fname, ftyp, _) in fs.iter() {
            match have.iter().find(|(n, _)| *n == fname) {
                Some((_, fv)) => {
                    shared += 1;
                    if !in_own_class(env, cx, ftyp, fv, Form::Loose).is_yes() {
                        converts = true;
                    }
                }
                None => {
                    filled += 1;
                    if cx.trial(env, ftyp, None, &NULL).0.is_err() {
                        missing_req = true;
                        break;
                    }
                }
            }
        }
        if missing_req || (shared == 0 && !fs.is_empty()) || have.len() <= shared {
            continue;
        }
        let rank = (have.len() - shared, converts, filled);
        if best.is_none_or(|(b, _)| rank < b) {
            best = Some((rank, t));
        }
    }
    best.map(|(_, t)| t)
}

#[cfg(test)]
thread_local! {
    static LITERALS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static IS_A_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static SHAPE_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static HOLDS_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static WRITTEN_HOLDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static CAST_MEMBERS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static OWN_CLASS_WALKS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static SRC_DEF_SLICE_RESOLVES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}
