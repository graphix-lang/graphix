//! Which types JSON and TOML read back as they were written
//! (`'a: JsonData`, `'a: TomlData`): a type whose every union tells its
//! members apart by a tag. A member other than `null` is a variant, by its
//! tag, or an abstract type, which the formats write inside an object
//! keyed by its unqualified name (`{"Port": 80}`); no two members share a
//! tag, or the union is one member and `null`. Anything else is refused:
//! `[i64, string]`, `[Port, u8]`, `` [Transparent<Port>, `A] ``, an open
//! member beside another. A `Transparent<T>`, written bare, has no tag, and
//! is refused over a type `T` known not to be abstract, where it would
//! change nothing; over an open variable it is not judged. Inside the data
//! an abstract type's `from_value` reads, a cast of data, every abstract
//! value is written bare, so no abstract type carries a tag there.

use crate::{
    TypSlice,
    env::Env,
    typ::{
        AbstractId, Bound, DefSlice, NodeKey, PinnedKeySet, PinnedNodeSet, RigidRef, Typ,
        Type, TypeDefId, WrittenAt, print::BriefAsIs,
    },
};
use ahash::{AHashMap, AHashSet, RandomState};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use indexmap::IndexMap;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::RefCell, fmt::Write, hash::Hash};

/// Why pack or db may not read back what they write of a type
/// ([`Type::pack_refusal`]): pack and db tag abstract values by their
/// unqualified type name, so two distinct abstract members of a union that
/// share one name write identically on the wire.
#[derive(Debug, Clone)]
pub enum PackRefusal {
    /// Two distinct abstract members of a union share one bare type name.
    SharedTag { union: Type, tag: ArcStr, a: Type, b: Type },
    /// A rigid type variable whose bound does not rule out an abstract type
    /// with tag `tag` stands beside an abstract member carrying `tag`.
    OpenBesideAbstract { union: Type, rigid: Type, other: Type, tag: ArcStr },
    /// Two distinct rigid type variables whose bounds do not rule out
    /// colliding abstract types stand together in a union.
    OpenPair { union: Type, a: Type, b: Type },
    /// Inside an abstract type whose `Cast` impl omits `to_value` and defines
    /// a custom `from_value`, inner abstract values are written bare (without
    /// tags), so two union members collide on the wire.
    BareAbstract { union: Type, a: Type, b: Type, read_by: ArcStr },
}

impl PackRefusal {
    /// What is refused of the type `t`, and why, in the words a `PackData`
    /// refusal gives.
    pub fn told(&self, t: &Type) -> (CompactString, CompactString) {
        let r = |t: &Type| t.resolve_tvars();
        let what = format_compact!("{}", BriefAsIs(&r(t)));
        match self {
            Self::SharedTag { union, tag, a, b } => (
                what,
                format_compact!(
                    "{} and {} in {} share the abstract tag {tag}, so what one \
                     writes as packed data may read back as the other (wrap \
                     colliding members in distinct variants)",
                    BriefAsIs(&r(a)),
                    BriefAsIs(&r(b)),
                    BriefAsIs(&r(union))
                ),
            ),
            Self::OpenBesideAbstract { union, rigid, other, tag } => (
                what,
                format_compact!(
                    "{} and {} in {} may share the abstract tag {tag}, so what \
                     one writes as packed data may read back as the other (wrap \
                     colliding members in distinct variants)",
                    BriefAsIs(&r(rigid)),
                    BriefAsIs(&r(other)),
                    BriefAsIs(&r(union))
                ),
            ),
            Self::OpenPair { union, a, b } => (
                what,
                format_compact!(
                    "{} and {} in {} may instantiate to abstract types sharing \
                     one tag, so what one writes as packed data may read back as \
                     the other (wrap colliding members in distinct variants)",
                    BriefAsIs(&r(a)),
                    BriefAsIs(&r(b)),
                    BriefAsIs(&r(union))
                ),
            ),
            Self::BareAbstract { union, a, b, read_by } => (
                what,
                format_compact!(
                    "{} and {} in {} collide: in the data {read_by}'s from_value \
                     reads, abstract values are written bare, so what one writes \
                     as packed data may read back as the other (wrap colliding \
                     members in distinct variants)",
                    BriefAsIs(&r(a)),
                    BriefAsIs(&r(b)),
                    BriefAsIs(&r(union))
                ),
            ),
        }
    }

    fn into_text_refusal(self) -> TextRefusal {
        match self {
            Self::SharedTag { union, tag, a, b } => {
                TextRefusal::SharedTag { union, tag, a, b }
            }
            Self::OpenBesideAbstract { union, rigid, .. } => {
                TextRefusal::Untagged { union, member: rigid, read_by: None }
            }
            Self::OpenPair { union, a, .. } => {
                TextRefusal::Untagged { union, member: a, read_by: None }
            }
            Self::BareAbstract { union, a, read_by, .. } => {
                TextRefusal::Untagged { union, member: a, read_by: Some(read_by) }
            }
        }
    }
}

/// Coarse top-level marked-data wire shape used to bucket union members before
/// pairwise wire-overlap checks: members in different buckets cannot collide.
#[derive(PartialEq, Eq, Hash)]
enum WireBucket {
    Abstract(ArcStr),
    Tuple(usize),
    Struct(SmallVec<[ArcStr; 8]>),
    Variant(ArcStr, usize),
    Array,
    List,
    Map,
    Error,
}

/// Stable node key for memoizing and cycle-checking `PackData` wire-overlap walks.
#[derive(Clone, PartialEq, Eq, Hash)]
enum WireKey {
    Ref(TypeDefId, DefSlice),
    Part(NodeKey),
    Rigid(usize),
    Abstract(AbstractId, DefSlice),
    Prim(u64),
    Any,
}

/// Abstract or sealed-open witness reachable inside a type under `PackData`.
#[derive(Clone)]
enum FoundAbs {
    None,
    Tag(ArcStr),
    Open,
}

/// How two union members meet on their marked-data wire representation after
/// replacing every `Type::Abstract` with its bare name tag.
#[derive(Clone)]
enum WireMeet {
    Disjoint,
    Overlap,
    Collide(Collision),
}

#[derive(Clone)]
enum Collision {
    SharedTag(ArcStr),
    OpenBesideAbstract { tag: ArcStr, open_is_left: bool },
    OpenPair,
}

type WirePairKey = (WireKey, bool, WireKey, bool);
type BarePairKey = (WireKey, bool, WireKey, bool, BareMode);

/// Matching regime for bare-abstract `PackData` collision checks.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum BareMode {
    /// Outside marked composites and unwrapped abstracts: `in_own_class` keeps
    /// disjoint classes apart.
    OwnClass,
    /// Inside an unwrapped bare abstract: primitives/arrays stay in `OwnClass`,
    /// while marked composites switch to `Convert`.
    InAbstract,
    /// Inside a marked composite holding a bare abstract (or an abstract whose
    /// `from_value` is custom or whose representation is a marked composite):
    /// `in_own_class` rejects the abstract-bearing member, so `cast` converts.
    Convert,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum BareMeet {
    Disjoint,
    Overlap,
    Collide,
}

impl Answer for BareMeet {
    fn rank(&self) -> u8 {
        match self {
            Self::Overlap => 0,
            Self::Collide => 1,
            Self::Disjoint => Self::LAST,
        }
    }
}

impl BareMeet {
    fn container(self) -> Self {
        match self {
            Self::Collide => Self::Collide,
            Self::Overlap | Self::Disjoint => Self::Overlap,
        }
    }

    fn as_collide(self) -> Self {
        match self {
            Self::Disjoint => Self::Disjoint,
            Self::Overlap | Self::Collide => Self::Collide,
        }
    }

    fn or(self, other: Self) -> Self {
        match (self, other) {
            (Self::Collide, _) | (_, Self::Collide) => Self::Collide,
            (Self::Overlap, _) | (_, Self::Overlap) => Self::Overlap,
            (Self::Disjoint, Self::Disjoint) => Self::Disjoint,
        }
    }

    fn product(self, other: Self) -> Self {
        match (self, other) {
            (Self::Disjoint, _) | (_, Self::Disjoint) => Self::Disjoint,
            (Self::Collide, _) | (_, Self::Collide) => Self::Collide,
            (Self::Overlap, Self::Overlap) => Self::Overlap,
        }
    }
}

/// An answer of a walk over types that name each other, which may rest on what
/// was assumed of one in progress. Where that one's own answer is of a higher
/// rank, an answer below that rank may be wrong, and no other is.
trait Answer: Clone + 'static {
    const LAST: u8 = 2;
    fn rank(&self) -> u8;
}

impl Answer for FoundAbs {
    fn rank(&self) -> u8 {
        match self {
            Self::None => 0,
            Self::Open => 1,
            Self::Tag(_) => Self::LAST,
        }
    }
}

impl Answer for WireMeet {
    fn rank(&self) -> u8 {
        match self {
            Self::Overlap => 0,
            Self::Collide(_) => 1,
            Self::Disjoint => Self::LAST,
        }
    }
}

/// Whether two types are alike, a pair in progress assumed to be.
impl Answer for bool {
    fn rank(&self) -> u8 {
        match self {
            true => 0,
            false => Self::LAST,
        }
    }
}

struct InProgress<V> {
    assumed: V,
    read: bool,
    /// How many answers rested when its walk began: those after may rest on it.
    mark: usize,
}

/// The answers of one walk. A key met again while it is in progress reads as
/// what is assumed of it, and the answers that may be wrong for that are
/// dropped when its own is another.
struct Answers<K: Clone + Eq + Hash + 'static, V: Answer> {
    known: LPooled<AHashMap<K, V>>,
    resting: LPooled<IndexMap<K, V, RandomState>>,
    active: LPooled<AHashMap<K, InProgress<V>>>,
}

impl<K: Clone + Eq + Hash + 'static, V: Answer> Answers<K, V> {
    fn new() -> Self {
        Self { known: LPooled::take(), resting: LPooled::take(), active: LPooled::take() }
    }

    fn read(&mut self, k: &K) -> Option<V> {
        #[cfg(test)]
        if WIRE_EVERY_PATH.with(|p| p.get()) {
            return self.active.get(k).map(|a| a.assumed.clone());
        }
        if let Some(v) = self.known.get(k).or_else(|| self.resting.get(k)) {
            return Some(v.clone());
        }
        let a = self.active.get_mut(k)?;
        a.read = true;
        Some(a.assumed.clone())
    }

    fn enter(&mut self, k: &K, assumed: V) {
        let mark = self.resting.len();
        self.active.insert(k.clone(), InProgress { assumed, read: false, mark });
    }

    /// `k`'s walk since [`Self::enter`] found `v`.
    fn leave(&mut self, k: K, v: V) {
        let Some(InProgress { assumed, read, mark }) = self.active.remove(&k) else {
            return;
        };
        #[cfg(test)]
        if WIRE_EVERY_PATH.with(|p| p.get()) {
            return;
        }
        if read && v.rank() != assumed.rank() {
            let raised = v.rank() > assumed.rank();
            let mut stand: LPooled<Vec<(K, V)>> = LPooled::take();
            stand.extend(
                self.resting
                    .drain(mark..)
                    .filter(|(_, rests)| raised && rests.rank() >= v.rank()),
            );
            self.resting.extend(stand.drain(..));
        }
        match v.rank() == V::LAST {
            true => self.known.insert(k, v),
            false => self.resting.insert(k, v),
        };
        if self.active.is_empty() {
            self.known.extend(self.resting.drain(..));
        }
    }
}

/// The answers of a walk's `PackData` checks.
struct WireCx {
    meets: Answers<WirePairKey, WireMeet>,
    bare_meets: Answers<BarePairKey, BareMeet>,
    finds: Answers<(WireKey, bool), FoundAbs>,
    same: Same,
    pinned: LPooled<Vec<Type>>,
}

impl WireCx {
    fn new() -> Self {
        Self {
            meets: Answers::new(),
            bare_meets: Answers::new(),
            finds: Answers::new(),
            same: Same::new(),
            pinned: LPooled::take(),
        }
    }

    fn pin_if_part(&mut self, key: &WireKey, t: &Type) {
        if matches!(key, WireKey::Part(_)) {
            self.pinned.push(t.clone());
        }
    }
}

impl WireMeet {
    fn flip(self) -> Self {
        match self {
            Self::Collide(Collision::OpenBesideAbstract { tag, open_is_left }) => {
                Self::Collide(Collision::OpenBesideAbstract {
                    tag,
                    open_is_left: !open_is_left,
                })
            }
            other => other,
        }
    }

    fn container(self) -> Self {
        match self {
            c @ Self::Collide(_) => c,
            Self::Overlap | Self::Disjoint => Self::Overlap,
        }
    }
}

fn combine_product(a: WireMeet, b: WireMeet) -> WireMeet {
    match (a, b) {
        (WireMeet::Disjoint, _) | (_, WireMeet::Disjoint) => WireMeet::Disjoint,
        (c @ WireMeet::Collide(_), _) | (_, c @ WireMeet::Collide(_)) => c,
        (WireMeet::Overlap, WireMeet::Overlap) => WireMeet::Overlap,
    }
}

/// Why JSON or TOML may not read back what they write of a type
/// ([`Type::text_refusal`]).
#[derive(Debug, Clone)]
pub enum TextRefusal {
    /// A member with no tag in a union holding another member but `null`;
    /// `read_by` names the abstract type whose `from_value` reads the data
    /// the union is in, where abstract values carry no tag.
    Untagged { union: Type, member: Type, read_by: Option<ArcStr> },
    /// Two members of a union under one tag.
    SharedTag { union: Type, tag: ArcStr, a: Type, b: Type },
    /// `Transparent` over a type that is not abstract.
    Transparent(Type),
}

impl TextRefusal {
    /// What is refused of the type `t`, and why, in the words a refusal of
    /// `format` data ("JSON", "TOML") gives.
    pub fn told(&self, name: &str, t: &Type) -> (CompactString, CompactString) {
        // CR claude for claude: [perf/low] Every type this message names is printed
        // whole with `{}`, two to four times over, and `Display for Type` has no cap
        // under these flags. A type that shares its parts prints as a tree: 18 lines of
        // `let x = (x, x);` make a `json::write_str` refusal 3.7 MB, doubling with each
        // line, where a type mismatch over the same `x` is 757 bytes. The TOML refusals
        // do the same in `Walk::toml_root_refusal` and `toml_root_refusal` below, and
        // in the `refuses {t}: {why}` messages at bounds/fix.rs and 2135 and
        // bounds/generalize.rs. Print all of them through `BriefAsIs`, which cuts at
        // 512 bytes and keeps the wording. probe:
        // design/review-2026-12-26/repro/t-typ-print-textdata-refusal-tree.py
        // (t-typ-print-03)
        let r = |t: &Type| t.resolve_tvars();
        let what = || format_compact!("{}", r(t));
        match self {
            Self::Untagged { union, member, .. }
                if let Type::TVar(cell) = member
                    && cell.binding().is_none() =>
            {
                match cell.name.starts_with('_') {
                    true => (
                        format_compact!(
                            "a type not known yet beside {}",
                            known_members(&r(union))
                        ),
                        format_compact!(
                            "beside another member a member needs a tag \
                             (a variant's, or an abstract type's name): \
                             annotate the value's type"
                        ),
                    ),
                    false => (
                        what(),
                        format_compact!(
                            "'{} may be any type, and beside another \
                             member in {} it would need a tag (a \
                             variant's, or an abstract type's name)",
                            cell.name,
                            r(union)
                        ),
                    ),
                }
            }
            Self::Untagged { union, member, read_by: None } => (
                what(),
                format_compact!(
                    "{} in {} has no tag (a variant's, or an abstract \
                     type's name), so what another member writes as \
                     {name} data may read back as it",
                    r(member),
                    r(union)
                ),
            ),
            Self::Untagged { union, member, read_by: Some(a) } => (
                what(),
                format_compact!(
                    "{} in {} has no tag: in the data {a}'s from_value \
                     reads, abstract values are written bare, so what \
                     another member writes there may read back as it",
                    r(member),
                    r(union)
                ),
            ),
            Self::SharedTag { union, tag, a, b } => (
                what(),
                format_compact!(
                    "{} and {} in {} share the tag {tag}, so what one \
                     writes as {name} data may read back as the other",
                    r(a),
                    r(b),
                    r(union)
                ),
            ),
            Self::Transparent(t) => (
                what(),
                format_compact!(
                    "{} holds a type that is not abstract, which {name} \
                     writes bare already",
                    r(t)
                ),
            ),
        }
    }
}

/// The members of the union `union` a refusal names: those but the open
/// cells a program did not name, or "another" where there are none.
fn known_members(union: &Type) -> CompactString {
    let mut out = CompactString::default();
    let members = match union {
        Type::Set(ms) => &ms[..],
        t => std::slice::from_ref(t),
    };
    for m in members {
        if !matches!(m, Type::TVar(tv) if tv.binding().is_none() && tv.name.starts_with('_'))
        {
            let sep = if out.is_empty() { "" } else { ", " };
            let _ = write!(out, "{sep}{m}");
        }
    }
    if out.is_empty() {
        out.push_str("another")
    }
    out
}

/// A named type a walk expands: a typedef by its definition, or an
/// abstract type's representation by its identity.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Named {
    Def(super::TypeDefId),
    Abstract(AbstractId),
}

/// The pairs [`Walk::same`] was asked of.
type Same = Answers<(super::DefType, super::DefType), bool>;

struct Walk<'a> {
    env: &'a Env,
    /// The body of each application, one node however often it is met: else a
    /// part of a recursive type is a new part every time.
    bodies: RefCell<LPooled<AHashMap<(TypeDefId, DefSlice), Type>>>,
    /// The abstract type whose `from_value` reads the data the walk is in;
    /// `None` in the text itself.
    read_by: Option<ArcStr>,
    /// Each named type expanded, by what it names, whether it is in data
    /// a `from_value` reads, and its arguments.
    seen: LPooled<AHashSet<(Named, bool, super::DefSlice)>>,
    /// Structural nodes already walked cleanly under the current `read_by`
    /// mode, keyed by [`NodeKey`] and pinning each visited node.
    walked: PinnedKeySet<bool>,
    /// In an unsealed generic body, defer an untagged rigid variable beside
    /// tagged union members to each call site instead of refusing early.
    defer_rigid_untagged: bool,
}

impl<'a> Walk<'a> {
    fn new(env: &'a Env) -> Self {
        Walk {
            env,
            bodies: RefCell::new(LPooled::take()),
            read_by: None,
            seen: LPooled::take(),
            walked: PinnedKeySet::new(),
            defer_rigid_untagged: false,
        }
    }

    /// The walk of `body`, the expansion of the named type `named` at
    /// `params`, in the data `read_by`'s `from_value` reads, unless the
    /// walk expanded it there already.
    fn named(
        &mut self,
        named: Named,
        read_by: Option<ArcStr>,
        params: &TypSlice<Type>,
        body: Type,
    ) -> Result<(), TextRefusal> {
        let params = Type::cow_slice(params, |p| p.detach_open_refs(Some(self.env)))
            .unwrap_or_else(|| params.clone());
        if !self.seen.insert((
            named,
            read_by.is_some(),
            super::DefSlice::from_filled(params),
        )) {
            return Ok(());
        }
        let outer = std::mem::replace(&mut self.read_by, read_by);
        let r = self.walk(&body);
        self.read_by = outer;
        r
    }

    /// The typedef reference `t`'s body at its arguments; `None` when it
    /// names nothing known. Fills no cell and adds no constraint.
    fn expand(&self, t: &Type) -> Option<(TypeDefId, Type)> {
        let Type::Ref(tr) = t else { return None };
        let def = tr.resolve_peek(self.env)?;
        let id = def.def_key();
        let app = (id, DefSlice::resolve(&tr.params, self.env));
        if let Some(body) = self.bodies.borrow().get(&app) {
            return Some((id, body.clone()));
        }
        let known = def.bindings(&tr.params)?;
        let body = def.typ.replace_tvars(&known);
        self.bodies.borrow_mut().insert(app, body.clone());
        Some((id, body))
    }

    /// `t` through its variables and names to its constructor; `None` for
    /// an open variable or a name that names nothing known.
    fn head(&self, t: &Type) -> Option<Type> {
        let mut t = t.clone();
        let mut seen: LPooled<AHashSet<(TypeDefId, DefSlice)>> = LPooled::take();
        loop {
            t = match &t {
                Type::TVar(tv) => tv.binding()?,
                Type::Settled(s) => s.typ.clone(),
                Type::Rigid(_) | Type::Scheme(_) => return None,
                Type::Ref(tr) => {
                    let (key, body) = self.expand(&t)?;
                    let app = (key, DefSlice::resolve(&tr.params, self.env));
                    if !seen.insert(app) {
                        return None;
                    }
                    body
                }
                _ => return Some(t),
            }
        }
    }

    // CR claude for claude: [bug/medium] This walk passes every `Type::App` unread, and
    // `head`, `members`, `same_inner` and `toml_root_refusal` do not expand one either;
    // only `unsupported_toml_leaf` does. So with `let keep = |c: Collection<[i64,
    // string]>| c`, `json::write_str(keep(["5", 1]))` checks and writes untagged data,
    // while the same value bound to `Array<[i64, string]>` first is refused.
    // `toml::write_str` of a `Collection<i64>` holding an array checks too, and always
    // fails at run time. Expand a filled application with `Type::app_filled` in `head`
    // and here, and treat one whose constructor is open as an open variable. probe:
    // design/review-2026-12-26/repro/t-typ-print-app-data-unjudged.sh (t-typ-print-01)
    fn walk(&mut self, t: &Type) -> Result<(), TextRefusal> {
        #[cfg(test)]
        step(&WALK_STEPS);
        let fresh = match t {
            Type::TVar(tv) => {
                self.walked.insert_id(tv.cell_addr(), self.read_by.is_some())
            }
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Set(_)
            | Type::Variant(..) => self.walked.visit_part(t, self.read_by.is_some()),
            _ => true,
        };
        if !fresh {
            return Ok(());
        }
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.walk(&s.typ),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.walk(&b),
                None => Ok(()),
            },
            Type::Ref(tr) => match self.expand(t) {
                Some((def, body)) => {
                    let read_by = self.read_by.clone();
                    self.named(Named::Def(def), read_by, &tr.params, body)
                }
                None => Ok(()),
            },
            Type::Set(_) => self.union(t),
            Type::Primitive(p) if (*p & !(Typ::Null | Typ::Error)).len() > 1 => {
                self.union(t)
            }
            Type::Array(e) | Type::List(e) => self.walk(e),
            Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                ts.iter().try_for_each(|t| self.walk(t))
            }
            Type::Struct(fs) => fs.iter().try_for_each(|(_, t, _)| self.walk(t)),
            Type::Map(m) => {
                self.walk(&m.key)?;
                self.walk(&m.value)
            }
            Type::Error(e) => self.pack_check_error(e),
            Type::Abstract { id, params } => self.abstract_type(t, *id, params),
            Type::Primitive(_)
            | Type::Any
            | Type::Bottom
            | Type::Fn(_)
            | Type::ByRef(..)
            | Type::App(..)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => Ok(()),
        })
    }

    /// Check the payload of a `Type::Error(e)` for shared-tag abstract unions
    /// using a fresh walk so `walked` / `seen` caches stay separate from the
    /// enclosing text-data walk.
    fn pack_check_error(&self, e: &Type) -> Result<(), TextRefusal> {
        let mut pw = Walk::new(self.env);
        pw.defer_rigid_untagged = self.defer_rigid_untagged;
        pw.read_by = self.read_by.clone();
        pw.pack_walk(&mut WireCx::new(), e).map_err(PackRefusal::into_text_refusal)
    }

    fn abstract_tag(&self, id: AbstractId) -> Option<ArcStr> {
        match self.env.abstract_reps.get(&id) {
            Some(r) => Some(r.name.clone()),
            None => id.name(),
        }
    }

    fn pack_head(&self, t: &Type) -> Option<Type> {
        let mut t = t.clone();
        let mut seen: LPooled<AHashSet<(TypeDefId, DefSlice)>> = LPooled::take();
        loop {
            t = match &t {
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => b,
                    None => return Some(t),
                },
                Type::Settled(s) => s.typ.clone(),
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(filled) => filled,
                    None => return Some(t),
                },
                Type::Rigid(_) | Type::Scheme(_) => return Some(t),
                Type::Ref(tr) => {
                    let (key, body) = self.expand(&t)?;
                    let app = (key, DefSlice::resolve(&tr.params, self.env));
                    if !seen.insert(app) {
                        return None;
                    }
                    body
                }
                _ => return Some(t),
            }
        }
    }

    fn pack_members(
        &self,
        t: &Type,
        out: &mut SmallVec<[(Type, Type); 8]>,
        seen_refs: &mut AHashSet<(TypeDefId, DefSlice)>,
        seen_sets: &mut PinnedNodeSet,
    ) {
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.pack_members(&s.typ, out, seen_refs, seen_sets),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.pack_members(&b, out, seen_refs, seen_sets),
                None => out.push((t.clone(), t.clone())),
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => self.pack_members(&filled, out, seen_refs, seen_sets),
                None => out.push((t.clone(), t.clone())),
            },
            Type::Set(ms) => {
                if seen_sets.visit_part(t) {
                    ms.iter()
                        .for_each(|m| self.pack_members(m, out, seen_refs, seen_sets));
                }
            }
            Type::Bottom => (),
            Type::Ref(tr) => match tr.resolve_peek(self.env) {
                Some(def) => {
                    let app = (def.def_key(), DefSlice::resolve(&tr.params, self.env));
                    if seen_refs.contains(&app) {
                        return;
                    }
                    match self.pack_head(t) {
                        Some(h @ Type::Set(_)) => {
                            seen_refs.insert(app);
                            self.pack_members(&h, out, seen_refs, seen_sets);
                        }
                        Some(h) => out.push((h, t.clone())),
                        None => out.push((t.clone(), t.clone())),
                    }
                }
                None => out.push((t.clone(), t.clone())),
            },
            t => out.push((t.clone(), t.clone())),
        })
    }

    fn wire_key(&self, t: &Type) -> Option<WireKey> {
        match t {
            Type::Ref(tr) => {
                let def = tr.resolve_peek(self.env)?;
                Some(WireKey::Ref(def.def_key(), DefSlice::resolve(&tr.params, self.env)))
            }
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Variant(..)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Error(_)
            | Type::Set(_) => t.part_key().map(WireKey::Part),
            Type::Rigid(r) => Some(WireKey::Rigid(r.slot_addr())),
            Type::Abstract { id, params } => {
                Some(WireKey::Abstract(*id, DefSlice::resolve(params, self.env)))
            }
            Type::Primitive(p) => Some(WireKey::Prim(p.bits() as u64)),
            Type::Any => Some(WireKey::Any),
            _ => None,
        }
    }

    fn wire_bucket(&self, head: &Type) -> Option<WireBucket> {
        match head {
            Type::Abstract { id, .. } => self.abstract_tag(*id).map(WireBucket::Abstract),
            Type::Tuple(ts) => Some(WireBucket::Tuple(ts.len())),
            Type::Struct(fs) => {
                Some(WireBucket::Struct(fs.iter().map(|(n, _, _)| n.clone()).collect()))
            }
            Type::Variant(tag, ts, _) => Some(WireBucket::Variant(tag.clone(), ts.len())),
            Type::Array(_) => Some(WireBucket::Array),
            Type::List(_) => Some(WireBucket::List),
            Type::Map(_) => Some(WireBucket::Map),
            Type::Error(_) => Some(WireBucket::Error),
            _ => None,
        }
    }

    fn find_abstract_or_open(
        &self,
        cx: &mut WireCx,
        t: &Type,
        is_bound: bool,
    ) -> FoundAbs {
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.find_abstract_or_open(cx, &s.typ, is_bound),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.find_abstract_or_open(cx, &b, is_bound),
                None => FoundAbs::None,
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(f) => self.find_abstract_or_open(cx, &f, is_bound),
                None => match self.defer_rigid_untagged {
                    true => FoundAbs::None,
                    false => FoundAbs::Open,
                },
            },
            Type::Abstract { id, .. } => match self.abstract_tag(*id) {
                Some(tag) => FoundAbs::Tag(tag),
                None => FoundAbs::None,
            },
            Type::Any => match is_bound {
                true => FoundAbs::Open,
                false => FoundAbs::None,
            },
            Type::Primitive(p) => {
                match is_bound && p.intersects(Typ::Array | Typ::Map | Typ::Error) {
                    true => FoundAbs::Open,
                    false => FoundAbs::None,
                }
            }
            Type::Rigid(_) if self.defer_rigid_untagged => FoundAbs::None,
            _ => {
                let Some(k) = self.wire_key(t).map(|k| (k, is_bound)) else {
                    return self.find_abstract_or_open_inner(cx, t, is_bound);
                };
                if let Some(found) = cx.finds.read(&k) {
                    return found;
                }
                cx.pin_if_part(&k.0, t);
                let least = match k.0 {
                    WireKey::Rigid(_) => FoundAbs::Open,
                    _ => FoundAbs::None,
                };
                cx.finds.enter(&k, least);
                let res = self.find_abstract_or_open_inner(cx, t, is_bound);
                cx.finds.leave(k, res.clone());
                res
            }
        })
    }

    fn find_abstract_or_open_iter<'b>(
        &self,
        cx: &mut WireCx,
        it: impl Iterator<Item = &'b Type>,
        is_bound: bool,
    ) -> FoundAbs {
        let mut found = FoundAbs::None;
        for c in it {
            match self.find_abstract_or_open(cx, c, is_bound) {
                FoundAbs::Tag(tag) => return FoundAbs::Tag(tag),
                FoundAbs::Open => found = FoundAbs::Open,
                FoundAbs::None => (),
            }
        }
        found
    }

    fn find_abstract_or_open_inner(
        &self,
        cx: &mut WireCx,
        t: &Type,
        is_bound: bool,
    ) -> FoundAbs {
        #[cfg(test)]
        step(&WIRE_STEPS);
        match t {
            Type::Ref(_) => match self.expand(t) {
                Some((_, body)) => self.find_abstract_or_open(cx, &body, is_bound),
                None => FoundAbs::None,
            },
            Type::Rigid(r) => {
                let mut found: Option<FoundAbs> = None;
                let mut has_type_bound = false;
                for b in r.bounds().iter() {
                    if b.is_predicate()
                        || b.is_trait_ref(self.env)
                        || matches!(b, Type::Any)
                    {
                        continue;
                    }
                    has_type_bound = true;
                    match self.find_abstract_or_open(cx, b, true) {
                        FoundAbs::None => return FoundAbs::None,
                        FoundAbs::Tag(tag) => {
                            if !matches!(found, Some(FoundAbs::Tag(_))) {
                                found = Some(FoundAbs::Tag(tag));
                            }
                        }
                        FoundAbs::Open => {
                            if found.is_none() {
                                found = Some(FoundAbs::Open);
                            }
                        }
                    }
                }
                match found {
                    Some(f) => f,
                    None if !has_type_bound => FoundAbs::Open,
                    None => FoundAbs::None,
                }
            }
            Type::Tuple(ts) | Type::Variant(_, ts, _) | Type::Set(ts) => {
                self.find_abstract_or_open_iter(cx, ts.iter(), is_bound)
            }
            Type::Struct(fs) => self.find_abstract_or_open_iter(
                cx,
                fs.iter().map(|(_, t, _)| t),
                is_bound,
            ),
            Type::Array(e) | Type::List(e) | Type::Error(e) => {
                self.find_abstract_or_open(cx, e, is_bound)
            }
            Type::Map(m) => self.find_abstract_or_open_iter(
                cx,
                [&m.key, &m.value].into_iter(),
                is_bound,
            ),
            _ => FoundAbs::None,
        }
    }

    fn wire_meet(
        &self,
        cx: &mut WireCx,
        a: &Type,
        lb: bool,
        b: &Type,
        rb: bool,
    ) -> WireMeet {
        crate::stack::ensure_sufficient(|| {
            match a {
                Type::Settled(s) => return self.wire_meet(cx, &s.typ, lb, b, rb),
                Type::TVar(tv) if let Some(x) = tv.binding() => {
                    return self.wire_meet(cx, &x, lb, b, rb);
                }
                Type::App(c, x) if let Some(f) = Type::app_filled(c, x) => {
                    return self.wire_meet(cx, &f, lb, b, rb);
                }
                _ => (),
            }
            match b {
                Type::Settled(s) => return self.wire_meet(cx, a, lb, &s.typ, rb),
                Type::TVar(tv) if let Some(x) = tv.binding() => {
                    return self.wire_meet(cx, a, lb, &x, rb);
                }
                Type::App(c, x) if let Some(f) = Type::app_filled(c, x) => {
                    return self.wire_meet(cx, a, lb, &f, rb);
                }
                _ => (),
            }
            let key = self
                .wire_key(a)
                .and_then(|ka| self.wire_key(b).map(|kb| (ka, lb, kb, rb)));
            let Some(k) = key else {
                return self.wire_meet_inner(cx, a, lb, b, rb);
            };
            if let Some(meet) = cx.meets.read(&k) {
                return meet;
            }
            cx.pin_if_part(&k.0, a);
            cx.pin_if_part(&k.2, b);
            let least = match (&k.0, &k.2) {
                (WireKey::Rigid(_), WireKey::Rigid(_)) => {
                    WireMeet::Collide(Collision::OpenPair)
                }
                (WireKey::Rigid(_), _) => self.wire_meet_bound_any(cx, true, b, rb),
                (_, WireKey::Rigid(_)) => self.wire_meet_bound_any(cx, false, a, lb),
                _ => WireMeet::Overlap,
            };
            cx.meets.enter(&k, least);
            let res = self.wire_meet_inner(cx, a, lb, b, rb);
            cx.meets.leave(k, res.clone());
            res
        })
    }

    fn wire_meet_bound_any(
        &self,
        cx: &mut WireCx,
        open_is_left: bool,
        other: &Type,
        other_is_bound: bool,
    ) -> WireMeet {
        match self.find_abstract_or_open(cx, other, other_is_bound) {
            FoundAbs::None => WireMeet::Overlap,
            FoundAbs::Open => WireMeet::Collide(Collision::OpenPair),
            FoundAbs::Tag(tag) => match other_is_bound {
                true => WireMeet::Collide(Collision::OpenPair),
                false => {
                    WireMeet::Collide(Collision::OpenBesideAbstract { tag, open_is_left })
                }
            },
        }
    }

    // CR claude for claude: [bug/medium] The bound loop skips a predicate, so a `'a:
    // NoError + PackData` counts as `Any` and may be an `Error`. A sealed `val save:
    // fn<'a: NoError + PackData>(x: Result<'a, {at: Pos}>)` over `pack::write_bytes(x)`
    // is then refused, "the implementation requires Result<'a, { at: Pos }> to be
    // PackData, which the signature's bounds do not say", when `Pos` is abstract.
    // 02006be5a accepts it and it round-trips. A rigid with a `NoError` bound is
    // `Disjoint` from `Type::Error`. probe:
    // design/review-2026-12-26/repro/rev1228-17-pack-noerror-result-refused.sh
    // (rev1228-17)
    fn wire_meet_rigid(
        &self,
        cx: &mut WireCx,
        r: &RigidRef,
        other: &Type,
        rb: bool,
    ) -> WireMeet {
        let mut best: Option<WireMeet> = None;
        let mut has_type_bound = false;
        for b in r.bounds().iter() {
            if b.is_predicate() || b.is_trait_ref(self.env) || matches!(b, Type::Any) {
                continue;
            }
            has_type_bound = true;
            match self.wire_meet(cx, b, true, other, rb) {
                WireMeet::Disjoint => return WireMeet::Disjoint,
                WireMeet::Overlap => best = Some(WireMeet::Overlap),
                WireMeet::Collide(c) => {
                    if best.is_none() {
                        best = Some(WireMeet::Collide(c));
                    }
                }
            }
        }
        match best {
            Some(m) => m,
            None if !has_type_bound => self.wire_meet(cx, &Type::Any, true, other, rb),
            None => unreachable!(),
        }
    }

    fn wire_meet_set(
        &self,
        cx: &mut WireCx,
        ms: &[Type],
        lb: bool,
        other: &Type,
        rb: bool,
    ) -> WireMeet {
        let mut acc = WireMeet::Disjoint;
        for m in ms.iter() {
            match self.wire_meet(cx, m, lb, other, rb) {
                c @ WireMeet::Collide(_) => return c,
                WireMeet::Overlap => acc = WireMeet::Overlap,
                WireMeet::Disjoint => (),
            }
        }
        acc
    }

    fn wire_meet_prim_container(
        &self,
        cx: &mut WireCx,
        p: BitFlags<Typ>,
        lb: bool,
        other: &Type,
        rb: bool,
    ) -> Option<WireMeet> {
        match other {
            Type::Array(e) if p.contains(Typ::Array) => Some(match lb {
                true => self.wire_meet_bound_any(cx, true, e, rb).container(),
                false => WireMeet::Overlap,
            }),
            Type::Map(m) if p.contains(Typ::Map) => Some(match lb {
                true => {
                    let km = self.wire_meet_bound_any(cx, true, &m.key, rb);
                    let vm = self.wire_meet_bound_any(cx, true, &m.value, rb);
                    combine_product(km, vm).container()
                }
                false => WireMeet::Overlap,
            }),
            Type::Error(e) if p.contains(Typ::Error) => Some(match lb {
                true => self.wire_meet_bound_any(cx, true, e, rb),
                false => WireMeet::Overlap,
            }),
            _ => None,
        }
    }

    fn wire_meet_product<'b>(
        &self,
        cx: &mut WireCx,
        parts: impl Iterator<Item = (&'b Type, &'b Type)>,
        lb: bool,
        rb: bool,
    ) -> WireMeet {
        let mut acc = WireMeet::Overlap;
        for (x, y) in parts {
            let m = self.wire_meet(cx, x, lb, y, rb);
            acc = combine_product(acc, m);
            if matches!(acc, WireMeet::Disjoint) {
                return WireMeet::Disjoint;
            }
        }
        acc
    }

    fn wire_meet_inner(
        &self,
        cx: &mut WireCx,
        a: &Type,
        lb: bool,
        b: &Type,
        rb: bool,
    ) -> WireMeet {
        #[cfg(test)]
        step(&WIRE_STEPS);
        match (a, b) {
            (Type::Bottom, _) | (_, Type::Bottom) => WireMeet::Disjoint,
            (a, b) if !lb && !rb && a.eq_with_defs_in(b, self.env) => WireMeet::Overlap,
            (Type::TVar(_), _) | (_, Type::TVar(_)) => WireMeet::Disjoint,
            (Type::Ref(_), Type::Ref(_)) => match (self.expand(a), self.expand(b)) {
                (Some((_, ba)), Some((_, bb))) => self.wire_meet(cx, &ba, lb, &bb, rb),
                (Some((_, ba)), None) => self.wire_meet(cx, &ba, lb, b, rb),
                (None, Some((_, bb))) => self.wire_meet(cx, a, lb, &bb, rb),
                (None, None) => WireMeet::Disjoint,
            },
            (Type::Ref(_), _) => match self.expand(a) {
                Some((_, ba)) => self.wire_meet(cx, &ba, lb, b, rb),
                None => WireMeet::Disjoint,
            },
            (_, Type::Ref(_)) => match self.expand(b) {
                Some((_, bb)) => self.wire_meet(cx, a, lb, &bb, rb),
                None => WireMeet::Disjoint,
            },
            (Type::Set(ms), _) => self.wire_meet_set(cx, ms, lb, b, rb),
            (_, Type::Set(ms)) => self.wire_meet_set(cx, ms, rb, a, lb).flip(),
            (Type::Rigid(r0), Type::Rigid(r1)) if !lb && !rb && r0.same_rigid(r1) => {
                WireMeet::Overlap
            }
            (Type::Rigid(r), other) => match self.defer_rigid_untagged {
                true => WireMeet::Disjoint,
                false => self.wire_meet_rigid(cx, r, other, rb),
            },
            (other, Type::Rigid(r)) => match self.defer_rigid_untagged {
                true => WireMeet::Disjoint,
                false => self.wire_meet_rigid(cx, r, other, lb).flip(),
            },
            (Type::App(..), Type::App(..))
                if !lb && !rb && self.same(&mut cx.same, a, b) =>
            {
                WireMeet::Overlap
            }
            (Type::App(..), other) => match self.defer_rigid_untagged {
                true => WireMeet::Disjoint,
                false => self.wire_meet_bound_any(cx, true, other, rb),
            },
            (other, Type::App(..)) => match self.defer_rigid_untagged {
                true => WireMeet::Disjoint,
                false => self.wire_meet_bound_any(cx, false, other, lb),
            },
            (Type::Any, other) if lb => self.wire_meet_bound_any(cx, true, other, rb),
            (other, Type::Any) if rb => self.wire_meet_bound_any(cx, false, other, lb),
            (Type::Any, _) | (_, Type::Any) => WireMeet::Overlap,
            (Type::Abstract { id: id0, params: p0 }, Type::Abstract { id: id1, .. }) => {
                let (Some(tag0), Some(tag1)) =
                    (self.abstract_tag(*id0), self.abstract_tag(*id1))
                else {
                    return WireMeet::Disjoint;
                };
                if tag0 != tag1 {
                    return WireMeet::Disjoint;
                }
                let collide = || match (lb, rb) {
                    (true, true) => WireMeet::Collide(Collision::OpenPair),
                    (true, false) | (false, true) => {
                        WireMeet::Collide(Collision::OpenBesideAbstract {
                            tag: tag0.clone(),
                            open_is_left: lb,
                        })
                    }
                    (false, false) => {
                        WireMeet::Collide(Collision::SharedTag(tag0.clone()))
                    }
                };
                if !self.same(&mut cx.same, a, b) {
                    return collide();
                }
                if (lb || rb)
                    && !p0.is_empty()
                    && (0..p0.len()).any(|i| {
                        Type::abstract_bottom_below(self.env, id0, i, &Type::Bottom)
                    })
                {
                    return collide();
                }
                WireMeet::Overlap
            }
            (Type::Tuple(ts0), Type::Tuple(ts1)) => {
                if ts0.len() != ts1.len() {
                    WireMeet::Disjoint
                } else {
                    self.wire_meet_product(cx, ts0.iter().zip(ts1.iter()), lb, rb)
                }
            }
            (Type::Struct(fs0), Type::Struct(fs1)) => {
                if fs0.len() == fs1.len()
                    && fs0.iter().zip(fs1.iter()).all(|((n0, _, _), (n1, _, _))| n0 == n1)
                {
                    self.wire_meet_product(
                        cx,
                        fs0.iter()
                            .zip(fs1.iter())
                            .map(|((_, t0, _), (_, t1, _))| (t0, t1)),
                        lb,
                        rb,
                    )
                } else {
                    WireMeet::Disjoint
                }
            }
            (Type::Variant(n0, ts0, _), Type::Variant(n1, ts1, _)) => {
                if n0 != n1 || ts0.len() != ts1.len() {
                    WireMeet::Disjoint
                } else {
                    self.wire_meet_product(cx, ts0.iter().zip(ts1.iter()), lb, rb)
                }
            }
            (Type::Array(e0), Type::Array(e1)) | (Type::List(e0), Type::List(e1)) => {
                self.wire_meet(cx, e0, lb, e1, rb).container()
            }
            (Type::Map(m0), Type::Map(m1)) => {
                let parts = [(&m0.key, &m1.key), (&m0.value, &m1.value)];
                self.wire_meet_product(cx, parts.into_iter(), lb, rb).container()
            }
            (Type::Error(e0), Type::Error(e1)) => self.wire_meet(cx, e0, lb, e1, rb),
            (Type::Primitive(p0), Type::Primitive(p1)) => {
                if !p0.intersects(*p1) {
                    WireMeet::Disjoint
                } else if lb
                    && rb
                    && (*p0 & *p1).intersects(Typ::Array | Typ::Map | Typ::Error)
                {
                    WireMeet::Collide(Collision::OpenPair)
                } else {
                    WireMeet::Overlap
                }
            }
            (Type::Primitive(p), other) => self
                .wire_meet_prim_container(cx, *p, lb, other, rb)
                .unwrap_or(WireMeet::Disjoint),
            (other, Type::Primitive(p)) => self
                .wire_meet_prim_container(cx, *p, rb, other, lb)
                .map(WireMeet::flip)
                .unwrap_or(WireMeet::Disjoint),
            _ => WireMeet::Disjoint,
        }
    }

    fn check_wire_pair(
        &self,
        cx: &mut WireCx,
        union: &Type,
        (ha, wa): &(Type, Type),
        (hb, wb): &(Type, Type),
    ) -> Result<(), PackRefusal> {
        match self.wire_meet(cx, ha, false, hb, false) {
            WireMeet::Disjoint | WireMeet::Overlap => Ok(()),
            WireMeet::Collide(Collision::SharedTag(tag)) => Err(PackRefusal::SharedTag {
                union: union.clone(),
                tag,
                a: wa.clone(),
                b: wb.clone(),
            }),
            WireMeet::Collide(Collision::OpenBesideAbstract { tag, open_is_left }) => {
                let (rigid, other) = if open_is_left { (wa, wb) } else { (wb, wa) };
                Err(PackRefusal::OpenBesideAbstract {
                    union: union.clone(),
                    rigid: rigid.clone(),
                    other: other.clone(),
                    tag,
                })
            }
            WireMeet::Collide(Collision::OpenPair) => Err(PackRefusal::OpenPair {
                union: union.clone(),
                a: wa.clone(),
                b: wb.clone(),
            }),
        }
    }

    fn pack_walk(&mut self, cx: &mut WireCx, t: &Type) -> Result<(), PackRefusal> {
        #[cfg(test)]
        step(&WALK_STEPS);
        let bare = self.read_by.is_some();
        let fresh = match t {
            Type::TVar(tv) => self.walked.insert_id(tv.cell_addr(), bare),
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Set(_)
            | Type::Variant(..)
            | Type::Error(_)
            | Type::App(..) => self.walked.visit_part(t, bare),
            _ => true,
        };
        if !fresh {
            return Ok(());
        }
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.pack_walk(cx, &s.typ),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.pack_walk(cx, &b),
                None => Ok(()),
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => self.pack_walk(cx, &filled),
                None => self.pack_walk(cx, a),
            },
            Type::Ref(tr) => match self.expand(t) {
                Some((def, body)) => {
                    let params = Type::cow_slice(&tr.params, |p| {
                        p.detach_open_refs(Some(self.env))
                    })
                    .unwrap_or_else(|| tr.params.clone());
                    if !self.seen.insert((
                        Named::Def(def),
                        bare,
                        super::DefSlice::from_filled(params),
                    )) {
                        return Ok(());
                    }
                    self.pack_walk(cx, &body)
                }
                None => Ok(()),
            },
            Type::Set(_) => self.pack_union(cx, t),
            Type::Array(e) | Type::List(e) | Type::Error(e) => self.pack_walk(cx, e),
            Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                ts.iter().try_for_each(|t| self.pack_walk(cx, t))
            }
            Type::Struct(fs) => fs.iter().try_for_each(|(_, t, _)| self.pack_walk(cx, t)),
            Type::Map(m) => {
                self.pack_walk(cx, &m.key)?;
                self.pack_walk(cx, &m.value)
            }
            Type::Abstract { id, params } => {
                let Some(rep) = self.env.abstract_reps.get(id) else {
                    return Ok(());
                };
                let read_by = match (
                    self.env.written_as_representation_type(*id, params),
                    self.env.read_as_representation_type(*id, params),
                ) {
                    (false, false) => return Ok(()),
                    (_, true) => self.read_by.clone(),
                    (true, false) => Some(rep.name.clone()),
                };
                let params_frozen =
                    Type::cow_slice(params, |p| p.detach_open_refs(Some(self.env)))
                        .unwrap_or_else(|| params.clone());
                if !self.seen.insert((
                    Named::Abstract(*id),
                    read_by.is_some(),
                    super::DefSlice::from_filled(params_frozen),
                )) {
                    return Ok(());
                }
                let body = rep.instantiate_with(params);
                let outer = std::mem::replace(&mut self.read_by, read_by);
                let r = self.pack_walk(cx, &body);
                self.read_by = outer;
                r
            }
            Type::Primitive(_)
            | Type::Any
            | Type::Bottom
            | Type::Fn(_)
            | Type::ByRef(..)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => Ok(()),
        })
    }

    /// In bare-abstract mode (`self.read_by.is_some()`), inner abstract values
    /// carry no wire tag and are read via `CastInput::Data`; refuse only union
    /// members whose bare wire representations can collide.
    fn bare_meet(
        &self,
        cx: &mut WireCx,
        a: &Type,
        lb: bool,
        b: &Type,
        rb: bool,
        mode: BareMode,
    ) -> BareMeet {
        crate::stack::ensure_sufficient(|| {
            match a {
                Type::Settled(s) => return self.bare_meet(cx, &s.typ, lb, b, rb, mode),
                Type::TVar(tv) if let Some(x) = tv.binding() => {
                    return self.bare_meet(cx, &x, lb, b, rb, mode);
                }
                Type::App(c, x) if let Some(f) = Type::app_filled(c, x) => {
                    return self.bare_meet(cx, &f, lb, b, rb, mode);
                }
                _ => (),
            }
            match b {
                Type::Settled(s) => return self.bare_meet(cx, a, lb, &s.typ, rb, mode),
                Type::TVar(tv) if let Some(x) = tv.binding() => {
                    return self.bare_meet(cx, a, lb, &x, rb, mode);
                }
                Type::App(c, x) if let Some(f) = Type::app_filled(c, x) => {
                    return self.bare_meet(cx, a, lb, &f, rb, mode);
                }
                _ => (),
            }
            let key = self
                .wire_key(a)
                .and_then(|ka| self.wire_key(b).map(|kb| (ka, lb, kb, rb, mode)));
            let Some(k) = key else {
                return self.bare_meet_inner(cx, a, lb, b, rb, mode);
            };
            if let Some(meet) = cx.bare_meets.read(&k) {
                return meet;
            }
            cx.pin_if_part(&k.0, a);
            cx.pin_if_part(&k.2, b);
            let least = match (&k.0, &k.2) {
                (WireKey::Rigid(_), WireKey::Rigid(_)) => BareMeet::Collide,
                (WireKey::Rigid(_), _) => self.bare_meet_any(cx, b, rb),
                (_, WireKey::Rigid(_)) => self.bare_meet_any(cx, a, lb),
                _ => BareMeet::Overlap,
            };
            cx.bare_meets.enter(&k, least);
            let res = self.bare_meet_inner(cx, a, lb, b, rb, mode);
            cx.bare_meets.leave(k, res);
            res
        })
    }

    // CR claude for claude: [structure/medium] The walk for bare abstracts is about 890
    // lines beside the 330 of `wire_meet` and repeats it arm by arm, where (D107) chose
    // this for being less code. (rev1230-08) and (rev1230-09) are both arms where the
    // two differ. Give `wire_meet` a mode that takes an abstract as its representation.
    // Much of the rest, `BareMode::Convert` and the map, bytes and struct conversions,
    // follows one habit of the reader: a part of a marked composite is judged
    // `Form::Held`, which refuses a bare abstract, so the cast falls to converting. If
    // `in_own_class` took an abstract's representation there, none of it would be
    // needed. Neither was tried. (rev1230-20)
    fn bare_meet_any(
        &self,
        cx: &mut WireCx,
        other: &Type,
        other_is_bound: bool,
    ) -> BareMeet {
        match self.find_abstract_or_open(cx, other, other_is_bound) {
            FoundAbs::None => BareMeet::Overlap,
            FoundAbs::Tag(_) | FoundAbs::Open => BareMeet::Collide,
        }
    }

    // CR claude for claude: [bug/high] `PackData` now refuses an optional field of a
    // type that writes itself. With `Day` written as text by its own `to_value` and
    // `User = Abstract<{joined: [Day, null], name: string}>` reading through
    // `from_value`, packing a `User` says `null and Day in [null, Day] collide`.
    // 381c57248 packs and reads both values back, and json accepts the type: json.md
    // allows an abstract beside `null`. A `to_value` counts as `Any` here, and `Any`
    // meets `null`. Take `null` beside such a type as apart. Tried: the probe
    // round-trips. Keep refusing `[AOpt, null]` where `AOpt = Abstract<[i64, null]>`,
    // which really misreads. probe:
    // design/review-2026-12-26/repro/rev1230-09-pack-optional-to-value-refused.gx
    // (rev1230-09)
    fn bare_meet_abstract(
        &self,
        cx: &mut WireCx,
        id: AbstractId,
        params: &TypSlice<Type>,
        ab: bool,
        other: &Type,
        ob: bool,
        mode: BareMode,
    ) -> BareMeet {
        let Some(rep) = self.env.abstract_reps.get(&id) else {
            return BareMeet::Disjoint;
        };
        if !self.env.written_as_representation_type(id, params) {
            return self.bare_meet(cx, &Type::Any, true, other, ob, mode).as_collide();
        }
        let body = rep.instantiate_with(params);
        let next_mode = if !self.env.read_as_representation_type(id, params) {
            BareMode::Convert
        } else if mode == BareMode::OwnClass {
            BareMode::InAbstract
        } else {
            mode
        };
        self.bare_meet(cx, &body, ab, other, ob, next_mode).as_collide()
    }

    fn bare_meet_rigid(
        &self,
        cx: &mut WireCx,
        r: &RigidRef,
        other: &Type,
        rb: bool,
        mode: BareMode,
    ) -> BareMeet {
        if r.bounds().iter().any(|b| matches!(b, Type::Bound(Bound::NoError))) {
            match other {
                Type::Error(_) => return BareMeet::Disjoint,
                Type::Primitive(p) if (*p & !Typ::Error).is_empty() => {
                    return BareMeet::Disjoint;
                }
                _ => (),
            }
        }
        let mut best: Option<BareMeet> = None;
        let mut has_type_bound = false;
        for b in r.bounds().iter() {
            if b.is_predicate() || b.is_trait_ref(self.env) || matches!(b, Type::Any) {
                continue;
            }
            has_type_bound = true;
            match self.bare_meet(cx, b, true, other, rb, mode) {
                BareMeet::Disjoint => return BareMeet::Disjoint,
                BareMeet::Overlap => best = Some(BareMeet::Overlap),
                BareMeet::Collide => {
                    if best.is_none() {
                        best = Some(BareMeet::Collide);
                    }
                }
            }
        }
        match best {
            Some(m) => m,
            None if !has_type_bound => {
                self.bare_meet(cx, &Type::Any, true, other, rb, mode)
            }
            None => unreachable!(),
        }
    }

    fn bare_meet_set(
        &self,
        cx: &mut WireCx,
        ms: &[Type],
        lb: bool,
        other: &Type,
        rb: bool,
        mode: BareMode,
    ) -> BareMeet {
        let mut acc = BareMeet::Disjoint;
        for m in ms.iter() {
            let r = self.bare_meet(cx, m, lb, other, rb, mode);
            acc = acc.or(r);
            if acc == BareMeet::Collide {
                return BareMeet::Collide;
            }
        }
        acc
    }

    fn bare_meet_product<'b>(
        &self,
        cx: &mut WireCx,
        parts: impl Iterator<Item = (&'b Type, &'b Type)>,
        lb: bool,
        rb: bool,
        mode: BareMode,
    ) -> BareMeet {
        let mut acc = BareMeet::Overlap;
        for (x, y) in parts {
            let m = self.bare_meet(cx, x, lb, y, rb, mode);
            acc = acc.product(m);
            if acc == BareMeet::Disjoint {
                return BareMeet::Disjoint;
            }
        }
        acc
    }

    fn admits_null(&self, t: &Type, seen: &mut AHashSet<(Named, DefSlice)>) -> bool {
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.admits_null(&s.typ, seen),
            Type::TVar(tv) => tv.binding().is_none_or(|b| self.admits_null(&b, seen)),
            Type::App(c, a) => {
                Type::app_filled(c, a).is_none_or(|f| self.admits_null(&f, seen))
            }
            Type::Ref(tr) => match self.expand(t) {
                Some((def, body)) => {
                    let app = (Named::Def(def), DefSlice::resolve(&tr.params, self.env));
                    seen.insert(app) && self.admits_null(&body, seen)
                }
                None => false,
            },
            Type::Set(ms) => ms.iter().any(|m| self.admits_null(m, seen)),
            Type::Primitive(p) => p.contains(Typ::Null),
            Type::Any => true,
            Type::Rigid(r) => {
                let mut ok = true;
                for b in r.bounds().iter() {
                    if b.is_predicate()
                        || b.is_trait_ref(self.env)
                        || matches!(b, Type::Any)
                    {
                        continue;
                    }
                    if !self.admits_null(b, seen) {
                        ok = false;
                        break;
                    }
                }
                ok
            }
            Type::Abstract { id, params } => {
                let Some(rep) = self.env.abstract_reps.get(id) else {
                    return false;
                };
                if !self.env.read_as_representation_type(*id, params) {
                    return true;
                }
                let app = (Named::Abstract(*id), DefSlice::resolve(params, self.env));
                seen.insert(app) && self.admits_null(&rep.instantiate_with(params), seen)
            }
            _ => false,
        })
    }

    fn bare_meet_array_pair(
        &self,
        cx: &mut WireCx,
        elem: &Type,
        eb: bool,
        first: &Type,
        second: &Type,
        fb: bool,
        mode: BareMode,
        unmarked_only: bool,
        seen: &mut AHashSet<(Named, DefSlice)>,
    ) -> BareMeet {
        crate::stack::ensure_sufficient(|| match elem {
            Type::Settled(s) => self.bare_meet_array_pair(
                cx,
                &s.typ,
                eb,
                first,
                second,
                fb,
                mode,
                unmarked_only,
                seen,
            ),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.bare_meet_array_pair(
                    cx,
                    &b,
                    eb,
                    first,
                    second,
                    fb,
                    mode,
                    unmarked_only,
                    seen,
                ),
                None => BareMeet::Disjoint,
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(f) => self.bare_meet_array_pair(
                    cx,
                    &f,
                    eb,
                    first,
                    second,
                    fb,
                    mode,
                    unmarked_only,
                    seen,
                ),
                None if self.defer_rigid_untagged => BareMeet::Disjoint,
                None => self
                    .bare_meet_any(cx, first, fb)
                    .product(self.bare_meet_any(cx, second, fb)),
            },
            Type::Ref(tr) => match self.expand(elem) {
                Some((def, body)) => {
                    let app = (Named::Def(def), DefSlice::resolve(&tr.params, self.env));
                    if !seen.insert(app.clone()) {
                        return BareMeet::Overlap;
                    }
                    let r = self.bare_meet_array_pair(
                        cx,
                        &body,
                        eb,
                        first,
                        second,
                        fb,
                        mode,
                        unmarked_only,
                        seen,
                    );
                    seen.remove(&app);
                    r
                }
                None => BareMeet::Disjoint,
            },
            Type::Set(ms) => {
                let mut acc = BareMeet::Disjoint;
                for m in ms.iter() {
                    acc = acc.or(self.bare_meet_array_pair(
                        cx,
                        m,
                        eb,
                        first,
                        second,
                        fb,
                        mode,
                        unmarked_only,
                        seen,
                    ));
                    if acc == BareMeet::Collide {
                        return BareMeet::Collide;
                    }
                }
                acc
            }
            Type::Abstract { id, params } => {
                let Some(rep) = self.env.abstract_reps.get(id) else {
                    return BareMeet::Disjoint;
                };
                if !self.env.written_as_representation_type(*id, params) {
                    return self
                        .bare_meet(cx, &Type::Any, true, first, fb, mode)
                        .product(self.bare_meet(cx, &Type::Any, true, second, fb, mode))
                        .as_collide();
                }
                let app = (Named::Abstract(*id), DefSlice::resolve(params, self.env));
                if !seen.insert(app.clone()) {
                    return BareMeet::Collide;
                }
                let next_mode = if !self.env.read_as_representation_type(*id, params) {
                    BareMode::Convert
                } else if mode == BareMode::OwnClass {
                    BareMode::InAbstract
                } else {
                    mode
                };
                let r = self
                    .bare_meet_array_pair(
                        cx,
                        &rep.instantiate_with(params),
                        eb,
                        first,
                        second,
                        fb,
                        next_mode,
                        unmarked_only,
                        seen,
                    )
                    .as_collide();
                seen.remove(&app);
                r
            }
            Type::Array(inner) => self
                .bare_meet(cx, inner, eb, first, fb, mode)
                .product(self.bare_meet(cx, inner, eb, second, fb, mode)),
            Type::Tuple(ts) if !unmarked_only && ts.len() == 2 => self
                .bare_meet(cx, &ts[0], eb, first, fb, mode)
                .product(self.bare_meet(cx, &ts[1], eb, second, fb, mode)),
            Type::Primitive(p) if p.contains(Typ::Array) => self
                .bare_meet(cx, &Type::Any, true, first, fb, mode)
                .product(self.bare_meet(cx, &Type::Any, true, second, fb, mode)),
            Type::Any => self
                .bare_meet(cx, &Type::Any, eb, first, fb, mode)
                .product(self.bare_meet(cx, &Type::Any, eb, second, fb, mode)),
            Type::Rigid(r) if !self.defer_rigid_untagged => {
                let mut best: Option<BareMeet> = None;
                let mut has_type_bound = false;
                for b in r.bounds().iter() {
                    if b.is_predicate()
                        || b.is_trait_ref(self.env)
                        || matches!(b, Type::Any)
                    {
                        continue;
                    }
                    has_type_bound = true;
                    match self.bare_meet_array_pair(
                        cx,
                        b,
                        true,
                        first,
                        second,
                        fb,
                        mode,
                        unmarked_only,
                        seen,
                    ) {
                        BareMeet::Disjoint => return BareMeet::Disjoint,
                        BareMeet::Overlap => best = Some(BareMeet::Overlap),
                        BareMeet::Collide => {
                            if best.is_none() {
                                best = Some(BareMeet::Collide);
                            }
                        }
                    }
                }
                match best {
                    Some(m) => m,
                    None if !has_type_bound => self
                        .bare_meet(cx, &Type::Any, true, first, fb, mode)
                        .product(self.bare_meet(cx, &Type::Any, true, second, fb, mode)),
                    None => unreachable!(),
                }
            }
            _ => BareMeet::Disjoint,
        })
    }

    fn bare_meet_array_struct(
        &self,
        cx: &mut WireCx,
        elem: &Type,
        eb: bool,
        fs: &[(ArcStr, Type, WrittenAt)],
        sb: bool,
        mode: BareMode,
    ) -> BareMeet {
        let str_t = Type::Primitive(Typ::String.into());
        let mut req_acc = BareMeet::Overlap;
        let mut any_req = false;
        let mut opt_acc = BareMeet::Disjoint;
        let mut seen: LPooled<AHashSet<(Named, DefSlice)>> = LPooled::take();
        for (_, ft, _) in fs.iter() {
            seen.clear();
            let nullable = self.admits_null(ft, &mut seen);
            seen.clear();
            let m = self.bare_meet_array_pair(
                cx, elem, eb, &str_t, ft, sb, mode, true, &mut seen,
            );
            if nullable {
                opt_acc = opt_acc.or(m);
            } else {
                any_req = true;
                req_acc = req_acc.product(m);
                if req_acc == BareMeet::Disjoint {
                    return BareMeet::Disjoint;
                }
            }
        }
        if any_req {
            req_acc.or(opt_acc)
        } else if mode == BareMode::Convert {
            opt_acc.or(BareMeet::Overlap)
        } else {
            opt_acc
        }
    }

    fn bare_meet_prims(
        p0: BitFlags<Typ>,
        lb: bool,
        p1: BitFlags<Typ>,
        rb: bool,
        mode: BareMode,
    ) -> BareMeet {
        let overlaps = p0.intersects(p1)
            || (p0.intersects(Typ::number()) && p1.intersects(Typ::number()));
        let meets = overlaps
            || (mode == BareMode::Convert && {
                let str_converts = Typ::number()
                    | Typ::Bool
                    | Typ::DateTime
                    | Typ::Duration
                    | Typ::Bytes;
                let num_converts = Typ::Bool | Typ::DateTime | Typ::Duration;
                let arr_converts = Typ::Bytes | Typ::Map;
                (p0.contains(Typ::String) && p1.intersects(str_converts))
                    || (p1.contains(Typ::String) && p0.intersects(str_converts))
                    || (p0.intersects(Typ::number()) && p1.intersects(num_converts))
                    || (p1.intersects(Typ::number()) && p0.intersects(num_converts))
                    || (p0.contains(Typ::Array) && p1.intersects(arr_converts))
                    || (p1.contains(Typ::Array) && p0.intersects(arr_converts))
            });
        if !meets {
            BareMeet::Disjoint
        } else if lb && rb && (p0 & p1).intersects(Typ::Array | Typ::Map | Typ::Error) {
            BareMeet::Collide
        } else {
            BareMeet::Overlap
        }
    }

    fn bare_meet_prim_other(
        &self,
        cx: &mut WireCx,
        p: BitFlags<Typ>,
        pb: bool,
        other: &Type,
        ob: bool,
        mode: BareMode,
    ) -> BareMeet {
        let mut acc = BareMeet::Disjoint;
        if p.contains(Typ::String)
            && matches!(other, Type::Variant(_, ts, _) if ts.is_empty())
        {
            acc = acc.or(BareMeet::Overlap);
        }
        if p.contains(Typ::Array) {
            let any = Type::Any;
            let m = match other {
                Type::Array(e) | Type::List(e) => {
                    self.bare_meet(cx, &any, true, e, ob, mode).container()
                }
                Type::Tuple(ts) => self.bare_meet_product(
                    cx,
                    ts.iter().map(|t| (&any, t)),
                    true,
                    ob,
                    mode,
                ),
                Type::Struct(fs) => self.bare_meet_product(
                    cx,
                    fs.iter().map(|(_, ft, _)| (&any, ft)),
                    true,
                    ob,
                    mode,
                ),
                Type::Variant(_, ts, _) if !ts.is_empty() => self.bare_meet_product(
                    cx,
                    ts.iter().map(|t| (&any, t)),
                    true,
                    ob,
                    mode,
                ),
                Type::Map(m) if mode == BareMode::Convert => self
                    .bare_meet(cx, &any, true, &m.key, ob, mode)
                    .product(self.bare_meet(cx, &any, true, &m.value, ob, mode))
                    .container(),
                _ => BareMeet::Disjoint,
            };
            acc = acc.or(m);
        }
        if p.contains(Typ::Bytes)
            && mode == BareMode::Convert
            && let Type::Array(e) = other
        {
            let nums = Type::Primitive(Typ::number());
            acc = acc
                .or(self.bare_meet(cx, &nums, pb, e, ob, BareMode::Convert).container());
        }
        if p.contains(Typ::Map) {
            let m = match other {
                Type::Map(m) => self
                    .bare_meet(cx, &Type::Any, true, &m.key, ob, mode)
                    .product(self.bare_meet(cx, &Type::Any, true, &m.value, ob, mode))
                    .container(),
                Type::Array(e) if mode == BareMode::Convert => {
                    let mut seen: LPooled<AHashSet<(Named, DefSlice)>> = LPooled::take();
                    self.bare_meet_array_pair(
                        cx,
                        e,
                        ob,
                        &Type::Any,
                        &Type::Any,
                        true,
                        mode,
                        false,
                        &mut seen,
                    )
                    .container()
                }
                _ => BareMeet::Disjoint,
            };
            acc = acc.or(m);
        }
        if p.contains(Typ::Error)
            && let Type::Error(e) = other
        {
            acc = acc.or(self.bare_meet(cx, &Type::Any, true, e, ob, mode));
        }
        acc
    }

    fn bare_meet_structs(
        &self,
        cx: &mut WireCx,
        a: &Type,
        fs0: &[(ArcStr, Type, WrittenAt)],
        lb: bool,
        b: &Type,
        fs1: &[(ArcStr, Type, WrittenAt)],
        rb: bool,
        mode: BareMode,
    ) -> BareMeet {
        let has_abs = mode != BareMode::OwnClass
            || !matches!(self.find_abstract_or_open(cx, a, lb), FoundAbs::None)
            || !matches!(self.find_abstract_or_open(cx, b, rb), FoundAbs::None);
        let next = if has_abs { BareMode::Convert } else { mode };
        let same_names = fs0.len() == fs1.len()
            && fs0.iter().zip(fs1.iter()).all(|((n0, _, _), (n1, _, _))| n0 == n1);
        if same_names {
            let m = self.bare_meet_product(
                cx,
                fs0.iter().zip(fs1.iter()).map(|((_, t0, _), (_, t1, _))| (t0, t1)),
                lb,
                rb,
                next,
            );
            return if has_abs { m.as_collide() } else { m };
        }
        if next != BareMode::Convert {
            return BareMeet::Disjoint;
        }
        let mut check_subset = |sub: &[(ArcStr, Type, WrittenAt)],
                                sup: &[(ArcStr, Type, WrittenAt)],
                                sub_is_left: bool| {
            let mut acc = BareMeet::Overlap;
            let mut j = 0usize;
            let mut seen: LPooled<AHashSet<(Named, DefSlice)>> = LPooled::take();
            for (sn, st, _) in sup.iter() {
                if j < sub.len() && sub[j].0 == *sn {
                    let (x, y) =
                        if sub_is_left { (&sub[j].1, st) } else { (st, &sub[j].1) };
                    acc =
                        acc.product(self.bare_meet(cx, x, lb, y, rb, BareMode::Convert));
                    if acc == BareMeet::Disjoint {
                        return BareMeet::Disjoint;
                    }
                    j += 1;
                } else {
                    seen.clear();
                    if !self.admits_null(st, &mut seen) {
                        return BareMeet::Disjoint;
                    }
                }
            }
            if j != sub.len() {
                return BareMeet::Disjoint;
            }
            if has_abs { acc.as_collide() } else { acc }
        };
        let m = check_subset(fs0, fs1, true);
        if m == BareMeet::Collide {
            return BareMeet::Collide;
        }
        m.or(check_subset(fs1, fs0, false))
    }

    // CR claude for claude: [bug/high] `PackData` now accepts unions that read back as
    // another member. A type with its own `from_value` over `[List<Port>, Array<Port>]`
    // writes a list and reads an array; over `[Array<Port>, (Port, Port)]` an array of
    // two reads as the pair; over `[Map<string, State>, Array<(string, State)>]` a map
    // reads as an array of pairs. 381c57248 refuses all three. Of 7,200 random unions
    // 77 are accepted and misread. The arms that pair an array with a list, tuple,
    // struct, payload variant or map keep `Overlap` where the elements are the same
    // type, and only `Collide` refuses. Any meeting there is a collision: take it
    // `as_collide()`. Tried: the probes are refused. ``[Array<f64>, (f64, f64),
    // `Named(Port)]`` misreads too, since `pack_union` passes over a pair with no
    // abstract in it; under (D107) those two members can meet, so they should be
    // refused as well. probe:
    // design/review-2026-12-26/repro/rev1230-08-pack-list-becomes-array.gx,
    // rev1230-08-pack-array-becomes-tuple.gx,
    // rev1230-08-pack-array-becomes-tuple-no-abstract.gx (rev1230-08)
    fn bare_meet_inner(
        &self,
        cx: &mut WireCx,
        a: &Type,
        lb: bool,
        b: &Type,
        rb: bool,
        mode: BareMode,
    ) -> BareMeet {
        #[cfg(test)]
        step(&WIRE_STEPS);
        match (a, b) {
            (Type::Bottom, _) | (_, Type::Bottom) => BareMeet::Disjoint,
            (a, b) if !lb && !rb && self.same(&mut cx.same, a, b) => BareMeet::Overlap,
            (Type::TVar(_), _) | (_, Type::TVar(_)) => BareMeet::Disjoint,
            (Type::Ref(_), Type::Ref(_)) => match (self.expand(a), self.expand(b)) {
                (Some((_, ba)), Some((_, bb))) => {
                    self.bare_meet(cx, &ba, lb, &bb, rb, mode)
                }
                (Some((_, ba)), None) => self.bare_meet(cx, &ba, lb, b, rb, mode),
                (None, Some((_, bb))) => self.bare_meet(cx, a, lb, &bb, rb, mode),
                (None, None) => BareMeet::Disjoint,
            },
            (Type::Ref(_), _) => match self.expand(a) {
                Some((_, ba)) => self.bare_meet(cx, &ba, lb, b, rb, mode),
                None => BareMeet::Disjoint,
            },
            (_, Type::Ref(_)) => match self.expand(b) {
                Some((_, bb)) => self.bare_meet(cx, a, lb, &bb, rb, mode),
                None => BareMeet::Disjoint,
            },
            (Type::Set(ms), _) => self.bare_meet_set(cx, ms, lb, b, rb, mode),
            (_, Type::Set(ms)) => self.bare_meet_set(cx, ms, rb, a, lb, mode),
            (Type::Abstract { id, params }, other) => {
                self.bare_meet_abstract(cx, *id, params, lb, other, rb, mode)
            }
            (other, Type::Abstract { id, params }) => {
                self.bare_meet_abstract(cx, *id, params, rb, other, lb, mode)
            }
            (Type::Rigid(r0), Type::Rigid(r1)) if !lb && !rb && r0.same_rigid(r1) => {
                BareMeet::Overlap
            }
            (Type::Rigid(r), other) => match self.defer_rigid_untagged {
                true => BareMeet::Disjoint,
                false => self.bare_meet_rigid(cx, r, other, rb, mode),
            },
            (other, Type::Rigid(r)) => match self.defer_rigid_untagged {
                true => BareMeet::Disjoint,
                false => self.bare_meet_rigid(cx, r, other, lb, mode),
            },
            (Type::App(..), Type::App(..))
                if !lb && !rb && self.same(&mut cx.same, a, b) =>
            {
                BareMeet::Overlap
            }
            (Type::App(..), other) => match self.defer_rigid_untagged {
                true => BareMeet::Disjoint,
                false => self.bare_meet_any(cx, other, rb),
            },
            (other, Type::App(..)) => match self.defer_rigid_untagged {
                true => BareMeet::Disjoint,
                false => self.bare_meet_any(cx, other, lb),
            },
            (Type::Any, other) => self.bare_meet_any(cx, other, rb),
            (other, Type::Any) => self.bare_meet_any(cx, other, lb),
            (Type::Tuple(ts0), Type::Tuple(ts1)) => {
                if ts0.len() != ts1.len() {
                    BareMeet::Disjoint
                } else {
                    let has_abs = mode != BareMode::OwnClass
                        || !matches!(
                            self.find_abstract_or_open(cx, a, lb),
                            FoundAbs::None
                        )
                        || !matches!(
                            self.find_abstract_or_open(cx, b, rb),
                            FoundAbs::None
                        );
                    let next = if has_abs { BareMode::Convert } else { mode };
                    let m = self.bare_meet_product(
                        cx,
                        ts0.iter().zip(ts1.iter()),
                        lb,
                        rb,
                        next,
                    );
                    if has_abs { m.as_collide() } else { m }
                }
            }
            (Type::Struct(fs0), Type::Struct(fs1)) => {
                self.bare_meet_structs(cx, a, fs0, lb, b, fs1, rb, mode)
            }
            (Type::Variant(n0, ts0, _), Type::Variant(n1, ts1, _)) => {
                if n0 != n1 || ts0.len() != ts1.len() {
                    BareMeet::Disjoint
                } else {
                    let has_abs = mode != BareMode::OwnClass
                        || !matches!(
                            self.find_abstract_or_open(cx, a, lb),
                            FoundAbs::None
                        )
                        || !matches!(
                            self.find_abstract_or_open(cx, b, rb),
                            FoundAbs::None
                        );
                    let next = if has_abs { BareMode::Convert } else { mode };
                    let m = self.bare_meet_product(
                        cx,
                        ts0.iter().zip(ts1.iter()),
                        lb,
                        rb,
                        next,
                    );
                    if has_abs { m.as_collide() } else { m }
                }
            }
            (Type::List(e0), Type::List(e1)) => {
                let has_abs = mode != BareMode::OwnClass
                    || !matches!(self.find_abstract_or_open(cx, a, lb), FoundAbs::None)
                    || !matches!(self.find_abstract_or_open(cx, b, rb), FoundAbs::None);
                let next = if has_abs { BareMode::Convert } else { mode };
                self.bare_meet(cx, e0, lb, e1, rb, next).container()
            }
            (Type::Array(e0), Type::Array(e1)) => {
                self.bare_meet(cx, e0, lb, e1, rb, mode).container()
            }
            (Type::Array(e0), Type::List(e1)) => {
                let list_abs = mode != BareMode::OwnClass
                    || !matches!(self.find_abstract_or_open(cx, b, rb), FoundAbs::None);
                let next = if list_abs { BareMode::Convert } else { mode };
                self.bare_meet(cx, e0, lb, e1, rb, next).container()
            }
            (Type::List(e0), Type::Array(e1)) => {
                let list_abs = mode != BareMode::OwnClass
                    || !matches!(self.find_abstract_or_open(cx, a, lb), FoundAbs::None);
                let next = if list_abs { BareMode::Convert } else { mode };
                self.bare_meet(cx, e0, lb, e1, rb, next).container()
            }
            (Type::Array(e), Type::Tuple(ts)) => {
                self.bare_meet_product(cx, ts.iter().map(|t| (&**e, t)), lb, rb, mode)
            }
            (Type::Tuple(ts), Type::Array(e)) => {
                self.bare_meet_product(cx, ts.iter().map(|t| (t, &**e)), lb, rb, mode)
            }
            (Type::Array(e), Type::Variant(_, ts, _)) if !ts.is_empty() => {
                let str_t = Type::Primitive(Typ::String.into());
                let m0 = self.bare_meet(cx, e, lb, &str_t, false, mode);
                if m0 == BareMeet::Disjoint {
                    BareMeet::Disjoint
                } else {
                    m0.product(self.bare_meet_product(
                        cx,
                        ts.iter().map(|t| (&**e, t)),
                        lb,
                        rb,
                        mode,
                    ))
                }
            }
            (Type::Variant(_, ts, _), Type::Array(e)) if !ts.is_empty() => {
                let str_t = Type::Primitive(Typ::String.into());
                let m0 = self.bare_meet(cx, &str_t, false, e, rb, mode);
                if m0 == BareMeet::Disjoint {
                    BareMeet::Disjoint
                } else {
                    m0.product(self.bare_meet_product(
                        cx,
                        ts.iter().map(|t| (t, &**e)),
                        lb,
                        rb,
                        mode,
                    ))
                }
            }
            (Type::Array(e), Type::Struct(fs)) => {
                self.bare_meet_array_struct(cx, e, lb, fs, rb, mode)
            }
            (Type::Struct(fs), Type::Array(e)) => {
                self.bare_meet_array_struct(cx, e, rb, fs, lb, mode)
            }
            (Type::Map(m0), Type::Map(m1)) => self
                .bare_meet(cx, &m0.key, lb, &m1.key, rb, mode)
                .product(self.bare_meet(cx, &m0.value, lb, &m1.value, rb, mode))
                .container(),
            (Type::Array(e), Type::Map(m)) if mode == BareMode::Convert => {
                let mut seen: LPooled<AHashSet<(Named, DefSlice)>> = LPooled::take();
                self.bare_meet_array_pair(
                    cx, e, lb, &m.key, &m.value, rb, mode, false, &mut seen,
                )
                .container()
            }
            (Type::Map(m), Type::Array(e)) if mode == BareMode::Convert => {
                let mut seen: LPooled<AHashSet<(Named, DefSlice)>> = LPooled::take();
                self.bare_meet_array_pair(
                    cx, e, rb, &m.key, &m.value, lb, mode, false, &mut seen,
                )
                .container()
            }
            (Type::Error(e0), Type::Error(e1)) => {
                self.bare_meet(cx, e0, lb, e1, rb, mode)
            }
            (Type::Primitive(p0), Type::Primitive(p1)) => {
                Self::bare_meet_prims(*p0, lb, *p1, rb, mode)
            }
            (Type::Primitive(p), other) => {
                self.bare_meet_prim_other(cx, *p, lb, other, rb, mode)
            }
            (other, Type::Primitive(p)) => {
                self.bare_meet_prim_other(cx, *p, rb, other, lb, mode)
            }
            _ => BareMeet::Disjoint,
        }
    }

    fn pack_union(&mut self, cx: &mut WireCx, t: &Type) -> Result<(), PackRefusal> {
        let mut members: SmallVec<[(Type, Type); 8]> = SmallVec::new();
        let mut seen_refs: LPooled<AHashSet<(TypeDefId, DefSlice)>> = LPooled::take();
        let mut seen_sets = PinnedNodeSet::new();
        self.pack_members(t, &mut members, &mut seen_refs, &mut seen_sets);

        if let Some(read_by) = self.read_by.clone() {
            let has_abs: SmallVec<[bool; 8]> = members
                .iter()
                .map(|(head, _)| {
                    (!self.defer_rigid_untagged
                        || !matches!(head, Type::Rigid(_) | Type::App(..)))
                        && !matches!(
                            self.find_abstract_or_open(cx, head, false),
                            FoundAbs::None
                        )
                })
                .collect();
            for i in 0..members.len() {
                if self.defer_rigid_untagged
                    && matches!(members[i].0, Type::Rigid(_) | Type::App(..))
                {
                    continue;
                }
                for j in i + 1..members.len() {
                    if !has_abs[i] && !has_abs[j] {
                        continue;
                    }
                    if self.defer_rigid_untagged
                        && matches!(members[j].0, Type::Rigid(_) | Type::App(..))
                    {
                        continue;
                    }
                    if self.bare_meet(
                        cx,
                        &members[i].0,
                        false,
                        &members[j].0,
                        false,
                        BareMode::OwnClass,
                    ) == BareMeet::Collide
                    {
                        return Err(PackRefusal::BareAbstract {
                            union: t.clone(),
                            a: members[i].1.clone(),
                            b: members[j].1.clone(),
                            read_by,
                        });
                    }
                }
            }
            return members
                .iter()
                .try_for_each(|(_, written)| self.pack_walk(cx, written));
        }

        let mut bucket_idx: LPooled<AHashMap<WireBucket, usize>> = LPooled::take();
        let mut buckets: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
        let mut candidates: SmallVec<[usize; 8]> = SmallVec::new();
        let mut opens: SmallVec<[usize; 4]> = SmallVec::new();

        for (idx, (head, _)) in members.iter().enumerate() {
            match head {
                Type::Rigid(_) | Type::App(..) => {
                    if !self.defer_rigid_untagged {
                        opens.push(idx);
                    }
                }
                _ => {
                    let Some(bucket) = self.wire_bucket(head) else { continue };
                    if matches!(
                        self.find_abstract_or_open(cx, head, false),
                        FoundAbs::None
                    ) {
                        continue;
                    }
                    let slot = *bucket_idx.entry(bucket).or_insert_with(|| {
                        let i = buckets.len();
                        buckets.push(SmallVec::new());
                        i
                    });
                    buckets[slot].push(idx);
                    candidates.push(idx);
                }
            }
        }

        for indices in buckets.iter() {
            if indices.len() < 2 {
                continue;
            }
            for (pos, &i) in indices.iter().enumerate() {
                for &j in &indices[pos + 1..] {
                    self.check_wire_pair(cx, t, &members[i], &members[j])?;
                }
            }
        }

        if !self.defer_rigid_untagged && !opens.is_empty() {
            for (pos, &i) in opens.iter().enumerate() {
                for &j in &candidates {
                    self.check_wire_pair(cx, t, &members[i], &members[j])?;
                }
                for &j in &opens[pos + 1..] {
                    self.check_wire_pair(cx, t, &members[i], &members[j])?;
                }
            }
        }

        members.iter().try_for_each(|(_, written)| self.pack_walk(cx, written))
    }

    /// An abstract type: its representation where its `Cast`
    /// implementation reads or writes it as that, in the data its
    /// `from_value` reads where it writes one; a `Transparent`'s
    /// parameter, which must be an abstract type.
    fn abstract_type(
        &mut self,
        t: &Type,
        id: AbstractId,
        params: &TypSlice<Type>,
    ) -> Result<(), TextRefusal> {
        let Some(rep) = self.env.abstract_reps.get(&id) else { return Ok(()) };
        let body = rep.instantiate_with(params);
        let read_by = if id == AbstractId::transparent() {
            match self.head(&body) {
                Some(h) if !matches!(h, Type::Abstract { .. }) => {
                    return Err(TextRefusal::Transparent(t.clone()));
                }
                _ => self.read_by.clone(),
            }
        } else {
            match (
                self.env.written_as_representation_type(id, params),
                self.env.read_as_representation_type(id, params),
            ) {
                (false, false) => return Ok(()),
                (_, true) => self.read_by.clone(),
                (true, false) => Some(rep.name.clone()),
            }
        };
        self.named(Named::Abstract(id), read_by, params, body)
    }

    /// The members of the union `t` past every union and name in them,
    /// each its constructor beside the type written; an open variable is
    /// its own constructor. An error is no member: no data reads into one,
    /// though `errors` (when given) records each error payload so the caller
    /// can check it for shared-tag abstract unions.
    /// `seen` holds the names expanded, each once.
    fn members(
        &self,
        t: &Type,
        out: &mut SmallVec<[(Type, Type); 8]>,
        seen: &mut Vec<Type>,
        mut errors: Option<&mut SmallVec<[Type; 2]>>,
    ) {
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.members(&s.typ, out, seen, errors),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.members(&b, out, seen, errors),
                None => out.push((t.clone(), t.clone())),
            },
            Type::Set(ms) => {
                ms.iter().for_each(|m| self.members(m, out, seen, errors.as_deref_mut()))
            }
            Type::Primitive(p) => (*p & !Typ::Error)
                .iter()
                .for_each(|b| out.push((Type::Primitive(b.into()), t.clone()))),
            Type::Bottom => (),
            Type::Error(e) => {
                if let Some(errs) = errors {
                    errs.push((**e).clone());
                }
            }
            Type::Ref(_) if seen.contains(t) => (),
            Type::Ref(_) => match self.head(t) {
                Some(h @ (Type::Set(_) | Type::Primitive(_))) => {
                    seen.push(t.clone());
                    self.members(&h, out, seen, errors);
                }
                Some(Type::Error(ref e)) => {
                    if let Some(errs) = errors {
                        errs.push((**e).clone());
                    }
                }
                Some(h) => out.push((h, t.clone())),
                None => out.push((t.clone(), t.clone())),
            },
            t => out.push((t.clone(), t.clone())),
        })
    }

    /// The tag a member writes under: a variant's, or an abstract type's
    /// name in the text; `None` for a member with none.
    fn tag(&self, head: &Type) -> Option<ArcStr> {
        match head {
            Type::Variant(tag, _, _) => Some(tag.clone()),
            Type::Abstract { id, .. }
                if self.read_by.is_none() && *id != AbstractId::transparent() =>
            {
                match self.env.abstract_reps.get(id) {
                    Some(r) => Some(r.name.clone()),
                    None => id.name(),
                }
            }
            _ => None,
        }
    }

    /// Whether `a` and `b` are one type, their names and variables
    /// expanded: unions alike as sets of members, and a pair met again
    /// inside itself alike.
    fn same(&self, cx: &mut Same, a: &Type, b: &Type) -> bool {
        if a.eq_with_defs_in(b, self.env) {
            return true;
        }
        let key =
            (super::DefType::resolve(a, self.env), super::DefType::resolve(b, self.env));
        if let Some(r) = cx.read(&key) {
            return r;
        }
        cx.enter(&key, true);
        let r = crate::stack::ensure_sufficient(|| self.same_inner(cx, a, b));
        cx.leave(key, r);
        r
    }

    fn same_inner(&self, cx: &mut Same, a: &Type, b: &Type) -> bool {
        #[cfg(test)]
        step(&WIRE_STEPS);
        let union = |t: &Type| match t {
            Type::Set(_) => true,
            Type::Primitive(p) => p.len() != 1,
            _ => false,
        };
        let all = |cx: &mut Same, xs: &[Type], ys: &[Type]| {
            xs.len() == ys.len() && xs.iter().zip(ys).all(|(x, y)| self.same(cx, x, y))
        };
        match (a, b) {
            (Type::TVar(tv), b) if let Some(a) = tv.binding() => self.same(cx, &a, b),
            (a, Type::TVar(tv)) if let Some(b) = tv.binding() => self.same(cx, a, &b),
            (Type::Settled(s), b) => self.same(cx, &s.typ, b),
            (a, Type::Settled(s)) => self.same(cx, a, &s.typ),
            (Type::App(c, x), b) if let Some(a) = Type::app_filled(c, x) => {
                self.same(cx, &a, b)
            }
            (a, Type::App(c, x)) if let Some(b) = Type::app_filled(c, x) => {
                self.same(cx, a, &b)
            }
            (Type::App(c0, x0), Type::App(c1, x1)) => {
                self.same(cx, c0, c1) && self.same(cx, x0, x1)
            }
            (Type::Ref(_), b) => {
                let Some((_, body)) = self.expand(a) else { return false };
                self.same(cx, &body, b)
            }
            (a, Type::Ref(_)) => {
                let Some((_, body)) = self.expand(b) else { return false };
                self.same(cx, a, &body)
            }
            (a, b) if union(a) || union(b) => {
                let (mut xs, mut ys) = (SmallVec::new(), SmallVec::new());
                self.same_members(
                    a,
                    &mut xs,
                    &mut LPooled::take(),
                    &mut PinnedNodeSet::new(),
                );
                self.same_members(
                    b,
                    &mut ys,
                    &mut LPooled::take(),
                    &mut PinnedNodeSet::new(),
                );
                let covers = |cx: &mut Same, xs: &[Type], ys: &[Type]| {
                    xs.iter().all(|x| ys.iter().any(|y| self.same(cx, x, y)))
                };
                covers(cx, &xs, &ys) && covers(cx, &ys, &xs)
            }
            (Type::Array(x), Type::Array(y))
            | (Type::List(x), Type::List(y))
            | (Type::Error(x), Type::Error(y)) => self.same(cx, x, y),
            (Type::ByRef(m, x), Type::ByRef(n, y)) => m == n && self.same(cx, x, y),
            (Type::Tuple(xs), Type::Tuple(ys)) => all(cx, xs, ys),
            (Type::Variant(s, xs, _), Type::Variant(t, ys, _)) => {
                s == t && all(cx, xs, ys)
            }
            (Type::Struct(xs), Type::Struct(ys)) => {
                xs.len() == ys.len()
                    && xs
                        .iter()
                        .zip(ys.iter())
                        .all(|((n, x, _), (m, y, _))| n == m && self.same(cx, x, y))
            }
            (Type::Map(m0), Type::Map(m1)) => {
                self.same(cx, &m0.key, &m1.key) && self.same(cx, &m0.value, &m1.value)
            }
            (
                Type::Abstract { id: i, params: p },
                Type::Abstract { id: j, params: q },
            ) => i == j && all(cx, p, q),
            _ => false,
        }
    }

    /// All members of a union `t` for structural type equality (`Walk::same`),
    /// preserving `Type::Error` and `Typ::Error`.
    fn same_members(
        &self,
        t: &Type,
        out: &mut SmallVec<[Type; 8]>,
        seen_refs: &mut AHashSet<(TypeDefId, DefSlice)>,
        seen_sets: &mut PinnedNodeSet,
    ) {
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.same_members(&s.typ, out, seen_refs, seen_sets),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.same_members(&b, out, seen_refs, seen_sets),
                None => out.push(t.clone()),
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(f) => self.same_members(&f, out, seen_refs, seen_sets),
                None => out.push(t.clone()),
            },
            Type::Set(ms) => {
                if seen_sets.visit_part(t) {
                    ms.iter()
                        .for_each(|m| self.same_members(m, out, seen_refs, seen_sets));
                }
            }
            Type::Primitive(p) => {
                p.iter().for_each(|b| out.push(Type::Primitive(b.into())))
            }
            Type::Bottom => (),
            Type::Ref(tr) => match self.expand(t) {
                Some((def, body)) => {
                    let app = (def, DefSlice::resolve(&tr.params, self.env));
                    if seen_refs.insert(app) {
                        match self.pack_head(&body) {
                            Some(h @ (Type::Set(_) | Type::Primitive(_))) => {
                                self.same_members(&h, out, seen_refs, seen_sets);
                            }
                            Some(Type::Bottom) => (),
                            _ => out.push(t.clone()),
                        }
                    }
                }
                None => out.push(t.clone()),
            },
            t => out.push(t.clone()),
        })
    }

    fn union(&mut self, t: &Type) -> Result<(), TextRefusal> {
        let mut members: SmallVec<[(Type, Type); 8]> = SmallVec::new();
        let mut errors: SmallVec<[Type; 2]> = SmallVec::new();
        self.members(t, &mut members, &mut vec![], Some(&mut errors));
        let null = Type::Primitive(Typ::Null.into());
        members.retain(|(h, _)| *h != null);
        let mut tags: SmallVec<[(ArcStr, &Type, &Type); 8]> = SmallVec::new();
        for (head, written) in members.iter() {
            let Some(tag) = self.tag(head) else {
                if self.defer_rigid_untagged && matches!(head, Type::Rigid(_)) {
                    continue;
                }
                if members.iter().any(|(h, _)| !h.eq_with_defs_in(head, self.env)) {
                    let (member, read_by) = (head.clone(), self.read_by.clone());
                    return Err(TextRefusal::Untagged {
                        union: t.clone(),
                        member,
                        read_by,
                    });
                }
                continue;
            };
            match tags.iter().find(|(t, _, _)| *t == tag) {
                Some((_, a, a_written)) if !self.same(&mut Same::new(), a, head) => {
                    let (a, b) = ((*a_written).clone(), written.clone());
                    return Err(TextRefusal::SharedTag { union: t.clone(), tag, a, b });
                }
                Some(_) => (),
                None => tags.push((tag, head, written)),
            }
        }
        members.iter().try_for_each(|(_, written)| self.walk(written))?;
        errors.iter().try_for_each(|e| self.pack_check_error(e))
    }

    /// The first `decimal` or `duration` reachable in values written from `t`
    /// (skipping abstract representations with a custom `Cast::to_value`).
    fn unsupported_toml_leaf(&mut self, t: &Type) -> Option<Typ> {
        let fresh = match t {
            Type::TVar(tv) => self.walked.insert_id(tv.cell_addr(), false),
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Set(_)
            | Type::Variant(..) => self.walked.visit_part(t, false),
            _ => true,
        };
        if !fresh {
            return None;
        }
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.unsupported_toml_leaf(&s.typ),
            Type::TVar(tv) => tv.binding().and_then(|b| self.unsupported_toml_leaf(&b)),
            Type::App(c, a) => {
                Type::app_filled(c, a).and_then(|b| self.unsupported_toml_leaf(&b))
            }
            Type::Ref(tr) => {
                let (def, body) = self.expand(t)?;
                let params =
                    Type::cow_slice(&tr.params, |p| p.detach_open_refs(Some(self.env)))
                        .unwrap_or_else(|| tr.params.clone());
                if !self.seen.insert((
                    Named::Def(def),
                    false,
                    super::DefSlice::from_filled(params),
                )) {
                    return None;
                }
                self.unsupported_toml_leaf(&body)
            }
            Type::Primitive(p) => {
                if p.contains(Typ::Decimal) {
                    Some(Typ::Decimal)
                } else if p.contains(Typ::Duration) {
                    Some(Typ::Duration)
                } else {
                    None
                }
            }
            Type::Set(ms) => ms.iter().find_map(|m| self.unsupported_toml_leaf(m)),
            Type::Array(e) | Type::List(e) => self.unsupported_toml_leaf(e),
            Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                ts.iter().find_map(|t| self.unsupported_toml_leaf(t))
            }
            Type::Struct(fs) => {
                fs.iter().find_map(|(_, t, _)| self.unsupported_toml_leaf(t))
            }
            Type::Map(m) => self
                .unsupported_toml_leaf(&m.key)
                .or_else(|| self.unsupported_toml_leaf(&m.value)),
            Type::Abstract { id, params } => {
                let Some(rep) = self.env.abstract_reps.get(id) else { return None };
                if *id != AbstractId::transparent()
                    && !self.env.written_as_representation_type(*id, params)
                {
                    return None;
                }
                let params_frozen =
                    Type::cow_slice(params, |p| p.detach_open_refs(Some(self.env)))
                        .unwrap_or_else(|| params.clone());
                if !self.seen.insert((
                    Named::Abstract(*id),
                    false,
                    super::DefSlice::from_filled(params_frozen),
                )) {
                    return None;
                }
                let body = rep.instantiate_with(params);
                self.unsupported_toml_leaf(&body)
            }
            Type::Rigid(r) => {
                if !self.walked.insert_id(r.slot_addr(), true) {
                    return None;
                }
                r.bounds().iter().find_map(|b| self.unsupported_toml_leaf(b))
            }
            Type::Any
            | Type::Bottom
            | Type::Error(_)
            | Type::Fn(_)
            | Type::ByRef(..)
            | Type::Param(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => None,
        })
    }

    fn toml_root_refusal(
        &mut self,
        t: &Type,
        seen_rigids: &mut SmallVec<[usize; 4]>,
    ) -> Option<CompactString> {
        let mut members: SmallVec<[(Type, Type); 8]> = SmallVec::new();
        self.members(t, &mut members, &mut vec![], None);
        for (head, written) in members {
            match &head {
                Type::Struct(_)
                | Type::Abstract { .. }
                | Type::Any
                | Type::Bottom
                | Type::TVar(_)
                | Type::Scheme(_)
                | Type::Ref(_)
                | Type::App(..)
                | Type::Hole
                | Type::Bound(_) => (),
                Type::Rigid(r) => {
                    let addr = r.slot_addr();
                    if !seen_rigids.contains(&addr) {
                        seen_rigids.push(addr);
                        for b in r.bounds().iter() {
                            if b.is_predicate() || b.is_trait_ref(self.env) {
                                continue;
                            }
                            if let Some(why) = self.toml_root_refusal(b, seen_rigids) {
                                seen_rigids.pop();
                                return Some(why);
                            }
                        }
                        seen_rigids.pop();
                    }
                }
                Type::Map(m) => match self.head(&m.key) {
                    None => (),
                    Some(Type::Primitive(p)) if p == Typ::String => (),
                    Some(_) => return Some(toml_root_refusal(Some(&written))),
                },
                _ => {
                    return Some(format_compact!(
                        "a TOML document is a table, and {} cannot be one: \
                         put it in a struct's field",
                        written.resolve_tvars()
                    ));
                }
            }
        }
        None
    }
}

impl Type {
    /// Why pack or db may not read back what they write of this type: a
    /// union holding two distinct abstract types with the same bare name;
    /// `None` when every abstract union tells its members apart by tag.
    pub fn pack_refusal(&self, env: &Env) -> Option<PackRefusal> {
        Walk::new(env).pack_walk(&mut WireCx::new(), self).err()
    }

    /// [`Self::pack_refusal`], deferring rigid variables beside abstract
    /// union members for unsealed local bodies judged at each call site.
    pub(crate) fn pack_refusal_defer_rigid(&self, env: &Env) -> Option<PackRefusal> {
        let mut walk = Walk::new(env);
        walk.defer_rigid_untagged = true;
        walk.pack_walk(&mut WireCx::new(), self).err()
    }

    /// Why JSON or TOML may not read back what they write of this type:
    /// a union whose members a tag does not tell apart, or a
    /// `Transparent` over a type that is not abstract; `None` when they
    /// read back every value of it.
    pub fn text_refusal(&self, env: &Env) -> Option<TextRefusal> {
        Walk::new(env).walk(self).err()
    }

    /// [`Self::text_refusal`], deferring an untagged rigid variable beside
    /// tagged union members for unsealed local bodies judged at each call site.
    pub(crate) fn text_refusal_defer_rigid(&self, env: &Env) -> Option<TextRefusal> {
        let mut walk = Walk::new(env);
        walk.defer_rigid_untagged = true;
        walk.walk(self).err()
    }

    pub(crate) fn has_unsupported_toml_leaf(&self, env: &Env) -> bool {
        Walk::new(env).unsupported_toml_leaf(self).is_some()
    }

    /// Why a TOML writer refuses this type: a root member that cannot be a
    /// TOML table (anything whose head is known and is not a struct, a
    /// string-keyed map, an abstract type, `Any`, or an open variable), or a
    /// `decimal` or `duration` anywhere inside the written value.
    pub fn toml_write_refusal(&self, env: &Env) -> Option<CompactString> {
        let mut walk = Walk::new(env);
        if let Some(why) = walk.toml_root_refusal(self, &mut SmallVec::new()) {
            return Some(why);
        }
        match walk.unsupported_toml_leaf(self) {
            Some(Typ::Decimal) => Some(CompactString::const_new(
                "TOML cannot represent decimal: convert it to string or f64",
            )),
            Some(Typ::Duration) => Some(CompactString::const_new(
                "TOML cannot represent duration: convert it to a number or string",
            )),
            _ => None,
        }
    }
}

/// Why a TOML document cannot be `map`, a map written as its pairs
/// ([`Type::toml_root_pairs`]); `None` where its type is not at hand.
pub fn toml_root_refusal(map: Option<&Type>) -> CompactString {
    let what = match map {
        Some(m) => format_compact!("{m}, a map whose key type is not string,"),
        None => CompactString::const_new("a map whose key type is not string"),
    };
    format_compact!(
        "a TOML document is a table, and {what} is written as the array of its \
         [key, value] pairs: put it in a struct's field"
    )
}

#[cfg(test)]
#[path = "textdata_test.rs"]
mod test;

#[cfg(test)]
thread_local! {
    static WALK_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static WIRE_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Keep no answer of a `PackData` walk: the answer every path gives.
    static WIRE_EVERY_PATH: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

#[cfg(test)]
fn step(steps: &'static std::thread::LocalKey<std::cell::Cell<usize>>) {
    let taken = steps.with(|n| n.replace(n.get() + 1));
    assert!(taken < 200_000, "a walk without end");
}
