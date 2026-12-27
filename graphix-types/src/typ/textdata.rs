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
    typ::{AbstractId, PinnedKeySet, Typ, Type, TypeDefId, print::BriefAsIs},
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::fmt::Write;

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
        }
    }
}

/// Which abstract bare names a type can stand for at the head of a union.
enum AbstractTags {
    /// Unbounded (could instantiate to any abstract type).
    Any,
    /// Only abstract types whose bare names are in this set (empty = none).
    Only(SmallVec<[ArcStr; 4]>),
}

impl AbstractTags {
    fn union_with(&mut self, other: Self) {
        match (self, other) {
            (Self::Any, _) => (),
            (s, Self::Any) => *s = Self::Any,
            (Self::Only(a), Self::Only(b)) => {
                for tag in b {
                    if !a.contains(&tag) {
                        a.push(tag);
                    }
                }
            }
        }
    }

    fn intersect_with(&mut self, other: Self) {
        match (self, other) {
            (_, Self::Any) => (),
            (s @ Self::Any, o) => *s = o,
            (Self::Only(a), Self::Only(b)) => a.retain(|tag| b.contains(tag)),
        }
    }

    fn is_empty(&self) -> bool {
        matches!(self, Self::Only(ts) if ts.is_empty())
    }

    fn admits_tag(&self, tag: &str) -> bool {
        match self {
            Self::Any => true,
            Self::Only(ts) => ts.iter().any(|t| &**t == tag),
        }
    }

    fn overlaps(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Only(a), _) | (_, Self::Only(a)) if a.is_empty() => false,
            (Self::Any, _) | (_, Self::Any) => true,
            (Self::Only(a), Self::Only(b)) => a.iter().any(|t| b.contains(t)),
        }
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

/// A [`Walk::same`] comparison: the pairs it is inside, and each pair it
/// found apart, or alike without leaning on a pair it was inside
/// (`leaned`).
#[derive(Default)]
struct Same {
    path: LPooled<Vec<(super::DefType, super::DefType)>>,
    known: LPooled<AHashMap<(super::DefType, super::DefType), bool>>,
    leaned: bool,
}

struct Walk<'a> {
    env: &'a Env,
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
    fn expand(&self, t: &Type) -> Option<(super::TypeDefId, Type)> {
        let Type::Ref(tr) = t else { return None };
        let def = tr.resolve_peek(self.env)?;
        let known = def.bindings(&tr.params)?;
        Some((def.def_key(), def.typ.replace_tvars(&known)))
    }

    /// `t` through its variables and names to its constructor; `None` for
    /// an open variable or a name that names nothing known.
    fn head(&self, t: &Type) -> Option<Type> {
        let mut t = t.clone();
        let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
        loop {
            t = match &t {
                Type::TVar(tv) => tv.binding()?,
                Type::Settled(s) => s.typ.clone(),
                Type::Rigid(_) | Type::Scheme(_) => return None,
                Type::Ref(_) => {
                    let (key, body) = self.expand(&t)?;
                    if seen.contains(&key) {
                        return None;
                    }
                    seen.push(key);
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
        WALK_STEPS.with(|n| n.set(n.get() + 1));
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
        pw.pack_walk(e).map_err(PackRefusal::into_text_refusal)
    }

    fn abstract_tag(&self, id: AbstractId) -> Option<ArcStr> {
        match self.env.abstract_reps.get(&id) {
            Some(r) => Some(r.name.clone()),
            None => id.name(),
        }
    }

    // CR claude for claude: [bug/low] Two faults in how the pack bound follows aliases.
    // `seen` here holds definitions and not applications, so an alias applied to itself
    // ends the walk: `[Same<Same<Id<`User>>>, Id<`Order>]` is accepted and a user reads
    // back as an order, where one `Same` is refused. And `type_abstract_tags` keeps no
    // memo, so a bound whose aliases each name two others takes four times as long for
    // every two levels: 1.6 s at 24 and 6.3 s at 26, against 0.1 s with the bound
    // `Data`. probe: design/review-2026-12-26/repro/rev1227-06-pack-alias-twice.gx,
    // rev1227-06-pack-alias-dag.sh (rev1227-06)
    fn pack_head(&self, t: &Type) -> Option<Type> {
        let mut t = t.clone();
        let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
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
                Type::Ref(_) => {
                    let (key, body) = self.expand(&t)?;
                    if seen.contains(&key) {
                        return None;
                    }
                    seen.push(key);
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
        seen: &mut Vec<Type>,
    ) {
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.pack_members(&s.typ, out, seen),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.pack_members(&b, out, seen),
                None => out.push((t.clone(), t.clone())),
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => self.pack_members(&filled, out, seen),
                None => out.push((t.clone(), t.clone())),
            },
            Type::Set(ms) => ms.iter().for_each(|m| self.pack_members(m, out, seen)),
            Type::Bottom => (),
            Type::Ref(_) if seen.contains(t) => (),
            Type::Ref(_) => match self.pack_head(t) {
                Some(h @ Type::Set(_)) => {
                    seen.push(t.clone());
                    self.pack_members(&h, out, seen);
                }
                Some(h) => out.push((h, t.clone())),
                None => out.push((t.clone(), t.clone())),
            },
            t => out.push((t.clone(), t.clone())),
        })
    }

    fn type_abstract_tags(
        &self,
        t: &Type,
        seen_rigids: &mut SmallVec<[usize; 4]>,
        seen_defs: &mut SmallVec<[TypeDefId; 4]>,
    ) -> AbstractTags {
        crate::stack::ensure_sufficient(|| match t {
            Type::Bottom
            | Type::Primitive(_)
            | Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Variant(..)
            | Type::Error(_)
            | Type::Fn(_)
            | Type::ByRef(..) => AbstractTags::Only(SmallVec::new()),
            Type::Abstract { id, .. } => match self.abstract_tag(*id) {
                Some(tag) => AbstractTags::Only(SmallVec::from_iter([tag])),
                None => AbstractTags::Any,
            },
            Type::Settled(s) => self.type_abstract_tags(&s.typ, seen_rigids, seen_defs),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.type_abstract_tags(&b, seen_rigids, seen_defs),
                None => AbstractTags::Any,
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => self.type_abstract_tags(&filled, seen_rigids, seen_defs),
                None => AbstractTags::Any,
            },
            Type::Set(ms) => {
                let mut acc = AbstractTags::Only(SmallVec::new());
                for m in ms.iter() {
                    acc.union_with(self.type_abstract_tags(m, seen_rigids, seen_defs));
                    if matches!(acc, AbstractTags::Any) {
                        return AbstractTags::Any;
                    }
                }
                acc
            }
            Type::Ref(_) => match self.expand(t) {
                Some((key, body)) => {
                    if seen_defs.contains(&key) {
                        return AbstractTags::Only(SmallVec::new());
                    }
                    seen_defs.push(key);
                    let res = self.type_abstract_tags(&body, seen_rigids, seen_defs);
                    seen_defs.pop();
                    res
                }
                None => AbstractTags::Any,
            },
            Type::Rigid(r) => {
                let addr = r.slot_addr();
                if seen_rigids.contains(&addr) {
                    return AbstractTags::Any;
                }
                seen_rigids.push(addr);
                let mut acc = AbstractTags::Any;
                for c in r.bounds().iter() {
                    if c.is_predicate()
                        || c.is_trait_ref(self.env)
                        || matches!(c, Type::Any)
                    {
                        continue;
                    }
                    acc.intersect_with(self.type_abstract_tags(
                        c,
                        seen_rigids,
                        seen_defs,
                    ));
                    if acc.is_empty() {
                        break;
                    }
                }
                seen_rigids.pop();
                acc
            }
            Type::Any
            | Type::Scheme(_)
            | Type::Param(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => AbstractTags::Any,
        })
    }

    fn pack_walk(&mut self, t: &Type) -> Result<(), PackRefusal> {
        #[cfg(test)]
        WALK_STEPS.with(|n| n.set(n.get() + 1));
        let fresh = match t {
            Type::TVar(tv) => self.walked.insert_id(tv.cell_addr(), false),
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Set(_)
            | Type::Variant(..)
            | Type::Error(_)
            | Type::App(..) => self.walked.visit_part(t, false),
            _ => true,
        };
        if !fresh {
            return Ok(());
        }
        crate::stack::ensure_sufficient(|| match t {
            Type::Settled(s) => self.pack_walk(&s.typ),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.pack_walk(&b),
                None => Ok(()),
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => self.pack_walk(&filled),
                None => self.pack_walk(a),
            },
            Type::Ref(tr) => match self.expand(t) {
                Some((def, body)) => {
                    let params = Type::cow_slice(&tr.params, |p| {
                        p.detach_open_refs(Some(self.env))
                    })
                    .unwrap_or_else(|| tr.params.clone());
                    if !self.seen.insert((
                        Named::Def(def),
                        false,
                        super::DefSlice::from_filled(params),
                    )) {
                        return Ok(());
                    }
                    self.pack_walk(&body)
                }
                None => Ok(()),
            },
            Type::Set(_) => self.pack_union(t),
            Type::Array(e) | Type::List(e) | Type::Error(e) => self.pack_walk(e),
            Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                ts.iter().try_for_each(|t| self.pack_walk(t))
            }
            Type::Struct(fs) => fs.iter().try_for_each(|(_, t, _)| self.pack_walk(t)),
            Type::Map(m) => {
                self.pack_walk(&m.key)?;
                self.pack_walk(&m.value)
            }
            Type::Abstract { id, params } => {
                let Some(rep) = self.env.abstract_reps.get(id) else {
                    return Ok(());
                };
                if !self.env.written_as_representation_type(*id, params)
                    && !self.env.read_as_representation_type(*id, params)
                {
                    return Ok(());
                }
                let params_frozen =
                    Type::cow_slice(params, |p| p.detach_open_refs(Some(self.env)))
                        .unwrap_or_else(|| params.clone());
                if !self.seen.insert((
                    Named::Abstract(*id),
                    false,
                    super::DefSlice::from_filled(params_frozen),
                )) {
                    return Ok(());
                }
                let body = rep.instantiate_with(params);
                self.pack_walk(&body)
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

    // CR claude for claude: [bug/high] t-rep-02 is fixed only where the abstract types
    // stand directly in the union. This compares the members that are `Abstract`
    // themselves, so two structs, tuples or variants that differ only in a same-named
    // abstract type inside them are accepted, and one reads back as the other. `[{id:
    // Id<`User>, ..}, {id: Id<`Order>, ..}]` written as [user, order] reads back as
    // [order, order], and in a db tree keyed by such a union one row overwrites the
    // other. D96(a) asks for both to be refused. Compare every two members by what is
    // stored, that is with each abstract type replaced by its tag, and refuse a pair
    // that is then the same (or overlaps) and was not before. probe:
    // design/review-2026-12-26/repro/rev1227-04-pack-struct-union.gx,
    // rev1227-04-db-tuple-key.sh (rev1227-04)
    fn pack_union(&mut self, t: &Type) -> Result<(), PackRefusal> {
        let mut members: SmallVec<[(Type, Type); 8]> = SmallVec::new();
        let mut seen: LPooled<Vec<Type>> = LPooled::take();
        self.pack_members(t, &mut members, &mut seen);
        let mut tags: SmallVec<[(ArcStr, &Type, &Type); 8]> = SmallVec::new();
        let mut opens: SmallVec<[(&Type, &Type, AbstractTags); 4]> = SmallVec::new();
        for (head, written) in members.iter() {
            match head {
                Type::Abstract { id, .. } => {
                    let Some(tag) = self.abstract_tag(*id) else { continue };
                    match tags.iter().find(|(t, _, _)| *t == tag) {
                        Some((_, a, a_written))
                            if !self.same(&mut Same::default(), a, head) =>
                        {
                            return Err(PackRefusal::SharedTag {
                                union: t.clone(),
                                tag,
                                a: (*a_written).clone(),
                                b: written.clone(),
                            });
                        }
                        Some(_) => (),
                        None => tags.push((tag, head, written)),
                    }
                }
                Type::Rigid(_) if !self.defer_rigid_untagged => {
                    if !opens
                        .iter()
                        .any(|(prev, _, _)| self.same(&mut Same::default(), prev, head))
                    {
                        let rtags = self.type_abstract_tags(
                            head,
                            &mut SmallVec::new(),
                            &mut SmallVec::new(),
                        );
                        opens.push((head, written, rtags));
                    }
                }
                Type::App(..) if !self.defer_rigid_untagged => {
                    if !opens
                        .iter()
                        .any(|(prev, _, _)| self.same(&mut Same::default(), prev, head))
                    {
                        opens.push((head, written, AbstractTags::Any));
                    }
                }
                _ => (),
            }
        }
        if !self.defer_rigid_untagged {
            for (i, (_, r_written, r_tags)) in opens.iter().enumerate() {
                if r_tags.is_empty() {
                    continue;
                }
                for (tag, _, a_written) in tags.iter() {
                    if r_tags.admits_tag(tag) {
                        return Err(PackRefusal::OpenBesideAbstract {
                            union: t.clone(),
                            rigid: (*r_written).clone(),
                            other: (*a_written).clone(),
                            tag: tag.clone(),
                        });
                    }
                }
                for (_, r2_written, r2_tags) in opens[i + 1..].iter() {
                    if r_tags.overlaps(r2_tags) {
                        return Err(PackRefusal::OpenPair {
                            union: t.clone(),
                            a: (*r_written).clone(),
                            b: (*r2_written).clone(),
                        });
                    }
                }
            }
        }
        members.iter().try_for_each(|(_, written)| self.pack_walk(written))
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
        if let Some(r) = cx.known.get(&key) {
            return *r;
        }
        if cx.path.contains(&key) {
            cx.leaned = true;
            return true;
        }
        let leaned = std::mem::replace(&mut cx.leaned, false);
        cx.path.push(key.clone());
        let r = crate::stack::ensure_sufficient(|| self.same_inner(cx, a, b));
        cx.path.pop();
        if !r || !cx.leaned {
            cx.known.insert(key, r);
        }
        cx.leaned |= leaned;
        r
    }

    fn same_inner(&self, cx: &mut Same, a: &Type, b: &Type) -> bool {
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
                self.members(a, &mut xs, &mut vec![], None);
                self.members(b, &mut ys, &mut vec![], None);
                let covers = |cx: &mut Same, xs: &[(Type, Type)], ys: &[(Type, Type)]| {
                    xs.iter().all(|(x, _)| ys.iter().any(|(y, _)| self.same(cx, x, y)))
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
                Some((_, a, a_written)) if !self.same(&mut Same::default(), a, head) => {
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
        Walk::new(env).pack_walk(self).err()
    }

    /// [`Self::pack_refusal`], deferring rigid variables beside abstract
    /// union members for unsealed local bodies judged at each call site.
    pub(crate) fn pack_refusal_defer_rigid(&self, env: &Env) -> Option<PackRefusal> {
        let mut walk = Walk::new(env);
        walk.defer_rigid_untagged = true;
        walk.pack_walk(self).err()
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
}
