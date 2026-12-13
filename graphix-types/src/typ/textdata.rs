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
    GcSlice,
    env::Env,
    typ::{AbstractId, Typ, Type},
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::fmt::Write;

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
    /// mode, keyed by node address so shared DAGs are walked once.
    walked: LPooled<AHashSet<(usize, bool)>>,
    /// Expanded bodies kept alive for the duration of the walk so addresses
    /// in `walked` are never reused.
    built: LPooled<Vec<Type>>,
    /// Under sealed checks, defer an untagged rigid variable beside other
    /// union members instead of short-circuiting before later refusals.
    defer_rigid_untagged: bool,
}

impl<'a> Walk<'a> {
    fn new(env: &'a Env) -> Self {
        Walk {
            env,
            read_by: None,
            seen: LPooled::take(),
            walked: LPooled::take(),
            built: LPooled::take(),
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
        params: &GcSlice<Type>,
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
        self.built.push(body);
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
        loop {
            t = match &t {
                Type::TVar(tv) => tv.binding()?,
                Type::Ref(_) => self.expand(&t)?.1,
                _ => return Some(t),
            }
        }
    }

    fn walk(&mut self, t: &Type) -> Result<(), TextRefusal> {
        #[cfg(test)]
        WALK_STEPS.with(|n| n.set(n.get() + 1));
        if let Some(addr) = match t {
            Type::TVar(tv) => Some(tv.cell_addr()),
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Set(_) => super::node_addr(t),
            Type::Variant(_, ts, _) if !ts.is_empty() => super::node_addr(t),
            _ => None,
        } && !self.walked.insert((addr, self.read_by.is_some()))
        {
            return Ok(());
        }
        crate::stack::ensure_sufficient(|| match t {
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
            Type::Abstract { id, params } => self.abstract_type(t, *id, params),
            Type::Primitive(_)
            | Type::Any
            | Type::Bottom
            | Type::Error(_)
            | Type::Fn(_)
            | Type::ByRef(..)
            | Type::App(..)
            | Type::Hole
            | Type::Bound(_) => Ok(()),
        })
    }

    /// An abstract type: its representation where its `Cast`
    /// implementation reads or writes it as that, in the data its
    /// `from_value` reads where it writes one; a `Transparent`'s
    /// parameter, which must be an abstract type.
    fn abstract_type(
        &mut self,
        t: &Type,
        id: AbstractId,
        params: &GcSlice<Type>,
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
    /// its own constructor. An error is no member: no data reads into one.
    /// `seen` holds the names expanded, each once.
    fn members(
        &self,
        t: &Type,
        out: &mut SmallVec<[(Type, Type); 8]>,
        seen: &mut Vec<Type>,
    ) {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.members(&b, out, seen),
                None => out.push((t.clone(), t.clone())),
            },
            Type::Set(ms) => ms.iter().for_each(|m| self.members(m, out, seen)),
            Type::Primitive(p) => (*p & !Typ::Error)
                .iter()
                .for_each(|b| out.push((Type::Primitive(b.into()), t.clone()))),
            Type::Bottom | Type::Error(_) => (),
            Type::Ref(_) if seen.contains(t) => (),
            Type::Ref(_) => match self.head(t) {
                Some(h @ (Type::Set(_) | Type::Primitive(_))) => {
                    seen.push(t.clone());
                    self.members(&h, out, seen);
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
                self.members(a, &mut xs, &mut vec![]);
                self.members(b, &mut ys, &mut vec![]);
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
        self.members(t, &mut members, &mut vec![]);
        let null = Type::Primitive(Typ::Null.into());
        members.retain(|(h, _)| *h != null);
        let mut tags: SmallVec<[(ArcStr, &Type, &Type); 8]> = SmallVec::new();
        for (head, written) in members.iter() {
            let Some(tag) = self.tag(head) else {
                if self.defer_rigid_untagged
                    && matches!(head, Type::TVar(tv) if tv.binding().is_none() && tv.is_rigid())
                {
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
        members.iter().try_for_each(|(_, written)| self.walk(written))
    }

    /// The first `decimal` or `duration` reachable in values written from `t`
    /// (skipping abstract representations with a custom `Cast::to_value`).
    fn unsupported_toml_leaf(&mut self, t: &Type) -> Option<Typ> {
        if let Some(addr) = match t {
            Type::TVar(tv) => Some(tv.cell_addr()),
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Set(_) => super::node_addr(t),
            Type::Variant(_, ts, _) if !ts.is_empty() => super::node_addr(t),
            _ => None,
        } && !self.walked.insert((addr, false))
        {
            return None;
        }
        crate::stack::ensure_sufficient(|| match t {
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
                let r = self.unsupported_toml_leaf(&body);
                self.built.push(body);
                r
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
                let r = self.unsupported_toml_leaf(&body);
                self.built.push(body);
                r
            }
            Type::Any
            | Type::Bottom
            | Type::Error(_)
            | Type::Fn(_)
            | Type::ByRef(..)
            | Type::Hole
            | Type::Bound(_) => None,
        })
    }
}

impl Type {
    /// Why JSON or TOML may not read back what they write of this type:
    /// a union whose members a tag does not tell apart, or a
    /// `Transparent` over a type that is not abstract; `None` when they
    /// read back every value of it.
    pub fn text_refusal(&self, env: &Env) -> Option<TextRefusal> {
        Walk::new(env).walk(self).err()
    }

    pub(crate) fn text_refusal_sealed(
        &self,
        env: &Env,
        defer_rigid_untagged: bool,
    ) -> Option<TextRefusal> {
        let mut walk = Walk::new(env);
        walk.defer_rigid_untagged = defer_rigid_untagged;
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
        let mut members: SmallVec<[(Type, Type); 8]> = SmallVec::new();
        walk.members(self, &mut members, &mut vec![]);
        for (head, written) in members {
            match &head {
                Type::Struct(_)
                | Type::Abstract { .. }
                | Type::Any
                | Type::Bottom
                | Type::TVar(_)
                | Type::Ref(_)
                | Type::App(..)
                | Type::Hole
                | Type::Bound(_) => (),
                Type::Map(m) => match walk.head(&m.key) {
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
mod test {
    use super::*;
    use crate::{expr::parser::parse_type, typ::cast::tests::typed};

    fn refused(t: &str) -> bool {
        let env = Env::default();
        parse_type(t).unwrap().text_refusal(&env).is_some()
    }

    /// [`refused`] over the typedefs `defs`.
    fn named(defs: &[(&str, &str)], t: &str) -> bool {
        let (env, t) = typed(defs, t);
        t.text_refusal(&env).is_some()
    }

    #[test]
    fn unions_tell_their_members_apart_by_a_tag() {
        assert!(!refused("[`A, `B(i64), `C(string, f64), null]"));
        assert!(!refused("[i64, null]"));
        assert!(!refused("[{a: i64}, null]"));
        assert!(!refused("Array<[`A(Array<i64>), `B({x: [f32, null]})]>"));
        assert!(!refused("[[`A, `B], `C]"));
        assert!(!refused("[[`A, null], `A]"));
        assert!(refused("[u8, i64]"));
        assert!(refused("[i64, f64]"));
        assert!(refused("[i64, string]"));
        assert!(refused("[`A, string]"));
        assert!(refused("[`A, null, string]"));
        assert!(refused("[`A(i64), `A(string)]"));
        assert!(refused("[`A, `A(i64)]"));
        assert!(refused("[{a: i64}, {b: i64}]"));
        assert!(refused("[Array<i64>, null, Map<string, i64>]"));
        assert!(refused("Array<[i64, string]>"));
        assert!(refused("{a: [`A, bool]}"));
        assert!(refused("Map<[i64, string], i64>"));
        assert!(!refused("{a: [i64, Error<string>]}"));
        assert!(!refused("[i64, error]"));
        assert!(!refused("[`A, error]"));
        assert!(!refused("Map<[`A, `B], [`C(i64), null]>"));
    }

    #[test]
    fn named_members_are_judged_by_their_constructors() {
        assert!(!named(&[("AB", "[`A, `B]")], "[AB, `C]"));
        assert!(!named(&[("AB", "[`A, `B]")], "[AB, `B]"));
        assert!(!named(&[("O<'a>", "['a, null]")], "O<O<[`A, `B]>>"));
        assert!(named(&[("O<'a>", "['a, null]")], "[O<i64>, `B]"));
        assert!(named(&[("AB", "[`A, `B(i64)]")], "[AB, `B(string)]"));
        assert!(named(&[("S", "{a: i64}")], "[S, `A]"));
        assert!(!named(&[("S", "{a: [S, null]}")], "[S, null]"));
        assert!(!named(
            &[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")],
            "{k: R<i64>, l: R<[`A, `B]>}"
        ));
        assert!(named(&[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")], "[R<i64>, R<string>]"));
        assert!(named(&[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")], "R<[i64, string]>"));
        assert!(!named(
            &[("P<'a, 'b>", "[`N, `C('a, P<'b, 'a>)]")],
            "{k: P<i64, string>}"
        ));
    }

    // Members under one tag that are one type, written through names or
    // not, are one member.
    #[test]
    fn one_type_under_one_tag_through_names() {
        let k = [("K", "string"), ("AK", "[`A(K), `B]")];
        assert!(!named(&k, "Array<[`A(K), `A(string), `B]>"));
        assert!(!named(&k, "Array<[AK, `A(string)]>"));
        assert!(!named(&k, "[`A([K, null]), `A([string, null])]"));
        assert!(!named(&k, "[`A({a: K, b: i64}), `A({a: string, b: i64})]"));
        assert!(named(&k, "[`A(K), `A(i64)]"));
        assert!(named(&[("K", "[string, null]")], "[`A(K), `A(string)]"));
        let r = [
            ("R", "[`Nil, `Cons(i64, R)]"),
            ("S", "[`Nil, `Cons(i64, S)]"),
            ("T", "[`Nil, `Cons(string, T)]"),
        ];
        assert!(!named(&r, "[`A(R), `A(S)]"));
        assert!(named(&r, "[`A(R), `A(T)]"));
    }

    // A TOML document's root must be a table (struct, string-keyed map, or
    // abstract; Any and open vars are left to run time), and TOML writes
    // refuse decimal and duration anywhere in the type.
    #[test]
    fn toml_write_refuses_non_table_roots_and_unsupported_leaves() {
        let why = |defs: &[(&str, &str)], t: &str| {
            let (env, t) = typed(defs, t);
            t.toml_write_refusal(&env).map(|m| m.to_string())
        };
        assert!(why(&[], "Map<i64, string>").unwrap().contains("Map<i64, string>"));
        assert!(why(&[], "[Map<[`A, `B], i64>, null]").is_some());
        assert!(why(&[("M", "Map<i64, i64>")], "M").unwrap().contains("M, a map"));
        assert!(why(&[], "i64").unwrap().contains("put it in a struct's field"));
        assert!(why(&[], "null").unwrap().contains("put it in a struct's field"));
        assert!(why(&[], "Array<i64>").unwrap().contains("put it in a struct's field"));
        assert!(why(&[], "(i64, i64)").unwrap().contains("put it in a struct's field"));
        assert!(why(&[], "`Tag").unwrap().contains("put it in a struct's field"));
        assert!(
            why(&[], "Array<(string, i64)>")
                .unwrap()
                .contains("put it in a struct's field")
        );
        assert!(why(&[], "{d: decimal}").unwrap().contains("decimal"));
        assert!(why(&[], "{t: duration}").unwrap().contains("duration"));
        assert!(why(&[], "{xs: Array<decimal>}").unwrap().contains("decimal"));
        assert!(why(&[], "{t: [duration, null]}").unwrap().contains("duration"));
        assert_eq!(why(&[("K", "string")], "Map<K, i64>"), None);
        assert_eq!(why(&[], "Map<string, i64>"), None);
        assert_eq!(why(&[], "{m: Map<i64, i64>}"), None);
        assert_eq!(why(&[], "Any"), None);
        assert_eq!(why(&[], "'a"), None);
    }

    // A union's members past the unions its names hold expand each name
    // once, however many paths reach it.
    #[test]
    fn union_members_expand_each_name_once() {
        let defs = crate::typ::cast::tests::union_dag(20);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, "[L20, `D]");
        let walk = Walk::new(&env);
        let mut out = SmallVec::new();
        walk.members(&t, &mut out, &mut vec![]);
        let leaves: Vec<String> = out.iter().map(|(h, _)| h.to_string()).collect();
        assert_eq!(leaves, ["`A", "`B", "`A", "`C", "`D"]);
        assert!(t.text_refusal(&env).is_none());
    }

    // A typedef expands once for each list of arguments it is applied to,
    // so a recursion that passes its parameters on, or replaces one with a
    // closed type, is a cycle.
    #[test]
    fn a_typedef_over_a_closed_argument_is_a_cycle() {
        assert!(!named(&[("A<'a>", "[`Here('a), `Next(A<Array<i64>>)]")], "A<i64>"));
    }

    // A non-recursive typedef applied to ever larger arguments down a
    // finite chain is judged by its expansions.
    #[test]
    fn a_finite_chain_of_larger_arguments_is_judged() {
        let (env, t) = crate::typ::cast::tests::typed_chain("O", 8);
        assert!(t.text_refusal(&env).is_none());
    }

    // A shared structural DAG is walked once per node rather than once per path.
    #[test]
    fn shared_dag_walks_linearly() {
        let mut t = Type::Primitive(Typ::I64.into());
        for _ in 0..30 {
            t = Type::Tuple(GcSlice::from_iter([t.clone(), t]));
        }
        let env = Env::default();
        WALK_STEPS.with(|n| n.set(0));
        assert!(t.text_refusal(&env).is_none());
        let steps = WALK_STEPS.with(|n| n.get());
        assert!(steps <= 128, "{steps} walk steps over a depth-30 shared DAG");
    }
}

#[cfg(test)]
thread_local! {
    static WALK_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}
