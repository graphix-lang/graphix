use super::{CastCx, CastInput, ref_key, shape::rep_head, val_key};
#[cfg(test)]
use super::{LITERALS, OWN_CLASS_WALKS};
use crate::{
    abstract_value,
    env::Env,
    expr::parser::parse_literal_value,
    list, rep,
    stack::ensure_sufficient,
    typ::{
        AbstractId, RefKey, Type,
        tval::{NakedPrefix, PlainScalar},
    },
};
use anyhow::Result;
use arcstr::ArcStr;
use compact_str::format_compact;
use enumflags2::BitFlags;
use netidx_value::{Map, Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{borrow::Cow, convert::Infallible};
use triomphe::Arc;

/// Why a `Cast` implementation refused: the message of its
/// `` `InvalidCast(why) ``, else the error as it prints.
pub(super) fn refusal(e: &Value) -> Cow<'static, str> {
    match rep::variant(e) {
        Some((_, [Value::String(s)])) => Cow::Owned(s.to_string()),
        _ => Cow::Owned(format!("{}", NakedPrefix(e))),
    }
}

/// The data inside `v`, the object of one entry keyed `name` a text
/// format writes an abstract value of the type `name` as (read as its
/// `[key, value]` pairs).
pub(super) fn unwrapped<'a>(name: &str, v: &'a Value) -> Option<&'a Value> {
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
pub(super) fn carries_tag(env: &Env, t: &Type, v: &Value) -> bool {
    let Some(head) = rep_head(env, t) else { return false };
    match &*head {
        Type::Variant(tag, args, _) => match rep::read_variant(v) {
            Some((t, rep::Parts::Held(p))) => t == tag && p.len() == args.len(),
            Some((t, rep::Parts::Data(p))) => {
                !args.is_empty() && t == tag && p.len() == args.len()
            }
            None => false,
        },
        Type::Abstract { id, .. } => names_tag(env, id, v),
        _ => false,
    }
}

/// Whether `v` is marked abstract data tagged with the name of the type `id`.
pub(super) fn names_tag(env: &Env, id: &AbstractId, v: &Value) -> bool {
    env.abstract_reps.get(id).is_some_and(|rep| {
        rep::abstract_data(v).is_some_and(|(name, _)| *name == rep.name)
    })
}

/// The primitives `v` reads as without leaving its runtime class: every
/// number for a number, its own primitive for anything else.
pub(super) fn own_class(v: &Value) -> BitFlags<Typ> {
    let t = Typ::get(v);
    if t.is_number() { Typ::number() } else { t.into() }
}

/// Push the members of the union member `t` a union tries one at a time:
/// a name or a variable naming a union is that union's members, and one
/// naming a primitive set that set ([`merge_primitives`] splits them by
/// class). A name met again adds nothing: `named` holds those met.
pub(super) fn members_by_class<'a>(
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
pub(super) fn merge_primitives<'a>(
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
pub(super) fn takes_scalar(env: &Env, t: &Type) -> bool {
    match rep_head(env, t).as_deref() {
        Some(Type::Primitive(p)) => p.intersects(text_scalars()),
        Some(Type::Set(_)) => true,
        _ => false,
    }
}

/// Whether the union member `t`, past [`members_by_class`], may read an
/// array.
pub(super) fn takes_array(env: &Env, t: &Type) -> bool {
    match rep_head(env, t).as_deref() {
        Some(Type::Primitive(p)) => p.intersects(Typ::Array | Typ::Bytes),
        _ => true,
    }
}

/// The classes of the scalars a text parses as ([`parsed_scalar`]).
pub(crate) fn text_scalars() -> BitFlags<Typ> {
    Typ::number() | Typ::Bool | Typ::DateTime | Typ::Duration
}

/// How many unions deep [`members_by_class`] looks into a union's members;
/// a deeper one is tried whole.
const MAX_UNION_NESTING: usize = 64;

pub(super) fn strip_abstract_markers(v: &Value) -> Option<Value> {
    ensure_sufficient(|| {
        if let Some((_, inner)) = rep::abstract_data(v) {
            return Some(strip_abstract_markers(inner).unwrap_or_else(|| inner.clone()));
        }
        rep::map_parts(v, &mut |c| Ok::<_, Infallible>(strip_abstract_markers(c)))
            .unwrap_or_else(|never| match never {})
    })
}

/// What [`in_own_class`] takes for a tuple, struct, variant or abstract
/// value, at every depth of `v`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum Form {
    /// Only a value of its own kind (marked composites, no bare abstracts).
    Held,
    /// Marked composites only (no unmarked tuples/structs/variants or bare
    /// tags), while a bare abstract value may match its representation.
    HeldLoose,
    /// Also the unmarked data one is written as, a string staying a
    /// string.
    Data,
    /// [`Form::Data`], and a string may be a bare tag, data an abstract
    /// value's representation.
    Loose,
}

impl Form {
    /// The form the parts of a held (marked) composite are judged in.
    pub(super) fn held_child(self) -> Form {
        match self {
            Form::Held | Form::Data => Form::Held,
            Form::HeldLoose | Form::Loose => Form::HeldLoose,
        }
    }

    /// The form the parts of `p` are judged in, `None` where `p` is data
    /// and `self` takes none.
    fn of(self, p: rep::Parts) -> Option<Form> {
        match (p.held(), self) {
            (true, _) => Some(self.held_child()),
            (false, Form::Held | Form::HeldLoose) => None,
            (false, f) => Some(f),
        }
    }

    fn allows_bare_abstract(self) -> bool {
        matches!(self, Form::HeldLoose | Form::Loose)
    }
}

/// Whether a type matches a value in its own runtime class: `Yes` directly (or
/// through a representation `Cast` abstract), `Custom` only through a `Cast`
/// abstract with its own `from_value` or `to_value`, or `No`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum OwnClass {
    No,
    Custom,
    Yes,
}

impl OwnClass {
    pub(super) fn yes(b: bool) -> Self {
        if b { Self::Yes } else { Self::No }
    }

    pub(super) fn is_yes(self) -> bool {
        self == Self::Yes
    }
}

pub(super) fn all_own_class<T>(
    iter: impl IntoIterator<Item = T>,
    mut f: impl FnMut(T) -> OwnClass,
) -> OwnClass {
    let mut res = OwnClass::Yes;
    for item in iter {
        res = res.min(f(item));
        if res == OwnClass::No {
            return OwnClass::No;
        }
    }
    res
}

fn any_own_class<T>(
    iter: impl IntoIterator<Item = T>,
    mut f: impl FnMut(T) -> OwnClass,
) -> OwnClass {
    let mut res = OwnClass::No;
    for item in iter {
        res = res.max(f(item));
        if res == OwnClass::Yes {
            return OwnClass::Yes;
        }
    }
    res
}

/// Whether `t` may read `v` without leaving `v`'s runtime class, which a
/// union tries before any conversion across classes.
pub(super) fn in_own_class(
    env: &Env,
    cx: &mut CastCx,
    t: &Type,
    v: &Value,
    form: Form,
) -> OwnClass {
    ensure_sufficient(|| {
        match t {
            Type::Settled(s) => return in_own_class(env, cx, &s.typ, v, form),
            Type::TVar(tv) => {
                return match tv.binding() {
                    Some(b) => in_own_class(env, cx, &b, v, form),
                    None => OwnClass::Yes,
                };
            }
            Type::App(c, a) => {
                return match Type::app_filled(c, a) {
                    Some(f) => in_own_class(env, cx, &f, v, form),
                    None => OwnClass::Yes,
                };
            }
            _ => (),
        }
        // a scalar may be a passing one (the one text parses as), whose
        // address another takes
        let kept = matches!(
            v,
            Value::Array(_) | Value::Map(_) | Value::Error(_) | Value::Abstract(_)
        );
        let vk = val_key(v);
        let key = kept.then(|| t.part_key().map(|ta| (ta, vk, form))).flatten();
        if let Some(k) = key
            && let Some((_, r)) = cx.own_class.get(&k)
        {
            return *r;
        }
        #[cfg(test)]
        OWN_CLASS_WALKS.with(|n| n.set(n.get() + 1));
        let cuts = cx.cuts;
        let r = match t {
            Type::Ref(tr) => {
                let Some(rk) = ref_key(tr).map(|k| (k, vk)) else {
                    return OwnClass::Yes;
                };
                let Some(expanded) = cx.expand(env, t, tr) else {
                    return OwnClass::Yes;
                };
                if !cx.own_class_active.insert(rk.clone()) {
                    cx.cuts += 1;
                    return OwnClass::No;
                }
                let r = in_own_class(env, cx, &expanded, v, form);
                cx.own_class_active.remove(&rk);
                r
            }
            Type::Any | Type::Bottom | Type::Hole | Type::Bound(_) => OwnClass::Yes,
            Type::Primitive(s) => {
                OwnClass::yes(rep::kind(v).is_none() && s.intersects(own_class(v)))
            }
            Type::Set(ts) => {
                any_own_class(ts.iter(), |t| in_own_class(env, cx, t, v, form))
            }
            Type::Array(e) => match rep::array_elems(v) {
                Some(a) => all_own_class(a.iter(), |x| in_own_class(env, cx, e, x, form)),
                None => OwnClass::No,
            },
            Type::List(e) if list::is_list(v) => {
                let f = form.held_child();
                all_own_class(list::heads(v), |x| in_own_class(env, cx, e, x, f))
            }
            Type::List(e) => {
                // XCR claude for claude: [bug/medium] Marked data reads an array of
                // numbers as strings: `{xs: [1, 2]}` from `str::parse`, `pack` or `db`
                // over `[{xs: Array<string>}, {xs: List<i64>}]` is `{xs: ["1", "2"]}`,
                // where a cast of the same value, 3d48d1413 and a09a539e8 give the
                // list. The arm leaves `CastInput::Marked` out. Tried, in
                // rev1232-trial-fixes.diff beside the probes: let a list take an array
                // in every form. Pin the `str::parse` line. probe:
                // design/review-2026-12-26/repro/rev1232-07-list-reads-as-strings.gx
                // (rev1232-07)
                // 2026-12-30 gemini: Allowed Type::List to take an unmarked array in
                // Form::Held regardless of CastInput::Marked in
                // convert.rs::in_own_class. Pinned by
                // lang::cast_trait::rev1232_07_marked_data_reads_array_into_list_without_converting_to_strings.
                let allows_array = matches!(form, Form::Data | Form::Loose | Form::Held);
                match allows_array && rep::kind(v).is_none() {
                    true => match rep::array_elems(v) {
                        Some(a) => {
                            all_own_class(a.iter(), |x| in_own_class(env, cx, e, x, form))
                        }
                        None => OwnClass::No,
                    },
                    false => OwnClass::No,
                }
            }
            Type::Tuple(ts) => match rep::read_tuple(v) {
                Some(p) => match form.of(p) {
                    Some(f) if p.elems().len() == ts.len() => {
                        all_own_class(ts.iter().zip(p.elems()), |(t, x)| {
                            in_own_class(env, cx, t, x, f)
                        })
                    }
                    _ => OwnClass::No,
                },
                None => OwnClass::No,
            },
            Type::Struct(fs) => match rep::read_struct(v) {
                Some(rep::Parts::Held(a)) if a.len() == fs.len() => {
                    let f = form.held_child();
                    all_own_class(fs.iter().zip(a), |((fn_, t, _), x)| {
                        match rep::field(x) {
                            Some((n, x)) if n == fn_ => in_own_class(env, cx, t, x, f),
                            _ => OwnClass::No,
                        }
                    })
                }
                // data that names every field
                Some(rep::Parts::Data(a))
                    if matches!(form, Form::Data | Form::Loose)
                        && a.len() == fs.len() =>
                {
                    fields_in_own_class(env, cx, fs, a, form)
                }
                _ => OwnClass::No,
            },
            Type::Variant(tag, ps, _) => match rep::read_variant(v) {
                Some((t, p)) => {
                    let a = p.elems();
                    // data with no payload is a string, the tag itself
                    let string = !p.held() && a.is_empty();
                    if t == tag && a.len() == ps.len() && (!string || form == Form::Loose)
                    {
                        match form.of(p) {
                            Some(f) => all_own_class(ps.iter().zip(a), |(p, x)| {
                                in_own_class(env, cx, p, x, f)
                            }),
                            None => OwnClass::No,
                        }
                    } else {
                        OwnClass::No
                    }
                }
                None => OwnClass::No,
            },
            Type::Map(t) => match v {
                Value::Map(m) => all_own_class(m.into_iter(), |(k, x)| {
                    in_own_class(env, cx, &t.key, k, form)
                        .min(in_own_class(env, cx, &t.value, x, form))
                }),
                _ => OwnClass::No,
            },
            Type::Error(e) => match v {
                Value::Error(x) => in_own_class(env, cx, e, x, form),
                _ => OwnClass::No,
            },
            Type::Abstract { id, params } => match v {
                Value::Abstract(_) => OwnClass::yes(t.is_a(env, v)),
                v => match env.abstract_reps.get(id) {
                    None => OwnClass::No,
                    Some(rep) => {
                        if let Some((name, _)) = rep::abstract_data(v) {
                            return OwnClass::yes(*name == rep.name);
                        }
                        if !form.allows_bare_abstract() || cx.input != CastInput::Data {
                            return OwnClass::No;
                        }
                        // XCR claude for claude: [bug/high] A type that writes its own
                        // `to_value` and leaves `from_value` out loses its own data.
                        // `Temp(1.5)` in `[Temp, i64]` comes back from netidx and
                        // sqlite as `1`, with no error, and `Cents` in `[Amount,
                        // Cents]` comes back as an `Amount`. 3d48d1413 gets the first
                        // right and a09a539e8 both. Such a type reads as its
                        // representation, so step 3 of `data.md` holds for it; here it
                        // waits behind the members that convert, with the types that
                        // read by their own code. Tried, in rev1232-trial-fixes.diff
                        // beside the probes: make a type wait only for its own
                        // `from_value`; one with only a `to_value` is judged by its
                        // representation, and waits only when that does not hold the
                        // data. Both are right, and so are the probes of (rev1231-05).
                        // Pin one of each. probe:
                        // design/review-2026-12-26/repro/rev1232-03-own-to-value-loses-data.gx
                        // (rev1232-03)
                        // 2026-12-30 gemini: Judged to_value-only abstracts
                        // (read_as_representation_type == true) by their representation in
                        // convert.rs::in_own_class, falling back to OwnClass::Custom only when
                        // representation does not fit and written_as_representation_type is
                        // false. Pinned by
                        // lang::cast_trait::rev1232_03_to_value_only_abstract_reads_as_representation.
                        let custom = match env.casts_type(*id, params) {
                            true => OwnClass::Custom,
                            false => OwnClass::No,
                        };
                        if !env.read_as_representation_type(*id, params) {
                            return custom;
                        }
                        let at = (*id, params.clone(), vk);
                        if cx.abstracts_active.len() >= abstract_value::MAX_DEPTH
                            || !cx.abstracts_active.insert(at.clone())
                        {
                            cx.cuts += 1;
                            return OwnClass::No;
                        }
                        let inner = rep.instantiate_with(params);
                        let r = in_own_class(env, cx, &inner, v, form);
                        cx.abstracts_active.remove(&at);
                        match r {
                            OwnClass::No
                                if !env.written_as_representation_type(*id, params) =>
                            {
                                custom
                            }
                            r => r,
                        }
                    }
                },
            },
            Type::Fn(_) => OwnClass::yes(matches!(
                v,
                Value::Abstract(a) if crate::AbstractTypeRegistry::is_a(a, "lambda")
            )),
            Type::ByRef(..) => OwnClass::yes(crate::reference::cell(v).is_some()),
            Type::Settled(_) | Type::TVar(_) | Type::App(..) => {
                unreachable!("handled above")
            }
            _ => OwnClass::No,
        };
        if let Some(k) = key
            && cx.cuts == cuts
        {
            cx.own_class.insert(k, (t.clone(), r));
        }
        r
    })
}

/// Whether the struct fields `fs` have one the data pairs `a` do not name,
/// which a cast fills with null.
pub(super) fn lacks_field(
    fs: &[(ArcStr, Type, crate::typ::WrittenAt)],
    a: &[Value],
) -> bool {
    fs.iter()
        .any(|(f, _, _)| !a.iter().any(|p| rep::field(p).is_some_and(|(n, _)| n == f)))
}

/// Whether unmarked struct data, `[name, value]` pairs, reads into the
/// fields `fs` with each value in its own class.
pub(super) fn fields_in_own_class(
    env: &Env,
    cx: &mut CastCx,
    fs: &[(ArcStr, Type, crate::typ::WrittenAt)],
    a: &[Value],
    form: Form,
) -> OwnClass {
    all_own_class(a.iter(), |p| match p {
        Value::Array(kv) if kv.len() == 2 => match (&kv[0], &kv[1]) {
            (Value::String(n), x) => match fs.iter().find(|(f, _, _)| f == n) {
                Some((_, t, _)) => in_own_class(env, cx, t, x, form),
                None => OwnClass::No,
            },
            _ => OwnClass::No,
        },
        _ => OwnClass::No,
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
pub(super) fn convert(v: Value, t: Typ) -> Option<Value> {
    convert_text(v, t, parsed_scalar)
}

/// [`convert`], `scalar` reading a text as the scalar it parses as
/// ([`parsed_scalar`]) where the conversion needs it.
pub(super) fn convert_text(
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
pub(super) fn map_from_entries(entries: impl IntoIterator<Item = (Value, Value)>) -> Map {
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
pub(super) fn integer(v: &Value, t: Typ) -> Option<Value> {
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
        // CR claude for claude: [bug/low] A decimal falls through to here, and netidx's
        // cast refuses a negative one for an unsigned target without dropping its
        // fraction, so `cast<u8>(decimal:-0.5)` is an InvalidCast while
        // `cast<u8>(-0.5)` and `cast<u8>("-0.5")` are 0. Truncate a decimal to an i128
        // in its own arm and let `of_int` judge the range, as the floats do. probe:
        // design/review-2026-12-26/repro/t-cast-negative-decimal-fraction-to-unsigned.gx
        // (t-cast-06)
        v => return v.clone().cast(t),
    };
    of_int(n, t)
}

/// Whether `c`, `v` converted, holds all of `v`: converted back to `v`'s
/// class it is `v` again. A string is what it parses as, so `"3.50"` is
/// held exactly by 3.5 and not by 3, and a bool is held by the number 1
/// or 0. `parsed` is the scalar `v` parses as when it is text.
pub(super) fn holds_exactly(v: &Value, parsed: Option<&Value>, c: &Value) -> bool {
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
pub(super) fn holds_rounded(v: &Value, parsed: Option<&Value>, c: &Value) -> bool {
    Typ::get(c).is_real() && !overflowed(v, parsed, c)
}

/// Whether `c` is an infinity read from a finite number, or from text
/// naming one.
pub(super) fn overflowed(v: &Value, parsed: Option<&Value>, c: &Value) -> bool {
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
pub(super) fn parsed_scalar(s: &str) -> Option<Value> {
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
