use super::{
    PrintFlag, Type,
    cast::{IsAFlags, IsAHist},
};
use crate::{
    AbstractTypeRegistry, abstract_value, env::Env, expr::print::Literal, list, rep,
    typ::format_with_flags,
};
use enumflags2::BitFlags;
use netidx_value::{NakedValue, Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::fmt::{self, Write as _};

/// A value with its type, used for formatting.
pub struct TVal<'a> {
    pub env: &'a Env,
    pub typ: &'a Type,
    pub v: &'a Value,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum PrintContext {
    Scalar,
    Composite,
    Diagnostic,
}

impl PrintContext {
    fn nested(self) -> Self {
        match self {
            Self::Diagnostic => self,
            _ => Self::Composite,
        }
    }
}

/// The type-blind formatter. Composite leaves retain their literal types;
/// the explicit stack bounds native stack use for arbitrary value nesting.
pub(crate) fn fmt_naked(f: &mut dyn fmt::Write, v: &Value) -> fmt::Result {
    fmt_value(f, v, PrintContext::Scalar)
}

/// [`fmt_naked`] starting in composite context, for an abstract payload
/// formatted directly through `Debug`.
pub(crate) fn fmt_naked_composite(f: &mut dyn fmt::Write, v: &Value) -> fmt::Result {
    fmt_value(f, v, PrintContext::Composite)
}

/// `v` as `println` shows a value with no static type.
pub struct Naked<'a>(pub &'a Value);

impl Naked<'_> {
    /// Format `self.0` into `f`, capping the walk at `cap` values and
    /// truncating oversized string/bytes leaves so formatting stays bounded.
    pub fn fmt_capped(&self, f: &mut dyn fmt::Write, cap: usize) -> fmt::Result {
        fmt_naked_capped(f, self.0, cap, PrintContext::Scalar)
    }
}

impl fmt::Display for Naked<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt_naked(f, self.0)
    }
}

/// A scalar as a plain print writes it: a whole finite float keeps its
/// point (`3.0`), so the text reads back as a float; anything else prints
/// as netidx prints it without its type.
pub struct PlainScalar<'a>(pub &'a Value);

impl fmt::Display for PlainScalar<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            Value::F64(v) if v.is_finite() && v.fract() == 0. => write!(f, "{v}.0"),
            Value::F32(v) if v.is_finite() && v.fract() == 0. => write!(f, "{v}.0"),
            v => write!(f, "{}", NakedValue(v)),
        }
    }
}

/// The bytes of a string leaf a capped walk writes.
const MAX_LEAF: usize = 256;

fn fmt_value(f: &mut dyn fmt::Write, v: &Value, context: PrintContext) -> fmt::Result {
    fmt_naked_capped(f, v, usize::MAX, context)
}

/// `cap` bounds the number of values written before the walk stops
/// with a `…` (unbalanced by design: a truncated diagnostic dump); a
/// capped walk also cuts a long string leaf. Each open array or map is a
/// cursor, so the work is bounded by what is written.
fn fmt_naked_capped(
    f: &mut dyn fmt::Write,
    v: &Value,
    mut cap: usize,
    mut context: PrintContext,
) -> fmt::Result {
    type MapIter<'a> = <&'a netidx_value::Map as IntoIterator>::IntoIter;
    enum Open<'a> {
        Restore(PrintContext),
        Close(PrintContext, &'static str),
        Seq { elems: &'a [Value], i: usize, close: &'static str },
        Fields(&'a [Value], usize),
        List { cur: &'a Value, first: bool },
        Map { pairs: MapIter<'a>, first: bool, value: Option<&'a Value> },
    }
    let capped = cap != usize::MAX;
    let mut stack: SmallVec<[Open; 16]> = SmallVec::new();
    let mut next = Some(v);
    loop {
        if let Some(v) = next.take() {
            if cap == 0 {
                return write!(f, "…");
            }
            cap -= 1;
            match v {
                Value::Array(a) => match rep::kind(v) {
                    None => {
                        write!(f, "[")?;
                        stack.push(Open::Seq { elems: &a[..], i: 0, close: "]" });
                    }
                    Some(rep::Kind::Tuple) => {
                        write!(f, "(")?;
                        let elems = rep::tuple_elems(v).unwrap_or_default();
                        stack.push(Open::Seq { elems, i: 0, close: ")" });
                    }
                    Some(rep::Kind::Struct) => {
                        write!(f, "{{")?;
                        stack.push(Open::Fields(
                            rep::struct_fields(v).unwrap_or_default(),
                            0,
                        ));
                    }
                    Some(rep::Kind::Variant) => match rep::variant(v) {
                        Some((tag, [])) => write!(f, "`{tag}")?,
                        Some((tag, payload)) => {
                            write!(f, "`{tag}(")?;
                            stack.push(Open::Seq { elems: payload, i: 0, close: ")" });
                        }
                        None => write!(f, "`?")?,
                    },
                    Some(rep::Kind::List) => {
                        write!(f, "[<")?;
                        stack.push(Open::List { cur: v, first: true });
                    }
                    Some(rep::Kind::Abstract) => match rep::abstract_data(v) {
                        Some((name, _)) if capped => write!(f, "{name}(…)")?,
                        Some((name, data)) => {
                            write!(f, "{name}(")?;
                            stack.push(Open::Close(context, ")"));
                            context = context.nested();
                            next = Some(data);
                        }
                        None => write!(f, "#abstract")?,
                    },
                },
                Value::Error(e) => {
                    write!(f, "error:")?;
                    stack.push(Open::Restore(context));
                    context = PrintContext::Diagnostic;
                    next = Some(e);
                }
                Value::Map(m) => {
                    write!(f, "{{")?;
                    stack.push(Open::Map {
                        pairs: m.into_iter(),
                        first: true,
                        value: None,
                    });
                }
                Value::String(s) if capped && s.len() > MAX_LEAF => {
                    let mut end = MAX_LEAF;
                    while !s.is_char_boundary(end) {
                        end -= 1;
                    }
                    let cut = Value::String(s[..end].into());
                    if context != PrintContext::Diagnostic
                        && (context == PrintContext::Composite || !stack.is_empty())
                    {
                        write!(f, "{}…", Literal(&cut))?
                    } else {
                        write!(f, "{}…", NakedValue(&cut))?
                    }
                }
                Value::Bytes(b) if capped && b.len() > MAX_LEAF => {
                    let cut = Value::Bytes(b.slice(..MAX_LEAF).into());
                    if context != PrintContext::Diagnostic {
                        write!(f, "{}…", Literal(&cut))?
                    } else {
                        write!(f, "{}…", PlainScalar(&cut))?
                    }
                }
                // a capped print is a message, where an untyped payload
                // could show a reference's session id
                v @ Value::Abstract(a) => match abstract_value::get(v) {
                    Some(g) if capped => match g.displayed() {
                        Some(d) => write!(f, "{d}")?,
                        None => write!(f, "{}(…)", g.name)?,
                    },
                    Some(g) => match g.displayed() {
                        Some(d) => f.write_str(&d)?,
                        None => {
                            write!(f, "{}(", g.name)?;
                            stack.push(Open::Close(context, ")"));
                            context = context.nested();
                            next = Some(&g.payload);
                        }
                    },
                    None if crate::reference::cell(v).is_some() => write!(f, "&ref")?,
                    None if AbstractTypeRegistry::is_a(a, "lambda") => {
                        let mut s: LPooled<String> = LPooled::take();
                        let _ = write!(&mut *s, "{a:?}");
                        let inner = s
                            .strip_prefix("Abstract(")
                            .and_then(|s| s.strip_suffix(')'))
                            .unwrap_or(&s);
                        if capped && inner.len() > MAX_LEAF {
                            let mut end = MAX_LEAF;
                            while !inner.is_char_boundary(end) {
                                end -= 1;
                            }
                            write!(f, "{}…", &inner[..end])?
                        } else {
                            f.write_str(inner)?
                        }
                    }
                    None => write!(f, "{}", NakedValue(v))?,
                },
                Value::Bytes(_) if context != PrintContext::Diagnostic => {
                    write!(f, "{}", Literal(v))?
                }
                v if context != PrintContext::Diagnostic
                    && (context == PrintContext::Composite || !stack.is_empty())
                    && (matches!(v, Value::String(_))
                        || (Typ::get(v).is_number()
                            && !matches!(v, Value::I64(_) | Value::F64(_)))) =>
                {
                    write!(f, "{}", Literal(v))?;
                }
                Value::Decimal(d) => write!(f, "{d}")?,
                v => write!(f, "{}", PlainScalar(v))?,
            }
            continue;
        }
        match stack.last_mut() {
            None => return Ok(()),
            Some(Open::Restore(saved)) => {
                context = *saved;
                stack.pop();
            }
            Some(Open::Close(saved, close)) => {
                write!(f, "{close}")?;
                context = *saved;
                stack.pop();
            }
            Some(Open::Seq { elems, i, close }) => match elems.get(*i) {
                Some(v) => {
                    if *i > 0 {
                        write!(f, ", ")?
                    }
                    *i += 1;
                    next = Some(v)
                }
                None => {
                    write!(f, "{close}")?;
                    stack.pop();
                }
            },
            Some(Open::Fields(fields, i)) => match fields.get(*i) {
                Some(fv) => {
                    if *i > 0 {
                        write!(f, ", ")?
                    }
                    *i += 1;
                    match rep::field(fv) {
                        Some((name, v)) => {
                            write!(f, "{name}: ")?;
                            next = Some(v)
                        }
                        None => next = Some(fv),
                    }
                }
                None => {
                    write!(f, "}}")?;
                    stack.pop();
                }
            },
            Some(Open::List { cur, first }) => match list::split(cur) {
                Some((h, t)) => {
                    if !*first {
                        write!(f, ", ")?
                    }
                    *first = false;
                    *cur = t;
                    next = Some(h)
                }
                None => {
                    write!(f, ">]")?;
                    stack.pop();
                }
            },
            Some(Open::Map { pairs, first, value }) => match value.take() {
                Some(v) => {
                    write!(f, " => ")?;
                    next = Some(v)
                }
                None => match pairs.next() {
                    Some((k, v)) => {
                        if !*first {
                            write!(f, ", ")?
                        }
                        *first = false;
                        *value = Some(v);
                        next = Some(k)
                    }
                    None => {
                        write!(f, "}}")?;
                        stack.pop();
                    }
                },
            },
        }
    }
}

/// Bounded-prefix Display of a value, for diagnostics.
pub struct NakedPrefix<'a>(pub &'a Value);

impl fmt::Display for NakedPrefix<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt_naked_capped(f, self.0, 128, PrintContext::Diagnostic)
    }
}

/// Whether `v` has the outer runtime form of the head `t`; true where
/// the form says nothing.
pub(super) fn has_form(t: &Type, v: &Value) -> bool {
    match (t, v) {
        (Type::Array(_), v) => rep::array_elems(v).is_some(),
        (Type::List(_), v) => list::is_list(v),
        (Type::Tuple(ts), v) => rep::tuple_elems(v).is_some_and(|a| a.len() == ts.len()),
        (Type::Struct(fs), v) => {
            rep::struct_fields(v).is_some_and(|a| a.len() == fs.len())
        }
        (Type::Variant(tag, ps, _), v) => rep::is_variant(v, tag, ps.len()),
        (Type::Map { .. }, Value::Map(_))
        | (Type::Error(_), Value::Error(_))
        | (Type::Abstract { .. }, Value::Abstract(_)) => true,
        (Type::Primitive(p), v) => rep::kind(v).is_none() && p.contains(Typ::get(v)),
        (Type::Map { .. } | Type::Error(_) | Type::Abstract { .. }, _) => false,
        _ => true,
    }
}

/// The member of `ts` a value known to belong to one of them belongs
/// to: the one whose shape admits it when that is one member, else the
/// first strict match, else the first structured plain match, else the
/// first plain match.
pub fn member_of(env: &Env, ts: &[Type], v: &Value) -> Option<usize> {
    member_of_in(env, ts, v, &mut MemberHist::default())
}

/// The matches that place a value in a member, remembered for values that
/// outlive them.
#[derive(Default)]
pub(super) struct MemberHist {
    strict: IsAHist,
    plain: IsAHist,
}

/// [`member_of`], remembering its matches in `hist`.
pub(super) fn member_of_in(
    env: &Env,
    ts: &[Type],
    v: &Value,
    hist: &mut MemberHist,
) -> Option<usize> {
    let MemberHist { strict, plain } = hist;
    let mut admits = ts.iter().enumerate().filter(|(_, t)| has_form(t, v));
    match (admits.next(), admits.next()) {
        (Some((i, _)), None) => return Some(i),
        (None, _) => return None,
        (Some(_), Some(_)) => (),
    }
    let blind = |t: &Type| {
        t.with_deref(|t| matches!(t, None | Some(Type::Any) | Some(Type::Bottom)))
    };
    ts.iter().position(|t| t.is_a_int(env, strict, IsAFlags::Strict.into(), v)).or_else(
        || {
            let mut is_a = |t: &Type| t.is_a_int(env, plain, BitFlags::empty(), v);
            ts.iter()
                .position(|t| !blind(t) && is_a(t))
                .or_else(|| ts.iter().position(is_a))
        },
    )
}

impl<'a> fmt::Display for TVal<'a> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if crate::dbgenv::graphix_dbg_tval() {
            format_with_flags(PrintFlag::DerefTVars, || {
                eprintln!("TVAL typ={} v={}", self.typ, NakedPrefix(self.v));
            });
        }
        fmt_naked(f, self.v)
    }
}

#[cfg(test)]
#[path = "tval_test.rs"]
mod test;
