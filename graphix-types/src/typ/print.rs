use crate::{
    PRINT_FLAGS, PrintFlag, Restore, SourcePosition,
    expr::{
        TypeNote, TypeNotes, WrittenAt,
        print::{PrettyBuf, PrettyDisplay, item_end, item_sep, write_comments},
    },
    print_as_written,
    typ::{Bound, Mutability, Type, TypeRef, strictly_identical, tvar::Printing},
};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::Cell,
    fmt::{self, Write},
};

/// A set's members in print order: canonical, or under `AsWritten` the
/// members nobody wrote first and then the written ones as written.
fn set_members(s: &[Type]) -> SmallVec<[&Type; 16]> {
    let mut members: SmallVec<[&Type; 16]> = s.iter().collect();
    if print_as_written() {
        members.sort_by_key(|t| t.written_at().map(|p| (p.line, p.column)));
    }
    members
}

impl Type {
    /// Where a union's member was written, for the members that record
    /// it: a variant and a named type.
    pub fn written_at(&self) -> Option<SourcePosition> {
        match self {
            Type::Variant(_, _, at) => at.get(),
            Type::Ref(r) => r.pos,
            _ => None,
        }
    }
}

/// The named classes of primitives, a class before any class inside it.
const CLASSES: [(fn() -> BitFlags<Typ>, &str); 6] = [
    (Typ::number, "Number"),
    (Typ::real, "Real"),
    (Typ::float, "Float"),
    (Typ::integer, "Int"),
    (Typ::unsigned_integer, "Uint"),
    (Typ::signed_integer, "Sint"),
];

/// Each of `items`, `, ` between them.
fn write_list<T: fmt::Display>(
    f: &mut fmt::Formatter<'_>,
    items: impl IntoIterator<Item = T>,
) -> fmt::Result {
    for (i, t) in items.into_iter().enumerate() {
        if i > 0 {
            write!(f, ", ")?
        }
        write!(f, "{t}")?
    }
    Ok(())
}

/// Each of `items` on its own line, one level in, `,` after all but the
/// last, with the comments `note` finds for it.
fn pretty_items<'a, T>(
    buf: &mut PrettyBuf,
    items: impl IntoIterator<Item = T>,
    note: impl Fn(&T) -> Option<&'a TypeNote>,
    mut item: impl FnMut(&mut PrettyBuf, T) -> fmt::Result,
) -> fmt::Result {
    buf.nested(|buf| {
        let mut prev: Option<&TypeNote> = None;
        for (i, it) in items.into_iter().enumerate() {
            let n = note(&it);
            if i > 0 {
                item_sep(buf, ",", prev.and_then(|p| p.comments.eol.text()))?
            }
            if let Some(n) = n {
                write_comments(buf, n.comments.above.lines())?
            }
            item(buf, it)?;
            prev = n;
        }
        match prev {
            Some(p) => item_end(buf, p.comments.eol.text(), p.below.lines()),
            None => Ok(()),
        }
    })
}

/// Each of `items` on its own line, one level in, `,` after all but the
/// last.
fn pretty_list<'a>(
    buf: &mut PrettyBuf,
    items: impl IntoIterator<Item = &'a Type>,
) -> fmt::Result {
    pretty_items(buf, items, |_| None, |buf, t| t.fmt_pretty(buf))
}

/// The note on what was written at `at`.
fn noted(notes: Option<&TypeNotes>, at: Option<SourcePosition>) -> Option<&TypeNote> {
    notes.zip(at).and_then(|(notes, at)| notes.at(at))
}

/// `t` beside `notes`, when its definition keeps any.
fn pretty_child(buf: &mut PrettyBuf, t: &Type, notes: Option<&TypeNotes>) -> fmt::Result {
    match notes {
        Some(notes) => Noted(t, notes).fmt_pretty(buf),
        None => t.fmt_pretty(buf),
    }
}

/// A type beside the comments its definition keeps on its fields and
/// members, which print only as written.
pub struct Noted<'a>(pub &'a Type, pub &'a TypeNotes);

impl fmt::Display for Noted<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl PrettyDisplay for Noted<'_> {
    fn decorated(&self) -> bool {
        print_as_written() && self.1.any_in(self.0)
    }

    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        self.0.pretty(buf, Some(self.1))
    }
}

/// A primitive set; `bracketed` is false for a member of a larger set,
/// whose brackets already hold it.
fn write_primitives(
    f: &mut fmt::Formatter<'_>,
    mut s: BitFlags<Typ>,
    bracketed: bool,
) -> fmt::Result {
    let replace = PRINT_FLAGS.get().contains(PrintFlag::ReplacePrims);
    if replace && let Some((_, name)) = CLASSES.iter().find(|(c, _)| s == c()) {
        return write!(f, "{name}");
    }
    match s.len() {
        0 => write!(f, "[]"),
        1 => write!(f, "{}", s.iter().next().unwrap()),
        _ => {
            if bracketed {
                write!(f, "[")?;
            }
            let mut names: SmallVec<[&str; 8]> = SmallVec::new();
            if replace {
                for (class, name) in CLASSES.iter() {
                    if s.contains(class()) {
                        s.remove(class());
                        names.push(name)
                    }
                }
            }
            write_list(f, names.iter().copied().chain(s.iter().map(|t| t.name())))?;
            if bracketed {
                write!(f, "]")?;
            }
            Ok(())
        }
    }
}

/// A member of a set as it prints between the set's brackets.
struct SetMember<'a>(&'a Type);

impl fmt::Display for SetMember<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            Type::Primitive(p) => write_primitives(f, *p, false),
            t => write!(f, "{t}"),
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if SHOWN.get() == usize::MAX && crate::print_standing() {
            return write_capped(f, self, Brief::MOST);
        }
        let _printing = Printing::enter(|| self.clone());
        crate::stack::ensure_sufficient(|| self.fmt_inner(f))
    }
}

/// A type in a diagnostic: its first [`Brief::BYTES`] as printed under the
/// current flags, tvars dereferenced. A type that shares its parts prints
/// as a tree, 2^depth long, and the printer stops at the first write
/// refused; a union's members print into scratch no further than the cap
/// needs ([`write_deref_set`]). Any other print where cells print as they
/// stand (a message, the REPL's type, a hover) is cut at [`Brief::MOST`].
pub struct Brief<'a>(pub &'a Type);

impl Brief<'_> {
    pub const BYTES: usize = 512;
    pub const MOST: usize = 1 << 16;
    /// The longest declaration a refusal writes for a program to copy.
    pub const DECLARATION: usize = 1024;

    /// `typ` as printed under the current flags, `None` where it is
    /// longer than `bytes`; the print stops at the first byte past them.
    pub fn within(typ: &Type, bytes: usize) -> Option<CompactString> {
        struct Limit {
            out: CompactString,
            left: usize,
        }
        impl Write for Limit {
            fn write_str(&mut self, s: &str) -> fmt::Result {
                self.left = self.left.checked_sub(s.len()).ok_or(fmt::Error)?;
                self.out.push_str(s);
                Ok(())
            }
        }
        let mut limit = Limit { out: CompactString::new(""), left: bytes };
        let _shown = Restore::replace(&SHOWN, SHOWN.get().min(bytes));
        write!(limit, "{typ}").ok().map(|()| limit.out)
    }
}

impl fmt::Display for Brief<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let flags = PRINT_FLAGS.get() | PrintFlag::DerefTVars;
        crate::format_with_flags(flags, || write_capped(f, self.0, Self::BYTES))
    }
}

/// Like [`Brief`], capped at [`Brief::BYTES`] under the current print flags
/// without adding [`PrintFlag::DerefTVars`].
pub(crate) struct BriefAsIs<'a>(pub &'a Type);

impl fmt::Display for BriefAsIs<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write_capped(f, self.0, Brief::BYTES)
    }
}

/// `typ`'s first `bytes` as printed under the current flags, then `…`
/// where it was cut.
fn write_capped(f: &mut fmt::Formatter<'_>, typ: &Type, bytes: usize) -> fmt::Result {
    struct Capped<'a, 'b> {
        f: &'a mut fmt::Formatter<'b>,
        left: usize,
    }
    impl Write for Capped<'_, '_> {
        fn write_str(&mut self, s: &str) -> fmt::Result {
            if s.len() <= self.left {
                self.left -= s.len();
                return self.f.write_str(s);
            }
            let mut end = self.left;
            while !s.is_char_boundary(end) {
                end -= 1;
            }
            self.left = 0;
            self.f.write_str(&s[..end])?;
            Err(fmt::Error)
        }
    }
    let mut capped = Capped { f, left: bytes };
    let _shown = Restore::replace(&SHOWN, SHOWN.get().min(bytes));
    match write!(capped, "{typ}") {
        Err(_) if capped.left == 0 => capped.f.write_str("…"),
        r => r,
    }
}

thread_local! {
    /// No less than what the capped print being written still shows;
    /// unbounded outside one.
    static SHOWN: Cell<usize> = const { Cell::new(usize::MAX) };
    /// A part of a member prints alone to be compared ([`Parts`]): a union
    /// refuses to print, since it would print each of its members.
    static ALONE: Cell<bool> = const { Cell::new(false) };
}

#[cfg(test)]
thread_local! {
    pub(super) static MEMBER_PRINTS: Cell<usize> = const { Cell::new(0) };
}

/// A union's scratch: it takes writes while its text is no longer than
/// `cap`, the write that passes it whole, and refuses every one after.
struct Scratch<'a> {
    text: &'a mut String,
    cap: usize,
}

impl Write for Scratch<'_> {
    fn write_str(&mut self, s: &str) -> fmt::Result {
        if self.text.len() > self.cap {
            return Err(fmt::Error);
        }
        self.text.push_str(s);
        Ok(())
    }
}

/// A struct type's fields in print order: as written under `AsWritten`.
fn struct_fields(
    ts: &[(ArcStr, Type, WrittenAt)],
) -> SmallVec<[&(ArcStr, Type, WrittenAt); 16]> {
    let mut written: SmallVec<[_; 16]> = ts.iter().collect();
    if print_as_written() {
        written.sort_by_key(|(_, _, at)| at.order());
    }
    written
}

impl Type {
    fn fmt_inner(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Abstract { id, params } => {
                match id.name() {
                    Some(name) => write!(f, "{name}")?,
                    None if params.is_empty() => return write!(f, "abstract"),
                    None => write!(f, "<abstract#{}>", id.0)?,
                }
                if !params.is_empty() {
                    write!(f, "<")?;
                    write_list(f, params.iter())?;
                    write!(f, ">")?;
                }
                Ok(())
            }
            Self::App(c, a) => match Type::app_filled(c, a) {
                Some(filled) => write!(f, "{filled}"),
                // CR claude for claude: [bug/medium] A constructor cell that holds only
                // a lower bound is not filled here, and that is what a function over
                // `Collection` returns, so a refusal prints solver cells instead of the
                // type. With `let double = |c: Collection<i64>| Collection::map(c, |x|
                // x * 2)`, `str::len(double([1, 2]))` says "string does not contain
                // 'self: unbound within Collection & '#c: unbound within Collection
                // above Array<'_> above ..", where the same function with `c`
                // unannotated says `Array<..>`. Where the open constructor has one
                // lower bound, follow it and fill it with the argument before printing.
                // probe:
                // design/review-2026-12-26/repro/t-typ-print-app-ctor-lower-unfilled.sh
                // (t-typ-print-05)
                None => write!(f, "{c}<{a}>"),
            },
            Self::Hole => write!(f, "'_"),
            Self::Bound(Bound::Concrete) => write!(f, "Concrete"),
            Self::Bound(Bound::Data) => write!(f, "Data"),
            Self::Bound(Bound::Function) => write!(f, "Function"),
            Self::Bound(Bound::Singleton) => write!(f, "Singleton"),
            Self::Bound(Bound::OneNumber) => write!(f, "OneNumber"),
            Self::Bound(Bound::NoError) => write!(f, "NoError"),
            Self::Bound(Bound::NoFun) => write!(f, "NoFun"),
            Self::Bound(Bound::Discernible) => write!(f, "Discernible"),
            Self::Bound(Bound::Ordered) => write!(f, "Ordered"),
            Self::Bound(Bound::PackData) => write!(f, "PackData"),
            Self::Bound(Bound::JsonData) => write!(f, "JsonData"),
            Self::Bound(Bound::TomlData) => write!(f, "TomlData"),
            Self::Bottom => write!(f, "_"),
            Self::Any => write!(f, "Any"),
            Self::Ref(tr) => {
                let TypeRef { name, params, .. } = &**tr;
                write!(f, "{name}")?;
                if !params.is_empty() {
                    write!(f, "<")?;
                    write_list(f, params.iter())?;
                    write!(f, ">")?;
                }
                Ok(())
            }
            Self::TVar(tv) => write!(f, "{tv}"),
            Self::Rigid(r) => write!(f, "{r}"),
            Self::Scheme(sr) => write!(f, "{sr}"),
            Self::Settled(s) => {
                if PRINT_FLAGS.get().contains(PrintFlag::DerefTVars)
                    && s.is_bottom()
                    && !s.name.starts_with('_')
                    && !crate::is_lowered(&s.name)
                {
                    write!(f, "'{}: {}", super::tvar::ShortName(&s.name), s.typ)
                } else {
                    write!(f, "{}", s.typ)
                }
            }
            Self::Local(slot) => write!(f, "'#{slot}"),
            Self::Param(name) if &**name == "self" => write!(f, "self"),
            Self::Param(name) => write!(f, "'{name}"),
            Self::Fn(t) => write!(f, "{t}"),
            Self::Error(t) => write!(f, "Error<{t}>"),
            Self::Array(t) => write!(f, "Array<{t}>"),
            Self::List(t) => write!(f, "List<{t}>"),
            Self::Map(m) => write!(f, "Map<{}, {}>", m.key, m.value),
            Self::ByRef(m, t) => write!(f, "{}{t}", m.prefix()),
            Self::Tuple(ts) => {
                write!(f, "(")?;
                write_list(f, ts.iter())?;
                write!(f, ")")
            }
            Self::Variant(tag, ts, _) if ts.is_empty() => write!(f, "`{tag}"),
            Self::Variant(tag, ts, _) => {
                write!(f, "`{tag}(")?;
                write_list(f, ts.iter())?;
                write!(f, ")")
            }
            Self::Struct(ts) => {
                write!(f, "{{ ")?;
                /// `name: type`
                struct Field<'a>(&'a ArcStr, &'a Type);
                impl fmt::Display for Field<'_> {
                    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                        write!(f, "{}: {}", self.0, self.1)
                    }
                }
                write_list(
                    f,
                    struct_fields(ts).into_iter().map(|(n, t, _)| Field(n, t)),
                )?;
                write!(f, " }}")
            }
            Self::Set(s) if crate::print_standing() => write_deref_set(f, s),
            Self::Set(s) => {
                write!(f, "[")?;
                write_list(f, set_members(s).into_iter().map(SetMember))?;
                write!(f, "]")
            }
            Self::Primitive(s) => write_primitives(f, *s, true),
        }
    }
}

/// Flatten direct `Set` and held-`TVar` members for standing-set printing,
/// visiting each shared `Set` or cell at most once so DAGs stay linear.
fn standing_members(s: &[Type], out: &mut Vec<Type>) {
    fn push(
        t: &Type,
        seen_cells: &mut SmallVec<[usize; 8]>,
        seen_sets: &mut SmallVec<[usize; 8]>,
        out: &mut Vec<Type>,
    ) {
        match t {
            Type::Set(inner) => {
                let addr = (**inner).as_ptr() as usize;
                if seen_sets.contains(&addr) {
                    return;
                }
                seen_sets.push(addr);
                for m in set_members(inner) {
                    push(m, seen_cells, seen_sets, out);
                }
            }
            Type::Settled(s) => push(&s.typ, seen_cells, seen_sets, out),
            Type::TVar(tv) => match tv.standing_parts() {
                Some((Some(b), _)) => {
                    let addr = tv.cell_addr();
                    if seen_cells.contains(&addr) {
                        return;
                    }
                    seen_cells.push(addr);
                    push(&b, seen_cells, seen_sets, out);
                }
                Some((None, below)) => {
                    let addr = tv.cell_addr();
                    if seen_cells.contains(&addr) {
                        return;
                    }
                    seen_cells.push(addr);
                    for l in below.iter() {
                        push(l, seen_cells, seen_sets, out);
                    }
                }
                None => out.push(t.clone()),
            },
            Type::Primitive(p) => {
                // CR claude for claude: [bug/low] Two primitive members merge only
                // where one contains the other, so sets that overlap print their shared
                // part twice: an array of a `[i64, null]` and a `[i64, string]` prints
                // as `Array<[i64, null, i64, string]>` in a refusal. Union `p` into the
                // first `Type::Primitive` already in `out`, else push it; that also
                // replaces the `retain_mut` pass below. probe:
                // design/review-2026-12-26/repro/t-typ-print-union-prim-twice.gx
                // (t-typ-print-07)
                if out.iter().any(|m| matches!(m, Type::Primitive(q) if q.contains(*p))) {
                    return;
                }
                let mut replaced = false;
                out.retain_mut(|m| match m {
                    Type::Primitive(q) if p.contains(*q) => {
                        if !replaced {
                            *m = Type::Primitive(*p);
                            replaced = true;
                            true
                        } else {
                            false
                        }
                    }
                    _ => true,
                });
                if !replaced {
                    out.push(t.clone());
                }
            }
            _ => out.push(t.clone()),
        }
    }
    let mut seen_cells = SmallVec::new();
    let mut seen_sets = SmallVec::new();
    for m in set_members(s) {
        push(m, &mut seen_cells, &mut seen_sets, out);
    }
}

/// A set printed where cells print as they stand
/// ([`crate::print_standing`]): a member identical to an earlier one (two
/// names of one cell), or printing as it does where either holds a cell
/// (two cells bound to one type), prints once, and a lone member prints
/// bare. A member that prints as a kept one by their parts ([`Parts`])
/// does not print, so a part many members share prints once. Any other
/// prints into scratch only as far as
/// the farther of what [`SHOWN`] reaches and the longest member kept,
/// past which it prints like none of them: a member whose text passes
/// that is kept as far as it printed, and once the kept text passes
/// [`SHOWN`] the next member that is not identical to one kept counts as
/// kept unprinted, since none of it shows.
pub(super) fn write_deref_set(f: &mut fmt::Formatter<'_>, s: &[Type]) -> fmt::Result {
    if ALONE.get() {
        return Err(fmt::Error);
    }
    let cap = SHOWN.get();
    let mut flat: LPooled<Vec<Type>> = LPooled::take();
    standing_members(s, &mut flat);
    let mut text: LPooled<String> = LPooled::take();
    let mut kept: SmallVec<[(&Type, usize, usize); 16]> = SmallVec::new();
    for t in flat.iter() {
        if kept.iter().any(|(k, _, _)| strictly_identical(k, t)) {
            continue;
        }
        let start = text.len();
        if start > cap {
            kept.push((t, start, start));
            break;
        }
        let as_kept = kept.iter().any(|&(k, a, b)| {
            Parts { text: &mut text, left: b - a }.members(k, t)
                && !(k.tvar_free() && t.tvar_free())
        });
        if as_kept {
            continue;
        }
        #[cfg(test)]
        MEMBER_PRINTS.with(|n| n.set(n.get() + 1));
        let longest = kept.iter().map(|(_, a, b)| b - a).max().unwrap_or(0);
        let reach = cap.max(start + longest);
        let printed = {
            let _shown = Restore::replace(&SHOWN, reach - start);
            write!(Scratch { text: &mut text, cap: reach }, "{}", SetMember(t))
        };
        if text.len() <= reach {
            printed?;
            let printed = &text[start..];
            let again = kept.iter().any(|(k, a, b)| {
                &text[*a..*b] == printed && !(k.tvar_free() && t.tvar_free())
            });
            if again {
                text.truncate(start);
                continue;
            }
        }
        kept.push((t, start, text.len()));
        if text.len() > cap && kept.len() > 1 {
            break;
        }
    }
    match &kept[..] {
        [(t @ Type::Primitive(_), _, _)] => write!(f, "{t}"),
        [(_, a, b)] => f.write_str(&text[*a..*b]),
        kept => {
            write!(f, "[")?;
            write_list(f, kept.iter().map(|(_, a, b)| &text[*a..*b]))?;
            write!(f, "]")
        }
    }
}

/// Whether a member prints as a kept one did, told from their parts, so
/// a part the two share prints for neither: one node prints as itself (a
/// var only under one name: two of one cell may print apart), and two of
/// one head as their parts do. A cell, or a part standing where the other
/// holds one, prints alone after `text` beside its counterpart, the two
/// within the `left` bytes the kept member's text leaves them, a union in
/// either refusing to print ([`ALONE`]). False where that cannot tell: two
/// heads, or a union, function or application that is not one node.
struct Parts<'a> {
    text: &'a mut String,
    left: usize,
}

impl Parts<'_> {
    /// Two members, neither a cell, whose text would be the member's.
    fn members(&mut self, k: &Type, t: &Type) -> bool {
        !matches!(k, Type::TVar(_)) && !matches!(t, Type::TVar(_)) && self.alike(k, t)
    }

    fn alike(&mut self, k: &Type, t: &Type) -> bool {
        let one_node = match (k, t) {
            (Type::TVar(a), Type::TVar(b)) => a.name == b.name && a.same_cell(b),
            _ => k.node_key().is_some_and(|a| t.node_key() == Some(a)),
        };
        if one_node {
            return true;
        }
        crate::stack::ensure_sufficient(|| match (k, t) {
            (Type::TVar(_), _) | (_, Type::TVar(_)) => self.print_alike(k, t),
            (Type::Tuple(a), Type::Tuple(b)) => self.all(a, b),
            (Type::Variant(x, a, _), Type::Variant(y, b, _)) => x == y && self.all(a, b),
            (Type::Struct(a), Type::Struct(b)) => {
                let (a, b) = (struct_fields(a), struct_fields(b));
                a.len() == b.len()
                    && a.iter()
                        .zip(&b)
                        .all(|((n, x, _), (m, y, _))| n == m && self.alike(x, y))
            }
            (Type::Array(a), Type::Array(b))
            | (Type::List(a), Type::List(b))
            | (Type::Error(a), Type::Error(b)) => self.alike(a, b),
            (Type::ByRef(m, a), Type::ByRef(n, b)) => m == n && self.alike(a, b),
            (Type::Map(a), Type::Map(b)) => {
                self.alike(&a.key, &b.key) && self.alike(&a.value, &b.value)
            }
            (Type::Ref(a), Type::Ref(b)) => {
                a.name == b.name && self.all(&a.params, &b.params)
            }
            (
                Type::Abstract { id: x, params: a },
                Type::Abstract { id: y, params: b },
            ) => x == y && self.all(a, b),
            (Type::Primitive(a), Type::Primitive(b)) => a == b,
            (Type::Bound(a), Type::Bound(b)) => a == b,
            (Type::Bottom, Type::Bottom)
            | (Type::Any, Type::Any)
            | (Type::Hole, Type::Hole) => true,
            _ => false,
        })
    }

    fn all(&mut self, a: &[Type], b: &[Type]) -> bool {
        a.len() == b.len() && a.iter().zip(b).all(|(a, b)| self.alike(a, b))
    }

    fn print_alike(&mut self, k: &Type, t: &Type) -> bool {
        // CR claude for claude: [perf/low] Comparing two members by printing them,
        // where a cell holds a union, prints the whole nest below again at each level:
        // k lookalike arms nested n deep cost about k^n prints for a message of a few
        // hundred bytes. A `select` of 8 arms `[x]` (or `(i, id(x))`) rebinding `x`
        // over 9 lines takes 6 s to refuse `let z: i64 = x`, and each line more
        // multiplies that by about 8; without the type error it checks in 0.14 s. Up to
        // about 5 such levels cost nothing, so no ordinary program meets it. D43 item 2
        // dropped `print-lookalike-copies-exp-01` because no program showed this cost,
        // and this one does. In these programs the arms share the cells below them, so
        // keeping each held cell's text once per message, keyed by the cell, would do;
        // one budget for all prints of a message would bound every shape. probe:
        // design/review-2026-12-26/repro/t-typ-print-lookalike-members-exp.py
        // (t-typ-print-02)
        let _alone = Restore::replace(&ALONE, true);
        let start = self.text.len();
        let kept =
            write!(Scratch { text: &mut *self.text, cap: start + self.left }, "{k}");
        let mid = self.text.len();
        let len = mid - start;
        let alike = kept.is_ok()
            && len <= self.left
            && write!(Scratch { text: &mut *self.text, cap: mid + len }, "{t}").is_ok()
            && self.text[mid..] == self.text[start..mid];
        self.text.truncate(start);
        if alike {
            self.left -= len;
        }
        alike
    }
}

/// Whether the type's text opens with a bracket that its last line
/// closes: `{`, `(`, `[`, `` `Tag( ``, `Array<`, `fn(`. The expression
/// printer's `opens_with_bracket`, for types.
fn opens_with_bracket(t: &Type) -> bool {
    match t {
        Type::Struct(_)
        | Type::Tuple(_)
        | Type::Set(_)
        | Type::Array(_)
        | Type::List(_)
        | Type::Error(_)
        | Type::Map { .. }
        | Type::Fn(_) => true,
        Type::Variant(_, args, _) => !args.is_empty(),
        Type::Ref(tr) => !tr.params.is_empty(),
        Type::ByRef(Mutability::Shared, t) => opens_with_bracket(t),
        Type::Settled(s) => opens_with_bracket(&s.typ),
        Type::ByRef(Mutability::Mut, _) => false,
        Type::Bottom
        | Type::Any
        | Type::Primitive(_)
        | Type::Param(_)
        | Type::Rigid(_)
        | Type::Scheme(_)
        | Type::Local(_)
        | Type::TVar(_)
        | Type::Abstract { .. }
        | Type::App(..)
        | Type::Hole
        | Type::Bound(_) => false,
    }
}

/// A lone argument that opens with a bracket hugs the brackets it
/// stands between, as a lone bracketed call argument does: `` `Tag({ ``,
/// `` `Outer(`Inner([ ``, `Array<{`.
fn pretty_lone_arg(
    buf: &mut PrettyBuf,
    open: &str,
    t: &Type,
    close: &str,
) -> fmt::Result {
    if opens_with_bracket(t) {
        write!(buf, "{open}")?;
        buf.with_tail(close.chars().count(), |buf| t.fmt_pretty(buf))?;
        buf.kill_newline();
        return writeln!(buf, "{close}");
    }
    writeln!(buf, "{open}")?;
    buf.nested(|buf| t.fmt_pretty(buf))?;
    writeln!(buf, "{close}")
}

impl PrettyDisplay for Type {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        let _printing = Printing::enter(|| self.clone());
        self.pretty(buf, None)
    }
}

impl Type {
    fn pretty(&self, buf: &mut PrettyBuf, notes: Option<&TypeNotes>) -> fmt::Result {
        match self {
            Self::Abstract { .. } | Self::App(..) | Self::Hole | Self::Bound(_) => {
                writeln!(buf, "{self}")
            }
            Self::Bottom => writeln!(buf, "_"),
            Self::Any => writeln!(buf, "Any"),
            Self::Ref(tr) => {
                let TypeRef { name, params, .. } = &**tr;
                match &params[..] {
                    [] => writeln!(buf, "{name}"),
                    [p] => pretty_lone_arg(buf, &format_compact!("{name}<"), p, ">"),
                    params => {
                        writeln!(buf, "{name}<")?;
                        pretty_list(buf, params.iter())?;
                        writeln!(buf, ">")
                    }
                }
            }
            Self::TVar(tv) => writeln!(buf, "{tv}"),
            Self::Rigid(r) => writeln!(buf, "{r}"),
            Self::Scheme(sr) => writeln!(buf, "{sr}"),
            Self::Settled(s) => {
                if PRINT_FLAGS.get().contains(PrintFlag::DerefTVars)
                    && s.is_bottom()
                    && !s.name.starts_with('_')
                    && !crate::is_lowered(&s.name)
                {
                    writeln!(buf, "'{}: {}", super::tvar::ShortName(&s.name), s.typ)
                } else {
                    s.typ.pretty(buf, notes)
                }
            }
            Self::Local(slot) => writeln!(buf, "'#{slot}"),
            Self::Param(name) if &**name == "self" => writeln!(buf, "self"),
            Self::Param(name) => writeln!(buf, "'{name}"),
            Self::Fn(t) => t.fmt_pretty(buf),
            Self::Error(t) => pretty_lone_arg(buf, "Error<", t, ">"),
            Self::Array(t) => pretty_lone_arg(buf, "Array<", t, ">"),
            Self::List(t) => pretty_lone_arg(buf, "List<", t, ">"),
            Self::Map(m) => {
                writeln!(buf, "Map<")?;
                buf.nested(|buf| {
                    m.key.fmt_pretty(buf)?;
                    buf.kill_newline();
                    writeln!(buf, ",")?;
                    m.value.fmt_pretty(buf)
                })?;
                writeln!(buf, ">")
            }
            Self::ByRef(m, t) => {
                write!(buf, "{}", m.prefix())?;
                t.fmt_pretty(buf)
            }
            Self::Tuple(ts) => {
                writeln!(buf, "(")?;
                pretty_list(buf, ts.iter())?;
                writeln!(buf, ")")
            }
            Self::Variant(tag, ts, _) if ts.is_empty() => writeln!(buf, "`{tag}"),
            Self::Variant(tag, ts, _) if ts.len() == 1 => {
                pretty_lone_arg(buf, &format_compact!("`{tag}("), &ts[0], ")")
            }
            Self::Variant(tag, ts, _) => {
                writeln!(buf, "`{tag}(")?;
                pretty_list(buf, ts.iter())?;
                writeln!(buf, ")")
            }
            Self::Struct(ts) => {
                writeln!(buf, "{{")?;
                pretty_items(
                    buf,
                    struct_fields(ts),
                    |(_, _, at)| noted(notes, at.get()),
                    |buf, (n, t, _)| {
                        write!(buf, "{n}: ")?;
                        // a bracketed value hugs its name; any other nests
                        if opens_with_bracket(t) {
                            pretty_child(buf, t, notes)
                        } else {
                            buf.nested(|buf| pretty_child(buf, t, notes))
                        }
                    },
                )?;
                writeln!(buf, "}}")
            }
            Self::Set(s) => {
                writeln!(buf, "[")?;
                pretty_items(
                    buf,
                    set_members(s),
                    |t| noted(notes, t.written_at()),
                    |buf, t| match t {
                        Type::Primitive(_) => writeln!(buf, "{}", SetMember(t)),
                        t => pretty_child(buf, t, notes),
                    },
                )?;
                writeln!(buf, "]")
            }
            Self::Primitive(_) => {
                writeln!(buf, "{self}")
            }
        }
    }
}
