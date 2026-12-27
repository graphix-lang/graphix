use crate::{
    expr::{
        Comment, Comments, Decorations, Doc, Expr, ExprKind, IntRadix, ItemComments,
        ModuleKind, SigItem, SigKind, format::FormatConfig, parser,
    },
    print_as_written,
    stack::ensure_sufficient,
};
use arcstr::ArcStr;
use netidx_value::{Value, parser::VAL_STRINGS};
use poolshark::local::LPooled;
use std::fmt::{self, Formatter, Write};
use triomphe::Arc;

mod decl;
mod expr;

pub(crate) use decl::{cmp_use_items, use_seg, use_seg_key};
pub(crate) use expr::{Bare, write_str_constant};

/// Each of `exprs` on its own line, `sep` after all but the last. The
/// empty statement a trailing `;` leaves is that `;` and nothing more.
fn pretty_items(buf: &mut PrettyBuf, exprs: &[Expr], sep: &str) -> fmt::Result {
    let below = exprs.last().map(below_of).unwrap_or(&[]);
    pretty_separated(buf, exprs, sep, pretty_item, eol_of, below)
}

/// A list item: the empty statement a trailing `;` leaves prints nothing.
pub(crate) fn pretty_item(buf: &mut PrettyBuf, e: &Expr) -> fmt::Result {
    match e.kind {
        ExprKind::NoOp => Ok(()),
        _ => e.fmt_pretty(buf),
    }
}

/// Each of `items` on its own line, `sep` after all but the last: each
/// line ends with its item's `eol` comment, and `below` follows the last.
fn pretty_separated<T>(
    buf: &mut PrettyBuf,
    items: &[T],
    sep: &str,
    mut item: impl FnMut(&mut PrettyBuf, &T) -> fmt::Result,
    eol: impl Fn(&T) -> Option<&ArcStr>,
    below: &[Comment],
) -> fmt::Result {
    for (i, it) in items.iter().enumerate() {
        item(buf, it)?;
        match i < items.len() - 1 {
            true => item_sep(buf, sep, eol(it))?,
            false => item_end(buf, eol(it), below)?,
        }
    }
    if items.is_empty() {
        item_end(buf, None, below)?
    }
    Ok(())
}

/// The `;`-separated items of a file, as [`pretty_separated`]: a blank
/// line stands on both sides of every item that spans lines, and runs of
/// one-line items stay tight. An item that prints nothing (a trailing
/// `;`'s empty statement) is its separator alone.
pub(crate) fn pretty_file_items<T>(
    buf: &mut PrettyBuf,
    items: &[T],
    item: impl Fn(&mut PrettyBuf, &T) -> fmt::Result,
    eol: impl Fn(&T) -> Option<&ArcStr>,
    below: &[Comment],
) -> fmt::Result {
    let mut prev_spans_lines = None;
    let spaced = |buf: &mut PrettyBuf, it: &T| {
        let start = buf.mark();
        item(buf, it)?;
        let spans_lines = buf.since(start).trim_end_matches('\n').contains('\n');
        // CR claude for claude: [bug/low] A file whose last item spans lines and ends
        // in `;` is formatted with a blank line at its end. The empty statement after
        // that `;` prints nothing but is still an item here, so the blank line meant to
        // stand between two items is written after the last one, and `graphix fmt
        // --check` calls the file without it unformatted
        // (book/src/examples/tui/tabs_navigation.gx ends in such a line). Return before
        // this test when the item wrote nothing since `start`, and add the multi-line
        // case to `an_empty_statement_is_its_semicolon`, which covers only a one-line
        // last item. Probe:
        // design/review-2026-12-26/repro/t-print-blank-line-at-end.sh. (t-print-04)
        if prev_spans_lines.is_some_and(|prev| prev || spans_lines) {
            buf.insert_newline(start)
        }
        prev_spans_lines = Some(spans_lines);
        Ok(())
    };
    pretty_separated(buf, items, ";", spaced, eol, below)
}

/// The width `x` prints flat in.
fn flat_width(x: &impl fmt::Display) -> usize {
    struct Count(usize);
    impl Write for Count {
        fn write_str(&mut self, s: &str) -> fmt::Result {
            self.0 += s.chars().count();
            Ok(())
        }
    }
    let mut n = Count(0);
    let _ = write!(n, "{x}");
    n.0
}

/// Whether `x` prints flat in `room` columns, written no further than that.
fn fits_flat(x: &impl fmt::Display, room: usize) -> bool {
    struct Room(usize);
    impl Write for Room {
        fn write_str(&mut self, s: &str) -> fmt::Result {
            let n = s.chars().count();
            if n > self.0 {
                return Err(fmt::Error);
            }
            self.0 -= n;
            Ok(())
        }
    }
    write!(Room(room), "{x}").is_ok()
}

/// What `f` writes, as a `Display`.
struct Writes<F>(F);

impl<F: Fn(&mut Formatter<'_>) -> fmt::Result> fmt::Display for Writes<F> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        (self.0)(f)
    }
}

fn writes<F: Fn(&mut Formatter<'_>) -> fmt::Result>(f: F) -> Writes<F> {
    Writes(f)
}

fn hug_bracketed(
    buf: &mut PrettyBuf,
    open: &str,
    e: &impl PrettyDisplay,
    close: &str,
    head_fits: impl FnOnce(usize, usize) -> bool,
) -> Result<bool, fmt::Error> {
    let start = buf.mark();
    write!(buf, "{open}")?;
    if !head_fits(buf.col(), buf.limit) {
        buf.rollback(start);
        return Ok(false);
    }
    buf.with_tail(close.chars().count(), |buf| e.fmt_pretty(buf))?;
    buf.kill_newline();
    writeln!(buf, "{close}")?;
    Ok(true)
}

fn visible_attr(a: &crate::expr::Attr) -> bool {
    !crate::is_lowered(&a.name)
}

/// The lines above a decorated expression: its comments, then its
/// attributes.
pub(crate) fn write_leading(
    f: &mut impl fmt::Write,
    dec: &Option<Arc<Decorations>>,
) -> fmt::Result {
    if let Some(dec) = dec {
        write_comments(f, dec.comments.iter())?;
        for a in dec.attrs.iter().filter(|a| visible_attr(a)) {
            writeln!(f, "{a}")?;
        }
    }
    Ok(())
}

/// Comments as written, which only the formatter prints: canonical text
/// is a function of the syntax alone, and a comment is not syntax.
pub(crate) fn write_comments<'a>(
    f: &mut impl fmt::Write,
    lines: impl IntoIterator<Item = &'a Comment>,
) -> fmt::Result {
    if !print_as_written() {
        return Ok(());
    }
    for c in lines {
        if c.spaced {
            f.write_char('\n')?
        }
        writeln!(f, "//{}", c.text)?;
    }
    Ok(())
}

/// `write_leading` in a flat form, which is mid-line: decorations stand
/// on lines of their own, so they start a fresh one.
pub(crate) fn write_leading_flat(
    f: &mut impl fmt::Write,
    dec: &Option<Arc<Decorations>>,
) -> fmt::Result {
    if shows(dec) {
        writeln!(f)?;
    }
    write_leading(f, dec)
}

/// A doc in a flat form: on a fresh line unless comments above it began
/// one.
fn write_doc_flat(
    f: &mut impl fmt::Write,
    comments: &Comments,
    doc: &Doc,
) -> fmt::Result {
    if doc.0.is_some() && !shows_comments(comments.lines()) {
        writeln!(f)?;
    }
    write!(f, "{doc}")
}

/// `write_comments` in a flat form.
fn write_comments_flat(f: &mut impl fmt::Write, lines: &[Comment]) -> fmt::Result {
    if shows_comments(lines) {
        writeln!(f)?;
    }
    write_comments(f, lines)
}

/// Whether `lines` of comments print: only as written, since printed
/// text reaches values a program sees.
fn shows_comments(lines: &[Comment]) -> bool {
    print_as_written() && !lines.is_empty()
}

/// Whether `dec` prints anything above what it decorates: its attributes,
/// and its comments as written. Only what prints decides a layout.
fn shows(dec: &Option<Arc<Decorations>>) -> bool {
    dec.as_ref()
        .is_some_and(|d| d.attrs.iter().any(visible_attr) || shows_comments(&d.comments))
}

/// Whether `dec` prints comments after a list item: one ending its line,
/// or lines below the last.
fn trails(dec: &Option<Arc<Decorations>>) -> bool {
    dec.as_ref().is_some_and(|d| shows_trailing(d.eol.as_ref(), &d.below))
}

/// Whether anything in `e`, `e` included, prints on lines of its own or
/// ends one: a comment, an attribute, a doc. Such a tree has no
/// single-line form.
pub(crate) fn decorated(e: &Expr) -> bool {
    shows(&e.dec) || trails(&e.dec) || kind_decorated(&e.kind)
}

/// The comment ending the list item `e`'s line.
pub(crate) fn eol_of(e: &Expr) -> Option<&ArcStr> {
    e.dec.as_ref().and_then(|d| d.eol.as_ref())
}

/// The lines below `e`, the last item of a list.
pub(crate) fn below_of(e: &Expr) -> &[Comment] {
    e.dec.as_ref().map(|d| &d.below[..]).unwrap_or(&[])
}

/// Whether a list item's comments after it print: `eol`, the one ending
/// its line, and `below`, the lines below the last.
fn shows_trailing(eol: Option<&ArcStr>, below: &[Comment]) -> bool {
    print_as_written() && (eol.is_some() || !below.is_empty())
}

/// `sep` after a list item, then `eol`, the comment ending its line.
pub(crate) fn item_sep(
    buf: &mut PrettyBuf,
    sep: &str,
    eol: Option<&ArcStr>,
) -> fmt::Result {
    buf.kill_newline();
    write!(buf, "{sep}")?;
    if let Some(c) = eol.filter(|_| print_as_written()) {
        write!(buf, " //{c}")?
    }
    writeln!(buf)
}

/// After a list's last item: the comment ending its line, then the lines
/// below it.
pub(crate) fn item_end(
    buf: &mut PrettyBuf,
    eol: Option<&ArcStr>,
    below: &[Comment],
) -> fmt::Result {
    if !shows_trailing(eol, below) {
        return Ok(());
    }
    buf.kill_newline();
    if let Some(c) = eol {
        write!(buf, " //{c}")?
    }
    if !buf.at_line_start() {
        writeln!(buf)?
    }
    write_comments(buf, below)
}

fn kind_decorated(k: &ExprKind) -> bool {
    ensure_sufficient(|| {
        let mut any = match k {
            ExprKind::Trait(t) => t.decorated(),
            ExprKind::Impl(i) => shows_comments(i.below.lines()),
            ExprKind::TypeDef(td) => td.decorated(),
            ExprKind::Use { names, .. } => decl::use_decorated(names),
            ExprKind::Lambda(l) => {
                l.args.iter().any(|a| a.comments.decorated())
                    || l.vargs_comments.decorated()
                    || shows_comments(l.below.lines())
            }
            ExprKind::Module { value, .. }
                if let ModuleKind::Dynamic { sig, .. } = &**value =>
            {
                sig.decorated()
            }
            _ => false,
        };
        k.for_each_child(&mut |c| any = any || decorated(c));
        any
    })
}

fn sig_item_decorated(si: &SigItem) -> bool {
    si.doc.0.is_some()
        || shows_comments(si.comments.lines())
        || shows_trailing(si.eol.text(), &[])
        || matches!(&si.kind, SigKind::Trait(t) if t.decorated())
        || matches!(&si.kind, SigKind::TypeDef(td) if td.decorated())
        || matches!(&si.kind, SigKind::Use { names, .. } if decl::use_decorated(names))
}

/// A literal as source text: `i64` and `f64`, the types an unprefixed
/// number reads as, print bare, an `f64` always with a point or an
/// exponent, an `f32` in its shortest form; a string escapes as an
/// expression's does, and one inside another value as netidx's printer
/// writes it.
pub(crate) struct Literal<'a>(pub &'a Value);

impl fmt::Display for Literal<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        match self.0 {
            Value::I64(v) => write!(f, "{v}"),
            Value::F64(v) if v.is_finite() => write!(f, "{v:?}"),
            Value::F32(v) if v.is_finite() => write!(f, "f32:{v:?}"),
            v @ Value::String(_) => v.fmt_ext(f, parser::GRAPHIX_STRINGS.escape(), true),
            v => v.fmt_ext(f, VAL_STRINGS.escape(), true),
        }
    }
}

/// Write an integer literal in `radix` under [`PrintFlag::AsWritten`], and
/// canonically in decimal otherwise.
pub(crate) fn write_int_radix(
    f: &mut Formatter<'_>,
    v: &Value,
    radix: IntRadix,
) -> fmt::Result {
    fn write_mag(f: &mut Formatter<'_>, mag: u64, radix: IntRadix) -> fmt::Result {
        match radix {
            IntRadix::Decimal => write!(f, "{mag}"),
            IntRadix::Hex => write!(f, "0x{mag:x}"),
            IntRadix::Octal => write!(f, "0o{mag:o}"),
            IntRadix::Binary => write!(f, "0b{mag:b}"),
        }
    }
    fn write_signed(
        f: &mut Formatter<'_>,
        prefix: &str,
        v: i64,
        radix: IntRadix,
    ) -> fmt::Result {
        write!(f, "{prefix}")?;
        if v < 0 {
            write!(f, "-")?;
        }
        write_mag(f, v.unsigned_abs(), radix)
    }
    fn write_unsigned(
        f: &mut Formatter<'_>,
        prefix: &str,
        v: u64,
        radix: IntRadix,
    ) -> fmt::Result {
        write!(f, "{prefix}")?;
        write_mag(f, v, radix)
    }
    if !print_as_written() || radix == IntRadix::Decimal {
        return write!(f, "{}", Literal(v));
    }
    match *v {
        Value::I64(n) => write_signed(f, "", n, radix),
        Value::I32(n) => write_signed(f, "i32:", n as i64, radix),
        Value::I16(n) => write_signed(f, "i16:", n as i64, radix),
        Value::I8(n) => write_signed(f, "i8:", n as i64, radix),
        Value::Z32(n) => write_signed(f, "z32:", n as i64, radix),
        Value::Z64(n) => write_signed(f, "z64:", n, radix),
        Value::U64(n) => write_unsigned(f, "u64:", n, radix),
        Value::U32(n) => write_unsigned(f, "u32:", n as u64, radix),
        Value::U16(n) => write_unsigned(f, "u16:", n as u64, radix),
        Value::U8(n) => write_unsigned(f, "u8:", n as u64, radix),
        Value::V32(n) => write_unsigned(f, "v32:", n as u64, radix),
        Value::V64(n) => write_unsigned(f, "v64:", n, radix),
        _ => write!(f, "{}", Literal(v)),
    }
}

/// A position in a [`PrettyBuf`] to measure from or roll back to.
#[derive(Debug, Clone, Copy)]
pub struct Mark(usize);

/// Text being laid out to a width. Every multi-line layout
/// (`fmt_pretty_inner`) ends with a newline, which a caller that continues
/// the line takes back with `kill_newline`.
#[derive(Debug)]
pub struct PrettyBuf {
    indent: usize,
    /// what `nested` adds to `indent`
    step: usize,
    limit: usize,
    /// The width a postfix chain writes after the layout in progress, on
    /// its last line: what that line's fit checks keep free.
    tail: usize,
    buf: LPooled<String>,
}

impl PrettyBuf {
    pub fn new(cfg: FormatConfig) -> Self {
        Self {
            indent: 0,
            step: cfg.indent,
            limit: cfg.width,
            tail: 0,
            buf: LPooled::take(),
        }
    }

    /// Run `f` one level of nesting deeper.
    pub fn nested<R, F: FnOnce(&mut Self) -> R>(&mut self, f: F) -> R {
        self.with_indent(self.step, f)
    }

    /// Run `f` with `n` more columns following its last line.
    pub(crate) fn with_tail<R, F: FnOnce(&mut Self) -> R>(
        &mut self,
        n: usize,
        f: F,
    ) -> R {
        self.tail += n;
        let r = f(self);
        self.tail -= n;
        r
    }

    /// Run `f` over lines that end before the last one: nothing follows
    /// them.
    fn without_tail<R, F: FnOnce(&mut Self) -> R>(&mut self, f: F) -> R {
        let tail = std::mem::take(&mut self.tail);
        let r = f(self);
        self.tail = tail;
        r
    }

    fn at_line_start(&self) -> bool {
        self.buf.chars().next_back().map(|c| c == '\n').unwrap_or(true)
    }

    fn push_indent(&mut self) {
        if self.at_line_start() {
            self.buf.extend((0..self.indent).map(|_| ' '));
        }
    }

    pub fn with_indent<R, F: FnOnce(&mut Self) -> R>(&mut self, inc: usize, f: F) -> R {
        self.indent += inc;
        let r = f(self);
        self.indent -= inc;
        r
    }

    /// The width of the line being written.
    pub fn col(&self) -> usize {
        self.buf[self.buf.rfind('\n').map_or(0, |i| i + 1)..].chars().count()
    }

    pub fn mark(&self) -> Mark {
        Mark(self.buf.len())
    }

    /// Forget everything written since `m`.
    pub fn rollback(&mut self, m: Mark) {
        self.buf.truncate(m.0)
    }

    /// What was written since `m`.
    pub fn since(&self, m: Mark) -> &str {
        &self.buf[m.0..]
    }

    /// The width, in characters, of what was written since `m`.
    pub fn width_since(&self, m: Mark) -> usize {
        self.since(m).chars().count()
    }

    /// The width of the first line written since `m`.
    pub fn first_line_width(&self, m: Mark) -> usize {
        self.since(m).lines().next().map_or(0, |l| l.chars().count())
    }

    /// Put an empty line in front of what was written since `m`.
    pub fn insert_newline(&mut self, m: Mark) {
        self.buf.insert(m.0, '\n')
    }

    pub fn kill_newline(&mut self) {
        if let Some('\n') = self.buf.chars().next_back() {
            self.buf.pop();
        }
    }

    pub fn as_str(&self) -> &str {
        &self.buf
    }

    pub fn into_string(self) -> LPooled<String> {
        self.buf
    }
}

impl fmt::Write for PrettyBuf {
    /// A newline takes no indent, so a blank line stays empty.
    fn write_char(&mut self, c: char) -> fmt::Result {
        if c != '\n' {
            self.push_indent();
        }
        self.buf.write_char(c)
    }

    fn write_str(&mut self, s: &str) -> fmt::Result {
        self.push_indent();
        self.buf.write_str(s)
    }

    fn write_fmt(&mut self, args: fmt::Arguments<'_>) -> fmt::Result {
        self.push_indent();
        self.buf.write_fmt(args)
    }
}

pub trait PrettyDisplay: fmt::Display {
    /// The multi-line layout; `fmt_pretty` calls it when the single-line
    /// form does not fit. It ends with a newline.
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result;

    /// Whether something inside prints on a line of its own (a comment,
    /// an attribute, a doc), so there is no single-line form.
    fn decorated(&self) -> bool {
        false
    }

    /// Write the single-line form and a newline if it fits the rest of
    /// the line, else write nothing.
    fn fmt_flat(&self, buf: &mut PrettyBuf) -> Result<bool, fmt::Error> {
        if self.decorated() {
            return Ok(false);
        }
        /// Stops the write once it is wider than the room left on the line.
        struct Room<'a> {
            buf: &'a mut PrettyBuf,
            room: usize,
            over: bool,
        }
        impl fmt::Write for Room<'_> {
            fn write_str(&mut self, s: &str) -> fmt::Result {
                let at = self.buf.mark();
                self.buf.write_str(s)?;
                let n = self.buf.width_since(at);
                if n > self.room {
                    self.over = true;
                    return Err(fmt::Error);
                }
                self.room -= n;
                Ok(())
            }
        }
        let start = buf.mark();
        // Best-effort: a multi-line string overcounts and a long token can
        // exceed any limit. The newline counts as the column kept for the
        // `;` or `,` that follows.
        let room = buf.limit.saturating_sub(buf.col() + buf.tail);
        let mut w = Room { buf, room, over: false };
        match writeln!(w, "{}", self) {
            Ok(()) => Ok(true),
            Err(_) if w.over => {
                w.buf.rollback(start);
                Ok(false)
            }
            Err(e) => Err(e),
        }
    }

    /// Format on a single line when it fits, else via `fmt_pretty_inner`.
    fn fmt_pretty(&self, buf: &mut PrettyBuf) -> fmt::Result {
        ensure_sufficient(|| {
            if self.fmt_flat(buf)? { Ok(()) } else { self.fmt_pretty_inner(buf) }
        })
    }

    /// Pretty print to a pooled string
    fn to_string_pretty(&self, limit: usize) -> LPooled<String> {
        let mut buf = PrettyBuf::new(FormatConfig { width: limit, ..Default::default() });
        self.fmt_pretty(&mut buf).unwrap();
        buf.buf
    }
}

impl ItemComments {
    fn decorated(&self) -> bool {
        shows_comments(self.above.lines()) || shows_trailing(self.eol.text(), &[])
    }
}
