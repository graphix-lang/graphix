use crate::{
    PrintFlag,
    expr::{
        Expr, ExprKind, ModuleKind, Origin, Sig, SigItem, SigKind, TraitExpr,
        TraitMethod, UseItem,
        ornament::{Ornament, Ornaments},
        parser::{parse, parse_sig},
        print::{
            PrettyBuf, PrettyDisplay, below_of, cmp_use_items, eol_of, pretty_file_items,
            pretty_item, use_seg, use_seg_key,
        },
    },
    format_with_flags,
    stack::ensure_sufficient,
};
use anyhow::{Context, Result, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use poolshark::local::LPooled;
use serde_derive::Deserialize;
use smallvec::SmallVec;
use std::{
    fmt::{self, Write as _},
    fs,
    path::{Component, Path, PathBuf},
};
use triomphe::Arc;

pub const DEFAULT_WIDTH: usize = 90;

/// The spaces one level of nesting indents by, unless configured.
pub const DEFAULT_INDENT: usize = 4;
/// The widest indent the printer lays out: more is a mistake.
pub const MAX_INDENT: usize = 16;

/// The name of the formatter's configuration file.
pub const CONFIG_FILE: &str = "graphixfmt.json";

/// What `graphixfmt.json` can say; a field it leaves out keeps its default.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct FormatConfig {
    /// the line width to fit
    pub width: usize,
    /// the spaces one level of nesting indents by, at most `MAX_INDENT`
    pub indent: usize,
}

impl Default for FormatConfig {
    fn default() -> Self {
        Self { width: DEFAULT_WIDTH, indent: DEFAULT_INDENT }
    }
}

impl FormatConfig {
    fn load(path: &Path) -> Result<Self> {
        let text = fs::read_to_string(path)
            .with_context(|| format_compact!("reading {}", path.display()))?;
        let cfg: Self = serde_json::from_str(&text)
            .with_context(|| format_compact!("parsing {}", path.display()))?;
        cfg.checked().with_context(|| format_compact!("in {}", path.display()))
    }

    /// This configuration, if its indent is one the printer can lay out.
    pub fn checked(self) -> Result<Self> {
        if self.indent > MAX_INDENT {
            bail!("an indent of {} is more than {MAX_INDENT}", self.indent)
        }
        Ok(self)
    }

    /// The configuration that governs `file`, found from its directory
    /// as the path names it: absolute and lexically normalized, never
    /// canonical, so a link is laid out by the configuration above the
    /// link wherever it is formatted.
    pub fn for_file(file: &Path) -> Result<Self> {
        let abs = std::path::absolute(file)
            .with_context(|| format_compact!("resolving {}", file.display()))?;
        let mut path = PathBuf::new();
        for c in abs.components() {
            match c {
                Component::ParentDir => {
                    path.pop();
                }
                Component::CurDir => (),
                c => path.push(c),
            }
        }
        Self::discover(path.parent().unwrap_or(&path))
    }

    /// The configuration that governs a source file in `dir`: the nearest
    /// `graphixfmt.json` in `dir` or above it (a project keeps one at its
    /// base), else the user's, in the platform's configuration directory
    /// under `graphix`, else the defaults. A file that is found and does
    /// not parse is an error, never the defaults.
    pub fn discover(dir: &Path) -> Result<Self> {
        let dir = std::path::absolute(dir)
            .with_context(|| format_compact!("resolving {}", dir.display()))?;
        let project = dir.ancestors().map(|d| d.join(CONFIG_FILE)).find(|p| p.is_file());
        let user = || dirs::config_dir().map(|d| d.join("graphix").join(CONFIG_FILE));
        match project.or_else(|| user().filter(|p| p.is_file())) {
            Some(path) => Self::load(&path),
            None => Ok(Self::default()),
        }
    }
}

/// The formatter would not hand back its own output: a bug in it, never
/// in the source, which is left as it was.
#[derive(Debug)]
pub struct Refused(ArcStr);

impl fmt::Display for Refused {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "formatter bug: {}", self.0)
    }
}

impl std::error::Error for Refused {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceKind {
    /// a `.gx` program or module
    Program,
    /// a `.gxi` interface
    Interface,
}

impl SourceKind {
    pub fn of_path(path: &Path) -> Self {
        match path.extension().and_then(|e| e.to_str()) {
            Some("gxi") => Self::Interface,
            _ => Self::Program,
        }
    }
}

/// `items` with each run of adjacent use statements rewritten as one
/// statement per path root and visibility, statements and names sorted.
/// `as_use` is `None` for anything else, a decorated use included.
fn merge_uses<T: Clone>(
    items: &[T],
    as_use: impl Fn(&T) -> Option<(bool, &Arc<[UseItem]>)>,
    mk: impl Fn(&T, bool, Arc<[UseItem]>) -> T,
) -> Arc<[T]> {
    fn root(n: &UseItem) -> (u8, &str) {
        use_seg_key(use_seg(n, 0))
    }
    fn binds(n: &UseItem) -> Option<&str> {
        n.bound_name()
    }
    /// The name a use item's path resolves through the imports of a
    /// level by: its first segment, or the one after a `self::` or
    /// `package::` anchor; a `super::` path reads another level's.
    fn reads(n: &UseItem) -> Option<&str> {
        match use_seg(n, 0) {
            Some("self" | "package") => use_seg(n, 1),
            Some("super") => None,
            r => r,
        }
    }
    /// Would `m` and `n` sorted into one statement read or shadow what
    /// the other binds? A glob binds names unknown here, so it merges
    /// with nothing.
    fn depends(m: &UseItem, n: &UseItem) -> bool {
        if m.is_glob() || n.is_glob() {
            return true;
        }
        let same = m.path == n.path && m.rename == n.rename;
        binds(m) == reads(n) || binds(n) == reads(m) || (binds(m) == binds(n) && !same)
    }
    /// Would splitting `names` into separate statements let one item resolve
    /// through or shadow a sibling from the same statement?
    fn self_dependent(names: &[UseItem]) -> bool {
        names
            .iter()
            .enumerate()
            .any(|(j, m)| names[j + 1..].iter().any(|n| depends(m, n)))
    }
    let mut merged: LPooled<Vec<T>> = LPooled::take();
    // (group, reexport, name) of each name in the run of adjacent uses
    let mut run: LPooled<Vec<(usize, bool, UseItem)>> = LPooled::take();
    let mut i = 0;
    while i < items.len() {
        let first = &items[i];
        while let Some((reexport, names)) =
            items.get(i).and_then(&as_use).filter(|(_, names)| !self_dependent(names))
        {
            // the group after the last one it depends on: every group
            // depends on the one before it, so a reparse groups alike
            let group = run
                .iter()
                .filter(|(_, _, m)| names.iter().any(|n| depends(m, n)))
                .map(|(g, _, _)| g + 1)
                .max()
                .unwrap_or(0);
            run.extend(names.iter().map(|n| (group, reexport, n.clone())));
            i += 1;
        }
        if run.is_empty() {
            merged.push(first.clone());
            i += 1;
            continue;
        }
        run.sort_by(|(ga, ra, a), (gb, rb, b)| {
            ga.cmp(gb)
                .then_with(|| root(a).cmp(&root(b)))
                .then(ra.cmp(rb))
                .then_with(|| cmp_use_items(a, b))
        });
        let same_stmt = |(ga, ra, a): &(usize, bool, UseItem),
                         (gb, rb, b): &(usize, bool, UseItem)| {
            ga == gb && ra == rb && root(a) == root(b)
        };
        for stmt in run.chunk_by(same_stmt) {
            let names = UseItem::sorted(stmt.iter().map(|(_, _, n)| n.clone()));
            merged.push(mk(first, stmt[0].1, names))
        }
        run.clear()
    }
    Arc::from_iter(merged.drain(..))
}

/// `sig` with its use runs merged, and those of its trait defaults.
fn merge_sig_uses(sig: &Sig) -> Sig {
    let items = merge_uses(
        &sig.items,
        |si| match &si.kind {
            SigKind::Use { reexport, names }
                if si.doc.0.is_none()
                    && si.comments.lines().is_empty()
                    && si.eol.text().is_none()
                    && names.iter().all(|n| n.comments.lines().is_empty()) =>
            {
                Some((*reexport, names))
            }
            _ => None,
        },
        |si, reexport, names| SigItem {
            kind: SigKind::Use { reexport, names },
            ..si.clone()
        },
    );
    let items = Arc::from_iter(items.iter().map(|si| match &si.kind {
        SigKind::Trait(t) => {
            SigItem { kind: SigKind::Trait(merge_trait_uses(t)), ..si.clone() }
        }
        _ => si.clone(),
    }));
    Sig { items, toplevel: sig.toplevel, below: sig.below.clone() }
}

fn merge_trait_uses(t: &TraitExpr) -> Arc<TraitExpr> {
    Arc::new(TraitExpr {
        methods: Arc::from_iter(t.methods.iter().map(|m| TraitMethod {
            default: m.default.as_ref().map(merge_uses_within),
            ..m.clone()
        })),
        ..t.clone()
    })
}

/// `exprs` with their use runs merged; `value`, a block's last statement,
/// stays out of them, since a block holds two statements or more.
fn merge_expr_uses(exprs: &[Expr], value: Option<&Expr>) -> Arc<[Expr]> {
    merge_uses(
        exprs,
        |e| match &e.kind {
            ExprKind::Use { reexport, names }
                if e.dec.is_none()
                    && names.iter().all(|n| n.comments.lines().is_empty())
                    && !value.is_some_and(|v| std::ptr::eq(v, e)) =>
            {
                Some((*reexport, names))
            }
            _ => None,
        },
        |e, reexport, names| e.rekind(ExprKind::Use { reexport, names }),
    )
}

/// `e` with the use statements of every statement list in it merged.
fn merge_uses_within(e: &Expr) -> Expr {
    use ExprKind::*;
    let e = ensure_sufficient(|| e.map_children(&mut merge_uses_within));
    let kind = match &e.kind {
        Block { exprs } => Block { exprs: merge_expr_uses(exprs, exprs.last()) },
        Module { name, value } if let ModuleKind::Dynamic { sig, source } = &**value => {
            Module {
                name: name.clone(),
                value: Arc::new(ModuleKind::Dynamic {
                    sig: merge_sig_uses(sig),
                    source: source.clone(),
                }),
            }
        }
        _ => return e,
    };
    e.with_kind(kind)
}

enum Parsed {
    Program(Arc<[Expr]>),
    Interface(Sig),
}

impl Parsed {
    fn new(kind: SourceKind, text: &str) -> Result<Self> {
        let ori = Origin::unspecified(text);
        Ok(match kind {
            SourceKind::Program => {
                let exprs = parse(ori)?;
                let exprs: LPooled<Vec<Expr>> =
                    exprs.iter().map(merge_uses_within).collect();
                Self::Program(merge_expr_uses(&exprs, None))
            }
            SourceKind::Interface => Self::Interface(merge_sig_uses(&parse_sig(ori)?)),
        })
    }

    fn print(&self, buf: &mut PrettyBuf) -> Result<()> {
        match self {
            Self::Program(exprs) => pretty_file_items(
                buf,
                exprs,
                pretty_item,
                eol_of,
                exprs.last().map(below_of).unwrap_or(&[]),
            )?,
            Self::Interface(sig) => sig.fmt_pretty_inner(buf)?,
        }
        Ok(())
    }

    /// What equality does not see that the formatter must hand back, in
    /// source order: every comment, doc and attribute, and every string
    /// literal's delimiters, each with the preorder ordinal of the node it
    /// stands on, so one that moves to a neighbour is a difference.
    fn ornaments(&self) -> LPooled<Vec<(usize, Ornament<'_>)>> {
        let mut acc: LPooled<Vec<(usize, Ornament<'_>)>> = LPooled::take();
        let mut w = Ornaments::new(|n, o| acc.push((n, o)));
        match self {
            Self::Program(exprs) => exprs.iter().for_each(|e| w.expr(e)),
            Self::Interface(sig) => w.sig(sig),
        }
        acc
    }

    /// The first place `other` says something else, as the text each
    /// side prints there. Compares both structural equality and canonical
    /// print so program-visible details that `PartialEq` ignores (unbound
    /// type-variable names, positional arg names, `explicit_throws`, `-0.0`
    /// vs `0.0`, decimal scale) cannot slip past.
    fn difference(&self, other: &Self) -> Option<(CompactString, CompactString)> {
        fn canonical_eq<T: fmt::Display>(a: &T, b: &T) -> bool {
            format_with_flags(BitFlags::empty(), || {
                let mut sa: LPooled<String> = LPooled::take();
                let mut sb: LPooled<String> = LPooled::take();
                let _ = write!(&mut sa, "{a}");
                let _ = write!(&mut sb, "{b}");
                *sa == *sb
            })
        }
        fn same<T: PartialEq + fmt::Display>(a: &T, b: &T) -> bool {
            a == b && canonical_eq(a, b)
        }
        fn smallest(a: &Expr, b: &Expr) -> (CompactString, CompactString) {
            let children = |e| {
                let mut acc: SmallVec<[&Expr; 8]> = SmallVec::new();
                Expr::for_each_child(e, &mut |c| acc.push(c));
                acc
            };
            let (ac, bc) = (children(a), children(b));
            if ac.len() == bc.len()
                && let Some((a, b)) =
                    ac.iter().zip(bc.iter()).find(|(a, b)| !same(*a, *b))
            {
                return ensure_sufficient(|| smallest(a, b));
            }
            format_with_flags(BitFlags::empty(), || {
                (format_compact!("{}: {a}", a.pos), format_compact!("{}: {b}", b.pos))
            })
        }
        fn count(
            what: &str,
            a: usize,
            b: usize,
        ) -> Option<(CompactString, CompactString)> {
            (a != b)
                .then(|| (format_compact!("{a} {what}"), format_compact!("{b} {what}")))
        }
        match (self, other) {
            (Self::Program(a), Self::Program(b)) => {
                let differ = a.iter().zip(b.iter()).find(|(a, b)| !same(*a, *b));
                differ
                    .map(|(a, b)| smallest(a, b))
                    .or_else(|| count("expressions", a.len(), b.len()))
            }
            (Self::Interface(a), Self::Interface(b)) => {
                let differ =
                    a.items.iter().zip(b.items.iter()).find(|(a, b)| !same(*a, *b));
                differ
                    .map(|(a, b)| {
                        format_with_flags(BitFlags::empty(), || {
                            (format_compact!("{a}"), format_compact!("{b}"))
                        })
                    })
                    .or_else(|| count("items", a.len(), b.len()))
            }
            (Self::Program(_), Self::Interface(_))
            | (Self::Interface(_), Self::Program(_)) => unreachable!(),
        }
    }
}

fn layout(
    kind: SourceKind,
    text: &str,
    cfg: &FormatConfig,
) -> Result<(Parsed, PrettyBuf)> {
    let parsed = Parsed::new(kind, text)?;
    let mut buf = PrettyBuf::new(*cfg);
    format_with_flags(PrintFlag::AsWritten, || parsed.print(&mut buf))?;
    Ok((parsed, buf))
}

/// `format_source` without the reparse: for debugging the formatter.
pub fn format_source_unchecked(
    kind: SourceKind,
    text: &str,
    cfg: &FormatConfig,
) -> Result<LPooled<String>> {
    Ok(layout(kind, text, cfg)?.1.into_string())
}

/// `text` laid out canonically. The result is reparsed and refused unless
/// it says exactly what `text` said, comments and attributes included. A
/// `#!` line is kept as it is.
pub fn format_source(
    kind: SourceKind,
    text: &str,
    cfg: &FormatConfig,
) -> Result<LPooled<String>> {
    let n = super::parser::shebang_len(text);
    if n > 0 {
        // the rest keeps the `#!` line's break, so its positions are the file's
        let (line, rest) = text.split_at(n);
        let brk = match rest {
            r if r.starts_with("\r\n") => "\r\n",
            r if r.starts_with('\n') => "\n",
            r if r.starts_with('\r') => "\r",
            _ => "",
        };
        let mut out: LPooled<String> = LPooled::take();
        out.push_str(line);
        out.push_str(brk);
        out.push_str(&format_source(kind, rest, cfg)?);
        return Ok(out);
    }
    // a file whose every line ends in CRLF keeps them; the layout is LF
    let lines = text.matches('\n').count();
    let (parsed, buf) = layout(kind, text, cfg)?;
    if lines > 0 && text.matches("\r\n").count() == lines {
        // `parse_all` reads every CRLF as LF, so every `\n` in the laid-out
        // text (layout breaks and multi-line literals alike) needs `\r`.
        let mut crlf: LPooled<String> = LPooled::take();
        for c in buf.as_str().chars() {
            if c == '\n' {
                crlf.push('\r');
            }
            crlf.push(c);
        }
        guard(kind, &parsed, &crlf)?;
        return Ok(crlf);
    }
    guard(kind, &parsed, buf.as_str())?;
    Ok(buf.into_string())
}

/// Refused unless `out` reads back as what `parsed` said, comments,
/// attributes and string delimiters included.
fn guard(kind: SourceKind, parsed: &Parsed, out: &str) -> Result<()> {
    let reparsed = match Parsed::new(kind, out) {
        Ok(p) => p,
        Err(e) => {
            let msg = format_compact!("the formatted text does not parse: {e:#}");
            bail!(Refused(msg.as_str().into()))
        }
    };
    if let Some((was, now)) = parsed.difference(&reparsed) {
        let msg = format_compact!(
            "the formatted text says something else\nwas {was}\nnow {now}"
        );
        bail!(Refused(msg.as_str().into()))
    }
    let (was, now) = (parsed.ornaments(), reparsed.ornaments());
    if *was != *now {
        let lost = was.iter().zip(now.iter()).find(|(a, b)| a != b);
        let msg = match lost.map(|(a, _)| a).or_else(|| was.get(now.len())) {
            Some((_, Ornament::Delimiters(_))) => {
                "the formatted text changed a string's delimiters"
            }
            _ => "the formatted text lost or moved a comment or an attribute",
        };
        bail!(Refused(arcstr::ArcStr::from(msg)))
    }
    Ok(())
}

#[cfg(test)]
#[path = "format_test.rs"]
mod tests;
