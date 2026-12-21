use super::{
    PrettyBuf, PrettyDisplay, decorated, expr::pretty_tail, flat_width, hug_bracketed,
    item_sep, pretty_file_items, pretty_items, pretty_separated, shows_comments,
    shows_trailing, sig_item_decorated, write_comments, write_comments_flat,
    write_doc_flat,
};
use crate::{
    expr::{
        Attr, BindExpr, BindSig, Comment, Doc, ImplExpr, ImplHead, Sig, SigItem, SigKind,
        StructurePattern, TraitExpr, TraitMethod, TypeDefBody, TypeDefExpr,
        UseCommentKind, UseItem, pattern::printed_fields,
    },
    print_as_written,
    typ::Noted,
};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use smallvec::SmallVec;
use std::{
    cmp::Ordering,
    fmt::{self, Formatter, Write},
};

impl Doc {
    fn write(&self, f: &mut impl fmt::Write) -> fmt::Result {
        for line in self.0.iter().flat_map(|doc| doc.split('\n')) {
            writeln!(f, "///{line}")?;
        }
        Ok(())
    }
}

impl fmt::Display for Doc {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        self.write(f)
    }
}

impl fmt::Display for Attr {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        if self.args.is_empty() {
            write!(f, "#[{}]", self.name)
        } else {
            write!(f, "#[{}(", self.name)?;
            for (i, a) in self.args.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{a}")?;
            }
            write!(f, ")]")
        }
    }
}

impl PrettyDisplay for Doc {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        self.write(buf)
    }
}

impl TypeDefExpr {
    fn write_name_and_params(&self, f: &mut impl fmt::Write) -> fmt::Result {
        write!(f, "type {}", self.name)?;
        if !self.params.is_empty() {
            write!(f, "<")?;
            for (i, (name, ct)) in self.params.iter().enumerate() {
                write!(f, "'{name}")?;
                if let Some(ct) = ct {
                    write!(f, ": {ct}")?;
                }
                if i < self.params.len() - 1 {
                    write!(f, ", ")?;
                }
            }
            write!(f, ">")?;
        }
        Ok(())
    }
}

impl fmt::Display for TypeDefExpr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.write_name_and_params(f)?;
        match &self.body {
            TypeDefBody::Abstract(None) => Ok(()),
            TypeDefBody::Abstract(Some(rep)) => write!(f, " = Abstract<{rep}>"),
            TypeDefBody::Alias(typ) => write!(f, " = {typ}"),
        }
    }
}

impl PrettyDisplay for TypeDefExpr {
    fn decorated(&self) -> bool {
        print_as_written() && !self.notes.is_empty()
    }

    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        self.write_name_and_params(buf)?;
        match &self.body {
            TypeDefBody::Abstract(None) => writeln!(buf),
            TypeDefBody::Abstract(Some(rep)) => {
                write!(buf, " = Abstract<")?;
                Noted(rep, &self.notes).fmt_pretty(buf)?;
                buf.kill_newline();
                writeln!(buf, ">")
            }
            TypeDefBody::Alias(typ) => {
                write!(buf, " = ")?;
                Noted(typ, &self.notes).fmt_pretty(buf)
            }
        }
    }
}

impl fmt::Display for TraitMethod {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write_comments_flat(f, self.comments.lines())?;
        write_doc_flat(f, &self.comments, &self.doc)?;
        if !self.attrs.is_empty()
            && self.doc.0.is_none()
            && !shows_comments(self.comments.lines())
        {
            writeln!(f)?;
        }
        for a in self.attrs.iter() {
            writeln!(f, "{a}")?;
        }
        write!(f, "val {}: {}", self.name, self.typ)?;
        match &self.default {
            None => Ok(()),
            Some(d) => write!(f, " = {d}"),
        }
    }
}

impl PrettyDisplay for TraitMethod {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        write_comments(buf, self.comments.lines())?;
        self.doc.fmt_pretty_inner(buf)?;
        for a in self.attrs.iter() {
            writeln!(buf, "{a}")?;
        }
        write!(buf, "val {}: ", self.name)?;
        let tail = if self.default.is_some() { " =".len() } else { 0 };
        buf.with_tail(tail, |buf| self.typ.fmt_pretty(buf))?;
        match &self.default {
            None => Ok(()),
            Some(d) => {
                buf.kill_newline();
                write!(buf, " =")?;
                pretty_tail(buf, d)
            }
        }
    }
}

impl TraitExpr {
    /// `trait Name: A + B`, what stands before the body.
    fn head(&self, f: &mut impl fmt::Write) -> fmt::Result {
        write!(f, "trait {}", self.name)?;
        for (i, (s, _)) in self.supers.iter().enumerate() {
            let sep = if i == 0 { ":" } else { " +" };
            write!(f, "{sep} {s}")?
        }
        Ok(())
    }
}

impl fmt::Display for TraitExpr {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        if self.sealed {
            write!(f, "#[sealed] ")?
        }
        self.head(f)?;
        write!(f, " {{")?;
        for (i, m) in self.methods.iter().enumerate() {
            write!(f, " {m}")?;
            if i < self.methods.len() - 1 {
                write!(f, ";")?;
            }
        }
        write!(f, " }}")
    }
}

impl PrettyDisplay for TraitExpr {
    fn decorated(&self) -> bool {
        self.sealed
            || shows_comments(self.below.lines())
            || self.methods.iter().any(|m| {
                m.doc.0.is_some()
                    || !m.attrs.is_empty()
                    || shows_comments(m.comments.lines())
                    || shows_trailing(m.eol.text(), &[])
                    || m.default.as_ref().is_some_and(decorated)
            })
    }

    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        if self.sealed {
            writeln!(buf, "#[sealed]")?
        }
        self.head(buf)?;
        if self.methods.is_empty() && !shows_comments(self.below.lines()) {
            return writeln!(buf, " {{}}");
        }
        writeln!(buf, " {{")?;
        buf.nested(|buf| {
            pretty_separated(
                buf,
                &self.methods,
                ";",
                |buf, m| m.fmt_pretty_inner(buf),
                |m| m.eol.text(),
                self.below.lines(),
            )
        })?;
        writeln!(buf, "}}")
    }
}

impl fmt::Display for ImplHead {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "impl")?;
        if !self.params.is_empty() {
            write!(f, "<")?;
            for (i, name) in self.params.iter().enumerate() {
                write!(f, "'{name}")?;
                let mut first = true;
                for (cname, c) in self.constraints.iter() {
                    if cname == name {
                        write!(f, "{}{c}", if first { ": " } else { " + " })?;
                        first = false;
                    }
                }
                if i < self.params.len() - 1 {
                    write!(f, ", ")?;
                }
            }
            write!(f, ">")?;
        }
        write!(f, " {} for {}", self.trait_name, self.target)
    }
}

impl PrettyDisplay for ImplHead {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        writeln!(buf, "{self}")
    }
}

impl fmt::Display for ImplExpr {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.head)?;
        if self.methods.is_empty() {
            return Ok(());
        }
        write!(f, " {{")?;
        for (i, m) in self.methods.iter().enumerate() {
            write!(f, " {m}")?;
            if i < self.methods.len() - 1 {
                write!(f, ";")?;
            }
        }
        write!(f, " }}")
    }
}

impl PrettyDisplay for ImplExpr {
    fn decorated(&self) -> bool {
        shows_comments(self.below.lines()) || self.methods.iter().any(decorated)
    }

    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        if self.methods.is_empty() && !shows_comments(self.below.lines()) {
            return self.head.fmt_pretty_inner(buf);
        }
        writeln!(buf, "{} {{", self.head)?;
        buf.nested(|buf| {
            pretty_items(buf, &self.methods, ";")?;
            write_comments(buf, self.below.lines())
        })?;
        writeln!(buf, "}}")
    }
}

impl fmt::Display for BindSig {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(f, "val {}: {}", self.name, self.typ)
    }
}

impl PrettyDisplay for BindSig {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        write!(buf, "val {}: ", self.name)?;
        self.typ.fmt_pretty(buf)
    }
}

impl fmt::Display for SigItem {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write_comments_flat(f, self.comments.lines())?;
        write_doc_flat(f, &self.comments, &self.doc)?;
        match &self.kind {
            SigKind::TypeDef(td) => write!(f, "{td}"),
            SigKind::Trait(t) => write!(f, "{t}"),
            SigKind::Impl(i) => write!(f, "{i}"),
            SigKind::Bind(bind) => write!(f, "{bind}"),
            SigKind::Module(name) => write!(f, "mod {name}"),
            SigKind::Use { reexport, names } => {
                write!(f, "{}", UseStmt(*reexport, names))
            }
        }
    }
}

impl PrettyDisplay for SigItem {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        write_comments(buf, self.comments.lines())?;
        self.doc.fmt_pretty_inner(buf)?;
        match &self.kind {
            SigKind::Bind(b) => b.fmt_pretty(buf),
            SigKind::TypeDef(d) => d.fmt_pretty(buf),
            SigKind::Trait(t) => t.fmt_pretty(buf),
            SigKind::Impl(i) => i.fmt_pretty(buf),
            SigKind::Module(name) => writeln!(buf, "mod {name}"),
            SigKind::Use { reexport, names } => UseStmt(*reexport, names).fmt_pretty(buf),
        }
    }
}

impl fmt::Display for Sig {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if !self.toplevel {
            write!(f, "sig {{ ")?;
        }
        for (i, si) in self.iter().enumerate() {
            write!(f, "{si}")?;
            if i < self.len() - 1 {
                write!(f, "; ")?
            }
        }
        if !self.toplevel {
            write!(f, " }}")?
        }
        Ok(())
    }
}

impl PrettyDisplay for Sig {
    fn decorated(&self) -> bool {
        shows_comments(self.below.lines()) || self.items.iter().any(sig_item_decorated)
    }

    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        if !self.toplevel {
            writeln!(buf, "sig {{")?;
        }
        let item = |buf: &mut PrettyBuf, si: &SigItem| si.fmt_pretty_inner(buf);
        fn eol(si: &SigItem) -> Option<&ArcStr> {
            si.eol.text()
        }
        match self.toplevel {
            true => pretty_file_items(buf, &self.items, item, eol, self.below.lines())?,
            false => buf.nested(|buf| {
                pretty_separated(buf, &self.items, ";", item, eol, self.below.lines())
            })?,
        }
        if !self.toplevel {
            writeln!(buf, "}}")?
        }
        Ok(())
    }
}

impl fmt::Display for BindExpr {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        let BindExpr { rec, mutable, pattern, typ, value } = self;
        let kw = match (*rec, *mutable) {
            (true, _) => " rec",
            (false, true) => " mut",
            (false, false) => "",
        };
        match typ {
            None => write!(f, "let{kw} {pattern} = {value}"),
            Some(typ) => write!(f, "let{kw} {pattern}: {typ} = {value}"),
        }
    }
}

impl PrettyDisplay for BindExpr {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        let BindExpr { rec, mutable, pattern, typ, value } = self;
        let kw = match (*rec, *mutable) {
            (true, _) => " rec",
            (false, true) => " mut",
            (false, false) => "",
        };
        write!(buf, "let{kw} ")?;
        pretty_pattern_then(buf, pattern, if typ.is_some() { ":" } else { " =" })?;
        if let Some(typ) = typ {
            write!(buf, ": ")?;
            let start = buf.mark();
            write!(buf, "{typ} =")?;
            if buf.col() > buf.limit {
                buf.rollback(start);
                buf.with_tail(" =".len(), |buf| typ.fmt_pretty_inner(buf))?;
                buf.kill_newline();
                write!(buf, " =")?;
            }
        } else {
            write!(buf, " =")?;
        }
        pretty_tail(buf, value)
    }
}

/// `p`, flat when it and the `follows` text it is the head of fit the
/// line, else laid out over lines; the line it ends on is left open.
pub(super) fn pretty_pattern_then(
    buf: &mut PrettyBuf,
    p: &StructurePattern,
    follows: &str,
) -> fmt::Result {
    let start = buf.mark();
    let col = buf.col();
    write!(buf, "{p}")?;
    if col + buf.width_since(start) + follows.len() > buf.limit {
        buf.rollback(start);
        p.fmt_pretty_inner(buf)?;
        buf.kill_newline();
    }
    Ok(())
}

/// One element of a bracketed pattern.
enum PatElt<'a> {
    Pat(&'a StructurePattern),
    Field(&'a str, &'a StructurePattern),
    Text(CompactString),
}

/// A bracketed pattern, one element to a line.
fn pretty_pattern_elts(
    buf: &mut PrettyBuf,
    open: &str,
    elts: &[PatElt<'_>],
    close: &str,
) -> fmt::Result {
    if let [PatElt::Pat(p)] = elts {
        use StructurePattern::*;
        let head = match p {
            Slice { list, .. } | SlicePrefix { list, .. } => Some(1 + *list as usize),
            SliceSuffix { .. } | Tuple { .. } | Struct { .. } => Some(1),
            Variant { tag, binds, .. } if !binds.is_empty() => {
                Some(tag.chars().count() + 2)
            }
            Abstract { name, .. } => Some(flat_width(name) + 1),
            _ => None,
        };
        if let Some(head) = head {
            let head = head + p.all().map_or(0, |n| flat_width(n) + 2);
            if hug_bracketed(buf, open, *p, close, |col, limit| col + head <= limit)? {
                return Ok(());
            }
        }
    }
    writeln!(buf, "{open}")?;
    buf.nested(|buf| {
        for (i, elt) in elts.iter().enumerate() {
            if i > 0 {
                buf.kill_newline();
                writeln!(buf, ",")?
            }
            match elt {
                PatElt::Pat(p) => p.fmt_pretty(buf)?,
                PatElt::Field(name, p) => {
                    write!(buf, "{name}: ")?;
                    p.fmt_pretty(buf)?
                }
                PatElt::Text(t) => writeln!(buf, "{t}")?,
            }
        }
        Ok(())
    })?;
    writeln!(buf, "{close}")
}

impl PrettyDisplay for StructurePattern {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        use StructurePattern as P;
        // a leaf prints whole, its capture with it
        let leaf = matches!(self, P::Ignore | P::Literal { .. } | P::Bind(_));
        if let Some(all) = self.all().filter(|_| !leaf) {
            write!(buf, "{all}@ ")?
        }
        fn pats(ps: &[StructurePattern]) -> SmallVec<[PatElt<'_>; 8]> {
            ps.iter().map(PatElt::Pat).collect()
        }
        let brackets = |list: bool| if list { ("[<", ">]") } else { ("[", "]") };
        match self {
            P::Ignore | P::Literal { .. } | P::Bind(_) => writeln!(buf, "{self}"),
            P::Slice { list, all: _, binds } => {
                let (open, close) = brackets(*list);
                pretty_pattern_elts(buf, open, &pats(binds), close)
            }
            P::SlicePrefix { list, all: _, prefix, tail } => {
                let (open, close) = brackets(*list);
                let mut elts = pats(prefix);
                elts.push(PatElt::Text(match tail {
                    None => format_compact!(".."),
                    Some(name) => format_compact!("{name}.."),
                }));
                pretty_pattern_elts(buf, open, &elts, close)
            }
            P::SliceSuffix { all: _, head, suffix } => {
                let mut elts: SmallVec<[PatElt<'_>; 8]> =
                    SmallVec::from_iter([PatElt::Text(match head {
                        None => format_compact!(".."),
                        Some(name) => format_compact!("{name}.."),
                    })]);
                elts.extend(suffix.iter().map(PatElt::Pat));
                pretty_pattern_elts(buf, "[", &elts, "]")
            }
            P::Tuple { all: _, binds } => {
                pretty_pattern_elts(buf, "(", &pats(binds), ")")
            }
            P::Variant { all: _, tag, binds } if binds.is_empty() => {
                writeln!(buf, "`{tag}")
            }
            P::Variant { all: _, tag, binds } => {
                pretty_pattern_elts(buf, &format_compact!("`{tag}("), &pats(binds), ")")
            }
            P::Abstract { name, bind, .. } => {
                write!(buf, "{name}(")?;
                bind.fmt_pretty(buf)?;
                buf.kill_newline();
                writeln!(buf, ")")
            }
            P::Or(alts) => {
                for (i, p) in alts.iter().enumerate() {
                    if i > 0 {
                        write!(buf, "| ")?
                    }
                    p.fmt_pretty(buf)?
                }
                Ok(())
            }
            P::Struct { exhaustive, all: _, binds } => {
                let mut elts: SmallVec<[PatElt<'_>; 8]> = printed_fields(binds)
                    .into_iter()
                    .map(|(name, pat)| match pat {
                        None => PatElt::Text(name.as_str().into()),
                        Some(pat) => PatElt::Field(name.as_str(), pat),
                    })
                    .collect();
                if !exhaustive {
                    elts.push(PatElt::Text(format_compact!("..")));
                }
                pretty_pattern_elts(buf, "{", &elts, "}")
            }
        }
    }
}

/// The order a use statement lists names in: segment by segment, the
/// name that ends (`self`) first, then the path roots, then the rest by
/// name, a glob last.
pub(crate) fn cmp_use_items(a: &UseItem, b: &UseItem) -> Ordering {
    let key = use_seg_key;
    let (mut pa, mut pb) = (Path::parts(&a.path.0), Path::parts(&b.path.0));
    loop {
        let (sa, sb) = (pa.next(), pb.next());
        match key(sa).cmp(&key(sb)) {
            Ordering::Equal if sa.is_none() => break a.rename.cmp(&b.rename),
            Ordering::Equal => (),
            o => break o,
        }
    }
}

pub(crate) fn use_seg_key(s: Option<&str>) -> (u8, &str) {
    match s {
        None => (0, ""),
        Some("self") => (1, ""),
        Some("super") => (2, ""),
        Some("package") => (3, ""),
        Some("*") => (5, ""),
        Some(s) => (4, s),
    }
}

pub(crate) fn use_seg(item: &UseItem, depth: usize) -> Option<&str> {
    Path::parts(&item.path.0).nth(depth)
}

pub(super) fn use_decorated(names: &[UseItem]) -> bool {
    print_as_written() && names.iter().any(|n| !n.comments.lines().is_empty())
}

/// The names of a use statement as a tree of path segments: `items` is
/// sorted (`UseItem::sorted`) and shares its first `depth` segments.
#[derive(Clone, Copy)]
struct UseNames<'a> {
    items: &'a [UseItem],
    depth: usize,
}

impl<'a> UseNames<'a> {
    fn comments(&self, kind: UseCommentKind) -> impl Iterator<Item = &'a Comment> {
        let depth = self.depth as u32;
        self.items.iter().flat_map(|i| i.comments.lines()).filter_map(move |c| {
            (print_as_written() && c.depth == depth && c.kind == kind).then_some(&c.line)
        })
    }

    fn comments_at_depth(&self) -> bool {
        print_as_written()
            && self.items.iter().any(|i| {
                i.comments.lines().iter().any(|c| c.depth as usize == self.depth)
            })
    }

    /// The entries at this level: a name that ends here, or every name
    /// continuing through one segment.
    fn entries(self) -> impl Iterator<Item = UseNames<'a>> {
        let UseNames { mut items, depth } = self;
        std::iter::from_fn(move || {
            let seg = use_seg(items.first()?, depth);
            let ends =
                |i: &UseItem| use_seg(i, depth) == seg && use_seg(i, depth + 1).is_none();
            // a name written twice, and a glob, are entries of their own:
            // neither can stand as a group's `self`
            let alone =
                ends(&items[0]) && (seg == Some("*") || items.get(1).is_some_and(ends));
            let n = match seg {
                None => 1,
                Some(_) if alone => 1,
                Some(_) => items.iter().take_while(|i| use_seg(i, depth) == seg).count(),
            };
            let (entry, rest) = items.split_at(n);
            items = rest;
            Some(UseNames { items: entry, depth })
        })
    }

    /// The names under this entry's segment.
    fn under(&self) -> UseNames<'a> {
        UseNames { items: self.items, depth: self.depth + 1 }
    }

    /// Write this entry up to a group that must be laid out: the rest
    /// of the entry when it has one, else nothing.
    fn write_path(&self, f: &mut impl Write) -> Result<Option<UseNames<'a>>, fmt::Error> {
        let mut this = *self;
        loop {
            match use_seg(&this.items[0], this.depth) {
                None => write!(f, "self")?,
                Some(seg) => {
                    write!(f, "{seg}")?;
                    let under = this.under();
                    let ends = under.items.len() == 1
                        && use_seg(&under.items[0], under.depth).is_none();
                    if !ends || under.comments_at_depth() {
                        write!(f, "::")?;
                        let mut entries = under.entries();
                        match (entries.next(), entries.next()) {
                            (Some(only), None)
                                if use_seg(&only.items[0], only.depth).is_some()
                                    && !under.comments_at_depth() =>
                            {
                                this = only;
                                continue;
                            }
                            _ => return Ok(Some(under)),
                        }
                    }
                }
            }
            if let Some(n) = &this.items[0].rename {
                write!(f, " as {n}")?;
            }
            return Ok(None);
        }
    }

    fn write_entry(&self, f: &mut impl Write) -> fmt::Result {
        match self.write_path(f)? {
            None => Ok(()),
            Some(group) => group.write_group(f),
        }
    }

    fn write_group(&self, f: &mut impl Write) -> fmt::Result {
        write!(f, "{{")?;
        for (i, e) in self.entries().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            e.write_entry(f)?;
        }
        write!(f, "}}")
    }

    fn pretty_group(&self, buf: &mut PrettyBuf) -> fmt::Result {
        writeln!(buf, "{{")?;
        buf.nested::<fmt::Result, _>(|buf| {
            let n = self.entries().count();
            for (i, e) in self.entries().enumerate() {
                write_comments(buf, e.comments(UseCommentKind::Above))?;
                let start = buf.mark();
                e.write_entry(buf)?;
                if buf.width_since(start) >= buf.limit || use_decorated(e.items) {
                    buf.rollback(start);
                    if let Some(group) = e.write_path(buf)? {
                        group.pretty_group(buf)?;
                    }
                }
                item_sep(
                    buf,
                    if i + 1 < n { "," } else { "" },
                    e.comments(UseCommentKind::Eol).next().map(|c| &c.text),
                )?;
            }
            write_comments(buf, self.comments(UseCommentKind::Below))?;
            Ok(())
        })?;
        writeln!(buf, "}}")
    }
}

/// A use statement: whether it reexports, and its names.
pub(super) struct UseStmt<'a>(pub(super) bool, pub(super) &'a [UseItem]);

impl fmt::Display for UseStmt<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write_use_names(f, self.0, self.1)
    }
}

impl PrettyDisplay for UseStmt<'_> {
    fn decorated(&self) -> bool {
        use_decorated(self.1)
    }

    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        pretty_use_names(buf, self.0, self.1)
    }
}

fn write_use_head(f: &mut impl Write, reexport: bool) -> fmt::Result {
    write!(f, "{}use ", if reexport { "pub " } else { "" })
}

/// Print a use statement's names as one tree, every shared prefix
/// written once (`use a::b`, `use a::{self, b, c::{d, e}}`, `use {a, b}`).
fn write_use_names(f: &mut impl Write, reexport: bool, names: &[UseItem]) -> fmt::Result {
    let names = UseNames { items: names, depth: 0 };
    write_use_head(f, reexport)?;
    let mut entries = names.entries();
    match (entries.next(), entries.next()) {
        (Some(only), None) => only.write_entry(f),
        _ => names.write_group(f),
    }
}

/// `write_use_names` with every group that does not fit its line laid
/// out one entry to a line.
fn pretty_use_names(
    buf: &mut PrettyBuf,
    reexport: bool,
    names: &[UseItem],
) -> fmt::Result {
    let names = UseNames { items: names, depth: 0 };
    write_use_head(buf, reexport)?;
    if names.comments_at_depth() {
        return names.pretty_group(buf);
    }
    let mut entries = names.entries();
    match (entries.next(), entries.next()) {
        (Some(only), None) => match only.write_path(buf)? {
            None => writeln!(buf),
            Some(group) => group.pretty_group(buf),
        },
        _ => names.pretty_group(buf),
    }
}
