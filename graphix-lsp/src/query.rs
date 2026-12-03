//! Hover, definition and references. Each resolves what the cursor is
//! on to a [`Target`] within one [`Checked`], then answers from the
//! check's side-channels. Nothing is answered by looking a word up: a
//! cursor on something the check did not record (a field, a tag, a
//! keyword) has no target.

use crate::{
    position::LineIndexes,
    state::{Checked, ServerState},
    text::{covers, ident_at, zero_based},
    uri::canonical_uri_path,
};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use graphix_types::{
    BindId, PrintFlag, SourcePosition,
    env::{Bind, TraitDef, TypeDef},
    expr::{ModPath, Origin, Source},
    format_with_flags,
    ide::{Ide, ModuleRefSite, TypeSigImplLink},
    mod_root,
    typ::{TVar, Type, tvar::HeldQuantifiers},
};
use lsp_types::{
    Hover, HoverContents, Location, MarkupContent, MarkupKind, Position, Range, Uri,
};
use netidx_core::path::Path as NPath;
use poolshark::local::LPooled;
use std::{cell::RefCell, fmt::Write, path::Path};

#[derive(Debug, Clone, PartialEq)]
enum Target {
    Bind(BindId),
    /// By canonical path.
    Module(ModPath),
    /// By the scope that defines it and its name there.
    Type(ModPath, CompactString),
}

/// One query: a cursor in a file, over the check that covers the file.
pub(crate) struct Query<'a> {
    state: &'a ServerState,
    checked: &'a Checked,
    file: &'a Path,
    cursor: Position,
    ident: CompactString,
    /// The lines of each text a location is read in.
    texts: RefCell<LineIndexes>,
}

pub(crate) fn in_file(ori: &Origin, file: &Path) -> bool {
    matches!(&ori.source, Source::File(p) if p == file)
}

fn basename(path: &ModPath) -> &str {
    NPath::basename(&path.0).unwrap_or("")
}

/// `path` with its last `n` segments dropped.
fn truncated(path: &ModPath, n: usize) -> ModPath {
    let mut s: &str = &path.0;
    for _ in 0..n {
        s = NPath::dirname(s).unwrap_or("/");
    }
    ModPath(NPath::from(ArcStr::from(s)))
}

/// A binding's type for display: a hover's, an outline's, a completion's
/// (the server's and the REPL's). The type is read off the bounds of the
/// cells it holds ([`Type::read_off`]), and `name_auto_variables` names each
/// function type's open auto variables once it is resolved. A header
/// lists only the quantifiers a call still picks, as a checker message's does.
pub fn display_type(typ: &Type) -> CompactString {
    display_holding(typ, &[])
}

/// The quantifiers of the definitions whose text holds `cursor` in
/// `file`: there they are each definition's own, which no call picks.
pub(crate) fn held_at(ide: &Ide, file: &Path, cursor: Position) -> LPooled<Vec<TVar>> {
    let around = ide.held.iter().filter(|h| {
        in_file(&h.ori, file) && zero_based(h.pos) <= cursor && cursor < zero_based(h.end)
    });
    around.flat_map(|h| h.cells.iter().cloned()).collect()
}

/// A type shown where `held` ([`held_at`]) are held ([`display_type`]).
pub(crate) fn display_holding(typ: &Type, held: &[TVar]) -> CompactString {
    let read = typ.read_off(held);
    let (resolved, held) = HeldQuantifiers::resolving(&read, held);
    let resolved = resolved.name_auto_variables(held.cells());
    format_with_flags(PrintFlag::ReplacePrims | PrintFlag::StandingHeaders, || {
        held.printing(|| format_compact!("{resolved}"))
    })
}

/// A typedef as its declaration reads: `type Pair<'a: Bound> = body`,
/// `type Counter = Abstract<i64>` when its representation is visible, or
/// `type Counter = Abstract<..>` when it is hidden.
pub(crate) fn typedef_decl(name: &str, td: &TypeDef) -> CompactString {
    let mut decl = format_compact!("type {name}");
    for (i, (tv, bound)) in td.params().iter().enumerate() {
        decl.push_str(if i == 0 { "<" } else { ", " });
        let _ = write!(decl, "{tv}");
        if let Some(bound) = bound {
            let _ = write!(decl, ": {bound}");
        }
    }
    if !td.params().is_empty() {
        decl.push('>');
    }
    match (td.typ(), &td.rep) {
        (Type::Abstract { .. }, Some(rep)) => {
            let _ = write!(decl, " = Abstract<{rep}>");
        }
        (Type::Abstract { .. }, None) => decl.push_str(" = Abstract<..>"),
        (typ, _) => {
            let _ = write!(decl, " = {typ}");
        }
    }
    decl
}

fn markdown(code: &str, doc: Option<&ArcStr>) -> Hover {
    let mut value = format!("```graphix\n{code}\n```");
    if let Some(doc) = doc {
        value.push_str("\n\n");
        value.push_str(doc);
    }
    let contents = MarkupContent { kind: MarkupKind::Markdown, value };
    Hover { contents: HoverContents::Markup(contents), range: None }
}

impl<'a> Query<'a> {
    pub(crate) fn new(
        state: &'a ServerState,
        uri: &Uri,
        file: &'a Path,
        position: Position,
    ) -> Option<Self> {
        let checked = state.checked_for(file)?;
        let cursor = state.decode(uri, position);
        let ident = ident_at(&state.document(uri)?.text, cursor)?;
        Some(Self { state, checked, file, cursor, ident, texts: RefCell::default() })
    }

    /// The `len` characters written at `at`.
    fn location(&self, ori: &Origin, at: Position, len: usize) -> Option<Location> {
        let Source::File(path) = &ori.source else { return None };
        let end = Position { line: at.line, character: at.character + len as u32 };
        let mut texts = self.texts.borrow_mut();
        let lines = texts.of(&ori.text);
        let range = Range {
            start: self.state.encode(lines, at),
            end: self.state.encode(lines, end),
        };
        Some(Location { uri: self.state.uri_of(path)?, range })
    }

    /// Each segment of the path `name` written at `pos`: where it stands,
    /// and its length.
    fn segments(pos: SourcePosition, name: &ModPath) -> Vec<(Position, usize)> {
        let start = zero_based(pos);
        let mut col = start.character;
        format_compact!("{name}")
            .split("::")
            .map(|seg| {
                let len = seg.chars().count();
                let at = Position { line: start.line, character: col };
                col += len as u32 + 2;
                (at, len)
            })
            .collect()
    }

    /// The module the segments of `name` before its last `after` name,
    /// written in `site` and naming an item in `item_scope`: a run of
    /// leading keywords names where it leads from `site`; any other
    /// segment, which every later one descends from, `item_scope` less
    /// the segments after it.
    fn prefix_module(
        &self,
        name: &ModPath,
        after: usize,
        site: &ModPath,
        item_scope: &ModPath,
    ) -> Option<ModPath> {
        let parts: LPooled<Vec<&str>> = NPath::parts(&name.0).collect();
        let prefix = &parts[..parts.len().checked_sub(after)?];
        Some(match self.checked.env.path_anchor(site, prefix).ok()? {
            Some(anchor) => ModPath(NPath::from(ArcStr::from(mod_root(anchor)))),
            None => truncated(item_scope, after - 1),
        })
    }

    /// Each segment of a `use` item that stands in this statement,
    /// with where it stands and the canonical path it names.
    fn use_segments(
        m: &'a ModuleRefSite,
    ) -> impl Iterator<Item = (&'a str, Position, ModPath)> + 'a {
        let at = m.segments.iter().flat_map(|w| w.0.iter());
        let n = NPath::levels(&m.name.0);
        NPath::parts(&m.name.0).zip(at).enumerate().map(move |(i, (seg, at))| {
            (seg, zero_based(*at), truncated(&m.canonical, n - 1 - i))
        })
    }

    fn bind(&self, id: BindId) -> Option<&'a Bind> {
        let Checked { env, ide } = self.checked;
        env.by_id
            .get(&id)
            .map(|b| &**b)
            .or_else(|| ide.binds.iter().rev().find(|b| b.id == id))
    }

    fn typedef(&self, scope: &ModPath, name: &str) -> Option<&'a TypeDef> {
        let Checked { env, ide } = self.checked;
        env.lexical.typedefs.get(scope).and_then(|defs| defs.get(name)).or_else(|| {
            ide.typedefs
                .iter()
                .rev()
                .find(|(s, n, _)| s == scope && n.as_str() == name)
                .map(|(_, _, td)| td)
        })
    }

    /// The trait whose module-like scope is `path`, if one is.
    fn trait_at(&self, path: &ModPath) -> Option<&'a TraitDef> {
        let env = &self.checked.env;
        let id = env.lexical.traits.get(&truncated(path, 1))?.get(basename(path))?;
        env.trait_defs.get(id).map(|d| &**d)
    }

    fn trait_location(&self, def: &TraitDef) -> Option<Location> {
        self.location(&def.ori, zero_based(def.pos), def.name.chars().count())
    }

    /// What a canonical path names: a value before a type before a
    /// module (`tui::text` is a function and its module).
    fn named(&self, canonical: &ModPath) -> Option<Target> {
        let env = &self.checked.env;
        let scope = truncated(canonical, 1);
        let name = basename(canonical);
        if let Some(id) = env.lexical.binds.get(&scope).and_then(|b| b.get(name)) {
            return Some(Target::Bind(*id));
        }
        if self.typedef(&scope, name).is_some() {
            return Some(Target::Type(scope, name.into()));
        }
        env.lexical.modules.contains(canonical).then(|| Target::Module(canonical.clone()))
    }

    /// The target under the cursor and the name it is written by.
    fn target(&self) -> Option<(Target, CompactString)> {
        let Checked { env, ide } = self.checked;
        // The path `name`, written at `pos`, when the cursor is on one of its
        // segments: the written path, and how many segments follow the one
        // under the cursor.
        let on = |ori: &Origin, pos: SourcePosition, name: &ModPath| {
            if !in_file(ori, self.file) || zero_based(pos).line != self.cursor.line {
                return None;
            }
            let segs = Self::segments(pos, name);
            let i = segs.iter().position(|(at, len)| covers(*at, *len, self.cursor))?;
            let written = format_compact!("{name}");
            let seg = written.split("::").nth(i)?;
            (seg == self.ident.as_str()).then(|| (written.clone(), segs.len() - 1 - i))
        };
        // a segment before the last names the module of its prefix
        for r in ide.references.iter() {
            if let Some((written, after)) = on(&r.ori, r.pos, &r.name) {
                if after == 0 {
                    return Some((Target::Bind(r.bind_id), written));
                }
                let scope = &self.bind(r.bind_id)?.scope;
                let module = self.prefix_module(&r.name, after, &r.scope, scope)?;
                return Some((Target::Module(module), self.ident.clone()));
            }
        }
        for t in ide.type_refs.iter() {
            if let Some((written, after)) = on(&t.ori, t.pos, &t.name) {
                if after == 0 {
                    return Some((
                        Target::Type(t.canonical_scope.clone(), t.canonical_name.clone()),
                        written,
                    ));
                }
                let module =
                    self.prefix_module(&t.name, after, &t.scope, &t.canonical_scope)?;
                return Some((Target::Module(module), self.ident.clone()));
            }
        }
        let here = |at: Position| covers(at, self.ident.chars().count(), self.cursor);
        for m in ide.module_references.iter().filter(|m| in_file(&m.ori, self.file)) {
            if m.segments.is_none() {
                if basename(&m.name) == self.ident.as_str()
                    && m.written_pos().is_some_and(|pos| here(zero_based(pos)))
                {
                    return Some((
                        Target::Module(m.canonical.clone()),
                        self.ident.clone(),
                    ));
                }
                continue;
            }
            for (seg, at, canonical) in Self::use_segments(m) {
                if seg == self.ident.as_str() && here(at) {
                    return self.named(&canonical).map(|t| (t, seg.into()));
                }
            }
        }
        for b in ide.binds.iter() {
            if b.name == self.ident
                && in_file(&b.ori, self.file)
                && here(zero_based(b.pos))
            {
                return Some((Target::Bind(b.id), b.name.clone()));
            }
        }
        // a trait is the module its methods are in
        for (_, defs) in &env.lexical.traits {
            if let Some(id) = defs.get(self.ident.as_str())
                && let Some(def) = env.trait_def(*id)
                && in_file(&def.ori, self.file)
                && here(zero_based(def.pos))
            {
                return Some((
                    Target::Module(def.path.clone()),
                    def.name.as_str().into(),
                ));
            }
        }
        for (scope, defs) in &env.lexical.typedefs {
            if let Some(td) = defs.get(self.ident.as_str())
                && in_file(td.ori(), self.file)
                && here(zero_based(td.pos()))
            {
                return Some((
                    Target::Type(scope.clone(), self.ident.clone()),
                    self.ident.clone(),
                ));
            }
        }
        for (scope, name, td) in ide.typedefs.iter() {
            if name.as_str() == self.ident.as_str()
                && in_file(td.ori(), self.file)
                && here(zero_based(td.pos()))
            {
                return Some((Target::Type(scope.clone(), name.clone()), name.clone()));
            }
        }
        for l in ide.type_sig_links.iter() {
            if l.name.as_str() == self.ident.as_str()
                && ((in_file(&l.sig_ori, self.file) && here(zero_based(l.sig_pos)))
                    || (in_file(&l.impl_ori, self.file) && here(zero_based(l.impl_pos))))
            {
                return Some((
                    Target::Type(l.scope.clone(), l.name.clone()),
                    l.name.clone(),
                ));
            }
        }
        None
    }

    /// The field selected under the cursor (`s.f`), with its type.
    fn field(&self, held: &[TVar]) -> Option<Hover> {
        let fields = self.checked.ide.field_refs.iter();
        let mut here = fields.filter(|f| {
            in_file(&f.ori, self.file)
                && f.name.as_str() == self.ident.as_str()
                && covers(zero_based(f.pos), self.ident.chars().count(), self.cursor)
        });
        let f = here.next()?;
        let typ = display_holding(&f.typ, held);
        Some(markdown(&format_compact!("{}: {typ}", f.name), None))
    }

    pub(crate) fn hover(&self) -> Option<Hover> {
        let held = held_at(&self.checked.ide, self.file, self.cursor);
        if let Some(field) = self.field(&held) {
            return Some(field);
        }
        let (target, written) = self.target()?;
        Some(match target {
            Target::Bind(id) => {
                let bind = self.bind(id)?;
                let bind_type = display_holding(&bind.typ, &held);
                let code = format_compact!("{written}: {bind_type}");
                markdown(&code, bind.doc.as_ref())
            }
            Target::Type(scope, name) => {
                let td = self.typedef(&scope, &name)?;
                markdown(&typedef_decl(&name, td), td.doc.as_ref())
            }
            Target::Module(canonical) => match self.trait_at(&canonical) {
                Some(def) => {
                    let mut code = format_compact!("trait {} {{\n", def.name);
                    for m in def.methods.iter() {
                        code.push_str(&format_compact!(
                            "    val {}: {};\n",
                            m.name,
                            m.typ
                        ));
                    }
                    code.push('}');
                    markdown(&code, def.doc.as_ref())
                }
                None => markdown(&format_compact!("mod {canonical}"), None),
            },
        })
    }

    /// The other side of a `.gxi` `val` ↔ `.gx` `let` pair.
    fn sig_partner(&self, id: BindId) -> Option<BindId> {
        self.checked.ide.sig_links.iter().find_map(|l| {
            if l.sig_id == id {
                Some(l.impl_id)
            } else if l.impl_id == id {
                Some(l.sig_id)
            } else {
                None
            }
        })
    }

    /// The `.gxi` `type T` ↔ `.gx` `type T = …` link for `(scope, name)`, if any.
    fn type_sig_link(&self, scope: &ModPath, name: &str) -> Option<&'a TypeSigImplLink> {
        self.checked
            .ide
            .type_sig_links
            .iter()
            .find(|l| l.scope == *scope && l.name.as_str() == name)
    }

    fn bind_location(&self, id: BindId) -> Option<Location> {
        let b = self.bind(id)?;
        self.location(&b.ori, zero_based(b.pos), b.name.chars().count())
    }

    fn type_location(&self, scope: &ModPath, name: &str) -> Option<Location> {
        let td = self.typedef(scope, name)?;
        self.location(td.ori(), zero_based(td.pos()), name.chars().count())
    }

    /// A reference goes to its declaration; an interface `val` or `type`
    /// goes to its implementation (and vice versa).
    pub(crate) fn definition(&self) -> Option<Location> {
        match self.target()?.0 {
            Target::Bind(id) => {
                let decl = self.bind_location(id);
                // on the declaration itself, not merely on its line
                let here = self.bind(id).is_some_and(|b| {
                    in_file(&b.ori, self.file)
                        && covers(zero_based(b.pos), b.name.chars().count(), self.cursor)
                });
                match self.sig_partner(id) {
                    Some(partner) if here => self.bind_location(partner).or(decl),
                    Some(_) | None => decl,
                }
            }
            Target::Type(scope, name) => {
                let decl = self.type_location(&scope, &name);
                let len = name.chars().count();
                match self.type_sig_link(&scope, &name) {
                    Some(l)
                        if in_file(&l.sig_ori, self.file)
                            && covers(zero_based(l.sig_pos), len, self.cursor) =>
                    {
                        self.location(&l.impl_ori, zero_based(l.impl_pos), len).or(decl)
                    }
                    Some(l)
                        if in_file(&l.impl_ori, self.file)
                            && covers(zero_based(l.impl_pos), len, self.cursor) =>
                    {
                        self.location(&l.sig_ori, zero_based(l.sig_pos), len).or(decl)
                    }
                    Some(_) | None => decl,
                }
            }
            Target::Module(canonical) => {
                if let Some(def) = self.trait_at(&canonical) {
                    return self.trait_location(def);
                }
                let ide = &self.checked.ide;
                let ori = ide.module_references.iter().find_map(|m| {
                    (m.canonical == canonical).then_some(m.def_ori.as_ref()).flatten()
                })?;
                self.location(ori, Position::default(), 0)
            }
        }
    }

    pub(crate) fn references(&self, include_declaration: bool) -> Vec<Location> {
        let Some((target, _)) = self.target() else { return vec![] };
        let ide = &self.checked.ide;
        let mut out: Vec<Location> = vec![];
        let mut targets = vec![target.clone()];
        if let Target::Bind(id) = target {
            targets.extend(self.sig_partner(id).map(Target::Bind));
        }
        // a path's last segment names its item, each segment before it the
        // module of its prefix
        let mut path = |ori: &Origin,
                        pos,
                        name: &ModPath,
                        site: &ModPath,
                        item: Target,
                        scope: &ModPath| {
            let segs = Self::segments(pos, name);
            let n = segs.len();
            for (i, (at, len)) in segs.into_iter().enumerate() {
                let t = match n - 1 - i {
                    0 => Some(item.clone()),
                    after => {
                        self.prefix_module(name, after, site, scope).map(Target::Module)
                    }
                };
                if t.is_some_and(|t| targets.contains(&t)) {
                    out.extend(self.location(ori, at, len));
                }
            }
        };
        for r in ide.references.iter() {
            let Some(b) = self.bind(r.bind_id) else { continue };
            path(&r.ori, r.pos, &r.name, &r.scope, Target::Bind(r.bind_id), &b.scope);
        }
        for t in ide.type_refs.iter() {
            let item = Target::Type(t.canonical_scope.clone(), t.canonical_name.clone());
            path(&t.ori, t.pos, &t.name, &t.scope, item, &t.canonical_scope);
        }
        for m in ide.module_references.iter() {
            if m.segments.is_none() {
                if targets.contains(&Target::Module(m.canonical.clone()))
                    && let Some(pos) = m.written_pos()
                {
                    let len = basename(&m.name).chars().count();
                    out.extend(self.location(&m.ori, zero_based(pos), len));
                }
                continue;
            }
            for (seg, at, canonical) in Self::use_segments(m) {
                if self.named(&canonical).is_some_and(|t| targets.contains(&t)) {
                    out.extend(self.location(&m.ori, at, seg.chars().count()));
                }
            }
        }
        if include_declaration {
            for t in &targets {
                match t {
                    Target::Bind(id) => out.extend(self.bind_location(*id)),
                    Target::Type(scope, name) => {
                        out.extend(self.type_location(scope, name));
                        if let Some(l) = self.type_sig_link(scope, name) {
                            let len = name.chars().count();
                            out.extend(self.location(
                                &l.sig_ori,
                                zero_based(l.sig_pos),
                                len,
                            ));
                            out.extend(self.location(
                                &l.impl_ori,
                                zero_based(l.impl_pos),
                                len,
                            ));
                        }
                    }
                    Target::Module(m) => {
                        out.extend(self.trait_at(m).and_then(|d| self.trait_location(d)));
                    }
                }
            }
        }
        out.sort_by(|a, b| {
            (a.uri.as_str(), a.range.start.line, a.range.start.character).cmp(&(
                b.uri.as_str(),
                b.range.start.line,
                b.range.start.character,
            ))
        });
        out.dedup();
        out
    }
}

impl ServerState {
    pub fn hover(&self, uri: &Uri, position: Position) -> Option<Hover> {
        let file = canonical_uri_path(uri)?;
        Query::new(self, uri, &file, position)?.hover()
    }

    pub fn definition(&self, uri: &Uri, position: Position) -> Option<Location> {
        let file = canonical_uri_path(uri)?;
        Query::new(self, uri, &file, position)?.definition()
    }

    pub fn references(
        &self,
        uri: &Uri,
        position: Position,
        include_declaration: bool,
    ) -> Vec<Location> {
        let Some(file) = canonical_uri_path(uri) else { return vec![] };
        match Query::new(self, uri, &file, position) {
            Some(q) => q.references(include_declaration),
            None => vec![],
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{LspBackend, position::PositionEncoding, uri::path_to_uri};
    use graphix_types::{
        env::Env,
        expr::{BufferOverrides, TypeDefBody, parser},
        ide::TypeRefSite,
        typ::Type,
    };
    use std::path::PathBuf;
    use triomphe::Arc;

    struct StaticBackend(std::sync::Mutex<Option<Checked>>);

    impl LspBackend for StaticBackend {
        fn env(&self) -> Env {
            Env::default()
        }

        fn typecheck_project(
            &self,
            _root: &Path,
            _package: Option<ArcStr>,
        ) -> Result<Checked, crate::CheckError> {
            Ok(self
                .0
                .lock()
                .unwrap()
                .take()
                .unwrap_or_else(|| Checked { env: Env::default(), ide: Ide::default() }))
        }

        fn buffer_overrides(&self) -> BufferOverrides {
            BufferOverrides::default()
        }
    }

    fn state_with(
        dir: &Path,
        files: &[(&str, &str)],
        checked: Checked,
    ) -> (ServerState, Vec<(PathBuf, Uri)>) {
        let mut out = vec![];
        for (rel, text) in files {
            let p = dir.join(rel);
            if let Some(parent) = p.parent() {
                std::fs::create_dir_all(parent).unwrap();
            }
            std::fs::write(&p, text).unwrap();
            let u = path_to_uri(&p).unwrap();
            out.push((p, u));
        }
        let mut state = ServerState::new(
            std::sync::Arc::new(StaticBackend(std::sync::Mutex::new(Some(checked)))),
            vec![dir.to_path_buf()],
            false,
            PositionEncoding::Utf16,
        );
        for ((_, u), (_, text)) in out.iter().zip(files.iter()) {
            state.set_document(u.clone(), (*text).into(), 1);
        }
        state.flush();
        (state, out)
    }

    fn origin_of(p: &Path, text: &str) -> Arc<Origin> {
        Arc::new(Origin::new(None, Source::File(p.to_path_buf()), ArcStr::from(text)))
    }

    fn hover_sig(h: Option<Hover>) -> Option<String> {
        match h?.contents {
            HoverContents::Markup(m) => m.value.lines().nth(1).map(str::to_string),
            _ => None,
        }
    }

    #[test]
    fn typedef_decl_prints_abstract_representations_and_hidden_form() {
        let mut env = Env::default();
        let scope = ModPath::root();
        let ori = Arc::new(Origin::default());
        let i64_ty = parser::parse_type("i64").unwrap();
        env.deftype(
            &scope,
            "Counter",
            Arc::from_iter([]),
            &TypeDefBody::Abstract(Some(i64_ty.clone())),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            ori.clone(),
        )
        .unwrap();
        env.deftype(
            &scope,
            "Handle",
            Arc::from_iter([]),
            &TypeDefBody::Abstract(None),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            ori.clone(),
        )
        .unwrap();
        let param = TVar::empty_named(arcstr::literal!("a"));
        env.deftype(
            &scope,
            "Boxed",
            Arc::from_iter([(param.clone(), None)]),
            &TypeDefBody::Abstract(Some(Type::TVar(param))),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            ori.clone(),
        )
        .unwrap();
        env.deftype(
            &scope,
            "Num",
            Arc::from_iter([]),
            &TypeDefBody::Alias(i64_ty),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            ori,
        )
        .unwrap();
        let defs = env.lexical.typedefs.get(&scope).unwrap();
        assert_eq!(
            typedef_decl("Counter", defs.get("Counter").unwrap()),
            "type Counter = Abstract<i64>"
        );
        assert_eq!(
            typedef_decl("Handle", defs.get("Handle").unwrap()),
            "type Handle = Abstract<..>"
        );
        assert_eq!(
            typedef_decl("Boxed", defs.get("Boxed").unwrap()),
            "type Boxed<'a> = Abstract<'a>"
        );
        assert_eq!(typedef_decl("Num", defs.get("Num").unwrap()), "type Num = i64");
    }

    #[test]
    fn aliased_type_ref_uses_canonical_name() {
        let dir = tempfile::tempdir().unwrap();
        let main_text = "mod util;\nlet p: P = {x: 1, y: 2};\nlet q: util::Point = p;\n";
        let util_text = "type Point = {x: i64, y: i64};\n";
        let util_p = dir.path().join("util.gx");
        let main_p = dir.path().join("main.gx");
        let util_ori = origin_of(&util_p, util_text);
        let main_ori = origin_of(&main_p, main_text);
        let util_scope = ModPath(NPath::from(arcstr::literal!("/util")));
        let mut env = Env::default();
        let mut ide = Ide::new();
        env.deftype(
            &util_scope,
            "Point",
            Arc::from_iter([]),
            &TypeDefBody::Alias(parser::parse_type("{x: i64, y: i64}").unwrap()),
            true,
            None,
            SourcePosition { line: 1, column: 6 },
            SourcePosition { line: 1, column: 1 },
            util_ori.clone(),
        )
        .unwrap();
        ide.type_refs.push(TypeRefSite {
            pos: SourcePosition { line: 2, column: 8 },
            ori: main_ori.clone(),
            scope: ModPath::root(),
            name: ModPath(NPath::from(arcstr::literal!("P"))),
            canonical_scope: util_scope.clone(),
            canonical_name: CompactString::const_new("Point"),
        });
        ide.type_refs.push(TypeRefSite {
            pos: SourcePosition { line: 3, column: 8 },
            ori: main_ori,
            scope: ModPath::root(),
            name: ModPath(NPath::from(arcstr::literal!("util/Point"))),
            canonical_scope: util_scope,
            canonical_name: CompactString::const_new("Point"),
        });
        let (state, files) = state_with(
            dir.path(),
            &[("main.gx", main_text), ("util.gx", util_text)],
            Checked { env, ide },
        );
        let main_u = &files[0].1;
        let util_u = &files[1].1;
        let p_pos = Position::new(1, 7);
        let point_pos = Position::new(2, 13);
        assert_eq!(
            hover_sig(state.hover(main_u, p_pos)).as_deref(),
            Some("type Point = { x: i64, y: i64 }")
        );
        let def = state.definition(main_u, p_pos).unwrap();
        assert_eq!(def.uri, *util_u);
        assert_eq!(def.range.start, Position::new(0, 5));
        let refs_p = state.references(main_u, p_pos, true);
        let refs_point = state.references(main_u, point_pos, true);
        assert_eq!(refs_p, refs_point);
        assert_eq!(refs_p.len(), 3);
        assert!(refs_p.iter().any(|l| l.uri == *main_u && l.range.start == p_pos));
    }

    #[test]
    fn function_local_typedef_falls_back_to_ide_sink() {
        let dir = tempfile::tempdir().unwrap();
        let main_text = "let f = |x: i64| {\n  type Inner = (i64, i64);\n  let t: Inner = (x, x);\n  t.0\n};\n";
        let main_p = dir.path().join("main.gx");
        let main_ori = origin_of(&main_p, main_text);
        let fn_scope = ModPath(NPath::from(arcstr::literal!("/_fn0")));
        let mut env = Env::default();
        env.deftype(
            &fn_scope,
            "Inner",
            Arc::from_iter([]),
            &TypeDefBody::Alias(parser::parse_type("(i64, i64)").unwrap()),
            true,
            None,
            SourcePosition { line: 2, column: 8 },
            SourcePosition { line: 2, column: 3 },
            main_ori.clone(),
        )
        .unwrap();
        let td = env
            .lexical
            .typedefs
            .get(&fn_scope)
            .and_then(|m| m.get("Inner"))
            .unwrap()
            .clone();
        env.undeftype(&fn_scope, "Inner");
        let mut ide = Ide::new();
        ide.typedefs.push((fn_scope.clone(), CompactString::const_new("Inner"), td));
        ide.type_refs.push(TypeRefSite {
            pos: SourcePosition { line: 3, column: 10 },
            ori: main_ori,
            scope: fn_scope.clone(),
            name: ModPath(NPath::from(arcstr::literal!("Inner"))),
            canonical_scope: fn_scope,
            canonical_name: CompactString::const_new("Inner"),
        });
        let (state, files) =
            state_with(dir.path(), &[("main.gx", main_text)], Checked { env, ide });
        let main_u = &files[0].1;
        let decl_pos = Position::new(1, 7);
        let use_pos = Position::new(2, 9);
        for pos in [decl_pos, use_pos] {
            assert_eq!(
                hover_sig(state.hover(main_u, pos)).as_deref(),
                Some("type Inner = (i64, i64)")
            );
            let def = state.definition(main_u, pos).unwrap();
            assert_eq!(def.uri, *main_u);
            assert_eq!(def.range.start, decl_pos);
            let refs = state.references(main_u, pos, true);
            assert_eq!(refs.len(), 2);
            assert_eq!(refs[0].range.start, decl_pos);
            assert_eq!(refs[1].range.start, use_pos);
        }
    }

    #[test]
    fn type_sig_link_connects_sig_and_impl_declarations() {
        let dir = tempfile::tempdir().unwrap();
        let gx_text = "type Counter = Abstract<i64>;\n";
        let gxi_text = "/// a counter\ntype Counter;\nval make: fn(n: i64) -> Counter;\n";
        let gx_p = dir.path().join("app.gx");
        let gxi_p = dir.path().join("app.gxi");
        let gx_ori = origin_of(&gx_p, gx_text);
        let gxi_ori = origin_of(&gxi_p, gxi_text);
        let mut env = Env::default();
        let mut ide = Ide::new();
        env.deftype(
            &ModPath::root(),
            "Counter",
            Arc::from_iter([]),
            &TypeDefBody::Abstract(Some(parser::parse_type("i64").unwrap())),
            true,
            None,
            SourcePosition { line: 1, column: 6 },
            SourcePosition { line: 1, column: 1 },
            gx_ori.clone(),
        )
        .unwrap();
        ide.type_sig_links.push(TypeSigImplLink {
            scope: ModPath::root(),
            name: CompactString::const_new("Counter"),
            sig_pos: SourcePosition { line: 2, column: 6 },
            sig_ori: gxi_ori.clone(),
            impl_pos: SourcePosition { line: 1, column: 6 },
            impl_ori: gx_ori,
        });
        ide.type_refs.push(TypeRefSite {
            pos: SourcePosition { line: 3, column: 25 },
            ori: gxi_ori,
            scope: ModPath::root(),
            name: ModPath(NPath::from(arcstr::literal!("Counter"))),
            canonical_scope: ModPath::root(),
            canonical_name: CompactString::const_new("Counter"),
        });
        let (state, files) = state_with(
            dir.path(),
            &[("app.gx", gx_text), ("app.gxi", gxi_text)],
            Checked { env, ide },
        );
        let gx_u = &files[0].1;
        let gxi_u = &files[1].1;
        let impl_pos = Position::new(0, 5);
        let sig_pos = Position::new(1, 5);
        let ref_pos = Position::new(2, 24);
        assert_eq!(
            hover_sig(state.hover(gxi_u, sig_pos)).as_deref(),
            Some("type Counter = Abstract<i64>")
        );
        assert_eq!(
            hover_sig(state.hover(gx_u, impl_pos)).as_deref(),
            Some("type Counter = Abstract<i64>")
        );
        assert_eq!(state.definition(gxi_u, sig_pos).unwrap().uri, *gx_u);
        assert_eq!(state.definition(gxi_u, sig_pos).unwrap().range.start, impl_pos);
        assert_eq!(state.definition(gx_u, impl_pos).unwrap().uri, *gxi_u);
        assert_eq!(state.definition(gx_u, impl_pos).unwrap().range.start, sig_pos);
        assert_eq!(state.definition(gxi_u, ref_pos).unwrap().uri, *gx_u);
        let refs = state.references(gxi_u, sig_pos, true);
        assert_eq!(refs.len(), 3);
        assert!(refs.iter().any(|l| l.uri == *gx_u && l.range.start == impl_pos));
        assert!(refs.iter().any(|l| l.uri == *gxi_u && l.range.start == sig_pos));
        assert!(refs.iter().any(|l| l.uri == *gxi_u && l.range.start == ref_pos));
    }

    #[test]
    fn unwritten_module_ref_is_not_targeted_or_listed() {
        let dir = tempfile::tempdir().unwrap();
        let main_text = "pkg\n";
        let main_p = dir.path().join("main.gx");
        let main_ori = origin_of(&main_p, main_text);
        let mut ide = Ide::new();
        ide.module_references.push(ModuleRefSite {
            pos: SourcePosition::NOWHERE,
            ori: main_ori,
            name: ModPath(NPath::from(arcstr::literal!("pkg"))),
            canonical: ModPath(NPath::from(arcstr::literal!("/pkg"))),
            def_ori: None,
            segments: None,
        });
        let (state, files) = state_with(
            dir.path(),
            &[("main.gx", main_text)],
            Checked { env: Env::default(), ide },
        );
        let main_u = &files[0].1;
        assert!(state.hover(main_u, Position::new(0, 0)).is_none());
        assert!(state.definition(main_u, Position::new(0, 0)).is_none());
        assert!(state.references(main_u, Position::new(0, 0), true).is_empty());
    }
}
