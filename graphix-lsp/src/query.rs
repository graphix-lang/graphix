//! Hover, definition and references. Each resolves what the cursor is
//! on to a [`Target`] within one [`Checked`], then answers from the
//! check's side-channels. Nothing is answered by looking a word up: a
//! cursor on something the check did not record (a field, a tag, a
//! keyword) has no target.

use crate::{
    position::LineIndexes,
    state::{Checked, ServerState},
    text::{covers, ident_at, zero_based},
    uri::uri_to_path,
};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use graphix_types::{
    BindId, PrintFlag, SourcePosition,
    env::{Bind, TraitDef, TypeDef},
    expr::{ModPath, Origin, Source},
    format_with_flags,
    ide::{Ide, ModuleRefSite},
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

    // CR claude for claude: [bug/medium] Types are looked up only in the env the check
    // left, and that env no longer holds a type declared inside a function body. So
    // `type Inner = ..` in `|x| { .. }` answers no hover or definition at its
    // declaration or its uses, and `references` lacks its declaration. A block-local
    // type at top level works. The admin TUI's function-local `type Then` in
    // tui/local.gx hits this. Fix: record each typedef a check declares in an `Ide`
    // sink, as `ide.binds` keeps the binds the env drops, and read it here and in
    // `target`'s declaration loop, as `bind` falls back to `ide.binds`. probe:
    // design/review-2026-11-16/repro/lsp-lambda-local-type.py (lsp-02)
    fn typedef(&self, scope: &ModPath, name: &str) -> Option<&'a TypeDef> {
        self.checked.env.lexical.typedefs.get(scope).and_then(|defs| defs.get(name))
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
                    // CR claude for claude: [bug/medium] A type site's target is built
                    // from its written basename. For `use util::Point as P`, `let p: P`
                    // names `P` in canonical scope `/util`, so `typedef` finds nothing:
                    // hover and definition answer nothing, and `references` of `Point`
                    // omit every `P` site. `TypeRefSite` records only the canonical
                    // scope its name resolved to, not the canonical name. Fix: record
                    // the resolved typedef's canonical name in `TypeRefSite`, filled by
                    // `Env::push_typedef_ref`, the resolve in `typ/mod.rs` and
                    // `Type::record_ide_refs`, and build `Target::Type` from it here
                    // and in `references`. probe:
                    // design/review-2026-11-16/repro/lsp-aliased-type-import.py
                    // (lsp-01)
                    let name = basename(&t.name).into();
                    return Some((
                        Target::Type(t.canonical_scope.clone(), name),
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
                if basename(&m.name) == self.ident.as_str() && here(zero_based(m.pos)) {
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
        // CR claude for claude: [bug/medium] A type declaration is found only as the
        // one typedef the env holds, and nothing links an interface's `type T` to the
        // typedef implementing it (vals have SigImplLink; types have nothing). In a
        // module the implementation's `type Counter = Abstract<i64>` answers no hover,
        // definition or references, and the type's references omit it. In a script's
        // .gxi, `type Counter;` and every type its vals name answer nothing, because
        // check_script_sig records neither the sig typedef nor its type refs. Fix:
        // record a sig-to-implementation typedef link in both sig checks (and the type
        // refs of a script sig's vals), accept either declaration site here as
        // Target::Type, and list both in references, as sig_partner does for binds.
        // probe: design/review-2026-11-16/repro/x-lsp-probe-interface-type-unlinked.py
        // (x-lsp-probe-02)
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
                markdown(&typedef_decl(&written, td), td.doc.as_ref())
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

    fn bind_location(&self, id: BindId) -> Option<Location> {
        let b = self.bind(id)?;
        self.location(&b.ori, zero_based(b.pos), b.name.chars().count())
    }

    fn type_location(&self, scope: &ModPath, name: &str) -> Option<Location> {
        let td = self.typedef(scope, name)?;
        self.location(td.ori(), zero_based(td.pos()), name.chars().count())
    }

    /// A reference goes to its declaration; an interface `val` goes to
    /// its implementation.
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
            Target::Type(scope, name) => self.type_location(&scope, &name),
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
            let item = Target::Type(t.canonical_scope.clone(), basename(&t.name).into());
            path(&t.ori, t.pos, &t.name, &t.scope, item, &t.canonical_scope);
        }
        for m in ide.module_references.iter() {
            if m.segments.is_none() {
                if targets.contains(&Target::Module(m.canonical.clone())) {
                    let len = basename(&m.name).chars().count();
                    out.extend(self.location(&m.ori, zero_based(m.pos), len));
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
                out.extend(match t {
                    Target::Bind(id) => self.bind_location(*id),
                    Target::Type(scope, name) => self.type_location(scope, name),
                    Target::Module(m) => {
                        self.trait_at(m).and_then(|d| self.trait_location(d))
                    }
                });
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
        let file = uri_to_path(uri)?;
        Query::new(self, uri, &file, position)?.hover()
    }

    pub fn definition(&self, uri: &Uri, position: Position) -> Option<Location> {
        let file = uri_to_path(uri)?;
        Query::new(self, uri, &file, position)?.definition()
    }

    pub fn references(
        &self,
        uri: &Uri,
        position: Position,
        include_declaration: bool,
    ) -> Vec<Location> {
        let Some(file) = uri_to_path(uri) else { return vec![] };
        match Query::new(self, uri, &file, position) {
            Some(q) => q.references(include_declaration),
            None => vec![],
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use graphix_types::{
        env::Env,
        expr::{TypeDefBody, parser},
        typ::Type,
    };
    use triomphe::Arc;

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
}
