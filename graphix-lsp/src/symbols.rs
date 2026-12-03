//! Document and workspace symbols, read off a parse of each file so
//! they survive a failed check; the check adds the types.

use crate::{
    position::LineIndex,
    query::{display_type, in_file},
    state::ServerState,
    text::zero_based,
    uri::{canonical_uri_path, path_to_uri},
};
use ahash::AHashMap;
use arcstr::ArcStr;
use graphix_types::{
    SourcePosition,
    expr::{ExprKind, Name, SigKind, StructurePattern},
    typ::Type,
};
use lsp_types::{
    DocumentSymbol, Location, Position, Range, SymbolInformation, SymbolKind, Uri,
};
use std::path::PathBuf;

#[derive(Debug)]
pub(crate) struct Symbol {
    name: ArcStr,
    kind: SymbolKind,
    /// Where the declaration starts, where its name stands, and where it
    /// ends when that was written down (a .gxi item's is not).
    pos: SourcePosition,
    at: SourcePosition,
    end: Option<SourcePosition>,
}

fn sym(
    name: &Name,
    kind: SymbolKind,
    pos: SourcePosition,
    end: Option<SourcePosition>,
) -> Symbol {
    Symbol { name: name.name.clone(), kind, pos, at: name.pos_or(pos), end }
}

/// The top-level declarations of a parsed `.gxi`.
pub(crate) fn of_sig(sig: &graphix_types::expr::Sig) -> Vec<Symbol> {
    let item = |si: &graphix_types::expr::SigItem| match &si.kind {
        SigKind::Bind(b) if matches!(b.typ, Type::Fn(_)) => {
            Some(sym(&b.name, SymbolKind::FUNCTION, si.pos, None))
        }
        SigKind::Bind(b) => Some(sym(&b.name, SymbolKind::VARIABLE, si.pos, None)),
        SigKind::TypeDef(t) => {
            Some(sym(&t.name, SymbolKind::TYPE_PARAMETER, si.pos, None))
        }
        SigKind::Module(name) => Some(sym(name, SymbolKind::MODULE, si.pos, None)),
        SigKind::Trait(t) => Some(sym(&t.name, SymbolKind::INTERFACE, si.pos, None)),
        SigKind::Use { .. } | SigKind::Impl(_) => None,
    };
    sig.items.iter().filter_map(item).collect()
}

/// The top-level declarations of a parsed `.gx`.
pub(crate) fn of_exprs(exprs: &[graphix_types::expr::Expr]) -> Vec<Symbol> {
    let mut out = Vec::new();
    for e in exprs {
        let end = e.end.get();
        match &e.kind {
            ExprKind::Bind(b) => match (&b.pattern, &b.value.kind) {
                (StructurePattern::Bind(name), ExprKind::Lambda(_)) => {
                    out.push(sym(name, SymbolKind::FUNCTION, e.pos, end))
                }
                (StructurePattern::Bind(name), _) => {
                    out.push(sym(name, SymbolKind::VARIABLE, e.pos, end))
                }
                (pat, _) => pat.with_bound_names(&mut |name| {
                    out.push(sym(name, SymbolKind::VARIABLE, e.pos, end))
                }),
            },
            ExprKind::TypeDef(td) => {
                out.push(sym(&td.name, SymbolKind::TYPE_PARAMETER, e.pos, end))
            }
            ExprKind::Module { name, .. } => {
                out.push(sym(name, SymbolKind::MODULE, e.pos, end))
            }
            ExprKind::Trait(t) => {
                out.push(sym(&t.name, SymbolKind::INTERFACE, e.pos, end))
            }
            _ => (),
        }
    }
    out
}

impl ServerState {
    /// The range of a symbol's name, LSP-encoded.
    fn name_range(&self, lines: &LineIndex, s: &Symbol) -> Range {
        let start = zero_based(s.at);
        let len = s.name.chars().count() as u32;
        let end = Position { line: start.line, character: start.character + len };
        Range { start: self.encode(lines, start), end: self.encode(lines, end) }
    }

    pub fn document_symbols(&self, uri: &Uri) -> Vec<DocumentSymbol> {
        let (Some(doc), Some(file)) = (self.document(uri), canonical_uri_path(uri))
        else {
            return vec![];
        };
        let lines = LineIndex::new(&doc.text);
        let mut binds: AHashMap<(SourcePosition, &str), &Type> = AHashMap::default();
        let checked = self.checked_for(&file).into_iter();
        for b in
            checked.flat_map(|c| c.ide.binds.iter()).filter(|b| in_file(&b.ori, &file))
        {
            binds.entry((b.pos, b.name.as_str())).or_insert(&b.typ);
        }
        let typ = |s: &Symbol| {
            binds.get(&(s.at, s.name.as_str())).map(|t| display_type(t).to_string())
        };
        doc.symbols
            .iter()
            .map(|s| {
                let selection_range = self.name_range(&lines, s);
                let start =
                    self.encode(&lines, zero_based(s.pos)).min(selection_range.start);
                #[allow(deprecated)]
                DocumentSymbol {
                    name: s.name.to_string(),
                    detail: typ(s),
                    kind: s.kind,
                    tags: None,
                    deprecated: None,
                    // the whole declaration, where its end was written down
                    range: Range {
                        start,
                        end: s
                            .end
                            .map(|e| self.encode(&lines, zero_based(e)))
                            .unwrap_or(selection_range.end)
                            .max(selection_range.end),
                    },
                    selection_range,
                    children: None,
                }
            })
            .collect()
    }

    /// Symbols whose name contains `query`, case-insensitively, in the
    /// active document's project, else in every file.
    pub fn workspace_symbols(&self, query: &str) -> Vec<SymbolInformation> {
        let needle = query.to_ascii_lowercase();
        let project =
            self.last_active.as_ref().and_then(canonical_uri_path).and_then(|p| {
                let idx = self.workspace.file_to_projects.get(&p)?.first()?;
                Some(&self.workspace.projects[*idx])
            });
        let mut files: Vec<&PathBuf> = match project {
            Some(p) => p.files.iter().collect(),
            None => self.workspace.files.keys().collect(),
        };
        files.sort();
        let mut out = vec![];
        for path in files {
            // an open buffer is parsed; every other file's symbols are the
            // scan's
            let (uri, text, symbols) = match self.documents.get(path) {
                Some(doc) => (doc.uri.clone(), doc.text.clone(), doc.symbols.clone()),
                None => {
                    let Some(wf) = self.workspace.files.get(path) else { continue };
                    let Some(uri) = path_to_uri(path) else { continue };
                    (uri, wf.text.clone(), wf.symbols.clone())
                }
            };
            let mut lines = None;
            for s in symbols.iter() {
                if !s.name.to_ascii_lowercase().contains(&needle) {
                    continue;
                }
                let lines = lines.get_or_insert_with(|| LineIndex::new(&text));
                let range = self.name_range(lines, &s);
                #[allow(deprecated)]
                out.push(SymbolInformation {
                    name: s.name.to_string(),
                    kind: s.kind,
                    tags: None,
                    deprecated: None,
                    location: Location { uri: uri.clone(), range },
                    container_name: None,
                });
            }
        }
        out.sort_by(|a, b| a.name.cmp(&b.name));
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use graphix_types::expr::{Origin, Source, parser};

    #[test]
    fn destructured_top_level_lets_yield_variable_symbols_at_each_name() {
        let src = "\
let (lo, hi) = (1, 2);
let { x, y } = { x: 3, y: 4 };
let [head, tail..] = [1, 2, 3];
let all@ (a, b) = (5, 6);
let f = |n| n + 1;
";
        let ori = Origin::new(None, Source::File(PathBuf::from("test.gx")), src.into());
        let exprs = parser::parse(ori).unwrap();
        let syms = of_exprs(&exprs);
        let got: Vec<(&str, SymbolKind, i32, i32)> = syms
            .iter()
            .map(|s| (s.name.as_str(), s.kind, s.at.line, s.at.column))
            .collect();
        assert_eq!(
            got,
            vec![
                ("lo", SymbolKind::VARIABLE, 1, 6),
                ("hi", SymbolKind::VARIABLE, 1, 10),
                ("x", SymbolKind::VARIABLE, 2, 7),
                ("y", SymbolKind::VARIABLE, 2, 10),
                ("tail", SymbolKind::VARIABLE, 3, 12),
                ("head", SymbolKind::VARIABLE, 3, 6),
                ("all", SymbolKind::VARIABLE, 4, 5),
                ("a", SymbolKind::VARIABLE, 4, 11),
                ("b", SymbolKind::VARIABLE, 4, 14),
                ("f", SymbolKind::FUNCTION, 5, 5),
            ]
        );
    }
}
