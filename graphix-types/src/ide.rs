//! IDE/LSP side-channels and compile-task warning buffers.
//!
//! [`IdeMode::Lsp`] carries the editor's write-only sinks (drained at the
//! compile boundary into the check result) and also steers editor-only
//! compile behavior (treating unknown builtins as warnings instead of
//! errors, and redirecting lowered seq cells through [`Ide::lowered`]).
//! [`IdeMode::Warnings`] buffers warnings for any parallel compile task,
//! editor or not, so they emit in program order on join. [`Ide`] owns the
//! sinks, shared via `Env.ide`.

use crate::{
    BindId, SourcePosition,
    env::{Bind, TypeDef},
    expr::{ModPath, Origin, WrittenPath},
    typ::{TVar, Type},
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::CompactString;
use parking_lot::Mutex;
use poolshark::global::{GPooled, Pool};
use smallvec::SmallVec;
use std::{collections::hash_map::Entry, sync::LazyLock};
use triomphe::Arc;

/// A name occurrence the compiler resolved to a `BindId`.
#[derive(Debug, Clone)]
pub struct ReferenceSite {
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
    /// The lexical scope it was written in.
    pub scope: ModPath,
    pub name: ModPath,
    pub bind_id: BindId,
}

/// What a cell a seq's lowering made stands for in the source: the name
/// written there, and, for a name the seq itself declares (`seq let t`,
/// `with(err)`), where it was declared. A cell with no declaration
/// stands for the binding its written name resolves to.
#[derive(Debug, Clone)]
pub struct Lowered {
    pub written: ArcStr,
    pub decl: Option<(SourcePosition, Arc<Origin>)>,
    /// Where the source reads or writes it; the lowering's own uses of
    /// the cell stand anywhere else and are no sites.
    pub sites: SmallVec<[SourcePosition; 2]>,
}

/// Fold `l` into what `lowered` knows of `cell`.
pub(crate) fn merge_lowered(
    lowered: &mut AHashMap<ArcStr, Lowered>,
    cell: ArcStr,
    l: Lowered,
) {
    match lowered.entry(cell) {
        Entry::Vacant(e) => {
            e.insert(l);
        }
        Entry::Occupied(mut e) => {
            let e = e.get_mut();
            if l.decl.is_some() {
                e.decl = l.decl
            }
            e.sites.extend(l.sites)
        }
    }
}

/// A `mod foo;` declaration, at the name, or one item of a `use`, at
/// the statement. For `mod foo;`, `def_ori` is the file the body was
/// loaded from.
#[derive(Debug, Clone)]
pub struct ModuleRefSite {
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
    /// Module name as the user wrote it (might be relative).
    pub name: ModPath,
    /// Absolute module path the compiler resolved this reference to.
    pub canonical: ModPath,
    /// Origin of the module's body; `None` for `use` sites.
    pub def_ori: Option<Arc<Origin>>,
    /// A `use` item: where each segment of `name` stands (a group
    /// shares its prefix's). `None` for `mod`.
    pub segments: Option<WrittenPath>,
}

impl ModuleRefSite {
    /// The written source position of this reference, or `None` for a
    /// synthetic wrapper module with no written name ([`SourcePosition::NOWHERE`]).
    pub fn written_pos(&self) -> Option<SourcePosition> {
        (self.pos != SourcePosition::NOWHERE).then_some(self.pos)
    }
}

/// The compiler compiled the `Expr` spanning `[pos, end)` in `scope`:
/// the module the expression stands in, not one it opens.
#[derive(Debug, Clone)]
pub struct ScopeMapEntry {
    pub pos: SourcePosition,
    /// Where the expression ends; `None` for one the parser did not write
    /// (a lowering's).
    pub end: Option<SourcePosition>,
    pub ori: Arc<Origin>,
    pub scope: ModPath,
}

/// A type-name occurrence (`Foo` in `let x: Foo`).
#[derive(Debug, Clone)]
pub struct TypeRefSite {
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
    /// The lexical scope it was written in.
    pub scope: ModPath,
    /// The name as written in source (e.g. `Result`, `array::Foo`).
    pub name: ModPath,
    /// Canonical scope of the typedef the reference resolved to.
    pub canonical_scope: ModPath,
    /// Canonical name of the typedef the reference resolved to (differs from
    /// `name`'s basename when reached through a `use ... as ...` rename).
    pub canonical_name: CompactString,
}

/// A field selected from a struct (`s.f`): where the field's name
/// stands and what the field is.
#[derive(Debug, Clone)]
pub struct FieldRefSite {
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
    pub name: ArcStr,
    pub typ: Type,
}

/// Something the check accepted and the author should still hear
/// about, over the text `[pos, end)`.
#[derive(Debug, Clone)]
pub struct Warning {
    pub pos: SourcePosition,
    pub end: SourcePosition,
    pub ori: Arc<Origin>,
    pub message: ArcStr,
}

/// Links a `.gxi` `val foo: T` declaration to its `let foo = …`
/// implementation in the paired `.gx`.
#[derive(Debug, Clone)]
pub struct SigImplLink {
    pub scope: ModPath,
    pub name: CompactString,
    pub sig_id: BindId,
    pub impl_id: BindId,
}

/// Links a `.gxi` `type T` declaration to its `type T = …`
/// implementation in the paired `.gx`.
#[derive(Debug, Clone)]
pub struct TypeSigImplLink {
    pub scope: ModPath,
    pub name: CompactString,
    pub sig_pos: SourcePosition,
    pub sig_ori: Arc<Origin>,
    pub impl_pos: SourcePosition,
    pub impl_ori: Arc<Origin>,
}

/// One checked expression's type: the node's written span and its type
/// snapshot (`Type::resolve_tvars`), so nothing unified after the check
/// moves it. Recorded only when a check asks for types.
#[derive(Debug, Clone)]
pub struct ExprTypeSite {
    pub ori: Arc<Origin>,
    pub pos: SourcePosition,
    /// `None` for an expression the parser did not write.
    pub end: Option<SourcePosition>,
    pub typ: Type,
    /// The node's own type is an inference cell (a `let` over ⊥, a
    /// call's result, ...), `typ` what it resolved to.
    pub cell: bool,
    /// The binding a reference names; `None` for any other node.
    pub bind: Option<BindId>,
}

/// The quantifiers a named definition's close generalized, over its text
/// `[pos, end)`: a type shown there holds them as the definition's own,
/// which no call picks, as a message made in the body prints them
/// ([`crate::typ::tvar::HeldQuantifiers`]). Each handle in `cells` carries
/// the name the definition declares its cell by.
#[derive(Debug, Clone)]
pub struct HeldSpan {
    pub ori: Arc<Origin>,
    pub pos: SourcePosition,
    pub end: SourcePosition,
    pub cells: SmallVec<[TVar; 2]>,
}

/// The warnings printed while a record is open (`Some`), in the order
/// they reached stderr.
pub type WarningRecord = Mutex<Option<Vec<ArcStr>>>;

fn print(record: &WarningRecord, warning: CompactString) {
    if let Some(r) = &mut *record.lock() {
        r.push(warning.as_str().into())
    }
    eprintln!("{warning}")
}

/// Whether a compile serves an editor, and the sink it records into.
#[derive(Debug, Clone, Default)]
pub enum IdeMode {
    #[default]
    Off,
    /// An editor's runtime: fusion off, unknown builtins warn. The sink
    /// is `Some` during a check, and every compile within it drains into
    /// the one buffer the clones share.
    Lsp(Option<Arc<Mutex<Ide>>>),
    /// A compile task with no sink: its warnings wait here and print when
    /// it joins, so they come out in program order.
    Warnings(Arc<Mutex<Vec<CompactString>>>),
}

impl IdeMode {
    pub fn is_lsp(&self) -> bool {
        matches!(self, Self::Lsp(_))
    }

    /// A compile task's mode: a sink of its own, which [`Self::join`]
    /// appends to this one's in order, whatever order the tasks ran in.
    pub(crate) fn fork(&self) -> Self {
        match self {
            // XCR gemini for gemini: [bug/high] `IdeMode::fork` allocates a fresh
            // `Ide::new()` with an empty `lowered` map, hiding `Ide::lowered` entries
            // recorded serially during `Node::compile` via `Env::note_lowered` before
            // `typecheck0_modules` forks sibling static modules. Inside each forked
            // module's `typecheck0`, `Env::push_reference` (for lambda bodies inside a
            // `seq`) and `Env::mirror_bind` (for retyped lowered bindings) miss
            // `lowered` and silently drop LSP reference and binding records, breaking
            // go-to-definition, hover, and find-references in any multi-module project
            // with two or more sibling `.gxi` modules. Give forked `Ide` sinks
            // read-only visibility into the parent's `lowered` map (e.g. an `Arc`
            // snapshot consulted on lookup without re-merging it in `Ide::append` so
            // `sites` are not duplicated). probe:
            // design/review-2026-12-12/repro/t-misc-ide-fork-lowered.py (t-misc-01)
            // 2026-12-13 gemini: Added parent_lowered snapshot chain, lowered_entry,
            // and note_lowered to Ide and updated IdeMode::fork/Ide::append and env.rs
            // call sites so parallel module checks read ancestor lowered entries
            // without duplicating on join; pinned by
            // ide::tests::forked_ide_sees_parent_lowered_without_duplicating_on_join
            // and lsp::parallel_static_modules_keep_lowered_seq_queries.
            Self::Lsp(Some(parent)) => {
                let mut child = Ide::new();
                {
                    let p = &mut *parent.lock();
                    child.parent_lowered = p.parent_lowered.clone();
                    if !p.lowered.is_empty() {
                        let snap = p
                            .lowered_snap
                            .get_or_insert_with(|| Arc::new(p.lowered.clone()))
                            .clone();
                        child.parent_lowered.push(snap);
                    }
                }
                Self::Lsp(Some(Arc::new(Mutex::new(child))))
            }
            Self::Off | Self::Warnings(_) => {
                Self::Warnings(Arc::new(Mutex::new(Vec::new())))
            }
            mode => mode.clone(),
        }
    }

    pub(crate) fn join(&self, fork: Self, record: &WarningRecord) {
        match (self, fork) {
            (Self::Lsp(Some(sink)), Self::Lsp(Some(task))) => {
                sink.lock().append(&mut task.lock())
            }
            (Self::Warnings(parent), Self::Warnings(task)) => {
                parent.lock().extend(task.lock().drain(..))
            }
            (Self::Off, Self::Warnings(task)) => {
                task.lock().drain(..).for_each(|w| print(record, w))
            }
            _ => (),
        }
    }

    /// Print a warning now, or hold it for the task's join.
    pub(crate) fn print_warning(&self, warning: CompactString, record: &WarningRecord) {
        match self {
            Self::Warnings(buf) => buf.lock().push(warning),
            _ => print(record, warning),
        }
    }

    pub fn sink(&self) -> Option<&Arc<Mutex<Ide>>> {
        match self {
            Self::Lsp(sink) => sink.as_ref(),
            Self::Off | Self::Warnings(_) => None,
        }
    }
}

/// Every IDE/LSP side-channel accumulated during a compile. Installed
/// into `Env.ide` only under an LSP-style check.
#[derive(Debug)]
pub struct Ide {
    /// Every binding the check created, in order, including the
    /// short-lived ones (lambda parameters, block lets, pattern binds)
    /// the env has dropped by the time tooling asks.
    pub binds: GPooled<Vec<Bind>>,
    /// Every typedef the check declared, in order, including block- and
    /// function-local ones the env has dropped by the time tooling asks.
    pub typedefs: GPooled<Vec<(ModPath, CompactString, TypeDef)>>,
    /// Resolved name references (`textDocument/references`,
    /// `textDocument/definition`).
    pub references: GPooled<Vec<ReferenceSite>>,
    /// Module references — `use foo;` and `mod foo;` mentions.
    pub module_references: GPooled<Vec<ModuleRefSite>>,
    /// Per-compile scope map answering `cursor → scope` queries.
    pub scope_map: GPooled<Vec<ScopeMapEntry>>,
    /// Type-name references in type positions, one per site.
    pub type_refs: GPooled<Vec<TypeRefSite>>,
    /// The sites in `type_refs`, by origin identity and position: a
    /// site is expanded at every check of its type.
    type_ref_sites: GPooled<AHashSet<(usize, i32, i32)>>,
    /// Struct field selections.
    pub field_refs: GPooled<Vec<FieldRefSite>>,
    /// Warnings, in place of the stderr lines a run prints.
    pub warnings: GPooled<Vec<Warning>>,
    /// `val`-sig ↔ `let`-impl bind links.
    pub sig_links: GPooled<Vec<SigImplLink>>,
    /// `type`-sig ↔ `type`-impl links.
    pub type_sig_links: GPooled<Vec<TypeSigImplLink>>,
    /// Every checked node's type outside lambda bodies, when the check
    /// asked for them (`record_expr_types`).
    pub expr_types: GPooled<Vec<ExprTypeSite>>,
    /// Per cell a seq's lowering made, what it stands for.
    pub lowered: AHashMap<ArcStr, Lowered>,
    /// Read-only snapshots of ancestor tasks' `lowered` maps (oldest to newest),
    /// consulted on lookup without being re-merged on join.
    parent_lowered: SmallVec<[Arc<AHashMap<ArcStr, Lowered>>; 1]>,
    /// Cached snapshot of `lowered` shared across sibling forks.
    lowered_snap: Option<Arc<AHashMap<ArcStr, Lowered>>>,
    /// The quantifiers each named definition's text holds.
    pub held: GPooled<Vec<HeldSpan>>,
}

impl Ide {
    /// Fresh, empty sinks from the pools.
    pub fn new() -> Self {
        static BIND_POOL: LazyLock<Pool<Vec<Bind>>> =
            LazyLock::new(|| Pool::new(64, 65536));
        static TYPEDEF_POOL: LazyLock<Pool<Vec<(ModPath, CompactString, TypeDef)>>> =
            LazyLock::new(|| Pool::new(64, 4096));
        static REFERENCE_SITE_POOL: LazyLock<Pool<Vec<ReferenceSite>>> =
            LazyLock::new(|| Pool::new(64, 65536));
        static MODULE_REF_SITE_POOL: LazyLock<Pool<Vec<ModuleRefSite>>> =
            LazyLock::new(|| Pool::new(64, 65536));
        static SCOPE_MAP_ENTRY_POOL: LazyLock<Pool<Vec<ScopeMapEntry>>> =
            LazyLock::new(|| Pool::new(64, 65536));
        static TYPE_REF_SITE_POOL: LazyLock<Pool<Vec<TypeRefSite>>> =
            LazyLock::new(|| Pool::new(64, 65536));
        static TYPE_REF_SEEN_POOL: LazyLock<Pool<AHashSet<(usize, i32, i32)>>> =
            LazyLock::new(|| Pool::new(64, 65536));
        static FIELD_REF_SITE_POOL: LazyLock<Pool<Vec<FieldRefSite>>> =
            LazyLock::new(|| Pool::new(64, 65536));
        static WARNING_POOL: LazyLock<Pool<Vec<Warning>>> =
            LazyLock::new(|| Pool::new(64, 4096));
        static SIG_LINK_POOL: LazyLock<Pool<Vec<SigImplLink>>> =
            LazyLock::new(|| Pool::new(32, 4096));
        static TYPE_SIG_LINK_POOL: LazyLock<Pool<Vec<TypeSigImplLink>>> =
            LazyLock::new(|| Pool::new(32, 4096));
        static EXPR_TYPE_SITE_POOL: LazyLock<Pool<Vec<ExprTypeSite>>> =
            LazyLock::new(|| Pool::new(32, 65536));
        static HELD_SPAN_POOL: LazyLock<Pool<Vec<HeldSpan>>> =
            LazyLock::new(|| Pool::new(32, 4096));
        Self {
            binds: BIND_POOL.take(),
            typedefs: TYPEDEF_POOL.take(),
            references: REFERENCE_SITE_POOL.take(),
            module_references: MODULE_REF_SITE_POOL.take(),
            scope_map: SCOPE_MAP_ENTRY_POOL.take(),
            type_refs: TYPE_REF_SITE_POOL.take(),
            type_ref_sites: TYPE_REF_SEEN_POOL.take(),
            field_refs: FIELD_REF_SITE_POOL.take(),
            warnings: WARNING_POOL.take(),
            sig_links: SIG_LINK_POOL.take(),
            type_sig_links: TYPE_SIG_LINK_POOL.take(),
            expr_types: EXPR_TYPE_SITE_POOL.take(),
            lowered: AHashMap::default(),
            parent_lowered: SmallVec::new(),
            lowered_snap: None,
            held: HELD_SPAN_POOL.take(),
        }
    }

    pub(crate) fn lowered_entry(&self, cell: &str) -> Option<&Lowered> {
        self.lowered
            .get(cell)
            .or_else(|| self.parent_lowered.iter().rev().find_map(|m| m.get(cell)))
    }

    pub(crate) fn note_lowered(&mut self, cell: ArcStr, l: Lowered) {
        self.lowered_snap = None;
        merge_lowered(&mut self.lowered, cell, l);
    }

    /// Move every record of `other` after this one's.
    fn append(&mut self, other: &mut Ide) {
        let Self {
            binds,
            typedefs,
            references,
            module_references,
            scope_map,
            type_refs,
            type_ref_sites: _,
            field_refs,
            warnings,
            sig_links,
            type_sig_links,
            expr_types,
            lowered,
            parent_lowered: _,
            lowered_snap: _,
            held,
        } = other;
        self.binds.append(binds);
        self.typedefs.append(typedefs);
        self.references.append(references);
        self.module_references.append(module_references);
        self.scope_map.append(scope_map);
        for site in type_refs.drain(..) {
            self.push_type_ref(site)
        }
        self.field_refs.append(field_refs);
        self.warnings.append(warnings);
        self.sig_links.append(sig_links);
        self.type_sig_links.append(type_sig_links);
        self.expr_types.append(expr_types);
        if !lowered.is_empty() {
            self.lowered_snap = None;
            for (cell, l) in lowered.drain() {
                merge_lowered(&mut self.lowered, cell, l)
            }
        }
        self.held.append(held);
    }

    /// Whether any IDE record was accumulated (excluding warnings and expr_types).
    pub fn has_records(&self) -> bool {
        !self.binds.is_empty()
            || !self.typedefs.is_empty()
            || !self.references.is_empty()
            || !self.module_references.is_empty()
            || !self.scope_map.is_empty()
            || !self.type_refs.is_empty()
            || !self.field_refs.is_empty()
            || !self.sig_links.is_empty()
            || !self.type_sig_links.is_empty()
    }

    pub(crate) fn push_type_ref(&mut self, site: TypeRefSite) {
        let key = (Arc::as_ptr(&site.ori) as usize, site.pos.line, site.pos.column);
        if self.type_ref_sites.insert(key) {
            self.type_refs.push(site)
        }
    }
}

impl Default for Ide {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::expr::Source;
    use arcstr::literal;
    use smallvec::smallvec;

    #[test]
    fn forked_ide_sees_parent_lowered_without_duplicating_on_join() {
        // t-misc-01
        let parent_ide = Arc::new(Mutex::new(Ide::new()));
        let ori = Arc::new(Origin::new(None, Source::Unspecified, literal!("")));
        let decl_pos = SourcePosition { line: 2, column: 17 };
        let use_pos = SourcePosition { line: 3, column: 22 };
        parent_ide.lock().note_lowered(
            literal!("#seqt1_t"),
            Lowered {
                written: literal!("t"),
                decl: Some((decl_pos, ori.clone())),
                sites: smallvec![use_pos],
            },
        );
        let mode = IdeMode::Lsp(Some(parent_ide.clone()));
        let f1 = mode.fork();
        let f2 = mode.fork();
        let nested = f1.fork();
        for m in [&f1, &f2, &nested] {
            let guard = m.sink().unwrap().lock();
            let entry = guard.lowered_entry("#seqt1_t").expect("must see parent lowered");
            assert_eq!(entry.written.as_str(), "t");
            assert_eq!(entry.sites.as_slice(), &[use_pos]);
        }
        // Child records a new lowered cell; joining back merges only child's own entries.
        let child_pos = SourcePosition { line: 9, column: 5 };
        f1.sink().unwrap().lock().note_lowered(
            literal!("#seqt2_u"),
            Lowered { written: literal!("u"), decl: None, sites: smallvec![child_pos] },
        );
        let record = WarningRecord::default();
        f1.join(nested, &record);
        mode.join(f1, &record);
        mode.join(f2, &record);
        let guard = parent_ide.lock();
        assert_eq!(guard.lowered["#seqt1_t"].sites.as_slice(), &[use_pos]);
        assert_eq!(guard.lowered["#seqt2_u"].sites.as_slice(), &[child_pos]);
    }
}
