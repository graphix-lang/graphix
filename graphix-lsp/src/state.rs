//! What the server knows: open documents, the workspace's project
//! graph, and the last successful check of every root being edited.
//!
//! A root is a project's root file, or an open file no project
//! contains. Checks are lazy: a change marks its roots dirty and
//! [`ServerState::flush`] checks them when the server is next idle, so
//! a burst of edits costs one check.

use crate::{
    diagnostics::{error_leaf_message, error_location},
    position::{LineIndex, LineIndexes, PositionEncoding},
    symbols::Symbol,
    text::{extent, zero_based},
    uri::{canonical_path, canonical_uri_path, path_to_uri, uri_to_path},
    workspace::{
        FileKind, WorkspaceFile, WorkspaceModel, build_projects, detect_package_scope,
        load_file_fresh, scan_files, summarize,
    },
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_types::{
    env::Env,
    expr::{
        BufferOverrides, MODULE_LAYOUTS, Origin, Source, file_submodule_base, parser,
    },
    ide::Ide,
};
use lsp_types::{
    Diagnostic, DiagnosticSeverity, FileChangeType, FileEvent, Position, Range, Uri,
};
use std::{
    path::{Path, PathBuf},
    sync::Arc,
};

pub struct Document {
    /// The URI the client names the document by: its diagnostics publish
    /// under it.
    pub uri: Uri,
    pub version: i32,
    pub text: ArcStr,
    pub(crate) mod_decls: Vec<ArcStr>,
    pub(crate) symbols: Arc<[Symbol]>,
}

/// A successful check of one root: the environment it left and every
/// IDE side-channel it filled. Bind ids are minted per check, so they
/// mean something only within one `Checked`.
pub struct Checked {
    pub env: Env,
    pub ide: Ide,
}

/// A failed project check: the error plus any partial check accumulated
/// up to the first error.
pub struct CheckError {
    pub error: anyhow::Error,
    pub partial: Option<Checked>,
}

impl From<anyhow::Error> for CheckError {
    fn from(error: anyhow::Error) -> Self {
        Self { error, partial: None }
    }
}

/// Owns the graphix runtime and type-checks for the server. The server
/// loop is synchronous; the backend drives any async runtime it needs.
pub trait LspBackend: Send + Sync + 'static {
    /// The environment with the stdlib loaded and nothing else.
    fn env(&self) -> Env;
    /// Type-check the project rooted at `root`, every file reachable via
    /// `mod foo;` included, open buffers first. `package` compiles the
    /// root as the body of `mod <package>`.
    fn typecheck_project(
        &self,
        root: &Path,
        package: Option<ArcStr>,
    ) -> Result<Checked, CheckError>;
    /// The open-buffer map the backend's resolvers read, which the
    /// server keeps equal to its open documents.
    fn buffer_overrides(&self) -> BufferOverrides;
}

/// One file's diagnostics to publish; an empty list clears the file.
pub struct Publish {
    pub uri: Uri,
    pub version: Option<i32>,
    pub diagnostics: Vec<Diagnostic>,
}

pub type Diagnostics = Vec<Publish>;

/// What one root's checks left.
#[derive(Default)]
struct Root {
    /// The last successful check, or the partial check up to the first
    /// error while this root has never checked clean.
    checked: Option<Checked>,
    /// Whether this root has ever checked clean.
    ever_succeeded: bool,
    /// The warnings of the last successful check, by file, each paired
    /// with the file's text when the warnings were produced.
    warnings: AHashMap<PathBuf, (ArcStr, Vec<Diagnostic>)>,
    /// The last check's error, when it failed.
    error: Option<(PathBuf, Diagnostic)>,
}

impl Root {
    fn files(&self) -> impl Iterator<Item = &PathBuf> {
        self.warnings.keys().chain(self.error.iter().map(|(f, _)| f))
    }
}

pub struct ServerState {
    pub(crate) base_env: Env,
    /// The open documents, by path.
    pub(crate) documents: AHashMap<PathBuf, Document>,
    backend: Arc<dyn LspBackend>,
    workspace_roots: Vec<PathBuf>,
    /// Parent directories scanned on demand when `workspace_roots` is empty.
    ad_hoc_roots: AHashSet<PathBuf>,
    /// Files known from disk scans and incremental file notifications.
    disk_files: AHashMap<PathBuf, WorkspaceFile>,
    pub(crate) workspace: WorkspaceModel,
    /// Every root an open document is checked under.
    roots: AHashMap<PathBuf, Root>,
    /// The files whose published list is not empty, and the URI it went
    /// out under, which its clear must use.
    published: AHashMap<PathBuf, Uri>,
    dirty: AHashSet<PathBuf>,
    /// `workspace/symbol` searches this document's project.
    pub(crate) last_active: Option<Uri>,
    pub(crate) snippet_support: bool,
    pub(crate) position_encoding: PositionEncoding,
}

impl ServerState {
    pub fn new(
        backend: Arc<dyn LspBackend>,
        workspace_roots: Vec<PathBuf>,
        snippet_support: bool,
        position_encoding: PositionEncoding,
    ) -> Self {
        let workspace_roots: Vec<PathBuf> =
            workspace_roots.into_iter().map(|p| canonical_path(&p)).collect();
        let disk_files =
            scan_files(&workspace_roots, &AHashMap::default(), &AHashSet::default());
        let workspace = build_projects(disk_files.clone(), &disk_files);
        Self {
            base_env: backend.env(),
            documents: AHashMap::default(),
            backend,
            workspace_roots,
            ad_hoc_roots: AHashSet::default(),
            disk_files,
            workspace,
            roots: AHashMap::default(),
            published: AHashMap::default(),
            dirty: AHashSet::default(),
            last_active: None,
            snippet_support,
            position_encoding,
        }
    }

    /// The URI the client knows `path` by: its document's, else the one
    /// its diagnostics went out under, else its own spelling.
    pub(crate) fn uri_of(&self, path: &Path) -> Option<Uri> {
        match self.documents.get(path) {
            Some(doc) => Some(doc.uri.clone()),
            None => self.published.get(path).cloned().or_else(|| path_to_uri(path)),
        }
    }

    /// The open document `uri` names.
    pub(crate) fn document(&self, uri: &Uri) -> Option<&Document> {
        canonical_uri_path(uri)
            .and_then(|p| self.documents.get(&p))
            .or_else(|| self.documents.values().find(|d| &d.uri == uri))
    }

    /// The roots a file is checked under: every project containing it,
    /// else the file itself. An interface is checked with its
    /// implementation, and is a root of its own only before it has one.
    fn roots_of(&self, path: &Path) -> Vec<PathBuf> {
        if path.extension().is_some_and(|e| e == "gxi") {
            let gx = canonical_path(&path.with_extension("gx"));
            let known = self.documents.contains_key(&gx)
                || self.workspace.file_to_projects.contains_key(&gx)
                || gx.exists();
            return if known { self.roots_of(&gx) } else { vec![path.to_path_buf()] };
        }
        match self.workspace.file_to_projects.get(path) {
            Some(idxs) if !idxs.is_empty() => {
                idxs.iter().map(|i| self.workspace.projects[*i].root.clone()).collect()
            }
            Some(_) | None => vec![path.to_path_buf()],
        }
    }

    /// Rebuild `self.workspace` by overlaying open document buffers on top of
    /// `self.disk_files`, returning the previous model.
    fn rebuild_workspace(&mut self) -> WorkspaceModel {
        let mut files = self.disk_files.clone();
        for (path, doc) in &self.documents {
            if let Some(kind) = FileKind::of(path) {
                files.insert(
                    path.clone(),
                    WorkspaceFile {
                        path: path.clone(),
                        kind,
                        mod_decls: doc.mod_decls.clone(),
                        text: doc.text.clone(),
                        symbols: doc.symbols.clone(),
                        modified: None,
                    },
                );
            }
        }
        let workspace = build_projects(files, &self.disk_files);
        std::mem::replace(&mut self.workspace, workspace)
    }

    fn scan_roots(&self) -> Vec<PathBuf> {
        if !self.workspace_roots.is_empty() {
            self.workspace_roots.clone()
        } else {
            self.ad_hoc_roots.iter().cloned().collect()
        }
    }

    fn project_files<'w>(
        w: &'w WorkspaceModel,
        root: &Path,
    ) -> Option<&'w AHashSet<PathBuf>> {
        w.projects.iter().find(|p| p.root == root).map(|p| &p.files)
    }

    /// Dirty every live root that has never been checked, is not in any
    /// project, or whose project file set changed relative to `old`.
    fn dirty_changed_projects(&mut self, old: &WorkspaceModel) {
        let stale: Vec<PathBuf> = self
            .live()
            .into_iter()
            .filter(|root| {
                let (before, after) = (
                    Self::project_files(old, root),
                    Self::project_files(&self.workspace, root),
                );
                !self.roots.contains_key(root) || after.is_none() || before != after
            })
            .collect();
        self.dirty.extend(stale);
    }

    /// Whether every project containing `a` (at least one) also contains `b`.
    fn in_same_project(&self, a: &Path, b: &Path) -> bool {
        let Some(idxs) = self.workspace.file_to_projects.get(a) else {
            return false;
        };
        !idxs.is_empty()
            && idxs.iter().all(|i| self.workspace.projects[*i].files.contains(b))
    }

    /// Whether any `mod name;` declared by `path` resolves to a file that now
    /// exists on disk outside `path`'s project (e.g. a newly created symlink
    /// or file).
    fn has_newly_resolvable_mod(&self, path: &Path, mod_decls: &[ArcStr]) -> bool {
        if mod_decls.is_empty() {
            return false;
        }
        let parent = path.parent();
        let sub_dir = file_submodule_base(path);
        for name in mod_decls {
            for dir in parent.into_iter().chain(std::iter::once(sub_dir.as_path())) {
                for (imp, _) in MODULE_LAYOUTS {
                    let candidate = dir.join(format_compact!("{name}{imp}").as_str());
                    if candidate.is_file() {
                        let canon = canonical_path(&candidate);
                        if !self.workspace.files.contains_key(&canon)
                            || !self.in_same_project(path, &canon)
                        {
                            return true;
                        }
                    }
                }
            }
        }
        false
    }

    /// Every root an open document is checked under.
    fn live(&self) -> AHashSet<PathBuf> {
        self.documents.keys().flat_map(|p| self.roots_of(p)).collect()
    }

    /// Open or change a document: overlay its buffer on the project graph,
    /// mark its roots dirty, and retire any roots no open document needs.
    pub fn set_document(&mut self, uri: Uri, text: String, version: i32) -> Diagnostics {
        self.last_active = Some(uri.clone());
        let Some(raw) = uri_to_path(&uri) else { return vec![] };
        let path = canonical_path(&raw);
        let text = ArcStr::from(text);
        self.backend.buffer_overrides().lock().insert(path.clone(), text.clone());
        let kind = FileKind::of(&path).unwrap_or(FileKind::Gx);
        let (mod_decls, symbols) =
            std::panic::catch_unwind(|| summarize(&path, kind, text.clone()))
                .unwrap_or_default();
        let mut graph_changed = false;
        if self.workspace_roots.is_empty() {
            for dir in [path.parent(), raw.parent()].into_iter().flatten() {
                let dir = canonical_path(dir);
                if self.ad_hoc_roots.insert(dir.clone()) {
                    let found =
                        scan_files(&[dir], &self.disk_files, &AHashSet::default());
                    self.disk_files.extend(found);
                    graph_changed = true;
                }
            }
        }
        if FileKind::of(&path).is_some() {
            let prev = self.workspace.files.get(&path);
            if prev.is_none_or(|wf| wf.mod_decls != mod_decls) {
                graph_changed = true;
            }
        }
        let old_roots = self.roots_of(&path);
        self.documents.insert(
            path.clone(),
            Document {
                uri,
                version,
                text: text.clone(),
                mod_decls,
                symbols: symbols.clone(),
            },
        );
        if graph_changed {
            let old = self.rebuild_workspace();
            self.dirty_changed_projects(&old);
        } else if let Some(wf) = self.workspace.files.get_mut(&path) {
            wf.text = text;
            wf.symbols = symbols;
        }
        self.dirty.extend(old_roots);
        self.dirty.extend(self.roots_of(&path));
        self.retire()
    }

    /// Stop tracking a document: remove its overlay, mark live roots that
    /// depended on it dirty, and retire any roots nothing open needs.
    pub fn close_document(&mut self, uri: &Uri) -> Diagnostics {
        let Some(path) = (match canonical_uri_path(uri) {
            Some(p) if self.documents.contains_key(&p) => Some(p),
            other => self
                .documents
                .iter()
                .find(|(_, d)| &d.uri == uri)
                .map(|(p, _)| p.clone())
                .or(other),
        }) else {
            return vec![];
        };
        let old_roots = self.roots_of(&path);
        let closed = self.documents.remove(&path);
        self.backend.buffer_overrides().lock().remove(&path);
        let graph_changed = match (&closed, self.disk_files.get(&path)) {
            (Some(doc), Some(disk)) => doc.mod_decls != disk.mod_decls,
            (Some(_), None) => FileKind::of(&path).is_some(),
            (None, _) => false,
        };
        if graph_changed {
            let old = self.rebuild_workspace();
            self.dirty_changed_projects(&old);
        } else if let Some(disk) = self.disk_files.get(&path)
            && let Some(wf) = self.workspace.files.get_mut(&path)
        {
            *wf = disk.clone();
        }
        self.dirty.extend(old_roots);
        self.dirty.extend(self.roots_of(&path));
        self.retire()
    }

    /// One document was saved to disk: re-summarize only that path without
    /// walking the workspace.
    pub fn saved_document(&mut self, uri: &Uri) -> Diagnostics {
        self.watched_files_changed(&[FileEvent {
            uri: uri.clone(),
            typ: FileChangeType::CHANGED,
        }])
    }

    /// Files changed on disk: `CHANGED` events re-summarize only the named
    /// paths; `CREATED` or `DELETED` events walk the workspace roots (reusing
    /// unchanged cached files) to pick up new or removed modules.
    pub fn watched_files_changed(&mut self, changes: &[FileEvent]) -> Diagnostics {
        if changes.is_empty() {
            return vec![];
        }
        let needs_walk = changes.iter().any(|ev| {
            ev.typ != FileChangeType::CHANGED
                || canonical_uri_path(&ev.uri).is_none_or(|p| FileKind::of(&p).is_none())
        });
        if needs_walk {
            let explicit: AHashSet<PathBuf> =
                changes.iter().filter_map(|ev| canonical_uri_path(&ev.uri)).collect();
            return self.rescan_disk(&explicit);
        }
        let mut graph_changed = false;
        let mut changed_non_open: Vec<PathBuf> = Vec::new();
        for ev in changes {
            let Some(path) = canonical_uri_path(&ev.uri) else { continue };
            let Some(kind) = FileKind::of(&path) else { continue };
            let open = self.documents.contains_key(&path);
            match load_file_fresh(&path, kind) {
                None => {
                    if self.disk_files.remove(&path).is_some() {
                        graph_changed = true;
                    }
                    if !open {
                        changed_non_open.push(path);
                    }
                }
                Some(wf) => {
                    if self.has_newly_resolvable_mod(&path, &wf.mod_decls) {
                        graph_changed = true;
                    }
                    let prev = self.disk_files.insert(path.clone(), wf.clone());
                    if !open {
                        if prev.is_none_or(|p| p.mod_decls != wf.mod_decls) {
                            graph_changed = true;
                        } else if let Some(entry) = self.workspace.files.get_mut(&path) {
                            *entry = wf;
                        }
                        changed_non_open.push(path);
                    }
                }
            }
        }
        if graph_changed {
            let old = self.rebuild_workspace();
            self.dirty_changed_projects(&old);
        }
        for path in changed_non_open {
            self.dirty.extend(self.roots_of(&path));
        }
        self.retire()
    }

    /// Full disk rescan over the workspace roots (used on creations/deletions
    /// or when no specific path is known).
    pub fn saved(&mut self) -> Diagnostics {
        self.rescan_disk(&AHashSet::default())
    }

    fn rescan_disk(&mut self, force: &AHashSet<PathBuf>) -> Diagnostics {
        let roots = self.scan_roots();
        let new_disk = scan_files(&roots, &self.disk_files, force);
        let old_disk = std::mem::replace(&mut self.disk_files, new_disk);
        let old = self.rebuild_workspace();
        let changed = |p: &PathBuf| {
            !self.documents.contains_key(p)
                && (force.contains(p)
                    || match (old_disk.get(p), self.disk_files.get(p)) {
                        (Some(a), Some(b)) => a.modified != b.modified,
                        (a, b) => a.is_some() != b.is_some(),
                    })
        };
        let stale: Vec<PathBuf> = self
            .live()
            .into_iter()
            .filter(|root| {
                let (before, after) = (
                    Self::project_files(&old, root),
                    Self::project_files(&self.workspace, root),
                );
                !self.roots.contains_key(root)
                    || after.is_none()
                    || before != after
                    || after.into_iter().flatten().any(&changed)
            })
            .collect();
        self.dirty.extend(stale);
        self.retire()
    }

    /// Forget every root no open document is checked under, and publish
    /// what that leaves on its files; a root that is live and was never
    /// checked is checked.
    fn retire(&mut self) -> Diagnostics {
        let live = self.live();
        self.dirty.retain(|r| live.contains(r));
        self.dirty.extend(live.iter().filter(|r| !self.roots.contains_key(*r)).cloned());
        let gone: Vec<PathBuf> =
            self.roots.keys().filter(|r| !live.contains(*r)).cloned().collect();
        let mut files = AHashSet::default();
        for root in gone {
            if let Some(r) = self.roots.remove(&root) {
                files.extend(r.files().cloned());
            }
        }
        self.prune_stale_warnings(&mut files);
        self.publish_files(files)
    }

    /// Check every dirty root.
    pub fn flush(&mut self) -> Diagnostics {
        let mut roots: Vec<PathBuf> = self.dirty.drain().collect();
        roots.sort();
        self.check_roots(roots)
    }

    /// Check the dirty roots `uri`'s document is checked under, and only
    /// those: a request waits on its own answer, so it does not wait for
    /// the queue to empty, and the roots another document needs stay
    /// dirty for the next quiet moment. A live root that was never
    /// checked is dirty (`retire`), so dirty is what needs a check.
    pub fn flush_document(&mut self, uri: &Uri) -> Diagnostics {
        let Some(path) = canonical_uri_path(uri) else { return vec![] };
        let stale: Vec<PathBuf> = self
            .roots_of(&path)
            .into_iter()
            .filter(|root| self.dirty.remove(root))
            .collect();
        self.check_roots(stale)
    }

    fn check_roots(&mut self, roots: Vec<PathBuf>) -> Diagnostics {
        let mut files = AHashSet::default();
        for root in roots {
            files.extend(self.check(&root));
        }
        self.prune_stale_warnings(&mut files);
        self.publish_files(files)
    }

    /// Drop kept warnings from non-dirty failing roots on any file whose text
    /// has changed since the warning was produced, adding affected files to
    /// `files` so their diagnostics are republished.
    fn prune_stale_warnings(&mut self, files: &mut AHashSet<PathBuf>) {
        let mut stale = Vec::new();
        for (root, r) in &self.roots {
            if r.error.is_none() || self.dirty.contains(root) {
                continue;
            }
            for (file, (warned_text, _)) in &r.warnings {
                if self.current_text(file).as_deref() != Some(warned_text.as_str()) {
                    stale.push((root.clone(), file.clone()));
                }
            }
        }
        for (root, file) in stale {
            if let Some(r) = self.roots.get_mut(&root) {
                r.warnings.remove(&file);
                files.insert(file);
            }
        }
    }

    /// Current text of `path`: open buffer first, else the workspace's
    /// cached disk text, else a direct disk read.
    fn current_text(&self, path: &Path) -> Option<ArcStr> {
        if let Some(doc) = self.documents.get(path) {
            return Some(doc.text.clone());
        }
        if let Some(wf) = self.disk_files.get(path) {
            return Some(wf.text.clone());
        }
        std::fs::read_to_string(path).ok().map(ArcStr::from)
    }

    /// Check `root`, and the files its diagnostics change on. On failure,
    /// kept warnings on unmodified files remain while those on edited files
    /// are dropped, and a root that has never checked clean retains the
    /// partial check accumulated before the error.
    fn check(&mut self, root: &Path) -> AHashSet<PathBuf> {
        let result = match root.extension().is_some_and(|e| e == "gxi") {
            // an interface with no implementation yet: only its syntax
            true => self.parse_interface(root).map(|()| None).map_err(CheckError::from),
            false => {
                self.backend.typecheck_project(root, detect_package_scope(root)).map(Some)
            }
        };
        let mut files: AHashSet<PathBuf> = AHashSet::default();
        if let Some(r) = self.roots.get(root) {
            files.extend(r.files().cloned());
        }
        match result {
            Ok(checked) => {
                let warnings =
                    checked.as_ref().map(|c| self.warned(c)).unwrap_or_default();
                let r = self.roots.entry(root.to_path_buf()).or_default();
                r.checked = checked;
                r.ever_succeeded = true;
                r.warnings = warnings;
                r.error = None;
                files.extend(r.files().cloned());
            }
            Err(CheckError { error, partial }) => {
                let diag = self.diagnostic(&error, root);
                let r = self.roots.entry(root.to_path_buf()).or_default();
                if !r.ever_succeeded
                    && let Some(partial) = partial
                {
                    r.checked = Some(partial);
                }
                r.error = Some(diag);
                files.extend(r.files().cloned());
            }
        }
        files
    }

    /// Parse the interface `path`, its buffer when it is open.
    fn parse_interface(&self, path: &Path) -> anyhow::Result<()> {
        let text = match self.documents.get(path) {
            Some(doc) => doc.text.clone(),
            None => ArcStr::from(std::fs::read_to_string(path)?),
        };
        let ori = Origin::new(None, Source::File(path.to_path_buf()), text);
        parser::parse_sig(ori).map(|_| ())
    }

    /// Publish each of `files`: every root's diagnostics on it, errors
    /// first; a file nothing has anything on is cleared once.
    fn publish_files(&mut self, files: AHashSet<PathBuf>) -> Diagnostics {
        let mut roots: Vec<&PathBuf> = self.roots.keys().collect();
        roots.sort();
        let mut out = Vec::new();
        let mut files: Vec<PathBuf> = files.into_iter().collect();
        files.sort();
        for file in files {
            let mut diagnostics = Vec::new();
            for root in &roots {
                let r = &self.roots[*root];
                let error = r.error.iter().filter(|(f, _)| *f == file).map(|(_, e)| e);
                let warnings =
                    r.warnings.get(&file).into_iter().flat_map(|(_, ds)| ds.iter());
                // roots that share the file find the same things on it
                for d in error.chain(warnings) {
                    if !diagnostics.contains(d) {
                        diagnostics.push(d.clone());
                    }
                }
            }
            if diagnostics.is_empty() && !self.published.contains_key(&file) {
                continue;
            }
            let Some(uri) = self.uri_of(&file) else {
                log::info!(
                    "no URI for {}: its diagnostics are not published",
                    file.display()
                );
                continue;
            };
            match diagnostics.is_empty() {
                true => self.published.remove(&file),
                false => self.published.insert(file.clone(), uri.clone()),
            };
            let version = self.documents.get(&file).map(|d| d.version);
            out.push(Publish { uri, version, diagnostics });
        }
        out
    }

    /// The warnings of a check, by file, each paired with the file's text
    /// when the warning was produced.
    fn warned(&self, checked: &Checked) -> AHashMap<PathBuf, (ArcStr, Vec<Diagnostic>)> {
        let mut out: AHashMap<PathBuf, (ArcStr, Vec<Diagnostic>)> = AHashMap::default();
        let mut texts = LineIndexes::default();
        for w in checked.ide.warnings.iter() {
            let Source::File(raw) = &w.ori.source else { continue };
            let path = canonical_path(raw);
            let (start, end) = (zero_based(w.pos), zero_based(w.end));
            let end = if end > start { end } else { extent(&w.ori.text, start) };
            let lines = texts.of(&w.ori.text);
            let entry = out.entry(path.clone()).or_insert_with(|| {
                let text = self.current_text(&path).unwrap_or_else(|| w.ori.text.clone());
                (text, Vec::new())
            });
            entry.1.push(Diagnostic {
                range: Range {
                    start: self.encode(lines, start),
                    end: self.encode(lines, end),
                },
                severity: Some(DiagnosticSeverity::WARNING),
                source: Some("graphix".to_string()),
                message: w.message.to_string(),
                ..Default::default()
            });
        }
        out
    }

    /// The diagnostic for a failed check, on the file the error names,
    /// else on the root, its range measured on the text the check read
    /// (the open buffer, else the disk).
    fn diagnostic(&self, err: &anyhow::Error, root: &Path) -> (PathBuf, Diagnostic) {
        let loc = error_location(err);
        let path =
            loc.file.map(|p| canonical_path(&p)).unwrap_or_else(|| root.to_path_buf());
        let at = loc.position.unwrap_or_default();
        let range = |text: &ArcStr| {
            let lines = LineIndex::new(text);
            Range {
                start: self.encode(&lines, at),
                end: self.encode(&lines, loc.end.unwrap_or_else(|| extent(text, at))),
            }
        };
        let range = match self.documents.get(&path) {
            Some(doc) => range(&doc.text),
            None => match std::fs::read_to_string(&path) {
                Ok(text) => range(&ArcStr::from(text)),
                Err(_) => Range { start: at, end: at },
            },
        };
        let diag = Diagnostic {
            range,
            severity: Some(DiagnosticSeverity::ERROR),
            source: Some("graphix".to_string()),
            message: error_leaf_message(err),
            ..Default::default()
        };
        (path, diag)
    }

    /// The check that answers queries about `path`: a root whose last check
    /// succeeded, else one that has checked clean before, else a partial
    /// check accumulated before the first error.
    pub(crate) fn checked_for(&self, path: &Path) -> Option<&Checked> {
        let roots = self.roots_of(path);
        let roots = || roots.iter().filter_map(|root| self.roots.get(root));
        let current =
            roots().find(|r| r.error.is_none()).and_then(|r| r.checked.as_ref());
        current
            .or_else(|| {
                roots().find(|r| r.ever_succeeded).and_then(|r| r.checked.as_ref())
            })
            .or_else(|| roots().find_map(|r| r.checked.as_ref()))
    }

    /// An LSP position as (line, char column); unchanged when the
    /// document or the line is unknown.
    pub(crate) fn decode(&self, uri: &Uri, position: Position) -> Position {
        let col = self.document(uri).and_then(|doc| {
            LineIndex::new(&doc.text).char_col(position, self.position_encoding)
        });
        match col {
            None => position,
            Some(c) => Position { line: position.line, character: c as u32 },
        }
    }

    /// A (line, char column) in the text `lines` indexes as an LSP
    /// position.
    pub(crate) fn encode(&self, lines: &LineIndex, at: Position) -> Position {
        lines.position(at.line, at.character as usize, self.position_encoding)
    }
}

#[cfg(test)]
#[path = "state_test.rs"]
mod tests;
