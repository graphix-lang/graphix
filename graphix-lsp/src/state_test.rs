use super::*;
use crate::uri::path_to_uri;
use graphix_types::{SourcePosition, ide::Warning};
use std::{collections::VecDeque, sync::Mutex};

struct FakeBackend {
    overrides: BufferOverrides,
    checked: Mutex<Vec<PathBuf>>,
    outcomes: Mutex<VecDeque<Result<Checked, CheckError>>>,
}

impl FakeBackend {
    fn new() -> Arc<Self> {
        Arc::new(Self {
            overrides: BufferOverrides::default(),
            checked: Mutex::new(Vec::new()),
            outcomes: Mutex::new(VecDeque::new()),
        })
    }

    fn push_outcome(&self, outcome: Result<Checked, CheckError>) {
        self.outcomes.lock().unwrap().push_back(outcome);
    }

    fn take_checked(&self) -> Vec<PathBuf> {
        std::mem::take(&mut *self.checked.lock().unwrap())
    }
}

impl LspBackend for FakeBackend {
    fn env(&self) -> Env {
        Env::default()
    }

    fn typecheck_project(
        &self,
        root: &Path,
        _package: Option<ArcStr>,
    ) -> Result<Checked, CheckError> {
        self.checked.lock().unwrap().push(root.to_path_buf());
        self.outcomes
            .lock()
            .unwrap()
            .pop_front()
            .unwrap_or_else(|| Ok(Checked { env: Env::default(), ide: Ide::default() }))
    }

    fn buffer_overrides(&self) -> BufferOverrides {
        self.overrides.clone()
    }
}

fn write(p: &Path, s: &str) {
    if let Some(parent) = p.parent() {
        std::fs::create_dir_all(parent).unwrap();
    }
    std::fs::write(p, s).unwrap();
}

#[test]
fn unsaved_module_and_unsaved_mod_decl_join_the_project() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let main_p = root.join("main.gx");
    let b_p = root.join("b.gx");
    write(&main_p, "let x = 1;\nx\n");

    let backend = FakeBackend::new();
    let mut state = ServerState::new(
        backend.clone(),
        vec![root.to_path_buf()],
        false,
        PositionEncoding::Utf16,
    );
    let main_uri = path_to_uri(&main_p).unwrap();
    let b_uri = path_to_uri(&b_p).unwrap();

    state.set_document(main_uri.clone(), "let x = 1;\nmod b;\nb::y\n".into(), 1);
    state.flush();
    assert_eq!(backend.take_checked(), vec![main_p.clone()]);

    // Opening an unsaved module referenced by main.gx places it under main.gx,
    // never as a standalone script root.
    state.set_document(b_uri.clone(), "use super::x;\nlet y = x + 1;\n".into(), 1);
    assert_eq!(state.roots_of(&b_p), vec![main_p.clone()]);
    state.flush();
    assert_eq!(backend.take_checked(), vec![main_p.clone()]);

    // Editing b.gx dirties main.gx even though main.gx was never saved.
    state.set_document(b_uri, "use super::x;\nlet y = x + 2;\n".into(), 2);
    state.flush();
    assert_eq!(backend.take_checked(), vec![main_p]);
}

#[test]
fn opening_a_module_with_no_workspace_folder_scans_its_directory() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let main_p = root.join("main.gx");
    let helper_p = root.join("helper.gx");
    write(&main_p, "let cfg = 1;\nmod helper;\nhelper::h\n");
    write(&helper_p, "use super::cfg;\nlet h = cfg + 1;\n");

    let backend = FakeBackend::new();
    let mut state =
        ServerState::new(backend.clone(), vec![], false, PositionEncoding::Utf16);
    let helper_uri = path_to_uri(&helper_p).unwrap();
    state.set_document(helper_uri, "use super::cfg;\nlet h = cfg + 1;\n".into(), 1);
    assert_eq!(state.roots_of(&helper_p), vec![main_p.clone()]);
    state.flush();
    assert_eq!(backend.take_checked(), vec![main_p]);
}

#[test]
fn changed_event_is_incremental_and_creation_rescans() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let main_p = root.join("main.gx");
    let util_p = root.join("util.gx");
    let extra_p = root.join("extra.gx");
    write(&main_p, "mod util;\nutil::v\n");
    write(&util_p, "let v = 1;\n");

    let backend = FakeBackend::new();
    let mut state = ServerState::new(
        backend.clone(),
        vec![root.to_path_buf()],
        false,
        PositionEncoding::Utf16,
    );
    let main_uri = path_to_uri(&main_p).unwrap();
    let util_uri = path_to_uri(&util_p).unwrap();
    state.set_document(main_uri.clone(), "mod util;\nutil::v\n".into(), 1);
    state.flush();
    backend.take_checked();

    // A CHANGED event on an unopen dependency dirties its root without
    // walking the workspace (so an unannounced extra.gx on disk is not added).
    write(&extra_p, "let e = 1;\n");
    write(&util_p, "let v = 2;\n");
    state.watched_files_changed(&[FileEvent {
        uri: util_uri,
        typ: FileChangeType::CHANGED,
    }]);
    assert!(!state.workspace.files.contains_key(&extra_p));
    state.flush();
    assert_eq!(backend.take_checked(), vec![main_p.clone()]);

    // A didSave on an open file does not recheck it or walk the workspace.
    state.saved_document(&main_uri);
    assert!(!state.workspace.files.contains_key(&extra_p));
    state.flush();
    assert!(backend.take_checked().is_empty());

    // A CREATED event walks the workspace and discovers extra.gx.
    let extra_uri = path_to_uri(&extra_p).unwrap();
    state.watched_files_changed(&[FileEvent {
        uri: extra_uri,
        typ: FileChangeType::CREATED,
    }]);
    assert!(state.workspace.files.contains_key(&extra_p));
}

fn warning_on(path: &Path, text: &str, msg: &str) -> Warning {
    Warning {
        pos: SourcePosition { line: 1, column: 1 },
        end: SourcePosition { line: 1, column: 4 },
        ori: triomphe::Arc::new(Origin::new(
            None,
            Source::File(path.to_path_buf()),
            ArcStr::from(text),
        )),
        message: ArcStr::from(msg),
    }
}

#[test]
fn failed_check_drops_warnings_on_modified_files_and_keeps_unmodified() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let main_p = root.join("main.gx");
    let util_p = root.join("util.gx");
    let main_v1 = "mod util;\nuse array::len;\nutil::v\n";
    let util_v1 = "use array::len;\nlet v = 1;\n";
    write(&main_p, main_v1);
    write(&util_p, util_v1);

    let backend = FakeBackend::new();
    let mut ide = Ide::default();
    ide.warnings.push(warning_on(&main_p, main_v1, "unused in main"));
    ide.warnings.push(warning_on(&util_p, util_v1, "unused in util"));
    backend.push_outcome(Ok(Checked { env: Env::default(), ide }));

    let mut state = ServerState::new(
        backend.clone(),
        vec![root.to_path_buf()],
        false,
        PositionEncoding::Utf16,
    );
    let main_uri = path_to_uri(&main_p).unwrap();
    let util_uri = path_to_uri(&util_p).unwrap();
    state.set_document(main_uri.clone(), main_v1.into(), 1);
    let pub1 = state.flush();
    assert_eq!(pub1.len(), 2);

    // Edit main.gx and fail the check: main's stale warning is dropped,
    // while unmodified util.gx keeps its warning.
    backend.push_outcome(Err(CheckError::from(anyhow::anyhow!("parse error"))));
    state.set_document(main_uri.clone(), format!("let bad = (;\n{main_v1}"), 2);
    let pub2 = state.flush();
    let main_diags = &pub2.iter().find(|p| p.uri == main_uri).unwrap().diagnostics;
    assert_eq!(main_diags.len(), 1);
    assert_eq!(main_diags[0].severity, Some(DiagnosticSeverity::ERROR));
    let util_diags = &pub2.iter().find(|p| p.uri == util_uri).unwrap().diagnostics;
    assert_eq!(util_diags.len(), 1);
    assert_eq!(util_diags[0].severity, Some(DiagnosticSeverity::WARNING));

    // Now edit util.gx while main.gx still fails: util's stale warning
    // from main's failed check clears too.
    backend.push_outcome(Err(CheckError::from(anyhow::anyhow!("parse error"))));
    let pub_retire = state.set_document(util_uri.clone(), format!("\n{util_v1}"), 1);
    let pub3 = state.flush();
    let all_util: Vec<&Diagnostic> = pub_retire
        .iter()
        .chain(pub3.iter())
        .filter(|p| p.uri == util_uri)
        .last()
        .map(|p| p.diagnostics.iter().collect())
        .unwrap_or_default();
    assert!(
        all_util.iter().all(|d| d.severity != Some(DiagnosticSeverity::WARNING)),
        "expected no stale warning on edited util.gx: {all_util:?}"
    );
}

#[test]
fn failed_check_retains_partial_only_until_a_check_succeeds() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let main_p = root.join("main.gx");
    write(&main_p, "let a = 1;\nlet b: string = a;\n");

    let checked_with = |tag: &str| {
        let mut ide = Ide::default();
        ide.warnings.push(warning_on(&main_p, "", tag));
        Checked { env: Env::default(), ide }
    };
    fn tag_of(c: Option<&Checked>) -> Option<&str> {
        c.and_then(|c| c.ide.warnings.first().map(|w| w.message.as_str()))
    }

    let backend = FakeBackend::new();
    let mut state = ServerState::new(
        backend.clone(),
        vec![root.to_path_buf()],
        false,
        PositionEncoding::Utf16,
    );
    let main_uri = path_to_uri(&main_p).unwrap();

    // First check fails with a partial check: retained while never clean.
    backend.push_outcome(Err(CheckError {
        error: anyhow::anyhow!("type mismatch"),
        partial: Some(checked_with("partial-1")),
    }));
    state.set_document(main_uri.clone(), "let a = 1;\nlet b: string = a;\n".into(), 1);
    state.flush();
    assert_eq!(tag_of(state.checked_for(&main_p)), Some("partial-1"));

    // A later parse error (partial: None) keeps the prior partial check.
    backend.push_outcome(Err(CheckError::from(anyhow::anyhow!("parse error"))));
    state.set_document(main_uri.clone(), "let a = (;\n".into(), 2);
    state.flush();
    assert_eq!(tag_of(state.checked_for(&main_p)), Some("partial-1"));

    // A clean check replaces the partial check and marks the root succeeded.
    backend.push_outcome(Ok(checked_with("clean-1")));
    state.set_document(main_uri.clone(), "let a = 1;\na\n".into(), 3);
    state.flush();
    assert_eq!(tag_of(state.checked_for(&main_p)), Some("clean-1"));

    // After a clean check, a subsequent failure keeps the clean check rather
    // than overwriting it with a partial one.
    backend.push_outcome(Err(CheckError {
        error: anyhow::anyhow!("type mismatch"),
        partial: Some(checked_with("partial-2")),
    }));
    state.set_document(main_uri, "let a = 1;\nlet b: string = a;\n".into(), 4);
    state.flush();
    assert_eq!(tag_of(state.checked_for(&main_p)), Some("clean-1"));
}
