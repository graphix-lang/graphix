use super::*;
use graphix_types::{env::Env, expr::BufferOverrides};
use lsp_types::{
    ClientCapabilities, DidChangeWatchedFilesClientCapabilities, InitializedParams,
    WorkspaceClientCapabilities,
};
use std::path::Path;

struct DummyBackend;

impl LspBackend for DummyBackend {
    fn env(&self) -> Env {
        Env::default()
    }

    fn typecheck_project(
        &self,
        _root: &Path,
        _package: Option<arcstr::ArcStr>,
    ) -> std::result::Result<crate::Checked, crate::CheckError> {
        Ok(crate::Checked { env: Env::default(), ide: Default::default() })
    }

    fn buffer_overrides(&self) -> BufferOverrides {
        BufferOverrides::default()
    }
}

fn run_handshake(dynamic_watch: bool) -> Vec<Message> {
    let (client, server) = Connection::memory();
    let handle =
        std::thread::spawn(move || serve(server, |_| Ok(Arc::new(DummyBackend))));
    let params = InitializeParams {
        capabilities: ClientCapabilities {
            workspace: Some(WorkspaceClientCapabilities {
                did_change_watched_files: Some(DidChangeWatchedFilesClientCapabilities {
                    dynamic_registration: Some(dynamic_watch),
                    ..Default::default()
                }),
                ..Default::default()
            }),
            ..Default::default()
        },
        ..Default::default()
    };
    client
        .sender
        .send(Message::Request(Request::new(
            RequestId::from(1),
            "initialize".into(),
            params,
        )))
        .unwrap();
    let mut received = Vec::new();
    received.push(client.receiver.recv().unwrap());
    client
        .sender
        .send(Message::Notification(Notification::new(
            "initialized".into(),
            InitializedParams {},
        )))
        .unwrap();
    if dynamic_watch {
        let msg = client.receiver.recv().unwrap();
        if let Message::Request(ref req) = msg {
            client
                .sender
                .send(Message::Response(Response::new_ok(req.id.clone(), ())))
                .unwrap();
        }
        received.push(msg);
    }
    client
        .sender
        .send(Message::Request(Request::new(RequestId::from(2), "shutdown".into(), ())))
        .unwrap();
    received.push(client.receiver.recv().unwrap());
    client
        .sender
        .send(Message::Notification(Notification::new("exit".into(), ())))
        .unwrap();
    handle.join().unwrap().unwrap();
    received
}

#[test]
fn dynamic_file_watcher_is_registered_only_when_offered() {
    let with_watch = run_handshake(true);
    let reg = with_watch
        .iter()
        .find_map(|m| match m {
            Message::Request(r) if r.method == "client/registerCapability" => Some(r),
            _ => None,
        })
        .expect("expected client/registerCapability request");
    let params: RegistrationParams = serde_json::from_value(reg.params.clone()).unwrap();
    assert_eq!(params.registrations.len(), 1);
    assert_eq!(params.registrations[0].method, "workspace/didChangeWatchedFiles");
    let opts: DidChangeWatchedFilesRegistrationOptions =
        serde_json::from_value(params.registrations[0].register_options.clone().unwrap())
            .unwrap();
    assert_eq!(opts.watchers.len(), 1);
    assert_eq!(
        opts.watchers[0].glob_pattern,
        GlobPattern::String("**/*.{gx,gxi}".into())
    );

    let without_watch = run_handshake(false);
    assert!(
        !without_watch.iter().any(|m| matches!(
            m,
            Message::Request(r) if r.method == "client/registerCapability"
        )),
        "unexpected registration when client did not offer dynamicRegistration"
    );
}
