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
    let param = graphix_types::typ::TVar::empty_named(arcstr::literal!("a"));
    env.deftype(
        &scope,
        "Boxed",
        Arc::from_iter([(param.name.clone(), None)]),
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
    let td =
        env.lexical.typedefs.get(&fn_scope).and_then(|m| m.get("Inner")).unwrap().clone();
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
