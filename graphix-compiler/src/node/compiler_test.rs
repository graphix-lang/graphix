use super::*;
use crate::ide::{Ide, IdeMode};
use arcstr::literal;
use parking_lot::Mutex;

#[test]
fn lsp_module_ref_preserves_unwritten_pos_as_none() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let ide = Arc::new(Mutex::new(Ide::default()));
    state.cx.env.ide = IdeMode::Lsp(Some(ide.clone()));
    let ori = Arc::new(crate::expr::Origin::unspecified("mod written { let x = 1 };"));
    let value = ModuleKind::Resolved {
        exprs: Arc::from_iter([]),
        sig: None,
        from_interface: false,
    };
    let mut unwritten = Expr::new(
        ExprKind::Module {
            name: crate::expr::Name::from(literal!("pkg")),
            value: Arc::new(value.clone()),
        },
        crate::SourcePosition { line: 1, column: 1 },
    );
    unwritten.ori = ori.clone();
    let _ = compile_module(
        &mut state.cx,
        BitFlags::empty(),
        Arc::new(unwritten),
        &Scope::root(),
        ExprId::new(),
        &crate::expr::Name::from(literal!("pkg")),
        &value,
        false,
    )?;
    let written_name = crate::expr::Name::written(
        literal!("m"),
        crate::SourcePosition { line: 1, column: 5 },
    );
    let mut written = Expr::new(
        ExprKind::Module { name: written_name.clone(), value: Arc::new(value.clone()) },
        crate::SourcePosition { line: 1, column: 1 },
    );
    written.ori = ori;
    let _ = compile_module(
        &mut state.cx,
        BitFlags::empty(),
        Arc::new(written),
        &Scope::root(),
        ExprId::new(),
        &written_name,
        &value,
        false,
    )?;
    let ide = ide.lock();
    let pkg_ref = ide
        .module_references
        .iter()
        .find(|r| r.canonical.ends_with("/pkg"))
        .expect("pkg module ref");
    assert!(pkg_ref.written_pos().is_none(), "expected unwritten pos, got {pkg_ref:?}");
    let written_ref = ide
        .module_references
        .iter()
        .find(|r| r.canonical.ends_with("/m"))
        .expect("written module ref");
    assert!(
        written_ref.written_pos().is_some(),
        "expected written pos, got {written_ref:?}"
    );
    Ok(())
}

#[test]
fn warn_triggerless_seq_in_on_emits_expected_warnings() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let ide = Arc::new(Mutex::new(Ide::default()));
    state.cx.env.ide = IdeMode::Lsp(Some(ide.clone()));
    let flags = BitFlags::empty();

    for (src, needle) in [
        ("on click { seq { 1 } }", Some("write `seq click { .. }`")),
        ("on click { seq 1 { 1 } }", Some("write `seq click { .. }`")),
        ("on click { seqq { 1 } }", Some("write `seqq click { .. }`")),
        ("on let ev = click { seq { 1 } }", Some("write `seq ev { .. }`")),
        (
            "on click { select (seq { 1 }) { 1 => 2, _ => 3 } }",
            Some("write `seq click { .. }`"),
        ),
        (
            "on click { select click { n if (seq { true }) => n, _ => 0 } }",
            Some("write `seq click { .. }`"),
        ),
        ("on click { seq click { 1 } }", None),
        ("on let ev = click { seq ev { 1 } }", None),
        ("on click { select flag { true => seq { 1 }, false => 0 } }", None),
    ] {
        ide.lock().warnings.clear();
        let expr = crate::expr::parser::parse_one(src)?;
        warn_triggerless_seq_in_on(&state.cx, flags, &expr)?;
        let ws = &ide.lock().warnings;
        match needle {
            Some(n) => {
                assert_eq!(ws.len(), 1, "{src}: {ws:?}");
                assert!(ws[0].message.contains(n), "{src}: {}", ws[0].message);
            }
            None => assert!(ws.is_empty(), "{src}: unexpected warnings {ws:?}"),
        }
    }
    Ok(())
}

#[test]
fn lsp_seq_let_and_with_references_resolve_through_entry_snapshot() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let ide = Arc::new(Mutex::new(Ide::default()));
    state.cx.env.ide = IdeMode::Lsp(Some(ide.clone()));
    let scope = Scope::root();
    let core = ModPath::from(["core"]);
    state.cx.env.lexical.modules.insert_cow(core.clone());
    for name in ["filter", "once", "uniq", "any"] {
        state.cx.env.bind_variable(
            &core,
            name,
            Type::Any,
            Default::default(),
            crate::node::genn::SYNTHETIC.clone(),
        );
    }
    let src = literal!(
        "{ let x = 1; let b = seq let t = x { let w = t; let u = t; try { w + u } with(err) { let e1 = err; let e2 = err; (e1, e2) } }; b }"
    );
    let ori = crate::expr::Origin::new(None, crate::expr::Source::Unspecified, src);
    let exprs = crate::expr::parser::parse(ori)?;
    let _ = compile(
        &mut state.cx,
        CFlag::CheckOnly.into(),
        exprs[0].clone(),
        &scope,
        ExprId::new(),
    )?;
    let ide = ide.lock();
    let t_decl = ide
        .binds
        .iter()
        .find(|b| b.name == "t")
        .expect("seq let t declaration recorded in ide.binds");
    let t_refs: Vec<_> = ide.references.iter().filter(|r| r.name == ["t"]).collect();
    assert!(!t_refs.is_empty(), "expected refs to t");
    assert!(t_refs.iter().all(|r| r.bind_id == t_decl.id), "{t_refs:?}");
    let mut t_cols: Vec<_> = t_refs.iter().map(|r| r.pos.column).collect();
    t_cols.sort();
    t_cols.dedup();
    assert_eq!(t_cols.len(), 2, "expected 2 distinct reference sites for t: {t_cols:?}");
    let err_decl = ide
        .binds
        .iter()
        .find(|b| b.name == "err")
        .expect("with(err) declaration recorded in ide.binds");
    let err_refs: Vec<_> = ide.references.iter().filter(|r| r.name == ["err"]).collect();
    assert!(!err_refs.is_empty(), "expected refs to err");
    assert!(err_refs.iter().all(|r| r.bind_id == err_decl.id), "{err_refs:?}");
    let mut err_cols: Vec<_> = err_refs.iter().map(|r| r.pos.column).collect();
    err_cols.sort();
    err_cols.dedup();
    assert_eq!(
        err_cols.len(),
        2,
        "expected 2 distinct reference sites for err: {err_cols:?}"
    );
    Ok(())
}
