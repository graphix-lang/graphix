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
