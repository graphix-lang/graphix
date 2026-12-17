use super::*;
use crate::{
    expr::ModuleKind,
    ide::{Ide, IdeMode},
};
use arcstr::literal;
use parking_lot::Mutex;

#[test]
fn lsp_records_type_sig_impl_link_and_script_val_type_refs() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let ide = Arc::new(Mutex::new(Ide::default()));
    state.cx.env.ide = IdeMode::Lsp(Some(ide.clone()));
    let sig_ori = Origin::new(
        None,
        Source::File("foo.gxi".into()),
        literal!("type T;\nval f: fn(x: T) -> T;\n"),
    );
    let impl_ori = Origin::new(
        None,
        Source::File("foo.gx".into()),
        literal!("type T = Abstract<i64>;\nlet f = |x: T| x;\n"),
    );
    let sig = parser::parse_sig(sig_ori.clone())?;
    let body = add_interface_modules(parser::parse(impl_ori.clone())?, &sig);
    let mut wrapped = Expr::new(
        ExprKind::Block { exprs: body.clone() },
        crate::SourcePosition { line: 1, column: 1 },
    );
    wrapped.ori = Arc::new(impl_ori.clone());
    let _node = crate::compile_script(
        &mut state.view(),
        CFlag::CheckOnly.into(),
        &Scope::root(),
        wrapped,
        &body,
        Some(&sig),
    )?;
    let ide = ide.lock();
    assert!(
        ide.type_sig_links.iter().any(|l| {
            l.name == "T"
                && l.sig_ori.source == sig_ori.source
                && l.impl_ori.source == impl_ori.source
        }),
        "expected TypeSigImplLink for T, got {:?}",
        ide.type_sig_links
    );
    assert_eq!(
        ide.type_refs
            .iter()
            .filter(|r| r.canonical_name == "T" && r.ori.source == sig_ori.source)
            .count(),
        2,
        "expected two TypeRefSites for T in script .gxi val signature, got {:?}",
        ide.type_refs
    );
    Ok(())
}

#[test]
fn module_delete_clears_scope_names() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let src = literal!(
        "let x = 1; \
         mod m dynamic { \
             sig { use super::x; val y: i64 }; \
             source \"let y = x\" \
         }"
    );
    let ori = Origin::new(None, Source::Unspecified, src);
    let exprs = parser::parse(ori)?;
    let mut nodes = Vec::new();
    for e in exprs.iter() {
        let n = crate::compile(
            &mut state.view(),
            BitFlags::empty(),
            &Scope::root(),
            e.clone(),
        )?;
        nodes.push(n);
    }
    let m_scope = ModPath::from(["m"]);
    assert!(
        state.cx.env.names.contains_key(&m_scope),
        "expected ScopeNames entry for /m before delete"
    );
    nodes.pop().unwrap().delete(&mut state.view());
    assert!(
        !state.cx.env.names.contains_key(&m_scope),
        "expected Module::delete to clear ScopeNames entry for /m"
    );
    // Compiling a fresh module at /m must not inherit stale `use super::x`
    // from the deleted module.
    let src2 = literal!(
        "mod m dynamic { \
             sig { val x: i64; val y: i64 }; \
             source \"let x = 2; let y = x\" \
         }"
    );
    let ori2 = Origin::new(None, Source::Unspecified, src2);
    let exprs2 = parser::parse(ori2)?;
    let _n2 = crate::compile(
        &mut state.view(),
        BitFlags::empty(),
        &Scope::root(),
        exprs2[0].clone(),
    )?;
    Ok(())
}

#[test]
fn script_sig_refuses_body_typedef_shadow_and_accepts_linked_repeated_head_impl()
-> Result<()> {
    // c-module-02: script .gx shadowing a glob-imported type written in .gxi via `use`
    let mut state = crate::rt::GXRt::new_state()?;
    let base_ori = Origin::new(None, Source::Unspecified, literal!("type Num = i64"));
    let base_exprs = parser::parse(base_ori)?;
    let base_mod = Expr::new(
        ExprKind::Module {
            name: crate::expr::Name::from(literal!("base")),
            value: Arc::new(ModuleKind::Resolved {
                exprs: base_exprs,
                sig: None,
                from_interface: false,
            }),
        },
        crate::SourcePosition { line: 1, column: 1 },
    );
    let _ =
        crate::compile(&mut state.view(), BitFlags::empty(), &Scope::root(), base_mod)?;
    state.cx.env.package_roots.insert(literal!("base"));
    let other_ori = Origin::new(None, Source::Unspecified, literal!("type Num = string"));
    let other_exprs = parser::parse(other_ori)?;
    let other_mod = Expr::new(
        ExprKind::Module {
            name: crate::expr::Name::from(literal!("other")),
            value: Arc::new(ModuleKind::Resolved {
                exprs: other_exprs,
                sig: None,
                from_interface: false,
            }),
        },
        crate::SourcePosition { line: 1, column: 1 },
    );
    let _ =
        crate::compile(&mut state.view(), BitFlags::empty(), &Scope::root(), other_mod)?;
    state.cx.env.package_roots.insert(literal!("other"));
    let sig_ori = Origin::new(
        None,
        Source::File("foo.gxi".into()),
        literal!("use base::*;\nval g: fn(x: Num) -> string;\n"),
    );
    let impl_ori = Origin::new(
        None,
        Source::File("foo.gx".into()),
        literal!("use other::Num;\nlet g = |x: Num| x;\n0\n"),
    );
    let sig = parser::parse_sig(sig_ori)?;
    let body = add_interface_modules(parser::parse(impl_ori.clone())?, &sig);
    let mut wrapped = Expr::new(
        ExprKind::Block { exprs: body.clone() },
        crate::SourcePosition { line: 1, column: 1 },
    );
    wrapped.ori = Arc::new(impl_ori);
    let err = crate::compile_script(
        &mut state.view(),
        CFlag::CheckOnly.into(),
        &Scope::root(),
        wrapped,
        &body,
        Some(&sig),
    )
    .unwrap_err();
    let msg = format!("{err:#}");
    assert!(
        msg.contains(
            "means one type in this module's interface and another in its implementation"
        ),
        "expected one-meaning refusal, got: {msg}"
    );

    // t-contains-08: script .gxi with repeated head param `Pair<'a, 'a>` alongside
    // earlier disjoint `impl T for Pair<i64, string>`
    let mut state = crate::rt::GXRt::new_state()?;
    let sig_ori = Origin::new(
        None,
        Source::File("pair.gxi".into()),
        literal!(
            "type Pair<'a, 'b> = Abstract<('a, 'b)>;\n\
             trait T { val m: fn(self) -> string };\n\
             impl<'a> T for Pair<'a, 'a>;\n"
        ),
    );
    let impl_ori = Origin::new(
        None,
        Source::File("pair.gx".into()),
        literal!(
            "impl T for Pair<i64, string> { let m = |_| \"I64_STR\" };\n\
             impl<'a> T for Pair<'a, 'a> { let m = |_| \"SAME\" };\n\
             0\n"
        ),
    );
    let sig = parser::parse_sig(sig_ori)?;
    let body = add_interface_modules(parser::parse(impl_ori.clone())?, &sig);
    let mut wrapped = Expr::new(
        ExprKind::Block { exprs: body.clone() },
        crate::SourcePosition { line: 1, column: 1 },
    );
    wrapped.ori = Arc::new(impl_ori);
    let _node = crate::compile_script(
        &mut state.view(),
        CFlag::CheckOnly.into(),
        &Scope::root(),
        wrapped,
        &body,
        Some(&sig),
    )?;
    Ok(())
}
