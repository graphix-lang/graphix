use super::*;
use crate::{
    expr::{Load, ModuleKind},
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

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn scoping_and_struct_order_compile_and_eval_pins() -> Result<()> {
    use crate::rt::{GXConfig, GXEvent, GXRt};
    use netidx_value::Value;
    use poolshark::global::GPooled;
    use std::time::Duration;
    use tokio::sync::mpsc;

    let compile_check = |src: &str| -> Result<()> {
        let mut state = GXRt::new_state()?;
        let ori = Origin::new(None, Source::Unspecified, ArcStr::from(src));
        let exprs = parser::parse(ori.clone())?;
        let mut wrapped = Expr::new(
            ExprKind::Block { exprs: exprs.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        wrapped.ori = Arc::new(ori);
        crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &Scope::root(),
            wrapped,
            &exprs,
            None,
        )?;
        Ok(())
    };

    async fn eval_last(
        src: &str,
        fuse: bool,
        expect_updates: usize,
    ) -> Result<Vec<Value>> {
        let state = GXRt::new_state()?;
        let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
        let flags = if fuse { BitFlags::empty() } else { CFlag::FusionDisabled.into() };
        let gx = GXConfig::builder(state, tx).flags(flags).build()?.start().await?;
        let compiled = gx.load(Load::Text(ArcStr::from(src))).await?;
        let target = compiled.exprs.last().expect("expr").id;
        let mut out = Vec::new();
        let _ = tokio::time::timeout(Duration::from_millis(500), async {
            while let Some(mut b) = rx.recv().await {
                for e in b.drain(..) {
                    if let GXEvent::Updated(id, v) = e
                        && id == target
                    {
                        out.push(v);
                        if out.len() >= expect_updates {
                            return;
                        }
                    }
                }
            }
        })
        .await;
        Ok(out)
    }

    // c-bind-01: explicit generic lambda with use in body / above use / fresh is refused
    for src in [
        r#"let mut acc = {a: ["s"]}; let f = |x: 'a| { use self::acc; (acc.a, x) }; f(1)"#,
        r#"let mut acc = {a: ["s"]}; let f = |x: 'a| { use self::acc as b; (b.a, x) }; f(1)"#,
        r#"let mut acc = {a: ["s"]}; let f = |x: 'a| { let v = (b.a, x); use self::acc as b; v }; f(1)"#,
        r#"let mut acc = {a: ["s"]}; let f = |x: 'a| fresh x { use self::acc as b; (b.a, x) }; f(1)"#,
    ] {
        let msg = format!("{:#}", compile_check(src).unwrap_err());
        assert!(
            msg.contains("a generic function cannot capture `acc`"),
            "{src} -> {msg}"
        );
    }

    // c-bind-01: runtime soundness pin (0x4141414141414141 write after renamed use in body)
    let unsound_src = r#"
        let mut acc = {a: ["s"]};
        let f = |x| { use self::acc as b; (b.a, x) };
        let z = f(1);
        acc <- {a: [4702111234474983745]};
        let g = |i| { let v = z.0[0]$; "[v]-[i]" };
        g(1)
    "#;
    for fuse in [false, true] {
        let vals = eval_last(unsound_src, fuse, 2).await?;
        let rendered: Vec<String> = vals.iter().map(|v| format!("{v}")).collect();
        assert_eq!(rendered, vec!["\"s-1\"", "\"4702111234474983745-1\""], "fuse={fuse}");
    }

    // x-scoping-02 & t-env-a-01: trait in list shadows outer trait for use/call/impl
    let shadow_src = r#"
        trait Show { val count: fn(self) -> i64 };
        impl Show for i64 { let count = |s| 1 };
        let r = {
            trait Show { val count: fn(self) -> i64 };
            impl Show for i64 { let count = |s| 99 };
            use Show::count;
            use Show as S;
            (count(1), S::count(1), Show::count(1))
        };
        r
    "#;
    for fuse in [false, true] {
        let vals = eval_last(shadow_src, fuse, 1).await?;
        assert_eq!(vals.len(), 1, "fuse={fuse}");
        assert_eq!(
            crate::rep::tuple_elems(&vals[0]),
            Some([Value::I64(99), Value::I64(99), Value::I64(99)].as_slice()),
            "fuse={fuse}"
        );
    }

    for (src, needle) in [
        (
            r#"trait Show { val show: fn(self) -> string };
               impl Show for i64 { let show = |s| "outer" };
               { let v = Show::show(1); trait Show { val show: fn(self) -> i64 }; (v, Show::show(1)) }"#,
            "Show names the trait a later statement",
        ),
        (
            r#"trait A { val m: fn(self) -> string };
               { impl A for i64 { let m = |s| "outer" }; trait A { val m: fn(self) -> i64 }; A::m(1) }"#,
            "A names the trait a later statement",
        ),
        (
            r#"trait Show { val show: fn(self) -> string };
               { use Show::show; trait Show { val show: fn(self) -> i64 }; show(1) }"#,
            "Show names the trait a later statement",
        ),
        (
            r#"trait Show { val show: fn(self) -> string };
               { use Show as S; trait Show { val show: fn(self) -> i64 }; S::show(1) }"#,
            "Show names the trait a later statement",
        ),
        (
            r#"{ let x: Sh = 1; trait Sh { val show: fn(self) -> string }; x }"#,
            "trait Sh used as a type above its declaration",
        ),
        (
            r#"type Sh = i64; { let x: Sh = 1; trait Sh { val show: fn(self) -> string }; x }"#,
            "trait Sh used as a type above its declaration",
        ),
        (
            r#"trait Sh { val show: fn(self) -> string };
               { let x: Sh = 1; trait Sh { val show: fn(self) -> i64 }; x }"#,
            "trait Sh used as a type above its declaration",
        ),
        (
            r#"trait Sh { val show: fn(self) -> string };
               { let f = |x: Sh| x; trait Sh { val show: fn(self) -> i64 }; f(1) }"#,
            "Sh names the trait a later statement",
        ),
        (r#"{ #[bogus] use self::x; 0 }"#, "#[bogus] on a declaration"),
    ] {
        let msg = format!("{:#}", compile_check(src).unwrap_err());
        assert!(msg.contains(needle), "{src} -> {msg}");
    }

    // t-env-a-01: .gxi `use T as C` shadows outer/core trait `T`
    {
        let mut state = GXRt::new_state()?;
        let core_ori = Origin::new(
            None,
            Source::Unspecified,
            literal!("trait Collection { val other: fn(self) -> string }; 0"),
        );
        let core_exprs = parser::parse(core_ori.clone())?;
        let mut core_wrapped = Expr::new(
            ExprKind::Block { exprs: core_exprs.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        core_wrapped.ori = Arc::new(core_ori);
        crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &Scope::root(),
            core_wrapped,
            &core_exprs,
            None,
        )?;
        let sig_ori = Origin::new(
            None,
            Source::File("kd.gxi".into()),
            literal!(
                "trait Collection { val total: fn(self) -> i64 };\n\
                 use Collection as C;\n\
                 impl Collection for i64;\n\
                 val g: fn<'a: C>(x: 'a) -> i64\n"
            ),
        );
        let impl_ori = Origin::new(
            None,
            Source::File("kd.gx".into()),
            literal!(
                "impl Collection for i64 { let total = |s| 99 };\n\
                 let g = |x| Collection::total(x);\n\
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
        let kd_scope = Scope::root().append("kd");
        crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &kd_scope,
            wrapped,
            &body,
            Some(&sig),
        )?;
    }

    // x-scoping-03: missing `use self::v` does not fall through to outer block
    {
        let src = r#"let r = { let v = "block v"; let g = { use self::v; let z = 0; v }; g }; let v = 7; r"#;
        let msg = format!("{:#}", compile_check(src).unwrap_err());
        assert!(msg.contains("v not defined"), "{msg}");
    }

    // c-data-cost-01 (D98a): struct literal & with evaluate fields in written order
    let order_src = r#"
        let f = |n: i64| {
            let mut xs = "none";
            let mut xw = "none";
            let ws = {z: { xs <- n ~ "first"; 1 }, a: { xs <- n ~ "second"; 2 }};
            let base = {a: 0, m: 9, z: 0};
            let ww = {base with z: { xw <- n ~ "first"; 3 }, a: { xw <- n ~ "second"; 4 }};
            (xs, xw, ws.a, ws.z, ww.a, ww.m, ww.z)
        };
        f(1)
    "#;
    for fuse in [false, true] {
        let vals = eval_last(order_src, fuse, 3).await?;
        let last = vals.last().expect("value");
        assert_eq!(
            crate::rep::tuple_elems(last),
            Some(
                [
                    Value::String(literal!("second")),
                    Value::String(literal!("second")),
                    Value::I64(2),
                    Value::I64(1),
                    Value::I64(4),
                    Value::I64(9),
                    Value::I64(3),
                ]
                .as_slice()
            ),
            "fuse={fuse}, vals={vals:?}"
        );
    }

    // c-data-cost-01 (D98a): raises in struct literal & with happen in written order
    let raise_src = r#"
        let f = |n: i64| {
            let mut rs = "none";
            let mut rw = "none";
            let s_val = {
                catch(e) rs <- e ~ "[e]";
                {z: (n %? 0)?, a: (n /? 0)?}
            };
            let base = {a: 0, z: 0};
            let w_val = {
                catch(e) rw <- e ~ "[e]";
                {base with z: (n %? 0)?, a: (n /? 0)?}
            };
            (rs, rw)
        };
        f(1)
    "#;
    for fuse in [false, true] {
        let vals = eval_last(raise_src, fuse, 3).await?;
        assert_eq!(vals.len(), 3, "fuse={fuse}, vals={vals:?}");
        for el in crate::rep::tuple_elems(&vals[1]).expect("tuple") {
            let s = format!("{el}");
            assert!(s.contains("remainder"), "fuse={fuse}, el={s}, vals={vals:?}");
        }
        for el in crate::rep::tuple_elems(&vals[2]).expect("tuple") {
            let s = format!("{el}");
            assert!(
                s.contains("divide") && !s.contains("remainder"),
                "fuse={fuse}, el={s}, vals={vals:?}"
            );
        }
    }

    Ok(())
}

#[test]
fn drain_uses_multi_glob_order_independent_and_scales_linearly() -> Result<()> {
    let make_mod = |name: &str, exprs: Arc<[Expr]>| {
        Expr::new(
            ExprKind::Module {
                name: crate::expr::Name::from(ArcStr::from(name)),
                value: Arc::new(ModuleKind::Resolved {
                    exprs,
                    sig: None,
                    from_interface: false,
                }),
            },
            crate::SourcePosition { line: 1, column: 1 },
        )
    };
    let parse_stmts = |s: &str| {
        parser::parse(Origin::new(None, Source::Unspecified, ArcStr::from(s)))
            .expect("parses")
    };

    // rev1228g-33: all 6 permutations of `use b::*; use a::*; use k::*;` where `b`
    // brings both `a` and `k` while outer `a` and `k` mutually bring each other.
    let perms = [
        "use b::*; use a::*; use k::*;",
        "use b::*; use k::*; use a::*;",
        "use a::*; use b::*; use k::*;",
        "use a::*; use k::*; use b::*;",
        "use k::*; use b::*; use a::*;",
        "use k::*; use a::*; use b::*;",
    ];
    for uses_str in perms {
        let mut state = crate::rt::GXRt::new_state()?;
        let b_mod = make_mod(
            "b",
            Arc::from_iter([
                make_mod("a", parse_stmts("let v = 10")),
                make_mod("k", parse_stmts("let w = 20")),
            ]),
        );
        let a_mod =
            make_mod("a", Arc::from_iter([make_mod("k", parse_stmts("let v = 1"))]));
        let k_mod =
            make_mod("k", Arc::from_iter([make_mod("a", parse_stmts("let w = 2"))]));
        let body = parse_stmts(&format!("{{ {uses_str} (v, w) }}"));
        let mut all: Vec<Expr> = vec![b_mod, a_mod, k_mod];
        all.extend(body.iter().cloned());
        let exprs: Arc<[Expr]> = Arc::from_iter(all);
        let mut wrapped = Expr::new(
            ExprKind::Block { exprs: exprs.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        wrapped.ori = Arc::new(Origin::default());
        crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &Scope::root(),
            wrapped,
            &exprs,
            None,
        )
        .unwrap_or_else(|e| panic!("permutation `{uses_str}` failed: {e:#}"));
    }

    // Genuine cycle `{ use a::*; use k::*; ... }` (without `b::*`) is still refused.
    {
        let mut state = crate::rt::GXRt::new_state()?;
        let a_mod =
            make_mod("a", Arc::from_iter([make_mod("k", parse_stmts("let v = 1"))]));
        let k_mod =
            make_mod("k", Arc::from_iter([make_mod("a", parse_stmts("let w = 2"))]));
        let body = parse_stmts("{ use a::*; use k::*; (v, w) }");
        let mut all: Vec<Expr> = vec![a_mod, k_mod];
        all.extend(body.iter().cloned());
        let exprs: Arc<[Expr]> = Arc::from_iter(all);
        let mut wrapped = Expr::new(
            ExprKind::Block { exprs: exprs.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        wrapped.ori = Arc::new(Origin::default());
        let err = crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &Scope::root(),
            wrapped,
            &exprs,
            None,
        )
        .unwrap_err();
        let msg = format!("{err:#}");
        assert!(msg.contains("is read only after"), "expected cycle refusal, got: {msg}");
    }

    // rev1228g-49: 800 globs in a block (where every glob lead is open) install
    // cleanly; linear work scaling is pinned deterministically by
    // `lexical::use_order::tests::drain_uses_block_globs_scale_linearly` and
    // `deep_nesting::many_globs_in_a_block_check_in_linear_time`.
    {
        let n = 800usize;
        let mut state = crate::rt::GXRt::new_state()?;
        let outer = state.cx.env.enter_input();
        let mut use_exprs: Vec<Expr> = Vec::with_capacity(n + 1);
        for i in 0..n {
            let mname = format!("m{i}");
            let mpath = ModPath::from([mname.as_str()]);
            state.cx.env.lexical.modules.insert_cow(mpath.clone());
            state.cx.env.bind_variable(
                &mpath,
                &format!("v{i}"),
                Type::Primitive(netidx_value::Typ::I64.into()),
                crate::SourcePosition::NOWHERE,
                Arc::new(Origin::default()),
            );
            let ori = Origin::new(
                None,
                Source::Unspecified,
                ArcStr::from(format!("use {mname}::*")),
            );
            let parsed = parser::parse(ori)?;
            use_exprs.push(parsed[0].clone());
        }
        use_exprs.push(parse_stmts("v0 + v799")[0].clone());
        let refs: Vec<&Expr> = use_exprs.iter().collect();
        let block_scope = Scope::root().append("#do0");
        let (wu, reopened) = crate::node::module::install_uses(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &block_scope,
            false,
            &refs,
        )?;
        state.cx.env.close_list(&block_scope.lexical, reopened);
        assert!(!wu.is_waiting(0));
        state.cx.env.leave_input(outer);
    }

    // rev1228g-25 & rev1228g-26: 2-hop chained alias and inner glob shadowing outer
    // alias (written inside the lambda) emit zero unused-import warnings under
    // WarningsAreErrors.
    {
        let mut state = crate::rt::GXRt::new_state()?;
        let a_mod =
            make_mod("a", Arc::from_iter([make_mod("b", parse_stmts("let x = 10"))]));
        let c_mod =
            make_mod("c", Arc::from_iter([make_mod("b", parse_stmts("let x = 20"))]));
        let body = parse_stmts(
            r#"
            let mut x = 1;
            let f1 = |p: i64| on p {
                let g = |z: i64| { use self::a as p2; use p2::b as q; use q::x; x + z };
                g(p)
            };
            let f2 = |p: i64| on p {
                let g = |z: i64| { use a::b; let _ = b::x; { use c::*; use b::x; x + z } };
                g(p)
            };
            (f1(1), f2(1), x)
            "#,
        );
        let mut all: Vec<Expr> = vec![a_mod, c_mod];
        all.extend(body.iter().cloned());
        let exprs: Arc<[Expr]> = Arc::from_iter(all);
        let mut wrapped = Expr::new(
            ExprKind::Block { exprs: exprs.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        wrapped.ori = Arc::new(Origin::default());
        let flags = CFlag::CheckOnly | CFlag::WarningsAreErrors;
        crate::compile_script(
            &mut state.view(),
            flags,
            &Scope::root(),
            wrapped,
            &exprs,
            None,
        )?;
    }

    Ok(())
}
