use super::{
    rewrite::{
        EntryBase, Issue, Names, Redirect, Resolve, Rewrite, rewrite, rewrite_with,
    },
    *,
};
use crate::{
    BindId,
    expr::{
        CatchRole,
        parser::{max_nesting, parse_one},
    },
};
use netidx_value::Typ;

/// Every expression of a lowered machine comes from the seq's
/// source, whatever the thread built last.
#[test]
fn a_machine_has_the_seq_origin() {
    use crate::expr::{Origin, Source, parser::parse};
    let ori = |name: &str| {
        Origin::new(
            None,
            Source::Vfs(ArcStr::from(name)),
            ArcStr::from("seq { a <- 1; b <- a; let c = f(b); c }"),
        )
    };
    let seq = parse(ori("seq")).expect("parses");
    let _elsewhere = OriginScope::enter(Arc::new(ori("elsewhere")));
    let lowered = desugar(&seq[0], &Env::default(), &ModPath::root()).unwrap();
    let foreign = lowered.fold(0, &mut |n, e| {
        n + (e.ori.source != Source::Vfs(ArcStr::from("seq"))) as usize
    });
    assert_eq!(foreign, 0);
}

/// The compiler asks each seq it compiles for its fixed untils, the
/// source seq and every seq its lowering builds: a `seqq let`'s until
/// is named once over both.
#[test]
fn a_seqq_let_names_a_fixed_until_once() {
    let seq = parse_one("seqq let c = t { until flag; c }").expect("parses");
    let lowered = desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers");
    let named = lowered.fold(fixed_untils(&seq).len(), &mut |n, e| match &e.kind {
        ExprKind::Seq(_) => n + fixed_untils(e).len(),
        _ => n,
    });
    assert_eq!(named, 1, "{lowered}");
}

#[test]
fn the_pc_type_has_constant_size() {
    for n in [1, 32] {
        let mut body: LPooled<String> = LPooled::take();
        for _ in 0..n {
            body.push_str("f(1); ");
        }
        let seq = parse_one(&format_compact!("seq {{ {body} }}")).expect("parses");
        let lowered = desugar(&seq, &Env::default(), &ModPath::root()).unwrap();
        let mut found = false;
        lowered.fold((), &mut |(), e| {
            if let ExprKind::Bind(b) = &e.kind
                && b.pattern.single_bind().is_some_and(|n| numbered(n, PC, &[1]))
            {
                assert_eq!(b.typ, Some(Type::Primitive(Typ::I64.into())));
                found = true;
            }
        });
        assert!(found);
    }
}

/// A seq lowers to a flat list of steps however long it is: no
/// step nests the next.
#[test]
fn a_long_seq_lowers_flat() {
    let n = 4 * max_nesting();
    let body = (0..n).map(|i| format!("a <- {i}")).collect::<Vec<_>>().join("; ");
    let seq = parse_one(&format_compact!("seq {{ {body} }}")).expect("parses");
    let lowered = std::thread::Builder::new()
        .stack_size(512 * 1024)
        .spawn(move || desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers"))
        .expect("spawn")
        .join()
        .expect("seq lowering overflowed the stack");
    let steps = lowered.fold(0, &mut |n, e| match &e.kind {
        ExprKind::SeqMachine(m) => n + m.steps.len(),
        _ => n,
    });
    assert_eq!(steps, n);
}

/// A step under nested trys carries one jump catch, its innermost
/// try's: that try catches every error its body raises.
#[test]
fn nested_trys_put_one_catch_on_a_step() {
    let d = 40;
    let mut body = String::from("let v0 = f()?");
    for i in 1..=d {
        body = format!("let v{i} = try {{ {body}; 1 }} with(e) {{ 0 }}");
    }
    let seq = parse_one(&format!("seq {{ {body}; v{d} }}")).expect("parses");
    let lowered = desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers");
    let tries = lowered.fold(0, &mut |n, e| match &e.kind {
        ExprKind::Catch(c) if matches!(c.role, CatchRole::Try { .. }) => n + 1,
        _ => n,
    });
    let steps = lowered.fold(0, &mut |n, e| match &e.kind {
        ExprKind::SeqMachine(m) => n + m.steps.len(),
        _ => n,
    });
    assert!(tries <= steps, "{tries} try catches over {steps} steps");
}

/// A function the body binds is passed bare to an issued call, though
/// a callback elsewhere binds its name: only the callback's own body
/// sees that binding.
#[test]
fn a_function_stays_at_the_call_site_past_an_unrelated_binding() {
    let seq = parse_one(
        "seq t { let inc = |x| x + 1; let a = array::map([t, 2], inc); \
             let b = array::map([3], |inc| inc); (a, b) }",
    )
    .expect("parses");
    let lowered = desugar(&seq, &Env::default(), &ModPath::root()).expect("lowers");
    let bare = lowered.fold(0, &mut |n, e| match &e.kind {
        ExprKind::Apply(a) if a.args.len() == 2 => {
            n + matches!(&a.args[1].1.kind,
                    ExprKind::Ref { name } if simple_name(name) == Some("inc"))
                as usize
        }
        _ => n,
    });
    assert_eq!(bare, 1, "{lowered}");
}

fn names(entries: &[(&str, Redirect)]) -> Names {
    entries.iter().map(|(n, r)| (ArcStr::from(*n), r.clone())).collect()
}

#[test]
fn cells_name_what_was_written() {
    let w = |c: &str| written_name(c).map(|n| n.to_string());
    assert_eq!(w(&written_cell("#seqt12", "y")).as_deref(), Some("y"));
    assert_eq!(w(&written_cell("#seqti12", "y")).as_deref(), Some("y"));
    assert!(is_immut_trigger(&written_cell("#seqti12", "y")));
    assert!(!is_immut_trigger(&written_cell("#seqt12", "y")));
    assert_eq!(w(&written_cell("#seqt12", "/m/t")).as_deref(), Some("m::t"));
    assert_eq!(w(&written_cell("#seqs12_0_3", "a_1")).as_deref(), Some("a_1"));
    assert_eq!(w(&written_cell("#seqs12_0_3", "/m/t")).as_deref(), Some("m::t"));
    assert_eq!(w(&written_cell("#seqqcap12_0", "y")).as_deref(), Some("y"));
    assert_eq!(w(&written_cell("#seqe12", "e")).as_deref(), Some("e"));
    let cap = written_cell("#seqqcap12_0", "/m/t");
    assert_eq!(w(&written_cell("#seqs12_0_3", &cap)).as_deref(), Some("m::t"));
    for lowered in [
        "#seqtv12",
        "#seqt_y",
        "#seqt12_",
        "#seqs12_0",
        "#seqsin12_0",
        "#seqedge12",
        "#seqqcap12_0",
        "y",
    ] {
        assert_eq!(w(lowered), None, "{lowered}");
    }
}

fn cell(n: &str) -> Redirect {
    Redirect::Cell(ArcStr::from(n))
}

fn snapshot(n: &str) -> Redirect {
    Redirect::Snapshot(ArcStr::from(n))
}

/// The rewrite's scoping: a name bound inside the rewritten
/// expression is not redirected where that binding is in scope, and
/// a snapshot takes only reads, never a call's function.
#[test]
fn the_rewrite_respects_scopes() {
    let map = names(&[
        ("f", cell("cf")),
        ("x", cell("cx")),
        ("e", cell("ce")),
        ("t", snapshot("st")),
        ("c", snapshot("sc")),
    ]);
    let bindings = Rewrite::Bindings;
    for (src, expected, mode) in [
        (
            "{ let rec f = |n| f(n - 1); f(x) }",
            "{ let rec f = |n| f(n - 1); f(cx) }",
            bindings,
        ),
        ("{ let f = |n| f(n); f(x) }", "{ let f = |n| cf(n); f(cx) }", bindings),
        ("select x { f => f, _ => f }", "select cx { f => f, _ => cf }", bindings),
        ("|f, y| f + x", "|f, y| f + cx", bindings),
        ("seq { try { e } with(e) { e } }", "seq { try { ce } with(e) { e } }", bindings),
        ("t <- t + 1", "t <- st + 1", bindings),
        ("x <- x + 1", "cx <- cx + 1", bindings),
        ("{ let q = &t; *q <- 10 }", "{ let q = &t; *q <- 10 }", bindings),
        ("{ let q = &x; *q <- t }", "{ let q = &cx; *q <- st }", bindings),
        ("&x[t]", "&cx[st]", bindings),
        ("&mut x[t]{c}", "&mut cx[st]{sc}", bindings),
        ("&mut (*t)[c]", "&mut (*st)[sc]", bindings),
        ("&(t + c)", "&(st + sc)", bindings),
        ("&x[t..c]", "&cx[st..sc]", bindings),
        ("seq let (f, y) = t { f + x }", "seq let (f, y) = st { f + cx }", bindings),
        ("c(c, f(x))", "c(sc, cf(cx))", bindings),
        (
            "seq abort(g(c)) { h(c) }",
            "seq abort(g(sc)) { h(sc) }",
            Rewrite::Issue(Issue { pc: "pc" }),
        ),
    ] {
        let env = Env::default();
        let root = ModPath::root();
        let got = rewrite_with(
            &parse_one(src).expect("parses"),
            &map,
            mode,
            Resolve::new(&env, &root),
        );
        let want = parse_one(expected).expect("parses");
        assert_eq!(got.to_string(), want.to_string(), "{src}");
    }
}

#[test]
fn nested_seq_keeps_request_and_takes_own_entries() {
    let map = names(&[
        ("request", snapshot("request_snapshot")),
        ("bound", cell("bound_cell")),
        ("captured", Redirect::Capture(literal!("captured_snapshot"))),
        ("entry", Redirect::Entry(literal!("entry_snapshot"), EntryBase::Source)),
    ]);
    let env = Env::default();
    let root = ModPath::root();
    let source = parse_one("seq request { (bound, captured, entry) }").unwrap();
    let expected =
        parse_one("seq request_snapshot { (bound_cell, captured, entry) }").unwrap();
    assert_eq!(
        rewrite(&source, &map, Resolve::new(&env, &root)).to_string(),
        expected.to_string()
    );
}

#[test]
fn entry_over_cell_and_snapshot_preserves_underlying_redirect() {
    let map = names(&[
        ("c", Redirect::Entry(literal!("ec"), EntryBase::Cell(literal!("cell_c")))),
        ("t", Redirect::Entry(literal!("et"), EntryBase::Snapshot(literal!("snap_t")))),
    ]);
    let env = Env::default();
    let root = ModPath::root();
    let res = Resolve::new(&env, &root);
    for (src, expected) in [
        ("c + t", "ec + et"),
        ("c <- c + 1", "cell_c <- ec + 1"),
        ("t <- t + 1", "t <- et + 1"),
        ("(&mut c, &t)", "(&mut cell_c, &t)"),
        ("(c(c), t(t))", "(cell_c(ec), t(et))"),
        ("(live(c), live(t))", "(live(cell_c), live(t))"),
        ("seq t { (c, t) }", "seq snap_t { (cell_c, snap_t) }"),
    ] {
        let got = rewrite(&parse_one(src).unwrap(), &map, res);
        let want = parse_one(expected).unwrap();
        assert_eq!(got.to_string(), want.to_string(), "{src}");
    }
}

#[test]
fn parenthesized_trigger_is_snapshotted() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    env.bind_variable(
        &root,
        "t",
        Type::Primitive(Typ::I64.into()),
        Default::default(),
        ori,
    );
    let plain = parse_one("seq (t) { t }").unwrap();
    let lowered = desugar(&plain, &env, &root).unwrap();
    let trig_cell = format_compact!("{IMMUT_TRIGGER}{}_t", plain.id.inner());
    let has_cell = lowered.fold(false, &mut |found, e| {
            found
                || matches!(&e.kind, ExprKind::Bind(b)
                    if b.pattern.single_bind().is_some_and(|n| n.as_str() == trig_cell.as_str()))
        });
    assert!(has_cell, "expected trigger snapshot cell {trig_cell} in {lowered}");

    let queued = parse_one("seqq (t) { t <- 1; t }").unwrap();
    let lowered_q = desugar(&queued, &env, &root).unwrap();
    let has_cap = lowered_q.fold(false, &mut |found, e| {
            found
                || matches!(&e.kind, ExprKind::Bind(b)
                    if b.pattern.single_bind().is_some_and(|n| n.starts_with(CAPTURE) && n.ends_with("_t")))
        });
    assert!(has_cap, "expected seqq trigger capture in {lowered_q}");
}

#[test]
fn deref_connect_preserves_target_position() {
    use crate::ide::{Ide, IdeMode};
    use parking_lot::Mutex;

    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    env.bind_variable(&root, "r", Type::Bottom, Default::default(), ori);
    let ide = Arc::new(Mutex::new(Ide::new()));
    env.ide = IdeMode::Lsp(Some(ide.clone()));

    // `seq t { *r <- 5 }` — `*` is at column 9, `r` is at column 10.
    let src = "seq t { *r <- 5 }";
    let seq = parse_one(src).unwrap();
    let lowered = desugar(&seq, &env, &root).unwrap();

    let connect_at = lowered.fold(None, &mut |found, e| {
        found.or_else(|| match &e.kind {
            ExprKind::Connect { kind: ConnectKind::Deref, at, .. } => at.get(),
            _ => None,
        })
    });
    assert_eq!(connect_at, Some(SourcePosition { line: 1, column: 10 }));

    let snap_ref_pos = lowered.fold(None, &mut |found, e| {
        found.or_else(|| match &e.kind {
            ExprKind::Ref { name } if simple_name(name) == Some("r") => Some(e.pos),
            _ => None,
        })
    });
    assert_eq!(snap_ref_pos, Some(SourcePosition { line: 1, column: 10 }));

    let sites: Vec<_> = ide
        .lock()
        .lowered
        .values()
        .filter(|l| l.written == "r")
        .flat_map(|l| l.sites.iter().copied())
        .collect();
    assert_eq!(sites, vec![SourcePosition { line: 1, column: 10 }]);
}

#[test]
fn dynamic_module_seq_without_core_is_refused() {
    use crate::env::LoadToken;

    let mut env = Env::default();
    let root = ModPath::root();
    let token = LoadToken::new(
        None,
        ModPath::from(["foo"]),
        literal!("foo"),
        std::iter::empty(),
        BindId::new(),
    );
    env.lexical.load = env.lexical.load.with_own(token);
    for (src, kw) in [("seq x { x }", "seq"), ("seqq x { x }", "seqq")] {
        let e = parse_one(src).unwrap();
        let err = desugar(&e, &env, &root).unwrap_err();
        let msg = format!("{err:#}");
        assert!(
            msg.contains(&format!(
                "{kw} in a dynamic module requires `use core;` in its sig"
            )),
            "{msg}"
        );
    }
}

#[test]
fn strip_live_handles_clauses_and_nested_triggers() {
    let env = Env::default();
    let root = ModPath::root();
    let has_live = |e: &Expr| {
        e.fold(false, &mut |found, x| found || matches!(x.kind, ExprKind::Live(_)))
    };
    let abort_seq = parse_one("seq t; abort(live(x)) { t }").unwrap();
    let lowered = desugar(&abort_seq, &env, &root).unwrap();
    assert!(!has_live(&lowered), "unexpected live in {lowered}");

    let flush_seq = parse_one("seqq t; flush(live(x)) { t }").unwrap();
    let lowered = desugar(&flush_seq, &env, &root).unwrap();
    assert!(!has_live(&lowered), "unexpected live in {lowered}");

    let nested = parse_one("seq t { seq live(x) { live(y) } }").unwrap();
    let lowered = desugar(&nested, &env, &root).unwrap();
    let inner = lowered.fold(None, &mut |found, x| {
        found.or_else(|| match &x.kind {
            ExprKind::Seq(s) => Some(s.clone()),
            _ => None,
        })
    });
    let inner = inner.expect("nested seq");
    assert!(!has_live(inner.trigger.as_ref().unwrap().expr()));
    assert!(has_live(&inner.body[0]), "inner body live must stay for inner lowering");
}

#[test]
fn glob_use_drops_only_module_bindings() {
    let mut env = Env::default();
    let root = ModPath::root();
    let m = ModPath::from(["m"]);
    env.lexical.modules.insert_cow(m.clone());
    let ori = Arc::new(Origin::default());
    env.bind_variable(&m, "len", Type::Bottom, Default::default(), ori);
    let map = names(&[
        ("x", cell("cx")),
        ("len", snapshot("slen")),
        ("y", Redirect::Capture(literal!("cy"))),
    ]);
    let res = Resolve::new(&env, &root);
    let src = parse_one("{ use m::*; (x, len, y) }").unwrap();
    let got = rewrite(&src, &map, res);
    let want = parse_one("{ use m::*; (cx, len, cy) }").unwrap();
    assert_eq!(got.to_string(), want.to_string());

    let alias_src = parse_one("{ use m as a; use a::*; (x, len, y) }").unwrap();
    let got_alias = rewrite(&alias_src, &map, res);
    let want_alias = parse_one("{ use m as a; use a::*; (cx, len, cy) }").unwrap();
    assert_eq!(got_alias.to_string(), want_alias.to_string());

    let loc_mod = ExprKind::Module {
        name: Name::from("loc"),
        value: Arc::new(ModuleKind::Resolved {
            exprs: Arc::from_iter([parse_one("let y = 1").unwrap()]),
            sig: None,
            from_interface: false,
        }),
    }
    .to_expr(Default::default());
    let local_block = ExprKind::Block {
        exprs: Arc::from_iter([
            loc_mod.clone(),
            parse_one("use loc::*").unwrap(),
            parse_one("(x, y)").unwrap(),
        ]),
    }
    .to_expr(Default::default());
    let got_local = rewrite(&local_block, &map, res);
    let ExprKind::Block { exprs } = &got_local.kind else { panic!("expected block") };
    assert_eq!(exprs[2].to_string(), "(cx, y)");
}

#[test]
fn nested_trys_without_local_decls_share_one_scope() {
    let env = Env::default();
    let root = ModPath::root();
    let d = 20;
    let src = format!(
        "seq {{ {}1; 1{} }}",
        "try { 1; ".repeat(d),
        " } with(e) { 0 }".repeat(d)
    );
    let seq = parse_one(&src).unwrap();
    let lowered = desugar(&seq, &env, &root).unwrap();
    let scope_count = lowered.fold(0, &mut |n, e| match &e.kind {
        ExprKind::SeqMachine(m) => n + m.scopes.len(),
        _ => n,
    });
    assert_eq!(scope_count, 1);

    let with_let = parse_one("seq { try { let a = 1; a } with(e) { 0 } }").unwrap();
    let lowered_let = desugar(&with_let, &env, &root).unwrap();
    let let_scopes = lowered_let.fold(0, &mut |n, e| match &e.kind {
        ExprKind::SeqMachine(m) => n + m.scopes.len(),
        _ => n,
    });
    assert_eq!(let_scopes, 2);
}

#[test]
fn rewrite_matches_compiler_for_self_alias_glob_chain_and_dynamic_mod() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let a = ModPath::from(["a"]);
    let a_a = ModPath::from(["a", "a"]);
    let b = ModPath::from(["b"]);
    let c = ModPath::from(["c"]);
    let c_b = ModPath::from(["c", "b"]);
    let a_b = ModPath::from(["a", "b"]);
    for m in [&root, &a, &a_a, &b, &c, &c_b, &a_b] {
        env.lexical.modules.insert_cow(m.clone());
    }
    env.bind_variable(&root, "v", Type::Bottom, Default::default(), ori.clone());
    env.bind_variable(&a_a, "v", Type::Bottom, Default::default(), ori.clone());
    env.bind_variable(&c_b, "v", Type::Bottom, Default::default(), ori.clone());
    env.bind_variable(&a_b, "v", Type::Bottom, Default::default(), ori.clone());

    let res = Resolve::new(&env, &root);

    // fix27-f-02 case 1: `{ use a::a; use a::*; v }`
    let e1 = parse_one("on k { let g = || { use a::a; use a::*; v }; g() }").unwrap();
    let l1 = desugar(&e1, &env, &root).unwrap().to_string();
    assert!(l1.contains("a::a::v"), "expected a::a::v sample in {l1}");
    assert!(
        !l1.contains("#ons") || !l1.contains("~! v;"),
        "must not sample outer v in {l1}"
    );

    // fix27-f-02 case 2: `{ use c::*; use b::*; v }`
    let e2 = parse_one("on k { let g = || { use c::*; use b::*; v }; g() }").unwrap();
    let l2 = desugar(&e2, &env, &root).unwrap().to_string();
    assert!(l2.contains("c::b::v"), "expected c::b::v sample in {l2}");
    assert!(!l2.contains("~! v;"), "must not sample outer v in {l2}");

    // x-scoping-06: `let st = mod m dynamic { sig { val v: string }; ... }; use m::*; v`
    let e3 = parse_one(
        "on k { let g = || { let st = mod m dynamic { sig { val v: string }; source \"let v = \\\"d\\\"\" }; use m::*; (st, v) }; g() }",
    )
    .unwrap();
    let l3 = desugar(&e3, &env, &root).unwrap().to_string();
    assert!(!l3.contains("~! v;"), "dynamic mod sig val must shadow outer v in {l3}");

    // rev1228g-25: 2-hop chained module alias
    let e4 = parse_one(
        "on k { let g = || { use self::a as p; use p::b as q; use q::v; v }; g() }",
    )
    .unwrap();
    let l4 = desugar(&e4, &env, &root).unwrap().to_string();
    assert!(l4.contains("a::b::v"), "expected a::b::v sample in {l4}");
    assert!(!l4.contains("~! v;"), "must not sample outer v in {l4}");

    // rev1228g-26: inner `use c::*` shadows outer `use a::b` written inside the
    // lambda (and at root) for both `use b::v; v` and qualified `b::v`.
    for src in [
        "on k { let g = || { use a::b; { use c::*; use b::v; v } }; g() }",
        "on k { let g = || { use a::b; { use c::*; b::v } }; g() }",
    ] {
        let e5 = parse_one(src).unwrap();
        let l5 = desugar(&e5, &env, &root).unwrap().to_string();
        assert!(l5.contains("c::b::v"), "expected c::b::v sample in {l5}");
        assert!(
            !l5.contains("a::b::v"),
            "must not resolve through outer use a::b in {l5}"
        );
    }

    let mut env_outer_alias = env.clone();
    env_outer_alias
        .import(
            &root,
            "b",
            crate::env::ImportEntry {
                scope: a.clone(),
                name: "b".into(),
                keyword_anchored: false,
                pos: Default::default(),
                ori: ori.clone(),
                name_at: Default::default(),
                used: Default::default(),
            },
            false,
        )
        .unwrap();
    let e5_root =
        parse_one("on k { let g = || { use c::*; use b::v; v }; g() }").unwrap();
    let l5_root = desugar(&e5_root, &env_outer_alias, &root).unwrap().to_string();
    assert!(l5_root.contains("c::b::v"), "expected c::b::v sample in {l5_root}");
    assert!(
        !l5_root.contains("a::b::v"),
        "must not resolve through outer root use a::b in {l5_root}"
    );

    // rev1229-38: a `seq` step's local `let x` does not hijack an outer import
    // of `x` named by a later step's lambda.
    let mut env_seq = env.clone();
    env_seq.bind_variable(&a, "x", Type::Bottom, Default::default(), ori.clone());
    env_seq
        .import(
            &root,
            "x",
            crate::env::ImportEntry {
                scope: a.clone(),
                name: "x".into(),
                keyword_anchored: false,
                pos: Default::default(),
                ori: ori.clone(),
                name_at: Default::default(),
                used: Default::default(),
            },
            false,
        )
        .unwrap();
    let e6 = parse_one(
        "seq k { let x = 77; let f = |q| { use package::a::x; x }; let v = f(0); v }",
    )
    .unwrap();
    let l6 = desugar(&e6, &env_seq, &root).unwrap().to_string();
    assert!(l6.contains("a::x"), "expected outer a::x snapshot in {l6}");

    // rev1229-39: under `replace_imports`, a second `use` in an `on` or `seqq`
    // lambda overrides the first.
    let mut env_rep = env.clone();
    env_rep.bind_variable(&a, "x", Type::Bottom, Default::default(), ori.clone());
    env_rep.bind_variable(&b, "x", Type::Bottom, Default::default(), ori.clone());
    let outer_in = env_rep.enter_input_with(true);
    for src in [
        "on 1 { let f = |q| { use a::x; use b::x; x }; f(0) }",
        "seqq 1 { let f = |q| { use a::x; use b::x; x }; f(0) }",
    ] {
        let e7 = parse_one(src).unwrap();
        let l7 = desugar(&e7, &env_rep, &root).unwrap().to_string();
        assert!(l7.contains("~b~x"), "expected b::x capture cell in {l7}");
        assert!(!l7.contains("~a~x"), "must not capture replaced a::x in {l7}");
    }
    env_rep.leave_input(outer_in);

    let _ = res;
}

#[test]
fn long_seq_rewrites_linearly_with_one_rewriter() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    env.bind_variable(
        &root,
        "t",
        Type::Primitive(Typ::I64.into()),
        Default::default(),
        ori,
    );

    let make_seq = |n: usize| {
        let mut src = String::from("seq t { let x0 = t; ");
        for i in 1..n {
            use std::fmt::Write;
            let _ = write!(src, "let x{i} = x{} + 1; ", i - 1);
        }
        src.push_str(&format!("x{} }}", n - 1));
        parse_one(&src).expect("parses")
    };

    let s400 = make_seq(400);
    rewrite::reset_rewrite_stats();
    let l400 = desugar(&s400, &env, &root).expect("lowers 400");
    let (builds_400, binds_400) = rewrite::rewrite_stats();

    let s800 = make_seq(800);
    rewrite::reset_rewrite_stats();
    let l800 = desugar(&s800, &env, &root).expect("lowers 800");
    let (builds_800, binds_800) = rewrite::rewrite_stats();

    assert_eq!(builds_400, 1, "a plain seq builds one EnvRewriter");
    assert_eq!(builds_800, 1, "an 800-step seq still builds one EnvRewriter");
    assert!(binds_400 < 1_000, "400 steps should bind O(N) locals, got {binds_400}");
    assert!(
        binds_800 <= binds_400 * 2 + 50,
        "local binds should scale linearly: 400->{binds_400}, 800->{binds_800}"
    );

    let count_steps = |e: &Expr| {
        e.fold(0, &mut |n, x| match &x.kind {
            ExprKind::SeqMachine(m) => n + m.steps.len(),
            _ => n,
        })
    };
    assert_eq!(count_steps(&l400), 401);
    assert_eq!(count_steps(&l800), 801);

    // Shadowing across try/with, `{ .. }` blocks, and function rebindings
    // stays exact with the persistent rewriter.
    let scoped = parse_one(
        "seq t { \
            let x = t; \
            let y = try { let x = 9; x + 1 } with(e) { x + 2 }; \
            let f = |z| z + x; \
            let b = { let x = 5; f(x) }; \
            let f = 42; \
            (x, y, b, f) \
        }",
    )
    .expect("parses");
    let lowered = desugar(&scoped, &env, &root).expect("lowers scoped");
    let text = lowered.to_string();
    assert!(text.contains("x + 2"), "with body must still see outer step let x: {text}");
}
