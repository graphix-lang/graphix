use super::*;
use graphix_compiler::typ::TVar;

const BODY: &str =
    "{ let a = i64:1; let b = array::map([i64:1], |x| x + i64:2); let c = a + i64:3; c }";

#[test]
fn probes_generate_and_reparse() {
    let (probes, noparse) = probes(BODY, 3);
    assert!(noparse == 0, "printer failed to round-trip {noparse} candidates");
    assert!(
        probes.iter().any(|p| p.kind == TmKind::LetExtract),
        "the map callback must yield a let-extract site"
    );
    assert!(probes.iter().any(|p| p.kind == TmKind::ParensWrap));
    for p in &probes {
        assert!(
            mutate::parse(&p.body).is_some(),
            "{}: candidate does not reparse: {}",
            p.id(),
            p.body
        );
    }
    let extract = probes.iter().find(|p| p.kind == TmKind::LetExtract).unwrap();
    assert!(extract.body.contains("tm__0"), "{}", extract.body);
}

/// A written type a parameter flows into decides it where a `let` of the
/// lambda stands.
#[test]
fn let_extract_leaves_a_parameter_a_written_type_decides() {
    for body in [
        "{ let y = array::map([1], |x| { let r: [i64, Error<`B>] = select 0 { 0 => 2, _ => x }; 1 }); y }",
        "{ let y = array::map([1], |x| -> [i64, Error<`B>] select 0 { 0 => 2, _ => x }); y }",
    ] {
        let (probes, _) = probes(body, 3);
        assert!(!probes.iter().any(|p| p.kind == TmKind::LetExtract), "{body}");
    }
}

/// The typed re-derivation annotates only what the lambda left
/// unannotated, one variable per open cell, and writes nothing for a
/// cell whose bound or lower bound a variable would drop.
#[test]
fn extract_typed_writes_the_call_types() {
    graphix_compiler::typ::bounds::scoped(|| {
        use graphix_compiler::typ::{FnArgKind, FnArgType, FnType};
        use netidx_value::Typ;
        let body = "{ let k = i64:1; g(k, |a, b: i64, c| a) }";
        let (probes, _) = probes(body, 8);
        let site = probes.iter().find(|p| p.kind == TmKind::LetExtract).unwrap().site;
        let arg = |n: &str, typ: Type| FnArgType {
            kind: FnArgKind::Positional { name: Some(ArcStr::from(n)) },
            typ,
        };
        let open = Type::TVar(TVar::empty_named(ArcStr::from("q")));
        let fn_of = |a: Type, c: Type| {
            let args =
                [arg("a", a), arg("b", Type::Primitive(Typ::String.into())), arg("c", c)];
            Type::Fn(graphix_compiler::TypArc::new(FnType {
                args: graphix_compiler::TypSlice::from_iter(args),
                ..FnType::default()
            }))
        };
        let f64_ = Type::Primitive(Typ::F64.into());
        let typed =
            extract_typed(body, site, |_| Some(fn_of(open.clone(), open.clone())));
        assert_eq!(
            typed.as_deref(),
            Some(
                "{ let k = 1; let tm__0 = |a: 'tm__0, b: i64, c: 'tm__0| a; g(k, tm__0) }"
            )
        );
        let other = Type::TVar(TVar::empty_named(ArcStr::from("q")));
        let typed = extract_typed(body, site, |_| Some(fn_of(f64_.clone(), other)));
        assert_eq!(
            typed.as_deref(),
            Some("{ let k = 1; let tm__0 = |a: f64, b: i64, c: 'tm__0| a; g(k, tm__0) }")
        );
        let bounded = TVar::empty_named(ArcStr::from("n"));
        bounded.add_cell_constraint(f64_.clone());
        let typed =
            extract_typed(body, site, |_| Some(fn_of(f64_.clone(), Type::TVar(bounded))));
        assert_eq!(typed, None);
        let short = Type::Fn(graphix_compiler::TypArc::new(FnType {
            args: graphix_compiler::TypSlice::from_iter([arg("a", f64_)]),
            ..FnType::default()
        }));
        assert_eq!(extract_typed(body, site, |_| Some(short)), None);
    });
}

/// A body of bare statements is probed as the block it compiles as.
#[test]
fn probes_a_statement_sequence() {
    let bare = "let a = [i64:1, i64:2];\nlet s = a[1..];\nprintln(\"[s]\")";
    let (probes, noparse) = probes(bare, 3);
    assert_eq!(noparse, 0);
    assert!(probes.iter().any(|p| p.kind == TmKind::ParensWrap), "no probes");
}

#[test]
fn inline_keeps_a_generic_value_out_of_a_projection() {
    let body = "{ let s = {f: |x| x}; let n = i64:1; let k = s.f; (k(n), k(\"s\")) }";
    let (probes, _) = probes(body, 64);
    assert!(
        probes.iter().all(|p| p.kind != TmKind::LetInline || p.body.contains("let s = ")),
        "inlined a generic holder into a field read"
    );
}

#[test]
fn probes_deterministic() {
    let (a, _) = probes(BODY, 3);
    let (b, _) = probes(BODY, 3);
    let a: Vec<_> = a.iter().map(|p| (p.id(), p.body.clone())).collect();
    let b: Vec<_> = b.iter().map(|p| (p.id(), p.body.clone())).collect();
    assert_eq!(a, b);
}

#[test]
fn inline_respects_shadowing() {
    // `a` is used twice — no inline site.
    let body = "{ let a = i64:1; let b = a + a; b + b }";
    let (probes, _) = probes(body, 8);
    assert!(
        probes.iter().all(|p| p.kind != TmKind::LetInline),
        "double use must not inline"
    );
}

#[test]
fn inline_does_not_capture() {
    // (body, the let whose one use sits where a name its value reads
    // is rebound)
    for (body, kept) in [
        (
            "{ let v6 = &f64:3.14; let v7 = [v6, v6]; let z = { let v6: f64 = f64:0.1; *(v7[0]$) }; z }",
            "let v7",
        ),
        (
            "{ let a = i64:1; let b = a + i64:1; let z = select i64:2 { a => b + a }; z }",
            "let b",
        ),
        (
            "{ let a = i64:1; let b = a + i64:1; let f = |a: i64| b + a; f(i64:3) }",
            "let b",
        ),
    ] {
        let (probes, _) = probes(body, 8);
        assert!(
            probes.iter().all(|p| p.kind != TmKind::LetInline || p.body.contains(kept)),
            "`{kept}` inlined into a scope that rebinds its reads: {body}"
        );
    }
}

#[test]
fn inline_keeps_a_raise_out_of_a_lambda() {
    for body in [
        "{ let h = |x: i64| -> i64 x; let w = error(`B)? + 1; let f = |x: i64| -> i64 x + w; (h, f) }",
        "{ let g = |x: i64| -> i64 x; let h = |x: i64| -> i64 x; let w = g(1) + 1; let f = |x: i64| -> i64 x + w; (h, f) }",
    ] {
        let (probes, _) = probes(body, 8);
        assert!(
            probes
                .iter()
                .all(|p| p.kind != TmKind::LetInline || p.body.contains("let w")),
            "inlined a raise into a lambda: {body}"
        );
    }
}

#[test]
fn inline_keeps_places_seq_bodies_and_binders() {
    // (body, the let that must stay: its use is a place root, its
    // value holds a catch or a dynamic module and its use sits in a
    // seq body, or a trait and its use sits in a lambda)
    for (body, kept) in [
        ("{ let a = [10, 20]; let r = &a[1]; let t = *r; t }", "let a"),
        ("{ let v = { catch(e) 1; (in0 %? in0)? }; let t = in0; seq t { v } }", "let v"),
        (
            "{ let v = { let s = mod m dynamic { sig { val k: i64 }; \
             source \"let k = 1\" }; select s { error as e => never(e), \
             null as _ => m::k } }; let t = in0; seq t { v } }",
            "let v",
        ),
        ("{ let x = { trait T { val v: fn(self) -> i64 }; 1 }; 2; |i| x }", "let x"),
    ] {
        let (probes, _) = probes(body, 8);
        assert!(
            probes.iter().all(|p| p.kind != TmKind::LetInline || p.body.contains(kept)),
            "`{kept}` inlined: {body}"
        );
    }
}

#[test]
fn block_wrap_keeps_place_roots() {
    let (probes, _) = probes("{ let a = [10, 20]; let r = &a[1]; *r }", 16);
    assert!(
        probes.iter().all(|p| p.kind != TmKind::BlockWrap || p.body.contains("&a[1]")),
        "a place root wrapped"
    );
}

#[test]
fn a_step_group_ending_in_a_let_is_no_value() {
    let (probes, _) = probes("{ let x = 1; seq { { 2; let r = 3 }; x } }", 16);
    assert!(
        probes.iter().all(|p| !p.body.contains("({ 2; let r = 3 })")),
        "a let-ending group wrapped"
    );
}

#[test]
fn never_moves_through_no_let() {
    let body =
        "{ let n = never(); let a = [((1, never()), 10), ((100, 4), 20)]; (a, n) }";
    let (probes, _) = probes(body, 16);
    for p in &probes {
        match p.kind {
            TmKind::BlockWrap => {
                assert!(!p.body.contains("tm__0 = never()"), "wrapped: {}", p.body)
            }
            TmKind::LetInline => {
                assert!(p.body.contains("let n = never()"), "inlined: {}", p.body)
            }
            _ => (),
        }
    }
    assert!(probes.iter().any(|p| p.kind == TmKind::BlockWrap), "other sites wrap");
}

fn bodies(body: &str, kind: TmKind) -> Vec<String> {
    let (probes, noparse) = probes(body, 8);
    assert_eq!(noparse, 0, "{body}");
    probes.into_iter().filter(|p| p.kind == kind).map(|p| p.body).collect()
}

#[test]
fn label_transforms() {
    let f = "let f = |#a: i64 = 3, #b: string, x: i64| -> i64 a + x";
    let permuted =
        bodies(&format!("{{ {f}; f(#a: 1, #b: \"s\", 2) }}"), TmKind::LabelPermute);
    assert!(
        permuted.iter().any(|b| b.contains("f(#b: \"s\", #a: 1, 2)")),
        "{permuted:?}"
    );
    let made = bodies(&format!("{{ {f}; f(#b: \"s\", 4) }}"), TmKind::DefaultMaterialize);
    assert!(made.iter().any(|b| b.contains("f(#a: 3, #b: \"s\", 4)")), "{made:?}");
    let elided =
        bodies(&format!("{{ {f}; f(#a: 3, #b: \"s\", 4) }}"), TmKind::DefaultElide);
    assert!(elided.iter().any(|b| b.contains("f(#b: \"s\", 4)")), "{elided:?}");
}

#[test]
fn defaults_move_only_where_they_mean_the_same() {
    // the default reads a name
    let reads = "{ let k = 3; let f = |#a: i64 = k, x: i64| -> i64 a + x; f(4) }";
    assert!(bodies(reads, TmKind::DefaultMaterialize).is_empty());
    // `f` is rebound after its definition
    let shadowed =
        "{ let f = |#a: i64 = 3, x: i64| -> i64 a + x; let f = |x: i64| -> i64 x; f(4) }";
    assert!(bodies(shadowed, TmKind::DefaultMaterialize).is_empty());
    // a lambda parameter named `f` hides only its own body's calls
    let nested = "{ let f = |#a: i64 = 3, x: i64| -> i64 a + x; \
                  let g = |f: i64| f + 1; let z = f(4); g(z) }";
    let made = bodies(nested, TmKind::DefaultMaterialize);
    assert!(made.iter().any(|b| b.contains("f(#a: 3, 4)")), "{made:?}");
    let hidden = "{ let f = |#a: i64 = 3, x: i64| -> i64 a + x; \
                  let g = |f: fn(x: i64) -> i64| f(4); g(|x| x) }";
    assert!(bodies(hidden, TmKind::DefaultMaterialize).is_empty());
    // `f` is mutable and written: it may hold a function that takes no `#a`
    let written = "{ let mut f = |#a: i64 = 3, x: i64| -> i64 a + x; f <- once; f(4) }";
    assert!(bodies(written, TmKind::DefaultMaterialize).is_empty());
}

#[test]
fn inline_keeps_a_function_judged_at_its_calls() {
    let body = "{ let f = |v| select v { `Red => true, _ => false }; \
                let a = [1, 2]; array::map(a, f) }";
    let (probes, _) = probes(body, 8);
    assert!(probes.iter().any(|p| p.kind == TmKind::LetInline), "{body}");
    assert!(
        probes.iter().all(|p| p.kind != TmKind::LetInline || p.body.contains("let f")),
        "inlined a function whose select its calls judge: {body}"
    );
}

#[test]
fn inline_keeps_the_value_whole() {
    // `~` binds loosest: unparenthesized, `.. - v1` with `v1 = in0 ~ e`
    // prints as `(.. - in0) ~ e`, another program
    let body = "{ let v0 = in0 ~ i64:1; let v1 = in0 ~ (i64:7 * v0); (v0 - v0) - v1 }";
    let (probes, noparse) = probes(body, 8);
    assert_eq!(noparse, 0);
    let inlined: Vec<_> = probes.iter().filter(|p| p.kind == TmKind::LetInline).collect();
    assert!(!inlined.is_empty(), "v1 has one use");
    for p in inlined {
        let back = mutate::parse(&p.body).expect("a probe parses");
        assert_eq!(back.to_string(), p.body, "a probe reads back as printed");
    }
    let bodies: Vec<&str> = probes.iter().map(|p| p.body.as_str()).collect();
    assert!(bodies.iter().any(|b| b.contains("- (in0 ~")), "{bodies:?}");
}

#[test]
fn guard_refs_are_dependencies() {
    // `m`'s only use is inside a select guard: a dependency for
    // stmt-permute and a single use for let-inline
    let body = "{ let m = i64:1; let rec f = |n: i64| -> i64 \
                select n { i64:0 if m == i64:0 => i64:1, i64:0 => i64:2, _ => f(n - i64:1) }; \
                f(i64:2) }";
    let (probes, _) = probes(body, 8);
    assert!(
        probes.iter().all(|p| p.kind != TmKind::StmtPermute || p.site != 0),
        "must not swap a def past a guard-only use"
    );
    let inlined: Vec<_> =
        probes.iter().filter(|p| p.kind == TmKind::LetInline && p.site == 0).collect();
    assert_eq!(inlined.len(), 1, "one inline of the guard use");
    assert!(
        inlined[0].body.contains("(1) == 0") && !inlined[0].body.contains("let m"),
        "the guard use takes the value: {}",
        inlined[0].body
    );
}

#[test]
fn the_block_value_stays_last() {
    let (probes, _) = probes("{ let a = i64:1; let b = i64:2; i64:42 }", 8);
    let swaps: Vec<_> =
        probes.iter().filter(|p| p.kind == TmKind::StmtPermute).map(|p| p.site).collect();
    assert_eq!(swaps, [0], "only the two lets swap");
}

#[test]
fn a_dynamic_module_binds_its_name() {
    // `let v = mod m dynamic { .. }` binds `m` for the statements after
    // it (sep29b)
    let body = "{ let src = \"let f = |x: i64| -> i64 x\"; \
                let v = mod m dynamic { sig { use core; val f: fn(x: i64) -> i64 }; source src }; \
                let r = m::f(i64:1); r }";
    let (probes, _) = probes(body, 8);
    assert!(
        probes.iter().all(|p| p.kind != TmKind::StmtPermute || p.site != 1),
        "must not move a use of `m` above its module"
    );
}

#[test]
fn stmt_permute_swaps_open_readers_and_connects_safely() {
    let readers = "{ let x = json::read(\"1\")$; let a: i64 = x; let b: [i64, string] = x; (a, b) }";
    let (ps, _) = probes(readers, 8);
    assert!(
        ps.iter().any(|p| p.kind == TmKind::StmtPermute && p.site == 1),
        "independent readers of an open let should permute"
    );

    let conn = "{ let mut z = never(); let r = z; z <- 1; r }";
    let (ps, _) = probes(conn, 8);
    assert!(
        ps.iter().any(|p| p.kind == TmKind::StmtPermute && p.site == 1),
        "connect should permute past a statement that does not bind or write its target"
    );
    assert!(
        ps.iter().all(|p| p.kind != TmKind::StmtPermute || p.site != 0),
        "connect must not move above its own let"
    );

    let two_writes = "{ let mut z = never(); z <- 1; z <- 2; z }";
    let (ps, _) = probes(two_writes, 8);
    assert!(
        ps.iter().all(|p| p.kind != TmKind::StmtPermute || p.site != 1),
        "two connects writing the same target must not permute"
    );
}

#[test]
fn extract_skips_param_type_reads() {
    for body in [
        "{ let k = i64:0; array::map([k], |x| select x { i64 as n => n, _ => i64:0 }) }",
        "{ let k = u8:1; array::filter([(\"k\", k)], |kv| str::len(kv.0) > i64:1) }",
        "{ let k = i64:1; array::map([{a: k}], |r| (r).a) }",
        "{ let k = u8:1; array::map([{n: k, y: k}], |r| { r with y: k }) }",
        "{ let k = u8:1; array::fold([true], k, |acc, x| select (acc %? acc) { error as _ => acc, u8 as n => n }) }",
        "{ let k = 1; array::map([((1, 2), k)], |(pt, n)| pt.0 + n) }",
        "{ let k = i64:2; array::map([|n: i64| n + k], |g| g(2)) }",
        "{ let k = i64:1; let c = &k; array::map([c], |r| *r + 1) }",
        "{ let k: [i64, null] = 1; array::map([k], |x| x$ + 1) }",
        "{ let k: [bool, null] = false; array::filter([k], |x| { catch(e) false; x? }) }",
        "{ let k = i64:1; array::flat_map([k], |v| [|x| x?]) }",
        "{ let k = i64:1; array::map([k], |v| |r| r.a) }",
    ] {
        let (probes, _) = probes(body, 8);
        assert!(
            probes.iter().all(|p| p.kind != TmKind::LetExtract),
            "the callback reads its parameter's type: {body}"
        );
    }
    let (probes, _) =
        probes("{ let k = i64:1; array::map([k], |x: i64| select x { n => n }) }", 8);
    assert!(
        probes.iter().any(|p| p.kind == TmKind::LetExtract),
        "an annotated parameter is extractable"
    );
}

#[test]
fn extract_does_not_cross_scopes() {
    for body in [
        // the callback lambda sits inside another lambda's body
        "{ let f = |y: i64| array::map([i64:1], |x| x + y); f(i64:1) }",
    ] {
        let (probes, _) = probes(body, 8);
        assert!(
            probes.iter().all(|p| p.kind != TmKind::LetExtract),
            "must not extract out of the callback's scope: {body}"
        );
    }
}

#[test]
fn block_wrap_skips_parenthesized_connect() {
    let body = "{ let mut a = 0; ((a <- 1)); a }";
    let (probes, noparse) = probes(body, 16);
    assert_eq!(noparse, 0);
    for p in &probes {
        if p.kind == TmKind::BlockWrap {
            assert!(!p.body.contains("tm__0 = (a <- 1)"), "wrapped connect: {}", p.body);
            assert!(!p.body.contains("tm__0 = a <- 1"), "wrapped connect: {}", p.body);
        }
    }
}

#[test]
fn default_materialize_skips_leaking_defaults() {
    let body = r#"{ let f = |#d = mod m dynamic { sig { val x: i64 }; source "let x = 1" }, y: i64| d; f(0) }"#;
    assert!(bodies(body, TmKind::DefaultMaterialize).is_empty());
}

#[test]
fn stmt_permute_and_let_inline_respect_use_and_dynamic_sig_use() {
    let dyn_sig = r#"{ let g = |x: i64| x + 1; let h = |y: i64| { let _ = mod m dynamic { sig { use super::g; val v: i64 }; source "let v = g(2)" }; y }; (g(1), h(2)) }"#;
    assert!(
        bodies(dyn_sig, TmKind::StmtPermute).is_empty(),
        "stmt-permute must not swap past dynamic module sig `use super::g`"
    );
    assert!(
        bodies(dyn_sig, TmKind::LetInline).iter().all(|b| b.contains("let g =")),
        "let-inline must not delete `g` when imported by dynamic module sig"
    );
    let dyn_glob = r#"{ let g = |x: i64| x + 1; let h = |y: i64| { let _ = mod m dynamic { sig { use super::*; val v: i64 }; source "let v = g(2)" }; y }; (g(1), h(2)) }"#;
    assert!(
        bodies(dyn_glob, TmKind::StmtPermute).is_empty(),
        "stmt-permute must not swap past dynamic module sig glob `use super::*`"
    );
    assert!(
        bodies(dyn_glob, TmKind::LetInline).iter().all(|b| b.contains("let g =")),
        "let-inline must not delete `g` when dynamic module sig has glob `use`"
    );
}

#[test]
fn await_and_seq_declarations_respected() {
    let aw = "{ let v = 1 + 2; seq { await(v) } }";
    assert!(
        bodies(aw, TmKind::BlockWrap).iter().all(|b| !b.contains("await({ let tm__0 =")),
        "block-wrap must not wrap await's variable ref"
    );
    assert!(
        bodies(aw, TmKind::LetInline).iter().all(|b| b.contains("let v =")),
        "let-inline must not inline a non-ref into await(v)"
    );
    let decl = "{ let x = { type T = i64; 1 }; seq { x + 1 } }";
    assert!(
        bodies(decl, TmKind::LetInline).iter().all(|b| b.contains("let x =")),
        "let-inline must not inline a declaration into seq"
    );
    let on_decl = "{ let t = 1; let x = { type T = i64; 1 }; on t { x + 1 } }";
    let (on_probes, _) = probes(on_decl, 8);
    assert!(
        on_probes
            .iter()
            .all(|p| p.kind != TmKind::LetInline || p.body.contains("let x =")),
        "let-inline must not inline a declaration into on"
    );
}

#[test]
fn let_inline_skips_direct_lambdas() {
    let explicit_tv = "{ let f = 'a: Any |x: 'a| x; let v = 1; f(v) }";
    assert!(
        bodies(explicit_tv, TmKind::LetInline).iter().all(|b| b.contains("let f =")),
        "let-inline must not inline a lambda with explicit type variable constraints"
    );
    let param_tv = "{ let f = |x: 'a| x; let v = 1; f(v) }";
    assert!(
        bodies(param_tv, TmKind::LetInline).iter().all(|b| b.contains("let f =")),
        "let-inline must not inline a lambda with explicit parameter type variable"
    );
    let concrete_lam = "{ let f = |v5: i64| select v5 { 0 => true, _ => false }; let v6 = select f(1) { bool as n => n }; let v12 = 'c: Any |g: fn(x: 'c) -> 'c| select v6 { true => g, false => null }; v12 }";
    assert!(
        bodies(concrete_lam, TmKind::LetInline).iter().all(|b| b.contains("let f =")),
        "let-inline must not turn a closed named let lambda into an unclosed inline lambda"
    );
}

#[test]
fn block_wrap_skips_direct_definition_aliases() {
    let inv_opt = r#"{
        type InvOpt<'a> = fn(?#d: 'a, x: i64) -> i64;
        let v1: InvOpt<i64> = |#d: i64 = 2, x: i64| d + x;
        let v2: InvOpt<i64> = v1;
        v2(0)
    }"#;
    assert!(
        bodies(inv_opt, TmKind::BlockWrap)
            .iter()
            .all(|b| !b.contains("let v2: InvOpt<i64> = {")),
        "block-wrap must not wrap direct definition alias RHS `let v2: InvOpt<i64> = v1`"
    );

    let poly_alias = r#"{
        let f = |x| x;
        let g = f;
        (g(1) + 1, str::len(g("a")))
    }"#;
    assert!(
        bodies(poly_alias, TmKind::BlockWrap).iter().all(|b| !b.contains("let g = {")),
        "block-wrap must not wrap direct generic alias RHS `let g = f`"
    );

    let sampled_alias = r#"{
        let c = 0;
        let f = |x| x;
        let g = c ~ f;
        (g(1) + 1, str::len(g("a")))
    }"#;
    assert!(
        bodies(sampled_alias, TmKind::BlockWrap)
            .iter()
            .all(|b| !b.contains("let tm__0 = c ~ f") && !b.contains("c ~ {")),
        "block-wrap must not wrap direct definition sample spine `let g = c ~ f`"
    );
}

#[test]
fn let_mut_skipped_by_inline_and_preserved_by_transforms() {
    let body = "{ let mut a = i64:1; let b = i64:2; a + b }";
    let (ps, noparse) = probes(body, 16);
    assert_eq!(noparse, 0);
    assert!(
        ps.iter().all(|p| p.kind != TmKind::LetInline || p.body.contains("let mut a")),
        "let-inline must not inline a `let mut` binding"
    );
    assert!(
        ps.iter().any(|p| p.kind == TmKind::StmtPermute && p.body.contains("let mut a")),
        "stmt-permute must preserve `let mut`"
    );
    assert!(
        ps.iter().all(|p| p.body.contains("let mut a")),
        "every transform must keep `let mut a` mutable"
    );
    let paren_ref = mutate::parse("{ let mut v = 1; let r = &mut (v); *r <- 2; v == 3 }")
        .expect("parses");
    let graphix_compiler::expr::ExprKind::Block { exprs } = &paren_ref.kind else {
        panic!("block");
    };
    assert!(crate::mustreject::writes(exprs, "v"), "writes() must look through parens");
    let place_ref =
        mutate::parse("{ let mut s = { f: 1 }; let r = &mut s.f; *r <- 2; s.f }")
            .expect("parses");
    let graphix_compiler::expr::ExprKind::Block { exprs } = &place_ref.kind else {
        panic!("block");
    };
    assert!(crate::mustreject::writes(exprs, "s"), "writes() must peel place roots");
}

#[test]
fn let_extract_skips_wrapped_and_aliased_param_type_reads() {
    for body in [
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| (x); tm_g(0) }; tm_f(0) }$) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let y = x; y$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| { let y = s; |x: i64| y$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let tm_f = |tm_a: i64| x; tm_f(0) }.a) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| *({ let tm_f = |tm_a: i64| x; tm_f(0) })) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let g = |q: i64| x; g(0)$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let t = (x, 1); t.0$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let t = {v: x}; t.v$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let t = [x]; t[0]$$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let g = |q: i64| (q, x); g(0).1$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let t = (x, 1); let u = t.0; u$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let (u, _) = (x, 1); u$ }) }"#,
    ] {
        let (ps, noparse) = probes(body, 16);
        assert_eq!(noparse, 0, "{body}");
        assert!(
            ps.iter().all(|p| p.kind != TmKind::LetExtract),
            "let-extract must skip callback reading wrapped/aliased untyped param: {body}"
        );
    }
    for extractable in [
        r#"{ let a = ["a"]; array::map(a, |x| |x: [i64, null]| x$) }"#,
        r#"{ let a = [1]; array::map(a, |x| { let t = (x, 1); t.0 + 1 }) }"#,
        r#"{ let a = [1]; array::map(a, |x| { let g = |q: i64| x; g(0) + 1 }) }"#,
    ] {
        let (ps, noparse) = probes(extractable, 16);
        assert_eq!(noparse, 0, "{extractable}");
        assert!(
            ps.iter().any(|p| p.kind == TmKind::LetExtract),
            "callback stays extractable: {extractable}"
        );
    }
}
