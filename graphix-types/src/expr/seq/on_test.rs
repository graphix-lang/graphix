use super::*;
use crate::{
    PrintFlag,
    expr::{Origin, parser::parse_one},
    typ::Type,
};

fn lowered(src: &str) -> String {
    let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
    let l = desugar(
        &Parts {
            spec: &e,
            trigger: match &e.kind {
                ExprKind::Seq(s) => s.trigger.as_ref(),
                _ => panic!("{src} is no on block"),
            },
            abort: None,
            flush: None,
            body: match &e.kind {
                ExprKind::Seq(s) => &s.body,
                _ => unreachable!(),
            },
        },
        &Env::default(),
        &ModPath::root(),
    )
    .unwrap_or_else(|e| panic!("{src}: {e:#}"));
    // the clock and the fired constants without the block's id
    let clock = format_compact!("{CLOCK}{}", e.id.inner());
    let fired = format_compact!("{FIRED}{}", e.id.inner());
    crate::format_with_flags(PrintFlag::Lowered, || l.to_string())
        .replace(clock.as_str(), CLOCK)
        .replace(fired.as_str(), FIRED)
}

fn refused(src: &str) -> String {
    let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
    let err =
        crate::expr::seq::desugar(&e, &Env::default(), &ModPath::root()).expect_err(src);
    format!("{err:#}")
}

/// A connect, a `let`, a select's scrutinee and a block that read no
/// variable are fired by the event, each as a cell ahead of the body.
#[test]
fn what_reads_no_variable_is_fired_by_the_event() {
    let l = lowered("on k { x <- 0; let n = 5; select true { _ => y <- n }; `Stop }");
    assert!(
        l.starts_with(
            "{ let #onk = k; let #onc_0 = #onk ~! 0; let #onc_1 = #onk ~! 5; \
                 let #onc_2 = #onk ~! true; let #onc_3 = #onk ~! `Stop; x <- #onc_0; \
                 let n = #onc_1; select #onc_2 { _ => y <- n }; #onc_3 }"
        ),
        "{l}"
    );
}

/// A constant in an arm is a cell ahead of the body too, so it stands
/// in an arm that wakes between two events, as a read does.
#[test]
fn a_constant_in_an_arm_is_a_cell_ahead_of_the_body() {
    let l = lowered(
        "on k { select live(y) { 4 => { let s = 7; a <- f(s, 8) }, _ => a <- 9 } }",
    );
    assert!(l.contains("let #onc_0 = #onk ~! 7; let #onc_1 = #onk ~! 8;"), "{l}");
    assert!(l.contains("let #onc_2 = #onk ~! 9;"), "{l}");
    assert!(
        l.ends_with(
            "select y { 4 => { let s = #onc_0; a <- f(s, #onc_1) }, _ => a <- #onc_2 } }"
        ),
        "{l}"
    );
}

/// Calls, local-binding references, and nested declarations stay in place
/// rather than hoisting ahead of the body; pure constants still hoist.
#[test]
fn what_names_a_binding_of_the_block_is_fired_where_it_is_written() {
    let l = lowered("on k { let z = || 5; a <- f(z(), k); b <- z(); c <- g(); d <- 7 }");
    assert!(l.contains("let #onc_0 = #onk ~! 7;"), "{l}");
    assert!(!l.contains("#onc_1"), "{l}");
    assert!(l.contains("a <- f(#onk ~! z(), k)"), "{l}");
    assert!(l.contains("b <- #onk ~! z()"), "{l}");
    assert!(l.contains("c <- #onk ~! g()"), "{l}");
    assert!(l.ends_with("d <- #onc_0 }"), "{l}");
    // declarations inside an on block outside lambdas are refused; inside a lambda they are allowed
    let e =
        refused("on k { select k { 1 => { use m; a <- (1, |y| h(y)) }, _ => a <- 2 } }");
    assert!(e.contains("a declaration is not allowed inside an on block"), "{e}");
}

/// Side-effecting calls, raising `?`, failing ops, casts, indexing, and
/// `&mut` cells inside arms stay inline instead of hoisting to `#onc_N`.
#[test]
fn fallible_and_stateful_expressions_are_not_hoisted_out_of_arms() {
    let l = lowered(
        r#"on k {
                select flag {
                    true => {
                        let a = boom();
                        let b = cast<i64>("bad")?;
                        let c = [1][5]?;
                        let d = 1 / 0;
                        let r = &mut 0;
                        out <- a + b + c + d + *r
                    },
                    false => out <- 42
                }
            }"#,
    );
    assert!(l.contains("let #onc_0 = #onk ~! 42;"), "{l}");
    assert!(!l.contains("#onc_1"), "only pure constant 42 may hoist: {l}");
    assert!(l.contains("let a = #onk ~! boom()"), "{l}");
    assert!(l.contains(r#"let b = #onk ~! cast<i64>("bad")?"#), "{l}");
    assert!(l.contains("let c = #onk ~! [1][5]?"), "{l}");
    assert!(l.contains("let d = #onk ~! 1 / 0"), "{l}");
    assert!(l.contains("let r = #onk ~! &mut 0"), "{l}");
    let l = lowered(
        "on k { select live(y) { 1 => a <- 5 % 3, 2 => a <- 10 / 2, \
             3 => a <- 10 % -3, 4 => a <- 1 / -1, _ => a <- 1 % 0 } }",
    );
    assert!(l.contains("let #onc_0 = #onk ~! 5 % 3;"), "{l}");
    assert!(l.contains("let #onc_1 = #onk ~! 10 / 2;"), "{l}");
    assert!(l.contains("let #onc_2 = #onk ~! 10 % -3;"), "{l}");
    assert!(!l.contains("#onc_3"), "fallible div/mod must stay inline: {l}");
    assert!(l.contains("a <- #onk ~! 1 / -1"), "{l}");
    assert!(l.contains("a <- #onk ~! 1 % 0"), "{l}");
}

/// A call none of whose arguments fires is issued by the event: each
/// argument is, as a cell ahead of the body, and its result needs no
/// second sample.
#[test]
fn a_call_over_constants_is_issued_by_the_event() {
    let l = lowered("on k { x <- f(1, \"a\"); g(x) }");
    assert!(l.contains("let #onc_0 = #onk ~! 1; let #onc_1 = #onk ~! \"a\";"), "{l}");
    assert!(l.contains("x <- f(#onc_0, #onc_1)"), "{l}");
    assert!(l.ends_with("g(x) }"), "{l}");
}

/// A constant a call takes beside an argument that fires is the
/// event's too: which argument is written as a literal changes nothing
/// a callee can see. A function an argument is stands.
#[test]
fn a_constant_beside_an_argument_that_fires_is_fired_too() {
    let l = lowered("on k { f(x, 1, |y| y) }");
    assert!(l.contains("let #onc_0 = #onk ~! 1;"), "{l}");
    assert!(l.ends_with("f(x, #onc_0, |y| y) }"), "{l}");
    let l = lowered("on k { f(|y| y) }");
    assert!(l.ends_with("f(#onk ~! |y| y) }"), "{l}");
}

/// A function is a value the event does not fire, and its body is its
/// own; a nested block of either kind is its own too.
#[test]
fn a_function_and_a_nested_block_are_left_alone() {
    let l =
        lowered("on k { let f = |x| x + 1; seq t { a <- 1 }; on j { b <- 2 }; f(3) }");
    assert!(l.contains("let f = |x| x + 1"), "{l}");
    assert!(l.contains("seq t { a <- 1 }"), "{l}");
    assert!(l.contains("on j { b <- 2 }"), "{l}");
    assert!(l.contains("let #onc_0 = #onk ~! 3;"), "{l}");
    assert!(l.ends_with("f(#onc_0) }"), "{l}");
}

/// `on let` latches the event's value at the event, and `live` is stripped.
#[test]
fn the_event_is_named_and_live_is_stripped() {
    let l = lowered("on let (a, b) = e { x <- a; y <- live(b) }");
    assert!(
        l.starts_with("{ let #onk = e; let (a, b) = #onk ~! #onk; x <- a; y <- b }"),
        "{l}"
    );
}

#[test]
fn a_catch_in_the_block_is_refused() {
    let e = refused("on k { catch(e) x <- e; f(k)? }");
    assert!(e.contains("catch is not allowed inside an on block"), "{e}");
}

#[test]
fn glob_use_keeps_unrelated_samples_in_on_block() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    env.bind_variable(&root, "step", Type::Bottom, Default::default(), ori.clone());
    let m = ModPath::from(["m"]);
    env.lexical.modules.insert_cow(m.clone());
    env.bind_variable(&m, "len", Type::Bottom, Default::default(), ori);
    // Bare declaration inside `on` outside a lambda is refused.
    let bare = parse_one("on k { let v = { use m::*; step }; out <- v }").unwrap();
    let err = crate::expr::seq::desugar(&bare, &env, &root).unwrap_err();
    assert!(
        format!("{err:#}").contains("a declaration is not allowed inside an on block"),
        "{err:#}"
    );
    // Inside a lambda, `use m::*;` keeps unrelated sampled reads intact.
    let e = parse_one("on k { let f = || { use m::*; step }; out <- f() }").unwrap();
    let lowered = crate::expr::seq::desugar(&e, &env, &root).unwrap();
    let text = crate::format_with_flags(PrintFlag::Lowered, || lowered.to_string());
    let sample = format_compact!("{SAMPLE}{}_0_step", e.id.inner());
    assert!(text.contains(&format!("use m::*; {sample}")), "{text}");
}

#[test]
fn on_refuses_all_declarations_outside_lambdas() {
    for src in [
        "on k { use m::x; x }",
        "on k { type T = i64; 1 }",
        "on k { trait Foo { val g: fn(self) -> i64 }; 1 }",
        "on k { impl Foo for i64 {}; 1 }",
        "on k { select k { 1 => { type W = Abstract<i64>; 1 }, _ => 0 } }",
    ] {
        let err = refused(src);
        assert!(
            err.contains("a declaration is not allowed inside an on block"),
            "{src}: {err}"
        );
    }
}

#[test]
fn on_clocks_any_fn_ref_and_preserves_byref_places() {
    // x-on-fresh-04: constant arms of `any` are clocked
    let l = lowered("on k { out <- any(late, 0) }");
    assert!(l.contains("let #onc_0 = #onk ~! 0;"), "{l}");
    assert!(l.contains("out <- any(late, #onc_0)"), "{l}");
    // x-on-fresh-03: lambda literals, local standing lambdas, and &place are clocked
    let l = lowered("on k { lit <- |x: i64| x + 1; cur <- &b }");
    assert!(l.contains("let #onc_0 = #onk ~! |x: i64| x + 1;"), "{l}");
    assert!(l.contains("lit <- #onc_0"), "{l}");
    assert!(l.contains("cur <- #onk ~! &b"), "{l}");
    let l = lowered("on k { let f = |x: i64| x + 1; bump(f); cb <- f }");
    assert!(l.contains("let f = |x: i64| x + 1;"), "{l}");
    assert!(l.contains("bump(#onk ~! f)"), "{l}");
    assert!(l.contains("cb <- #onk ~! f"), "{l}");
    // x-check-build-02: ByRef place roots through deref are NOT rewritten to #ond value copies
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    env.bind_variable(&root, "r", Type::Bottom, Default::default(), ori);
    let e = parse_one("on k { let s = &mut (*r)[0]; *s <- 5; 0 }").unwrap();
    let l = crate::expr::seq::desugar(&e, &env, &root).unwrap();
    let text = crate::format_with_flags(PrintFlag::Lowered, || l.to_string());
    assert!(!text.contains("#ond"), "ByRef place must not hoist *r to #ond: {text}");
    assert!(text.contains("&mut (*#ons"), "{text}");
}

#[test]
fn bare_trigger_variable_is_sampled_when_bound_in_env() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    env.bind_variable(&root, "k", Type::Bottom, Default::default(), ori);
    let e = parse_one("on k { k }").unwrap();
    let l = crate::expr::seq::desugar(&e, &env, &root).unwrap();
    let clock = format_compact!("{CLOCK}{}", e.id.inner());
    let sample = format_compact!("{SAMPLE}{}_0_k", e.id.inner());
    let text = crate::format_with_flags(PrintFlag::Lowered, || l.to_string());
    assert!(text.contains(&format!("let {sample} = {clock} ~! k")), "{text}");
}

fn has_attr(e: &Expr, name: &str) -> bool {
    e.dec.as_ref().is_some_and(|d| d.attrs.iter().any(|a| a.name == name))
}

fn count_attr(e: &Expr, name: &str) -> usize {
    let mut n = 0;
    e.fold((), &mut |(), x| {
        if has_attr(x, name) {
            n += 1;
        }
    });
    n
}

#[test]
fn on_block_and_lambda_derefs_mark_uniformly_in_place() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    env.bind_variable(&root, "r", Type::Bottom, Default::default(), ori.clone());
    env.bind_variable(&root, "fields", Type::Bottom, Default::default(), ori);

    let desugar_in = |src: &str| {
        let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let l = crate::expr::seq::desugar(&e, &env, &root)
            .unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let clock = format_compact!("{CLOCK}{}", e.id.inner());
        let pulse = format_compact!("{PULSE}{}", e.id.inner());
        let text = crate::format_with_flags(PrintFlag::Lowered, || l.to_string())
            .replace(clock.as_str(), CLOCK)
            .replace(pulse.as_str(), PULSE);
        (l, text)
    };

    // Every callback spelling and escaping lambda receives identical ON_BLOCK
    // and ON_DEREF markers; internal `#`-prefixed attrs never leak into printed text.
    // The event pulse is there wherever the block makes a call, which may run one.
    for (src, pulses) in [
        ("on k { saved <- array::map(fields, |f| *f) }", 1),
        ("on k { saved <- Collection::map(fields, |f| *f) }", 1),
        ("on k { saved <- inferred(|f| *f, r) }", 1),
        ("on k { saved <- label(#f: |f| *f, r) }", 1),
        ("on k { saved <- (h.typed)(|f| *f, r) }", 1),
        ("on k { cb <- |f| *f }", 0),
    ] {
        let (l, text) = desugar_in(src);
        assert!(has_attr(&l, &ON_BLOCK), "{src}: missing ON_BLOCK");
        assert_eq!(count_attr(&l, &ON_DEREF), 1, "{src}: expected 1 ON_DEREF");
        assert_eq!(
            count_attr(&l, &ON_EVENT_DEREF),
            0,
            "{src}: unexpected ON_EVENT_DEREF"
        );
        assert_eq!(count_attr(&l, &ON_CLOCK), pulses, "{src}: {text}");
        assert!(
            !text.contains("#on-block")
                && !text.contains("#on-clock")
                && !text.contains("#on-deref")
                && !text.contains("#on-event-deref"),
            "{text}"
        );
        assert!(!text.contains("#onk ~! *"), "{src}: {text}");
    }

    // Parameter-independent local-alias derefs (`let q = &v; *q`, `let q = r; *q`)
    // receive ON_EVENT_DEREF and emit the `#onh = #onk ~! null` pulse marked ON_CLOCK.
    for src in [
        "on k { a <- array::fold([1], 0, |acc, _| { let q = r; acc + *q }) }",
        "on k { let f = || { let q = &r; *q }; f() }",
        "on k { let f = |p| { let g = |x| { let p = &r; *p + x }; g(1) }; f(r) }",
    ] {
        let (l, text) = desugar_in(src);
        assert_eq!(count_attr(&l, &ON_DEREF), 0, "{src}: {text}");
        assert_eq!(count_attr(&l, &ON_EVENT_DEREF), 1, "{src}: {text}");
        assert_eq!(count_attr(&l, &ON_CLOCK), 1, "{src}: {text}");
        assert!(text.contains("let #onh = #onk ~! null;"), "{src}: {text}");
    }

    // A deref in a select arm or a guard is read where the lambda binds its
    // reference, never outside the lambda that makes it, so a closure that
    // escapes reads as it is called.
    for (src, body) in [
        (
            "on k { array::map([r], |p| select live(show) { true => *p, false => 0 }) }",
            "|p| { let #onp_0_p = *p; select show { true => #onp_0_p, false => 0 } }",
        ),
        (
            "on k { array::map([r], |p| select p.ok { true => *(p.r), false => -1 }) }",
            "|p| { let #onp_0_p = *(p.r); select p.ok { true => #onp_0_p, false => -1 } }",
        ),
        (
            "on k { array::map([r], |p| select live(n) { s if s > *p => 1, _ => 0 }) }",
            "|p| { let #onp_0_p = *p; select n { s if s > #onp_0_p => 1, _ => 0 } }",
        ),
        (
            "on k { array::map([r], |o| select o { `Some(p) => select live(show) { true => \
             *p, false => 0 }, `None => 0 }) }",
            "|o| select o { `Some(p) => { let #onp_0_p = *p; select show { true => #onp_0_p, \
             false => 0 } }, `None => 0 }",
        ),
        (
            "on k { array::map([r], |o| select o { `Some(p) if (select live(show) { true => *p \
             > 5, false => false }) => select live(show) { true => *p, false => 0 }, _ => 0 }) }",
            "`Some(p) if { let #onp_0_p = *p; (select show { true => #onp_0_p > 5, false => \
             false }) } => { let #onp_1_p = *p; select show { true => #onp_1_p, false => 0 } }",
        ),
        (
            "on k { let f = |p| |x| select live(show) { true => *p + x, false => 0 }; cb <- \
             f(r) }",
            "|p| |x| { let #onp_0_p = *p; select show { true => #onp_0_p + x, false => 0 } }",
        ),
        (
            "on k { let f = |p| { let q = p; select live(show) { true => *q, false => 0 } }; \
             f(r) }",
            "|p| { let q = p; let #onp_0_q = *q; select show { true => #onp_0_q, false => 0 } }",
        ),
        (
            "on k { array::map([r], |p| select live(show) { true => **p, false => 0 }) }",
            "|p| { let #onp_0_p = *p; let #onp_1_p = *#onp_0_p; select show { true => \
             #onp_1_p, false => 0 } }",
        ),
    ] {
        let (_, text) = desugar_in(src);
        let id = text.split("#onp").nth(1).and_then(|t| t.split('_').next());
        let id = id.unwrap_or_else(|| panic!("{src}: {text}")).to_string();
        let text = text.replace(&format!("#onp{id}"), "#onp");
        let text = text.split_whitespace().collect::<Vec<_>>().join(" ");
        assert!(text.contains(body), "{src}: {text}");
    }

    // A deref with no arm between it and its reference, and one whose operand can
    // fail, stay in place.
    for src in [
        "on k { let f = |p| |x| *p + x; cb <- f(r) }",
        "on k { array::map([r], |opt| select opt { `Some(p) => *p, `None => 0 }) }",
        "on k { array::map([r], |arr| select live(show) { true => *(arr[0]$), false => 0 }) }",
    ] {
        let (l, text) = desugar_in(src);
        assert_eq!(count_attr(&l, &ON_DEREF), 1, "{src}: {text}");
        assert!(!text.contains("#onp"), "{src}: must not hoist: {text}");
    }

    // Mixed captured-collection + parameter index derefs (`*(fields[i]$)`)
    // depend on the lambda's parameter, so they receive ON_DEREF rather than
    // `#onk ~!`; purely captured block-local derefs keep `#onk ~!`.
    let (l, text) = desugar_in("on k { array::map([0], |i| *(fields[i]$)) }");
    assert_eq!(count_attr(&l, &ON_DEREF), 1, "{text}");
    assert!(!text.contains("#onk ~! *"), "{text}");

    let (l, text) = desugar_in("on k { let loc = fields[0]$; cb <- |u| u ~ *loc }");
    assert_eq!(count_attr(&l, &ON_DEREF), 0, "{text}");
    assert_eq!(count_attr(&l, &ON_EVENT_DEREF), 0, "{text}");
    assert!(text.contains("#onk ~! *loc"), "{text}");

    // `live(*p)` and `&mut (*p)[0]` place roots are never marked ON_DEREF / ON_EVENT_DEREF.
    for src in [
        "on k { array::map([r], |p| live(*p)) }",
        "on k { array::map([r], |p| { let s = &mut (*p)[0]; *s <- 5; 0 }) }",
    ] {
        let (l, text) = desugar_in(src);
        assert_eq!(count_attr(&l, &ON_DEREF), 0, "{src}: {text}");
        assert_eq!(count_attr(&l, &ON_EVENT_DEREF), 0, "{src}: {text}");
    }
}
