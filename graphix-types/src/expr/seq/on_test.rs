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

#[test]
fn called_vs_escaping_lambda_derefs_in_on() {
    use crate::{
        expr::parser::parse_type,
        typ::{AbstractId, FnArgKind, FnArgType, FnType, TypArc, TypSlice},
    };
    let mut env = Env::default();
    let root = ModPath::root();
    let array_mod = ModPath::from(["array"]);
    env.lexical.modules.insert_cow(array_mod.clone());
    let ori = Arc::new(Origin::default());
    let bind = |env: &mut Env, scope: &ModPath, name: &str, ty: Type| {
        env.bind_variable(scope, name, ty, Default::default(), ori.clone());
    };
    bind(
        &mut env,
        &array_mod,
        "map",
        parse_type("fn(Array<'a>, fn('a) -> 'b) -> Array<'b>").unwrap(),
    );
    bind(
        &mut env,
        &array_mod,
        "fold",
        parse_type("fn(Array<'a>, 'b, fn('b, 'a) -> 'b) -> 'b").unwrap(),
    );
    bind(&mut env, &root, "id", parse_type("fn('a) -> 'a").unwrap());
    bind(
        &mut env,
        &root,
        "mk_widget_ret",
        parse_type("fn(fn(&string) -> string) -> { cb: fn(&string) -> string }").unwrap(),
    );
    bind(
        &mut env,
        &root,
        "mk_widget_unannotated",
        Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: None },
                typ: parse_type("fn(&string) -> string").unwrap(),
            }]),
            vargs: None,
            rtype: Type::empty_tvar(),
            throws: Type::Bottom,
            explicit_throws: false,
            quantifiers: Arc::from_iter([]),
            bounds: TypSlice::from_iter([]),
            lambda_ids: Default::default(),
        })),
    );
    bind(
        &mut env,
        &root,
        "mk_abstract",
        Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: None },
                typ: parse_type("fn(&string) -> string").unwrap(),
            }]),
            vargs: None,
            rtype: Type::Abstract {
                id: AbstractId::of(&root, "W"),
                params: TypSlice::from_iter([]),
            },
            throws: Type::Bottom,
            explicit_throws: false,
            quantifiers: Arc::from_iter([]),
            bounds: TypSlice::from_iter([]),
            lambda_ids: Default::default(),
        })),
    );
    bind(
        &mut env,
        &root,
        "reg_mut",
        parse_type("fn(&mut fn(&string) -> string, fn(&string) -> string) -> null")
            .unwrap(),
    );

    let lower_in = |src: &str| {
        let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let l = crate::expr::seq::desugar(&e, &env, &root)
            .unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let clock = format_compact!("{CLOCK}{}", e.id.inner());
        crate::format_with_flags(PrintFlag::Lowered, || l.to_string())
            .replace(clock.as_str(), CLOCK)
    };

    // Sync callbacks and local called lambdas clock parameter & alias derefs.
    let l = lower_in("on k { saved <- array::map(fields, |f| *f) }");
    assert!(l.contains("|f| #onk ~! *f"), "{l}");
    let l = lower_in("on k { let get = |r| *r; one <- get(&name) }");
    assert!(l.contains("let get = |r| #onk ~! *r"), "{l}");
    let l = lower_in("on k { let f = |r| *r; saved <- array::map(fields, f) }");
    assert!(l.contains("let f = |r| #onk ~! *r"), "{l}");
    let l =
        lower_in("on k { a <- array::fold([1], 0, |acc, _| { let q = r; acc + *q }) }");
    assert!(l.contains("#onk ~! *q"), "{l}");

    // Escaping lambdas (returned, connected, stored in struct, escaping local,
    // labeled callback, unannotated/polymorphic/abstract/fn-returning/local/
    // non-ref/&mut-stashing callees, or fold init) keep parameter derefs live.
    for src in [
        "on k { |r| *r }",
        "on k { cb <- |r| *r }",
        "on k { box <- { get: |r| *r } }",
        "on k { let get = |r| *r; let _ = get(&name); cb <- get }",
        "on k { w <- button(#on_press: |r| *r) }",
        "on k { w <- mk_widget_ret(|r| *r) }",
        "on k { w <- mk_widget_unannotated(|r| *r) }",
        "on k { w <- mk_abstract(|r| *r) }",
        "on k { cb <- id(|r| *r) }",
        "on k { let mk = |f| { cb: f }; box <- mk(|r| *r) }",
        "on k { let wrap = |f| |r| f(r); cb <- wrap(|r| *r) }",
        "on k { box <- (factory.mk)(|r| *r) }",
        "on k { cb <- (|f| f)(|r| *r) }",
        "on k { reg_mut(&mut slot, |r| *r) }",
        "on k { cb <- array::fold(xs, |r| *r, |acc, _| acc) }",
    ] {
        let l = lower_in(src);
        assert!(l.contains("|r| *r"), "{src}: {l}");
        assert!(!l.contains("#onk ~! *r"), "{src}: {l}");
    }
}
