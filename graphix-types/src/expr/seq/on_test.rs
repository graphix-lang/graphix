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
    // the clock, pulse and fired constants without the block's id
    let clock = format_compact!("{CLOCK}{}", e.id.inner());
    let pulse = format_compact!("{PULSE}{}", e.id.inner());
    let fired = format_compact!("{FIRED}{}", e.id.inner());
    crate::format_with_flags(PrintFlag::Lowered, || l.to_string())
        .replace(clock.as_str(), CLOCK)
        .replace(pulse.as_str(), PULSE)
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
    assert!(l.contains("let #onc_0 = #onk ~! g();"), "{l}");
    assert!(l.contains("let #onc_1 = #onk ~! 7;"), "{l}");
    assert!(!l.contains("#onc_2"), "{l}");
    assert!(l.contains("a <- f(#onk ~! z(), k)"), "{l}");
    assert!(l.contains("b <- #onk ~! z()"), "{l}");
    assert!(l.contains("c <- #onc_0"), "{l}");
    assert!(l.ends_with("d <- #onc_1 }"), "{l}");
    // a local zero-arg lambda whose answer comes of a block binding or live()
    // (including via a callback) fires directly without #onk sampling, while one
    // that only writes a block binding and answers a constant samples at #onk
    let l = lowered(
        "on k { let save = || h(k); let map_save = || array::map([1], |x| h(k + x)); let c_save = || { msg <- k; 7 }; let nest = || { let _ = |z| z + k; 1 }; a <- save(); b <- map_save(); c <- c_save(); d <- nest() }",
    );
    assert!(l.contains("a <- save()"), "{l}");
    assert!(!l.contains("#onk ~! save()"), "{l}");
    assert!(l.contains("b <- map_save()"), "{l}");
    assert!(!l.contains("#onk ~! map_save()"), "{l}");
    assert!(l.contains("c <- #onk ~! c_save()"), "{l}");
    assert!(l.contains("d <- #onk ~! nest()"), "{l}");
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
    assert!(l.contains("let a = #onh ~! boom()"), "{l}");
    assert!(l.contains(r#"let b = #onh ~! cast<i64>("bad")?"#), "{l}");
    assert!(l.contains("let c = #onh ~! [1][5]?"), "{l}");
    assert!(l.contains("let d = #onh ~! 1 / 0"), "{l}");
    assert!(l.contains("let r = #onh ~! &mut 0"), "{l}");
    let l = lowered(
        "on k { select live(y) { 1 => a <- 5 % 3, 2 => a <- 10 / 2, \
             3 => a <- 10 % -3, 4 => a <- 1 / -1, _ => a <- 1 % 0 } }",
    );
    assert!(l.contains("let #onc_0 = #onk ~! 5 % 3;"), "{l}");
    assert!(l.contains("let #onc_1 = #onk ~! 10 / 2;"), "{l}");
    assert!(l.contains("let #onc_2 = #onk ~! 10 % -3;"), "{l}");
    assert!(!l.contains("#onc_3"), "fallible div/mod must stay inline: {l}");
    assert!(l.contains("a <- #onh ~! 1 / -1"), "{l}");
    assert!(l.contains("a <- #onh ~! 1 % 0"), "{l}");
    let e =
        parse_one("on k { select live(y) { 1 => a <- boom(), _ => a <- 2 } }").unwrap();
    let d = crate::expr::seq::desugar(&e, &Env::default(), &ModPath::root()).unwrap();
    assert_eq!(count_attr(&d, &ON_ARM_SAMPLE), 1);
    assert_eq!(count_attr(&d, &ON_CLOCK), 1);
}

/// Zero-arg calls in arm values and arm guards get `#on-arm-sample`,
/// while bare constants and `&a` arm values remain bare.
#[test]
fn zero_arg_call_in_arm_value_and_guard_gets_arm_sample() {
    let l = lowered("on key { b <- select key { `Inc => nb(), `Dec => pb(), _ => 0 } }");
    assert!(l.contains("`Inc => #onh ~! nb()"), "{l}");
    assert!(l.contains("`Dec => #onh ~! pb()"), "{l}");
    assert!(l.contains("_ => 0"), "{l}");
    let e =
        parse_one("on key { b <- select key { `Inc => nb(), `Dec => pb(), _ => 0 } }")
            .unwrap();
    let d = crate::expr::seq::desugar(&e, &Env::default(), &ModPath::root()).unwrap();
    assert_eq!(count_attr(&d, &ON_ARM_SAMPLE), 2);
    assert_eq!(count_attr(&d, &ON_CLOCK), 1);

    let g = lowered("on key { select key { _ if more() => `Stop, _ => `Continue } }");
    assert!(g.contains("_ if #onh ~! more() =>"), "{g}");
    let ge = parse_one("on key { select key { _ if more() => `Stop, _ => `Continue } }")
        .unwrap();
    let gd = crate::expr::seq::desugar(&ge, &Env::default(), &ModPath::root()).unwrap();
    assert_eq!(count_attr(&gd, &ON_ARM_SAMPLE), 1);
    assert_eq!(count_attr(&gd, &ON_CLOCK), 1);

    let br = lowered("on k { select live(show) { true => &a, false => &b } }");
    assert!(br.contains("true => &a, false => &b"), "{br}");
    let be = parse_one("on k { select live(show) { true => &a, false => &b } }").unwrap();
    let bd = crate::expr::seq::desugar(&be, &Env::default(), &ModPath::root()).unwrap();
    assert_eq!(count_attr(&bd, &ON_ARM_SAMPLE), 0);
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
    // A `let mut` lambda binding is mutable state, not a standing constant.
    let l = lowered("on k { let mut f = |x: i64| x + 1; cb <- f }");
    assert!(l.contains("let #onc_0 = #onk ~! |x: i64| x + 1;"), "{l}");
    assert!(l.contains("let mut f = #onc_0; cb <- f"), "{l}");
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

/// A read through a reference is one sample of the event at the block's own
/// level, and is marked where it stands in an arm, a guard or a lambda, whatever
/// the reference is called and wherever it was bound.
#[test]
fn derefs_are_clocked_by_where_they_stand() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    for name in ["r", "fields", "show"] {
        env.bind_variable(&root, name, Type::Bottom, Default::default(), ori.clone());
    }
    // (source, reads marked in a lambda, in an arm, pulses, cells, samples in place)
    for (src, lambda, arm, pulses, cells, placed) in [
        ("on k { a <- *r }", 0, 0, 0, 1, 0),
        ("on k { a <- *r + *r }", 0, 0, 0, 1, 0),
        ("on k { a <- **r }", 0, 0, 0, 2, 0),
        ("on k { a <- *(r.p) }", 0, 0, 0, 1, 0),
        ("on k { let q = r; a <- *q }", 0, 0, 0, 0, 1),
        ("on k { a <- *(fields[0]$) }", 0, 0, 0, 0, 1),
        (
            "on k { select live(show) { true => a <- *r, false => a <- 0 } }",
            0,
            1,
            1,
            0,
            0,
        ),
        (
            "on k { let q = r; select live(show) { true => a <- *q, false => a <- 0 } }",
            0,
            1,
            1,
            0,
            0,
        ),
        (
            "on k { select live(show) { true => { let q = r; a <- *q }, false => a <- 0 } }",
            0,
            1,
            1,
            0,
            0,
        ),
        (
            "on k { a <- select live(show) { s if s && *r > 1 => 1, _ => 0 } }",
            0,
            1,
            1,
            0,
            0,
        ),
        ("on k { a <- array::map(fields, |f| *f) }", 1, 0, 1, 0, 0),
        ("on k { a <- array::map(fields, |_| *r) }", 1, 0, 1, 0, 0),
        ("on k { a <- array::map(fields, |_| { let q = r; *q }) }", 1, 0, 1, 0, 0),
        ("on k { let q = r; a <- array::map(fields, |_| *q) }", 1, 0, 1, 0, 0),
        ("on k { a <- array::map([0], |i| *(fields[i]$)) }", 1, 0, 1, 0, 0),
        (
            "on k { a <- array::map(fields, |f| select live(show) { true => *f, false => 0 }) }",
            1,
            0,
            1,
            0,
            0,
        ),
        ("on k { cb <- |f| *f }", 1, 0, 1, 0, 0),
        ("on k { a <- array::map([r], |p| live(*p)) }", 0, 0, 1, 0, 0),
        (
            "on k { array::map([r], |p| { let s = &mut (*p)[0]; *s <- 5; 0 }) }",
            1,
            0,
            1,
            0,
            0,
        ),
        ("on k { let read = |p: &i64| *p; read(&(*r).x) }", 1, 1, 1, 0, 0),
        ("on k { let f = |#d = *r, x: i64| d + x; a <- f(1) }", 0, 1, 1, 0, 0),
        ("on k { let f = |#d = |_: i64| *r, x: i64| d(x); a <- f(1) }", 1, 0, 1, 0, 0),
    ] {
        let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let l = crate::expr::seq::desugar(&e, &env, &root)
            .unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let text = crate::format_with_flags(PrintFlag::Lowered, || l.to_string());
        assert!(has_attr(&l, &ON_BLOCK), "{src}: {text}");
        let clock = format!("{CLOCK}{}", e.id.inner());
        let text = text.replace(&clock, CLOCK);
        let in_cells = text.matches(&format!("let {TARGET}")).count();
        let found = (
            count_attr(&l, &ON_DEREF),
            count_attr(&l, &ON_ARM_DEREF),
            count_attr(&l, &ON_CLOCK),
            in_cells,
            text.matches("#onk ~! *").count() - in_cells,
        );
        assert_eq!(found, (lambda, arm, pulses, cells, placed), "{src}: {text}");
        assert!(!text.contains("#on-"), "a mark is printed: {text}");
    }
}

#[test]
fn deref_marks_carry_no_args_and_emit_pulse() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    for name in ["r", "rows", "idx", "fields", "v"] {
        env.bind_variable(&root, name, Type::Bottom, Default::default(), ori.clone());
    }
    for src in [
        "on k { |_| *r }",
        "on k { let q = r; |_| *q }",
        "on k { |_| { let q = r; *q } }",
        "on k { let p = &rows[idx]; |_| *p }",
        "on k { let q = r; |#d = *q, x: i64| d + x }",
        "on k { |i| *(fields[i]$) }",
        "on k { |p| *p }",
        "on k { let lr = live(r); |_| *lr }",
        "on k { let mut q = r; |_| *q }",
    ] {
        let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let l = crate::expr::seq::desugar(&e, &env, &root)
            .unwrap_or_else(|e| panic!("{src}: {e:#}"));
        assert_eq!(count_attr(&l, &ON_CLOCK), 1, "{src}");
        l.fold((), &mut |(), x| {
            if let Some(dec) = &x.dec {
                for a in dec.attrs.iter() {
                    if a.name == ON_DEREF || a.name == ON_ARM_DEREF {
                        assert!(a.args.is_empty(), "{src}: unexpected args {:?}", a.args);
                    }
                }
            }
        });
        let text = crate::format_with_flags(PrintFlag::Lowered, || l.to_string());
        assert!(!text.contains("#on-"), "a mark is printed: {text}");
    }
}

#[test]
fn outer_static_fn_stands_while_dynamic_fn_stays_sampled() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let xs_id =
        env.bind_variable(&root, "xs", Type::Bottom, Default::default(), ori.clone()).id;
    let f_id =
        env.bind_variable(&root, "f", Type::Bottom, Default::default(), ori.clone()).id;
    env.static_fns.insert(f_id);
    let dyn_g_id = env
        .bind_variable(&root, "dyn_g", Type::Bottom, Default::default(), ori.clone())
        .id;
    let m = ModPath::from(["m"]);
    env.lexical.modules.insert_cow(m.clone());
    let mf_id =
        env.bind_variable(&m, "f", Type::Bottom, Default::default(), ori.clone()).id;
    env.static_fns.insert(mf_id);
    let _ = (xs_id, dyn_g_id);

    let lower_with_env = |src: &str| {
        let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let l = crate::expr::seq::desugar(&e, &env, &root)
            .unwrap_or_else(|e| panic!("{src}: {e:#}"));
        let clock = format_compact!("{CLOCK}{}", e.id.inner());
        let pulse = format_compact!("{PULSE}{}", e.id.inner());
        let fired = format_compact!("{FIRED}{}", e.id.inner());
        crate::format_with_flags(PrintFlag::Lowered, || l.to_string())
            .replace(clock.as_str(), CLOCK)
            .replace(pulse.as_str(), PULSE)
            .replace(fired.as_str(), FIRED)
    };

    // Static outer fn (unqualified and qualified) stands beside a firing arg.
    let l = lower_with_env("on k { o <- array::map(xs, f) }");
    assert!(!l.contains("_f"), "static fn must not be sampled: {l}");
    assert!(l.contains("array::map(#ons"), "{l}");
    assert!(l.contains(", f)"), "{l}");

    let l = lower_with_env("on k { o <- array::map(xs, m::f) }");
    assert!(!l.contains("_m~f"), "qualified static fn must not be sampled: {l}");
    assert!(l.contains(", m::f)"), "{l}");

    // Local alias of a static outer fn stands too.
    let l = lower_with_env("on k { let a = f; o <- array::map(xs, a) }");
    assert!(l.contains("let a = f; o <- array::map("), "{l}");
    assert!(l.contains(", a)"), "{l}");

    // Sole-arg call and bare value position still clock a static outer fn on the event.
    let l = lower_with_env("on k { only_fn(f); o <- f }");
    assert!(!l.contains("_f ="), "{l}");
    assert!(l.contains("only_fn(#onk ~! f)"), "{l}");
    assert!(l.contains("o <- #onk ~! f"), "{l}");

    // A 0-arg local lambda calling hof(f, 1) has no firing answer and stays clocked.
    let l = lower_with_env("on k { let z = || hof(f, 1); o <- z() }");
    assert!(l.contains("o <- #onk ~! z()"), "{l}");

    // A dynamic function binding (not in static_fns) stays sampled.
    let l = lower_with_env("on k { o <- array::map(xs, dyn_g) }");
    assert!(l.contains("_dyn_g = #onk ~! dyn_g"), "{l}");
    assert!(l.contains("_dyn_g)"), "{l}");
}
