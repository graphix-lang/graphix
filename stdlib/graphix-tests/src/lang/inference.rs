// What the checker infers on its own and where it needs an annotation;
// a refusal is paired with the annotation that lifts it where one does
// (the rules in ide/skills/graphix-lang/SKILL.md, Annotations and
// Gotchas).

use anyhow::Result;
use graphix_package_core::testing::eval_modes;
use netidx::publisher::Value;

// A never() arm adds nothing to a select's type: the reader that
// matches the absent member hits a dead arm until the let says the
// union it will match.
const NEVER_ARM_UNANNOTATED: &str = r#"{
  let b = false;
  let r = select b { true => never(), false => error(`E("x")) };
  select r { error as _ => 0, _ => 1 }
}"#;
const NEVER_ARM_ANNOTATED: &str = r#"{
  let b = false;
  let r: [i64, Error<`E(string)>] = select b { true => never(), false => error(`E("x")) };
  select r { error as _ => 0, _ => 1 }
}"#;

// A type test over an untyped parameter tests each call's value: the
// parameter takes null and i64, so an annotation changes nothing.
const TYPE_TEST_BINDS_PARAM: &str = r#"{
  let f = |x| select x { null as _ => 0, v => v };
  f(null) + f(2)
}"#;
const TYPE_TEST_PARAM_ANNOTATED: &str = r#"{
  let f = |x: [i64, null]| select x { null as _ => 0, v => v };
  f(null) + f(2)
}"#;

// A fold's accumulator is the union of its init and the callback's
// results, so a null init needs no annotation.
const FOLD_NULL_INIT: &str = r#"{
  let m = array::fold([1, 2, 3], null, |acc, x| select acc { null as _ => x, found => found });
  select m { null as _ => 0, n => n }
}"#;
const FOLD_CALLBACK_ANNOTATED: &str = r#"{
  let m = array::fold([1, 2, 3], null, |acc: [i64, null], x| select acc { null as _ => x, found => found });
  select m { null as _ => 0, n => n }
}"#;
const FOLD_INIT_ANNOTATED: &str = r#"{
  let init: [i64, null] = null;
  let m = array::fold([1, 2, 3], init, |acc, x| select acc { null as _ => x, found => found });
  select m { null as _ => 0, n => n }
}"#;

// A let over ⊥ takes every value written to it; declaring the union
// says the same.
const WRITER_WIDER_THAN_FIRST: &str = r#"{
  let n: [i64, null] = null;
  let mut x = never();
  x <- 1;
  x <- n;
  select x { null as _ => 0, v => v }
}"#;
const WRITER_TARGET_DECLARED: &str = r#"{
  let n: [i64, null] = null;
  let mut x: [i64, null] = never();
  x <- 1;
  x <- n;
  select x { null as _ => 0, v => v }
}"#;

// Arms of different types are not a problem: an inferred or declared
// type variable against i64, and [] against [1].
const MIXED_ARMS_INFERRED: &str = r#"{
  let h = |x, b: bool| select b { true => x, false => 1 };
  let w = h("s", false);
  h(2, true) + 1
}"#;
const MIXED_ARMS_DECLARED: &str = r#"{
  let h = 'a: Number |x: 'a, b: bool| select b { true => x, false => 1 };
  h(2, true) + 1
}"#;
const EMPTY_ARRAY_ARM: &str = r#"{
  let b = true;
  let x = select b { true => [], false => [1] };
  array::len(x)
}"#;

// A declared type variable stays rigid through a cell merge: an arm's
// alias of `'a` over a union scrutinee is still `'a` at the return
// check, so the union does not bind it to a sibling member, a foreign
// member is refused rather than absorbed, and the empty slice arm over
// `[Array<'a>, null]` is ordinary.
const RIGID_ALIAS_UNION_RETURN: &str = r#"{
  let first = |rows: [Array<'a>, null]| -> ['a, null] select rows {
    null as _ => null,
    [a, ..] => a,
    _ => null
  };
  select first([1, 2]) { null as _ => 0, v => v }
}"#;
const RIGID_ALIAS_FOREIGN_MEMBER: &str = r#"{
  let first = |rows: [Array<'a>, null]| -> ['a, null] select rows {
    null as _ => null,
    [a, ..] => a,
    _ => 0
  };
  select first(["s"]) { null as _ => "", v => v }
}"#;
const RIGID_ALIAS_EMPTY_SLICE: &str = r#"{
  let selected = |rows: [Array<'a>, null], i: i64| -> ['a, null] select rows {
    null as _ => null,
    [] => null,
    rows => rows[min(i, array::len(rows) - 1)]$
  };
  let q: [Array<{code: string}>, null] = [{code: "x"}];
  select selected(q, 0) { null as _ => "", c => c.code }
}"#;

#[tokio::test(flavor = "current_thread")]
async fn rigid_type_variables_survive_a_cell_merge() -> Result<()> {
    for (src, expected) in [
        (RIGID_ALIAS_UNION_RETURN, Value::I64(1)),
        (RIGID_ALIAS_EMPTY_SLICE, Value::from("x")),
    ] {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(v, expected, "{src}");
    }
    let msg = match eval_modes(RIGID_ALIAS_FOREIGN_MEMBER, crate::TEST_REGISTER).await? {
        Err(msg) => msg,
        Ok(v) => panic!("must be refused: {v:?}"),
    };
    assert!(msg.contains("a call picks 'a"), "{msg}");
    Ok(())
}

/// `?` and `$` over an operand whose type is open: its type is asked for.
const STRIP_OVER_AN_OPEN_OPERAND: &str = r#"{
    let f = |x| x$;
    f(1)
}"#;

const RAISE_OVER_AN_OPEN_OPERAND: &str = r#"{
    let f = |x| x?;
    f(1)
}"#;

/// A writer wider than a `let`'s initializer widens the let: it holds both.
const WRITER_WIDER_THAN_INITIALIZER: &str = r#"{
    let y = 1;
    let mut x = y + 1;
    x <- "s";
    x
}"#;

/// A writer wider than a declared type variable: no declaration widens
/// it, so none is offered.
const WRITER_WIDER_THAN_TVAR: &str = r#"{
    let f = 'a: Number |x: 'a| -> 'a { let mut x: 'a = x; x <- "s"; x };
    f(1)
}"#;

/// A name a destructuring let binds takes every write: arithmetic over the
/// widened name is refused.
const WRITER_WIDER_THAN_A_PATTERN_NAME: &str = r#"{
    let mut (a, b) = (1, 2);
    a <- "s";
    a + b
}"#;

/// A pattern type that holds the write checks.
const WRITER_PATTERN_DECLARED: &str = r#"{
    let mut (a, b): ([i64, string], i64) = (1, 2);
    a <- "s";
    b
}"#;

#[tokio::test(flavor = "current_thread")]
async fn annotations_the_checker_asks_for() -> Result<()> {
    for (src, refusal) in [
        (NEVER_ARM_UNANNOTATED, "will never match: nothing reaches it"),
        (WRITER_WIDER_THAN_TVAR, "x is 'a: unbound within Number and cannot hold string"),
        (WRITER_WIDER_THAN_A_PATTERN_NAME, "both operands must be one numeric type"),
        (
            STRIP_OVER_AN_OPEN_OPERAND,
            "the type of the operand of ? or $ is not known here",
        ),
        (
            RAISE_OVER_AN_OPEN_OPERAND,
            "the type of the operand of ? or $ is not known here",
        ),
    ] {
        let msg = match eval_modes(src, crate::TEST_REGISTER).await? {
            Err(msg) => msg,
            Ok(v) => panic!("must be refused: {src} => {v:?}"),
        };
        assert!(msg.contains(refusal), "wrong refusal for {src}: {msg}");
        if src == WRITER_WIDER_THAN_TVAR {
            assert!(!msg.contains("declare"), "unexpected declaration offer: {msg}");
        }
    }
    for (src, expected) in [
        (NEVER_ARM_ANNOTATED, 0),
        (TYPE_TEST_BINDS_PARAM, 2),
        (TYPE_TEST_PARAM_ANNOTATED, 2),
        (FOLD_NULL_INIT, 1),
        (FOLD_CALLBACK_ANNOTATED, 1),
        (FOLD_INIT_ANNOTATED, 1),
        (WRITER_WIDER_THAN_FIRST, 1),
        (WRITER_WIDER_THAN_INITIALIZER, 2),
        (MIXED_ARMS_INFERRED, 3),
        (MIXED_ARMS_DECLARED, 3),
        (EMPTY_ARRAY_ARM, 0),
        (WRITER_TARGET_DECLARED, 1),
        (WRITER_PATTERN_DECLARED, 2),
    ] {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(v, Value::I64(expected), "{src}");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn transitive_bound_narrowing_in_unmade_cells() -> Result<()> {
    let accepted = [
        r#"{
            let f = |a: i64| {
                let g = |best, x| select best {
                    null => |y: i64| y,
                    i64 as b => select x > b { true => x, false => b }
                };
                let w = |a: i64| |a: i64| g;
                w(0)(0)
            };
            let _ = f(0);
            42
        }"#,
        r#"{
            let g: fn(_, _) -> [i64, fn(i64) -> i64] = |best, x| select best {
                null => |y: i64| y,
                i64 as b => select x > b { true => x, false => b }
            };
            let _ = g;
            42
        }"#,
        r#"{
            let f = |a: i64| {
                let g = |best, x| select best {
                    null => |y: string| y,
                    `Wrap(b) => {
                        let _: fn(i64) -> i64 = b;
                        select x == b { true => x, false => b }
                    }
                };
                let w = |a: i64| |a: i64| g;
                w(0)(0)
            };
            let _ = f(0);
            42
        }"#,
        r#"{
            let f = |x| {
                let a: fn(i64) -> i64 = x;
                x > x
            };
            let _ = f;
            42
        }"#,
    ];
    for src in accepted {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(v, Value::I64(42), "{src}");
    }
    let refused = [
        (
            r#"{
                let f = |x| {
                    let a: fn(i64) -> i64 = x;
                    x > x
                };
                f(|n| n)
            }"#,
            "must be Ordered here",
        ),
        (
            r#"{
                let f = |x: [fn(i64) -> i64, fn(string) -> string]| x == x;
                f
            }"#,
            "must be Discernible here",
        ),
        (
            r#"{
                {
                    let f = |#d = |a: Array<Sh>| array::sort(a), x: i64| d;
                    let outer = {
                        let g = |b: i64| {
                            let w = |a: i64| f;
                            w(0)(0)
                        };
                        g(0)
                    };
                    outer(never())
                };
                trait Sh { val sh: fn(self) -> i64 };
                0
            }"#,
            "trait Sh used as a type above its declaration",
        ),
    ];
    for (src, needle) in refused {
        let msg = match eval_modes(src, crate::TEST_REGISTER).await? {
            Err(msg) => msg,
            Ok(v) => panic!("must be refused: {src} => {v:?}"),
        };
        assert!(msg.contains(needle), "wrong refusal for {src}: {msg}");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn unread_select_and_bottom_default_inference() -> Result<()> {
    let accepted = [
        // Block-wrapping an unread select scrutinee stays bottom rather than
        // feeding a propagated arm demand back into the select.
        r#"{
            let mut n = 0;
            let _ = {
                catch(e) n <- e ~ 1;
                let x = { let tmp = error(`Oops)?; tmp };
                select x { 2 => 1, _ => { let _ = x(0); 0 } }
            };
            42
        }"#,
        // Same unread scrutinee without block-wrapping agrees.
        r#"{
            let mut n = 0;
            let _ = {
                catch(e) n <- e ~ 1;
                let x = error(`Oops)?;
                select x { 2 => 1, _ => { let _ = x(0); 0 } }
            };
            42
        }"#,
        // Unread select on a callback parameter keeps the caller's element
        // variable aligned with the callback parameter at bottom.
        r#"{
            let l = never();
            let _ = list::to_array({
                let f = |_: i64| list::flat_map(l, |x| select x {
                    2 => list::from_array([]),
                    _ => list::from_array([x, (|_: i64| x)(0) * 10])
                });
                f(0)
            });
            42
        }"#,
    ];
    for src in accepted {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(v, Value::I64(42), "{src}");
    }
    // A generic function capturing an open default binding is refused.
    let refused_open_default = r#"{
        let d = never();
        let f = 'a: Number |#x: 'a = d, y| [x, y];
        let g = |_: i64| (
            f((|#t = { let f1 = f; f1((|_: i64| f)(0)) }, _: i64| t)(0)),
            (|#t = d, _: i64| t)(0) + 1
        );
        let _ = g(0);
        42
    }"#;
    let msg = match eval_modes(refused_open_default, crate::TEST_REGISTER).await? {
        Err(msg) => msg,
        Ok(v) => panic!("must be refused: {refused_open_default} => {v:?}"),
    };
    assert!(
        msg.contains("a generic function cannot capture `d` whose type is not yet decided: annotate `d` where it is bound"),
        "wrong refusal: {msg}"
    );
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn cyclic_select_shared_ref_union_place_held_and_source_reentry_cap() -> Result<()>
{
    // Uncovered re-entrant lower bound into a select scrutinee must be refused.
    let uncovered = r#"{
        let mut a = { let f = |#d = [1, 2], z: i64| d; f(0) };
        select a { [x, ..] => { a <- x; x }, [] => 0 }
    }"#;
    let err = eval_modes(uncovered, crate::TEST_REGISTER)
        .await?
        .expect_err("uncovered re-entrant i64 must be refused");
    assert!(err.contains("nothing matches i64"), "unexpected error: {err}");

    let cases: &[(&str, Value)] = &[
        // Covered re-entrant lower bound into a select scrutinee runs cleanly.
        (
            r#"{
                let mut a = { let f = |#d = [1, 2], z: i64| d; f(0) };
                select a { [x, y, tl..] => { a <- x; x + y }, _ => never() }
            }"#,
            Value::I64(3),
        ),
        // Shared reference unions distribute over `&[A, B]` in instance checks.
        (
            r#"{
                let f = |_: i64| {
                    let g = |_: i64| {
                        let x = 1;
                        let y = null;
                        let r = select true { false => &x, true => &y };
                        let h = |_: i64| *({ let k = |_: i64| r; k(0) });
                        h(0)
                    };
                    g(0)
                };
                f(0)
            }"#,
            Value::Null,
        ),
        (
            r#"{
                let f = |_: i64| {
                    let b = "s";
                    let v = 0;
                    let _ = {
                        let g = |_: i64| {
                            let h = |_: i64| {
                                let k = |_| select v {
                                    0 => (&list::is_empty(list::nil(null)), 1),
                                    _ => (&b, 2)
                                };
                                k(0)
                            };
                            h(0)
                        };
                        g(0)
                    };
                    b
                };
                f(0)
            }"#,
            Value::from("s"),
        ),
        // Un-made contravariant parameter with an upper bound waits for union placement.
        (
            r#"{
                let wrap = |_: i64| {
                    let f = |#foo: i64 = 0, #bar: i64 = 1, baz| (foo - bar) + baz;
                    let g = |#bar: i64 = 4, #foo: i64 = 0, baz| (foo - bar) + baz;
                    let h = |#bar: i64 = 3, #zam = 55, #foo: i64 = 0, baz| {
                        let k = |#d = (never() + baz), x: i64| x;
                        k(0)
                    } + zam;
                    let fs = [f, g, h];
                    let w = |_: i64| fs;
                    let mut cur = never();
                    cur <- array::iter(w(0));
                    array::group(cur(1), |n, _| n == 3)
                };
                wrap(0)
            }"#,
            Value::Array(
                [Value::I64(0), Value::I64(-3), Value::I64(55)].into_iter().collect(),
            ),
        ),
        // Nested continuation closures share one source ExprId cap in static resolution.
        (
            r#"{
                let rec f = |n: i64, g: fn(y: i64) -> i64| -> i64
                    select n {
                        0 => g(0),
                        _ => f(n - 1, |y| g(y + { let h = |#d = 1, _: i64| d; h(0); g(0) }))
                    };
                f(3, |x| x)
            }"#,
            Value::I64(0),
        ),
    ];
    for (src, expected) in cases {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(&v, expected, "{src}");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn statement_order_and_monotonicity_pins() -> Result<()> {
    // Union meets in type-directed reads agree in both annotation orders.
    for src in [
        r#"{ let x = json::read("1")$; let a: [Array<i64>, `K, string] = x; let b: [Array<[i64, null]>, `K, bytes] = x; x }"#,
        r#"{ let x = json::read("1")$; let b: [Array<[i64, null]>, `K, bytes] = x; let a: [Array<i64>, `K, string] = x; x }"#,
    ] {
        let err = eval_modes(src, crate::TEST_REGISTER)
            .await?
            .expect_err("both annotation orders must refuse untagged union");
        assert!(err.contains("a value here is used as "), "{src}: {err}");
    }
    for src in [
        r#"{ let x = json::read("\"K\"")$; let a: [`A(i64), `K, `X] = x; let b: [`A([i64, null]), `K, `Y] = x; let c: [`A(i64), `K] = x; select c { `K => 1, `A(n) => n } }"#,
        r#"{ let x = json::read("\"K\"")$; let b: [`A([i64, null]), `K, `Y] = x; let a: [`A(i64), `K, `X] = x; let c: [`A(i64), `K] = x; select c { `K => 1, `A(n) => n } }"#,
    ] {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(v, Value::I64(1), "{src}");
    }
    for src in [
        r#"{ let x = json::read("\"K\"")$; let a: [`A(i64), `K, `X] = x; let b: [`A([i64, null]), `K, `Y] = x; let c: `K = x; c }"#,
        r#"{ let x = json::read("\"K\"")$; let b: [`A([i64, null]), `K, `Y] = x; let a: [`A(i64), `K, `X] = x; let c: `K = x; c }"#,
    ] {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(v, Value::from("K"), "{src}");
    }

    // Union choice over an open element refuses in both connect/call orders.
    for src in [
        r#"{ let f = 'a: [Array<i64>, 'b] |v: 'a, w: 'b| v; let mut z = never(); let r = f([z], ["s"]); z <- true; r }"#,
        r#"{ let f = 'a: [Array<i64>, 'b] |v: 'a, w: 'b| v; let mut z = never(); z <- true; let r = f([z], ["s"]); r }"#,
    ] {
        let err = eval_modes(src, crate::TEST_REGISTER)
            .await?
            .expect_err("both connect orders must refuse Array<bool>");
        assert!(
            err.contains("does not contain Array<bool>")
                || err.contains("Array<bool> goes to no member"),
            "{src}: {err}"
        );
    }

    // Type-directed feeder fixes before its consumer in both let orders.
    for src in [
        r#"{ let mut y = never(); let x = json::read("1")$; let r = select y { i64 as n => 0, string as s => 1 }; let a: i64 = x; y <- x; r }"#,
        r#"{ let x = json::read("1")$; let mut y = never(); let r = select y { i64 as n => 0, string as s => 1 }; let a: i64 = x; y <- x; r }"#,
    ] {
        let err = eval_modes(src, crate::TEST_REGISTER)
            .await?
            .expect_err("both let orders must catch dead string arm");
        assert!(err.contains("pattern string will never match"), "{src}: {err}");
    }

    // Unannotated empty cells are bottom regardless of sibling writes.
    for src in [
        r#"{ let v = never(); let mut c = never(); c <- v; let p: i64 = c; let q: string = v; 0 }"#,
        r#"{ let v = never(); let mut c = never(); c <- v; c <- 1; let p: i64 = c; let q: string = v; 0 }"#,
        r#"{ let v = never(); let mut c = never(); c <- v; c <- 1; c <- json::read("1")$; let p: i64 = c; let q: string = v; 0 }"#,
    ] {
        let v =
            eval_modes(src, crate::TEST_REGISTER).await?.map_err(anyhow::Error::msg)?;
        assert_eq!(v, Value::I64(0), "{src}");
    }
    Ok(())
}
