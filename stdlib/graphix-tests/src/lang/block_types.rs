// Type names a block declares, read after the block: an instance's body,
// a labeled default compiled at a call, a value's type at run time.

use anyhow::Result;
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    CFlag,
    expr::{VfsEntry, VfsResolver},
};
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, TestCtx, config, is, prints, refused},
};
use netidx::publisher::Value;

// An instance's body names its block's type over an outer one of the
// same name, wherever the outer one is declared.
run!(
    block_type_over_an_outer_one_in_an_instance,
    r#"{
    type L = string;
    let g = |z: i64| {
        type L = [i64, null];
        let f = |x: i64| { let b: L = 3; (b, x) };
        f(z)
    };
    g(1)
}"#,
    prints("[i64:3, i64:1]")
);

run!(
    block_type_over_an_outer_one_declared_later,
    r#"{
    let g = |z: i64| {
        type L = [i64, null];
        let f = |x: i64| { let b: L = 3; (b, x) };
        f(z)
    };
    type L = string;
    g(1)
}"#,
    prints("[i64:3, i64:1]")
);

run!(
    body_type_over_an_outer_one_its_parameter_names,
    r#"{
    type M = string;
    let f = |x: M| { type M = [i64, null]; let q: M = 3; (q, x) };
    f("a")
}"#,
    prints(r#"[i64:3, "a"]"#)
);

// The block's type reaches the instance only through a declared
// variable's bound and the argument's type.
run!(
    block_type_reaches_an_instance_through_a_bound,
    r#"{
    type L = string;
    let top = |w: i64| {
        type L = [i64, null];
        let outer = 'a: L |x: 'a| -> i64 select x { i64 as n => n + 1, L as null => 0 };
        let v: L = w;
        (outer(w), outer(v), outer(null))
    };
    top(5)
}"#,
    prints("[i64:6, i64:6, i64:0]")
);

run!(
    block_type_over_an_imported_one,
    prints("[i64:3, i64:1]"),
    "/test.gx" => r#"
mod m;
use m::L;
let g = |z: i64| {
    type L = [i64, null];
    let f = |x: i64| { let b: L = 3; (b, x) };
    f(z)
};
let result = g(1)
"#,
    "/test/m.gx" => "type L = string"
);

// A name a block declares means its type throughout the block, in a
// function written above the declaration as in a later instance of it.
run!(
    block_type_named_above_its_declaration_in_a_function,
    r#"{
    type L = i64;
    let g = |z: i64| {
        let f = |x: i64| { let b: L = 3; (b, x) };
        type L = string;
        f(z)
    };
    g(1)
}"#,
    refused("type mismatch L does not contain i64");
    FuseExpect::None
);

run!(
    block_type_named_above_its_declaration_in_a_function_fits,
    r#"{
    type L = i64;
    let g = |z: i64| {
        let f = |x: i64| { let b: L = "s"; (b, x) };
        type L = string;
        f(z)
    };
    g(1)
}"#,
    prints(r#"["s", i64:1]"#)
);

run!(
    block_type_named_above_its_declaration_in_a_block,
    r#"{
    type L = i64;
    let r = {
        let f = |x: i64| { let b: L = 3; (b, x) };
        type L = string;
        f(1)
    };
    r
}"#,
    refused("type mismatch L does not contain i64");
    FuseExpect::None
);

run!(
    block_type_named_above_its_declaration_over_an_outer_one,
    r#"{
    type Foo = string;
    let r = { let f = |x: i64| { let a: Foo = 42; a + x }; type Foo = i64; f(1) };
    r + 1
}"#,
    prints("i64:44")
);

run!(
    block_type_named_above_its_declaration_alone,
    r#"{
    let r = { let f = |x: i64| { let a: Foo = 42; a + x }; type Foo = i64; f(1) };
    r + 1
}"#,
    prints("i64:44")
);

// An abstract constructor, pattern and payload read above a block's
// typedef name the block's type, as an annotation there does, never an
// outer type of the name.
run!(
    block_abstract_constructed_above_its_declaration,
    r#"{
    type W = Abstract<string>;
    let g = |z: i64| {
        let mk = |v: i64| W(v);
        let isw = |x: Any| select x { W as _ => true, _ => false };
        type W = Abstract<i64>;
        let a: W = mk(z);
        (a.0, isw(mk(z)), isw(W(z)))
    };
    g(1)
}"#,
    prints("[i64:1, true, true]")
);

run!(
    block_abstract_constructed_above_its_declaration_over_an_outer_one,
    r#"{
    type W = Abstract<string>;
    let g = |z: i64| {
        let mk = |v: string| W(v);
        type W = Abstract<i64>;
        mk("a")
    };
    g(1)
}"#,
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    block_abstract_pattern_above_its_declaration,
    r#"{
    type W = Abstract<i64>;
    let g = |z: i64| {
        let un = |w: W| select w { W(n) => n };
        let rd = |w: W| w.0 + z;
        type W = Abstract<i64>;
        (un(W(z)), rd(W(5)))
    };
    g(1)
}"#,
    prints("[i64:1, i64:6]")
);

run!(
    default_block_type_through_a_field,
    r#"{
    let f = |#d = {
        type L = [`Nil, `Cons(i64, L)];
        let l: L = `Cons(1, `Nil);
        l
    }, x: i64| (d, x);
    let s = {g: f};
    let t: {g: fn(x: i64) -> 'r} = s;
    let p = t.g(1);
    (p, p == p)
}"#,
    refused("defaults are only allowed on direct calls (wrap the call in a lambda)");
    FuseExpect::None
);

// Data reads into the type a default's block declares, never into an
// outer type of that name.
run!(
    json_reads_a_defaults_block_type,
    r##"{
    type L = [`X(i64)];
    let g = |#k = { type L = [`Nil, `Cons(i64, L)]; |v: [`Y, `Z(L)]| v }, z: i64| k;
    let k = g(1);
    let r1 = json::read(r#"["Z",["Cons",1,"Nil"]]"#);
    let r2 = json::read(r#"["Z",["X",1]]"#);
    k(r1$);
    k(r2$);
    (r1, r2)
}"##,
    prints(
        r#"[["Z", ["Cons", i64:1, "Nil"]], error:["InvalidCast", ".0: can't cast [\"X\", 1] to [`Cons(i64, L), `Nil]: no member admits it"]]"#
    )
);

// A read takes its type from what is asked of it, never from what another
// writer of the variable it is written to gives that variable.
run!(
    json_read_typed_by_another_writer_of_its_variable_is_refused,
    r##"{
    type L = [`X(i64)];
    let mut out = never();
    let g = |z: i64| {
        type L = [`Nil, `Cons(i64, L)];
        let f = |#d = { let b: [`Y, `Z(L)] = never(); out <- b; 0 }, x: i64| d + x;
        f(z)
    };
    let r1 = json::read(r#"["Z",["Cons",1,"Nil"]]"#);
    out <- r1$;
    (g(1), r1)
}"##,
    refused("must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

// A default naming a type, its block's or a top-level one, takes its
// definition's types at a bind: at `` `B `` the tuple arm reaches nothing
// and never runs.
run!(
    default_naming_a_block_type_takes_its_definitions_types,
    r#"{
    type P = (i64, i64);
    let ot = 'a: [(i64, i64), `B] |x: 'a| -> i64 {
        type Q = (i64, i64);
        let f = |#d = select x {
            (i64, i64) as t => { let k: P = (1, 2); let j: Q = (3, 4); t.0 + k.0 + j.0 },
            `B as _ => 0
        }, y: i64| d + y;
        f(1)
    };
    (ot((4, 0)), ot(`B))
}"#,
    prints("[i64:9, i64:1]")
);

// A recursive typedef applied inside a parameter written inline compares
// as the regular tree it names, as it does written through an alias, and
// keys a map once.
run!(
    abstract_inline_recursive_parameters_compare,
    r#"{
    type B<'x> = Abstract<i64>;
    type R<'a> = [`Nil, `Cons('a, R<'a>)];
    let c: B<R<i64>> = B(1);
    let e: B<[`Nil, `Cons(i64, R<i64>)]> = B(1);
    let xs: Array<Any> = [c, e];
    let m: Map<Any, i64> = {};
    let n = map::insert(map::insert(m, xs[0]$, 1), xs[1]$, 2);
    (c == e, xs[0]$ == xs[1]$, map::len(n))
}"#,
    prints("[true, true, i64:1]")
);

// A parameter an annotation decides, written inline, names the typedef its
// scope means there: a block's own `R` is another type to a type test, while
// `==` and map keys compare tag and payload regardless of parameters.
run!(
    abstract_parameters_an_annotation_decides_compare,
    r#"{
    type B<'x> = Abstract<i64>;
    type R<'a> = [`Nil, `Cons('a, R<'a>)];
    let c: B<R<i64>> = B(1);
    let t = B(1);
    let q = { let w: B<[`Nil, `Cons(i64, R<i64>)]> = t; 1 };
    let mut v = B(1);
    v <- never<B<[`Nil, `Cons(i64, R<i64>)]>>();
    let mut a: B<[`Nil, `Cons(i64, R<i64>)]> = B(1);
    a <- never<B<[`Nil, `Cons(i64, R<i64>)]>>();
    let o = {
        type R<'a> = [`X('a)];
        let b = B(1);
        let w: B<[`Nil, `Cons(i64, R<i64>)]> = b;
        b
    };
    let xs: Array<Any> = [c, t, v, a, o];
    let m: Map<Any, i64> = {};
    let n = array::fold(xs, m, |acc, x| map::insert(acc, x, 1));
    let is_r = array::map(xs, |x| select x { B<R<i64>> as _ => true, _ => false });
    (array::map(xs, |x| x == xs[0]$), is_r, map::len(n), q)
}"#,
    prints(
        "[[true, true, true, true, true], [true, true, true, true, false], i64:1, i64:1]"
    )
);

// A type test does not decide an abstract type's open parameter: what the
// arm tests is undecided at the select (D5).
run!(
    abstract_parameter_a_type_test_takes_an_undecided_construction,
    r#"{
    type B<'x> = Abstract<i64>;
    type R<'a> = [`Nil, `Cons('a, R<'a>)];
    let t = B(1);
    select t { B<[`Nil, `Cons(i64, R<i64>)]> as _ => 1 }
}"#,
    prints("i64:1")
);

// The same in a module's body, whose private typedef only its own env
// resolves.
run!(
    abstract_parameter_a_module_annotation_decides_compares,
    prints("[true, i64:1]"),
    "/test.gx" => r#"
mod m;
let result = (m::xs[0]$ == m::xs[1]$, m::q)
"#,
    "/test/m.gxi" => r#"
type B<'x>;
val q: i64;
val xs: Array<Any>;
"#,
    "/test/m.gx" => r#"
type B<'x> = Abstract<i64>;
type P<'a> = [`Nil, `Cons('a, P<'a>)];
let c: B<P<i64>> = B(1);
let t = B(1);
let w: B<[`Nil, `Cons(i64, P<i64>)]> = t;
let q = 1;
let xs: Array<Any> = [c, t]
"#
);

// The same in a labeled default's block: `t` names the default's `R`,
// never the outer one, and `t2` the default's `Q`, whether a call omits
// the default or none does.
run!(
    abstract_parameter_a_default_annotation_decides_compares,
    r#"{
    type B<'x> = Abstract<i64>;
    type R<'a> = [`X('a)];
    type R2<'a> = [`Nil, `Cons('a, R2<'a>)];
    let t = B(1);
    let g = |#d = {
        type R<'a> = [`Nil, `Cons('a, R<'a>)];
        let w: B<[`Nil, `Cons(i64, R<i64>)]> = t;
        0
    }, x: i64| d + x;
    let t2 = B(1);
    let h = |#d = {
        type Q<'a> = [`Nil, `Cons('a, Q<'a>)];
        let w: B<[`Nil, `Cons(i64, Q<i64>)]> = t2;
        0
    }, x: i64| d + x;
    let good: B<R2<i64>> = B(1);
    let wrong: B<[`Nil, `Cons(i64, [`X(i64)])]> = B(1);
    let xs: Array<Any> = [good, t, t2, wrong];
    let m: Map<Any, i64> = {};
    let n = array::fold(xs, m, |acc, x| map::insert(acc, x, 1));
    let is_r2 = array::map(xs, |x| select x { B<R2<i64>> as _ => true, _ => false });
    (array::map(xs, |x| x == xs[0]$), is_r2, map::len(n), g(1))
}"#,
    prints("[[true, true, true, true], [true, true, true, false], i64:1, i64:1]")
);

// A dynamic module's new source is a new source: a block it declares at
// the place the old source declared another is its own definition, even
// while the old body still runs.
run!(
    a_reload_declares_its_own_block_type,
    r#"{
    let mut k = 0;
    k <- select k { 0 => 1, _ => never() };
    let status = mod foo dynamic {
        sig { use core; val y: string };
        source select k {
            0 => "let y = { type L = i64; let v: L = 1; \"a\" }",
            _ => "let y = { type L = string; let v: L = \"b\"; v }"
        }
    };
    let r = select status { error as e => "[e]", null as _ => foo::y };
    filter(r, |s| s != "a")
}"#,
    prints(r#""b""#)
);

// A module's body and a script are held to the block's rule: a name one
// declares is its type above the declaration too. A `let` annotation there
// takes it, and a function above the declaration, which needs the type as
// it is checked, is refused, whatever a `use` or the prelude brings.
run!(
    module_type_named_above_its_declaration_over_an_import,
    is(Value::I64(4)),
    "/test.gx" => "type M = string; mod m; let result = m::y",
    "/test/m.gx" => "use super::*; let x: M = 1; type M = i64; let f = |a: M| a + x; let y = f(3)"
);

run!(
    module_type_in_a_signature_above_its_declaration,
    is(Value::I64(1)),
    "/test.gx" => "type M = string; mod m; let result = m::y",
    "/test/m.gx" => "use super::*; let f = |a: M| a; type M = i64; let y = f(1)"
);

run!(
    module_type_in_a_body_above_its_declaration,
    is(Value::I64(1)),
    "/test.gx" => "type M = string; mod m; let result = m::y",
    "/test/m.gx" => "use super::*; let f = |x| { let a: M = x; a }; type M = i64; let y = f(1)"
);

run!(
    script_type_over_the_prelude_above_its_declaration,
    prints(r#"["s", error:"e"]"#),
    "/test.gx" => "let x: Result<i64, string> = \"s\"; type Result<'a, 'b> = ['a, 'b, Error<'b>]; \
        let y: Result<i64, string> = error(\"e\"); let result = (x, y)"
);

run!(
    script_type_in_a_signature_above_its_declaration,
    is(Value::I64(1)),
    "/test.gx" => "let f = |r: Result<i64, string>| r; type Result<'a, 'b> = ['a, 'b]; let result = f(1)"
);

// A name above its block's or its module's declaration of it, with
// another of the name in view there (an outer type, an import), is the
// block's or the module's type, and the check says so at the name; with
// nothing else in view, or below the declaration, it says nothing, nor of
// an impl's `self`, which is the target as its head names it.
async fn a_later_block_type_beside_another_warns(mode: Mode) -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let files = [
        (netidx::path::Path::from("/n.gx"), VfsEntry::from(literal!("type L = string"))),
        (
            netidx::path::Path::from("/w.gx"),
            VfsEntry::from(literal!("use super::n::*;\nlet b: L = 3;\ntype L = i64")),
        ),
        (
            netidx::path::Path::from("/q.gx"),
            VfsEntry::from(literal!("use super::n::*;\ntype L = i64;\nlet b: L = 3")),
        ),
    ];
    let resolver = VfsResolver::new(ahash::AHashMap::from_iter(files));
    let ctx = TestCtx::start(
        config(tx, crate::TEST_REGISTER, vec![resolver], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags() | CFlag::WarningsAreErrors),
    )
    .await?;
    let _n = ctx.rt.compile(literal!("mod n")).await?;
    match ctx.rt.compile(literal!("mod w")).await {
        Ok(_) => anyhow::bail!("no warning for mod w"),
        Err(e) => {
            let e = format!("{e:#}");
            let note = "`L` here names the type this module declares below it, at line: \
                        3, column: 6, not the `L` declared at line: 1, column: 6 in ";
            assert!(e.contains(note), "mod w: {e}")
        }
    }
    let _q = ctx.rt.compile(literal!("mod q")).await?;
    let outer = "`L` here names the type this block declares below it";
    for (source, note) in [
        (
            "type L = string;\nlet g = |z: i64| {\n    \
             let f = |x: i64| { let b: L = 3; (b, x) };\n    type L = i64;\n    f(z)\n}",
            format!(
                "{outer}, at line: 4, column: 10, not the `L` declared at line: 1, column: 6"
            ),
        ),
        (
            "type L = string;\nlet g = |z: i64| {\n    \
             let f = |v: [i64, string]| select v { L as l => l, _ => 0 };\n    \
             type L = i64;\n    f(z)\n}",
            format!(
                "{outer}, at line: 4, column: 10, not the `L` declared at line: 1, column: 6"
            ),
        ),
        (
            "type L = string;\nlet g = |z: i64| {\n    let h = |v: L| v;\n    \
             type L = i64;\n    h(z)\n}",
            format!(
                "{outer}, at line: 4, column: 10, not the `L` declared at line: 1, column: 6"
            ),
        ),
        (
            "let g = |z: i64| {\n    use n::*;\n    let f = |x: i64| { let b: L = 3; (b, x) };\n    \
             type L = i64;\n    f(z)\n}",
            format!(
                "{outer}, at line: 4, column: 10, not the `L` declared at line: 1, column: 6 in "
            ),
        ),
    ] {
        match ctx.rt.compile(ArcStr::from(source)).await {
            Ok(_) => anyhow::bail!("no warning for {source}"),
            Err(e) => {
                let e = format!("{e:#}");
                assert!(e.contains(&note), "{source}: {e}")
            }
        }
    }
    for source in [
        "type L = string;\nlet g = |z: i64| {\n    type L = i64;\n    \
         let f = |v: [i64, string]| select v { L as l => l, _ => 0 };\n    f(z)\n}",
        "let g = |z: i64| {\n    let f = |v: [i64, string]| select v { L as l => l, _ => 0 };\n    \
         type L = i64;\n    f(z)\n}",
        "type L = i64;\ntrait Later { val m: fn(self) -> i64 };\nimpl Later for L {\n    \
         let m = |s| { let f = |x: self| -> i64 x + 1; type L = string; f(s) }\n}",
        "trait B { val b: fn(self) -> i64 };\ntrait Bounded { val m: fn(self) -> i64 };\n\
         impl<'a: B> Bounded for Array<'a> {\n    \
         let m = |s| { let f = |x: self| -> i64 B::b(x[0]$); type B = string; f(s) }\n}",
    ] {
        let _quiet = ctx.rt.compile(ArcStr::from(source)).await?;
    }
    ctx.shutdown().await;
    Ok(())
}

modes!(a_later_block_type_beside_another_warns);

// A module's names are its own only while its statements compile: a
// type deleted with its module leaves its name to what else is in view,
// and the module is no longer in scope.
async fn a_deleted_modules_type_frees_its_name(mode: Mode) -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let files = [(
        netidx::path::Path::from("/n.gx"),
        VfsEntry::from(literal!("type Result<'a, 'b> = ['a, 'b]")),
    )];
    let resolver = VfsResolver::new(ahash::AHashMap::from_iter(files));
    let ctx = TestCtx::start(
        config(tx, crate::TEST_REGISTER, vec![resolver], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags() | CFlag::WarningsAreErrors),
    )
    .await?;
    let source = literal!("use n::*; let y: Result<i64, string> = error(\"e\")");
    let held = ctx.rt.compile(literal!("mod n")).await?;
    match ctx.rt.compile(source.clone()).await {
        Ok(_) => anyhow::bail!("the module's Result took an error"),
        Err(e) => {
            let e = format!("{e:#}");
            assert!(e.contains("Result<i64, string> does not contain Error<"), "{e}")
        }
    }
    drop(held);
    match ctx.rt.compile(source).await {
        Ok(_) => anyhow::bail!("a deleted module was still in scope"),
        Err(e) => {
            let e = format!("{e:#}");
            assert!(e.contains("no module `n` in scope"), "{e}")
        }
    }
    let _prelude =
        ctx.rt.compile(literal!("let y: Result<i64, string> = error(\"e\")")).await?;
    ctx.shutdown().await;
    Ok(())
}

modes!(a_deleted_modules_type_frees_its_name);

// A type name written in a body is what its definition's check resolved
// it to in every instance of the body: a dynamic module that imports a
// function of the instance reads the name where it is not in scope.
run!(
    a_name_written_in_an_instance_reaches_a_dynamic_module,
    r#"{
    type W = {x: i64};
    let show = |u: i64| {
        let unw = |w: W| -> i64 w.x;
        let status = mod d dynamic {
            sig { use super::unw; val s: fn(u: i64) -> i64 };
            source "let s = |u: i64| -> i64 super::unw({x: u})"
        };
        select status { error as e => "[e]", null as _ => "loaded" }
    };
    show(1)
}"#,
    prints(r#""loaded""#)
);

// A value of a named type whose parameter is bounded by a trait of its
// block goes to a function of another scope: the function's instance reads
// the name where neither the trait nor its impl is in scope, and the bound
// was held where the name was written.
run!(
    a_type_bounded_by_a_block_s_trait_reaches_a_function_outside,
    r#"{
    let f = |k| k;
    let r = f({
        type T<'a: Sh> = Array<'a>;
        trait Sh { val sh: fn(self) -> i64 };
        impl Sh for i64 { let sh = |c| c };
        let v: T<i64> = [1, 2];
        v
    });
    array::len(r)
}"#,
    is(Value::I64(2))
);

run!(
    a_type_bounded_by_a_block_s_trait_holds_its_bound_where_it_is_written,
    r#"{
    let f = |k| 0;
    f({
        trait Sh { val sh: fn(self) -> i64 };
        type T<'a: Sh> = Array<'a>;
        impl Sh for i64 { let sh = |c| c };
        let v: T<string> = ["a"];
        v
    })
}"#,
    refused("Sh does not contain string");
    FuseExpect::None
);
