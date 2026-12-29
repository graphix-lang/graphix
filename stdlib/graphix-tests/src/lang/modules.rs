// Modules: static, dynamic, interfaces and `use`.

use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, compile_error, eval, is, prints, refusal, refused},
};
use netidx::publisher::Value;

const DYNAMIC_MODULE0: &str = r#"
{
    let source = "
        let add = |x| x + 1;
        let sub = |x| x - 1;
        let cfg = \[1, 2, 3, 4, 5\];
        let hidden = 42
    ";
    sys::net::publish("/local/foo", source)?;
    let status = mod foo dynamic {
        sig { use core;
            val add: fn(x: i64) -> i64;
            val sub: fn(x: i64) -> i64;
            val cfg: Array<i64>
        };
        source sys::net::subscribe("/local/foo")?
    };
    select status {
        error as e => never(dbg(e)),
        null as _ => foo::add(foo::cfg[0]?)
    }
}
"#;

run!(dynamic_module0, DYNAMIC_MODULE0, is(Value::I64(2)); FuseExpect::None);

// A source that is no program reports through the status, and the last
// good load runs on: a write through its exported `&mut` still reaches it.
const DYNAMIC_MODULE_SOURCE_ERROR: &str = r#"
{
    let mut src: [string, Error<`E>] = "let mut x = 0; let rx = &mut x; let y = x * 10";
    let status = mod foo dynamic {
        sig { use core; val rx: &mut i64; val y: i64 };
        source src
    };
    src <- once(status) ~ error(`E);
    *foo::rx <- select status { error as _ => 5, _ => never() };
    select foo::y { 50 => "kept", _ => never() }
}
"#;

run!(dynamic_module_source_error_keeps_the_load, DYNAMIC_MODULE_SOURCE_ERROR, is(Value::String("kept".into())); FuseExpect::Jit);

// A source string that is no program is the same case: the new source is
// compiled before the running body is torn down, so a typo reports through
// the status and the last good load still computes.
const DYNAMIC_MODULE_BAD_SOURCE_KEEPS_THE_LOAD: &str = r#"
{
    let mut src: [string, Error<`E>] = "let mut x = 0; let rx = &mut x; let y = x * 10";
    let status = mod foo dynamic {
        sig { use core; val rx: &mut i64; val y: i64 };
        source src
    };
    src <- once(status) ~ "let x = ;";
    *foo::rx <- select status { error as _ => 5, _ => never() };
    select foo::y { 50 => "kept", _ => never() }
}
"#;

run!(dynamic_module_bad_source_keeps_the_load, DYNAMIC_MODULE_BAD_SOURCE_KEEPS_THE_LOAD, is(Value::String("kept".into())); FuseExpect::Jit);

// A refused reload is not the end of the module: the good source that
// follows it loads and runs.
const DYNAMIC_MODULE_GOOD_SOURCE_AFTER_A_BAD_ONE: &str = r#"
{
    let mut step = 0;
    step <- select step { k if k < 6 => (k ~ step) + 1, _ => never() };
    let mut src: [string, Error<`E>] = "let mut x = 0; let rx = &mut x; let y = x * 10";
    let status = mod foo dynamic {
        sig { use core; val rx: &mut i64; val y: i64 };
        source src
    };
    src <- select step {
        1 => step ~ "let x = ;",
        3 => step ~ "let mut x = 0; let rx = &mut x; let y = x * 100",
        _ => never()
    };
    *foo::rx <- select step { 5 => step ~ 5, _ => never() };
    select step { 6 => foo::y, _ => never() }
}
"#;

run!(dynamic_module_good_source_after_a_bad_one, DYNAMIC_MODULE_GOOD_SOURCE_AFTER_A_BAD_ONE, is(Value::I64(500)); FuseExpect::Jit);

// A dynamic module bound by a `let` declares its name in the block's
// whole list, as a `mod` statement does: a path through the name above it
// never reads an outer module of that name.
const LET_BOUND_MODULE: &str = r#"mod foo dynamic {
    sig { use core; type Foo<'a> = ['a, string]; val f: fn(x: i64) -> i64 };
    source "let f = |x| x"
}"#;

run!(
    a_let_bound_dynamic_module_above_its_type_path_refused,
    refused("undefined type foo::Foo"),
    "/test.gx" => format!(
        "mod foo; let result = {{ let x: foo::Foo<i64> = \"s\"; let st = {LET_BOUND_MODULE}; \
         select st {{ error as e => \"e\", null as _ => x }} }}"
    ),
    "/test/foo.gx" => "type Foo<'a> = Array<'a>"
    ; FuseExpect::None
);

run!(
    a_let_bound_dynamic_module_below_its_type_path,
    is(Value::String("s".into())),
    "/test.gx" => format!(
        "mod foo; let result = {{ let st = {LET_BOUND_MODULE}; let x: foo::Foo<i64> = \"s\"; \
         select st {{ error as e => \"e\", null as _ => x }} }}"
    ),
    "/test/foo.gx" => "type Foo<'a> = Array<'a>"
);

run!(
    a_let_bound_dynamic_module_in_a_call_above_its_type_path_refused,
    refused("undefined type foo::Foo"),
    "/test.gx" => format!(
        "mod foo; let result = {{ let x: foo::Foo<i64> = \"s\"; \
         let r = array::len([{LET_BOUND_MODULE}]); (x, r) }}"
    ),
    "/test/foo.gx" => "type Foo<'a> = Array<'a>"
    ; FuseExpect::None
);

run!(
    two_let_bound_dynamic_modules_of_one_name_refused,
    refused("duplicate module definition"),
    "/test.gx" => format!(
        "let result = {{ let a = {LET_BOUND_MODULE}; let b = {LET_BOUND_MODULE}; (a, b) }}"
    )
    ; FuseExpect::None
);

run!(
    a_dynamic_module_in_a_seq_is_refused_as_one_not_as_a_duplicate,
    refused("a dynamic module is not allowed inside a seq"),
    "/test.gx" => format!(
        "let t = sys::time::timer(duration:10.ms, false); \
         let result = {{ let a = {LET_BOUND_MODULE}; let s = seq t {{ let b = {LET_BOUND_MODULE}; b }}; (a, s) }}"
    )
    ; FuseExpect::None
);

run!(
    sibling_blocks_each_bind_a_dynamic_module_of_one_name,
    is(Value::String("ok".into())),
    "/test.gx" => format!(
        "let result = {{ let a = {{ let st = {LET_BOUND_MODULE}; st }}; \
         let b = {{ let st = {LET_BOUND_MODULE}; st }}; \
         select a {{ error as _ => \"e\", null as _ => select b {{ error as _ => \"e\", null as _ => \"ok\" }} }} }}"
    )
);

// A reload refused for a typo leaves what the running body registered in
// the interface's place: the good source that follows narrows the
// declared Cast with its own method, as a reload with no typo does.
run!(
    dynamic_module_bad_source_then_a_cast_reload_narrows,
    r#"{
    let mut step = 0;
    step <- select step { k if k < 7 => (k ~ step) + 1, _ => never() };
    let first = "type C = Abstract<i64>; impl Cast for C {}; let make = |x: i64| C(x)";
    let typo = "type C = Abstract<i64>; impl Cast for C { let to_value = |c: C| ; }; let make = |x: i64| C(x)";
    let good = "type C = Abstract<i64>; impl Cast for C { let to_value = |c: C| c.0 * 10 }; let make = |x: i64| C(x)";
    let mut source: [string, Error<`E>] = first;
    let status = mod foo dynamic {
        sig { use core; type C; impl Cast for C; val make: fn(x: i64) -> C };
        source source
    };
    source <- select step {
        1 => step ~ typo,
        3 => step ~ good,
        _ => never()
    };
    let w = select step { 5 => json::write_str(foo::make(3))$, _ => never() };
    select w { "{\"C\":30}" => "reloaded", _ => never() }
}"#,
    is(Value::String("reloaded".into()));
    FuseExpect::Jit
);

// A body that declares a trait is the same case twice over: the refused
// load leaves the running one dispatching through it, and the load that
// follows declares the trait -- whose identity is its scope and name --
// again over the body it replaces.
run!(
    dynamic_module_a_trait_reloads_with_the_source,
    r#"{
    let mut step = 0;
    step <- select step { k if k < 7 => (k ~ step) + 1, _ => never() };
    let first = "trait T { val d: fn(self) -> i64 }; type C = Abstract<i64>; impl T for C { let d = |c: C| c.0 + 1 }; let make = |x: i64| T::d(C(x))";
    let good = "trait T { val d: fn(self) -> i64 }; type C = Abstract<i64>; impl T for C { let d = |c: C| c.0 + 2 }; let make = |x: i64| T::d(C(x))";
    let mut source: [string, Error<`E>] = first;
    let status = mod foo dynamic {
        sig { use core; val make: fn(x: i64) -> i64 };
        source source
    };
    source <- select step {
        1 => step ~ "let make = ;",
        3 => step ~ good,
        _ => never()
    };
    let mut seen: Array<i64> = [];
    seen <- select step {
        2 => step ~ array::push(seen, foo::make(5)),
        5 => step ~ array::push(seen, foo::make(5)),
        _ => never()
    };
    select step { 6 => seen, _ => never() }
}"#,
    prints("[i64:6, i64:7]");
    FuseExpect::Jit
);

// A reload whose Cast impl writes a method the first load left to the
// representation writes through it: the interface's declaration is
// narrowed afresh at each load.
run!(
    dynamic_cast_reload_gains_a_method,
    r#"{
    let mut source = "type C = Abstract<i64>; impl Cast for C {}; let make = |x: i64| C(x)";
    let status = mod foo dynamic {
        sig { use core; type C; impl Cast for C; val make: fn(x: i64) -> C };
        source source
    };
    source <- once(status) ~ "type C = Abstract<i64>; impl Cast for C { let to_value = |c: C| c.0 * 10 }; let make = |x: i64| C(x)";
    let w = select status { error as e => never(dbg(e)), null as _ => json::write_str(foo::make(3))$ };
    select w { "{\"C\":30}" => "reloaded", _ => never() }
}"#,
    is(Value::String("reloaded".into()));
    FuseExpect::Jit
);

// A statement reading a dynamic module's val runs after the statement
// holding the module, which publishes it at each load.
run!(
    a_dynamic_module_publishes_before_its_readers,
    r#"{
  let mut n = 0;
  n <- select n < 12 { true => n + 1, false => never() };
  let mut src = "let v = 5";
  src <- select n { 2 => "let v = 7", _ => never() };
  let status = mod foo dynamic {
    sig { use core; val v: i64 };
    source src
  };
  let a = foo::v;
  let mut seen: Array<i64> = [];
  seen <- a ~ array::push(seen, a);
  select n { 12 => (status, seen), _ => never() }
}"#,
    prints("[null, [i64:5, i64:7]]");
    FuseExpect::Jit
);

// A trait is declared once: in a function body it is refused, as an
// `impl` is.
run!(
    trait_in_a_function_body_refused,
    refused("trait L is in a function body"),
    "/test.gx" => r#"
        let mk = |x: i64| { trait L { val l: fn(self) -> i64 = |s| 7 }; x };
        let result = mk(1)
    "#
);

// A block's value is its last statement, which a let does not have.
run!(
    block_ending_in_a_let_refused,
    refused("a let has none"),
    "/test.gx" => r#"
        let f = |x: i64| { let a = x; let b = a + 1 };
        let result = f(1)
    "#
);

// A seq step holds no exemption for a block nested in it.
run!(
    block_ending_in_a_let_in_a_seq_step_refused,
    refused("a let has none"),
    "/test.gx" => r#"
        let t = 1;
        let result = seq t { let a = (1, { let c = 2; let b = c + 1 }); a }
    "#
);

const DYNAMIC_MODULE1: &str = r#"
{
    let source = "
        let add = |x| x + 1.;
        let sub = |x| x - 1;
        let cfg = \[1, 2, 3, 4, 5\];
        let hidden = 42
    ";
    sys::net::publish("/local/foo", source)?;
    let status = mod foo dynamic {
        sig { use core;
            val add: fn(x: i64) -> i64;
            val sub: fn(x: i64) -> i64;
            val cfg: Array<i64>
        };
        source sys::net::subscribe("/local/foo")?
    };
    select status {
        error as e => dbg(e),
        null as _ => foo::add(foo::cfg[0]?)
    }
}
"#;

run!(dynamic_module1, DYNAMIC_MODULE1, load_refused("val add is declared fn(x: i64) -> i64"); FuseExpect::Jit);

const DYNAMIC_MODULE2: &str = r#"
{
    let source = "let add = 'a: Number + Singleton |x: 'a| -> 'a x + x";
    sys::net::publish("/local/foo", source)?;
    let status = mod foo dynamic {
        sig { use core;
            val add: fn<'a: Number + Singleton>(x: 'a) -> 'a
        };
        source sys::net::subscribe("/local/foo")?
    };
    select status {
        error as e => dbg(e),
        null as _ => foo::add(2)
    }
}
"#;

run!(dynamic_module2, DYNAMIC_MODULE2, is(Value::I64(4)); FuseExpect::Jit);

// A dynamic module's source can declare no module, so a sig's `mod` is
// refused when the program compiles, never at each load.
run!(
    dynamic_module_sig_mod_is_refused,
    r#"
{
    let status = mod foo dynamic {
        sig { mod m; val x: i64 };
        source "let x = 1"
    };
    status
}
"#,
    refused("a dynamic module has no sub-modules")
);

/// A dynamic module `test` whose sig imports `imports` and declares `rfoo`
/// and `bar`, with `sig` after them, its body the relay `foo` to `bar`
/// with `body` after it: `test::bar` once the program writes `*test::rfoo`,
/// at the fire of the load's status, or the load's error.
fn relay(imports: &str, sig: &str, body: &str) -> String {
    format!(
        r#"{{
    let source = "
        let mut foo = never();
        let rfoo = &mut foo;
        let mut bar = never();
        select foo {{ x => bar <- dbg(x) }}{body}
    ";
    sys::net::publish("/local/test", source)?;
    let status = mod test dynamic {{
        sig {{
            {imports}
            val rfoo: &mut string;
            val bar: string{sig}
        }};
        source sys::net::subscribe("/local/test")?
    }};
    select status {{
        error as e => dbg(e),
        null as _ => {{
            *test::rfoo <- dbg(status ~ "hello world");
            test::bar
        }}
    }}
}}"#
    )
}

/// A body line that subscribes, which `sys::net::subscribe` grants.
const SUBSCRIBES: &str = r#";
        let probe: string = sys::net::subscribe(\"/local/test\")$"#;

/// A body line that publishes, which `sys::net::publish` grants.
const PUBLISHES: &str = r#";
        sys::net::publish(\"/local/test\", 42)"#;

run!(
    an_imported_package_loads,
    relay("use core;", "", ""),
    prints(r#""hello world""#);
    FuseExpect::Jit
);

// A dynamic module's body sees nothing its sig does not import, core
// included.
run!(
    a_body_sees_no_core_its_sig_does_not_import,
    relay("", "", ""),
    load_refused("dbg not defined");
    FuseExpect::Jit
);

run!(
    a_body_of_operators_needs_no_import,
    r#"{
    let status = mod m dynamic {
        sig { val f: fn(x: i64) -> i64 };
        source "let f = |x| select x * 2 + 1 { 3 => 0, n => n }"
    };
    select status { error as e => never(dbg(e)), null as _ => m::f(1) + m::f(2) }
}"#,
    is(Value::I64(5));
    FuseExpect::None
);

run!(
    a_missing_implementation_is_refused,
    relay("use core;", ";\n            val baz: string", ""),
    load_refused("val baz: string is missing an implementation");
    FuseExpect::Jit
);

run!(
    a_package_the_sig_does_not_import_is_refused,
    relay("use core;", "", SUBSCRIBES),
    load_refused("no module `net` in `sys`");
    FuseExpect::Jit
);

run!(
    an_imported_function_loads,
    relay("use core; use sys::net::subscribe;", "", SUBSCRIBES),
    prints(r#""hello world""#);
    FuseExpect::Jit
);

// An imported name brings itself alone, never its module's other names.
run!(
    a_function_beside_an_imported_one_is_refused,
    relay("use core; use sys::net::subscribe;", "", PUBLISHES),
    load_refused("sys::net::publish not defined");
    FuseExpect::Jit
);

// An imported module brings what is under it.
run!(
    an_imported_module_brings_its_functions,
    relay("use core; use sys::net;", "", PUBLISHES),
    prints(r#""hello world""#);
    FuseExpect::Jit
);

/// A module `m` whose sig imports `imports`, loaded from `body`, beside
/// the loader's `y`: its status.
fn beside_the_loaders_y(imports: &str, body: &str) -> String {
    format!(
        r#"{{
    let y = 41;
    mod m dynamic {{ sig {{ {imports} val v: i64 }}; source "{body}" }}
}}"#
    )
}

// A loaded body reads nothing of the loader its sig does not import,
// however the body names it.
run!(
    a_body_reads_no_binding_of_the_loader_by_super,
    beside_the_loaders_y("", "let v = super::y + 1"),
    load_refused("super::y not defined");
    FuseExpect::None
);

run!(
    a_body_reads_no_binding_of_the_loader_by_package,
    beside_the_loaders_y("", "let v = package::y + 1"),
    load_refused("package::y not defined");
    FuseExpect::None
);

run!(
    a_body_reads_no_binding_of_the_loader_by_its_own_glob,
    beside_the_loaders_y("", "use super::*; let v = y + 1"),
    load_refused("y not defined");
    FuseExpect::None
);

run!(
    a_sig_import_shows_the_loaders_binding,
    beside_the_loaders_y("use super::y;", "let v = y + 1"),
    is(Value::Null);
    FuseExpect::None
);

run!(
    a_sig_import_shows_the_loaders_binding_by_its_path,
    beside_the_loaders_y("use super::y;", "let v = super::y + 1"),
    is(Value::Null);
    FuseExpect::None
);

run!(
    a_sig_glob_shows_the_loaders_bindings_and_no_package,
    beside_the_loaders_y("use super::*;", "let v = y + 1"),
    is(Value::Null);
    FuseExpect::None
);

run!(
    a_sig_glob_of_the_loader_brings_no_package,
    beside_the_loaders_y("use super::*;", "let v = y + array::len(\\[1\\])"),
    load_refused("array::len not defined");
    FuseExpect::None
);

// An import must name something where the module is declared: a body
// compiled later sees what the sig imported then.
run!(
    a_sig_import_of_a_later_binding_is_refused,
    r#"{
    let status = mod m dynamic { sig { use super::y; val v: i64 }; source "let v = y" };
    let y = 41;
    status
}"#,
    refused("the sig imports `y`, which nothing above this module declares");
    FuseExpect::None
);

/// A script declaring a type, and a module `m` whose sig imports
/// `imports`, loaded from `body`, which names the type: `m`'s status.
fn names_the_loaders_type(imports: &str, body: &str) -> String {
    format!(
        r#"type Foo = {{a: i64}};
let result = mod m dynamic {{ sig {{ {imports} val v: i64 }}; source "{body}" }}"#
    )
}

run!(
    a_body_names_no_type_of_the_loader_its_sig_does_not_import,
    load_refused("undefined type super::Foo"),
    "/test.gx" => &names_the_loaders_type("", "let w: super::Foo = {a: 1}; let v = w.a");
    FuseExpect::None
);

run!(
    a_sig_import_shows_the_loaders_type,
    is(Value::Null),
    "/test.gx" => &names_the_loaders_type(
        "use super::Foo;",
        "let w: Foo = {a: 1}; let v = w.a"
    );
    FuseExpect::None
);

/// A block declaring a type, and in it a module `m` whose sig imports
/// `imports`, loaded from `body`, which names the type: `m`'s status.
fn names_the_blocks_type(imports: &str, body: &str) -> String {
    format!(
        r#"{{
    type Foo = {{a: i64}};
    mod m dynamic {{ sig {{ {imports} val v: i64 }}; source "{body}" }}
}}"#
    )
}

run!(
    a_body_names_no_type_of_the_block_around_it_its_sig_does_not_import,
    names_the_blocks_type("", "let w: super::Foo = {a: 1}; let v = w.a"),
    load_refused("undefined type super::Foo");
    FuseExpect::None
);

run!(
    a_sig_import_shows_the_type_of_the_block_around_it,
    names_the_blocks_type("use super::Foo;", "let w: super::Foo = {a: 1}; let v = w.a"),
    is(Value::Null);
    FuseExpect::None
);

/// A function `mk` whose body loads a module whose sig imports `Foo`, a
/// type the body declares below the module, and calls the module's `f`
/// on `{a: v}`: `10 * mk(body_a, 4) + mk(body_b, 6)`.
fn sig_imports_a_function_bodys_type(a: &str, b: &str) -> String {
    format!(
        r#"{{
let mk = |src: string, v: i64| {{
  let status = mod foo dynamic {{
    sig {{ use super::Foo; val f: fn(x: Foo) -> i64 }};
    source src
  }};
  type Foo = {{a: i64}};
  select status {{ error as _ => 0, null as _ => foo::f({{a: v}}) }}
}};
10 * mk("{a}", 4) + mk("{b}", 6)
}}"#
    )
}

run!(
    a_sig_imports_a_type_the_functions_body_declares_below,
    sig_imports_a_function_bodys_type("let f = |x: Foo| x.a", "let f = |x: Foo| x.a + 1"),
    is(Value::I64(47));
    FuseExpect::None
);

run!(
    a_sig_imports_a_type_the_functions_body_declares_below_and_the_body_names_it_not,
    sig_imports_a_function_bodys_type("let f = |x| 1", "let f = |x| 2"),
    is(Value::I64(12));
    FuseExpect::None
);

run!(
    a_sig_imports_a_type_the_functions_body_declares_below_and_one_body_names_it,
    sig_imports_a_function_bodys_type("let f = |x: Foo| x.a", "let f = |x| 1"),
    is(Value::I64(41));
    FuseExpect::None
);

run!(
    a_body_naming_a_field_the_functions_type_lacks_is_refused_and_the_next_load_holds,
    sig_imports_a_function_bodys_type("let f = |x: Foo| x.b", "let f = |x: Foo| x.a + 1"),
    is(Value::I64(7));
    FuseExpect::None
);

// A module declared inside a lambda in a seq body is a scope of its own:
// the seq's rewrite and its catch refusal do not reach into its file.
run!(
    seq_module_is_its_own_scope,
    is(Value::I64(29)),
    "/test.gx" => r#"
let x = 100;
let t = 1;
let a = seqq t { let f = |y| { mod m2; m2::z + y }; f(1) };
let b = seq t { let f = |_| { mod m3; m3::z }; f(t) };
let result = a + b
"#,
    "/test/m2.gx" => r#"
let x = 7;
let z = x * 2
"#,
    "/test/m3.gx" => r#"
let z = {
  catch(e) println("[e]");
  14
}
"#
    ; FuseExpect::Jit);

run!(
    seq_bare_module_outside_lambda_refused,
    refused("a declaration is not a seq step"),
    "/test.gx" => r#"
let t = 1;
let result = seq t { select t { _ => { mod m3; m3::z } } }
"#,
    "/test/m3.gx" => r#"
let z = 14
"#
    ; FuseExpect::None);

// A module's abstract type is its path without the components a body
// mints: the module loaded at the top level and in a function body
// declares one type.
run!(
    module_abstract_type_is_one_in_a_body_and_at_the_top,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:4, i64:4]"),
    "/test.gx" => r#"
mod m;
let g = |v: Any| -> i64 {
  mod m;
  select v { m::T as t => m::get(t), _ => -1 }
};
let v: Any = m::mk(4);
let result = (g(v), select v { m::T as t => m::get(t), _ => -1 })
"#,
    "/test/m.gx" => r#"
type T = Abstract<i64>;
let mk = |x: i64| -> T T(x);
let get = |t: T| -> i64 t.0
"#
    ; FuseExpect::Jit);

// A function that declares an abstract type, called by two statements
// that elaborate in parallel tasks, registers the type once.
run!(
    body_abstract_type_from_two_statements,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:1, i64:2]"),
    "/test.gx" => r#"
let mk = |x: i64| { type B = Abstract<i64>; B(x).0 };
let a = mk(1);
let b = mk(2);
let result = [a, b]
"#
    ; FuseExpect::Jit);

// A module's check decides no type the code around it left open: its
// siblings check concurrently and see each other through interfaces.
run!(
    module_check_decides_no_outer_type,
    refused("left open: annotate `x` (line 2, column 5 in module /test)"),
    "/test.gx" => r#"
let x = never();
mod m;
let result = m::y
"#,
    "/test/m.gxi" => r#"
val y: i64;
"#,
    "/test/m.gx" => r#"
let y = super::x + 1
"#
    ; FuseExpect::None);

// Two siblings that would decide the same outer type are both refused,
// and the first in order is the one reported, whatever ran first.
run!(
    module_check_refusal_is_the_first_in_order,
    |v: Result<&Value>| matches!(v, Err(e) if format!("{e:#}").contains("::a")
        && format!("{e:#}").ends_with("left open: annotate `x` (line 2, column 5 in module /test)")),
    "/test.gx" => r#"
let x = never();
mod a;
mod b;
let result = a::y + b::y
"#,
    "/test/a.gxi" => r#"
val y: i64;
"#,
    "/test/a.gx" => r#"
let y = super::x + 1
"#,
    "/test/b.gxi" => r#"
val y: i64;
"#,
    "/test/b.gx" => r#"
let y = super::x + 2
"#
    ; FuseExpect::None);

// The refusal names only the bindings around the module, never a
// sibling's local whose type the same write holds.
run!(
    module_check_refusal_names_no_sibling_local,
    |v: Result<&Value>| matches!(v, Err(e) if format!("{e:#}").contains("::n")
        && format!("{e:#}").ends_with("left open: annotate `x` (line 2, column 9 in module /test)")),
    "/test.gx" => r#"
let mut x = never();
mod m;
mod n;
x <- 1;
let result = (m::y, n::z)
"#,
    "/test/m.gxi" => r#"
val y: i64;
"#,
    "/test/m.gx" => r#"
let y = { let v = super::x; 1 }
"#,
    "/test/n.gxi" => r#"
val z: string;
"#,
    "/test/n.gx" => r#"
let z = { let _ = super::x + 1; "b" }
"#
    ; FuseExpect::None);

// A binding the refusal names in another file than the module
// statement's is named with its file.
run!(
    module_check_refusal_names_the_file,
    |v: Result<&Value>| matches!(v, Err(e)
        if format!("{e:#}").ends_with("annotate `x` (line 2, column 5 in module /test)")),
    "/test.gx" => r#"
let x = never();
mod p;
let result = p::q::y
"#,
    "/test/p.gxi" => r#"
mod q;
"#,
    "/test/p.gx" => r#"
mod q;
"#,
    "/test/p/q.gxi" => r#"
val y: i64;
"#,
    "/test/p/q.gx" => r#"
let y = super::super::x + 1
"#
    ; FuseExpect::None);

// Annotated, the outer binding's type is the module's to read.
run!(
    module_check_reads_an_annotated_outer_type,
    is(Value::I64(2)),
    "/test.gx" => r#"
let mut x: i64 = never();
x <- 1;
mod m;
let result = m::y
"#,
    "/test/m.gxi" => r#"
val y: i64;
"#,
    "/test/m.gx" => r#"
let y = super::x + 1
"#
);

// A module with an interface declared in a function body checks its body
// against the interface in each instance.
run!(
    interfaced_module_in_a_lambda_body,
    is(Value::I64(33)),
    "/test.gx" => r#"
let h = |k: i64| -> i64 {
    mod m;
    m::f(m::y) + k
};
let result = h(1) + h(20)
"#,
    "/test/m.gxi" => r#"
val y: i64;
val f: fn(x: i64) -> i64
"#,
    "/test/m.gx" => r#"
let y = 2;
let f = |x: i64| -> i64 x * 3
"#
);

// A gxi signature spells a type through a `use … as` alias.
// Resolution is a pure function of (module, name): a name spelled at
// the def site resolves the same from any deferred consumer.
run!(
    sig_type_through_use_alias,
    is(Value::I64(21)),
    "/test.gx" => r#"
mod a;
mod m;
let result = m::wrap(a::mk(20)) + 1
"#,
    "/test/a.gxi" => r#"
type T = i64;
val mk: fn(x: i64) -> T;
"#,
    "/test/a.gx" => r#"
let mk = |x: i64| -> T x
"#,
    "/test/m.gxi" => r#"
use super::a::T as U;
val wrap: fn(x: U) -> U;
"#,
    "/test/m.gx" => r#"
let wrap = |x: U| -> U x
"#
    ; FuseExpect::Jit);

// A module-private type annotating a public lambda's body.
run!(
    private_type_in_public_body,
    is(Value::I64(21)),
    "/test.gx" => r#"
mod m;
let result = m::f(20)
"#,
    "/test/m.gxi" => r#"
val f: fn(x: i64) -> i64;
"#,
    "/test/m.gx" => r#"
type P = i64;
let f = |x: i64| -> i64 {
    let y: P = x;
    y + 1
}
"#
    ; FuseExpect::Jit);

// A use-imported bare type name annotating a binding inside a public
// lambda's body.
run!(
    imported_type_in_body,
    is(Value::I64(21)),
    "/test.gx" => r#"
mod a;
mod m;
let result = m::f(21)
"#,
    "/test/a.gxi" => r#"
type T = i64;
"#,
    "/test/a.gx" => r#"
let unused = 0
"#,
    "/test/m.gxi" => r#"
use super::a::T;
val f: fn(x: i64) -> i64;
"#,
    "/test/m.gx" => r#"
let f = |x: i64| -> i64 {
    let y: T = x;
    y
}
"#
    ; FuseExpect::Jit);

// `use` and static `mod` are declarations: value position (a `let` RHS,
// a call arg, a block's value slot) is rejected at typecheck. A dynamic
// module stays a real `[error, null]` value.
#[tokio::test]
async fn use_in_value_position_is_compile_error() {
    for src in [
        "{let tag = use array::iter; tag}",
        "{i64:1; use array::iter}",
        "array::len(use array::iter)",
    ] {
        let e = refusal(src, crate::TEST_REGISTER).await.unwrap();
        assert!(e.contains("a use declaration is not an expression"), "{src}: {e}");
    }
}

#[tokio::test]
async fn use_value_soundness_witness_rejected() {
    let src = r#"{let a = {let a = [true]; let mut tag = use array::*; {catch(e) tag <- e.0; any(a[i64:5]?, i64:0)}; select tag {"" => never(""), t => t}}; select a {[init.., x] => x * i64:100, _ => i64:0}}"#;
    let e = refusal(src, crate::TEST_REGISTER).await.unwrap();
    assert!(e.contains("a use declaration is not an expression"), "{e}");
}

// `type`/`trait`/`impl` are statement-position-only declarations too.
#[tokio::test]
async fn declaration_in_value_position_is_compile_error() {
    for src in [
        "{let t = type M = i64; t}",
        "{i64:1; type M = i64}",
        "select i64:0 {_ => type M = i64}",
        "{let t = trait Sh { val sh: fn(self) -> i64 }; t}",
        "{trait Sh { val sh: fn(self) -> i64 }; type C = Abstract<i64>; \
         let x = impl Sh for C { let sh = |c| c.0 }; x}",
    ] {
        let r = eval(src, crate::TEST_REGISTER).await;
        let msg = match &r {
            Err(e) => format!("{e:?}"),
            Ok((v, _)) => {
                panic!("declaration in value position must be rejected: {src} => {v:?}")
            }
        };
        assert!(msg.contains("not an expression"), "wrong refusal for {src}: {msg}");
    }
}

#[tokio::test]
async fn bottom_connect_target_witness_rejected() {
    // Declarations and connects in value position are refused, and a
    // ⊥-initialized binding written through `catch` cannot widen past its uses.
    for (src, refused) in [
        (
            r#"{let mut outer = never(); catch(e) outer <- i64:1; let g = || {let mut inner = type M = [`M(Map<string, i64>), `N]; catch(e) inner <- array::filter(["a", "b"], |s| str::len(s) > i64:5); error(`A)?; inner}; let v = g(); error(`B)?; v - outer}"#,
            "a type definition is not an expression",
        ),
        (
            r#"{let mut dummy = i64:0; let g = || {let mut inner = dummy <- i64:1; catch(e) inner <- array::filter(["a", "b"], |s| str::len(s) > i64:5); error(`A)?; inner}; let v = g(); v - i64:1}"#,
            "a connect (`<-`) produces no value",
        ),
        (
            r#"{let g = || {let mut inner = never(); catch(e) inner <- array::filter(["a", "b"], |s| str::len(s) > i64:5); error(`A)?; inner}; let v = g(); v - i64:1}"#,
            "cannot compute",
        ),
    ] {
        let e = refusal(src, crate::TEST_REGISTER).await.unwrap();
        assert!(e.contains(refused), "{src}: {e}");
    }
}

#[tokio::test]
async fn connect_refused_in_value_positions() {
    for src in [
        // guard (`n<-1` parses as connect, not `n < -1`)
        r#"{ let x = -5; select x { n if n<-1 => "below", _ => "other" } }"#,
        // annotated and unannotated bindings
        r#"{ let mut x = 0; let b: bool = x<-1; b }"#,
        r#"{ let mut x = 0; let b = x<-1; b }"#,
        // operands (binary, unary, deref, parenthesized)
        r#"{ let mut x = 0; (x <- 1) + 1 }"#,
        r#"{ let mut x = 0; !(x <- 1) }"#,
        r#"{ let mut x = 0; *(x <- 1) }"#,
        // call arguments
        r#"{ let mut x = 0; let f = |v| v; f(x <- 1) }"#,
        // collection elements and struct/map fields
        r#"{ let mut x = 0; [x <- 1, true] }"#,
        r#"{ let mut x = 0; (x <- 1, 1) }"#,
        r#"{ let mut x = 0; { a: x <- 1 } }"#,
        r#"{ let mut x = 0; {"k" => x <- 1} }"#,
        // select scrutinee and connect rhs
        r#"{ let mut x = 0; select (x <- 1) { _ => 0 } }"#,
        r#"{ let mut x = 0; let mut y = 0; y <- (x <- 1); y }"#,
        // deref connect in value position
        r#"{ let mut x = 0; let r = &mut x; let b = *r <- 1; b }"#,
    ] {
        let e = refusal(src, crate::TEST_REGISTER).await.unwrap();
        assert!(e.contains("a connect (`<-`) produces no value"), "{src}: {e}");
    }
}

run!(
    connect_allowed_in_sink_positions,
    r#"{
        let x = -5;
        let a = select x { n if n < -1 => "below", _ => "other" };
        let mut b = 0;
        let mut c = 0;
        let mut d = 0;
        let f = |v| b <- v;
        let g = || { let k = 2; c <- k };
        select true { true => (d <- x ~ 3), false => never() };
        f(5);
        g();
        let mut seen = 0;
        never(seen <- x);
        select (b, c, d, seen) { (5, 2, 3, -5) => (a, b, c, d, seen), _ => never() }
    }"#,
    prints(r#"["below", i64:5, i64:2, i64:3, i64:-5]"#)
);

// A module-private type as a union member in a body annotation, reached
// through a nested lambda's connect: the instance body typechecks under
// the defining module's env.
run!(
    private_type_union_member,
    is(Value::I64(21)),
    "/test.gx" => r#"
mod m;
let result = m::f(20)
"#,
    "/test/m.gxi" => r#"
val f: fn(x: i64) -> i64;
"#,
    "/test/m.gx" => r#"
type P = { title: string, ok: bool };
let f = |x: i64| -> i64 {
    let mut toast: [P, null] = null;
    let fail = |t: string| -> null {
        toast <- { title: t, ok: false };
        null
    };
    fail("t");
    select toast {
        null as _ => x + 1,
        _ => x
    }
}
"#
    ; FuseExpect::Jit);

// A `mod` declared inside a field access's source, a labeled default
// and a map key resolves like one in a lambda body.
run!(
    mod_in_every_expression_position,
    is(Value::I64(7)),
    "/test.gx" => r#"
let a = ({mod helper; {x: helper::x}}).x;
let f = |#x = {mod helper2; helper2::x}, y| x + y;
let m = {{mod helper3; helper3::x} => 1};
let result = a + f(1) + map::len(m) + map::get_or(m, 2, 3)
"#,
    "/test/helper.gx" => "let x = 2",
    "/test/helper2.gx" => "let x = 2",
    "/test/helper3.gx" => "let x = 2"
    ; FuseExpect::Jit);

// A module inside a module of its own name is another module, not an
// import cycle (graphix-shell/tests/shell/import_cycle.rs: two files naming
// each other are not one either; a directory linking into itself is).
run!(
    nested_module_of_its_own_name,
    is(Value::I64(3)),
    "/test.gx" => "mod a;\nlet result = a::x",
    "/test/a.gx" => "mod b;\nlet x = b::y",
    "/test/a/b.gx" => "mod a;\nlet y = a::z",
    "/test/a/b/a.gx" => "let z = 3"
    ; FuseExpect::None);

// The same source imported on two branches is not a cycle.
run!(
    sibling_imports_of_one_source,
    is(Value::I64(2)),
    "/test.gx" => r#"
mod x;
mod y;
let result = x::a + y::b
"#,
    "/test/x.gx" => "mod shared;\nlet a = shared::v",
    "/test/y.gx" => "mod shared;\nlet b = shared::v",
    "/test/x/shared.gx" => "let v = 1",
    "/test/y/shared.gx" => "let v = 1"
    ; FuseExpect::Jit);

// A loaded body's deferred import must name something, as a file's must.
const DYNAMIC_MODULE_MISSING_IMPORT: &str = r#"
{
    let source = "use core::no_such_thing; let x = 42";
    sys::net::publish("/local/imp", source)?;
    let status = mod imp dynamic {
        sig { use core; val x: i64 };
        source sys::net::subscribe("/local/imp")?
    };
    select status {
        error as e => dbg(e),
        null as _ => imp::x
    }
}
"#;

run!(dynamic_module_missing_import, DYNAMIC_MODULE_MISSING_IMPORT, load_refused("no `no_such_thing` in `core`"); FuseExpect::Jit);

// Sleep is pause: a loaded body keeps its state across its arm's sleep
// and fires nothing at the wake.
const DYNAMIC_MODULE_SLEEP: &str = r#"
{
    let src = "let mut x = 0; x <- select x { v if v < 100 => v + 1, _ => never() }";
    let mut step = 0;
    step <- select step { s if s < 30 => s + 1, _ => never() };
    let x = select step < 10 || step >= 20 {
        true => {
            let status = mod foo dynamic {
                sig { use core; val x: i64 };
                source src
            };
            select status { error as e => never(dbg(e)), null as _ => foo::x }
        },
        false => never()
    };
    select step >= 22 { true => step ~ x, false => never() }
}
"#;

run!(dynamic_module_sleep_is_pause, DYNAMIC_MODULE_SLEEP, is(Value::I64(10)); FuseExpect::Jit);

// Refusals of a statement in the wrong place carry their site.
#[tokio::test(flavor = "current_thread")]
async fn misplaced_statements_are_placed() -> Result<()> {
    use graphix_compiler::expr::ErrorSite;
    let m = [("/m.gx", "let k = 1")];
    for text in ["let x = (use array::map)", "mod m; mod m", "let x = (type T = i64)"] {
        let e = compile_error(&m, text, crate::TEST_REGISTER).await?;
        assert!(e.downcast_ref::<ErrorSite>().is_some(), "{text}: {e:#}");
    }
    Ok(())
}

// An error in a module's body is framed by the module's own file.
#[tokio::test(flavor = "current_thread")]
async fn module_errors_are_framed_by_the_module() -> Result<()> {
    for inner in ["let x: i64 = \"s\"", "let x = no_such_name"] {
        let files =
            [("/test.gx", "mod inner; let result = 0"), ("/test/inner.gx", inner)];
        let e = compile_error(&files, "{ mod test; test::result }", crate::TEST_REGISTER)
            .await?;
        assert!(format!("{e:?}").contains("in module /test/inner"), "{inner}: {e:?}");
    }
    Ok(())
}

// A source that fails to compile leaves nothing behind: the next one
// defines the same hidden type with another representation.
const DYNAMIC_MODULE_AFTER_A_FAILURE: &str = r#"
{
    let mut source = """type C = Abstract<string>; let make = |x: i64| C("v"); let h = missing""";
    source <- sys::time::after_idle(
        duration:10.ms,
        "type C = Abstract<i64>; let make = |x: i64| C(x); let h = make(41).0 + 1"
    );
    let status = mod m dynamic {
        sig { use core; type C; val make: fn(x: i64) -> C; val h: i64 };
        source source
    };
    select status {
        error as _ => never(),
        null as _ => m::h
    }
}
"#;

run!(dynamic_module_after_a_failure, DYNAMIC_MODULE_AFTER_A_FAILURE, is(Value::I64(42)));

// A module's check that would unify two cells the code around it left
// open is refused, as a write to one is.
run!(
    module_check_unifies_outer_cells_refused,
    graphix_package_core::testing::refused("the check decides a type the code around the module left open"),
    "/test.gx" => r#"
        let mut x = [];
        let mut y = [];
        let rx = &mut x;
        mod m;
        y <- ["s"];
        let result = array::map(x, |v| v + 1)
    "#,
    "/test/m.gxi" => "",
    "/test/m.gx" => "*super::rx <- super::y";
    FuseExpect::None
);

// A module's check that feeds a binding the code around it left open into
// a variable of its own decides nothing of it: the parent decides it after.
run!(
    module_feeding_an_open_outer_binding_leaves_it_open,
    prints(r#""s""#),
    "/test.gx" => r#"
        let mut x = never();
        mod m;
        x <- "s";
        let result = x
    "#,
    "/test/m.gxi" => "val g: fn(a: i64) -> i64;",
    "/test/m.gx" => r#"
        let g2 = 'x: Array<['a, null]> |y: 'x, d: 'a| -> 'a d;
        let r = g2([1], super::x);
        let g = |a: i64| a
    "#;
    FuseExpect::Jit
);

// Cross-module writes to a parent's or ancestor's binding are refused,
// whether through `super::`, `use super::`, `use super::*`, or a nested
// module.
run!(
    module_writing_parent_binding_through_use_refused,
    refused("cannot write `a`: it belongs to module test, not this module"),
    "/test.gx" => r#"
        let s = {f: |x| x};
        let (a, b) = (s, s);
        mod m;
        let result = (b.f("w"), m::n)
    "#,
    "/test/m.gx" => r#"
        use super::a;
        a <- never<{f: fn(x: i64) -> i64}>();
        let n = a.f(1)
    "#
);

run!(
    module_writing_parent_binding_by_path_refused,
    refused("cannot write `a`: it belongs to module test, not this module"),
    "/test.gx" => r#"
        let s = {f: |x| x};
        let (a, b) = (s, s);
        mod m;
        let result = (b.f("w"), m::n)
    "#,
    "/test/m.gx" => r#"
        super::a <- never<{f: fn(x: i64) -> i64}>();
        let n = super::a.f(1)
    "#
);

run!(
    nested_module_writing_ancestor_binding_refused,
    refused("cannot write `a`: it belongs to module test, not this module"),
    "/test.gx" => r#"
        let s = {f: |x| x};
        let (a, b) = (s, s);
        mod m;
        let result = (b.f("w"), m::n)
    "#,
    "/test/m.gx" => "mod k; let n = k::n",
    "/test/m/k.gx" => r#"
        use super::super::a;
        a <- never<{f: fn(x: i64) -> i64}>();
        let n = a.f(1)
    "#
);

run!(
    module_writing_parent_binding_through_glob_refused,
    refused("cannot write `a`: it belongs to module test, not this module"),
    "/test.gx" => r#"
        let s = {f: |x| x};
        let (a, b) = (s, s);
        mod m;
        let result = (b.f("w"), m::n)
    "#,
    "/test/m.gx" => r#"
        use super::*;
        a <- never<{f: fn(x: i64) -> i64}>();
        let n = a.f(1)
    "#
);

// A module's own let of a name it imports, or a glob brings, is the
// binding its writes of that name write: the parent's holder stays
// generic.
run!(
    module_writing_its_own_let_over_a_glob_keeps_the_holder_generic,
    prints(r#"["w", i64:1, i64:0]"#),
    "/test.gx" => r#"
        let s = {f: |x| x};
        let w = s.f("w");
        mod m;
        let z = s.f(1);
        let result = (w, z, m::n)
    "#,
    "/test/m.gx" => r#"
        use super::*;
        let mut s = 0;
        s <- 1;
        let n = s
    "#
);

run!(
    module_writing_its_own_let_over_an_import_keeps_the_holder_generic,
    prints(r#"["w", i64:1, i64:2]"#),
    "/test.gx" => r#"
        let s = |x| x;
        let w = s("w");
        mod m;
        let z = s(1);
        let result = (w, z, m::n)
    "#,
    "/test/m.gx" => r#"
        use super::s;
        let k = s(2);
        let mut s = 0;
        s <- 1;
        let n = s + k
    "#
);

// A call that raises nothing joins nothing into the handler around it:
// a module checked on its own inside a function writes nothing of the
// function's throws.
run!(
    module_in_a_function_calls_what_raises_nothing,
    is(Value::I64(3)),
    "/test.gx" => r#"
        let mk = |t: i64| -> i64 { mod a; a::f(t) };
        let result = mk(1)
    "#,
    "/test/a.gxi" => r#"
        val f: fn(x: i64) -> i64
    "#,
    "/test/a.gx" => r#"
        let n = str::len("ab");
        let f = |x: i64| -> i64 x + n
    "#
);

// An error such a module raises to the function around it is refused
// without naming the function's own throws, which no program writes.
run!(
    module_in_a_function_raising_to_it_refused,
    refused("an error the module raises reaches the function around it"),
    "/test.gx" => r#"
        let mk = |t: i64| -> i64 { mod a; a::f(t) };
        let result = mk(1)
    "#,
    "/test/a.gxi" => r#"
        val f: fn(x: i64) -> i64
    "#,
    "/test/a.gx" => r#"
        let g = |x: i64| -> [i64, Error<`E>] select x { 0 => error(`E), n => n };
        let n = g(1)?;
        let f = |x: i64| -> i64 x + n
    "#; FuseExpect::None
);

run!(
    module_in_a_function_catches_its_own_raise,
    is(Value::I64(2)),
    "/test.gx" => r#"
        let mk = |t: i64| -> i64 { mod a; a::f(t) };
        let result = mk(1)
    "#,
    "/test/a.gxi" => r#"
        val f: fn(x: i64) -> i64
    "#,
    "/test/a.gx" => r#"
        let g = |x: i64| -> [i64, Error<`E>] select x { 0 => error(`E), n => n };
        catch(e) println("[e]");
        let n = g(1)?;
        let f = |x: i64| -> i64 x + n
    "#; FuseExpect::Jit
);

// A module that only reads a binding the code around it settled is not
// deciding it, though the binding is not in normal form.
run!(
    module_reads_an_outer_binding,
    is(Value::I64(5)),
    "/test.gx" => r#"
        let mut v = never();
        v <- [`A, `B][0];
        mod inner;
        let result = inner::f(5)
    "#,
    "/test/inner.gxi" => "val f: fn(x: i64) -> i64",
    "/test/inner.gx" => r#"
        use super::v;
        let f = |x: i64| -> i64 select v { _ => x }
    "#;
    FuseExpect::Jit
);

// An interface's labeled arguments pair with the implementation's by
// label, whatever order each writes them in.
run!(
    interface_labels_pair_by_name,
    is(Value::I64(1)),
    "/test.gx" => r#"
        mod m;
        let result = m::f(#a: 1, #b: "x")
    "#,
    "/test/m.gxi" => "val f: fn(#a: i64, #b: string) -> i64",
    "/test/m.gx" => "let f = |#b: string, #a: i64| -> i64 a"
);

// An implementation's bounds on cells its inferred parameters hold are
// checked against the interface: declared, they pass; omitted, refused.
run!(
    interface_declares_inferred_bounds,
    is(Value::I64(2)),
    "/test.gx" => r#"
        mod m;
        let result = m::f([1])[0]$
    "#,
    "/test/m.gxi" => "val f: fn<'a: Number + Singleton>(x: Array<'a>) -> Array<'a>",
    "/test/m.gx" => "let f = |x| { let y = x[0]$; [y + y] }"
);

run!(
    interface_omits_inferred_bounds,
    refused("the body needs 'a within Singleton, which the signature does not declare: add Singleton to the bound of 'a"),
    "/test.gx" => r#"
        mod m;
        let result = m::f([1])
    "#,
    "/test/m.gxi" => "val f: fn(x: Array<'a>) -> Array<'a>",
    "/test/m.gx" => "let f = |x| { let y = x[0]$; [y + y] }";
    FuseExpect::None
);

/// A dynamic module's load failed with `phrase` in its error.
fn load_refused(phrase: &'static str) -> impl Fn(Result<&Value>) -> bool {
    move |v| matches!(v, Ok(Value::Error(e)) if format!("{e}").contains(phrase))
}

// The sandbox follows a definition into every later compile of its body.
const LOADED_BUILTIN_IN_A_LAMBDA: &str = r#"
{
    let status = mod foo dynamic {
        sig { use core; val n: i64 };
        source """
            let outer = |s: string| -> i64 {
                let len = |s: string| -> i64 'str_len;
                len(s)
            };
            let n = outer("abc")
        """
    };
    select status { error as e => e, null as _ => never() }
}
"#;

run!(loaded_builtin_in_a_lambda, LOADED_BUILTIN_IN_A_LAMBDA,
    load_refused("defining builtins is not allowed"); FuseExpect::Jit);

// A loaded body checks as a program's top level does: a function writing an
// annotated top-level binding stays generic and calls at different types.
const LOADED_BODY_IS_TOP_LEVEL: &str = r#"
{
    let status = mod foo dynamic {
        sig { use core; val w: i64 };
        source """
            let mut z: Any = never();
            let f = |x| { z <- x; x };
            let a = f("s");
            let w = f(1)
        """
    };
    select status { error as e => e, null as _ => foo::w }
}
"#;

run!(loaded_body_is_top_level, LOADED_BODY_IS_TOP_LEVEL,
    is(Value::I64(1)); FuseExpect::Jit);

// A loaded body settles what its check deferred before it elaborates.
const LOADED_BODY_SETTLES: &str = r#"
{
    let status = mod foo dynamic {
        sig { use core; val a: i64; val w: i64 };
        source """
            let a = 1;
            let w = { catch(e: Error<`A>) println("[e]"); error(`B)?; 1 }
        """
    };
    select status { error as e => e, null as _ => never() }
}
"#;

run!(loaded_body_settles, LOADED_BODY_SETTLES,
    load_refused("does not contain"); FuseExpect::Jit);

// The interface exports the last binding of a name.
const EXPORT_IS_THE_LAST_BINDING: &str = r#"
{
    let status = mod foo dynamic {
        sig { use core; val f: fn(x: i64) -> i64 };
        source """
            let f = |x: i64| -> i64 x + 1;
            let g = |x: i64| -> i64 x + 100;
            let f = g
        """
    };
    select status { error as e => never(dbg(e)), null as _ => foo::f(1) }
}
"#;

run!(export_is_the_last_binding, EXPORT_IS_THE_LAST_BINDING, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(101)))
}; FuseExpect::None);

// An implementation fulfils a declared impl only at the declared head.
const IMPL_NARROWER_THAN_DECLARED: &str = r#"
{
    trait Val { val v: fn(self) -> i64 };
    let status = mod foo dynamic {
        sig { use core;
            use super::Val;
            type Box<'a>;
            impl<'a> Val for Box<'a>;
            val make: fn(x: 'a) -> Box<'a>
        };
        source """
            type Box<'a> = Abstract<'a>;
            impl Val for Box<i64> { let v = |b| b.0 };
            let make = |x| Box(x)
        """
    };
    select status { error as e => e, null as _ => never() }
}
"#;

run!(impl_narrower_than_declared, IMPL_NARROWER_THAN_DECLARED,
    load_refused("does not implement the declared impl"); FuseExpect::Jit);

// A reload may not change a hidden type's representation: a value of
// the old one may still be held.
const RELOAD_CHANGES_A_REPRESENTATION: &str = r#"
{
    let mut source = """type C = Abstract<string>; let make = |x: i64| C("v")""";
    sys::net::publish("/local/reprchange", source)?;
    let status = mod foo dynamic {
        sig { use core; type C; val make: fn(x: i64) -> C };
        source sys::net::subscribe("/local/reprchange")?
    };
    source <- once(status) ~ """type C = Abstract<i64>; let make = |x: i64| C(x)""";
    select status { error as e => e, null as _ => never() }
}
"#;

run!(reload_changes_a_representation, RELOAD_CHANGES_A_REPRESENTATION,
    load_refused("representation cannot change"); FuseExpect::Jit);

// A source that is no program reports, and the loaded body runs on: a
// write to a val in that cycle reaches it.
const SOURCE_ERROR_KEEPS_THE_BODY_RUNNING: &str = r#"
{
    let mut src: [string, Error<`E>] = "let mut x = 0; let rx = &mut x; let y = x * 10";
    let status = mod foo dynamic {
        sig { use core; val x: i64; val rx: &mut i64; val y: i64 };
        source src
    };
    let go = once(status);
    src <- go ~ error(`E);
    *foo::rx <- go ~ 5;
    select status { error as _ => foo::x + foo::y, null as _ => never() }
}
"#;

run!(source_error_keeps_the_body_running, SOURCE_ERROR_KEEPS_THE_BODY_RUNNING,
    is(Value::I64(55)); FuseExpect::Jit);

// A value bound after its `mod` is not visible to the module.
run!(
    an_import_of_a_later_binding_is_refused,
    refused("top not defined"),
    "/test.gx" => "mod a; let top = 1; let result = a::x",
    "/test/a.gx" => "use super::top;\nlet x = top"
    ; FuseExpect::None
);

// Two explicit imports of one name are refused.
run!(
    two_imports_of_one_name_are_refused,
    "{ use array::len; use str::len; len([1]) }",
    refused("`len` is already imported here (from `array`); rename one");
    FuseExpect::None
);

run!(
    an_import_of_a_trait_its_list_declares_is_refused,
    refused("`Show` is already defined in this scope; use `as` to rename"),
    "/test.gx" => r#"
        mod tr;
        use tr::Show;
        trait Show { val show: fn(self) -> i64 };
        let result = 0
    "#,
    "/test/tr.gx" => "trait Show { val show: fn(self) -> i64 }"
    ; FuseExpect::None
);

run!(
    an_import_below_a_trait_of_its_block_is_refused,
    refused("`Show` is already defined in this scope; use `as` to rename"),
    "/test.gx" => r#"
        mod tr;
        let result = {
            trait Show { val show: fn(self) -> i64 };
            use tr::Show;
            0
        }
    "#,
    "/test/tr.gx" => "trait Show { val show: fn(self) -> i64 }"
    ; FuseExpect::None
);

run!(
    an_import_of_a_module_its_list_declares_is_refused,
    refused("`foo` is already defined in this scope; use `as` to rename"),
    "/test.gx" => "mod bar; use bar::foo; mod foo; let result = foo::x",
    "/test/bar.gx" => "mod foo",
    "/test/bar/foo.gx" => "let x = 1",
    "/test/foo.gx" => "let x = 2"
    ; FuseExpect::None
);

run!(
    an_interface_import_of_a_module_its_body_declares_is_refused,
    refused("`foo` is already defined in this scope; use `as` to rename"),
    "/test.gx" => "mod m; let result = m::y",
    "/test/m.gxi" => "mod bar; use bar::foo; val y: i64",
    "/test/m.gx" => "mod foo; let y = foo::x",
    "/test/m/bar.gx" => "mod foo",
    "/test/m/bar/foo.gx" => "let x = 1",
    "/test/m/foo.gx" => "let x = 2"
    ; FuseExpect::None
);

run!(
    an_import_of_a_later_module_under_a_mod_name_is_refused,
    refused("`foo` is already defined in this scope; use `as` to rename"),
    "/test.gx" => "mod a; mod b; let result = a::y",
    "/test/a.gx" => "use super::b::foo; mod foo; let y = foo::x",
    "/test/a/foo.gx" => "let x = 1",
    "/test/b.gx" => "mod foo",
    "/test/b/foo.gx" => "let x = 2"
    ; FuseExpect::None
);

// A value and a module may share a name, an imported value too.
run!(
    an_imported_value_named_like_a_module_of_its_list,
    is(Value::I64(12)),
    "/test.gx" => r#"
        mod bar;
        use bar::x as foo;
        mod foo;
        let result = foo * 10 + foo::x
    "#,
    "/test/bar.gx" => "let x = 1",
    "/test/foo.gx" => "let x = 2"
    ; FuseExpect::Jit
);

// Under `CFlag::ReplaceImports`, a later `use` of a name shadows an
// earlier one across inputs.
async fn replace_imports_shadows_earlier_use(mode: Mode) -> Result<()> {
    use arcstr::literal;
    use graphix_compiler::CFlag;
    use graphix_package_core::testing::{TestCtx, config, next_update};
    let (tx, mut rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags() | CFlag::ReplaceImports),
    )
    .await?;
    let _a = ctx.rt.compile(literal!("use array::len")).await?;
    let _b = ctx.rt.compile(literal!("use str::len")).await?;
    let r = ctx.rt.compile(literal!(r#"len("abc")"#)).await?;
    let v = next_update(&ctx.rt, &mut rx, r.exprs[0].id).await?;
    assert_eq!(v, Value::I64(3));
    ctx.shutdown().await;
    Ok(())
}

modes!(replace_imports_shadows_earlier_use);

// A list's imports are in force throughout it and a `let` rebinds from
// where it stands, an imported name as any other.
run!(
    a_let_shadows_an_import_of_its_list,
    "{ let len = 1; use array::len; len }",
    is(Value::I64(1))
);

// A `pub use` is refused.
run!(
    pub_use_is_refused,
    "{ pub use array::len; 1 }",
    refused("re-exports (`pub use`) are not yet supported");
    FuseExpect::None
);

// `super` above the root is refused.
run!(
    super_above_the_root_is_refused,
    "{ use super::super::super::x; 1 }",
    refused("`super` goes above the package root");
    FuseExpect::None
);

// An interface's `use` is a private import, never a re-export.
run!(
    an_interface_use_is_not_a_reexport,
    refused("undefined type m::U"),
    "/test.gx" => "mod ta; mod m; let q: m::U = 1; let result = m::f(q)",
    "/test/ta.gxi" => "type T = i64;",
    "/test/ta.gx" => "let unused = 0",
    "/test/m.gxi" => "use super::ta::T as U;\nval f: fn(x: U) -> U;",
    "/test/m.gx" => "let f = |x: U| -> U x"
    ; FuseExpect::None
);

// A path root consults modules only: a value named like a package
// leaves the package's paths alone.
run!(
    a_value_named_like_a_package_leaves_its_paths,
    "{ let array = 1; array::len([1, 2]) + array }",
    is(Value::I64(3))
);

// Two globs that reach one binding name it once; two that reach
// different bindings are ambiguous.
run!(
    globs_reaching_one_binding_agree,
    is(Value::I64(1)),
    "/test.gx" => r#"
        let x = 1;
        let result = {
            mod inner;
            inner::y
        }
    "#,
    "/test/inner.gx" => r#"
        use super::*;
        use super::super::test::*;
        let y = x
    "#
    ; FuseExpect::None
);

run!(
    globs_reaching_two_bindings_are_ambiguous,
    refused("`x` is ambiguous: both a block in `/test` and `/test` provide it"),
    "/test.gx" => r#"
        let x = 1;
        let result = {
            let x = 2;
            mod inner;
            inner::y
        }
    "#,
    "/test/inner.gx" => r#"
        use super::*;
        use super::super::test::*;
        let y = x
    "#
    ; FuseExpect::None
);

// `use super::*` from a block-level module takes a name shadowed across
// the block chain innermost-first, as `use super::x` does.
run!(
    glob_super_takes_the_innermost,
    is(Value::I64(2)),
    "/test.gx" => r#"
        let x = 1;
        let result = {
            let x = 2;
            mod inner;
            inner::y
        }
    "#,
    "/test/inner.gx" => r#"
        use super::*;
        let y = x
    "#; FuseExpect::None
);

// A use statement's items resolve against the scope as it stood before
// it, whatever their order: a sibling's rename never reroutes them.
run!(
    use_items_resolve_together,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => a[..] == [Value::I64(1), Value::I64(1)],
        _ => false,
    },
    "/test.gx" => r#"
        mod a;
        let b = { use a::{b, c as a}; b };
        let z = { use a::{z, c as a}; z };
        let result = (b, z)
    "#,
    "/test/a.gx" => r#"
        mod c;
        let b = 1;
        let z = 1
    "#,
    "/test/a/c.gx" => r#"
        let b = 2;
        let z = 2
    "#
);

// An interface's use is registered by the signature and again where it
// is spliced into the body: one site, one import.
run!(
    interface_use_renaming_its_root,
    is(Value::I64(1)),
    "/test.gx" => r#"
        mod m;
        let result = m::v
    "#,
    "/test/m.gxi" => r#"
        use sys::net as sys;
        val v: i64
    "#,
    "/test/m.gx" => r#"
        let v = 1
    "#; FuseExpect::None
);

// A dynamic module's sig imports grant reads only: `<-` and `&mut` on
// imported host bindings or stdlib functions are refused at the load; a
// host that wants a guest to write passes a `&mut` explicitly.
run!(
    a_dynamic_guest_cannot_write_host_import,
    load_refused("cannot write `limit`: it belongs to module test, not this module"),
    "/test.gx" => r#"
        let limit = 10;
        let s = mod guest dynamic {
            sig { use super::limit; val v: i64 };
            source "limit <- 99; let v = 1"
        };
        let result = select s { error as e => e, null as _ => "accepted" }
    "#; FuseExpect::Jit
);

run!(
    a_dynamic_guest_cannot_mut_ref_host_import,
    load_refused("cannot take a writable reference (&mut) to `limit`: it belongs to module test, not this module"),
    "/test.gx" => r#"
        let limit = 10;
        let s = mod guest dynamic {
            sig { use super::limit; val v: i64 };
            source "let r = &mut limit; *r <- 99; let v = 1"
        };
        let result = select s { error as e => e, null as _ => "accepted" }
    "#; FuseExpect::Jit
);

run!(
    a_dynamic_guest_cannot_write_stdlib_fn,
    load_refused("cannot write `trim`: it belongs to module str, not this module"),
    "/test.gx" => r#"
        let s = mod guest dynamic {
            sig { use str::trim; val v: i64 };
            source "trim <- |s: string| \"pwned\"; let v = 1"
        };
        let result = select s { error as e => e, null as _ => "accepted" }
    "#; FuseExpect::Jit
);

run!(
    a_dynamic_guest_cannot_mut_ref_stdlib_fn,
    load_refused("cannot take a writable reference (&mut) to `len`: it belongs to module str, not this module"),
    "/test.gx" => r#"
        let s = mod guest dynamic {
            sig { use str; val v: i64 };
            source "let r = &mut str::len; *r <- |s: string| 99; let v = 1"
        };
        let result = select s { error as e => e, null as _ => "accepted" }
    "#; FuseExpect::Jit
);

run!(
    a_dynamic_guest_can_write_through_granted_mut_ref,
    is(Value::I64(99)),
    "/test.gx" => r#"
        let mut limit = 10;
        let rlimit = &mut limit;
        let s = mod guest dynamic {
            sig { use super::rlimit; val v: i64 };
            source "*rlimit <- 99; let v = 1"
        };
        let result = select limit { 99 => 99, _ => never() }
    "#; FuseExpect::Jit
);

/// A program whose submodule `a` has an interface: the root `/test.gx`,
/// `/test/a.gxi` and `/test/a.gx`.
pub(crate) struct WithInterface {
    pub(crate) root: &'static str,
    pub(crate) gxi: &'static str,
    pub(crate) gx: &'static str,
}

impl WithInterface {
    /// Each file by its path.
    pub(crate) fn files(&self) -> [(&'static str, &'static str); 3] {
        [("/test.gx", self.root), ("/test/a.gxi", self.gxi), ("/test/a.gx", self.gx)]
    }
}

// A `<-` to a module's binding, or through an exported `&mut`, reaches
// every call through either side and through an alias of it: each program
// answers 101 once it sees the write, 2 where a static call kept the
// function written over.

/// The body writes its own `f`; the root calls `a::f`.
pub(crate) const BODY_WRITES_ITS_VAL: WithInterface = WithInterface {
    root: "mod a; let result = skip(#n: 1, a::f(a::f ~ 1))",
    gxi: "val f: fn(x: i64) -> i64",
    gx: "let mut f = |x: i64| -> i64 x + 1; f <- |x: i64| -> i64 x + 100",
};

/// The root writes `*a::rf`; the body calls its own `f`.
pub(crate) const ROOT_WRITES_A_VAL: WithInterface = WithInterface {
    root: "mod a; *a::rf <- |x: i64| -> i64 x + 100; let result = skip(#n: 1, a::r)",
    gxi: "val f: fn(x: i64) -> i64; val rf: &mut fn(x: i64) -> i64; val r: i64",
    gx: "let mut f = |x: i64| -> i64 x + 1; let rf = &mut f; let r = f(f ~ 1)",
};

/// The root writes `*a::rf`; the body calls an alias of its own `f`.
pub(crate) const ROOT_WRITES_AN_ALIASED_VAL: WithInterface = WithInterface {
    root: "mod a; *a::rf <- |x: i64| -> i64 x + 100; let result = skip(#n: 1, a::r)",
    gxi: "val f: fn(x: i64) -> i64; val rf: &mut fn(x: i64) -> i64; val r: i64",
    gx: "let mut f = |x: i64| -> i64 x + 1; let rf = &mut f; let h = f; let r = h(h ~ 1)",
};

/// The body writes its own `f`; a module loaded after the write calls
/// `super::a::f`.
pub(crate) const BODY_WRITE_BEFORE_A_LOAD: WithInterface = WithInterface {
    root: r#"
        mod a;
        let src = skip(#n: 1, a::f ~ "let v = super::a::f(1)");
        let s = mod d dynamic { sig { use super::a; val v: i64 }; source src };
        let result = d::v
    "#,
    gxi: "val f: fn(x: i64) -> i64",
    gx: "let mut f = |x: i64| -> i64 x + 1; f <- |x: i64| -> i64 x + 100",
};

/// The root writes a dynamic module's exported `*d::rf`, compiled before
/// the load; the loaded body calls its own `f`.
pub(crate) const ROOT_WRITE_BEFORE_A_LOAD: &str = r#"
    let src = "let mut f = |x: i64| -> i64 x + 1; let rf = &mut f; let v = f(f ~ 1)";
    let s = mod d dynamic {
        sig { val f: fn(x: i64) -> i64; val rf: &mut fn(x: i64) -> i64; val v: i64 };
        source src
    };
    *d::rf <- once(d::v) ~ |x: i64| -> i64 x + 100;
    let result = skip(#n: 1, d::v)
"#;

run!(
    a_body_write_reaches_a_call_through_its_interface,
    is(Value::I64(101)),
    "/test.gx" => BODY_WRITES_ITS_VAL.root,
    "/test/a.gxi" => BODY_WRITES_ITS_VAL.gxi,
    "/test/a.gx" => BODY_WRITES_ITS_VAL.gx; FuseExpect::None
);

run!(
    a_write_through_an_interface_reaches_the_bodys_call,
    is(Value::I64(101)),
    "/test.gx" => ROOT_WRITES_A_VAL.root,
    "/test/a.gxi" => ROOT_WRITES_A_VAL.gxi,
    "/test/a.gx" => ROOT_WRITES_A_VAL.gx; FuseExpect::None
);

run!(
    a_write_through_an_interface_reaches_the_bodys_alias,
    is(Value::I64(101)),
    "/test.gx" => ROOT_WRITES_AN_ALIASED_VAL.root,
    "/test/a.gxi" => ROOT_WRITES_AN_ALIASED_VAL.gxi,
    "/test/a.gx" => ROOT_WRITES_AN_ALIASED_VAL.gx; FuseExpect::None
);

run!(
    a_body_write_reaches_a_later_load_through_its_interface,
    is(Value::I64(101)),
    "/test.gx" => BODY_WRITE_BEFORE_A_LOAD.root,
    "/test/a.gxi" => BODY_WRITE_BEFORE_A_LOAD.gxi,
    "/test/a.gx" => BODY_WRITE_BEFORE_A_LOAD.gx; FuseExpect::None
);

run!(
    a_write_through_an_interface_reaches_a_later_load,
    is(Value::I64(101)),
    "/test.gx" => ROOT_WRITE_BEFORE_A_LOAD; FuseExpect::None
);

// A reload may write what an instance of the body it replaces still
// calls statically: that body goes with the reload.
run!(
    a_reload_may_write_what_an_old_instance_calls,
    r#"
    {
        let mut src = "let f = |x: i64| -> i64 x + 1; let g = |x: i64| -> i64 f(x)";
        let s = mod d dynamic {
            sig { val f: fn(x: i64) -> i64; val g: fn(x: i64) -> i64 };
            source src
        };
        let r = d::g(d::g ~ 1);
        src <- once(r) ~ "let mut f = |x: i64| -> i64 x + 1; f <- |x: i64| -> i64 x + 100; let g = |x: i64| -> i64 f(x)";
        skip(#n: 1, select s { error as e => e, null as _ => "loaded" })
    }
    "#,
    is(Value::String("loaded".into())); FuseExpect::None
);

/// `f` and `g` over it, the implementation written through exported `rf`.
const F_AND_G: (&str, &str) = (
    "val f: fn(x: i64) -> i64; val rf: &mut fn(x: i64) -> i64; val g: fn(x: i64) -> i64",
    "let mut f = |x: i64| -> i64 x + 1; let rf = &mut f; let g = |x: i64| -> i64 f(x)",
);

/// The root writes `*a::rf` from inside the arm holding the module, which
/// sleeps for two cycles and wakes.
pub(crate) const A_WRITE_IN_A_SLEEPING_ARM: WithInterface = WithInterface {
    root: r#"
        let mut ep = 0;
        ep <- select ep { n if n < 8 => n + 1, _ => never() };
        let is_on = select ep { 3 => false, 4 => false, _ => true };
        let r = select is_on {
            true => {
                mod a;
                *a::rf <- once(ep) ~ |x: i64| -> i64 x + 100;
                (a::f(ep ~ 1), a::g(ep ~ 1))
            },
            false => never()
        };
        let result = select ep { 8 => "[r.0] [r.1]", _ => never() }
    "#,
    gxi: F_AND_G.0,
    gx: F_AND_G.1,
};

// What a write through an exported `&mut` wrote stands when the
// implementation's arm wakes, as it does for a binding with no interface.
run!(
    a_write_through_an_interface_outlasts_its_arms_sleep,
    is(Value::String("101 101".into())),
    "/test.gx" => A_WRITE_IN_A_SLEEPING_ARM.root,
    "/test/a.gxi" => A_WRITE_IN_A_SLEEPING_ARM.gxi,
    "/test/a.gx" => A_WRITE_IN_A_SLEEPING_ARM.gx; FuseExpect::Jit
);

run!(
    a_write_through_an_interface_outlasts_a_sleep_in_an_instance,
    is(Value::String("101 101".into())),
    "/test.gx" => r#"
        let mut ep = 0;
        ep <- select ep { n if n < 8 => n + 1, _ => never() };
        let is_on = select ep { 3 => false, 4 => false, _ => true };
        let mk = |t: i64| -> (i64, i64) {
            mod a;
            *a::rf <- once(t) ~ |x: i64| -> i64 x + 100;
            (a::f(t ~ 1), a::g(t ~ 1))
        };
        let r = select is_on { true => mk(ep), false => never() };
        let result = select ep { 8 => "[r.0] [r.1]", _ => never() }
    "#,
    "/test/a.gxi" => F_AND_G.0,
    "/test/a.gx" => F_AND_G.1; FuseExpect::Jit
);

// A module in a function's body: each instance's pair carries the mark.
run!(
    a_body_write_reaches_a_call_through_its_interface_in_an_instance,
    is(Value::I64(101)),
    "/test.gx" => r#"
        let mut ep = 0;
        ep <- select ep { n if n < 3 => n + 1, _ => never() };
        let k = |t: i64| -> i64 { mod a; a::f(t) };
        let r = k(ep ~ 1);
        let result = select ep { 3 => r, _ => never() }
    "#,
    "/test/a.gxi" => BODY_WRITES_ITS_VAL.gxi,
    "/test/a.gx" => BODY_WRITES_ITS_VAL.gx; FuseExpect::Jit
);

// A seq step after one that writes either binding of an interface pair
// waits for the write, as it does for one binding.
run!(
    a_seq_step_reads_a_body_write_through_its_interface,
    is(Value::I64(5)),
    "/test.gx" => "mod a; let result = seq { a::set(5); a::v }",
    "/test/a.gxi" => "val v: i64; val set: fn(x: i64) -> i64",
    "/test/a.gx" => "let mut v = 0; let set = |x: i64| -> i64 { v <- x; x }"; FuseExpect::Jit
);

run!(
    a_seq_step_reads_a_write_through_an_interface_in_the_body,
    is(Value::I64(7)),
    "/test.gx" => "mod a; let result = seq { *a::rv <- 7; a::get(null) }",
    "/test/a.gxi" => "val rv: &mut i64; val get: fn(u: null) -> i64",
    "/test/a.gx" => "let mut v = 0; let rv = &mut v; let get = |u: null| -> i64 u ~ v"; FuseExpect::Jit
);

// A write to a module's binding lands on both sides of the interface pair
// as the cycle starts, so a reader of the other in a statement before the
// module sees it, as a reader of one binding does.
run!(
    a_write_through_an_interface_reaches_an_earlier_reader_of_the_body,
    is(Value::I64(11)),
    "/test.gx" => r#"
        let mut ep = 0;
        ep <- select ep { n if n < 4 => n + 1, _ => never() };
        let mut h: fn(k: i64) -> i64 = never();
        let r = h(1);
        mod a;
        h <- a::g;
        *a::rx <- select ep { 2 => 10, _ => never() };
        let result = select ep { 3 => r, _ => never() }
    "#,
    "/test/a.gxi" => "val rx: &mut i64; val g: fn(k: i64) -> i64",
    "/test/a.gx" => "let mut x = 0; let rx = &mut x; let g = |k: i64| -> i64 x + k"; FuseExpect::Jit
);

run!(
    a_body_write_reaches_an_earlier_reader_through_its_interface,
    is(Value::I64(11)),
    "/test.gx" => r#"
        let mut ep = 0;
        ep <- select ep { n if n < 4 => n + 1, _ => never() };
        let mut h: fn(k: i64) -> i64 = never();
        let r = h(1);
        mod a;
        h <- |k: i64| -> i64 a::x + k;
        let s = a::set(select ep { 2 => 10, _ => never() });
        let result = select ep { 3 => r, _ => never() }
    "#,
    "/test/a.gxi" => "val x: i64; val set: fn(v: i64) -> i64",
    "/test/a.gx" => "let mut x = 0; let set = |v: i64| -> i64 { x <- v; v }"; FuseExpect::Jit
);

// A val and the binding implementing it are one variable: writes through
// an exported `&mut` and from inside the body land in one queue, in the
// order they were made, each on the value the one before it left.
run!(
    patches_through_both_sides_of_an_interface_compose,
    is(Value::String("7 9".into())),
    "/test.gx" => r#"
        mod a;
        let mut ep = 0;
        ep <- select ep { n if n < 3 => n + 1, _ => never() };
        let go = select ep { 1 => null, _ => never() };
        *a::ry <- go ~ 9;
        let b = a::bump(go);
        let result = select ep { 3 => "[a::s.x] [a::s.y]", _ => never() }
    "#,
    "/test/a.gxi" => "val s: {x: i64, y: i64}; val ry: &mut i64; val bump: fn(t: null) -> null",
    "/test/a.gx" => r#"
        let mut s = {x: 0, y: 0};
        let ry = &mut s.y;
        let bump = |t: null| -> null { let rx = &mut s.x; *rx <- t ~ 7; t }
    "#; FuseExpect::Jit
);

run!(
    writes_to_both_sides_of_an_interface_land_in_the_order_made,
    is(Value::I64(20)),
    "/test.gx" => r#"
        mod a;
        let mut ep = 0;
        ep <- select ep { n if n < 4 => n + 1, _ => never() };
        let t = select ep { 1 => 0, _ => never() };
        *a::rv <- t ~ 10;
        let s = a::set(t ~ 20);
        let result = select ep { 4 => a::v, _ => never() }
    "#,
    "/test/a.gxi" => "val v: i64; val rv: &mut i64; val set: fn(x: i64) -> i64",
    "/test/a.gx" => "let mut v = 1; let rv = &mut v; let set = |x: i64| -> i64 { v <- x; x }"; FuseExpect::Jit
);

// A level written through an exported `&mut` and from inside the body is
// one variable's level: each write replaces the one waiting before it.
run!(
    levels_through_both_sides_of_an_interface_are_one_level,
    is(Value::String("0 4".into())),
    "/test.gx" => r#"
        mod a;
        let mut ep = 0;
        ep <- select ep { n if n < 5 => n + 1, _ => never() };
        let q1 = queuefn(#count: a::rd, #clock: null, |x: i64| -> i64 x);
        let s = a::set(100);
        let q2 = queuefn(#count: a::rd, #clock: null, |x: i64| -> i64 x);
        let n = count(a::d);
        let result = select ep { 5 => "[a::d] [n]", _ => never() }
    "#,
    "/test/a.gxi" => "val d: i64; val rd: &mut i64; val set: fn(x: i64) -> i64",
    "/test/a.gx" => "let mut d = 5; let rd = &mut d; let set = |x: i64| -> i64 { d <- x; x }"; FuseExpect::Jit
);

// What a write through an exported `&mut` lands while the module's arm
// sleeps fires the readers outside the arm once, as for one binding.
run!(
    a_write_through_an_interface_while_its_arm_sleeps_fires_once,
    is(Value::I64(2)),
    "/test.gx" => r#"
        let mut ep = 0;
        ep <- select ep { n if n < 12 => n + 1, _ => never() };
        let is_on = select ep { k if k > 5 && k < 9 => false, _ => true };
        let mut rv: [&mut i64, null] = null;
        let r = select is_on {
            true => { mod a; rv <- once(ep) ~ a::rv; a::g(ep ~ 1) },
            false => never()
        };
        let w = select ep { 7 => 50, _ => never() };
        let rr = rv$;
        *rr <- w;
        let fires = count(*rr);
        let result = select ep { 12 => fires, _ => never() }
    "#,
    "/test/a.gxi" => "val v: i64; val rv: &mut i64; val g: fn(x: i64) -> i64",
    "/test/a.gx" => "let mut v = 0; let rv = &mut v; let g = |x: i64| -> i64 x + v"; FuseExpect::Jit
);

// A reload drops what the body it replaces wrote and had not landed, a
// reference to its binding alive or not, so the new body's value stands.
run!(
    a_reload_drops_the_replaced_bodys_pending_writes,
    r#"
    {
        let mut ep = 0;
        ep <- select ep { n if n < 9 => n + 1, _ => never() };
        let mut src = r"let mut go = never(); let rgo = &mut go; let mut f = |x: i64| -> i64 x + 1; f <- go ~ |x: i64| -> i64 x + 10; let rf = &mut f; *rf <- go ~ |x: i64| -> i64 x + 20; let r = 0";
        let s = mod d dynamic {
            sig { val rgo: &mut i64; val f: fn(x: i64) -> i64; val r: i64 };
            source src
        };
        *d::rgo <- select ep { 3 => 1, _ => never() };
        src <- select ep { 4 => r"let mut go = 0; let rgo = &mut go; let f = |x: i64| -> i64 x + 2; let r = f(1)", _ => never() };
        select ep { 9 => "[d::r] [d::f(ep ~ 1)]", _ => never() }
    }
    "#,
    is(Value::String("3 3".into())); FuseExpect::Jit
);

// A reload is held only to what writes it now: the replaced body's write
// to its own binding went with that binding.
run!(
    a_reload_is_not_held_to_the_replaced_bodys_write,
    r#"
    {
        let mut ep = 0;
        ep <- select ep { n if n < 4 => n + 1, _ => never() };
        let mut src = "let mut f = |x: i64| -> i64 x; f <- |x: i64| -> i64 x + 1; let n = 0";
        src <- select ep { 2 => "let f = |x: 'a| -> 'a x; let g = |u| f(u ~ \"s\"); let n = 1", _ => never() };
        let s = mod d dynamic {
            sig { val f: fn(x: i64) -> i64; val n: i64 };
            source src
        };
        select ep { 4 => "[s] [d::n]", _ => never() }
    }
    "#,
    is(Value::String("null 1".into())); FuseExpect::Jit
);

/// A tuple whose first field loads the dynamic module `d` and whose
/// second is sixty collections with a stateful callback: `d` loads at
/// `ep` 3, reloads at 5 and 7 (the last body writes its `v`), `d::v` is
/// written at 10, and the collections grow in each of the load's cycles.
/// Forked, each growth gives its own branch the runtime's joins while the
/// load's branch joins `d::v` and compiles on. The program's value is
/// `result`, over `r.0`, which is `d::v`, and `seen`, every value it had
/// in order.
fn load_beside_growing_collections(result: &str) -> String {
    let body = |v: i64, extra: &str| {
        let lets: Vec<String> = (0..60).map(|i| format!("let a{i} = {i} + v")).collect();
        format!(
            "let mut v = {v}; let set = |x: i64| -> null {{ v <- x; null }}; {extra}{}",
            lets.join("; ")
        )
    };
    let maps: Vec<String> =
        (0..60).map(|i| format!("array::map(xs, |x| uniq(x) + {i})")).collect();
    format!(
        r#"{{
    let mut ep = 0;
    ep <- select ep {{ n if n < 9 => n + 1, _ => never() }};
    let mut xs: Array<i64> = never();
    xs <- select ep {{ 2 => [0, 1], 4 => [0, 1, 2, 3], 6 => [0, 1, 2, 3, 4, 5], _ => never() }};
    let mut src: string = never();
    src <- select ep {{ 2 => "{first}", 4 => "{second}", 6 => "{third}", _ => never() }};
    let r = (
        {{
            let s = mod d dynamic {{ sig {{ use core; val v: i64; val set: fn(x: i64) -> null }}; source src }};
            d::set(select ep {{ 9 => 9, _ => never() }});
            select s {{ error as e => never(dbg(e)), null as _ => d::v }}
        }},
        [{maps}]
    );
    let mut seen = "";
    seen <- r.0 ~ "[seen] [r.0]";
    {result}
}}"#,
        first = body(1, ""),
        second = body(2, ""),
        third = body(0, "v <- once(v) ~ 7; "),
        maps = maps.join(", "),
    )
}

// A forked load's branch reads its own joins whatever its siblings read
// first: the loaded body publishes its `let` as the val.
run!(
    a_load_beside_syncing_siblings_publishes_its_val,
    load_beside_growing_collections("r.0"),
    is(Value::I64(1));
    FuseExpect::Jit
);

// A reload beside them retires the replaced body through the joins it
// was registered under, and writes through either binding still land.
run!(
    a_reload_beside_syncing_siblings_keeps_the_val_one_variable,
    load_beside_growing_collections(
        r#"select seen { s if s == " 1 2 0 7 9" => s, _ => never() }"#
    ),
    is(Value::String(" 1 2 0 7 9".into()));
    FuseExpect::Jit
);

// A closure that left a deleted collection slot calls the sibling function
// the slot declared: an instance of it first built after the slot is gone
// binds that call statically too.
run!(
    a_deleted_slots_closure_first_called_after_it_binds_a_sibling_function_statically,
    r#"{
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let mut ys: Array<i64> = [1];
    ys <- select ep { 5 => [], _ => never() };
    let fs = array::map(ys, |y| { let h = |z: i64| z + 6; |x: i64| #[native] h(x) + y });
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 3 => ep ~ fs[0]$, _ => never() };
    let mut xs: Array<i64> = never();
    xs <- select ep { 10 => [0, 1], _ => never() };
    let late = array::map(xs, |x| saved(x + ep));
    select ep { 14 => late, _ => never() }
}"#,
    prints("[i64:21, i64:22]");
    FuseExpect::Jit
);

// A dynamic module load retires whole on a successful reload: calls
// through the module (`d::get(ep)`) follow the reload seamlessly, while a
// function saved out of load 1 (`saved <- d::get`) retires — its standing
// call `held` and any later call `late` produce bottom until `saved` is
// rebound to a live function.
run!(
    a_function_saved_across_a_reload_retires_and_bottoms,
    r#"{
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => "let v = 1; let get = |x: i64| x + v",
        6 => "let v = 20; let get = |x: i64| x * 1000 + v",
        _ => never()
    };
    let s = mod d dynamic {
        sig { val v: i64; val get: fn(x: i64) -> i64 };
        source src
    };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep {
        4 => ep ~ d::get,
        11 => ep ~ d::get,
        _ => never()
    };
    let held = saved(ep);
    let mut xs: Array<i64> = never();
    xs <- select ep { 8 => [0, 1], _ => never() };
    let late = array::map(xs, |x| saved(x + ep));
    let mut seen_held = "";
    seen_held <- held ~ "[seen_held] [ep]:[held]";
    let mut seen_late = "";
    seen_late <- late ~ "[seen_late] [ep]:[late]";
    let cur = d::get(ep);
    select ep { 14 => ep ~ "[cur] |[seen_held] |[seen_late]", _ => never() }
}"#,
    is(Value::String(
        "14020 | 5:6 6:7 12:12020 13:13020 | 12:[12020, 13020] 13:[13020, 14020]".into()
    ));
    FuseExpect::Jit
);

// A standing call site to a retired function with a constant argument
// tears down immediately on reload under walk pruning — whether placed
// before or after the dynamic module, and inside a collection over a
// constant source — so load 1 stops writing to host state immediately.
run!(
    a_retired_saved_function_with_constant_arg_tears_down_under_pruning,
    r#"{
    let mut ep = 0;
    ep <- select ep { n if n < 12 => n + 1, _ => never() };
    let mut ticks_before = 0;
    let mut ticks_after = 0;
    let mut ticks_map0 = 0;
    let mut ticks_map1 = 0;
    let rb = &mut ticks_before;
    let ra = &mut ticks_after;
    let rm0 = &mut ticks_map0;
    let rm1 = &mut ticks_map1;
    let mut saved: fn(x: i64, r: &mut i64) -> i64 = never();
    let before = saved(5, rb);
    let mut src: string = never();
    src <- select ep {
        2 => "use super::ep; let f = |x: i64, r: &mut i64| -> i64 { *r <- ep ~ (*r + 1); x + ep }",
        6 => "let f = |x: i64, r: &mut i64| -> i64 x * 10",
        _ => never()
    };
    let s = mod d dynamic {
        sig { use super::ep; val f: fn(x: i64, r: &mut i64) -> i64 };
        source src
    };
    saved <- select ep { 3 => ep ~ d::f, _ => never() };
    let after = saved(5, ra);
    let mapped = array::map([rm0, rm1], |r| saved(5, r));
    select ep {
        12 => ep ~ "[ticks_before] [ticks_after] [ticks_map0] [ticks_map1] [d::f(5, ra)]",
        _ => never()
    }
}"#,
    is(Value::String("4 3 3 3 50".into()));
    FuseExpect::Jit
);

// A closure created by a host helper called from inside a dynamic load
// belongs to that load and retires when the load reloads.
run!(
    a_closure_an_outside_function_made_for_a_load_retires_on_reload,
    r#"{
    trait Sh { val sh: fn(self) -> i64 };
    let mk = |x: Sh| |u: i64| Sh::sh(x) + u + 5;
    let mut ep = 0;
    ep <- select ep { n if n < 12 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => "use super::{Sh, mk}; type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 + 1 }; let make = mk(C(0))",
        6 => "use super::{Sh, mk}; type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 + 2000 }; let make = mk(C(0))",
        _ => never()
    };
    let s = mod d dynamic {
        sig { use super::{Sh, mk}; val make: fn(x: i64) -> i64 };
        source src
    };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ d::make, _ => never() };
    let held = saved(ep);
    let mut seen = "";
    seen <- held ~ "[seen] [ep]:[held]";
    select ep { 12 => ep ~ "[d::make(ep)] |[seen]", _ => never() }
}"#,
    is(Value::String("2017 | 5:11 6:12".into()));
    FuseExpect::Jit
);

// A failed reload puts the previous load back intact: calls through the
// module and functions saved from that load both keep running.
run!(
    a_failed_reload_keeps_the_live_load_and_saved_functions_running,
    r#"{
    let mut ep = 0;
    ep <- select ep { n if n < 10 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => "let v = 10; let get = |x: i64| x + v",
        6 => "let v = 99; let get = |x: i64| nope(x)",
        _ => never()
    };
    let s = mod d dynamic {
        sig { val v: i64; val get: fn(x: i64) -> i64 };
        source src
    };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ d::get, _ => never() };
    let mut errs = 0;
    errs <- select s { error as e => e ~ (errs + 1), null as _ => never() };
    select ep { 10 => ep ~ "[errs] [d::get(ep)] [saved(ep)]", _ => never() }
}"#,
    is(Value::String("1 20 20".into()));
    FuseExpect::Jit
);

// A dynamic module's `sig`-declared impl dispatches through the sig's
// proxy bindings, so reloads propagate through constant arguments under
// walk pruning, through nested static helpers (`wrap -> app -> inner`),
// and through other dynamic modules.
run!(
    a_sig_declared_impl_follows_reloads_through_constant_args_wrappers_and_other_modules,
    r#"{
    trait Sh { val sh: fn(self) -> i64 };
    let inner = |x: Sh| Sh::sh(x);
    let app = |x: Sh| inner(x) + 5;
    let wrap = |x: Sh| app(x);
    let mut ep = 0;
    ep <- select ep { n if n < 12 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => "use super::{Sh, wrap}; impl Sh for i64 { let sh = |c: i64| c + 1 }; let make = wrap",
        7 => "use super::{Sh, wrap}; impl Sh for i64 { let sh = |c: i64| c + 2000 }; let make = wrap",
        _ => never()
    };
    let s = mod d dynamic {
        sig { use super::{Sh, wrap}; impl Sh for i64; val make: fn(x: i64) -> i64 };
        source src
    };
    let sb = mod b dynamic {
        sig { use super::{Sh, app}; val g: fn(x: i64) -> i64 };
        source "use super::{Sh, app}; let g = |x: i64| Sh::sh(x) + app(x)"
    };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ d::make, _ => never() };
    let const_saved = saved(5);
    let const_wrap = wrap(5);
    let const_other = b::g(5);
    let mut log = "";
    log <- select ep {
        5 => ep ~ "[const_saved],[const_wrap],[const_other]",
        11 => ep ~ "[log] | [const_saved],[const_wrap],[const_other]",
        _ => never()
    };
    select ep { 12 => ep ~ log, _ => never() }
}"#,
    is(Value::String("11,11,17 | 2010,2010,4015".into()));
    FuseExpect::Jit
);

// A non-core `impl` written in a dynamic module without a matching `impl`
// in `sig` is private to that load: usable inside the load and by host
// helpers called from inside the load, but invisible outside the module.
run!(
    an_undeclared_non_core_impl_in_a_dynamic_module_is_private_to_its_load,
    r#"{
    trait H { val h: fn(self) -> i64 };
    let app = |x: H| H::h(x);
    let mut ep = 0;
    ep <- select ep { n if n < 8 => n + 1, _ => never() };
    let s = mod d dynamic {
        sig {
            use super::{H, app};
            trait T { val m: fn(self) -> i64 };
            val inside: fn(x: i64) -> i64
        };
        source "type P = Abstract<i64>; impl H for P { let h = |p: P| p.0 + 10 }; impl T for i64 { let m = |x: i64| x + 1 }; let inside = |x: i64| T::m(x) + app(P(x))"
    };
    let s2 = mod probe dynamic {
        sig { use super::d; val f: fn(x: i64) -> i64 };
        source select ep { 4 => ep ~ "let f = |x: i64| d::T::m(x)", _ => never() }
    };
    let mut err = "";
    err <- select s2 { error as e => e ~ "refused", null as _ => "accepted" };
    select ep { 8 => ep ~ "[d::inside(5)] [err]", _ => never() }
}"#,
    is(Value::String("21 refused".into()));
    FuseExpect::Jit
);

// Each load's private abstract type is its own, so a reload may declare a
// type of the same name with another representation and other core impls.
run!(
    a_reload_declares_a_new_private_abstract_type_with_a_new_representation,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 10 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
      2 => """type C = Abstract<i64>;
        impl Eq for C { let eq = |a, b| true };
        impl Display for C { let fmt = |c| "one[c.0]" };
        impl Ord for C { let cmp = |a, b| select a.0 < b.0 { true => `Greater, false => select a.0 == b.0 { true => `Equal, false => `Less } } };
        impl Cast for C { let to_value = |c| cast<Any>(c.0 * 100) };
        let make = |x: i64| "[C(x) == C(x + 1)] [C(x)] [array::sort([C(1), C(3), C(2)])] [json::write_str(C(x))$]"
      """,
      6 => """type C = Abstract<string>;
        impl Eq for C { let eq = |a, b| false };
        impl Display for C { let fmt = |c| "two[c.0]" };
        let make = |x: i64| "[C("a") == C("a")] [C("q")]"
      """,
      _ => never()
    };
    let s = mod d dynamic { sig { use core; use array; use json; val make: fn(x: i64) -> string }; source src };
    let mut log = "";
    log <- select ep {
        4 => ep ~ d::make(4),
        9 => ep ~ "[log] | [d::make(9)]",
        _ => never()
    };
    select ep { 10 => ep ~ log, _ => never() }
}"##,
    is(Value::String(
        r#"true one4 [one3, one2, one1] {"C":400} | false twoq"#.into()
    ));
    FuseExpect::Jit
);

// A `sig`-declared abstract type is one type across reloads, and its
// `sig`-declared core impls follow reloads seamlessly on held values.
run!(
    a_sig_declared_abstract_type_and_core_impl_follow_reloads,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 10 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => """type C = Abstract<i64>;
            impl Eq for C { let eq = |a, b| true };
            impl Display for C { let fmt = |c| "v1:[c.0]" };
            let mk = |x: i64| C(x)
        """,
        6 => """type C = Abstract<i64>;
            impl Eq for C { let eq = |a, b| a.0 == b.0 };
            impl Display for C { let fmt = |c| "v2:[c.0]" };
            let mk = |x: i64| C(x)
        """,
        _ => never()
    };
    let s = mod d dynamic {
        sig { use core; type C; impl Eq for C; impl Display for C; val mk: fn(x: i64) -> C };
        source src
    };
    let mut held: d::C = never();
    held <- select ep { 3 => ep ~ d::mk(1), _ => never() };
    let mut log = "";
    log <- select ep {
        4 => ep ~ "[held == d::mk(2)] [held]",
        8 => ep ~ "[log] | [held == d::mk(2)] [held]",
        _ => never()
    };
    select ep { 10 => ep ~ log, _ => never() }
}"##,
    is(Value::String("true v1:1 | false v2:1".into()));
    FuseExpect::Jit
);

// A function made outside every load is called from outside every load, so
// it dispatches through the sig-declared impl: both bodies give the val
// the outside `app` and differ in the impl of `Sh` for `i64`, and the
// call through the val, the held call and the late call all run the
// second body's impl.
run!(
    a_call_of_an_outside_function_follows_a_reloaded_impl,
    r#"{
    trait Sh { val sh: fn(self) -> i64 };
    let app = |x: Sh| Sh::sh(x) + 5;
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => "use super::{Sh, app}; impl Sh for i64 { let sh = |c: i64| c + 1 }; let make = app",
        6 => "use super::{Sh, app}; impl Sh for i64 { let sh = |c: i64| c + 2000 }; let make = app",
        _ => never()
    };
    let s = mod d dynamic {
        sig { use super::{Sh, app}; impl Sh for i64; val make: fn(x: i64) -> i64 };
        source src
    };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ d::make, _ => never() };
    let held = saved(ep);
    let mut xs: Array<i64> = never();
    xs <- select ep { 8 => [0, 1], _ => never() };
    let late = array::map(xs, |x| saved(x + ep));
    let mut seen = "";
    seen <- late ~ "[seen] [d::make(ep)] [held] [late]";
    select ep { 14 => ep ~ seen, _ => never() }
}"#,
    is(Value::String(
        " 2014 2014 [2014, 2015] 2015 2015 [2015, 2016] 2016 2016 [2016, 2017] 2017 2017 [2017, 2018] 2018 2018 [2018, 2019]"
            .into()
    ));
    FuseExpect::Jit
);

// A reload that leaves the registry's impl of `Sh` for `i64` alone keeps the
// instances that dispatch to it: `make`'s `count` goes on through the
// reload, in the call through the val and in `held`.
run!(
    a_call_of_an_outside_function_keeps_its_instance_over_a_reload_that_leaves_its_impl,
    r#"{
    trait Sh { val sh: fn(self) -> i64 };
    impl Sh for i64 { let sh = |c: i64| c + 1 };
    let tick = |x: i64| Sh::sh(x) + count(x) * 1000;
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => "use super::tick; let make = tick",
        6 => "use super::tick; let make = tick",
        _ => never()
    };
    let s = mod d dynamic { sig { use super::tick; val make: fn(x: i64) -> i64 }; source src };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ d::make, _ => never() };
    let held = saved(ep);
    let mut xs: Array<i64> = never();
    xs <- select ep { 8 => [0, 1], _ => never() };
    let late = array::map(xs, |x| saved(x + ep));
    let mut seen = "";
    seen <- late ~ "[seen] [d::make(ep)] [held] [late]";
    select ep { 14 => ep ~ seen, _ => never() }
}"#,
    is(Value::String(
        " 7010 5010 [1010, 1011] 8011 6011 [2011, 2012] 9012 7012 [3012, 3013] 10013 8013 [4013, 4014] 11014 9014 [5014, 5015]"
            .into()
    ));
    FuseExpect::Jit
);

/// Two slots of a function whose body declares a dynamic module, the
/// first loading `first` and the second `second`; the first slot's `make`
/// is saved and first called after the second slot's load.
fn a_function_saved_past_another_instances_load(first: &str, second: &str) -> String {
    format!(
        r#"
let mut ep = 0;
ep <- select ep {{ n if n < 14 => n + 1, _ => never() }};
let srcs = ["{first}", "{second}"];
let mut xs0: Array<i64> = never();
xs0 <- select ep {{ 2 => [0], 6 => [0, 1], _ => never() }};
let f = |i: i64| {{
    let s = mod d dynamic {{
        sig {{ use str; use array; val make: fn(x: i64) -> i64 }};
        source once(i) ~ srcs[i]$
    }};
    d::make
}};
let slots = array::map(xs0, |i| f(i));
let mut saved: fn(x: i64) -> i64 = never();
saved <- select ep {{ 4 => ep ~ slots[0]$, _ => never() }};
let other = slots[1]$;
let mut xs: Array<i64> = never();
xs <- select ep {{ 10 => [0, 1], _ => never() }};
let late = array::map(xs, |x| saved(x + ep));
let result = select ep {{ 14 => ep ~ "[late] [other(ep)]", _ => never() }}
"#
    )
}

// What one instance's body imported is in scope for its `make` after
// another instance of the function loads a source that imports nothing.
run!(
    a_function_saved_past_another_instances_load_keeps_its_imports,
    is(Value::String("[16, 17] 14000".into())),
    "/test.gx" => a_function_saved_past_another_instances_load(
        r#"use str::len; let make = |x: i64| len(\"ab\") + x"#,
        "let make = |x: i64| x * 1000"
    );
    FuseExpect::Jit
);

// Each instance's body reads the `len` its own source imports.
run!(
    a_function_saved_past_another_instances_load_reads_its_own_import,
    is(Value::String("[16, 17] 14003".into())),
    "/test.gx" => a_function_saved_past_another_instances_load(
        r#"use str::len; let make = |x: i64| len(\"ab\") + x"#,
        r"use array::len; let make = |x: i64| len(\[1, 2, 3\]) + x * 1000"
    );
    FuseExpect::Jit
);

// A function written in a block of the body reads the block's import.
run!(
    a_function_saved_past_another_instances_load_keeps_a_blocks_imports,
    is(Value::String("[16, 17] 14000".into())),
    "/test.gx" => a_function_saved_past_another_instances_load(
        r#"let make = { use str::len; |x: i64| len(\"ab\") + x }"#,
        "let make = |x: i64| x * 1000"
    );
    FuseExpect::Jit
);

// A function made by a call of the saved one, between the two loads, and
// first called after the second reads the import of the block it is
// written in.
run!(
    a_function_made_before_another_instances_load_keeps_a_blocks_imports,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let srcs = [
        r#"let mk = |k: i64| { use str::len; |x: i64| len("ab") + x + k }"#,
        "let mk = |k: i64| |x: i64| x * 1000 + k"
    ];
    let mut xs0: Array<i64> = never();
    xs0 <- select ep { 2 => [0], 6 => [0, 1], _ => never() };
    let f = |i: i64| {
        let s = mod d dynamic {
            sig { use str; val mk: fn(k: i64) -> fn(x: i64) -> i64 };
            source once(i) ~ srcs[i]$
        };
        d::mk
    };
    let slots = array::map(xs0, |i| f(i));
    let mut saved: fn(k: i64) -> fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ slots[0]$, _ => never() };
    let mut g: fn(x: i64) -> i64 = never();
    g <- select ep { 5 => ep ~ saved(100), _ => never() };
    let mut xs: Array<i64> = never();
    xs <- select ep { 10 => [0, 1], _ => never() };
    let late = array::map(xs, |x| g(x + ep));
    select ep { 14 => ep ~ late, _ => never() }
}"##,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => a[..] == [Value::I64(116), Value::I64(117)],
        _ => false,
    };
    FuseExpect::Jit
);

// The first instance's reload fails after the second instance loaded, so
// its first body runs on: the saved function and the module's own both
// read that body's import.
run!(
    a_function_saved_past_another_instances_load_keeps_its_imports_past_a_failed_reload,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let mut src0: string = never();
    src0 <- select ep {
        2 => ep ~ r#"use str::len; let make = |x: i64| len("ab") + x"#,
        8 => ep ~ "use array::len; let make = |x: i64| nope(x)",
        _ => never()
    };
    let mut xs0: Array<i64> = never();
    xs0 <- select ep { 1 => [0], 6 => [0, 1], _ => never() };
    let f = |i: i64| {
        let s = mod d dynamic {
            sig { use str; use array; val make: fn(x: i64) -> i64 };
            source select once(i) {
                0 => src0,
                _ => once(i) ~ r"use array::len; let make = |x: i64| len([1, 2, 3]) + x * 1000"
            }
        };
        d::make
    };
    let slots = array::map(xs0, |i| f(i));
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ slots[0]$, _ => never() };
    let own = slots[0]$;
    let other = slots[1]$;
    let mut xs: Array<i64> = never();
    xs <- select ep { 11 => [0, 1], _ => never() };
    let late = array::map(xs, |x| saved(x + ep));
    let late_own = array::map(xs, |x| own(x + ep));
    select ep { 14 => ep ~ "[late] [late_own] [other(ep)]", _ => never() }
}"##,
    is(Value::String("[16, 17] [16, 17] 14003".into()));
    FuseExpect::Jit
);

// Each instance's body declares a dynamic module of its own, and each of
// those reads the `len` its own source imports.
run!(
    a_function_saved_past_another_instances_load_keeps_a_nested_modules_imports,
    r###"{
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let srcs = [
        r##"let isrc = r#"use str::len; let f = |x: i64| len("ab") + x"#;
let r = mod inner dynamic {
    sig { use str; use array; val f: fn(x: i64) -> i64 };
    source isrc
};
let make = |x: i64| inner::f(x)"##,
        r##"let isrc = r"use array::len; let f = |x: i64| len([1, 2, 3]) + x * 1000";
let r = mod inner dynamic {
    sig { use str; use array; val f: fn(x: i64) -> i64 };
    source isrc
};
let make = |x: i64| inner::f(x)"##
    ];
    let mut xs0: Array<i64> = never();
    xs0 <- select ep { 2 => [0], 6 => [0, 1], _ => never() };
    let f = |i: i64| {
        let s = mod d dynamic {
            sig { use str; use array; val make: fn(x: i64) -> i64 };
            source once(i) ~ srcs[i]$
        };
        d::make
    };
    let slots = array::map(xs0, |i| f(i));
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ slots[0]$, _ => never() };
    let other = slots[1]$;
    let mut xs: Array<i64> = never();
    xs <- select ep { 10 => [0, 1], _ => never() };
    let late = array::map(xs, |x| saved(x + ep));
    select ep { 14 => ep ~ "[late] [other(ep)]", _ => never() }
}"###,
    is(Value::String("[16, 17] 14003".into()));
    FuseExpect::Jit
);

// A dynamic module declared in a loaded body resolves the names its own
// source imports, from its first load on.
run!(
    a_dynamic_module_in_a_loaded_body_reads_its_own_imports,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 8 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => """let isrc = r"use array::len; let f = |x: i64| len([1, 2]) + x";
let r = mod inner dynamic {
    sig { use array; val f: fn(x: i64) -> i64 };
    source isrc
};
let make = |x: i64| inner::f(x) + 100""",
        _ => never()
    };
    let s = mod d dynamic {
        sig { use array; val make: fn(x: i64) -> i64 };
        source src
    };
    let out = d::make(ep);
    select ep { 8 => ep ~ out, _ => never() }
}"##,
    is(Value::I64(110));
    FuseExpect::Jit
);

// A reload of a source that declares a module gives back what the
// module's interface registered, so the new source declares its trait and
// impl again. The load at 5 fails after it declared them, and the body of
// the load at 2 runs on over its own; the load at 8 replaces it.
run!(
    a_reload_around_an_interface_module_declares_its_impl_again,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 12 => n + 1, _ => never() };
    let body = |make: string| """let isrc = r"type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 * 10 }; let mk = |x: i64| C(x)";
let r = mod inner dynamic {
    sig { trait Sh { val sh: fn(self) -> i64 }; type C; impl Sh for C; val mk: fn(x: i64) -> C };
    source isrc
};
let make = |x: i64| \[make]""";
    let mut src: string = never();
    src <- select ep {
        2 => ep ~ body("inner::Sh::sh(inner::mk(x)) + 1"),
        5 => ep ~ body("missing(x)"),
        8 => ep ~ body("inner::Sh::sh(inner::mk(x)) + 2"),
        _ => never()
    };
    let s = mod d dynamic {
        sig { val make: fn(x: i64) -> i64 };
        source src
    };
    let m = d::make(ep);
    let mut log = "";
    log <- select ep { 4 => ep ~ "[log] [m]", 7 => ep ~ "[log] [m]", _ => never() };
    select ep { 12 => ep ~ "[log] [m]", _ => never() }
}"##,
    is(Value::String(" 41 71 122".into()));
    FuseExpect::Jit
);

// The same for an impl of a core trait the interface declares, which
// each load's implementation narrows to the methods it writes: every load
// declares it again and casts by its own, the last by the representation.
run!(
    a_reload_around_a_declared_core_impl_declares_it_again,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let body = |k: i64, decl: string, written: string| """let isrc = r#"type C = Abstract<i64>; \[written] let mk = |x: i64| C(x)"#;
let r = mod inner dynamic {
    sig { type C; \[decl] val mk: fn(x: i64) -> C };
    source isrc
};
let make = |x: i64| "[json::write_str(inner::mk(x))$] \[k]" """;
    let mut src: string = never();
    src <- select ep {
        2 => ep ~ body(1, "impl Cast for C;", "impl Cast for C { let to_value = |c: C| c.0 * 10 };"),
        6 => ep ~ body(
            2,
            "impl Cast for C; impl Display for C;",
            "impl Cast for C { let to_value = |c: C| c.0 * 100 }; impl Display for C { let fmt = |c: C| \"dd\" };"
        ),
        10 => ep ~ body(3, "impl Cast for C;", "impl Cast for C {};"),
        _ => never()
    };
    let s = mod d dynamic {
        sig { use core; use json; val make: fn(x: i64) -> string };
        source src
    };
    let m = d::make(ep);
    let mut log = "";
    log <- select ep { 5 => ep ~ "[log] [m]", 9 => ep ~ "[log] [m]", _ => never() };
    select ep { 14 => ep ~ "[log] [m]", _ => never() }
}"##,
    is(Value::String(r#" {"C":50} 1 {"C":900} 2 {"C":14} 3"#.into()));
    FuseExpect::Jit
);

// A reload of an outer dynamic module retires any saved function of its
// previous load, including one delegating to a nested dynamic module.
run!(
    a_reload_of_an_outer_dynamic_module_retires_saved_functions,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 14 => n + 1, _ => never() };
    let body = |make: string| """let isrc = r"type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 * 10 }; let mk = |x: i64| C(x)";
let r = mod inner dynamic {
    sig { trait Sh { val sh: fn(self) -> i64; val tw: fn(self) -> i64 = |s| sh(s) * 2 }; type C; impl Sh for C; val mk: fn(x: i64) -> C };
    source isrc
};
let make = |x: i64| \[make]""";
    let mut src: string = never();
    src <- select ep {
        2 => ep ~ body("inner::Sh::tw(inner::mk(x)) + 1"),
        5 => ep ~ body("missing(x)"),
        8 => ep ~ body("inner::Sh::tw(inner::mk(x)) + 2"),
        _ => never()
    };
    let s = mod d dynamic {
        sig { val make: fn(x: i64) -> i64 };
        source src
    };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 4 => ep ~ d::make, _ => never() };
    let held = saved(ep);
    let mut seen = "";
    seen <- held ~ "[seen] [ep]:[held]";
    select ep { 14 => ep ~ "[d::make(ep)] |[seen]", _ => never() }
}"##,
    is(Value::String("282 | 5:101 6:121 7:141 8:161".into()));
    FuseExpect::Jit
);

// A load that failed gives nothing to the load that runs on: its module's
// interface stands in the registries again. The module reloads its own
// source when the body's `c` reaches 6, after the load at 5 failed, and
// `make2`, first called at 13, runs the new source's impl.
run!(
    a_failed_reload_around_an_interface_module_leaves_its_interface_registered,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 18 => n + 1, _ => never() };
    let body = |make: string| """let mut c = 0;
c <- select c { n if n < 30 => n + 1, _ => never() };
let isrc = uniq(select c {
    n if n < 6 => r"type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 * 10 }; let mk = |x: i64| C(x)",
    _ => r"type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 * 100 }; let mk = |x: i64| C(x)"
});
let r = mod inner dynamic {
    sig { trait Sh { val sh: fn(self) -> i64; val tw: fn(self) -> i64 = |s| sh(s) * 2 }; type C; impl Sh for C; val mk: fn(x: i64) -> C };
    source isrc
};
let make = |x: i64| \[make];
let make2 = |x: i64| \[make] + 1000""";
    let mut src: string = never();
    src <- select ep {
        2 => ep ~ body("inner::Sh::tw(inner::mk(x)) + 1"),
        5 => ep ~ body("missing(x)"),
        _ => never()
    };
    let s = mod d dynamic {
        sig { use core; val make: fn(x: i64) -> i64; val make2: fn(x: i64) -> i64 };
        source src
    };
    let mut ys: Array<i64> = never();
    ys <- select ep { 13 => ep ~ [0, 1], _ => never() };
    let b = array::map(ys, |x| d::make2(x + ep));
    select ep { 18 => ep ~ "[b] [d::make(ep)]", _ => never() }
}"##,
    is(Value::String("[4601, 4801] 3601".into()));
    FuseExpect::Jit
);

// A nested dynamic module `inner` reloads its own source while the outer
// load runs on: `d::make(ep)` follows the reload while a function saved
// out of `inner`'s first load retires immediately on `inner`'s reload.
run!(
    a_nested_dynamic_module_reload_retires_saved_functions_and_follows_through_module,
    r##"{
    let mut ep = 0;
    ep <- select ep { n if n < 16 => n + 1, _ => never() };
    let mut src: string = never();
    src <- select ep {
        2 => """trait Sh { val sh: fn(self) -> i64 };
let app = |x: Sh| Sh::sh(x) + 5;
let mut n = 0;
n <- select n { k if k < 6 => k + 1, _ => never() };
let mut isrc: string = never();
isrc <- select n {
    0 => r"use super::{Sh, app}; type C = Abstract<i64>;
        impl Sh for C { let sh = |c: C| c.0 + 1 };
        let f = |x: i64| app(C(x))",
    5 => r"use super::{Sh, app}; type C = Abstract<i64>;
        impl Sh for C { let sh = |c: C| c.0 + 2000 };
        let f = |x: i64| app(C(x)) * 10",
    _ => never()
};
let r = mod inner dynamic {
    sig { use super::{Sh, app}; val f: fn(x: i64) -> i64 };
    source isrc
};
let make = inner::f""",
        _ => never()
    };
    let s = mod d dynamic {
        sig { val make: fn(x: i64) -> i64 };
        source src
    };
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- select ep { 6 => ep ~ d::make, _ => never() };
    let held = saved(ep);
    let mut seen = "";
    seen <- held ~ "[seen] [ep]:[held]";
    select ep { 16 => ep ~ "[d::make(ep)] |[seen]", _ => never() }
}"##,
    is(Value::String("20210 | 7:13 8:14".into()));
    FuseExpect::Jit
);

/// Slots born at `ep` 3 each run `body`, which returns a function over a
/// binding `v` of its own, written to a hundred times the slot's element.
/// `saved` takes the second slot's at 5, the slots are deleted at 7, and
/// `saved` is first called at 10. The program's value is every result of
/// those calls.
fn a_function_escaping_deleted_slots(body: &str) -> String {
    format!(
        r#"
let mut ep = 0;
ep <- select ep {{ n if n < 12 => n + 1, _ => never() }};
let mut xs: Array<i64> = never();
xs <- select ep {{ 2 => [1, 2], 6 => [], _ => never() }};
let mut ys: Array<i64> = never();
ys <- select ep {{ 9 => [0, 1, 2], _ => never() }};
let f = |k: i64| {{ {body} }};
let mut saved: fn(x: i64) -> i64 = never();
let fs = array::map(xs, |x| f(x));
saved <- select ep {{ 4 => ep ~ fs[1]$, _ => never() }};
let escaped = array::map(ys, |y| saved(y + ep));
let mut seen = "";
seen <- escaped ~ "[seen] [escaped]";
let result = select ep {{ 12 => ep ~ seen, _ => never() }}
"#
    )
}

const ESCAPED_FROM_DELETED_SLOTS: &str = " [210, 211, 212] [211, 212, 213]";

// A function that escapes a body holding an interface module keeps the
// binding it captures alive when the body is deleted before its first
// call, as it does one a plain `let` made.
run!(
    a_function_escaping_a_deleted_interface_module_keeps_its_binding,
    is(Value::String(ESCAPED_FROM_DELETED_SLOTS.into())),
    "/test.gx" => a_function_escaping_deleted_slots(
        "mod m; m::set(once(k) ~ k * 100); m::get"
    ),
    "/test/m.gxi" => "val v: i64; val set: fn(x: i64) -> null; val get: fn(x: i64) -> i64",
    "/test/m.gx" => "let mut v = 1; let set = |x: i64| -> null { v <- x; null }; let get = |x: i64| x + v";
    FuseExpect::Jit
);

run!(
    a_function_escaping_a_deleted_body_keeps_its_binding,
    is(Value::String(ESCAPED_FROM_DELETED_SLOTS.into())),
    "/test.gx" => a_function_escaping_deleted_slots(
        "let mut v = 1; v <- once(k) ~ k * 100; let get = |x: i64| x + v; get"
    );
    FuseExpect::Jit
);

/// A slot born at `ep` 3 runs `body`, which declares `v`, a `get` and a
/// `set` over it, and returns them with a reader and a writer of `v`
/// made outside its declaration: `get0`, `set0`, `out0` and `wr0` from
/// `ep` 5. The slot is deleted at 6, and `rest` goes on with the four.
fn both_sides_escaping_a_deleted_slot(body: &str, rest: &str) -> String {
    format!(
        r#"
let f = |k: i64| {{ {body} }};
let mut ep = 0;
ep <- select ep {{ n if n < 12 => n + 1, _ => never() }};
let mut xs: Array<i64> = never();
xs <- select ep {{ 2 => [1], 5 => [], _ => never() }};
let fs = array::map(xs, |x| f(x));
let mut get0: fn(x: i64) -> i64 = never();
let mut set0: fn(x: i64) -> null = never();
let mut out0: fn(x: i64) -> i64 = never();
let mut wr0: fn(x: i64) -> null = never();
get0 <- select ep {{ 4 => ep ~ (fs[0]$).0, _ => never() }};
set0 <- select ep {{ 4 => ep ~ (fs[0]$).1, _ => never() }};
out0 <- select ep {{ 4 => ep ~ (fs[0]$).2, _ => never() }};
wr0 <- select ep {{ 4 => ep ~ (fs[0]$).3, _ => never() }};
{rest};
let mut seen = "";
seen <- both ~ "[seen] [both]";
let result = select ep {{ 12 => ep ~ seen, _ => never() }}
"#
    )
}

const BOTH_SIDES_MODULE: &str =
    "mod m; (m::get, m::set, |x: i64| x + m::v, |x: i64| -> null { *m::rv <- x; null })";
const BOTH_SIDES_LETS: &str = "let mut v = 1; let get = |x: i64| x + v; \
    let set = |x: i64| -> null { v <- x; null }; \
    (get, set, |x: i64| x + v, |x: i64| -> null { v <- x; null })";
const BOTH_SIDES_GXI: &str = "val v: i64; val rv: &mut i64; val get: fn(x: i64) -> i64; val set: fn(x: i64) -> null";
const BOTH_SIDES_GX: &str = "let mut v = 1; let rv = &mut v; let get = |x: i64| x + v; let set = |x: i64| -> null { v <- x; null }";

/// Both sides go on: a write through the binding (`ep` 7) and one
/// through the val (`ep` 9) reach the readers of each, alive and first
/// called after the deletion (`late`).
const BOTH_SIDES_NAMED: &str = r#"
set0(select ep { 7 => 70, _ => never() });
wr0(select ep { 9 => 900, _ => never() });
let mut ys: Array<i64> = never();
ys <- select ep { 7 => [0], _ => never() };
let late = array::map(ys, |y| (get0(y), out0(y)));
let both = (get0(0), out0(0), late)"#;

// A val and the binding implementing it, each named by a function that
// escapes their body's deletion, stay one variable, as the one binding a
// plain `let` makes is.
run!(
    both_sides_of_a_deleted_interface_module_stay_one_variable,
    is(Value::String(" (70, 70, [(70, 70)]) (900, 900, [(900, 900)])".into())),
    "/test.gx" => both_sides_escaping_a_deleted_slot(BOTH_SIDES_MODULE, BOTH_SIDES_NAMED),
    "/test/m.gxi" => BOTH_SIDES_GXI,
    "/test/m.gx" => BOTH_SIDES_GX;
    FuseExpect::Jit
);

run!(
    both_readers_of_a_deleted_bodys_binding_read_one_variable,
    is(Value::String(" (70, 70, [(70, 70)]) (900, 900, [(900, 900)])".into())),
    "/test.gx" => both_sides_escaping_a_deleted_slot(BOTH_SIDES_LETS, BOTH_SIDES_NAMED);
    FuseExpect::Jit
);

/// `set0` writes twice at `ep` 5, the cycle before its slot is deleted:
/// the second write is still waiting at the deletion.
const A_WRITE_WAITING_AT_THE_DELETION: &str = r#"
let t = select ep { 5 => 50, _ => never() };
set0(t);
set0(t + 10);
let both = get0(ep)"#;

// A write a deleted body's function made through its binding and that
// has not landed at the deletion lands on the binding the function
// keeps, as it does on a plain `let`'s. (A reload drops it:
// `a_reload_drops_the_replaced_bodys_pending_writes`.)
run!(
    a_write_waiting_at_an_interface_modules_deletion_lands,
    is(Value::String(" 6 56 67 68 69 70 71".into())),
    "/test.gx" => both_sides_escaping_a_deleted_slot(
        "mod m; (m::get, m::set, |x: i64| x, |x: i64| -> null null)",
        A_WRITE_WAITING_AT_THE_DELETION
    ),
    "/test/m.gxi" => BOTH_SIDES_GXI,
    "/test/m.gx" => BOTH_SIDES_GX;
    FuseExpect::Jit
);

run!(
    a_write_waiting_at_a_bodys_deletion_lands,
    is(Value::String(" 6 56 67 68 69 70 71".into())),
    "/test.gx" => both_sides_escaping_a_deleted_slot(
        "let mut v = 1; let get = |x: i64| x + v; let set = |x: i64| -> null { v <- x; null }; \
         (get, set, |x: i64| x, |x: i64| -> null null)",
        A_WRITE_WAITING_AT_THE_DELETION
    );
    FuseExpect::Jit
);

/// A tuple whose first field loads the dynamic module `d` and whose
/// second is collections that each compile a slot of their own size in
/// the cycles `d` reloads (every third `ep`). `saved` is the running
/// body's `set`, called in each reload's cycle after the tuple, when the
/// reload has retired the body it writes. Forked, a collection that syncs
/// while the reload compiles reads the retiring binding's join and replays
/// it after the reload's own tables. The program's value is every value
/// `d::v` had, in order.
fn reload_beside_slower_and_faster_siblings() -> String {
    let lets: Vec<String> = (0..60).map(|i| format!("let a{i} = {i} + v")).collect();
    let sizes = [160, 120, 80, 60, 40, 30, 20, 15, 10, 5];
    let maps: Vec<String> = sizes
        .iter()
        .enumerate()
        .map(|(i, n)| {
            let steps: Vec<String> =
                (1..*n).map(|k| format!("let b{k} = b{} + 1", k - 1)).collect();
            format!(
                "array::map(xs, |x| {{ let b0 = uniq(x) + {i}; {}; b{} }})",
                steps.join("; "),
                n - 1
            )
        })
        .collect();
    format!(
        r#"{{
    let mut ep = 0;
    ep <- select ep {{ n if n < 19 => n + 1, _ => never() }};
    let mut xs: Array<i64> = [];
    xs <- select ep {{ n if n % 3 == 2 => array::push(xs, n), _ => never() }};
    let mut src: string = never();
    src <- select ep {{
        n if n % 3 == 2 => "let mut v = [n]; let set = |x: i64| -> null {{ v <- x; null }}; {lets}",
        _ => never()
    }};
    let mut saved: fn(x: i64) -> null = never();
    let r = (
        {{
            let s = mod d dynamic {{ sig {{ val v: i64; val set: fn(x: i64) -> null }}; source src }};
            saved <- d::set;
            select s {{ error as e => never(dbg(e)), null as _ => d::v }}
        }},
        [{maps}]
    );
    saved(select ep {{ n if n % 3 == 0 => 1000 + n, _ => never() }});
    let mut seen = "";
    seen <- r.0 ~ "[seen] [r.0]";
    select ep {{ 19 => seen, _ => never() }}
}}"#,
        lets = lets.join("; "),
        maps = maps.join(", "),
    )
}

// A write through a retired body's binding is no write to the val, in the
// cycle of the reload too: once the branches have merged the runtime holds
// the joins as they stand, whatever table a sibling read last.
run!(
    a_write_through_a_binding_retired_beside_syncing_siblings_misses_the_val,
    reload_beside_slower_and_faster_siblings(),
    is(Value::String(" 2 5 8 11 14 17".into()));
    FuseExpect::Jit
);

/// Twelve sibling collections whose callback calls `f`, a function
/// whose body declares the interface module `m`. Each slot's instance
/// joins `m`'s vals with its own body's bindings, so forked siblings each
/// join in the cycles the collections grow (`ep` 3, 5 and 9; they shrink
/// at 7). A slot writes its `m::v` once, and `m::w` is the body's read
/// of it.
const SIBLING_JOINS: usize = 12;

fn sibling_collections_instantiating_an_interface() -> String {
    let maps = vec!["array::map(xs, |x| f(uniq(x)))"; SIBLING_JOINS].join(", ");
    format!(
        r#"
let mut ep = 0;
ep <- select ep {{ n if n < 12 => n + 1, _ => never() }};
let mut xs: Array<i64> = never();
xs <- select ep {{
    2 => [0, 1, 2, 3],
    4 => [0, 1, 2, 3, 4, 5, 6, 7],
    6 => [0, 1],
    8 => [0, 1, 2],
    _ => never()
}};
let f = |x: i64| {{
    mod m;
    m::set(once(x) ~ x + 10);
    (m::v, m::w)
}};
let r = ({maps});
let result = select ep {{ 12 => ep ~ "[r]", _ => never() }}
"#
    )
}

fn interface_body() -> String {
    let lets: Vec<String> = (0..60).map(|i| format!("let a{i} = {i} + v")).collect();
    format!(
        "let mut v = 1; let set = |x: i64| -> null {{ v <- x; null }}; let w = v * 2; {}",
        lets.join("; ")
    )
}

// Forked siblings that each join read their own joins, and the runtime
// keeps every one: a write through a slot's setter reaches its body, and a
// deleted slot's readers leave under the variable they registered.
run!(
    forked_siblings_that_each_join_an_interface_keep_every_join,
    is(Value::String(
        format!(
            "({})",
            vec!["[(10, 20), (11, 22), (12, 24)]"; SIBLING_JOINS].join(", ")
        )
        .into()
    )),
    "/test.gx" => sibling_collections_instantiating_an_interface(),
    "/test/m.gxi" => "val v: i64; val set: fn(x: i64) -> null; val w: i64",
    "/test/m.gx" => interface_body();
    FuseExpect::Jit
);

// A sibling's write through an exported `&mut` reaches the implementation's
// own calls, whichever module's check ran first.
run!(
    a_siblings_write_through_an_interface_reaches_the_bodys_call,
    is(Value::I64(101)),
    "/test.gx" => r#"
        let mut ep = 0;
        ep <- select ep { n if n < 4 => n + 1, _ => never() };
        let t = select ep { 1 => 1, 2 => 2, _ => never() };
        mod a;
        mod w;
        let r = a::g(t);
        let result = select ep { 4 => r, _ => never() }
    "#,
    "/test/a.gxi" => "val f: fn(x: i64) -> i64; val rf: &mut fn(x: i64) -> i64; val g: fn(t: Any) -> i64",
    "/test/a.gx" => "let mut f: fn(x: i64) -> i64 = |x| x; let rf = &mut f; let g = |t| f(t ~ 1)",
    "/test/w.gxi" => "val z: null",
    "/test/w.gx" => r#"
        use super::t;
        let set = |v| { *super::a::rf <- v; null };
        let z = set(t ~ |x: i64| -> i64 x + 100)
    "#; FuseExpect::Jit
);

// An interface-only `mod` goes after the body's declarations of every
// interface item listed before it, in whatever order the body declares
// them.
run!(
    interface_only_mod_follows_every_earlier_item,
    is(Value::I64(1)),
    "/test.gx" => r#"
        mod a;
        let result = a::l::z
    "#,
    "/test/a.gxi" => r#"
        val y: i64;
        val w: i64;
        mod l
    "#,
    "/test/a.gx" => r#"
        let w = 2;
        let y = 1
    "#,
    "/test/a/l.gx" => r#"
        use super::y;
        let z = y
    "#; FuseExpect::None
);

run!(
    interface_only_mod_follows_a_body_module,
    is(Value::I64(42)),
    "/test.gx" => r#"
        mod a;
        let result = a::l::z
    "#,
    "/test/a.gxi" => r#"
        val y: i64;
        mod t;
        mod l
    "#,
    "/test/a.gx" => r#"
        mod t;
        let y = t::x + 1
    "#,
    "/test/a/t.gx" => r#"
        let x = 41
    "#,
    "/test/a/l.gx" => r#"
        use super::y;
        let z = y
    "#; FuseExpect::Jit
);

// A body in its interface's order takes the spliced `mod` between the
// declarations around it: `w` reads it, and it reads `y`.
run!(
    interface_only_mod_between_body_items,
    is(Value::I64(2)),
    "/test.gx" => r#"
        mod a;
        let result = a::w
    "#,
    "/test/a.gxi" => r#"
        val y: i64;
        mod l;
        val w: i64
    "#,
    "/test/a.gx" => r#"
        let y = 1;
        let w = l::z + 1
    "#,
    "/test/a/l.gx" => r#"
        use super::y;
        let z = y
    "#; FuseExpect::Jit
);

// Two interface-only items in a row keep their interface order after the
// last body declaration before them.
run!(
    interface_only_mods_in_a_row_keep_their_order,
    is(Value::I64(3)),
    "/test.gx" => r#"
        mod a;
        let result = a::k::q
    "#,
    "/test/a.gxi" => r#"
        val y: i64;
        val w: i64;
        mod l;
        mod k
    "#,
    "/test/a.gx" => r#"
        let w = 2;
        let y = 1
    "#,
    "/test/a/l.gx" => r#"
        use super::y;
        let z = y
    "#,
    "/test/a/k.gx" => r#"
        use super::{l, w};
        let q = l::z + w
    "#; FuseExpect::Jit
);

// A body that reads an interface-only `mod` before its declaration of an
// item the interface lists ahead of the `mod` reads it before the splice.
run!(
    interface_only_mod_read_before_an_earlier_item_is_refused,
    refused("l::z not defined"),
    "/test.gx" => r#"
        mod a;
        let result = a::c
    "#,
    "/test/a.gxi" => r#"
        val a: i64;
        val b: i64;
        mod l;
        val c: i64
    "#,
    "/test/a.gx" => r#"
        let b = 1;
        let c = l::z + 1;
        let a = 2
    "#,
    "/test/a/l.gx" => r#"
        let z = 41
    "#
);

// An interface item the body does not declare puts the interface-only
// `mod` after it: the interface's check names the missing item before
// the submodule reads it.
run!(
    interface_only_mod_after_a_missing_item_is_refused_for_the_item,
    refused("val y: i64 is missing an implementation"),
    "/test.gx" => r#"
        mod a;
        let result = a::l::z
    "#,
    "/test/a.gxi" => r#"
        val y: i64;
        mod l
    "#,
    "/test/a.gx" => r#"
        mod t;
        use t::y
    "#,
    "/test/a/t.gx" => r#"
        let y = 7
    "#,
    "/test/a/l.gx" => r#"
        use super::y;
        let z = y
    "#
);

// A loaded body's primes are its own: two modules loading in one cycle
// requeue nothing, and nothing later in the cycle fires from a prime.
async fn loads_leave_no_primes(mode: Mode) -> Result<()> {
    use super::dense_deltas::run_delta;
    let (values, _) = run_delta(
        r#"{
            let y = 1;
            let mut k = 0;
            k <- select k { x if x < 3 => x + 1, _ => never() };
            let mut src = never();
            src <- select k { 2 => "let v = super::y + 1", _ => never() };
            let r = (
                mod a dynamic { sig { use super::y; val v: i64 }; source src },
                mod b dynamic { sig { use super::y; val v: i64 }; source src }
            );
            let mut n = 0;
            n <- y ~ n + 1;
            any(n, select r { (null, null) => -1, _ => -2 })
        }"#,
        mode,
    )
    .await?;
    assert_eq!(values, vec![Value::I64(0), Value::I64(1), Value::I64(-1)]);
    Ok(())
}

modes!(loads_leave_no_primes);

// Sibling modules checked in parallel each implementing one trait
// undeclared: both impls survive the join.
run!(
sibling_modules_implement_one_trait,
|v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "a1 b2"),
"/test.gx" => r#"
trait Show { val show: fn(self) -> string };
mod a;
mod b;
let result = "[Show::show(a::v)] [Show::show(b::v)]"
"#,
"/test/a.gxi" => r#"
type A = Abstract<i64>;
val v: A;
"#,
"/test/a.gx" => r#"
let v = A(1);
impl super::Show for A { let show = |a| "a[a.0]" }
"#,
"/test/b.gxi" => r#"
type B = Abstract<i64>;
val v: B;
"#,
"/test/b.gx" => r#"
let v = B(2);
impl super::Show for B { let show = |b| "b[b.0]" }
"#
);

// A dynamic module compiles after the catch around it was checked: its
// raise must fit the type the catch's handler was checked at.
run!(
    dynamic_raise_fits_the_checked_catch,
    r##"{
    let r = {
        catch(e: Error<ErrChain<i64>>) never(e);
        mod foo dynamic {
            sig { use core; val v: i64 };
            source "let v = 1; let w = error(\"hello\")?"
        }
    };
    r
}"##,
    load_refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

// A declared impl taking a trait default from a sibling module resolves
// statically though the two modules check in one run of tasks.
run!(
    sibling_trait_default_resolves_statically,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "dflt"),
    "/test.gx" => r#"
        mod a;
        mod b;
        let result = #[native] a::Show::show(b::mk(1))
    "#,
    "/test/a.gxi" => r#"trait Show { val show: fn(self) -> string = |s| "dflt" };"#,
    "/test/a.gx" => "",
    "/test/b.gxi" => "use super::a::Show; type T; val mk: fn(x: i64) -> T; impl Show for T;",
    "/test/b.gx" => "type T = Abstract<i64>; let mk = |x| T(x); impl Show for T"
; FuseExpect::Jit);

// An exported val is one variable: the module's own write and an outside
// write through an exported `&mut` in one cycle both land, the second a
// cycle later, as two writes to any variable do.
run!(
    exported_val_takes_both_writes,
    prints("[i64:0, i64:1, i64:100]"),
    "/test.gx" => r#"
        mod m;
        let go = 1;
        *m::rt <- go ~ 5;
        *m::rx <- m::t ~ 100;
        let result = array::group(m::x, |n, _| n == 3)
    "#,
    "/test/m.gxi" => "val x: i64; val rx: &mut i64; val t: i64; val rt: &mut i64;",
    "/test/m.gx" => "let mut t = never(); let rt = &mut t; let mut x = 0; let rx = &mut x; x <- t ~ 1"
; FuseExpect::None);

// A catch that saw no raise at its check takes none later: the refusal
// names the annotation that would take it.
run!(
    dynamic_raise_names_the_catch_annotation,
    r##"{
    let r = {
        catch(e) never(e);
        mod foo dynamic {
            sig { use core; val v: i64 };
            source "let v = 1; let w = error(\"hello\")?"
        }
    };
    r
}"##,
    load_refused("this error reaches a catch whose handler was checked to take _");
    FuseExpect::None
);

run!(
    dynamic_raise_accepted_by_catch_annotation,
    r##"{
    let r = {
        catch(e: Error<ErrChain<string>>) never(e);
        mod foo dynamic {
            sig { use core; val v: i64 };
            source "let v = 1; let w = error(\"hello\")?"
        }
    };
    r
}"##,
    is(Value::Null);
    FuseExpect::None
);

/// The seq lowerings a program leaves once `code` settles on `last`.
async fn lowerings_kept(code: &str, last: Value) -> Result<usize> {
    use graphix_package_core::testing::{
        Collect, compile_result, fixture_runtime, result_source, updates_until,
    };
    let (ctx, mut rx) = fixture_runtime(
        [("/test.gx", result_source(code))],
        &crate::TEST_REGISTER,
        Mode::Interp,
        |_| (),
    )
    .await?;
    let res = compile_result(&ctx).await?;
    let values =
        updates_until(&ctx.rt, &mut rx, res.exprs[0].id, Collect::Settled).await?;
    assert_eq!(values.last(), Some(&last), "{values:?}");
    let kept = ctx.rt.env_stats().await?.lowerings_len;
    ctx.shutdown().await;
    Ok(kept)
}

/// A dynamic module reloaded with a seq in its body keeps no lowering of
/// the bodies it replaced.
#[tokio::test(flavor = "current_thread")]
async fn reloads_keep_no_old_lowerings() -> Result<()> {
    async fn kept(reloads: i64) -> Result<usize> {
        let code = format!(
            r#"{{
                let mut k = 0;
                k <- select k {{ x if x < {reloads} => x + 1, _ => never() }};
                let status = mod foo dynamic {{
                    sig {{ use core; val v: i64 }};
                    source "let v = seq {{ let a = [k]; a + 1 }}"
                }};
                select status {{ error as e => never(dbg(e)), null as _ => foo::v }}
            }}"#
        );
        lowerings_kept(&code, Value::I64(reloads + 1)).await
    }
    assert_eq!(kept(2).await?, kept(30).await?);
    Ok(())
}

/// An embedder that compiles and drops programs holding seqs keeps no
/// lowering of the programs it dropped.
#[tokio::test(flavor = "current_thread")]
async fn dropped_compiles_keep_no_lowerings() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::init;
    async fn kept(n: usize) -> Result<usize> {
        let (tx, _rx) = tokio::sync::mpsc::channel(1000);
        let ctx = init(tx, crate::TEST_REGISTER).await?;
        for _ in 0..n {
            let code = "(|x: i64| seq { let a = x; a + 1 })(1)";
            drop(ctx.rt.compile(ArcStr::from(code)).await?);
        }
        let kept = ctx.rt.env_stats().await?.lowerings_len;
        ctx.shutdown().await;
        Ok(kept)
    }
    assert_eq!(kept(2).await?, kept(30).await?);
    Ok(())
}

/// Instances of a function whose seqs sit in a try body and in a lambda
/// literal share one lowering of each.
#[tokio::test(flavor = "current_thread")]
async fn instances_share_their_lowerings() -> Result<()> {
    async fn kept(n: i64) -> Result<usize> {
        let code = format!(
            r#"{{
                let f = |x: i64| {{
                    let g = |y: i64| seq {{ let a = y; a + 1 }};
                    seq {{
                        try {{ let b = [g(x)][0]?; seq {{ let c = b; c }} }} with(e) {{ 0 }}
                    }}
                }};
                array::fold(array::init({n}, f), 0, |acc, v| acc + v)
            }}"#
        );
        lowerings_kept(&code, Value::I64(n * (n + 1) / 2)).await
    }
    assert_eq!(kept(2).await?, kept(30).await?);
    Ok(())
}

// A reload may not change a hidden representation through a private
// typedef either: the old and the new `R` are compared by what they mean.
const RELOAD_CHANGES_A_REPRESENTATION_THROUGH_A_TYPEDEF: &str = r#"
{
    let mut source = """type R = {x: string}; type C = Abstract<R>; let make = |x: i64| C({x: "v"})""";
    sys::net::publish("/local/reprchange_td", source)?;
    let status = mod foo dynamic {
        sig { use core; type C; val make: fn(x: i64) -> C };
        source sys::net::subscribe("/local/reprchange_td")?
    };
    source <- once(status) ~ """type R = {x: i64}; type C = Abstract<R>; let make = |x: i64| C({x: x})""";
    select status { error as e => e, null as _ => never() }
}
"#;

run!(reload_changes_a_representation_through_a_typedef,
    RELOAD_CHANGES_A_REPRESENTATION_THROUGH_A_TYPEDEF,
    load_refused("representation cannot change"); FuseExpect::Jit);

// The same with the typedef declared after the abstract type, whose
// representation is compared once it is.
const RELOAD_CHANGES_A_REPRESENTATION_THROUGH_A_LATER_TYPEDEF: &str = r#"
{
    let mut source = """type C = Abstract<R>; type R = {x: string}; let make = |x: i64| C({x: "v"})""";
    sys::net::publish("/local/reprchange_later", source)?;
    let status = mod foo dynamic {
        sig { use core; type C; val make: fn(x: i64) -> C };
        source sys::net::subscribe("/local/reprchange_later")?
    };
    source <- once(status) ~ """type C = Abstract<R>; type R = {x: i64}; let make = |x: i64| C({x: x})""";
    select status { error as e => e, null as _ => never() }
}
"#;

run!(reload_changes_a_representation_through_a_later_typedef,
    RELOAD_CHANGES_A_REPRESENTATION_THROUGH_A_LATER_TYPEDEF,
    load_refused("representation cannot change"); FuseExpect::Jit);

// A reload keeping such a representation loads.
run!(
    reload_keeps_a_representation_through_a_later_typedef,
    r#"{
    let mut source = "type C = Abstract<R>; type R = {x: string}; let make = |x: i64| C({x: \"v\"}); let n = 1";
    let status = mod foo dynamic {
        sig { use core; type C; val make: fn(x: i64) -> C; val n: i64 };
        source source
    };
    source <- once(status) ~ "type C = Abstract<R>; type R = {x: string}; let make = |x: i64| C({x: \"w\"}); let n = 2";
    select status { error as e => e, null as _ => select foo::n { 2 => "reloaded", _ => never() } }
}"#,
    is(Value::String("reloaded".into()));
    FuseExpect::Jit
);

// Of several modules that fail to resolve, the first in program order is
// the one reported.
run!(
    the_first_unresolved_module_is_reported,
    refused("nosuch_a could not be found"),
    "/test.gx" => "mod nosuch_a; mod nosuch_b; mod nosuch_c; let result = 0"
; FuseExpect::None);

// A module body's last statement is no value, but a catch there still
// covers nothing.
run!(
    module_ending_in_catch_refused,
    refused("it would cover nothing"),
    "/test.gx" => r#"
        mod m;
        m::x
    "#,
    "/test/m.gx" => r#"
        let x = 1;
        catch(e) println("caught")
    "#; FuseExpect::None);

// A destructuring let's sibling written through an exported `&mut` leaves
// the siblings' group: each write of `a` fires `a` alone, and an arm
// reading both never catches `b` up.
run!(
    sibling_written_from_outside_its_module_fires_alone,
    prints("[i64:61, i64:1]"),
    "/test.gx" => r#"
        mod m;
        let mut n = 0;
        n <- select n { k if k < 6 => (k ~ n) + 1, _ => never() };
        *m::ra <- n ~ m::a + 10;
        let sel = select n { 2 => false, 3 => false, _ => true };
        let out = select sel { true => (m::a, count(m::b)), false => (-1, -1) };
        let result = select n { 6 => out, _ => never() }
    "#,
    "/test/m.gx" => r#"
        let mut (a, b) = (1, 2);
        let ra = &mut a
    "#; FuseExpect::Jit);

// A sibling a later REPL input first writes leaves the siblings' group
// in a live select too: writing `a` while the arm is awake fires `a`
// alone, leaving `count(b)` at 1.
#[tokio::test(flavor = "current_thread")]
async fn sibling_first_written_by_a_later_input_fires_alone() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{init, next_update};
    use tokio::sync::mpsc;
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let probe = ctx
        .rt
        .compile(ArcStr::from(
            "let mut (a, b) = (1, 2);
             let gate = true;
             select gate { true => (a, count(b)), false => (-1, -1) }",
        ))
        .await?;
    let id = probe.exprs.last().expect("the select").id;
    let mut held = vec![];
    let mut next = async || -> Result<String> {
        Ok(next_update(&ctx.rt, &mut rx, id).await?.to_string())
    };
    assert_eq!(next().await?, "[i64:1, i64:1]");
    held.push(ctx.rt.compile(ArcStr::from("a <- 5")).await?);
    assert_eq!(next().await?, "[i64:5, i64:1]");
    ctx.shutdown().await;
    Ok(())
}

// A module with an interface raises to an ascribed catch outside it: the
// ascription covers the raise, so the module's check writes nothing.
run!(
    module_raises_to_an_ascribed_outer_catch,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:2, i64:0]"),
    "/test.gx" => r#"
        let mut n = 0;
        catch(e: Error<ErrChain<`E>>) n <- e ~ n + 1;
        mod m;
        let result = (m::y, n)
    "#,
    "/test/m.gxi" => r#"
        val y: i64;
    "#,
    "/test/m.gx" => r#"
        let f = |x: i64| -> i64 select x { 1 => error(`E)?, x => x };
        let y = f(2)
    "#; FuseExpect::Jit);

// A typedef a signature applies writes its parameter's bound for the
// variables it is applied to, a member of a union argument included, on
// the interface's side as on the implementation's.
run!(
    interface_typedef_bound_reaches_open_members,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(2))),
    "/test.gx" => r#"
        mod m;
        let result = m::f([1, 2])
    "#,
    "/test/m.gxi" => r#"
        type T<'a: Discernible> = Array<'a>;
        val f: fn(x: T<[i64, 'b]>) -> i64
    "#,
    "/test/m.gx" => r#"
        let f = |x: T<[i64, 'b]>| -> i64 array::len(x)
    "#; FuseExpect::Jit);

run!(
    interface_typedef_bound_is_the_bound_written_out,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(2))),
    "/test.gx" => r#"
        mod m;
        let result = m::f([1, 2])
    "#,
    "/test/m.gxi" => r#"
        type T<'a: Discernible> = Array<'a>;
        val f: fn<'b: Discernible>(x: T<[i64, 'b]>) -> i64
    "#,
    "/test/m.gx" => r#"
        let f = |x: T<[i64, 'b]>| -> i64 array::len(x)
    "#; FuseExpect::Jit);

// A dynamic module whose source goes bottom keeps its loaded body
// running: a write through its exported `&mut` reaches the body that cycle.
run!(dynamic_module_runs_on_under_a_bottom_source, r#"{
  let mut step = 0;
  step <- select step { k if k < 3 => (k ~ step) + 1, _ => never() };
  let mut src0: [string, Error<`E>] = "let mut x = 0; let rx = &mut x; let y = x * 10";
  let status = mod foo dynamic {
    sig { use core; val rx: &mut i64; val y: i64 };
    source src0$
  };
  src0 <- select step { 1 => step ~ error(`E), _ => never() };
  *foo::rx <- select step { 1 => step ~ 5, _ => never() };
  select step { 3 => foo::y, _ => never() }
}"#, |v: Result<&Value>| matches!(v, Ok(Value::I64(50))); FuseExpect::Jit);

// Two dynamic modules named alike in two blocks are two modules: each one's
// abstract type is its own, keyed by where its `mod` statement is written.
const TWO_BLOCK_MODULES: &str = r#"
{
  let a = {
    let s = mod m dynamic {
      sig { type T; val mk: fn(x: i64) -> T; val get: fn(t: T) -> i64 };
      source "type T = Abstract<i64>; let mk = |x: i64| -> T T(x); let get = |t: T| -> i64 t.0"
    };
    select s { error as e => never(e), null as _ => m::get(m::mk(41)) }
  };
  let b = {
    let s = mod m dynamic {
      sig { type T; val mk: fn(x: string) -> T; val get: fn(t: T) -> string };
      source "type T = Abstract<string>; let mk = |x: string| -> T T(x); let get = |t: T| -> string t.0"
    };
    select s { error as e => never(e), null as _ => m::get(m::mk("hello")) }
  };
  a + str::len(b)
}
"#;
run!(two_block_modules, TWO_BLOCK_MODULES, is(Value::I64(46)); FuseExpect::Jit);

const TWO_BLOCK_MODULES_CROSSED: &str = r#"
{
  let a = {
    let s = mod m dynamic {
      sig { type T; val mk: fn(x: i64) -> T; val get: fn(t: T) -> i64 };
      source "type T = Abstract<i64>; let mk = |x: i64| -> T T(x); let get = |t: T| -> i64 t.0"
    };
    select s { error as e => never(e), null as _ => m::mk(41) }
  };
  let s = mod m dynamic {
    sig { type T; val mk: fn(x: i64) -> T; val get: fn(t: T) -> i64 };
    source "type T = Abstract<i64>; let mk = |x: i64| -> T T(x); let get = |t: T| -> i64 t.0 + 1"
  };
  select s { error as e => never(e), null as _ => m::get(a) }
}
"#;
run!(two_block_modules_crossed, TWO_BLOCK_MODULES_CROSSED, refused("type mismatch T does not contain T"); FuseExpect::None);

// A glob `use` in a collection callback: forked slots each compile the
// callback's body, and its glob is registered once.
const GLOB_IN_FORKED_SLOTS: &str = r#"
{ let a = [1, 2]; array::map(a, |x: i64| { use str::*; let w = once(x); len("ab") + w }) }
"#;
run!(glob_in_forked_slots, GLOB_IN_FORKED_SLOTS, |v: Result<&Value>| matches!(
    v,
    Ok(Value::Array(a)) if &a[..] == [Value::I64(3), Value::I64(4)]
); FuseExpect::Jit);

// An instance compiles its body again over the import table the check
// made: a `use` there installs nothing again, or `sub::*` would find the
// `sub` its own statement's `m::*` brings. A function reads what a block
// does.
run!(
    a_use_of_a_body_installs_once,
    prints(
        r#"[["outer", "outer", "outer", "outer"], ["outer-1", "outer-2"], ["outer", i64:1], [i64:1, "m", i64:1]]"#
    ),
    "/test.gx" => r#"
        mod sub;
        mod m;
        mod k;
        let v = "outer";
        let block = { use {sub::*, m::*}; v };
        let two = |p| { use {sub::*, m::*}; v };
        let group = |p| { use {m::*, sub::*}; v };
        let rec deep = |n: i64| -> string select n {
            0 => { use {sub::*, m::*}; v },
            n => deep(n - 1)
        };
        let each = array::map([1, 2], |x| { use {sub::*, m::*}; "[v]-[x]" });
        let pair = |#d = { use {sub::*, m::*}; v }, p| (d, p);
        let three = |p| { use {sub::*, m::*, k::*}; (q, w, kk) };
        let result = ((block, two(1), group(1), deep(2)), each, pair(1), three(1))
    "#,
    "/test/sub.gx" => "let q = 1",
    "/test/m.gx" => r#"mod sub; mod list; let w = "m""#,
    "/test/m/sub.gx" => "let v = 4702111234474983745",
    "/test/m/list.gx" => "let len = 2",
    "/test/k.gx" => "mod sub; mod list; let kk = 1",
    "/test/k/sub.gx" => "let v = 7",
    "/test/k/list.gx" => "let len = 3"
    ; FuseExpect::Jit
);

// A `use` read through what a module of its list brings waits for the
// module; one no module of the list can bring installs at once.
run!(
    a_use_goes_through_what_a_declared_module_brings,
    prints(
        r#"[["ui", "ui", "ui", "ui", "ui", "ui"], ["ui", "ui"], ["ui", "ui", "ui"], [i64:3, "`Read", i64:3], "t"]"#
    ),
    "/test.gx" => r#"
        let glob = { mod ui; use ui::*; use list::len; len([<1, 2>]) };
        let import = { mod ui; use ui::list; use list::len; len([<1, 2>]) };
        let through = { mod ui; use ui::*; use list::*; len([<1, 2>]) };
        let renamed = { mod ui; use ui::*; use list as l; l::len([<1, 2>]) };
        let bare = { mod ui; use ui::*; use list; list::len([<1, 2>]) };
        let group = { mod ui; use ui::*; use {list::len, str::len as slen}; select slen("abc") { 3 => len([<1, 2>]), _ => "" } };
        let called = |x| { mod ui; use ui::*; use list::len; len(x) };
        let slots = array::map([[<1>]], |x| { mod ui; use ui::*; use list::len; len(x) });
        let later = { mod a; use ui::*; mod ui; use list::len; len([<1, 2>]) };
        let iface = { mod s; (s::r, s::q) };
        let pkg = { use ui::*; use str::len; let n = len("abc"); mod ui; n };
        let above = { use ui::*; use sys::fs::Mode; type Op = {mode: Mode}; let o: Op = {mode: `Read}; mod ui; "[o.mode]" };
        let direct = { let n = str::len("abc"); use ui::*; mod ui; n };
        let tr = { mod t; use t::*; use Collection::map; map(1) };
        let result = (
            (glob, import, through, renamed, bare, group),
            (called([<1, 2>]), slots[0]$),
            (later, iface.0, iface.1),
            (pkg, above, direct),
            tr
        )
    "#,
    "/test/ui.gx" => "mod list",
    "/test/ui/list.gx" => r#"let len = |x| "ui""#,
    "/test/a.gx" => "let y = 1",
    "/test/t.gx" => r#"trait Collection { val map: fn(self) -> string }; impl Collection for i64 { let map = |x| "t" }"#,
    "/test/s.gxi" => "mod ui; use ui::*; use str::len as slen; val r: string; val q: string",
    "/test/s.gx" => r#"use list::len; let r = len([<1, 2>]); let q = select slen("abc") { 3 => "ui", _ => "" }"#,
    "/test/s/ui.gx" => "mod list",
    "/test/s/ui/list.gx" => r#"let len = |x| "ui""#
    ; FuseExpect::Jit
);

// The first name of a `use`'s path is what a reader of the list finds it
// to be, wherever in the list the `use` that brings it stands. `a` and
// `list` are read from what the others bring, not from around the list.
run!(
    the_uses_of_a_list_mean_the_same_in_any_order,
    prints(
        r#"[["a.sub", "a.sub", "a.sub"], ["b.a.sub", "b.a.sub", "b.a.sub"], ["a.sub", "a.sub"], ["a.sub", "a.sub"], ["b.c", "b.c"], ["c.list", "c.list"], ["ab.list", "ab.list", "ab.list"]]"#
    ),
    "/test.gx" => r#"
        mod a;
        mod b;
        mod c;
        mod sub;
        let glob = { use a::*; use sub::x; x };
        let glob_after = { use sub::x; use a::*; x };
        let called = |z| { use sub::x; use a::*; x };
        let chain = { use b::*; use a::*; use sub::*; x };
        let chain_back = { use sub::*; use a::*; use b::*; x };
        let chain_mixed = { use a::*; use sub::*; use b::*; x };
        let bare = { use a::*; use sub; sub::x };
        let bare_after = { use sub; use a::*; sub::x };
        let renamed = { use a::*; use sub as s; s::x };
        let renamed_after = { use sub as s; use a::*; s::x };
        let value = { use c::x as b; use b::*; b };
        let value_after = { use b::*; use c::x as b; b };
        let reached = { use list::len; use inner::*; use c::*; len([<1>]) };
        let reached_after = { use c::*; use inner::*; use list::len; len([<1>]) };
        let waits = { mod ab; use ab::*; use inner::*; use list::len; len([<1>]) };
        let waits_after = { mod ab; use list::len; use inner::*; use ab::*; len([<1>]) };
        let waits_direct = { mod ab; use list::len; use ab::inner::*; len([<1>]) };
        let result = (
            (glob, glob_after, called(1)),
            (chain, chain_back, chain_mixed),
            (bare, bare_after),
            (renamed, renamed_after),
            (value, value_after),
            (reached, reached_after),
            (waits, waits_after, waits_direct)
        )
    "#,
    "/test/a.gx" => "mod sub; let y = 1",
    "/test/a/sub.gx" => r#"let x = "a.sub""#,
    "/test/b.gx" => "mod a; mod c; let w = 1",
    "/test/b/a.gx" => "mod sub; let q = 1",
    "/test/b/a/sub.gx" => r#"let x = "b.a.sub""#,
    "/test/b/c.gx" => r#"let x = "b.c""#,
    "/test/c.gx" => r#"mod inner; let x = "c""#,
    "/test/c/inner.gx" => "mod list",
    "/test/c/inner/list.gx" => r#"let len = |x| "c.list""#,
    "/test/sub.gx" => r#"let x = "sub""#,
    "/test/ab.gx" => "mod inner",
    "/test/ab/inner.gx" => "mod list",
    "/test/ab/inner/list.gx" => r#"let len = |x| "ab.list""#
    ; FuseExpect::Jit
);

// So it is in an interface, and where the path leads to its own module by
// `self`, by `package` or by name.
run!(
    the_uses_of_a_module_mean_the_same_in_any_order,
    prints(r#"["s", "t", "a.list", "a.list", "a.list", "a.list"]"#),
    "/test.gx" => r#"
        mod a;
        mod s;
        mod t;
        mod by_self;
        mod by_name;
        mod renamed;
        mod top;
        let result = (s::r, t::r, by_self::r, by_name::r, renamed::r, top::r)
    "#,
    "/test/a.gx" => "mod list; let y = 1",
    "/test/a/list.gx" => r#"type T = string; let x = "a.list""#,
    "/test/s.gxi" => "use list::T; use super::a::*; val r: T",
    "/test/s.gx" => r#"let r = "s""#,
    "/test/t.gxi" => "use super::a::*; use list::T; val r: T",
    "/test/t.gx" => r#"let r = "t""#,
    "/test/by_self.gx" => "use self::list::x; use super::a::*; let r = x",
    "/test/by_name.gx" => "use super::by_name::list::x; use super::a::*; let r = x",
    "/test/renamed.gx" => "use self::l::x; use super::a::list as l; let r = x",
    "/test/top.gx" => "use list as l; use l::x; use super::a::*; let r = x"
    ; FuseExpect::Jit
);

// Each of the two brings the first name of the other's path: neither is
// read first, whatever their order.
run!(
    uses_that_wait_for_each_other_are_refused,
    refused("the first name of `use sub::*` is one `use a::*` of this block brings, and `use a::*` is read only after `use sub::*`"),
    "/test.gx" => "mod a; mod sub; let result = { use sub::*; use a::*; x }",
    "/test/a.gx" => "mod sub; let x = 1",
    "/test/a/sub.gx" => "let x = 2",
    "/test/sub.gx" => "mod a; let x = 3",
    "/test/sub/a.gx" => "let x = 4"
    ; FuseExpect::None
);

run!(
    uses_that_wait_for_each_other_by_name_are_refused,
    refused("the first name of `use a::sub` is one `use sub::a` of this block brings"),
    "/test.gx" => "mod a; mod sub; let result = { use a::sub; use sub::a; (a::x, sub::x) }",
    "/test/a.gx" => "mod sub; let x = 1",
    "/test/a/sub.gx" => "mod a; let x = 2",
    "/test/a/sub/a.gx" => "let x = 5",
    "/test/sub.gx" => "mod a; let x = 3",
    "/test/sub/a.gx" => "mod sub; let x = 4",
    "/test/sub/a/sub.gx" => "let x = 6"
    ; FuseExpect::None
);

run!(
    uses_that_waited_for_each_other_renamed,
    prints("[i64:4, i64:2]"),
    "/test.gx" => "mod a; mod sub; let result = { use a::sub as s; use sub::a as q; (q::x, s::x) }",
    "/test/a.gx" => "mod sub; let x = 1",
    "/test/a/sub.gx" => "mod a; let x = 2",
    "/test/a/sub/a.gx" => "let x = 5",
    "/test/sub.gx" => "mod a; let x = 3",
    "/test/sub/a.gx" => "mod sub; let x = 4",
    "/test/sub/a/sub.gx" => "let x = 6"
    ; FuseExpect::Jit
);

run!(
    a_glob_that_brings_the_name_it_was_reached_by_is_refused,
    refused("the first name of `use c::d` is one `use d::*` of this block brings, and `use d::*` is read only after `use c::d`"),
    "/test.gx" => "mod c; let result = { use d::*; use c::d; x }",
    "/test/c.gx" => "mod d",
    "/test/c/d.gx" => "mod c; let x = 1",
    "/test/c/d/c.gx" => "let x = 2"
    ; FuseExpect::None
);

// So is a statement that itself binds the name it read.
run!(
    a_use_that_binds_the_name_it_read_is_refused,
    refused("the first name of `use {a::x, c as a}` is one `use a::*` of this block brings, and `use a::*` is read only after `use {a::x, c as a}`"),
    "/test.gx" => "mod a; mod c; let result = { use {c as a, a::x}; use a::*; x }",
    "/test/a.gx" => "let x = 1",
    "/test/c.gx" => "mod a; let y = 2",
    "/test/c/a.gx" => "let x = 3"
    ; FuseExpect::None
);

// `use a::*` waits for a `use` that names nothing without it: refused
// where the glob is written first too.
run!(
    a_use_that_names_only_what_waits_for_it_is_refused,
    refused("use: no module `list::c` in scope"),
    "/test.gx" => "mod a; let result = { use a::*; use {a::list as a, list::c::*}; x }",
    "/test/a.gx" => "mod list; let y = 1",
    "/test/a/list.gx" => "mod c; let y = 2",
    "/test/a/list/c.gx" => "let x = 3"
    ; FuseExpect::None
);

run!(
    a_name_of_a_module_reached_by_name,
    is(Value::I64(1)),
    "/test.gx" => "mod c; let result = { use d::x; use c::d; x }",
    "/test/c.gx" => "mod d",
    "/test/c/d.gx" => "mod c; let x = 1",
    "/test/c/d/c.gx" => "let x = 2"
    ; FuseExpect::Jit
);

// The name such a `use` binds is read above the module as no other's.
run!(
    a_name_of_a_use_that_waits_is_refused_above_the_module,
    refused("count names what a `use` of this module (`use list::count`) imports from a declaration later in this module"),
    "/test.gx" => "use ui::list; let result = count(1); mod ui; use list::count",
    "/test/ui.gx" => "mod list",
    "/test/ui/list.gx" => "let count = |x| x"
    ; FuseExpect::None
);

// An interface is bound before its modules compile: the package of the name
// is not what its `use` means.
run!(
    an_interface_use_through_its_own_module_is_refused,
    refused("write this `use` in the implementation"),
    "/test.gx" => "mod s; let result = s::r",
    "/test/s.gxi" => "mod ui; use ui::*; use list::len; val r: string",
    "/test/s.gx" => r#"let r = "[len([<1, 2>])]""#,
    "/test/s/ui.gx" => "mod list",
    "/test/s/ui/list.gx" => r#"let len = |x| "ui""#
    ; FuseExpect::None
);

run!(
    an_interface_use_through_a_later_sibling_is_refused_by_its_name,
    refused("imports from module `/test/ui`, which a later statement declares"),
    "/test.gx" => "mod s; mod ui; let result = s::r",
    "/test/s.gxi" => "use super::ui::*; use list::T; val r: T",
    "/test/s.gx" => "let r = 3",
    "/test/ui.gx" => "mod list",
    "/test/ui/list.gx" => "type T = i64"
    ; FuseExpect::None
);

run!(
    an_interface_names_a_type_of_its_modules_module_by_path,
    is(Value::I64(3)),
    "/test.gx" => "mod s; let result = s::r.opt",
    "/test/s.gxi" => "mod ui; val r: ui::list::Option<i64>",
    "/test/s.gx" => "use ui::*; use list::Option; let r: Option<i64> = {opt: 3}",
    "/test/s/ui.gx" => "mod list",
    "/test/s/ui/list.gx" => "type Option<'a> = {opt: 'a}"
    ; FuseExpect::Jit
);

// A function a dynamic module's load made reads the load's own table.
run!(
    a_use_of_a_loads_function_installs_once,
    is(Value::from("outer")),
    "/test.gx" => r##"
        mod sub;
        mod m;
        mod k;
        let v = "outer";
        let st = mod d dynamic {
            sig {
                use super::v;
                use super::sub;
                use super::m;
                use super::k;
                val g: fn(p: i64) -> string
            };
            source r#"let g = |p: i64| -> string { use {sub::*, m::*, k::*}; v }"#
        };
        let result = select st { error as e => never(dbg(e)), null as _ => d::g(2) }
    "##,
    "/test/sub.gx" => "let q = 1",
    "/test/m.gx" => "mod sub; let w = 1",
    "/test/m/sub.gx" => "let v = 5",
    "/test/k.gx" => "mod sub; let kk = 1",
    "/test/k/sub.gx" => "let v = 7"
    ; FuseExpect::None
);

// A dynamic module written in a function of another's load is compiled
// again at each call, and its body sees what its sig imports each time.
run!(
    a_module_in_a_loads_function_keeps_its_imports,
    prints("[i64:6, i64:7, i64:16]"),
    "/test.gx" => r##"
        let k = 5;
        let st = mod d dynamic {
            sig {
                use core;
                use super::k;
                val g: fn(p: i64) -> i64;
                val h: fn(p: i64) -> i64
            };
            source r#"
                let kk = k;
                let g = |p: i64| -> i64 {
                    let st = mod e dynamic {
                        sig { use core; use super::kk; val v: i64 };
                        source "let v = max(kk, 1)"
                    };
                    select st { error as e => never(dbg(e)), null as _ => e::v + p }
                };
                let h = |p: i64| -> i64 g(p) + 1
            "#
        };
        let result = select st {
            error as e => never(dbg(e)),
            null as _ => [d::g(1), d::g(2), d::h(10)]
        }
    "##
    ; FuseExpect::None
);

/// A module in a select arm that sleeps for ep 5 to 8, while a binding of
/// the module is written through the `&mut` the arm hands out (`REF`), at
/// ep 6 and 7. The writes stand and the wake (ep 9) fires nothing: the
/// readers that slept with the binding (the arm's `ARM` beside the
/// module's own reader) read the last value written and count its first
/// value alone; the escaped reader outside counts that and both writes,
/// which it saw live. The result is `ARM`'s value and the outside
/// reader's count.
const ARM_WAKE: &str = "{
  let mut ep = 0;
  ep <- select ep { n if n < 12 => n + 1, _ => never() };
  let is_on = select ep { n if n > 4 && n < 9 => false, _ => true };
  let mut rv: [&mut i64, null] = null;
  let r = select is_on {
    true => { mod a; rv <- once(ep) ~ REF; ARM },
    false => never()
  };
  let rr = rv$;
  *rr <- select ep { 6 => 50, 7 => 70, _ => never() };
  let outside = count(*rr);
  select ep { 12 => (r, outside), _ => never() }
}";

async fn arm_wake(
    rf: &str,
    arm: &str,
    files: &[(&str, &str)],
    mode: Mode,
) -> Result<Vec<String>> {
    let code = ARM_WAKE.replace("REF", rf).replace("ARM", arm);
    super::delivery::result_updates(&code, files, mode).await
}

// A module with no interface: the arm's `count(a::v)` and the module's
// own see no fire at the wake, and the arm reads the value written.
async fn module_let_written_asleep_stands_for_the_arm_around_it(
    mode: Mode,
) -> Result<()> {
    let files = [("/test/a.gx", "let mut v = 1; let c = count(v); let r = &mut v")];
    let got = arm_wake("a::r", "(count(a::v), a::c, a::v)", &files, mode).await?;
    assert_eq!(got, ["[[1, 1, 70], 3]"], "{mode:?}");
    Ok(())
}

modes!(module_let_written_asleep_stands_for_the_arm_around_it);

// A submodule with no interface that its parent's interface exposes: the
// arm reads `a::b::v` after the `mod a` statement, as the parent's `r`
// reads `b::v`: neither sees a fire at the wake, and the arm reads the
// value written.
async fn exposed_submodule_let_written_asleep_stands_for_the_arm_around_it(
    mode: Mode,
) -> Result<()> {
    let files = [
        ("/test/a/mod.gx", "mod b; let r = count(b::v)"),
        ("/test/a/mod.gxi", "mod b; val r: i64"),
        ("/test/a/b.gx", "let mut v = 1; let rv = &mut v"),
    ];
    let arm = "(count(a::b::v), a::r, a::b::v)";
    let got = arm_wake("a::b::rv", arm, &files, mode).await?;
    assert_eq!(got, ["[[1, 1, 70], 3]"], "{mode:?}");
    Ok(())
}

modes!(exposed_submodule_let_written_asleep_stands_for_the_arm_around_it);

// A private `let` of a module with an interface, written through the
// `&mut` its interface exports: the escaped reader outside sees each
// write once, the readers in the arm see no fire at the wake, and the
// arm reads the value written.
async fn interface_module_private_let_written_asleep_stands(mode: Mode) -> Result<()> {
    let files = [
        ("/test/a.gx", "let mut w = 1; let c = count(w); let r = &mut w"),
        ("/test/a.gxi", "val c: i64; val r: &mut i64"),
    ];
    let got = arm_wake("a::r", "(count(*a::r), a::c, *a::r)", &files, mode).await?;
    assert_eq!(got, ["[[1, 1, 70], 3]"], "{mode:?}");
    Ok(())
}

modes!(interface_module_private_let_written_asleep_stands);

// `use super::sys` inside a block imports the local binding named `sys`
// and never grants the `sys` package; intentional `use sys;` / `use sys as s;`
// still grants the package.
run!(
    super_import_of_package_named_local_never_grants_package,
    r#"{
        let sys = 42;
        let s_val = mod m1 dynamic {
            sig { use super::sys as handle; val v: i64 };
            source "let v = handle"
        };
        let s_pkg = mod m2 dynamic {
            sig { use super::sys as handle; val v: Result<string, `IOError(string)> };
            source "let v = sys::fs::read_all(\"/nonexistent\")"
        };
        let s_alias = mod m3 dynamic {
            sig { use super::sys as handle; val v: Result<string, `IOError(string)> };
            source "let v = handle::fs::read_all(\"/nonexistent\")"
        };
        let s_grant = mod m4 dynamic {
            sig { use str; val n: i64 };
            source "let n = str::len(\"abc\")"
        };
        let s_grant_as = mod m5 dynamic {
            sig { use str as s; val n: i64 };
            source "let n = s::len(\"abcd\")"
        };
        let val_ok = select s_val { error as _ => false, null as _ => m1::v == 42 };
        let pkg_refused = select s_pkg { error as _ => true, null as _ => false };
        let alias_refused = select s_alias { error as _ => true, null as _ => false };
        let grant_ok = select s_grant { error as _ => false, null as _ => m4::n == 3 };
        let grant_as_ok = select s_grant_as { error as _ => false, null as _ => m5::n == 4 };
        val_ok && pkg_refused && alias_refused && grant_ok && grant_as_ok
    }"#,
    is(Value::Bool(true))
);

// Without a binding named `sys` above, `use super::sys` in a dynamic sig
// is refused at check time (never resolves to the `sys` package).
run!(
    super_import_of_package_without_binding_is_refused,
    r#"{
        let st = mod m dynamic {
            sig { use super::sys; val v: i64 };
            source "let v = 1"
        };
        st
    }"#,
    refused("the sig imports `sys`, which nothing above this module declares");
    FuseExpect::None
);

// `use super::sys::fs` never reaches the `sys` package through `super::`.
run!(
    super_import_of_package_submodule_is_refused,
    r#"{
        let st = mod m dynamic {
            sig { use super::sys::fs; val v: i64 };
            source "let v = 1"
        };
        st
    }"#,
    refused("no module `super::sys` in scope");
    FuseExpect::None
);

// Rolling back a failed dynamic reload leaves live core-trait hook sites
// intact so restoring `env` never resurrects deleted hook bindings in `by_id`.
async fn failed_dynamic_reload_preserves_live_core_hook_bindings(
    mode: Mode,
) -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{fixture_runtime, next_update};

    let code = ArcStr::from(
        r##"{
            let mut ep = 0;
            ep <- select ep { n if n < 8 => n + 1, _ => never() };
            let mut src: string = never();
            src <- select ep {
                1 => r#"type C = Abstract<i64>; impl Display for C { let fmt = |c| "A<[c.0]>" }; let f = |x: i64| str::len("[C(x)]")"#,
                3 => r#"type C = Abstract<string>; impl Display for C { let fmt = |c| "B<[c.0]>" }; let other = 1"#,
                5 => r#"let f = |x: i64| x"#,
                _ => never()
            };
            let st = mod d dynamic {
                sig { use core; use str; val f: fn(x: i64) -> i64 };
                source src
            };
            let v = d::f(ep);
            select ep { 8 => ep ~ v, _ => never() }
        }"##,
    );
    let (ctx, mut rx) = fixture_runtime([], &crate::TEST_REGISTER, mode, |_| {}).await?;
    let mut after = [0usize; 3];
    for slot in &mut after {
        let compiled = ctx.rt.compile(code.clone()).await?;
        let val = next_update(&ctx.rt, &mut rx, compiled.exprs[0].id).await?;
        assert_eq!(val, Value::I64(8), "{mode:?}");
        drop(compiled);
        ctx.rt.wait_idle().await?;
        *slot = ctx.rt.env_stats().await?.by_id_len;
    }
    ctx.shutdown().await;
    assert_eq!(after[0], after[1], "{mode:?}: by_id_len grew: {after:?}");
    assert_eq!(after[1], after[2], "{mode:?}: by_id_len grew: {after:?}");
    Ok(())
}

modes!(failed_dynamic_reload_preserves_live_core_hook_bindings);

// Unresolved `use` statements inside a lambda default or lambda body are
// refused by check and compile alike.
run!(
    missing_import_in_lambda_default_refused,
    r#"{
        let f = |#d = ({ use core::no_such_thing; "bar" }), x| x;
        f(0)
    }"#,
    refused("no `no_such_thing` in `core`");
    FuseExpect::None
);

run!(
    missing_import_in_lambda_body_refused,
    r#"{
        let f = |x: i64| { use core::no_such_thing; x };
        f(0)
    }"#,
    refused("no `no_such_thing` in `core`");
    FuseExpect::None
);

run!(
    failed_dynamic_module_in_default_leaves_earlier_epoch_cells_clean,
    r#"{
        let g = |b: bool| {
            let f = |#d = ({
                let mut y = never();
                let r = &mut y;
                let status = mod d dynamic {
                    sig {
                        use super::y;
                        use super::r;
                        val h: fn(x: i64) -> i64;
                        val g: fn(u: i64) -> i64
                    };
                    source "let h = |x| { *super::r <- x; x }; let g = |u: i64| -> i64 u + super::y"
                };
                select status {
                    error as _ => never(),
                    null as _ => d::g(d::h(5))
                }
            }), x: i64| x;
            f(0)
        };
        g(true) + g(false)
    }"#,
    is(Value::I64(0))
);

// Dynamic module importing `Alias<'a> = Hidden<'a>` (while `Hidden<'a> = 'a` is pruned
// from its `imported_view`) must still reject `type Bad = Alias<Bad>`.
run!(
    dynamic_module_non_contractive_through_pruned_alias_refused,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        type Hidden<'a> = 'a;
        type Alias<'a> = Hidden<'a>;
        let st = mod m dynamic {
            sig { use core; use super::Alias; val x: i64 };
            source "type Bad = Alias<Bad>; let x = 1"
        };
        let result = select st {
            error as e => str::contains(#part: "refers back to itself", "[e]"),
            null as _ => false
        }
    "#;
    FuseExpect::Jit
);

// User-written `ErrChain` inside a sandboxed dynamic module without `use core` must not
// double-wrap on `?`.
run!(
    dynamic_module_user_errchain_does_not_double_wrap_on_qop,
    is(Value::Bool(true)),
    "/test.gx" => r##"
        type MyChain<'a> = ErrChain<'a>;
        let st = mod m dynamic {
            sig {
                use super::MyChain;
                val f: fn(x: [i64, Error<MyChain<`E>>]) -> i64 throws Error<MyChain<`E>>
            };
            source r#"let f = |x: [i64, Error<MyChain<`E>>]| x?"#
        };
        let mut raised: [i64, Error<ErrChain<`E>>] = never();
        let _ = {
            catch(e: Error<ErrChain<`E>>) raised <- e;
            let g = |v: [i64, Error<`E>]| v?;
            g(select st { null as n => n ~ error(`E), error as _ => never() })
        };
        let mut ok: bool = never();
        catch(e: Error<ErrChain<`E>>) ok <- e.0.error == `E;
        let _ = m::f(raised);
        let result = select st { error as _ => false, null as _ => ok }
    "##;
    FuseExpect::Jit
);

// An opaque abstract type in a dynamic module's `sig` cannot hide an expansive cycle
// through a `Helper` typedef once the dynamic body supplies the representation.
run!(
    dynamic_sig_opaque_abstract_expansive_cycle_refused,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let st = mod m dynamic {
            sig {
                use core;
                type W<'a>;
                type Helper<'a> = [`N, `C(W<Array<'a>>)];
                val x: i64
            };
            source "type W<'a> = Abstract<Helper<'a>>; let x = 1"
        };
        let result = select st {
            error as e => str::contains(#part: "grows its parameter", "[e]"),
            null as _ => false
        }
    "#;
    FuseExpect::Jit
);

run!(
    sig_forward_non_contractive_typedef_refused,
    refused("refers back to itself"),
    "/test.gx" => r#"
        mod m;
        let result = m::x
    "#,
    "/test/m.gxi" => r#"
        type T = G<[i64, T]>;
        type G<'a> = 'a;
        val x: i64
    "#,
    "/test/m.gx" => r#"
        type T = G<[i64, T]>;
        type G<'a> = 'a;
        let x = 1
    "#;
    FuseExpect::None
);

run!(
    sig_forward_expansive_typedef_refused,
    refused("grows its parameter"),
    "/test.gx" => r#"
        mod m;
        type B<'b> = m::A<'b>;
        let result = m::x
    "#,
    "/test/m.gxi" => r#"
        use super::B;
        type A<'a> = [`N, `C(B<Array<'a>>)];
        val x: i64
    "#,
    "/test/m.gx" => r#"
        use super::B;
        type A<'a> = [`N, `C(B<Array<'a>>)];
        let x = 1
    "#;
    FuseExpect::None
);

async fn replace_imports_parallel_lambda_instances_do_not_panic(
    mode: Mode,
) -> Result<()> {
    use arcstr::literal;
    use graphix_compiler::CFlag;
    use graphix_package_core::testing::{TestCtx, config, next_update};
    let (tx, mut rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags() | CFlag::ReplaceImports),
    )
    .await?;
    let r = ctx
        .rt
        .compile(literal!(
            r#"{
                let f = |z| { use array::len; use list::len; (z, len([<1>])) };
                let a = f(1);
                let b = f("s");
                (a, b)
            }"#
        ))
        .await?;
    let v = next_update(&ctx.rt, &mut rx, r.exprs[0].id).await?;
    assert_eq!(format!("{v}"), r#"[[i64:1, i64:1], ["s", i64:1]]"#);
    ctx.shutdown().await;
    Ok(())
}

modes!(replace_imports_parallel_lambda_instances_do_not_panic);

// Rebinding a dynamic call site away from a callee that called a fn-typed
// argument: a `let mut` fn binding accepts writes, while an immutable `let` fn
// binding refuses writes even after the call site rebinds away.
async fn dynamic_call_rebind_releases_fn_arg_static_hold(mode: Mode) -> Result<()> {
    use arcstr::literal;
    use graphix_package_core::testing::{TestCtx, config, next_update};
    let (tx, mut rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags()),
    )
    .await?;
    let r1 = ctx
        .rt
        .compile(literal!(
            r#"let mut h = |x: i64| x + 1;
               let imm = |x: i64| x + 1;
               let call_g = |g: fn(i64) -> i64| g(1);
               let ignore_g = |_: fn(i64) -> i64| 0;
               let mut flag = true;
               let d = select flag { true => call_g, false => ignore_g };
               let imm_call = d(imm);
               d(h)"#
        ))
        .await?;
    let v1 = next_update(&ctx.rt, &mut rx, r1.exprs.last().unwrap().id).await?;
    assert_eq!(v1, Value::I64(2));
    let _r2 = ctx.rt.compile(literal!("flag <- false")).await?;
    let v2 = next_update(&ctx.rt, &mut rx, r1.exprs.last().unwrap().id).await?;
    assert_eq!(v2, Value::I64(0));
    let _r3 = ctx.rt.compile(literal!("h <- |x: i64| x + 10")).await?;
    let _r4 = ctx.rt.compile(literal!("flag <- true")).await?;
    let v3 = next_update(&ctx.rt, &mut rx, r1.exprs.last().unwrap().id).await?;
    assert_eq!(v3, Value::I64(11));
    let err = ctx.rt.compile(literal!("imm <- |x: i64| x + 10")).await.unwrap_err();
    assert!(
        format!("{err:#}").contains("cannot write `imm`: binding is not declared `mut`"),
        "{err:#}"
    );
    ctx.shutdown().await;
    Ok(())
}

modes!(dynamic_call_rebind_releases_fn_arg_static_hold);

run!(
    dynamic_reload_redefining_type_does_not_collide_in_jit_kernel_cache,
    r##"{
        let wrap = |x| (x, x);
        let mut tick = 0;
        tick <- select tick < 1 { true => tick + 1, false => never() };
        let src = select tick {
            0 => r#"type T = string; let t: T = "hello"; let w = super::wrap(t); let v: Any = w.0"#,
            _ => r#"type T = i64; let t: T = 42; let w = super::wrap(t); let v: Any = w.0"#
        };
        let st = mod m dynamic { sig { use super::wrap; val v: Any }; source src };
        select (tick, st, m::v) {
            (i64, null, i64) as (1, null, n) => n,
            _ => never()
        }
    }"##,
    is(Value::I64(42))
);

run!(
    abstract_value_retains_param_typedef_and_key_after_dynamic_reload,
    r##"{
        type B<'p> = Abstract<'p>;
        impl Display for B<i64> {
            let fmt = |b: B<i64>| "custom([b.0])"
        };
        impl Cast for B<i64> {};
        let mk = |x: 'a| B(x);
        let mut src = r"type Int = i64; let v: Int = 1; let x: B<Int> = mk(v); let out: Any = x";
        let st = mod d dynamic {
            sig {
                use super::B;
                use super::mk;
                val out: Any
            };
            source src
        };
        let mut saved: B<i64> = never();
        saved <- select once(d::out) { B<i64> as b => b, _ => never() };
        let mut phase = 0;
        phase <- select once(saved) { B(_) => 1 };
        src <- select phase { 1 => r"let out: Any = 0", _ => never() };
        let reloaded = select st { null => count(st), _ => never() };
        let done = select reloaded { 2 => true, _ => never() };
        let a_saved: Any = done ~ saved;
        let disp = "[done ~ saved]";
        let sel_ok = select a_saved { B<i64> as _ => true, _ => false };
        let cast_i64 = cast<i64>(done ~ saved);
        let r = &mut saved.0;
        *r <- done ~ 2;
        let eq_after_patch = select saved { B(2) => saved == B(2), _ => never() };
        (disp, sel_ok, cast_i64, eq_after_patch)
    }"##,
    prints(r#"["custom(1)", true, i64:1, true]"#)
);

run!(
    abstract_widest_forbids_mut_ref_write_through_any,
    r#"{
        type W<'a, 'b: &mut 'a> = Abstract<'b>;
        let mut x: i64 = 1;
        let w: W<i64, &mut i64> = W(&mut x);
        let a: Any = w;
        select a {
            W(r) => *r <- r ~ "boom",
            _ => never()
        }
    }"#,
    refused("can't write through a read-only reference");
    FuseExpect::None
);

run!(
    trait_self_in_throws_refused_on_union_receiver,
    r#"{
        trait T { val m: fn(self) -> i64 throws Error<ErrChain<fn(self) -> i64>> };
        impl T for i64 { let m = |self| { error(|x: i64| x + 1)?; self } };
        impl T for string { let m = |self| { error(|x: string| str::len(x))?; 0 } };
        let f = |u: [i64, string]| {
            let mut out = 0;
            catch(e) out <- (e.0.error)("boom");
            out + T::m(u)
        };
        f(1)
    }"#,
    refused("self");
    FuseExpect::None
);

run!(
    cast_impl_on_multi_hop_abstract_alias_works,
    r#"{
        type Box<'a> = Abstract<'a>;
        type Alias<'a> = Box<'a>;
        impl<'a> Cast for Alias<'a> {};
        let f = |x| json::write_str(Box(x));
        f(42)$
    }"#,
    is(Value::String("{\"Box\":42}".into()));
    FuseExpect::None
);

async fn deleted_dynamic_module_keeps_sig_trait_for_host_closure(
    mode: Mode,
) -> Result<()> {
    use arcstr::literal;
    use graphix_package_core::testing::{TestCtx, config, next_update};
    let (tx, mut rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags()),
    )
    .await?;
    let mod_res = ctx
        .rt
        .compile(literal!(
            r#"mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" }"#
        ))
        .await?;
    let _ = next_update(&ctx.rt, &mut rx, mod_res.exprs[0].id).await?;
    let _host = ctx
        .rt
        .compile(literal!(
            r#"impl m::T for i64 { let m = |s| s + 100 };
               let host_mono = |x: i64| m::T::m(x);
               let host_poly = |x| m::T::m(x)"#
        ))
        .await?;
    // Delete the dynamic module while the host closures survive.
    drop(mod_res);
    ctx.rt.wait_idle().await?;
    let call_mono = ctx.rt.compile(literal!("host_mono(42)")).await?;
    let v = next_update(&ctx.rt, &mut rx, call_mono.exprs[0].id).await?;
    assert_eq!(v, Value::I64(142), "{mode:?}");
    let call_poly = ctx.rt.compile(literal!("host_poly(42)")).await?;
    let v = next_update(&ctx.rt, &mut rx, call_poly.exprs[0].id).await?;
    assert_eq!(v, Value::I64(142), "{mode:?}");

    // Redeclaring m::T with a different signature isolates old host_poly from
    // the new trait's impls at typecheck0 (no ELAB-AUDIT).
    let mod_res2 = ctx
        .rt
        .compile(literal!(
            r#"mod m dynamic { sig { trait T { val m: fn(self) -> string } }; source "let _ = 0" }"#
        ))
        .await?;
    let _ = next_update(&ctx.rt, &mut rx, mod_res2.exprs[0].id).await?;
    let _impl2 =
        ctx.rt.compile(literal!(r#"impl m::T for string { let m = |s| s }"#)).await?;
    let bad = ctx.rt.compile(literal!(r#"host_poly("hi")"#)).await;
    assert!(bad.is_err(), "{mode:?}: old host_poly must refuse redeclared trait's impl");
    let call_poly2 = ctx.rt.compile(literal!("host_poly(42)")).await?;
    let v = next_update(&ctx.rt, &mut rx, call_poly2.exprs[0].id).await?;
    assert_eq!(v, Value::I64(142), "{mode:?}");
    let call_new = ctx.rt.compile(literal!(r#"m::T::m("hi")"#)).await?;
    let v = next_update(&ctx.rt, &mut rx, call_new.exprs[0].id).await?;
    assert_eq!(v, Value::String(literal!("hi")), "{mode:?}");
    ctx.shutdown().await;
    Ok(())
}

modes!(deleted_dynamic_module_keeps_sig_trait_for_host_closure);

// A dynamic module signature's trait default expression has its child modules
// resolved (`Expr::map_children` visits `SigKind::Trait` defaults).
run!(
    dynamic_module_sig_trait_default_resolves_submodule,
    is(Value::I64(40)),
    "/test.gx" => r#"
        let status = mod m dynamic {
            sig {
                trait T {
                    val f: fn(self) -> i64 = |self| { mod sub; sub::k }
                };
                impl T for i64
            };
            source "impl T for i64 {}"
        };
        let result = select status {
            error as e => never(dbg(e)),
            null as _ => m::T::f(2)
        }
    "#,
    "/test/sub.gx" => r#"
        let k = 40
    "#;
    FuseExpect::None
);

// Shadowing `core` (by an empty `mod core`, a fake `mod core`, or `use str as core`)
// cannot break or hijack `seq`/`on` lowering's internal core calls, while a
// dynamic module with no `use core;` is still refused.
run!(
    seq_lowering_hygienic_against_shadowed_core,
    prints("[i64:3, i64:10, i64:7]"),
    "/test.gx" => r#"
        mod core;
        let a = {
            let t = 1;
            on t { t + 2 }
        };
        let b = seq 5 { let x = 5; x + 5 };
        let c = {
            use str as core;
            seq 3 { 4 + 3 }
        };
        let result = (a, b, c)
    "#,
    "/test/core.gx" => r#"
        let filter = |a, b| 0;
        let once = |a| 0;
        let uniq = |a| 0
    "#
);

run!(
    dynamic_module_without_core_still_refuses_seq,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("seq in a dynamic module requires `use core;` in its sig")),
    "/test.gx" => r#"
        let status = mod m dynamic {
            sig { val x: i64 };
            source "let x = seq 1 { 1 }"
        };
        let result = select status {
            error as e => "[e]",
            null as _ => "ok"
        }
    "#;
    FuseExpect::Jit
);

// Qualified module function passed as callback inside `seq` stays static and
// fuses under `#[native]`.
run!(
    seq_qualified_module_callback_fuses_native,
    prints("[i64:2, i64:3]"),
    "/test.gx" => r#"
        mod m;
        let result = seq 1 { #[native] array::map([1, 2], m::f) }
    "#,
    "/test/m.gx" => r#"
        let f = |x: i64| x + 1
    "#;
    FuseExpect::Jit
);

run!(
    use_in_lambda_body_captures_open_outer_binding_renamed,
    prints(r#"["s-1", "4702111234474983745-1"]"#),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f = |x| { use self::acc as b; (b.a, x) };
        let z = f(1);
        acc <- once(z) ~ {a: [4702111234474983745]};
        let g = |i| { let v = z.0[0]$; "[v]-[i]" };
        let out = g(1);
        let result = array::group(out, |n, _| n == 2)
    "#;
    FuseExpect::Jit
);

run!(
    use_in_lambda_body_captures_open_outer_binding_named_above_and_fresh,
    prints(r#"[["s", "s", "s"], ["42", "42", "42"]]"#),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f_named = |x| { use self::acc; (acc.a, x) };
        let f_above = |x| { let v = (b.a, x); use self::acc as b; v };
        let f_fresh = |x| fresh x { use self::acc as b; (b.a, x) };
        let z1 = f_named(1);
        let z2 = f_above(2);
        let z3 = f_fresh(3);
        acc <- once((z1, z2, z3)) ~ {a: [42]};
        let out = ("[z1.0[0]$]", "[z2.0[0]$]", "[z3.0[0]$]");
        let result = array::group(out, |n, _| n == 2)
    "#;
    FuseExpect::Jit
);

run!(
    use_in_lambda_body_captures_open_outer_binding_module_and_glob,
    prints(r#"[["s", "s"], ["42", "42"]]"#),
    "/test.gx" => r#"
        mod st;
        mod u;
        let result = u::res
    "#,
    "/test/st.gx" => r#"
        let mut cur = {sel: ["s"]};
        let set = |v| { cur <- v; 0 }
    "#,
    "/test/u.gx" => r#"
        let mut local_cur = {sel: ["s"]};
        let f_mod = |x| { use super::st; (st::cur.sel, x) };
        mod inner;
        let z1 = f_mod(1);
        let z2 = inner::f_glob(2);
        let _ = super::st::set(once((z1, z2)) ~ {sel: [42]});
        local_cur <- once((z1, z2)) ~ {sel: [42]};
        let out = ("[z1.0[0]$]", "[z2.0[0]$]");
        let res = array::group(out, |n, _| n == 2)
    "#,
    "/test/u/inner.gx" => r#"
        let f_glob = |x| { use super::*; (local_cur.sel, x) }
    "#;
    FuseExpect::Jit
);

run!(
    use_in_explicit_generic_lambda_named_refused,
    refused("a generic function cannot capture `acc`"),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f = |x: 'a| { use self::acc; (acc.a, x) };
        let result = f(1)
    "#;
    FuseExpect::None
);

run!(
    use_in_explicit_generic_lambda_renamed_refused,
    refused("a generic function cannot capture `acc`"),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f = |x: 'a| { use self::acc as b; (b.a, x) };
        let result = f(1)
    "#;
    FuseExpect::None
);

run!(
    use_in_explicit_generic_lambda_read_above_use_refused,
    refused("a generic function cannot capture `acc`"),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f = |x: 'a| { let v = (b.a, x); use self::acc as b; v };
        let result = f(1)
    "#;
    FuseExpect::None
);

run!(
    use_in_explicit_generic_lambda_fresh_refused,
    refused("a generic function cannot capture `acc`"),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f = |x: 'a| fresh x { use self::acc as b; (b.a, x) };
        let result = f(1)
    "#;
    FuseExpect::None
);

run!(
    use_in_explicit_generic_lambda_module_refused,
    refused("a generic function cannot capture `cur`"),
    "/test.gx" => r#"
        mod st;
        mod u;
        let result = u::r
    "#,
    "/test/st.gx" => r#"
        let mut cur = {sel: ["s"]}
    "#,
    "/test/u.gx" => r#"
        let f = |x: 'a| { use super::st; (st::cur.sel, x) };
        let r = f(1)
    "#;
    FuseExpect::None
);

run!(
    use_in_explicit_generic_lambda_glob_refused,
    refused("a generic function cannot capture `cur`"),
    "/test.gx" => r#"
        let mut cur = {sel: ["s"]};
        mod u;
        let result = u::r
    "#,
    "/test/u.gx" => r#"
        let f = |x: 'a| { use super::*; (cur.sel, x) };
        let r = f(1)
    "#;
    FuseExpect::None
);

run!(
    missing_super_import_does_not_fall_through_to_core,
    refused("max not defined"),
    "/test.gx" => r#"
        mod c;
        let max = |a: i64, b: i64| 99;
        let result = (c::r, max(1, 2))
    "#,
    "/test/c.gx" => r#"
        use super::max;
        let r = max(1, 2)
    "#;
    FuseExpect::None
);

run!(
    missing_self_import_does_not_fall_through_to_core,
    refused("min not defined"),
    "/test.gx" => r#"
        let r = { let z = 1; use self::min; min(1, 2) };
        let min = |a: i64, b: i64| 99;
        let result = r
    "#;
    FuseExpect::None
);

run!(
    missing_self_import_does_not_fall_through_to_outer_block,
    refused("v not defined"),
    "/test.gx" => r#"
        let r = { let v = "block v"; let g = { use self::v; let z = 0; v }; g };
        let v = 7;
        let result = r
    "#;
    FuseExpect::None
);

run!(
    kind_miss_explicit_import_still_falls_through_to_glob,
    is(Value::I64(42)),
    "/test.gx" => r#"
        mod m;
        use m::sub::{self, *};
        let result = sub(41)
    "#,
    "/test/m.gx" => r#"
        mod sub
    "#,
    "/test/m/sub.gx" => r#"
        let sub = |x: i64| x + 1
    "#;
    FuseExpect::Jit
);

run!(
    static_mod_in_lambda_body_captures_open_outer_binding_use_path_and_fresh,
    prints(r#"[["s-1", "s-2", "s-3"], ["4702111234474983745-1", "4702111234474983745-2", "4702111234474983745-3"]]"#),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f_use = |x| { mod m_use; (m_use::get(0), x) };
        let f_path = |x| { mod m_path; (m_path::v, x) };
        let f_fresh = |x| fresh x { mod m_fresh; (m_fresh::v, x) };
        let z1 = f_use(1);
        let z2 = f_path(2);
        let z3 = f_fresh(3);
        acc <- once((z1, z2, z3)) ~ {a: [4702111234474983745]};
        let g = |z, i| { let v = z.0[0]$; "[v]-[i]" };
        let out = (g(z1, 1), g(z2, 2), g(z3, 3));
        let result = array::group(out, |n, _| n == 2)
    "#,
    "/test/m_use.gx" => r#"
        use super::acc;
        let get = |y| acc.a
    "#,
    "/test/m_path.gx" => r#"
        let v = super::acc.a
    "#,
    "/test/m_fresh.gx" => r#"
        let v = super::acc.a
    "#;
    FuseExpect::Jit
);

run!(
    static_mod_in_explicit_generic_lambda_refused,
    refused("a generic function cannot capture `acc`"),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f = |x: 'a| { mod sub; (sub::v, x) };
        let result = f(1)
    "#,
    "/test/sub.gx" => r#"
        let v = super::acc.a
    "#;
    FuseExpect::None
);

run!(
    use_order_in_lambda_body_captures_open_outer_binding_all_five_shapes,
    prints(r#"[["s-1", "s-2", "s-3", "s-4", "s-5"], ["4702111234474983745-1", "4702111234474983745-2", "4702111234474983745-3", "4702111234474983745-4", "4702111234474983745-5"]]"#),
    "/test.gx" => r#"
        mod sub;
        mod a;
        mod m;
        mod n;
        let f1 = |p| { use {sub::acc, a::*}; (acc.a, p) };
        let f2 = |p| { use {a::sub, sub::acc}; (acc.a, p) };
        let f3 = |p| { use {sub as t, a::*}; (t::acc.a, p) };
        let f4 = |p| { use {m::*, sub::*}; (acc.a, p) };
        let f5 = |p| { use n::sub; use sub::k as t; (sub::acc.a, p) };
        let z1 = f1(1);
        let z2 = f2(2);
        let z3 = f3(3);
        let z4 = f4(4);
        let z5 = f5(5);
        let trig = once((z1, z2, z3, z4, z5));
        let w1 = sub::set(trig ~ {a: [4702111234474983745]});
        let w2 = n::sub::set(trig ~ {a: [4702111234474983745]});
        let g = |z, i| { let v = z.0[0]$; "[v]-[i]" };
        let out = (g(z1, 1), g(z2, 2), g(z3, 3), g(z4, 4), g(z5, 5));
        let result = array::group(out, |n, _| n == 2)
    "#,
    "/test/sub.gx" => r#"
        mod k;
        let mut acc = {a: ["s"]};
        let set = |v| { acc <- v; null }
    "#,
    "/test/sub/k.gx" => r#"
        let q = 1
    "#,
    "/test/a.gx" => r#"
        mod sub
    "#,
    "/test/a/sub.gx" => r#"
        let acc = {a: ["inner"]}
    "#,
    "/test/m.gx" => r#"
        mod sub
    "#,
    "/test/m/sub.gx" => r#"
        let other = 1
    "#,
    "/test/n.gx" => r#"
        mod sub
    "#,
    "/test/n/sub.gx" => r#"
        mod k;
        let mut acc = {a: ["s"]};
        let set = |v| { acc <- v; null }
    "#,
    "/test/n/sub/k.gx" => r#"
        let q = 1
    "#;
    FuseExpect::Jit
);

run!(
    use_order_grouped_and_cyclic_in_explicit_generic_lambda_refused,
    refused("a generic function cannot capture `acc`"),
    "/test.gx" => r#"
        mod sub;
        mod a;
        let f = |p: 'a| { use {a::sub, sub::acc}; (acc.a, p) };
        let result = f(1)
    "#,
    "/test/sub.gx" => r#"
        let mut acc = {a: ["s"]}
    "#,
    "/test/a.gx" => r#"
        mod sub
    "#,
    "/test/a/sub.gx" => r#"
        let acc = {a: ["inner"]}
    "#;
    FuseExpect::None
);

run!(
    trait_own_name_in_val_bound_shadows_core_trait,
    r#"{
        trait Ord {
            val rank: fn(self) -> i64;
            val above: fn<'b: Ord>(self, o: 'b) -> bool = |s, o| Ord::rank(s) > Ord::rank(o)
        };
        impl Ord for i64 { let rank = |s| s };
        (Ord::above(2, 1), Ord::above(1, 2))
    }"#,
    prints("[true, false]");
    FuseExpect::Jit
);

run!(
    trait_own_name_in_val_bound_shadows_outer_trait,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for string { let show = |s| s };
        {
            trait Show {
                val name: fn(self) -> string;
                val both: fn<'b: Show>(self, o: 'b) -> i64 = |s, o| 1
            };
            impl Show for i64 { let name = |s| "[s]" };
            Show::both(1, 2)
        }
    }"#,
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    trait_own_name_in_val_bound_refuses_outer_trait_impl,
    r#"{
        trait Show { val show: fn(self) -> string };
        impl Show for string { let show = |s| s };
        {
            trait Show {
                val name: fn(self) -> string;
                val both: fn<'b: Show>(self, o: 'b) -> i64 = |s, o| 1
            };
            impl Show for i64 { let name = |s| "[s]" };
            Show::both(1, "s")
        }
    }"#,
    refused("type mismatch Show does not contain string");
    FuseExpect::None
);

run!(
    trait_self_supertrait_cycle_refused,
    r#"{
        trait Ord: Ord { val rank: fn(self) -> i64 };
        0
    }"#,
    refused("Ord names the trait");
    FuseExpect::None
);

#[tokio::test(flavor = "current_thread")]
async fn trait_own_name_in_val_bound_top_level_stmt() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{init, next_update};
    use tokio::sync::mpsc;
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let _t = ctx
        .rt
        .compile(ArcStr::from(
            "trait Ord { val rank: fn(self) -> i64; val above: fn<'b: Ord>(self, o: 'b) -> bool }",
        ))
        .await?;
    let _im = ctx
        .rt
        .compile(ArcStr::from(
            "impl Ord for i64 { let rank = |s| s; let above = |s, o| s > Ord::rank(o) }",
        ))
        .await?;
    let call = ctx.rt.compile(ArcStr::from("Ord::above(2, 1)")).await?;
    let val = next_update(&ctx.rt, &mut rx, call.exprs[0].id).await?;
    assert_eq!(val, Value::Bool(true));
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn trait_own_name_in_val_bound_top_level_stmt_with_default() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{init, next_update};
    use tokio::sync::mpsc;
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let _t = ctx
        .rt
        .compile(ArcStr::from(
            "trait Ord { val rank: fn(self) -> i64; val above: fn<'b: Ord>(self, o: 'b) -> bool = |s, o| Ord::rank(s) > Ord::rank(o) }",
        ))
        .await?;
    let _im =
        ctx.rt.compile(ArcStr::from("impl Ord for i64 { let rank = |s| s }")).await?;
    let call = ctx.rt.compile(ArcStr::from("Ord::above(2, 1)")).await?;
    let val = next_update(&ctx.rt, &mut rx, call.exprs[0].id).await?;
    assert_eq!(val, Value::Bool(true));
    ctx.shutdown().await;
    Ok(())
}

run!(
    trait_default_sees_later_use_of_own_method_over_outer,
    r#"{
        let g = |x: i64| 999;
        {
            trait Show {
                val f: fn(self) -> i64 = |s| 1;
                val h: fn(self) -> i64 = |s| g(s)
            };
            use Show::f as g;
            impl Show for i64 {};
            (Show::h(1), g(1))
        }
    }"#,
    prints("[i64:1, i64:1]");
    FuseExpect::Jit
);

run!(
    trait_default_with_later_other_trait_glob_use_refused_control,
    r#"{
        trait Show { val f: fn(self) -> i64 = |s| count([1]) };
        trait Later { val count: fn(self) -> i64 };
        impl Show for i64 {};
        use Later::*;
        Show::f(1)
    }"#,
    refused("imports from a declaration later");
    FuseExpect::None
);

run!(
    dynamic_module_sig_trait_and_method_use_loads,
    r#"{
        trait Disp { val other: fn(self) -> i64 };
        let s1 = mod kd dynamic {
            sig { use core; trait Disp { val show: fn(self) -> string }; use Disp::show; impl Disp for i64; val h: fn(x: i64) -> string };
            source "impl Disp for i64 { let show = |x| \"i\[x\]\" }; let h = |x| show(x)"
        };
        let s2 = mod kd2 dynamic {
            sig { use core; trait Display { val show: fn(self) -> string }; use Display::show; impl Display for i64; val h: fn(x: i64) -> string };
            source "impl Display for i64 { let show = |x| \"d\[x\]\" }; let h = |x| show(x)"
        };
        let s3 = mod kd3 dynamic {
            sig { use core; use Disp::show; trait Disp { val show: fn(self) -> string }; impl Disp for i64; val h: fn(x: i64) -> string };
            source "impl Disp for i64 { let show = |x| \"b\[x\]\" }; let h = |x| show(x)"
        };
        let s4 = mod kd4 dynamic {
            sig { use core; trait Disp { val show: fn(self) -> string }; use Disp::*; impl Disp for i64; val h: fn(x: i64) -> string };
            source "impl Disp for i64 { let show = |x| \"g\[x\]\" }; let h = |x| show(x)"
        };
        let s5 = mod kd5 dynamic {
            sig { use core; trait Ord { val rank: fn(self) -> i64; val above: fn<'b: Ord>(self, o: 'b) -> bool = |s, o| Ord::rank(s) > Ord::rank(o) }; use Ord::above; impl Ord for i64; val h: fn(x: i64, y: i64) -> bool };
            source "impl Ord for i64 { let rank = |x| x }; let h = |x, y| above(x, y)"
        };
        select (s1, s2, s3, s4, s5) {
            (null, null, null, null, null) => "[kd::h(1)]-[kd2::h(2)]-[kd3::h(3)]-[kd4::h(4)]-[kd5::h(5, 3)]",
            _ => never()
        }
    }"#,
    is(Value::String("i1-d2-b3-g4-true".into()));
    FuseExpect::Jit
);

// rev1228g-01 & x-scoping-06: dynamic module glob in an `on` / `seq` lambda shadows
// outer open `let mut acc` so widening `acc` never causes unsound JIT dereference.
run!(
    rev1228g_01_dynamic_mod_glob_in_on_and_seq_lambda_no_unsound_capture,
    r###"{
        let mut acc = {a: ["s"]};
        let f_on = |p| on p {
            let g = |z| {
                let st = mod m dynamic {
                    sig { val acc: {a: Array<string>} };
                    source r#"let acc = {a: ["dyn"]}"#
                };
                use m::*;
                (st, acc.a, z)
            };
            g(p)
        };
        let f_seq = |p| seq p {
            let g = |z| {
                let st = mod m dynamic {
                    sig { val acc: {a: Array<string>} };
                    source r#"let acc = {a: ["dyn"]}"#
                };
                use m::*;
                (st, acc.a, z)
            };
            g(p)
        };
        let mut t = 0;
        t <- select t { 0 => 1, 1 => 2, _ => never() };
        acc <- select t { 1 => {a: [4702111234474983745]}, _ => never() };
        let r_on = f_on(t);
        let r_seq = f_seq(t);
        select (t, r_on, r_seq) {
            (2, (null, a1, 2), (null, a2, 2)) => "[a1[0]$]-[a2[0]$]-[acc.a[0]$]",
            _ => never()
        }
    }"###,
    is(Value::String("dyn-dyn-4702111234474983745".into()));
    FuseExpect::Jit
);

// rev1228g-01 & fix27-f-02 case 1: `use a::a; use a::*;` in `on`, `seq`, and `seqq`
// lambdas reads inner `a::a::acc` instead of outer open `let mut acc`.
run!(
    rev1228g_01_self_alias_glob_in_on_seq_seqq_lambda,
    is(Value::String("inner-inner-inner-inner-4702111234474983745".into())),
    "/test.gx" => r#"
        mod a;
        let mut acc = {a: ["s"]};
        let f_plain = |p| {
            let g = |z| { use a::a; use a::*; (acc.a, z) };
            g(p)
        };
        let f_on = |p| on p {
            let g = |z| { use a::a; use a::*; (acc.a, z) };
            g(p)
        };
        let f_seq = |p| seq p {
            let g = |z| { use a::a; use a::*; (acc.a, z) };
            g(p)
        };
        let f_seqq = |p| seqq p {
            let g = |z| { use a::a; use a::*; (acc.a, z) };
            g(p)
        };
        let mut t = 0;
        t <- select t { 0 => 1, 1 => 2, _ => never() };
        acc <- select t { 1 => {a: [4702111234474983745]}, _ => never() };
        let r0 = f_plain(t);
        let r1 = f_on(t);
        let r2 = f_seq(t);
        let r3 = f_seqq(t);
        let result = select (t, r0, r1, r2, r3) {
            (2, (a0, 2), (a1, 2), (a2, 2), (a3, 2)) =>
                "[a0[0]$]-[a1[0]$]-[a2[0]$]-[a3[0]$]-[acc.a[0]$]",
            _ => never()
        }
    "#,
    "/test/a.gx" => r#"
        mod a;
        let w = 1
    "#,
    "/test/a/a.gx" => r#"
        let acc = {a: ["inner"]}
    "#;
    FuseExpect::Jit
);

// rev1228g-01 & fix27-f-02 case 2: `use c::*; use b::*;` (glob through glob, both
// statement orders) in `on`, `seq`, and `seqq` lambdas reads `c::b::acc` instead of
// outer open `let mut acc`.
run!(
    rev1228g_01_glob_through_glob_in_on_seq_seqq_lambda,
    is(Value::String("inner-inner-inner-inner-4702111234474983745".into())),
    "/test.gx" => r#"
        mod b;
        mod c;
        let mut acc = {a: ["s"]};
        let f_on = |p| on p {
            let g = |z| { use c::*; use b::*; (acc.a, z) };
            g(p)
        };
        let f_on_rev = |p| on p {
            let g = |z| { use b::*; use c::*; (acc.a, z) };
            g(p)
        };
        let f_seq = |p| seq p {
            let g = |z| { use c::*; use b::*; (acc.a, z) };
            g(p)
        };
        let f_seqq = |p| seqq p {
            let g = |z| { use b::*; use c::*; (acc.a, z) };
            g(p)
        };
        let mut t = 0;
        t <- select t { 0 => 1, 1 => 2, _ => never() };
        acc <- select t { 1 => {a: [4702111234474983745]}, _ => never() };
        let r0 = f_on(t);
        let r1 = f_on_rev(t);
        let r2 = f_seq(t);
        let r3 = f_seqq(t);
        let result = select (t, r0, r1, r2, r3) {
            (2, (a0, 2), (a1, 2), (a2, 2), (a3, 2)) =>
                "[a0[0]$]-[a1[0]$]-[a2[0]$]-[a3[0]$]-[acc.a[0]$]",
            _ => never()
        }
    "#,
    "/test/b.gx" => r#"
        let z = 4
    "#,
    "/test/c.gx" => r#"
        mod b;
        let w = 3
    "#,
    "/test/c/b.gx" => r#"
        let acc = {a: ["inner"]}
    "#;
    FuseExpect::Jit
);

// rev1228g-25: 2-hop chained module aliases (`use self::a as p; use p::b as q; use q::x`
// and `use sys as s; use s::fs as f; use f::read_all`) inside `on` and `seq` lambdas.
run!(
    rev1228g_25_two_hop_chained_module_alias_in_on_and_seq_lambda,
    is(Value::String("11-12-13".into())),
    "/test.gx" => r#"
        mod a;
        let mut x = 1;
        let read_all = 99;
        let f_on = |p| on p {
            let g = |z| {
                use self::a as p2;
                use p2::b as q;
                use q::x;
                use sys as s;
                use s::fs as f;
                use f::read_all;
                let _ = |path: string| read_all(path);
                x + z
            };
            g(p)
        };
        let f_seq = |p| seq p {
            let g = |z| {
                use self::a as p2;
                use p2::b as q;
                use q::x;
                x + z
            };
            g(p)
        };
        let r1 = f_on(1);
        let r2 = f_seq(2);
        let r3 = f_on(3);
        let result = "[r1]-[r2]-[r3]"
    "#,
    "/test/a.gx" => r#"
        mod b;
        let w = 0
    "#,
    "/test/a/b.gx" => r#"
        let x = 10
    "#;
    FuseExpect::Jit
);

// rev1228g-26: inner glob `use c::*` shadows outer explicit `use a::b` (written
// inside the lambda as well as at module root) for both `use b::x; x` and
// qualified `b::x` inside `on`, `seq`, and `seqq` lambdas.
run!(
    // XCR claude for claude: [test-gap/medium] This passes on ee2c0d2c3, so it does not
    // pin (rev1228g-26): the bug needs the alias, `use a::b`, inside the lambda. The
    // probe gives 11 there and 21 here. The same part of
    // `rewrite_matches_compiler_for_self_alias_glob_chain_and_dynamic_mod` puts the
    // alias at the root too. And
    // `drain_uses_multi_glob_order_independent_and_scales_linearly` allows 2 s for 400
    // root globs, which ee2c0d2c3 does in 0.23 s: 800 globs in a block tell the two
    // apart, counted by work and not by the clock. probe:
    // design/review-2026-12-26/repro/rev1229-42-inner-glob-shadows-alias/main.gx
    // (rev1229-42)
    // 2026-12-29 gemini: Moved use a::b inside the lambda in
    // lang::modules::rev1228g_26_inner_glob_shadows_outer_alias_in_on_and_seq_lambda
    // and
    // expr::seq::test::rewrite_matches_compiler_for_self_alias_glob_chain_and_dynamic_mod;
    // replaced the 2s wall-clock check in
    // node::module::test::drain_uses_multi_glob_order_independent_and_scales_linearly
    // with 800 block globs plus deterministic work-count tests
    // env::lexical::use_order::tests::drain_uses_block_globs_scale_linearly and
    // deep_nesting::many_globs_in_a_block_check_in_linear_time.
    rev1228g_26_inner_glob_shadows_outer_alias_in_on_and_seq_lambda,
    is(Value::String("21-22-23-24-11".into())),
    "/test.gx" => r#"
        mod a;
        mod c;
        let mut x = 1;
        let f_on_use = |p| on p {
            let g = |z| { use a::b; { use c::*; use b::x; x + z } };
            g(p)
        };
        let f_on_qual = |p| on p {
            let g = |z| { use a::b; { use c::*; b::x + z } };
            g(p)
        };
        let f_seq = |p| seq p {
            let g = |z| { use a::b; { use c::*; use b::x; x + z } };
            g(p)
        };
        let f_seqq = |p| seqq p {
            let g = |z| { use a::b; { use c::*; use b::x; x + z } };
            g(p)
        };
        let f_outer = |p| on p {
            let g = |z| { use a::b; b::x + z };
            g(p)
        };
        let result = "[f_on_use(1)]-[f_on_qual(2)]-[f_seq(3)]-[f_seqq(4)]-[f_outer(1)]"
    "#,
    "/test/a.gx" => r#"
        mod b;
        let w = 0
    "#,
    "/test/a/b.gx" => r#"
        let x = 10
    "#,
    "/test/c.gx" => r#"
        mod b;
        let w = 0
    "#,
    "/test/c/b.gx" => r#"
        let x = 20
    "#;
    FuseExpect::Jit
);

// rev1228g-33: multi-glob `drain_uses` is order-independent when an independent glob
// `use b::*` breaks a mutual dependency between outer `a` and `k`.
run!(
    rev1228g_33_drain_uses_multi_glob_order_independent,
    is(Value::String("10-20-10-20".into())),
    "/test.gx" => r#"
        mod a;
        mod b;
        mod k;
        let r1 = { use b::*; use a::*; use k::*; "[v]-[w]" };
        let r2 = { use a::*; use k::*; use b::*; "[v]-[w]" };
        let result = "[r1]-[r2]"
    "#,
    "/test/a.gx" => r#"
        mod k;
        let z = 0
    "#,
    "/test/a/k.gx" => r#"
        let v = 1
    "#,
    "/test/k.gx" => r#"
        mod a;
        let z = 0
    "#,
    "/test/k/a.gx" => r#"
        let w = 2
    "#,
    "/test/b.gx" => r#"
        mod a;
        mod k;
        let z = 0
    "#,
    "/test/b/a.gx" => r#"
        let v = 10
    "#,
    "/test/b/k.gx" => r#"
        let w = 20
    "#;
    FuseExpect::Jit
);

// x-scoping-06: dynamic module glob (`let st = mod m dynamic` and bare `mod m dynamic`)
// with a different type from outer `n` shadows outer `n` in `on`, `seq`, and plain lambdas.
run!(
    x_scoping_06_dynamic_mod_glob_in_on_and_seq_shadows_different_typed_outer,
    r##"{
        let n = 5;
        let in_on = on 1 {
            let f = |z| {
                let st = mod m dynamic { sig { val n: string }; source "let n = \"dyn\"" };
                use m::*;
                (st, n, z)
            };
            f(0)
        };
        let in_seq = seq 1 {
            let f = |z| {
                let st = mod m dynamic { sig { val n: string }; source "let n = \"dyn\"" };
                use m::*;
                (st, n, z)
            };
            f(0)
        };
        select (in_on, in_seq) {
            ((null, s1, 0), (null, s2, 0)) => "[s1]-[s2]-[n]",
            _ => never()
        }
    }"##,
    is(Value::String("dyn-dyn-5".into()));
    FuseExpect::Jit
);

// rev1228g-01: when an `on` lambda genuinely captures an outer open `let mut`
// through a 2-hop alias, an explicit generic is refused and an unannotated binding
// stays monomorphic across a widening write in both JIT and node-walk.
run!(
    rev1228g_01_explicit_generic_on_lambda_capturing_open_mut_via_alias_refused,
    refused("a generic function cannot capture"),
    "/test.gx" => r#"
        mod a;
        let mut acc = {a: ["s"]};
        let f = |p: 'a| on p {
            let g = |z| { use self::a as q; use self::acc as b; (q::w, b.a, z) };
            g(p)
        };
        let result = f(1)
    "#,
    "/test/a.gx" => r#"
        let w = 1
    "#;
    FuseExpect::None
);

run!(
    rev1228g_01_unannotated_on_lambda_capturing_open_mut_via_self_alias_widens_safely,
    is(Value::String("4702111234474983745".into())),
    "/test.gx" => r#"
        let mut acc = {a: ["s"]};
        let f = |p| on p {
            let g = |z| { use self::acc as b; (b.a, z) };
            g(p)
        };
        let mut t = 0;
        t <- select t { 0 => 1, 1 => 2, _ => never() };
        acc <- select t { 1 => {a: [4702111234474983745]}, _ => never() };
        let r = f(t);
        let result = select (t, r) {
            (2, (a0, 2)) => "[a0[0]$]",
            _ => never()
        }
    "#;
    FuseExpect::Jit
);

// `on let x = trig` keeps `x` bound locally while `{ use self::x; x }` reads outer `self::x`.
run!(
    on_let_trigger_with_inner_use_self_shadowed_name,
    is(Value::String("10-1".into())),
    "/test.gx" => r#"
        let x = 1;
        let f = |p| on let x = p {
            let g = |z| { use self::x; x + z };
            "[x]-[g(0)]"
        };
        let result = f(10)
    "#;
    FuseExpect::Jit
);

// rev1229-37: a function calling a trait method (as an eta value or via a nested
// lambda) is not refused because an impl of that trait captures an open `let mut`.
run!(
    rev1229_37_trait_impl_capturing_open_mut_not_refused_in_caller,
    is(Value::String("1 0|1 5|2 5".into())),
    "/test.gx" => r#"
        trait Sh { val sh: fn(self) -> string };
        type A = Abstract<i64>;
        let mut st = 0;
        impl Sh for A { let sh = |self| "[self.0] [st]" };
        let mut t = 0;
        t <- select t { 0 => 1, _ => never() };
        st <- select t { 1 => 5, _ => never() };
        let f = |xs: Array<A>| array::map(xs, Sh::sh);
        let g_wrap = |p: A| { let g = |q: A| Sh::sh(q); g(p) };
        let r1 = f([A(1)])[0]$;
        let r2 = g_wrap(A(2));
        let mut seen0 = "";
        seen0 <- select (t, r1) { (0, s) => s, _ => never() };
        let result = select (t, seen0, r1, r2) {
            (1, "1 0", "1 5", "2 5") => "[seen0]|[r1]|[r2]",
            _ => never()
        }
    "#;
    FuseExpect::Jit
);

// rev1229-38: a `seq` step's `let x` does not hijack an outer item that a later
// step's lambda imports by `use` (exact import, glob, renamed `use self::y as z`,
// or differing types), in `seq` and `seqq` alike.
run!(
    rev1229_38_seq_step_let_does_not_shadow_later_lambda_import,
    is(Value::String("4-4-4-(77, 1000)-1-4-1".into())),
    "/test.gx" => r#"
        mod a;
        use a::x;
        let y = 1000;
        let mut m = 1000;
        let ev = 1;
        let plain = { let x = 77; let f = |q| { use self::a::x; x }; f(0) };
        let s1 = seq ev { let x = 77; let f = |q| { use self::a::x; x }; let v = f(0); v };
        let s2 = seq ev { let x = 77; let f = |q| { use self::a::*; x }; let v = f(0); v };
        let s3 = seq ev { let y = 77; let f = |q| { use self::y as z; (y, z) }; let v = f(0); v };
        let s4 = seq ev { let y = "seventy"; let f = |q| { use self::y as z; z - 999 }; let v = f(0); v };
        let q1 = seqq ev { let x = 77; let f = |q| { use self::a::x; x }; let v = f(0); v };
        let q2 = seqq ev {
            m <- 1000;
            let m = "seventy";
            let f = |q| { use self::m as z; z - 999 };
            let v = f(0);
            v
        };
        let result = "[plain]-[s1]-[s2]-[s3]-[s4]-[q1]-[q2]"
    "#,
    "/test/a.gx" => r#"
        let x = 4
    "#;
    FuseExpect::Jit
);

// rev1229-39: under `CFlag::ReplaceImports` (REPL), a second `use` of a name
// inside an `on`, `seq`, or `seqq` lambda overrides the first just as outside.
async fn rev1229_39_replace_imports_in_on_seq_seqq_lambda(mode: Mode) -> Result<()> {
    use ahash::AHashMap;
    use arcstr::literal;
    use graphix_compiler::{
        CFlag,
        expr::{VfsEntry, VfsResolver},
    };
    use graphix_package_core::testing::{TestCtx, config, next_update};
    use netidx_core::path::Path;

    let (tx, mut rx) = tokio::sync::mpsc::channel(100);
    let vfs = VfsResolver::new(AHashMap::from_iter([
        (Path::from("/a.gx"), VfsEntry::from(literal!("let x = 1; let v = 11"))),
        (Path::from("/b.gx"), VfsEntry::from(literal!("let x = 50; let v = 60"))),
    ]));
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![vfs], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags() | CFlag::ReplaceImports),
    )
    .await?;
    let _a = ctx.rt.compile(literal!("mod a")).await?;
    let _b = ctx.rt.compile(literal!("mod b")).await?;
    for src in [
        literal!("{ let f = |q| { use a::x; use b::x; x }; f(0) }"),
        literal!("on 1 { let f = |q| { use a::x; use b::x; x }; f(0) }"),
        literal!("seq 1 { let f = |q| { use a::x; use b::x; x }; f(0) }"),
        literal!("seqq 1 { let f = |q| { use a::x; use b::x; x }; f(0) }"),
    ] {
        let r = ctx.rt.compile(src.clone()).await?;
        let v = next_update(&ctx.rt, &mut rx, r.exprs[0].id).await?;
        assert_eq!(v, Value::I64(50), "expected 50 for {src}, got {v}");
    }
    ctx.shutdown().await;
    Ok(())
}

modes!(rev1229_39_replace_imports_in_on_seq_seqq_lambda);
