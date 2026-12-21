//! End-to-end LSP tests: the real server and backend, driven as an
//! editor would.

mod harness;

use graphix_compiler::typ::Brief;
use harness::Client;

const MAIN: &str = "\
mod util;
use util::{Shape, area};

type Point = { x: f64, y: f64 };
let x = 1;
let f = |x: i64| -> i64 {
    let y = x + 1;
    y * 2
};
let z = f(x) + util::bump(3);
let p: Point = { x: 1.0, y: 2.0 };
let s: Shape = `Circle(2.0);
let total = area(s) + p.x;
let names = array::map([1, 2, 3], |n| n + z);
println(\"[total] [names]\")
";

const UTIL: &str = "\
type Shape = [`Circle(f64), `Square(f64)];
let bump = |n: i64| -> i64 n + 1;
let area = |s: Shape| -> f64 select s {
    `Circle(r) => r * r * 3.14,
    `Square(w) => w * w
};
";

fn two_files() -> Client {
    let mut c = Client::start(&[("main.gx", MAIN), ("util.gx", UTIL)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    c
}

fn hover_is(c: &mut Client, marker: &str, expected: &str) {
    let got = c.hover("main.gx", marker);
    let sig = got.as_deref().and_then(|h| h.lines().nth(1));
    assert_eq!(sig, Some(expected), "hover at `{marker}`: {got:?}");
}

#[test]
fn hover() {
    let mut c = two_files();
    hover_is(&mut c, "let |x = 1", "x: i64");
    hover_is(&mut c, "let y = |x + 1", "x: i64");
    hover_is(&mut c, "|y * 2", "y: i64");
    hover_is(&mut c, "|f(x)", "f: fn(x: i64) -> i64");
    hover_is(&mut c, "util::|bump", "util::bump: fn(n: i64) -> i64");
    hover_is(&mut c, "let p: |Point", "type Point = { x: f64, y: f64 }");
    hover_is(&mut c, "|n + z", "n: i64");
    hover_is(&mut c, "[|total]", "total: f64");
    hover_is(&mut c, "let |z", "z: i64");
}

/// A typedef shows as declared: its parameters and their bounds.
#[test]
fn a_typedef_hover_shows_its_parameters() {
    let mut c = Client::start(&[(
        "main.gx",
        "type Pair<'a: Number> = { left: 'a, right: 'a };\n\
         let p: Pair<i64> = { left: 1, right: 2 };\n\
         p\n",
    )]);
    c.open("main.gx");
    let decl = "type Pair<'a: Number> = { left: 'a, right: 'a }";
    hover_is(&mut c, "let p: |Pair", decl);
}

/// A header lists its quantifiers only while a call still picks them: one
/// instance of a generic function is decided at its input's end (at `_`
/// where nothing calls it) and prints with no header.
#[test]
fn one_instance_hovers_with_no_header() {
    const SRC: &str = "\
let h = 'a: Number |x: 'a| -> 'a x;
let fs = array::map([1], |r| h);
let mk = |z: i64| h;
let k = mk(0);
let pair = (k, mk(1));
let hs = array::map([1], |r| h);
0
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "let |h", "h: fn<'a: Number>(x: 'a) -> 'a");
    hover_is(&mut c, "let |fs", "fs: Array<fn(x: _) -> _>");
    hover_is(&mut c, "let |mk", "mk: fn(z: i64) -> fn<'a: Number>(x: 'a) -> 'a");
    hover_is(&mut c, "let |k", "k: fn(x: _) -> _");
    hover_is(&mut c, "let |pair", "pair: (fn(x: _) -> _, fn(x: _) -> _)");
    hover_is(&mut c, "let |hs", "hs: Array<fn(x: _) -> _>");
}

/// An inferred function that calls its argument shows the result the
/// argument gives: a cell that only produces is read once the parameters'
/// own types stand in the signature.
#[test]
fn a_result_an_argument_gives_hovers_as_its_variable() {
    const SRC: &str = "\
let apply = |x, f| f(x);
let comp = |f, g| |x| g(f(x));
apply(1, |x| x + 1)
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "let |apply", "apply: fn(x: 'a, f: fn('a) -> 'b) -> 'b");
    hover_is(
        &mut c,
        "let |comp",
        "comp: fn(f: fn('a) -> 'b, g: fn('b) -> 'c) -> fn(x: 'a) -> 'c",
    );
}

/// A type shown in a definition's text holds the definition's own
/// variables, which no call there picks: a `let rec`'s read of itself there
/// hovers and completes as one instance, as a message made in the body
/// prints it, whether the binding, the read, a field of it or a name being
/// completed shows it; the definition, a read of it outside, and a generic
/// name read in a body keep their headers.
#[test]
fn a_type_shown_in_a_body_holds_its_definitions_variables() {
    const SRC: &str = "\
let rec rf = 'a: Number |x: 'a| -> 'a { let w = rf; let w2 = (w, 1); let s = {f: rf}; let sf = s.f; x };
let rec rs = 'a: Number |x: 'a, n: i64| -> 'a select (rs, n) { (gs, 0) => x, (gs, m) => gs(x, m - 1) };
let rec rn = 'a: Number |x: 'a| -> 'a { let gg = |y: i64| rn; x };
let h = 'a: Number |x: 'a| -> 'a x;
let k = 'a: Number |x: 'a| -> 'a { let j = h; let inner = 'b: Number |y: 'b| -> 'b y; x };
rf(1) + rs(2, 3)
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let one = "fn(x: 'a) -> 'a";
    let generic = "fn<'a: Number>(x: 'a) -> 'a";
    hover_is(&mut c, "let rec |rf", &format!("rf: {generic}"));
    hover_is(&mut c, "|rf(1)", &format!("rf: {generic}"));
    hover_is(&mut c, "let w = |rf", &format!("rf: {one}"));
    hover_is(&mut c, "let |w ", &format!("w: {one}"));
    hover_is(&mut c, "let |w2", &format!("w2: ({one}, i64)"));
    hover_is(&mut c, "let |s ", &format!("s: {{ f: {one} }}"));
    hover_is(&mut c, "s.|f", &format!("f: {one}"));
    hover_is(&mut c, "(|gs, 0)", "gs: fn(x: 'a, n: i64) -> 'a");
    hover_is(&mut c, "let |gg", "gg: fn(y: i64) -> fn(x: 'a) -> 'a");
    hover_is(&mut c, "let |j ", &format!("j: {generic}"));
    hover_is(&mut c, "let |inner", "inner: fn<'b: Number>(y: 'b) -> 'b");
    let mut detail = |marker: &str, name: &str| {
        let items = c.completion_details("main.gx", marker);
        items.into_iter().find(|(label, _)| label == name).and_then(|(_, d)| d)
    };
    assert_eq!(detail("let w2 = (w|", "w").as_deref(), Some(one));
    assert_eq!(detail("let w = |rf", "rf").as_deref(), Some(one));
    assert_eq!(detail("s.|f", "f").as_deref(), Some(one));
    assert_eq!(detail("|rf(1)", "rf").as_deref(), Some(generic));
}

/// A cell a definition declares hovers by its declared name in the
/// definition's text, whichever handle of it the hovered type reaches: a
/// pattern bind of a `let rec`'s argument, and a collection built over it.
#[test]
fn a_declared_cell_hovers_by_its_declared_name() {
    const SRC: &str = "\
let rec rf = 'a: Number |x: 'a, g: fn(y: 'a) -> 'a| -> 'a select x { n => rf(n, g) };
let k = 'a: Number |x: 'a| -> 'a { let m = array::map([x], |e| e); x };
rf(1, |y| y) + k(2)
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "(|n, g)", "n: 'a");
    hover_is(&mut c, "let |m ", "m: Array<'a>");
}

/// A variable a call decided hovers, and outlines, as the type it was
/// decided to be, as a message prints it, whatever bound it carries; one
/// a declared variable's cell holds, an inferred return's or an inferred
/// argument's, as that variable.
#[test]
fn a_decided_variable_hovers_as_its_type() {
    const SRC: &str = "\
let h = 'a: Number |x: 'a| -> 'a x;
let n = |q: i64| h(q);
let nested = |q: i64| { let inner = 'a: Number |x: 'a| -> 'a x; inner(q) };
let two = |q: i64| { let inner = 'a: Number + Singleton |x: 'a| -> 'a x; inner(q) };
let named = |q: i64| { let r = h(q); r };
let id = 'a: Number |x: 'a| x;
let kept = 'a: Number |x: 'a| { let r = x; r };
let same = 'a: Number |y, x: 'a| { let z: 'a = y; x };
0
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let decided = [
        ("n", "fn(q: i64) -> i64"),
        ("nested", "fn(q: i64) -> i64"),
        ("two", "fn(q: i64) -> i64"),
        ("named", "fn(q: i64) -> i64"),
        ("id", "fn<'a: Number>(x: 'a) -> 'a"),
        ("kept", "fn<'a: Number>(x: 'a) -> 'a"),
        ("same", "fn<'a: Number>(y: 'a, x: 'a) -> 'a"),
    ];
    for (name, typ) in decided {
        hover_is(&mut c, &format!("let |{name} "), &format!("{name}: {typ}"));
    }
    let symbols = c.symbols("main.gx");
    for (name, typ) in decided {
        assert!(
            symbols.iter().any(|(n, t)| n == name && t.as_deref() == Some(typ)),
            "{name}: {symbols:?}"
        );
    }
}

/// A hover is one message: a variable a definition holds prints unheaded
/// under its declared name through the whole message, so a header listing
/// the same name later in it numbers apart (`'a1`).
#[test]
fn a_hover_numbers_a_header_past_a_held_name() {
    const SRC: &str = "\
let h = 'a: Number |x: 'a| -> 'a x;
let rec rf = 'a: Number |x: 'a| -> 'a throws _ { let g = |y: i64| (rf, h); x };
0
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(
        &mut c,
        "let |g ",
        "g: fn(y: i64) -> (fn(x: 'a) -> 'a throws _, fn<'a1: Number>(x: 'a1) -> 'a1)",
    );
}

/// A parameter's cell a callee's instance merged into hovers under one
/// name wherever the signature shows it, and a union holding one type
/// twice hovers as that type, as a message prints them.
#[test]
fn a_cell_merged_with_a_callee_hovers_under_one_name() {
    const SRC: &str = "\
let one = |x| array::concat([x], [x]);
let pair = |x| { let r = array::concat([x], [x]); (r, x) };
let m = |x| select x { [a, t..] => array::concat(t, t), [] => [] };
0
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let hovers = [
        ("one", "fn(x: 'a) -> Array<'a>"),
        ("pair", "fn(x: 'a) -> (Array<'a>, 'a)"),
        ("m", "fn(x: Array<'a>) -> Array<'a>"),
    ];
    for (name, typ) in hovers {
        let got = c.hover("main.gx", &format!("let |{name} "));
        let sig = got.as_deref().and_then(|h| h.lines().nth(1));
        assert_eq!(sig, Some(&*format!("{name}: {typ}")), "{got:?}");
    }
}

/// An inferred variable no call has decided hovers as a letter its
/// signature's header lists with its bounds, in a nested signature and
/// beside a variable a definition declares, not as the bound alone and not
/// as a generated name.
#[test]
fn an_open_inferred_variable_hovers_as_a_listed_letter() {
    const SRC: &str = "\
let h = 'a: Number |x: 'a| -> 'a x;
let k = |q| h(q);
let mk = |z: i64| |q| h(q);
let add = |x, y| x + y;
let pair = |x, y| (x, y);
let g2 = 'a: Number |x: 'a| { let inner = |y: i64| x; inner(1) };
0
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let hovers = [
        ("let |k ", "k: fn<'a: Number>(q: 'a) -> 'a"),
        ("let |mk ", "mk: fn<'a: Number>(z: i64) -> fn(q: 'a) -> 'a"),
        ("let |add ", "add: fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a"),
        ("let |pair ", "pair: fn(x: 'a, y: 'b) -> ('a, 'b)"),
        ("let |inner ", "inner: fn(y: i64) -> 'a"),
    ];
    for (marker, typ) in hovers {
        hover_is(&mut c, marker, typ);
    }
}

/// The same holds for a local function, one a data structure holds, and
/// one that calls a generic function.
#[test]
fn an_open_inferred_variable_of_a_local_or_held_function_hovers_as_a_listed_letter() {
    const SRC: &str = "\
let h = 'a: Number |x: 'a| -> 'a x;
let s = {f: |x| h(x), n: 1};
let xs = [|x| h(x)];
let f = |x| { let id = |y| y; let loc = |q| h(q); (id(x), loc(x)) };
0
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let hovers = [
        ("let |s ", "s: { f: fn(x: _) -> _, n: i64 }"),
        ("let |xs ", "xs: Array<fn(x: _) -> _>"),
        ("let |id ", "id: fn(y: 'a) -> 'a"),
        ("let |loc ", "loc: fn<'a: Number>(q: 'a) -> 'a"),
    ];
    for (marker, typ) in hovers {
        hover_is(&mut c, marker, typ);
    }
}

#[test]
fn hover_never_answers_for_another_name() {
    let mut c = two_files();
    assert_eq!(
        c.hover("main.gx", "mod |util").as_deref(),
        Some("```graphix\nmod util\n```")
    );
    let field = c.hover("main.gx", "p.|x");
    assert!(!field.as_deref().unwrap_or("").contains("i64"), "{field:?}");
}

#[test]
fn definition() {
    let mut c = two_files();
    let def = |c: &mut Client, m: &str| c.definition("main.gx", m);
    assert_eq!(def(&mut c, "f(|x)"), Some(c.site("main.gx", "let |x = 1")));
    assert_eq!(def(&mut c, "let y = |x + 1"), Some(c.site("main.gx", "|x: i64")));
    assert_eq!(def(&mut c, "|x: i64"), Some(c.site("main.gx", "|x: i64")));
    assert_eq!(def(&mut c, "|y * 2"), Some(c.site("main.gx", "let |y")));
    assert_eq!(def(&mut c, "util::|bump"), Some(c.site("util.gx", "let |bump")));
    assert_eq!(def(&mut c, "|area(s)"), Some(c.site("util.gx", "let |area")));
    assert_eq!(def(&mut c, "let s: |Shape"), Some(c.site("util.gx", "type |Shape")));
    assert_eq!(def(&mut c, "mod |util"), Some(("util.gx".into(), 0, 0)));
    assert_eq!(def(&mut c, "use |util"), Some(("util.gx".into(), 0, 0)));
    assert_ne!(def(&mut c, "p.|x"), Some(c.site("main.gx", "let |x = 1")));
}

const TRAITS: &str = "\
type Counter = Abstract<i64>;
trait Show {
    val show: fn(self) -> string;
    val twice: fn(self) -> string = |s| \"[Show::show(s)] [Show::show(s)]\"
};
impl Show for Counter { let show = |c| \"[c.0]\" };
let c = Counter(1);
let t = Show::twice(c);
Show::show(c)
";

// A trait answers like the module its methods are in; a method like its
// own binding.
#[test]
fn traits_and_methods_answer() {
    let mut c = Client::start(&[("main.gx", TRAITS)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let def = |c: &mut Client, m: &str| c.definition("main.gx", m);
    assert_eq!(def(&mut c, "Show::|show(c)"), Some(c.site("main.gx", "val |show")));
    assert_eq!(def(&mut c, "|Show::show(c)"), Some(c.site("main.gx", "trait |Show")));
    assert_eq!(def(&mut c, "impl |Show for"), Some(c.site("main.gx", "trait |Show")));
    let hover = c.hover("main.gx", "trait |Show").expect("hover at a trait");
    assert!(hover.contains("val show: fn(self) -> string"), "{hover}");
    let show = c.references("main.gx", "trait |Show");
    for m in ["trait |Show", "impl |Show for", "|Show::show(c)", "|Show::twice(c)"] {
        assert!(show.contains(&c.site("main.gx", m)), "{m} missing from {show:?}");
    }
}

/// A trait method named as a value hovers as its trait writes it.
#[test]
fn a_trait_method_value_hovers_under_the_traits_names() {
    const SRC: &str = "\
trait T { val m: fn<'b: Number>(self, x: 'b) -> 'b };
impl T for i64 { let m = |s, x| x };
let g = T::m;
g(1, 2)
";
    let mut c = Client::start(&[("main.gx", SRC)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "let |g", "g: fn<'b: Number>(self, x: 'b) -> 'b");
}

const GENERIC_IMPLS: &str = "\
type Counter<'a> = Abstract<'a>;
trait Show {
    val show: fn(self) -> string
};
impl<'a> Show for Counter<'a> { let show = |c| \"x\" };
impl<'a>
Show for Array<'a> { let show = |c| \"y\" };
Show::show(Counter(1))
";

// A generic impl's trait name is found at its name, whatever space or line
// break follows the parameters.
#[test]
fn a_generic_impl_names_its_trait_where_written() {
    let mut c = Client::start(&[("main.gx", GENERIC_IMPLS)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let show = c.references("main.gx", "trait |Show");
    for m in ["impl<'a> |Show for Counter", "\n|Show for Array"] {
        assert!(show.contains(&c.site("main.gx", m)), "{m} missing from {show:?}");
    }
    assert_eq!(
        c.definition("main.gx", "impl<'a> Show| for Counter"),
        Some(c.site("main.gx", "trait |Show"))
    );
}

#[test]
fn stdlib_definitions_are_not_in_the_document() {
    let mut c = two_files();
    for m in ["array::|map", "|println"] {
        let d = c.definition("main.gx", m);
        assert!(d.as_ref().is_none_or(|(f, _, _)| f != "main.gx"), "{m}: {d:?}");
        let r = c.references("main.gx", m);
        // a reference stands on the name it refers to
        assert_eq!(r, vec![c.site("main.gx", m)]);
    }
}

#[test]
fn references() {
    let mut c = two_files();
    let top_x = vec![c.site("main.gx", "let |x = 1"), c.site("main.gx", "f(|x)")];
    assert_eq!(c.references("main.gx", "f(|x)"), top_x);
    assert_eq!(c.references("main.gx", "let |x = 1"), top_x);
    let param_x = vec![c.site("main.gx", "|x: i64"), c.site("main.gx", "let y = |x + 1")];
    assert_eq!(c.references("main.gx", "let y = |x + 1"), param_x);
    assert_eq!(c.references("main.gx", "|x: i64"), param_x);
    let y = vec![c.site("main.gx", "let |y"), c.site("main.gx", "|y * 2")];
    assert_eq!(c.references("main.gx", "|y * 2"), y);
    let n = vec![c.site("main.gx", "|n| n + z"), c.site("main.gx", "|n + z")];
    assert_eq!(c.references("main.gx", "|n + z"), n);
    let bump = vec![c.site("main.gx", "util::|bump"), c.site("util.gx", "let |bump")];
    assert_eq!(c.references("main.gx", "util::|bump"), bump);
    let shape = vec![
        c.site("main.gx", "use util::{|Shape"),
        c.site("main.gx", "let s: |Shape"),
        c.site("util.gx", "type |Shape"),
        c.site("util.gx", "s: ^Shape| -> f64"),
    ];
    assert_eq!(c.references("main.gx", "let s: |Shape"), shape);
}

#[test]
fn completion() {
    let mut c = two_files();
    let at = |c: &mut Client, line: &str| {
        c.replace("main.gx", "let total", &format!("{line}\nlet total"));
        let got = c.completions("main.gx", &format!("{line}|"));
        c.edit("main.gx", MAIN);
        got
    };
    assert_eq!(at(&mut c, "let q = util::"), ["area", "bump"]);
    assert_eq!(at(&mut c, "let q = util::bu"), ["bump"]);
    assert_eq!(at(&mut c, "let q = are"), ["area"]);
    // declared after the cursor: not in scope there
    assert_eq!(at(&mut c, "let q = nam"), Vec::<String>::new());
    assert_eq!(at(&mut c, "let q = println(#"), ["#dest"]);
    assert_eq!(at(&mut c, "let q = p."), ["x", "y"]);
    c.replace("main.gx", "    y * 2", "    let w = y\n    y * 2");
    assert_eq!(c.completions("main.gx", "let w = y|"), ["y"]);
}

/// Inside a `use`, completion offers what the module under the cursor
/// exports, however deep the tree, and nothing else.
#[test]
fn a_use_completes_with_the_modules_exports() {
    let main = "mod shapes;\nuse shapes::round::{Circle, area};\narea({ r: 1.0 })\n";
    let round = "use super::sides;\ntype Circle = { r: f64 };\n\
                 let area = |c: Circle| -> f64 c.r * c.r * 3.14 + cast<f64>(sides)$;\n";
    let mut c = Client::start(&[
        ("main.gx", main),
        ("shapes.gx", "let sides = 4;\nmod round;\n"),
        ("shapes/round.gx", round),
    ]);
    c.open("main.gx");
    c.open("shapes/round.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let at = |c: &mut Client, file: &str, original: &str, from: &str, to: &str| {
        c.replace(file, from, to);
        let got = c.completions(file, &format!("{to}|"));
        c.edit(file, original);
        got
    };
    let head = "use shapes::round::{Circle, area};";
    assert_eq!(
        at(&mut c, "main.gx", main, head, "use shapes::round::{"),
        ["Circle", "area", "self"]
    );
    assert_eq!(
        at(&mut c, "main.gx", main, head, "use shapes::round::{Circle, a"),
        ["area"]
    );
    assert_eq!(at(&mut c, "main.gx", main, head, "use shapes::"), ["round", "sides"]);
    assert_eq!(
        at(&mut c, "main.gx", main, head, "use shapes::{\n  sides,\n  round::{\n    Ci"),
        ["Circle"]
    );
    let top = at(&mut c, "main.gx", main, head, "use sha");
    assert_eq!(top, ["shapes"]);
    let up = at(&mut c, "shapes/round.gx", round, "use super::sides;", "use super::");
    assert_eq!(up, ["round", "sides"]);
    let std = at(&mut c, "main.gx", main, head, "use sys::time::");
    assert!(
        std.contains(&"timer".to_string()) && !std.contains(&"println".to_string()),
        "{std:?}"
    );
}

#[test]
fn symbols_show_resolved_types() {
    let mut c = two_files();
    let syms = c.symbols("main.gx");
    let detail =
        |n: &str| syms.iter().find(|(name, _)| name == n).and_then(|(_, d)| d.clone());
    assert_eq!(detail("z").as_deref(), Some("i64"));
    assert_eq!(detail("total").as_deref(), Some("f64"));
    assert!(syms.iter().any(|(n, _)| n == "Point"), "{syms:?}");
}

#[test]
fn an_unsaved_root_file_is_checked() {
    let mut c = two_files();
    c.replace("main.gx", "let z = f(x)", "let z = f(true)");
    let d = c.diagnostics("main.gx");
    assert_eq!(d.len(), 1, "{d:?}");
    assert_eq!((d[0].0, d[0].1), {
        let p = c.at("main.gx", "f(|true)");
        (p.line, p.character)
    });
    c.edit("main.gx", MAIN);
    assert_eq!(c.diagnostics("main.gx"), vec![]);
}

#[test]
fn an_error_is_reported_where_it_arose() {
    let mut c = Client::start(&[(
        "a.gx",
        "let g = |a: i64| {\n  let q = a + 1;\n  let r = missing + q;\n  r\n};\ng(1)\n",
    )]);
    c.open("a.gx");
    let p = c.at("a.gx", "|missing");
    assert_eq!(
        c.diagnostics("a.gx"),
        [(p.line, p.character, "missing not defined".into())]
    );
}

/// What refuses one instance of a generic function, found when the
/// instance's select is judged, is reported at the use that made the
/// instance.
#[test]
fn an_instance_s_refusal_is_reported_at_its_use() {
    let mut c = Client::start(&[(
        "a.gx",
        "let f = |x| select (x, 0) { (`J, _) => 1, (`M, _) => 2 };\nlet a = f(`M);\nf(`K)\n",
    )]);
    c.open("a.gx");
    let p = c.at("a.gx", "|f(`K)");
    let d = c.diagnostics("a.gx");
    assert_eq!(d.len(), 1, "{d:?}");
    assert_eq!((d[0].0, d[0].1), (p.line, p.character), "{d:?}");
    assert!(d[0].2.contains("missing match cases: nothing matches (`K, i64)"), "{d:?}");
}

#[test]
fn a_diagnostic_underlines_the_expression() {
    let mut c = Client::start(&[(
        "a.gx",
        "let f = |n: i64| n + 1;\nlet bad = f(str::len(\"four\") == 4);\nbad\n",
    )]);
    c.open("a.gx");
    assert_eq!(c.underlined("a.gx"), ["str::len(\"four\") == 4"]);
}

/// An undefined name in a bound is reported at its definition, though a
/// later call expands the signature first.
#[test]
fn an_undefined_bound_is_reported_at_its_definition() {
    let mut c = Client::start(&[("a.gx", "let f = 'a: Nosuch |x: 'a| x;\nf(1)\n")]);
    c.open("a.gx");
    assert_eq!(c.underlined("a.gx"), ["'a: Nosuch |x: 'a| x"]);
}

/// A lambda's own refusals (duplicate parameters, a variadic) are placed
/// at the lambda.
#[test]
fn a_lambda_refusal_is_reported_at_the_lambda() {
    for (src, lambda) in [
        ("let f = |x, x| x;\nf(1, 2)\n", "|x, x| x"),
        ("let f = |@args: i64| args;\nf(1)\n", "|@args: i64| args"),
    ] {
        let mut c = Client::start(&[("a.gx", src)]);
        c.open("a.gx");
        assert_eq!(c.underlined("a.gx"), [lambda], "{src}");
    }
}

#[test]
fn a_dead_arm_is_reported_at_its_pattern() {
    let mut c = Client::start(&[(
        "a.gx",
        "let a = [1, 2];\nselect a { [x, tl..] => 1, [init.., y] => 2, [] => 0 }\n",
    )]);
    c.open("a.gx");
    assert_eq!(c.underlined("a.gx"), ["[init.., y]"]);
}

#[test]
fn a_runtime_form_refusal_is_reported_at_its_pattern() {
    let mut c = Client::start(&[(
        "a.gx",
        "let s = \"a\";\nlet v: [&i64, &string] = &s;\nselect v { &i64 as r => 1, &string as q => 2 }\n",
    )]);
    c.open("a.gx");
    assert_eq!(c.underlined("a.gx"), ["&i64 as r"]);
}

#[test]
fn a_constructor_error_is_reported_at_the_constructor() {
    let mut c = Client::start(&[("a.gx", "type C = i64;\nlet c = C(5);\nc\n")]);
    c.open("a.gx");
    assert_eq!(c.underlined("a.gx"), ["C(5)"]);
}

/// A package under development declares builtins this binary was not
/// built with: they are warnings, and everything else is still checked.
#[test]
fn an_unknown_builtin_is_a_warning() {
    let mut c = Client::start(&[
        ("Cargo.toml", "[package]\nname = \"graphix-package-demo\"\n"),
        (
            "src/graphix/mod.gxi",
            "val ping: fn(n: i64) -> i64;\nval twice: fn(n: i64) -> i64;\nmod sub;\n",
        ),
        // `package::` names a package this binary never registered
        (
            "src/graphix/sub.gx",
            "use package::ping;\nlet thrice = |n: i64| -> i64 ping(n) * 3\n",
        ),
        (
            "src/graphix/mod.gx",
            "let ping = |n: i64| -> i64 'demo_ping;\n\
             let twice = |n: i64| -> i64 ping(n) + ping(n);\n",
        ),
    ]);
    let f = "src/graphix/mod.gx";
    c.open(f);
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let w = c.warnings(f);
    assert_eq!(w.len(), 1, "{w:?}");
    assert_eq!(w[0].0, "'demo_ping");
    assert!(w[0].1.starts_with("unknown builtin function demo_ping"), "{}", w[0].1);
    let h = c.hover(f, "|ping(n) +").unwrap();
    assert!(h.contains("ping: fn(n: i64) -> i64"), "{h}");
    // Breaking another file leaves the unmodified file's warning standing.
    let sub = "src/graphix/sub.gx";
    c.open(sub);
    c.replace(sub, "ping(n) * 3", "ping(\"no\") * 3");
    assert_eq!(c.files_with_diagnostics(), [sub]);
    assert_eq!(c.warnings(f).len(), 1, "unmodified file keeps its warning");
    // Editing the warned file itself into a failing check drops its stale warning.
    c.replace(sub, "ping(\"no\") * 3", "ping(n) * 3");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    c.replace(f, "ping(n) + ping(n)", "ping(n) + ping(\"no\")");
    assert_eq!(c.files_with_diagnostics(), [f]);
    assert!(c.warnings(f).is_empty(), "edited file drops stale warnings on failure");
}

#[test]
fn an_uncaught_error_is_a_warning() {
    let mut c = Client::start(&[("a.gx", "let n = cast<i64>(\"1\")?;\nn + 1\n")]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let w = c.warnings("a.gx");
    assert_eq!(
        w,
        [("cast<i64>(\"1\")?".into(), "error raised by ? will not be caught".into())]
    );
    c.edit("a.gx", "let n = cast<i64>(\"1\")$;\nn + 1\n");
    assert_eq!(c.warnings("a.gx"), vec![]);
}

/// A call no catch covers is a warning where its function raises, and not
/// where it raises nothing.
#[test]
fn an_uncaught_raise_from_a_call_is_a_warning() {
    let mut c = Client::start(&[("a.gx", "let f = |x: i64| error(`E(x))?;\nf(1)\n")]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    assert_eq!(
        c.warnings("a.gx"),
        [(
            "f(1)".into(),
            "error Error<ErrChain<`E(i64)>> raised from function call f will not be caught"
                .into()
        )]
    );
    c.edit("a.gx", "let f = |x: i64| x + 1;\nf(1)\n");
    assert_eq!(c.warnings("a.gx"), vec![]);
}

/// An import nothing looks a name up through is a warning at the name; a
/// module's interface imports count, and so does a use through `as`.
#[test]
fn an_unused_import_is_a_warning() {
    let mut c = Client::start(&[
        ("a.gx", "mod m;\nuse array::{len, map as amap};\nlen(m::xs)\n"),
        ("m.gx", "let xs = [1, 2]"),
        ("m.gxi", "use str::len;\nuse array::len as alen;\nval xs: Array<i64>;\n"),
    ]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    assert_eq!(c.warnings("a.gx"), [("amap".into(), "unused import `amap`".into())]);
    let mut m = c.warnings("m.gxi");
    m.sort();
    assert_eq!(
        m,
        [
            ("alen".into(), "unused import `alen`".into()),
            ("len".into(), "unused import `len`".into())
        ]
    );
    c.edit(
        "a.gx",
        "mod m;\nuse array::{len, map as amap};\namap(m::xs, |x| x + len(m::xs))\n",
    );
    assert_eq!(c.warnings("a.gx"), vec![]);
}

#[test]
fn a_field_shows_its_type() {
    let mut c = two_files();
    hover_is(&mut c, "p.|x", "x: f64");
}

/// A binding is offered once it is in scope: after its statement, or
/// inside it for a `let rec`.
#[test]
fn completion_offers_only_what_is_in_scope() {
    let mut c = Client::start(&[(
        "main.gx",
        "let x = 1;\n\
         let f = |a: i64| a + 1;\n\
         let rec r = |n: i64| -> i64 select n { 0 => 0, n => r(n - 1) };\n\
         let later = 2;\n\
         later\n",
    )]);
    c.open("main.gx");
    let got = c.completions("main.gx", "a + |1");
    let has = |n: &str| got.iter().any(|g| g == n);
    assert!(has("a") && has("x"), "{got:?}");
    assert!(!has("f") && !has("r") && !has("later"), "{got:?}");
    let got = c.completions("main.gx", "n => |r(");
    assert!(got.iter().any(|g| g == "r"), "{got:?}");
}

/// A write through a reference names the reference where its name is
/// written, past the `*`.
#[test]
fn deref_connect_references_its_name() {
    let mut c = Client::start(&[(
        "main.gx",
        "let mut cell = 0;\n\
         let rr = &mut cell;\n\
         *rr <- 5;\n\
         cell\n",
    )]);
    c.open("main.gx");
    let rr = vec![c.site("main.gx", "let |rr"), c.site("main.gx", "*|rr <-")];
    assert_eq!(c.references("main.gx", "let |rr"), rr);
}

/// A block's locals stay in scope inside it though a `seq` follows later
/// in the function: a seq's lowered expressions have no written end.
#[test]
fn completion_keeps_block_locals_above_a_later_seq() {
    let mut c = Client::start(&[(
        "main.gx",
        "let local = |q: i64| {\n\
         \x20 let r = {\n\
         \x20   let inner_local = q + 1;\n\
         \x20   inner_local\n\
         \x20 };\n\
         \x20 let mut n = 0;\n\
         \x20 seq q { n <- q + 1 };\n\
         \x20 r + n\n\
         };\n\
         local(1)\n",
    )]);
    c.open("main.gx");
    let got = c.completions("main.gx", "|inner_local\n");
    assert!(got.iter().any(|g| g == "inner_local"), "{got:?}");
}

/// A function is not in scope in its own body, whether or not an
/// interface declares it.
#[test]
fn completion_offers_no_function_in_its_own_body() {
    let body =
        "let f = |title: i64, a: i64| -> i64 {\n    let z = title + a;\n    z\n}\n";
    for gxi in [false, true] {
        let mut files = vec![("main.gx", "mod m;\nm::f(1, 2)\n"), ("m.gx", body)];
        if gxi {
            files.push(("m.gxi", "val f: fn(title: i64, a: i64) -> i64;\n"));
        }
        let mut c = Client::start(&files);
        c.open("m.gx");
        let got = c.completions("m.gx", "title + |a");
        let has = |n: &str| got.iter().any(|g| g == n);
        assert!(has("title") && !has("f"), "interface {gxi}: {got:?}");
    }
}

#[test]
fn a_block_does_not_leak_its_scope() {
    let mut c = two_files();
    c.replace("main.gx", "let z = f(x)", "let w = \nlet z = f(x)");
    let after = c.completions("main.gx", "let w = |");
    assert!(
        after.contains(&"f".to_string()) && !after.contains(&"y".to_string()),
        "{after:?}"
    );
    c.edit("main.gx", MAIN);
    c.replace("main.gx", "    y * 2", "    let w = \n    y * 2");
    let inside = c.completions("main.gx", "    let w = |");
    assert!(inside.contains(&"y".to_string()), "{inside:?}");
}

#[test]
fn an_unsaved_module_is_checked() {
    let mut c = two_files();
    c.open("util.gx");
    c.replace("util.gx", "n + 1", "n + \"no\"");
    assert_eq!(c.files_with_diagnostics(), ["util.gx"]);
    c.edit("util.gx", UTIL);
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
}

#[test]
fn a_parse_error_is_reported_where_it_is() {
    let mut c = two_files();
    c.replace("main.gx", "let total", "let q = ;\nlet total");
    let d = c.diagnostics("main.gx");
    assert_eq!(d.len(), 1, "{d:?}");
    assert_eq!(d[0].0, c.at("main.gx", "|let q").line);
}

#[test]
fn queries_answer_while_the_buffer_is_broken() {
    let mut c = two_files();
    c.replace("main.gx", "let total", "let q = ;\nlet total");
    hover_is(&mut c, "|f(x)", "f: fn(x: i64) -> i64");
    assert_eq!(c.definition("main.gx", "|y * 2"), Some(c.site("main.gx", "let |y")));
}

/// A reference on its declaration's line goes to the declaration, not
/// to the interface `val` the declaration itself goes to.
#[test]
fn a_reference_beside_its_declaration_is_a_reference() {
    let mut c = Client::start(&[
        ("main.gx", "mod api;\napi::quad(2)\n"),
        ("api.gxi", "val double: fn(n: i64) -> i64;\nval quad: fn(n: i64) -> i64;\n"),
        (
            "api.gx",
            "let double = |n: i64| -> i64 n * 2; \
             let quad = |n: i64| -> i64 double(double(n));\n",
        ),
    ]);
    c.open("api.gx");
    let decl = c.site("api.gx", "let |double");
    assert_eq!(c.definition("api.gx", "|double(double"), Some(decl));
    let val = c.site("api.gxi", "val |double");
    assert_eq!(c.definition("api.gx", "let |double"), Some(val));
}

#[test]
fn an_interface_val_and_its_implementation_are_one_symbol() {
    let mut c = Client::start(&[
        ("main.gx", "mod api;\napi::double(2)\n"),
        ("api.gxi", "/// twice n\nval double: fn(n: i64) -> i64;\n"),
        ("api.gx", "let double = |n: i64| -> i64 n * 2;\nlet four = double(2)\n"),
    ]);
    for f in ["main.gx", "api.gxi", "api.gx"] {
        c.open(f);
    }
    let val = c.site("api.gxi", "val |double");
    let imp = c.site("api.gx", "let |double");
    assert_eq!(c.definition("main.gx", "api::|double"), Some(val.clone()));
    assert_eq!(c.definition("api.gxi", "val |double"), Some(imp.clone()));
    let all = vec![
        imp.clone(),
        c.site("api.gx", "|double(2)"),
        val,
        c.site("main.gx", "api::|double"),
    ];
    assert_eq!(c.references("api.gx", "let |double"), all);
    assert_eq!(c.references("main.gx", "api::|double"), all);
    let h = c.hover("main.gx", "api::|double").unwrap();
    assert!(h.contains("twice n"), "{h}");
}

#[test]
fn a_use_names_what_it_imports() {
    let mut c = two_files();
    hover_is(&mut c, "use util::{Shape, |area}", "area: fn(s: Shape) -> f64");
    assert_eq!(
        c.definition("main.gx", "use util::{|Shape"),
        Some(c.site("util.gx", "type |Shape"))
    );
    let area = vec![
        c.site("main.gx", "use util::{Shape, |area}"),
        c.site("main.gx", "|area(s)"),
        c.site("util.gx", "let |area"),
    ];
    assert_eq!(c.references("main.gx", "|area(s)"), area);
    // a path's segment before its last names the module of its prefix
    let util = vec![
        c.site("main.gx", "mod |util"),
        c.site("main.gx", "use |util"),
        c.site("main.gx", "|util::bump"),
    ];
    assert_eq!(c.references("main.gx", "mod |util"), util);
}

#[test]
fn a_malformed_request_is_refused_and_the_server_lives() {
    let mut c = two_files();
    let refused = c.raw_request("textDocument/hover", serde_json::json!({"nope": 1}));
    assert!(refused.is_some());
    assert!(c.raw_request("graphix/unknown", serde_json::Value::Null).is_some());
    hover_is(&mut c, "|f(x)", "f: fn(x: i64) -> i64");
}

/// A seq rewrites what its body reads to cells of its own: each name is
/// still a site of what it was written as, and a name the seq declares
/// (`seq let`, `with(err)`) is declared where it is written.
#[test]
fn seq_names_are_sites() {
    let src = "\
let clk = sys::time::timer(duration:10.ms, true);
let mut n = 0;
n <- clk ~ n + 1;
let f = |x: i64| -> Result<i64, `E> select x { 0 => error(`E), x => x };
let a = seq clk {
    let p = n * n;
    let k = clk;
    try { let c = f(p)?; c } with(err) { let m = \"[err]\"; 0 }
};
let b = seq let t = clk { let w = t; w };
let d = seq let (u, v) = (clk ~ n, clk ~ 2) { let s = u + v; s };
(a, b, d)
";
    let mut c = Client::start(&[("a.gx", src)]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    // an outer binding: its uses in the seq are among its references
    let mut outer = |decl: &str, uses: &[&str]| {
        let refs = c.references("a.gx", decl);
        for u in uses {
            assert!(refs.contains(&c.site("a.gx", u)), "{u}: {refs:?}");
            assert_eq!(c.definition("a.gx", u), Some(c.site("a.gx", decl)), "{u}");
        }
    };
    outer("let mut |n = 0", &["let p = |n * n", "let p = n * |n"]);
    outer("let |clk =", &["let k = |clk"]);
    // a name the seq declares: its declaration and its uses, nothing else
    let mut declared = |decl: &str, sig: &str, uses: &[&str]| {
        let h = c.hover("a.gx", decl);
        assert_eq!(h.as_deref().and_then(|h| h.lines().nth(1)), Some(sig), "{decl}");
        let mut sites = vec![c.site("a.gx", decl)];
        sites.extend(uses.iter().map(|u| c.site("a.gx", u)));
        sites.sort();
        assert_eq!(c.references("a.gx", decl), sites, "{decl}");
        for u in uses {
            assert_eq!(c.definition("a.gx", u), Some(c.site("a.gx", decl)), "{u}");
        }
    };
    declared("with(|err)", "err: Error<ErrChain<`E>>", &["\"[|err]"]);
    declared("seq let |t =", "t: Result<datetime, `TimerError(string)>", &["let w = |t"]);
    declared("seq let (|u,", "u: i64", &["let s = |u + v"]);
    let offered = c.completions("a.gx", "let m = \"[e|rr]");
    assert!(offered.iter().all(|n| !n.starts_with('#')), "{offered:?}");
    assert!(offered.iter().any(|n| n == "err"), "{offered:?}");
}

#[test]
fn every_declared_name_is_a_site() {
    let src = "\
use array::{
    fold,
    map
};
type Pair = { left: i64, right: i64 };
let (a, b) = (1, 2);
let { left, right: r } = { left: a, right: b };
let pick = |#scale: i64, p: Pair| select p {
    { left: 0, right } => right * scale,
    whole@ { left, .. } => left + whole.right
};
pick(#scale: r, { left, right: b }) + fold(map([a], |x| x), 0, |acc, x| acc + x)
";
    let mut c = Client::start(&[("a.gx", src)]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let mut is = |decl: &str, sig: &str, uses: &[&str]| {
        let h = c.hover("a.gx", decl);
        assert_eq!(h.as_deref().and_then(|h| h.lines().nth(1)), Some(sig), "{decl}");
        let mut sites = vec![c.site("a.gx", decl)];
        sites.extend(uses.iter().map(|u| c.site("a.gx", u)));
        sites.sort();
        assert_eq!(c.references("a.gx", decl), sites, "{decl}");
        for u in uses {
            assert_eq!(c.definition("a.gx", u), Some(c.site("a.gx", decl)), "{u}");
        }
    };
    is("let (a, |b)", "b: i64", &["right: |b }", "right: |b })"]);
    is("let { |left,", "left: i64", &["pick(#scale: r, { |left"]);
    is("right: |r }", "r: i64", &["#scale: |r,"]);
    is("|#^scale: i64", "scale: i64", &["right * |scale"]);
    is("{ left: 0, |right }", "right: i64", &["=> |right * scale"]);
    is("|whole@", "whole: { left: i64, right: i64 }", &["left + |whole"]);
    is("|^acc, x| acc", "acc: i64", &["|acc + x"]);
    assert!(c.hover("a.gx", "    |map\n").unwrap().contains("map: fn("));
    assert!(c.hover("a.gx", "|array::{").unwrap().contains("mod array"));
}

#[test]
fn a_save_redraws_the_project_graph() {
    let mut c = Client::start(&[("main.gx", "let a = 1"), ("helper.gx", "let h = 1")]);
    c.open("main.gx");
    c.open("helper.gx");
    c.edit("main.gx", "mod helper;\nhelper::h + 1");
    c.save("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    assert_eq!(
        c.definition("main.gx", "helper::|h"),
        Some(c.site("helper.gx", "let |h"))
    );
    c.edit("helper.gx", "let h = \"one\"");
    assert_eq!(c.files_with_diagnostics(), ["main.gx"]);
}

/// Saving an open file re-checks only what reads it from disk: not
/// another project, and not its own (which reads the buffer).
#[test]
fn a_save_rechecks_only_what_it_changes() {
    let mut c = Client::start(&[
        ("a.gx", "let a: string = 1;\na\n"),
        ("b.gx", "let b: string = 1;\nb\n"),
    ]);
    c.open("a.gx");
    c.open("b.gx");
    let (a, b) = (c.publishes("a.gx"), c.publishes("b.gx"));
    assert!(a > 0 && b > 0);
    c.save("b.gx");
    assert_eq!((c.publishes("a.gx"), c.publishes("b.gx")), (a, b));
    // a module no one has open is read again from disk
    let mut c = Client::start(&[
        ("main.gx", "mod util;\nlet x: string = util::v;\nx\n"),
        ("util.gx", "let v = 1;\n"),
    ]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), ["main.gx"]);
    c.disk_changed("util.gx", "let v = \"one\";\n");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
}

/// A check that fails leaves the server checking every other file. A
/// check that panics is graphix-compiler's
/// `a_panicking_check_leaves_the_runtime_checking` (`tests/rt/runtime_api.rs`).
#[test]
fn a_failed_check_leaves_the_server_running() {
    let mut c = Client::start(&[
        ("bad.gx", "let g = |a: i64, f: fn() -> i64| -> i64 'array_group;\n0\n"),
        ("main.gx", "let x = 1;\nx + 1\n"),
    ]);
    c.open("bad.gx");
    assert_eq!(c.diagnostics("bad.gx").len(), 1);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), ["bad.gx"]);
    hover_is(&mut c, "|x + 1", "x: i64");
}

/// A module reached through a symlink is in its project: editing it
/// checks the file that loads it.
#[cfg(unix)]
#[test]
fn a_symlinked_module_is_in_its_project() {
    let mut c = Client::start(&[
        ("main.gx", "mod util;\nutil::v + 1\n"),
        ("shared/util.gx", "let v = 1;\n"),
    ]);
    std::os::unix::fs::symlink("shared/util.gx", c.path("util.gx")).unwrap();
    c.open("main.gx");
    // the scan that sees the link
    c.save("main.gx");
    c.open("util.gx");
    c.edit("util.gx", "let v = \"s\";\n");
    assert_eq!(c.diagnostics("main.gx").len(), 1, "main.gx was not checked again");
}

/// A module under a linked directory is in its project: editing it
/// checks the file that loads it.
#[cfg(unix)]
#[test]
fn a_module_under_a_linked_directory_is_in_its_project() {
    let mut c = Client::start(&[
        ("main.gx", "mod util;\nutil::v + 1\n"),
        ("shared/util/mod.gx", "let v = 1;\n"),
    ]);
    std::os::unix::fs::symlink("shared/util", c.path("util")).unwrap();
    c.open("main.gx");
    // the scan that sees the link
    c.save("main.gx");
    c.open("util/mod.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    c.edit("util/mod.gx", "let v = \"s\";\n");
    assert_eq!(c.diagnostics("main.gx").len(), 1, "main.gx was not checked again");
}

/// Both a symlinked root and a symlinked module follow symlinks consistently:
/// interfaces and submodules resolve beside the real file, queries match open
/// symlinked buffers, and diagnostics publish under the client's opened URI.
#[cfg(unix)]
#[test]
fn a_symlinked_root_and_module_follow_symlinks_for_queries_and_diagnostics() {
    // Symlinked root: proj/app.gx -> ../shared/app.gx with shared/app.gxi and shared/helper.gx.
    let mut c = Client::start(&[
        ("shared/app.gx", "mod helper;\nlet x = helper::v;\nx\n"),
        ("shared/app.gxi", "val x: i64;\n"),
        ("shared/helper.gx", "let v = 1;\n"),
    ]);
    std::fs::create_dir_all(c.path("proj")).unwrap();
    std::os::unix::fs::symlink("../shared/app.gx", c.path("proj/app.gx")).unwrap();
    c.open("proj/app.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let h = c.hover("proj/app.gx", "let |x =");
    assert_eq!(h.as_deref().and_then(|s| s.lines().nth(1)), Some("x: i64"), "{h:?}");
    assert_eq!(
        c.definition("proj/app.gx", "helper::|v"),
        Some(c.site("shared/helper.gx", "let |v = 1"))
    );
    // Editing the symlinked root to violate shared/app.gxi publishes the error
    // under the client's symlink URI (`proj/app.gx`), not `shared/app.gx`.
    c.edit("proj/app.gx", "mod helper;\nlet x = \"bad\";\nx\n");
    assert_eq!(c.files_with_diagnostics(), ["proj/app.gx"]);

    // Symlinked module: proj/common.gx -> ../shared/common.gx with shared/common.gxi
    // and shared/common/sub.gx.
    let mut c2 = Client::start(&[
        ("proj/main.gx", "mod common;\ncommon::x\n"),
        ("shared/common.gx", "mod sub;\nlet x = sub::v;\nlet secret = 2;\n"),
        ("shared/common.gxi", "val x: i64;\n"),
        ("shared/common/sub.gx", "let v = 1;\n"),
    ]);
    std::os::unix::fs::symlink("../shared/common.gx", c2.path("proj/common.gx")).unwrap();
    c2.open("proj/main.gx");
    c2.save("proj/main.gx");
    assert_eq!(c2.files_with_diagnostics(), Vec::<String>::new());
    let h_x = c2.hover("proj/main.gx", "common::|x");
    assert_eq!(
        h_x.as_deref().and_then(|s| s.lines().nth(1)),
        Some("common::x: i64"),
        "{h_x:?}"
    );
    c2.open("proj/common.gx");
    let h_v = c2.hover("proj/common.gx", "sub::|v");
    assert_eq!(
        h_v.as_deref().and_then(|s| s.lines().nth(1)),
        Some("sub::v: i64"),
        "{h_v:?}"
    );
    assert_eq!(
        c2.definition("proj/common.gx", "sub::|v"),
        Some(c2.site("shared/common/sub.gx", "let |v = 1"))
    );
    // Interface beside real file hides `secret`.
    c2.edit("proj/main.gx", "mod common;\ncommon::secret\n");
    assert_eq!(c2.files_with_diagnostics(), ["proj/main.gx"]);
}

#[test]
fn closing_a_file_clears_its_diagnostics() {
    let mut c = Client::start(&[("a.gx", "let a = 1"), ("b.gx", "let b = 1")]);
    c.open("b.gx");
    c.edit("b.gx", "let b: string = 1");
    assert_eq!(c.files_with_diagnostics(), ["b.gx"]);
    c.close("b.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
}

/// A package root's interface declares types and uses the impl sees.
#[test]
fn a_package_root_is_checked_with_its_interface() {
    let mut c = Client::start(&[
        ("Cargo.toml", "[package]\nname = \"graphix-package-demo\"\n"),
        (
            "src/graphix/mod.gxi",
            "mod shapes;\nuse self::shapes::Shape;\ntype Dir = [`Up, `Down];\n\
             val flip: fn(d: Dir) -> Dir;\nval unit: fn() -> Shape;\n",
        ),
        (
            "src/graphix/mod.gx",
            "let flip = |d: Dir| -> Dir select d { `Up => `Down, `Down => `Up };\n\
             let unit = || -> Shape `Circle(1.0);\n",
        ),
        ("src/graphix/shapes.gxi", "type Shape = [`Circle(f64)];\n"),
        ("src/graphix/shapes.gx", "let unused = 0\n"),
    ]);
    c.open("src/graphix/mod.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    assert_eq!(
        c.definition("src/graphix/mod.gx", "d: ^Dir| -> Dir"),
        Some(c.site("src/graphix/mod.gxi", "type |Dir")),
    );
}

/// The stdlib's own packages check clean over the copy compiled in.
#[test]
fn stdlib_packages_check() {
    let stdlib = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../stdlib");
    let mut checked = 0;
    for entry in std::fs::read_dir(stdlib).unwrap() {
        let entry = entry.unwrap();
        let name = entry.file_name().into_string().unwrap();
        // a package is a crate; a directory a sync tool left behind is not
        if !name.starts_with("graphix-package-")
            || !entry.path().join("Cargo.toml").exists()
        {
            continue;
        }
        let mut c = Client::start_in_repo(&format!("stdlib/{name}"));
        c.open("src/graphix/mod.gx");
        assert_eq!(c.files_with_diagnostics(), Vec::<String>::new(), "{name}");
        // only a finished check answers this; a clean check publishes nothing
        assert!(!c.symbols("src/graphix/mod.gx").is_empty(), "{name}: no symbols");
        checked += 1;
    }
    assert!(checked >= 19, "{checked}");
}

#[test]
fn a_place_field_shows_its_type() {
    let src = "\
type P = { a: { b: i64 } };
let s: P = { a: { b: 1 } };
let r = &s.a.b;
*r
";
    let mut c = Client::start(&[("main.gx", src)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "&s.a.|b", "b: i64");
    hover_is(&mut c, "&s.|a", "a: { b: i64 }");
}

/// A file two projects share stands with what either finds on it, and
/// keeps one's error when the other's root closes.
#[test]
fn a_file_two_projects_share_keeps_what_either_finds() {
    let tool = "mod util;\nutil::g\n";
    let mut c = Client::start(&[
        ("util.gx", "let g = 1 + \"no\";\n"),
        ("tool_a.gx", tool),
        ("tool_b.gx", tool),
    ]);
    c.open("tool_a.gx");
    c.open("tool_b.gx");
    assert_eq!(c.diagnostics("util.gx").len(), 1, "both roots' error, once");
    c.close("tool_b.gx");
    assert_eq!(c.diagnostics("util.gx").len(), 1, "tool_a still fails on it");
}

/// A root that a save makes a module is retired, and what its own checks
/// left on its files goes with it.
#[test]
fn a_root_that_becomes_a_module_is_retired() {
    let mut c = Client::start(&[
        ("main.gx", "let cfg = 1;\ncfg\n"),
        ("helper.gx", "use super::cfg;\nlet h = cfg + 1;\n"),
    ]);
    c.open("helper.gx");
    c.open("main.gx");
    assert_eq!(c.diagnostics("helper.gx").len(), 1, "helper.gx alone has no `super`");
    c.edit("main.gx", "let cfg = 1;\nmod helper;\nhelper::h\n");
    c.save("main.gx");
    assert_eq!(c.diagnostics("helper.gx"), vec![]);
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
}

/// A file a watcher reports changed on disk rescans the project graph as
/// a save does.
#[test]
fn a_watched_change_rescans() {
    let mut c = Client::start(&[
        ("main.gx", "let cfg = 1;\ncfg\n"),
        ("helper.gx", "use super::cfg;\nlet h = cfg + 1;\n"),
    ]);
    c.open("helper.gx");
    assert_eq!(c.diagnostics("helper.gx").len(), 1);
    c.disk_changed("main.gx", "let cfg = 1;\nmod helper;\nhelper::h\n");
    assert_eq!(c.diagnostics("helper.gx"), vec![]);
}

/// A parse error's message says what went wrong; its squiggle shows
/// where, so no position or caret line rides in the text.
#[test]
fn a_parse_error_is_published_without_its_snippet() {
    let mut c = Client::start(&[("main.gx", "let x = 1;\nlet y = ;\nx\n")]);
    c.open("main.gx");
    let d = c.diagnostics("main.gx");
    assert_eq!(d.len(), 1, "{d:?}");
    let (line, _, msg) = &d[0];
    assert_eq!(*line, 1, "{msg}");
    assert!(!msg.contains('^') && !msg.contains("Parse error at"), "{msg}");
}

/// Opening an interface's implementation ends the interface's own root:
/// its error goes once the interface is fixed. Closing the
/// implementation makes the interface a root again, and it is checked.
#[test]
fn opening_an_implementation_retires_its_interface_root() {
    let mut c = Client::start(&[("api.gxi", "val v: i64 = ;\n")]);
    c.open("api.gxi");
    assert_eq!(c.diagnostics("api.gxi").len(), 1);
    c.open_unsaved("api.gx", "let v = 1;\n".into());
    c.edit("api.gxi", "val v: i64;\n");
    assert_eq!(c.diagnostics("api.gxi"), vec![]);
    c.edit("api.gx", "let v = 2;\n");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    c.edit("api.gxi", "val v: i64 = ;\n");
    c.close("api.gx");
    assert_eq!(c.diagnostics("api.gxi").len(), 1, "the lone interface was not checked");
}

/// An interface written before its implementation has its syntax
/// checked, and a clean one publishes nothing.
#[test]
fn a_lone_interface_reports_its_parse_error() {
    let mut c = Client::start(&[("api.gxi", "val x: i64 = ;\n")]);
    c.open("api.gxi");
    assert_eq!(c.diagnostics("api.gxi").len(), 1);
    c.edit("api.gxi", "val x: i64;\n");
    assert_eq!(c.diagnostics("api.gxi"), vec![]);
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
}

/// An interface is checked with its implementation, never as a program
/// of its own.
#[test]
fn an_interface_alone_is_checked_with_its_implementation() {
    let mut c = Client::start(&[
        ("api.gx", "let double = |n: i64| -> i64 n * 2;\n"),
        ("api.gxi", "/// twice n\nval double: fn(n: i64) -> i64;\n"),
    ]);
    c.open("api.gxi");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    assert_eq!(
        c.definition("api.gxi", "val |double"),
        Some(c.site("api.gx", "let |double")),
    );
    // and a mismatch is reported on the implementation
    let mut c = Client::start(&[
        ("api.gx", "let double = |n: i64| -> i64 n * 2;\n"),
        ("api.gxi", "/// twice n\nval double: fn(n: i64) -> string;\n"),
    ]);
    c.open("api.gxi");
    assert_eq!(c.files_with_diagnostics(), vec!["api.gx".to_string()]);
}

/// A script's interface val is one symbol with the script's binding, as a
/// module's is: definition, references and its doc.
#[test]
fn a_script_interface_val_and_its_binding_are_one_symbol() {
    let mut c = Client::start(&[
        ("api.gx", "let double = |n: i64| -> i64 n * 2;\nlet four = double(2)\n"),
        ("api.gxi", "/// twice n\nval double: fn(n: i64) -> i64;\n"),
    ]);
    c.open("api.gx");
    c.open("api.gxi");
    let val = c.site("api.gxi", "val |double");
    let imp = c.site("api.gx", "let |double");
    assert_eq!(c.definition("api.gxi", "val |double"), Some(imp.clone()));
    let refs = c.references("api.gx", "let |double");
    assert!(refs.contains(&val), "{refs:?}");
    let h = c.hover("api.gxi", "val |double").unwrap();
    assert!(h.contains("twice n"), "{h}");
}

#[test]
fn a_shebang_script_checks() {
    let mut c =
        Client::start(&[("main.gx", "#!/usr/bin/env graphix\nlet x = 1;\nx + 1\n")]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "|x + 1", "x: i64");
}

/// A path's segment before its last names the module of its prefix.
#[test]
fn a_path_segment_names_its_module() {
    let mut c = two_files();
    let h = c.hover("main.gx", "|util::bump").unwrap();
    assert!(h.contains("mod "), "{h}");
    assert_eq!(c.definition("main.gx", "|util::bump"), Some(("util.gx".into(), 0, 0)));
}

/// A symbol's range spans its declaration, so a cursor inside a body is
/// inside the symbol.
#[test]
fn a_symbol_spans_its_declaration() {
    let mut c = Client::start(&[("util.gx", UTIL)]);
    c.open("util.gx");
    let spans = c.symbol_spans("util.gx");
    let bump = spans.iter().find(|(n, _)| n == "bump").unwrap();
    assert_eq!(bump.1, "let bump = |n: i64| -> i64 n + 1");
}

/// Columns are UTF-16 units: a name after non-ASCII and astral text on
/// its line is found where the client counts it.
#[test]
fn columns_count_utf16_units() {
    let mut c = Client::start(&[("main.gx", "let s = \"é𝒜\"; let t = s;\nt\n")]);
    c.open("main.gx");
    assert_eq!(c.definition("main.gx", "let t = |s"), Some(c.site("main.gx", "let |s")));
    hover_is(&mut c, "let |t", "t: string");
}

#[test]
fn an_interface_mismatch_is_reported_where_it_is() {
    let mut c = Client::start(&[
        ("main.gx", "mod api;\napi::x\n"),
        ("api.gxi", "val x: i64;\nval y: i64;\n"),
        ("api.gx", "let x = \"s\"\n"),
    ]);
    for f in ["main.gx", "api.gxi", "api.gx"] {
        c.open(f);
    }
    let d = c.diagnostics("api.gx");
    assert_eq!(d.len(), 1, "{d:?}");
    assert_eq!(d[0].0, c.at("api.gx", "|let x").line);
    assert!(d[0].2.contains("val x"), "{d:?}");
    c.edit("api.gx", "let x = 1\n");
    let d = c.diagnostics("api.gxi");
    assert_eq!(d.len(), 1, "{d:?}");
    assert_eq!(d[0].0, c.at("api.gxi", "|val y").line);
}

/// What the check tells above the error it explains leads the
/// diagnostic: the binding a module's refusal names to annotate, with
/// its file where the diagnostic is in another (the module's, or its
/// interface's), and an operator's remedy.
#[test]
fn what_the_check_tells_first_leads_the_diagnostic() {
    let mut c = Client::start(&[
        ("main.gx", "let fs = array::map([1], |r| |x| x + x);\nmod m;\nm::go\n"),
        ("m.gxi", "val go: (i64, f64);\n"),
        ("m.gx", "let g = super::fs[0]$;\nlet go = (g(1), g(1.5))\n"),
    ]);
    c.open("main.gx");
    c.open("m.gx");
    let d = c.diagnostics("m.gx");
    let told = format!(
        "the check decides a type the code around the module left open: \
         annotate `fs` (line 1, column 5 in file {})",
        c.path("main.gx").display()
    );
    assert!(matches!(&d[..], [(1, 0, m)] if m.starts_with(&told)), "{d:?}");
    let mut c = Client::start(&[
        ("main.gx", "let a = never();\nmod m;\nm::y\n"),
        ("m.gxi", "val y: i64;\nval z: i64;\n"),
        ("m.gx", "let y = super::a + 1;\n"),
    ]);
    for f in ["main.gx", "m.gxi", "m.gx"] {
        c.open(f);
    }
    let told = format!(
        "the check decides a type the code around the module left open: \
         annotate `a` (line 1, column 5 in file {})\nsig item val z: i64 is missing \
         an implementation",
        c.path("main.gx").display()
    );
    assert_eq!(c.diagnostics("m.gxi"), [(1, 0, told)]);
    let mut c = Client::start(&[("a.gx", "let s = \"a\";\ns + \"b\"\n")]);
    c.open("a.gx");
    let told = "cannot compute string + string: arithmetic takes numbers (to join \
                strings, interpolate: \"[a][b]\")\ntype mismatch Number does not \
                contain string";
    assert_eq!(c.diagnostics("a.gx"), [(1, 0, told.into())]);
}

#[test]
fn a_lone_module_is_checked_against_its_interface() {
    let mut c =
        Client::start(&[("api.gxi", "val x: string;\n"), ("api.gx", "let x = 1\n")]);
    c.open("api.gx");
    let d = c.diagnostics("api.gx");
    assert_eq!(d.len(), 1, "{d:?}");
    assert!(d[0].2.contains("val x"), "{d:?}");
    c.edit("api.gx", "let x = \"s\"\n");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
}

/// Constants in an arm do not fire, so a write or an effect that reads no
/// variable, and a seq with no trigger, are warnings; what samples the
/// arm's event, the seq machine's own writes, and a select in a seq step,
/// which is born at every run, are not.
#[test]
fn constant_arm_actions_are_warnings() {
    let src = "let k = 0;\nlet mut x = 0;\nselect k {\n    \
               0 => { x <- 1; println(\"entered\"); seq { 1 } },\n    \
               _ => { x <- k ~ 2; println(k ~ \"again\"); seq k { k } }\n};\n\
               seq k { select k { 0 => x <- 3, _ => x <- 4 } }\n";
    let mut c = Client::start(&[("a.gx", src)]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let mut w = c.warnings("a.gx");
    w.sort();
    let texts: Vec<&str> = w.iter().map(|(t, _)| t.as_str()).collect();
    assert_eq!(texts, ["println(\"entered\")", "seq { 1 }", "x <- 1"], "{w:?}");
    for (text, message) in &w {
        assert!(message.contains("program's first cycle"), "{text}: {message}");
    }
}

/// An until with no live part, no dereference and no call warns once, a
/// `seqq let`'s included; a read through a reference follows its target.
#[test]
fn a_fixed_until_warns_once() {
    let src = "let k = 0;\nlet r = &k;\nlet flag = false;\n\
               let a = seq k { until *r > 3; 1 };\n\
               let b = seqq let c = k { until flag; c };\n(a, b)\n";
    let mut c = Client::start(&[("a.gx", src)]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let w = c.warnings("a.gx");
    let texts: Vec<&str> = w.iter().map(|(t, _)| t.as_str()).collect();
    assert_eq!(texts, ["until flag"], "{w:?}");
}

/// A call in an arm to a function whose body performs Io, over constants,
/// is warned of as an Io builtin's call is.
#[test]
fn constant_io_through_a_function_is_a_warning() {
    let src = "let k = 0;\nlet say = |m: string| println(\"note: [m]\");\nselect k {\n    \
               0 => say(\"saved\"),\n    _ => say(k ~ \"again\")\n};\n";
    let mut c = Client::start(&[("a.gx", src)]);
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let w = c.warnings("a.gx");
    let texts: Vec<&str> = w.iter().map(|(t, _)| t.as_str()).collect();
    assert_eq!(texts, ["say(\"saved\")"], "{w:?}");
}

/// An error raised at an implementation's definition while its
/// interface is checked stands on the implementation, where `--check`
/// names it, not on the interface item that was being checked.
#[test]
fn an_implementation_error_stands_on_the_implementation() {
    let mut c = Client::start(&[
        ("main.gx", "mod util;\nutil::f(1)\n"),
        ("util.gx", "let f = |x: i64| -> i64 x + 1;\ntype T = i64;\n"),
        ("util.gxi", "type T = i64;\nval f: fn(x: i64) -> i64;\n"),
    ]);
    c.open("util.gx");
    assert_eq!(c.files_with_diagnostics(), vec!["util.gx".to_string()]);
    let errors = c.diagnostics("util.gx");
    assert!(
        matches!(&errors[..], [(1, _, m)] if m.contains("delete this definition")),
        "{errors:?}"
    );
}

/// A file two projects share answers from the project whose check of
/// the current buffer succeeded, not from another's older check.
#[test]
fn a_shared_file_answers_from_a_current_check() {
    let mut c = Client::start(&[
        ("tool_a.gx", "mod util;\nutil::f(1) + 1\n"),
        ("tool_b.gx", "mod util;\nutil::f(1)\n"),
        ("util.gx", "let f = |x: i64| x + 1;\n"),
    ]);
    c.open("util.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    c.edit("util.gx", "let f = |x: i64| \"s[x]\";\nlet g = 2;\n");
    assert_eq!(c.files_with_diagnostics(), vec!["tool_a.gx".to_string()]);
    let g = c.hover("util.gx", "let |g");
    assert!(g.as_deref().is_some_and(|h| h.contains("i64")), "{g:?}");
    let f = c.hover("util.gx", "let |f");
    assert!(f.as_deref().is_some_and(|h| h.contains("string")), "{f:?}");
}

/// A lone "\r" ends a line for the compiler as it does for the client: an
/// error, a hover and a call's labels past one stand where the client
/// sees them.
#[test]
fn lone_carriage_returns_end_lines() {
    let mut c = Client::start(&[
        ("bad.gx", "let a = 1;\rlet b = 2;\rlet c = a + nope;\rc\r"),
        ("main.gx", "let a = 1;\rlet b = a;\rb\r"),
    ]);
    c.open("bad.gx");
    assert_eq!(c.diagnostics("bad.gx"), [(2, 12, "nope not defined".to_string())]);
    c.open("main.gx");
    hover_is(&mut c, "let |b = a", "b: i64");
    c.replace("main.gx", "\rb\r", "\rlet q = println(#\rlet z = 1;\rb\r");
    assert_eq!(c.completions("main.gx", "println(#|"), ["#dest"]);
}

/// A lone "\r" before a CRLF is two line endings for the compiler as for
/// the client: an error and a parse error past one stand where the client
/// sees them.
#[test]
fn a_lone_carriage_return_before_a_crlf_ends_a_line() {
    let mut c = Client::start(&[
        ("bad.gx", "let a = 1;\r\r\nlet c = a + nope;\r\nc\r\n"),
        ("unparsed.gx", "let a = 1;\r\r\nlet b = ;\r\na\r\n"),
    ]);
    c.open("bad.gx");
    assert_eq!(c.diagnostics("bad.gx"), [(2, 12, "nope not defined".to_string())]);
    c.open("unparsed.gx");
    let d = c.diagnostics("unparsed.gx");
    assert_eq!(d.iter().map(|(l, c, _)| (*l, *c)).collect::<Vec<_>>(), [(2, 8)], "{d:?}");
}

/// Completion offers no name a lowering made: no source can write one.
#[test]
fn completion_offers_no_lowered_name() {
    let mut c = Client::start(&[(
        "main.gx",
        "let clk = 1;\n\
         let a = seq clk {\n\
         \x20 let x = clk + 1;\n\
         \x20 try { let c = x; c } with(err) { let m = 2; m }\n\
         };\n\
         a\n",
    )]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    for marker in ["let m = |2", "let c = |x"] {
        let got = c.completions("main.gx", marker);
        assert!(got.iter().any(|g| g == "clk"), "{marker}: {got:?}");
        assert!(got.iter().all(|g| !g.starts_with('#')), "{marker}: {got:?}");
    }
}

/// An abstract type's constructor and its patterns name the type: each is
/// one of its references and goes to its definition.
#[test]
fn an_abstract_constructor_references_its_type() {
    let mut c = Client::start(&[(
        "main.gx",
        "type T = Abstract<i64>;\n\
         let t: T = T(1);\n\
         let r = select t { T(n) => n };\n\
         r\n",
    )]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let def = c.site("main.gx", "type |T");
    let uses = ["type |T", "let t: |T", "= |T(1)", "{ |T(n)"];
    let want: Vec<_> = uses.iter().map(|m| c.site("main.gx", m)).collect();
    for m in uses {
        assert_eq!(c.references("main.gx", m), want, "{m}");
        assert_eq!(c.definition("main.gx", m), Some(def.clone()), "{m}");
    }
}

/// Each leading `super` names the module it climbs to from where the path
/// is written, for a value's path and a type's alike.
#[test]
fn each_super_names_the_module_it_climbs_to() {
    let mut c = Client::start(&[
        ("main.gx", "type Top = i64;\nlet top = 5;\nmod a;\na::y\n"),
        ("a.gx", "let x = super::top;\nmod b;\nlet y = b::deep;\n"),
        ("a/b.gx", "let deep: super::super::Top = super::super::top + super::x;\n"),
    ]);
    c.open("a/b.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let a = vec![
        c.site("a/b.gx", ": |super::super::Top"),
        c.site("a/b.gx", "= |super::super::top"),
        c.site("a/b.gx", "+ |super::x"),
        c.site("main.gx", "mod |a"),
        c.site("main.gx", "|a::y"),
    ];
    let root = vec![
        c.site("a.gx", "= |super::top"),
        c.site("a/b.gx", ": super::|super::Top"),
        c.site("a/b.gx", "= super::|super::top"),
    ];
    for (marker, want, hover) in [
        (": |super::super::Top", &a, "mod a"),
        ("= |super::super::top", &a, "mod a"),
        (": super::|super::Top", &root, "mod "),
        ("= super::|super::top", &root, "mod "),
    ] {
        assert_eq!(&c.references("a/b.gx", marker), want, "{marker}");
        let got = c.hover("a/b.gx", marker);
        assert!(
            got.as_deref().is_some_and(|h| h.contains(&format!("{hover}\n"))),
            "{marker}: {got:?}"
        );
    }
    assert_eq!(
        c.definition("a/b.gx", "= |super::super::top"),
        Some(c.site("a.gx", "|let x"))
    );
}

/// A request taken while more messages are queued behind it is answered
/// from a check of the document it names, not from no check at all.
#[test]
fn a_request_mid_burst_checks_its_document() {
    let mut c = Client::queued(&[
        ("other.gx", "let a = 2;\nlet g = |y: i64| -> i64 y * a;\ng(a)\n"),
        ("b.gx", "let v = 1;\nlet w = |x: i64| x + v;\nw(v)\n"),
    ]);
    // The server only starts once all of this is queued, and it reads one
    // message at a time: both requests for b.gx are taken with `trailing`
    // still in the queue, whatever the threads do.
    c.queue_initialize();
    c.open("other.gx");
    c.open("b.gx");
    let symbols = c.queue_symbols("b.gx");
    let hover = c.queue_hover("b.gx", "let |w = ");
    let trailing = c.queue_symbols("other.gx");
    c.start_server();
    let detail = |syms: &[(String, Option<String>)], n: &str| {
        syms.iter().find(|(name, _)| name == n).and_then(|(_, d)| d.clone())
    };
    let syms = c.symbols_response(symbols);
    assert_eq!(
        (detail(&syms, "v").as_deref(), detail(&syms, "w").as_deref()),
        (Some("i64"), Some("fn(x: i64) -> i64")),
        "an outline taken mid-burst has no types: {syms:?}"
    );
    assert_eq!(
        c.hover_response(hover).as_deref().and_then(|h| h.lines().nth(1)),
        Some("w: fn(x: i64) -> i64"),
        "a hover taken mid-burst has no type"
    );
    let trailing = c.symbols_response(trailing);
    assert_eq!(
        detail(&trailing, "g").as_deref(),
        Some("fn(y: i64) -> i64"),
        "what the burst left dirty went unchecked: {trailing:?}"
    );
}

/// Each check of a root names the blocks of the modules it loads as its
/// own: a block type of an unchanged module is declared again over the
/// module's current neighbours, never taken from the check before.
#[test]
fn a_module_block_type_follows_each_check() {
    const K: &str = "type T = i64;\nlet z = 1;\n";
    const M: &str =
        "let r = {\n    type L = super::k::T;\n    let v: L = 5;\n    v\n};\n";
    let mut c =
        Client::start(&[("root.gx", "mod k;\nmod m;\nm::r\n"), ("k.gx", K), ("m.gx", M)]);
    c.open("root.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    c.open("k.gx");
    c.edit("root.gx", "mod k;\nmod m;\nm::r\n\n");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    c.edit("k.gx", "type T = string;\nlet z = 1;\n");
    let d = c.diagnostics("m.gx");
    assert!(d.len() == 1 && d[0].2.contains("L does not contain i64"), "{d:?}");
}

/// A hover prints a binding's type no further than `Brief::MOST`: what a
/// select's arms leave of a test written 16 Errors deep shares its levels,
/// 2^16 paths through 16 nodes.
#[test]
fn hover_of_a_shared_type_is_bounded() {
    let tower = format!("{}`A{}", "Error<".repeat(16), ">".repeat(16));
    let main = format!(
        "type T = [Error<T>, Error<U>, `A];
type U = [Error<T>, Error<U>, `B];
let x: T = `A;
let r = select x {{ {tower} as e => 0, `A => 1, e => {{ let w = e; 2 }} }};
println(\"[r]\")
"
    );
    let mut c = Client::start(&[("main.gx", main.as_str())]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let got = c.hover("main.gx", "let |w = e").unwrap_or_default();
    assert!(got.contains("w: [Error<[Error<[Error<"), "{}", &got[..got.len().min(200)]);
    assert!(
        got.len() <= Brief::MOST + Brief::BYTES && got.contains('…'),
        "{}",
        got.len()
    );
}

/// `--package` mounts a pure-Graphix directory as a package root in the LSP:
/// consumers hover and jump into it without `mod mylib;`, and opening the
/// package's own `mod.gx` / submodules checks them under its package scope.
#[test]
fn source_package_hover_and_package_scope() {
    let pkg_dir = tempfile::tempdir().unwrap();
    let pkg = pkg_dir.path().join("mylib");
    std::fs::create_dir_all(&pkg).unwrap();
    std::fs::write(
        pkg.join("mod.gxi"),
        "val prefix: string;\nmod sub;\nval greet: fn(who: string) -> string;\n",
    )
    .unwrap();
    std::fs::write(
        pkg.join("mod.gx"),
        "let prefix = \"hi\";\nmod sub;\nlet greet = |who| \"[prefix], [who]\";\n",
    )
    .unwrap();
    std::fs::write(
        pkg.join("sub.gx"),
        "let tagged = |s: string| -> string \"[package::prefix]:[s]\";\n",
    )
    .unwrap();
    let sp = graphix_package::SourcePackage::parse(&format!("mylib={}", pkg.display()))
        .unwrap();

    // Consumer project using `mylib` without `mod mylib;`.
    let mut c = Client::start_with_packages(
        &[(
            "main.gx",
            "let a = mylib::greet(\"world\");\nlet b = mylib::sub::tagged(\"x\");\nprintln(\"[a] [b]\")\n",
        )],
        vec![sp.clone()],
    );
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "mylib::|greet", "mylib::greet: fn(who: string) -> string");
    hover_is(
        &mut c,
        "mylib::sub::|tagged",
        "mylib::sub::tagged: fn(s: string) -> string",
    );
    hover_is(&mut c, "let |a =", "a: string");

    // Opening the pure-Graphix package itself (no Cargo.toml) checks `mod.gx`
    // and `sub.gx` under scope `/mylib` so `package::prefix` resolves cleanly.
    let mut c2 = Client::start_as_source_package(
        "mylib",
        &[
            (
                "mod.gxi",
                "val prefix: string;\nmod sub;\nval greet: fn(who: string) -> string;\n",
            ),
            (
                "mod.gx",
                "let prefix = \"hi\";\nmod sub;\nlet greet = |who| \"[prefix], [who]\";\n",
            ),
            ("sub.gx", "let tagged = |s: string| -> string \"[package::prefix]:[s]\";\n"),
        ],
    );
    c2.open("sub.gx");
    assert_eq!(c2.files_with_diagnostics(), Vec::<String>::new());
    let got = c2.hover("sub.gx", "package::|prefix");
    let sig = got.as_deref().and_then(|h| h.lines().nth(1));
    assert_eq!(sig, Some("package::prefix: string"), "hover: {got:?}");
}

/// On a failed check, kept warnings are dropped for any file whose text changed
/// since they were produced, while unmodified workspace files keep theirs.
#[test]
fn stale_warning_dropped_on_edited_file_but_kept_on_unmodified_sibling() {
    const MAIN_V1: &str = "mod util;\nuse array::len;\nlet x = util::v;\nx\n";
    const UTIL_V1: &str = "use array::len;\nlet v = 1;\n";
    let mut c = Client::start(&[("main.gx", MAIN_V1), ("util.gx", UTIL_V1)]);
    c.open("main.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    assert_eq!(c.warnings("main.gx").len(), 1);
    assert_eq!(c.warnings("util.gx").len(), 1);

    // Insert unparseable lines above the unused import in main.gx.
    c.edit("main.gx", &format!("let a = (;\nlet b = 2;\n{MAIN_V1}"));
    assert_eq!(c.files_with_diagnostics(), ["main.gx"]);
    assert!(
        c.warnings("main.gx").is_empty(),
        "edited main.gx must drop its stale warning"
    );
    assert_eq!(
        c.warnings("util.gx").len(),
        1,
        "unmodified util.gx must keep its warning"
    );

    // Editing util.gx while main.gx still fails drops main's stale warning on
    // util.gx (so util.gx sees only fresh diagnostics from its own check, or
    // none when util.gx itself fails to parse).
    c.open("util.gx");
    c.edit("util.gx", &format!("\n{UTIL_V1}"));
    assert_eq!(
        c.warnings("util.gx").len(),
        1,
        "edited util.gx must not retain main's stale line-0 warning alongside its fresh one"
    );
    c.edit("util.gx", &format!("let broken = (;\n{UTIL_V1}"));
    assert!(
        c.warnings("util.gx").is_empty(),
        "edited failing util.gx must have no stale warnings"
    );
}

/// Opening a project with a standing error retains the partial IDE sink and env
/// accumulated before the first error until a clean check succeeds.
#[test]
fn standing_error_on_open_retains_partial_ide_until_clean_check() {
    const UTIL_SRC: &str =
        "let bump = |x: i64| -> i64 x + 1;\nlet twice = |x: i64| -> i64 bump(bump(x));\n";
    const BROKEN_TYPE: &str =
        "mod util;\nlet a = util::bump(1);\nlet b: string = a;\nb\n";
    let mut c = Client::start(&[("main.gx", BROKEN_TYPE), ("util.gx", UTIL_SRC)]);
    c.open("main.gx");
    c.open("util.gx");
    assert_eq!(c.files_with_diagnostics(), ["main.gx"]);

    let h_bump = c.hover("util.gx", "bump(|bump(x))");
    assert_eq!(
        h_bump.as_deref().and_then(|h| h.lines().nth(1)),
        Some("bump: fn(x: i64) -> i64"),
        "hover bump in util.gx: {h_bump:?}"
    );
    assert_eq!(
        c.definition("util.gx", "bump(|bump(x))"),
        Some(c.site("util.gx", "let |bump ="))
    );
    hover_is(&mut c, "let |a =", "a: i64");
    assert_eq!(
        c.symbols("util.gx"),
        vec![
            ("bump".into(), Some("fn(x: i64) -> i64".into())),
            ("twice".into(), Some("fn(x: i64) -> i64".into())),
        ]
    );

    // Fixing the error transitions to a clean check, which then survives a later
    // syntax error.
    c.edit("main.gx", "mod util;\nlet a = util::bump(1);\nlet b: i64 = a;\nb\n");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    hover_is(&mut c, "let |b:", "b: i64");
    c.edit(
        "main.gx",
        "mod util;\nlet a = util::bump(1);\nlet b: i64 = a;\nlet broken = (;\n",
    );
    assert_eq!(c.files_with_diagnostics(), ["main.gx"]);
    hover_is(&mut c, "let |b:", "b: i64");

    // A standing build-phase error (unbound name) also retains everything built
    // before it.
    const BROKEN_BUILD: &str =
        "mod util;\nlet a = util::bump(1);\nlet b = missing_name;\na\n";
    let mut c2 = Client::start(&[("main.gx", BROKEN_BUILD), ("util.gx", UTIL_SRC)]);
    c2.open("main.gx");
    c2.open("util.gx");
    assert_eq!(c2.files_with_diagnostics(), ["main.gx"]);
    assert_eq!(
        c2.definition("main.gx", "util::|bump(1)"),
        Some(c2.site("util.gx", "let |bump ="))
    );
    assert_eq!(c2.definition("main.gx", "mod |util;"), Some(("util.gx".into(), 0, 0)));
}

/// Forked `Ide` sinks during parallel static-module `typecheck0` retain read-only
/// visibility into parent `Ide::lowered` entries (t-misc-01).
#[test]
fn parallel_static_modules_keep_lowered_seq_queries() {
    const A_SRC: &str = "\
let x = 1;
let y = seq let t = x {
    let f = |z: i64| t + x + z;
    f(2)
}
";
    let mut c = Client::start(&[
        ("main.gx", "mod a;\nmod b;\n(a::y, b::w)\n"),
        ("a.gxi", "val y: i64\n"),
        ("a.gx", A_SRC),
        ("b.gxi", "val w: i64\n"),
        ("b.gx", "let w = 2\n"),
    ]);
    c.open("main.gx");
    c.open("a.gx");
    assert_eq!(c.files_with_diagnostics(), Vec::<String>::new());
    let hover = c.hover("a.gx", "|t + x + z");
    assert_eq!(
        hover.as_deref().and_then(|h| h.lines().nth(1)),
        Some("t: i64"),
        "hover on lowered seq trigger inside lambda: {hover:?}"
    );
    assert_eq!(
        c.definition("a.gx", "|t + x + z"),
        Some(c.site("a.gx", "seq let |t = x"))
    );
    let refs = c.references("a.gx", "seq let |t = x");
    assert_eq!(refs.len(), 2, "expected decl + lambda use for t: {refs:?}");
}
