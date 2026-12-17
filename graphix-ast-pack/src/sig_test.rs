use super::*;
use arcstr::ArcStr;
use graphix_types::expr::{Origin, Source, parser};

fn origin(file: &str, src: &str) -> Origin {
    Origin::new(None, Source::Vfs(ArcStr::from(file)), ArcStr::from(src))
}

fn sigs(modules: &[&str]) -> Result<String> {
    let parse = |(i, src): (usize, &&str)| {
        let file = format!("m{i}.gx");
        Ok((parser::parse(origin(&file, src))?, file))
    };
    let parsed = modules.iter().enumerate().map(parse).collect::<Result<Vec<_>>>()?;
    let mut traits = Traits::default();
    parsed.iter().for_each(|(exprs, _)| traits.add(exprs));
    let mut sigs = Sigs::default();
    for (exprs, file) in &parsed {
        sigs.add(file, exprs, &traits)?
    }
    Ok(sigs.write())
}

fn has(out: &str, lines: &[&str]) {
    for l in lines {
        assert!(out.contains(l), "no `{l}` in\n{out}")
    }
}

#[test]
fn parameters_are_fields_in_call_order() -> Result<()> {
    let out =
        sigs(&["let f = |#n: i64, #pat: string, s: [string, null]| -> bool 'p_f;"])?;
    has(
        &out,
        &[
            "pub mod p_f {",
            "pub const NAME: &str = \"p_f\";",
            "[n, pat, s] => Args { n, pat, s },",
            "arg::arity(NAME, 3, false, given)",
            "pub const pat: usize = 1;",
            "pub type n = ::graphix_package::__private::graphix_compiler::arg::kind::I64;",
            "kind::Nullable<::graphix_package::__private::graphix_compiler::arg::kind::String>;",
            "pub type Ret = ::graphix_package::__private::graphix_compiler::arg::kind::Bool;",
        ],
    );
    Ok(())
}

#[test]
fn the_variadic_is_the_rest() -> Result<()> {
    let out = sigs(&[
        "let join = |#sep: string, @args: string| -> string 'p_join;",
        "let all = |@args: Any| -> bool 'p_all;",
    ])?;
    has(
        &out,
        &[
            "pub args: &'a [T],",
            "pub sep: &'a mut T,",
            "[sep, args @ ..] => Args { sep, args },",
            "arg::arity(NAME, 1, true, given)",
            "Args { args: from }",
            "pub const args: usize = usize::MAX;",
        ],
    );
    Ok(())
}

#[test]
fn no_parameter_is_a_unit() -> Result<()> {
    has(
        &sigs(&["let now = || -> datetime 'p_now;"])?,
        &["pub struct Args;", "[] => Args,"],
    );
    Ok(())
}

#[test]
fn a_name_rust_reserves_is_raw() -> Result<()> {
    let out = sigs(&["let f = |#loop: i64, _: Any, x| -> i64 'p_f;"])?;
    has(&out, &["pub r#loop: T,", "pub _1: T,", "arg::kind::Any;"]);
    Ok(())
}

#[test]
fn two_bindings_of_a_builtin_agree() -> Result<()> {
    let out =
        sigs(&["let f = |a, b| 'p_f;", "let g = |a: i64, b: string| -> bool 'p_f;"])?;
    has(
        &out,
        &[
            "pub type a = ::graphix_package::__private::graphix_compiler::arg::kind::I64;",
            "pub type Ret = ::graphix_package::__private::graphix_compiler::arg::kind::Bool;",
        ],
    );
    let e = sigs(&["let f = |a, b| 'p_f;", "let g = |b, a| 'p_f;"]).unwrap_err();
    assert!(
        format!("{e:#}")
            .contains("bound with different parameters at m0.gx:1 and at m1.gx:1")
    );
    Ok(())
}

const KIND: &str = "::graphix_package::__private::graphix_compiler::arg::kind";

// A type one binding writes decides where another writes none; where
// one writes a type of any kind, no one kind reads both.
#[test]
fn a_written_any_is_any_for_every_binding() -> Result<()> {
    let out = sigs(&[
        "let f = |a: Any, b: i64| -> bool 'p_f;",
        "let g = |a: i64, b: string| -> bool 'p_f;",
    ])?;
    has(
        &out,
        &[
            &format!("pub type a = {KIND}::Any;"),
            &format!("pub type b = {KIND}::Any;"),
            "arg::Kind::Value(::graphix_package::__private::graphix_compiler::arg::ValKind::Any), ::graphix_package::__private::graphix_compiler::arg::Kind::Value(::graphix_package::__private::graphix_compiler::arg::ValKind::Any)],",
            "ret: ::graphix_package::__private::graphix_compiler::arg::Kind::Value(::graphix_package::__private::graphix_compiler::arg::ValKind::One(\"Bool\")),",
        ],
    );
    Ok(())
}

#[test]
fn result_and_null_kinds_are_emitted() -> Result<()> {
    let out = sigs(&[
        "let a = |x: Option<string>| -> Result<u64, `E(string)> 'p_a;",
        "let b = |x: null| -> Result<null, `E> 'p_b;",
        "let c = |x: i64| -> [i64, Error<`E>] 'p_c;",
    ])?;
    has(
        &out,
        &[
            &format!("pub type x = {KIND}::Nullable<{KIND}::String>;"),
            &format!("pub type Ret = {KIND}::Result<{KIND}::U64>;"),
            &format!("pub type x = {KIND}::Null;"),
            &format!("pub type Ret = {KIND}::Result<{KIND}::Null>;"),
            &format!("pub type Ret = {KIND}::Result<{KIND}::I64>;"),
        ],
    );
    Ok(())
}

const SEEK: &str = "trait Seek { val seek: fn(self, pos: u64) -> [u64, null]; };";

// An implementation's method takes its trait's types, `self` its
// target.
#[test]
fn an_impl_method_takes_its_traits_types() -> Result<()> {
    let one = format!("{SEEK} impl Seek for string {{ let seek = |s, pos| 'p_seek }};");
    let out = sigs(&[&one])?;
    has(
        &out,
        &[
            &format!("pub type s = {KIND}::String;"),
            &format!("pub type pos = {KIND}::U64;"),
            &format!("pub type Ret = {KIND}::Nullable<{KIND}::U64>;"),
        ],
    );
    let two = format!("{one} impl Seek for i64 {{ let seek = |s, pos| 'p_seek }};");
    let out = sigs(&[&two])?;
    has(
        &out,
        &[&format!("pub type s = {KIND}::Any;"), &format!("pub type pos = {KIND}::U64;")],
    );
    Ok(())
}

// A trait the package does not declare, or declares twice, gives its
// implementations no types: the binding's own are all there is.
#[test]
fn an_impl_of_a_trait_not_known_keeps_what_it_writes() -> Result<()> {
    let bound = "impl Seek for string { let seek = |s, pos: i64| 'p_seek };";
    let unknown = sigs(&[bound])?;
    let twice = sigs(&[SEEK, &format!("{SEEK} {bound}")])?;
    for out in [unknown, twice] {
        has(
            &out,
            &[
                &format!("pub type s = {KIND}::Any;"),
                &format!("pub type pos = {KIND}::I64;"),
            ],
        )
    }
    Ok(())
}

// A default body is its method's.
#[test]
fn a_default_body_takes_its_methods_types() -> Result<()> {
    let src = "trait Seek { val seek: fn(self, pos: u64) -> u64 = |s, pos| 'p_seek; };";
    let sig = parser::parse_sig(origin("m.gxi", src))?;
    let mut traits = Traits::default();
    traits.add_interface(&sig);
    let mut sigs = Sigs::default();
    sigs.add_interface("m.gxi", &sig, &traits)?;
    has(
        &sigs.write(),
        &[
            &format!("pub type s = {KIND}::Any;"),
            &format!("pub type pos = {KIND}::U64;"),
            &format!("pub type Ret = {KIND}::U64;"),
        ],
    );
    Ok(())
}
