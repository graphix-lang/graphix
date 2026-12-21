use super::*;
use arcstr::literal;
use graphix_package_core::run;

fn nested_command(depth: usize) -> Value {
    let mk = |subs: ValArray| {
        rep::structure([
            (literal!("about"), Value::Null),
            (literal!("args"), Value::Array(ValArray::from([]))),
            (literal!("name"), Value::String(literal!("c"))),
            (literal!("subcommands"), Value::Array(subs)),
            (literal!("version"), Value::Null),
        ])
    };
    let mut cur = mk(ValArray::from([]));
    for _ in 0..depth {
        cur = mk(ValArray::from([cur]));
    }
    cur
}

#[test]
fn subcommand_depth_bound() {
    assert!(check_subcommand_depth(&nested_command(MAX_SUBCOMMAND_DEPTH)).is_ok());
    assert!(check_subcommand_depth(&nested_command(MAX_SUBCOMMAND_DEPTH + 1)).is_err());
    // Deeply nested specs fail cleanly without stack overflow.
    assert!(check_subcommand_depth(&nested_command(10_000)).is_err());
}

run!(
    parse_bottoms_when_spec_goes_bottom,
    r#"{
        let mut n = 0;
        n <- select n { 0 => 1, 1 => 2, _ => never() };
        let c = select n { 0 => args::command(#name: "t", []), _ => never() };
        let r = args::parse(c);
        let mut hits = 0;
        hits <- (n, is_err(r)) ~ hits + 1;
        select n { 2 => hits, _ => never() }
    }"#,
    graphix_package_core::testing::is(Value::I64(1))
);
