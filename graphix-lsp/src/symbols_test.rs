use super::*;
use graphix_types::expr::{Origin, Source, parser};

#[test]
fn destructured_top_level_lets_yield_variable_symbols_at_each_name() {
    let src = "\
let (lo, hi) = (1, 2);
let { x, y } = { x: 3, y: 4 };
let [head, tail..] = [1, 2, 3];
let all@ (a, b) = (5, 6);
let f = |n| n + 1;
";
    let ori = Origin::new(None, Source::File(PathBuf::from("test.gx")), src.into());
    let exprs = parser::parse(ori).unwrap();
    let syms = of_exprs(&exprs);
    let got: Vec<(&str, SymbolKind, i32, i32)> =
        syms.iter().map(|s| (s.name.as_str(), s.kind, s.at.line, s.at.column)).collect();
    assert_eq!(
        got,
        vec![
            ("lo", SymbolKind::VARIABLE, 1, 6),
            ("hi", SymbolKind::VARIABLE, 1, 10),
            ("x", SymbolKind::VARIABLE, 2, 7),
            ("y", SymbolKind::VARIABLE, 2, 10),
            ("tail", SymbolKind::VARIABLE, 3, 12),
            ("head", SymbolKind::VARIABLE, 3, 6),
            ("all", SymbolKind::VARIABLE, 4, 5),
            ("a", SymbolKind::VARIABLE, 4, 11),
            ("b", SymbolKind::VARIABLE, 4, 14),
            ("f", SymbolKind::FUNCTION, 5, 5),
        ]
    );
}
