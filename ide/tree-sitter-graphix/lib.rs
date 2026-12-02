use tree_sitter_language::LanguageFn;

unsafe extern "C" {
    fn tree_sitter_graphix() -> *const ();
}

pub const LANGUAGE: LanguageFn = unsafe { LanguageFn::from_raw(tree_sitter_graphix) };

#[cfg(test)]
mod tests {
    use super::LANGUAGE;

    fn sexp(src: &str) -> String {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&LANGUAGE.into()).expect("load graphix grammar");
        let tree = parser.parse(src, None).expect("parse");
        assert!(
            !tree.root_node().has_error(),
            "unexpected parse error for `{src}`: {}",
            tree.root_node().to_sexp()
        );
        tree.root_node().to_sexp()
    }

    #[test]
    fn postfix_binds_to_primary_only() {
        assert_eq!(
            sexp("k ~ x$ + 1"),
            "(source_file (binary_expression (reference (module_path (identifier))) (binary_expression (or_never (reference (module_path (identifier)))) (literal (number)))))"
        );
        assert_eq!(
            sexp("a + b? * c"),
            "(source_file (binary_expression (reference (module_path (identifier))) (binary_expression (qop (reference (module_path (identifier)))) (reference (module_path (identifier))))))"
        );
        assert_eq!(
            sexp("a && b$ == c"),
            "(source_file (binary_expression (reference (module_path (identifier))) (binary_expression (or_never (reference (module_path (identifier)))) (reference (module_path (identifier))))))"
        );
    }
}
