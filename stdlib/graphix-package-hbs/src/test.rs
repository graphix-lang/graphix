use super::*;

/// Whether handlebars' build of `text` nests within `max`, `None` where
/// it does not compile.
fn built_within(text: &str, max: usize) -> Option<bool> {
    let t = Template::compile_with_name(text, "t".to_owned()).ok()?;
    Some(nests_within(&t.elements, max))
}

/// The scan refuses only what the built template refuses.
fn agrees(text: &str, max: usize) {
    if surely_deeper(text, max) {
        assert_eq!(built_within(text, max), Some(false), "max {max}: {text}");
    }
}

#[test]
fn nested_blocks_and_chains_are_counted_exactly() {
    let nest = |k: usize| format!("{}x{}", "{{#if a}}".repeat(k), "{{/if}}".repeat(k));
    let chain =
        |k: usize| format!("{{{{#if a}}}}x{}{{{{/if}}}}", "{{else if a}}y".repeat(k));
    let sub =
        |k: usize| format!("{{{{x {}a{}}}}}", "(lookup ".repeat(k), " \"b\")".repeat(k));
    for k in 0..8 {
        for max in 0..6 {
            for text in [nest(k), chain(k), sub(k)] {
                let refused = built_within(&text, max) == Some(false);
                assert_eq!(surely_deeper(&text, max), refused, "max {max}: {text}");
            }
        }
    }
    assert!(!surely_deeper(&nest(64), MAX_BLOCK_DEPTH));
    assert!(surely_deeper(&nest(65), MAX_BLOCK_DEPTH));
    assert!(surely_deeper(&nest(5000), MAX_BLOCK_DEPTH));
}

#[test]
fn what_the_grammar_reads_as_text_counts_no_level() {
    let three = "{{#if a}}{{#if a}}{{#if a}}";
    for text in [
        format!("{{{{!-- {three} --}}}}x"),
        format!("{{{{! {three} }}}}x"),
        format!("{{{{lookup this \"{three}\"}}}}"),
        format!("{{{{lookup this '{three}'}}}}"),
        format!("{{{{x.[{three}]}}}}"),
        format!("\\{three}x"),
        "\\{{{{#if a}}\\{{{{#if a}}\\{{{{#if a}}x".to_owned(),
        "{{#if a}}{{else}}{{else}}x{{/if}}".to_owned(),
        "{{#if a}}{{^}}x{{/if}}".to_owned(),
    ] {
        assert!(!surely_deeper(&text, 2), "{text}");
        agrees(&text, 2);
    }
}

/// Raw blocks and triple-stash tags are tracked by `surely_deeper`, and
/// an unrecognized construct the scan leaves to `compile` is refused
/// cleanly without stack overflow.
#[test]
fn a_deep_text_the_scan_leaves_is_refused_by_the_compile() {
    let k = 5000;
    let raw_deep = format!(
        "{{{{{{{{raw}}}}}}}}{{{{{{{{/raw}}}}}}}}{}x{}",
        "{{#if a}}".repeat(k),
        "{{/if}}".repeat(k)
    );
    assert!(surely_deeper(&raw_deep, MAX_BLOCK_DEPTH));
    let triple_deep =
        format!("{{{{{{x}}}}}}{}x{}", "{{#if a}}".repeat(k), "{{/if}}".repeat(k));
    assert!(surely_deeper(&triple_deep, MAX_BLOCK_DEPTH));

    // A quoted path key (`{{x.["a"]}}`) triggers the conservative fallback in
    // `surely_deeper`, leaving depth 80 to `compile` / `nests_within`.
    let fallback =
        format!("{{{{x.[\"a\"]}}}}{}x{}", "{{#if a}}".repeat(80), "{{/if}}".repeat(80));
    assert!(!surely_deeper(&fallback, MAX_BLOCK_DEPTH));
    let refused = compile("t", &fallback).err();
    assert!(
        refused.as_deref().is_some_and(|e| e.contains("nest more than 64 deep")),
        "{refused:?}"
    );
}

#[test]
fn two_million_literal_parens_renders_without_stack_oom() {
    let text = "(".repeat(2_000_000);
    assert_eq!(tag_parser_nesting(&text), Ok(0));
    let t = compile("t", &text).expect("plain literal text must compile");
    let mut hbs = Handlebars::new();
    hbs.register_template("t", t);
    let out = hbs.render("t", &serde_json::json!({})).expect("render");
    assert_eq!(out.len(), 2_000_000);
}

#[test]
fn unclosed_tag_excessive_nesting_returns_hbs_error() {
    for bad in [
        format!("{{{{{}", "(".repeat(2000)),
        "{".repeat(2_000_000),
        "{{#if a}}".repeat(600),
    ] {
        let err = compile("t", &bad).unwrap_err();
        assert!(err.contains("nest more than 64 deep"), "unexpected err: {err}");
    }
}

/// A balanced template of `depth` levels at most, from the pieces the
/// scan reads, drawn by `next`.
fn template(next: &mut impl FnMut(usize) -> usize, depth: usize, out: &mut String) {
    for _ in 0..next(4) {
        match next(if depth == 0 { 13 } else { 17 }) {
            0 => out.push('x'),
            1 => out.push_str(" \n"),
            2 => out.push_str("{{x}}"),
            3 => {
                let k = next(4);
                out.push_str(&format!(
                    "{{{{~x {}a{}~}}}}",
                    "(lookup ".repeat(k),
                    " \"b\")".repeat(k)
                ))
            }
            4 => out.push_str("{{!-- {{#if a}}{{/if}} }} --}}"),
            5 => out.push_str("{{! {{#if a}} }}"),
            6 => out.push_str("{{lookup this \"}}{{#if a}}\" 'x}}'}}"),
            7 => out.push_str("{{x.[}}{{#if a}}]}}"),
            8 => out.push_str("\\{{#if a}}"),
            9 => out.push_str("\\\\{{x}}"),
            10 => out.push_str("{{{x}}}"),
            11 => {
                let k = next(3);
                out.push_str(&format!(
                    "{{{{~{{x {}a{}}}~}}}}",
                    "(lookup ".repeat(k),
                    " \"b\")".repeat(k)
                ))
            }
            12 => out.push_str("{{{{raw}}}}a \\{{{{raw}}}} b{{{{/raw}}}}"),
            13 | 14 => {
                out.push_str("{{~#if a}}");
                template(next, depth - 1, out);
                for _ in 0..next(3) {
                    out.push_str("{{else if b~}}");
                    template(next, depth - 1, out);
                }
                if next(2) == 0 {
                    out.push_str("{{else}}");
                    template(next, depth - 1, out);
                }
                out.push_str("{{/if}}");
            }
            15 => {
                out.push_str("{{#> p}}");
                template(next, depth - 1, out);
                out.push_str("{{/p}}");
            }
            _ => {
                out.push_str("{{#*inline \"q\"}}");
                template(next, depth - 1, out);
                out.push_str("{{/inline}}");
            }
        }
    }
}

#[test]
fn generated_templates_are_refused_only_where_the_build_is() {
    let mut state: u64 = 0x9e3779b97f4a7c15;
    let mut next = |n: usize| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        (state % n as u64) as usize
    };
    let (mut refused, mut compiled) = (0, 0);
    for _ in 0..2000 {
        let mut text = String::new();
        template(&mut next, 5, &mut text);
        if built_within(&text, 0).is_none() {
            continue;
        }
        compiled += 1;
        for max in 0..5 {
            agrees(&text, max);
            refused += surely_deeper(&text, max) as usize;
        }
    }
    assert!(compiled > 1500 && refused > 1000, "{compiled} compiled, {refused} refused");
}

graphix_package_core::run!(
    partial_named_main_renders_without_collision,
    r#"hbs::render(#partials: {main: "from-main-{{x}}"}, "<{{> main}}>", {x: 42})$"#,
    graphix_package_core::testing::is(Value::String(arcstr::literal!("<from-main-42>")));
    graphix_package_core::testing::FuseExpect::None
);

graphix_package_core::run!(
    reentrant_render_in_cast_hook_does_not_panic,
    r#"{
        type P = Abstract<{p: string}>;
        impl Cast for P {
            let to_value = |x| {
                let s = hbs::render("{{a}}", {a: x.0.p})$;
                {p: s}
            }
        };
        hbs::render(#partials: P({p: "inner"}), "<{{> p}}>", {a: 1})$
    }"#,
    graphix_package_core::testing::is(Value::String(arcstr::literal!("<inner>")));
    graphix_package_core::testing::FuseExpect::None
);

graphix_package_core::run!(
    reentrant_render_in_eq_hash_hook_does_not_panic,
    r#"{
        type W = Abstract<i64>;
        impl Cast for W {};
        impl Eq for W {
            let eq = |a, b| a.0 == b.0;
            let hash = |w| hbs::render("inner", {a: w.0})
        };
        let warm = hbs::render("warm", {a: 1})$;
        let r = hbs::render(#partials: {p: warm ~ W(1)}, "outer", {a: 1});
        (warm, is_err(r))
    }"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::Array(a)) if matches!(&a[..], [Value::String(s), Value::Bool(true)] if &**s == "warm")
    );
    graphix_package_core::testing::FuseExpect::Jit
);
