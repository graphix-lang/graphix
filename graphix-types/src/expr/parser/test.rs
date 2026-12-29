use super::*;
use crate::{
    TypArc, TypSlice,
    expr::{
        ApplyExpr, Arg, ArgKind, BinOp, BindExpr, BindKind, ConnectKind, Doc, ExprKind,
        LambdaBody, LambdaExpr, ModuleKind, SelectExpr, SigKind, StructExpr,
        StructurePattern, TypeDefBody, UseItem, WrittenAt, print::PrettyDisplay,
    },
    typ::{DefaultType, FnArgKind, FnArgType, Mutability, Type, TypeRef},
};
use arcstr::literal;
use netidx_value::Typ;

fn refx(name: &str) -> Expr {
    ExprKind::Ref { name: ModPath::from_iter(name.split("::")) }.to_expr_nopos()
}

fn int(n: i64) -> Expr {
    ExprKind::Constant(Value::I64(n)).to_expr_nopos()
}

/// `function(args..)`, every argument positional.
fn call(function: Expr, args: impl IntoIterator<Item = Expr>) -> Expr {
    let args = Arc::from_iter(args.into_iter().map(|a| (None, a)));
    ExprKind::Apply(ApplyExpr { args, function: Arc::new(function) }).to_expr_nopos()
}

fn tref(name: &str) -> Type {
    Type::Ref(TypArc::new(TypeRef::synthetic(
        ModPath::root(),
        [name].into(),
        TypSlice::from_iter([]),
    )))
}

fn parse_doc(s: &str) -> anyhow::Result<Doc> {
    parse_all(s, text_origin(s), false, false, doc_comment)
}

fn parse_structure_pattern(s: &str) -> anyhow::Result<StructurePattern> {
    parse_all(s, text_origin(s), false, false, patternexp::structure_pattern)
}

#[test]
fn escaped_string() {
    let p = Value::String(literal!(r#"/foo bar baz/"zam"/)_ xyz+ "#));
    let s = r#"load("/foo bar baz/\"zam\"/)_ xyz+ ")"#;
    assert_eq!(
        call(refx("load"), [ExprKind::Constant(p).to_expr_nopos()]),
        parse_one(s).unwrap()
    );
}

#[test]
fn raw_string() {
    // No escapes: everything passes through verbatim.
    let cases: &[(&str, &str)] = &[
        (r####"r"[]asd[[][]askj""####, "[]asd[[][]askj"),
        (r####"r"no hashes""####, "no hashes"),
        (r####"r#"has "quotes" and \back\"#"####, r#"has "quotes" and \back\"#),
        (r####"r##"contains "# inside"##"####, r##"contains "# inside"##),
        ("r#\"multi\nline\"#", "multi\nline"),
        (r####"r#"ends with quote""#"####, r#"ends with quote""#),
        (r####"r#"\'"#"####, r"\'"),
    ];
    for (src, want) in cases {
        let p = Value::String((*want).into());
        assert_eq!(
            ExprKind::Constant(p).to_expr_nopos(),
            parse_one(src).unwrap(),
            "case: {src}"
        );
    }
    // A quote followed by more hashes than the opener is an error.
    assert!(parse_one(r####"r#"x"##"####).is_err());
    assert!(parse_one("r'old form'").is_err());
}

#[test]
fn triple_string() {
    // Template form: brackets are content, the splice is `\[expr]`, bare
    // `"` is legal, one newline after the opener is stripped.
    let cases: &[(&str, &str)] = &[
        ("\"\"\"say \"hi\" and 'hi'\"\"\"", "say \"hi\" and 'hi'"),
        ("\"\"\"\nfirst\nsecond\"\"\"", "first\nsecond"),
        ("\"\"\"\\nreal leading newline\"\"\"", "\nreal leading newline"),
        ("\"\"\"\"\"\"", ""),
        ("\"\"\"a \"\" b \\\"\"\" c\"\"\"", "a \"\" b \"\"\" c"),
        ("\"\"\"keys: [a]pprove [x] done\"\"\"", "keys: [a]pprove [x] done"),
        ("\"\"\"lit \\\\[nope] end\"\"\"", "lit \\[nope] end"),
    ];
    for (src, want) in cases {
        let p = Value::String((*want).into());
        assert_eq!(
            ExprKind::Constant(p).to_expr_nopos(),
            parse_one(src).unwrap(),
            "case: {src}"
        );
    }
    let e = parse_one("\"\"\"v = \\[x]\"\"\"").unwrap();
    assert!(matches!(&e.kind, ExprKind::StringInterpolate { .. }), "{e:?}");
    let e = parse_one("\"\"\"v = [x]\"\"\"").unwrap();
    assert!(
        matches!(&e.kind, ExprKind::Constant(Value::String(s)) if &**s == "v = [x]"),
        "{e:?}"
    );
    assert!(parse_one("\"\"\"x\"\"\"\"").is_err());
    assert!(parse_one("\"\"\"a \\] b\"\"\"").is_err());
}

// A CRLF line ending reads as LF in every string form, so a program
// computes the same values from either checkout.
#[test]
fn crlf_reads_as_lf() {
    for src in [
        "\"\"\"\nab\ncd\"\"\"",
        "\"ab\ncd\"",
        "r#\"ab\ncd\"#",
        "{\n  let x = \"ab\ncd\";\n  x\n}",
    ] {
        let crlf = src.replace('\n', "\r\n");
        assert_eq!(parse_one(src).unwrap(), parse_one(&crlf).unwrap(), "case: {src:?}");
    }
    let e = parse_one("\"\"\"\r\nab\r\ncd\"\"\"").unwrap();
    assert!(
        matches!(&e.kind, ExprKind::Constant(Value::String(s)) if &**s == "ab\ncd"),
        "{e:?}"
    );
}

// A lone "\r" ends a line, as it does for an editor: positions, a parse
// failure's line and its snippet, and the end of a `#!` line count it.
#[test]
fn a_lone_carriage_return_ends_a_line() {
    let exprs = parse(Origin::unspecified("let x = 1;\r  let y = x;\r\ny")).unwrap();
    let at: Vec<_> = exprs.iter().map(|e| (e.pos.line, e.pos.column)).collect();
    assert_eq!(at, [(1, 1), (2, 3), (3, 1)]);
    let msg = parse_program("let x = 1;\rlet y = x +;\ry");
    assert!(msg.contains("line: 2, column: 12"), "{msg}");
    assert!(msg.contains("    let y = x +;\n"), "{msg}");
    let msg = parse_program("let x = 1;\r// c\rlet y = (2");
    assert!(msg.contains("line: 3, column: 9"), "{msg}");
    let text = ArcStr::from("#!/usr/bin/env graphix\rlet x = 1;\rx");
    let exprs = parse(Origin::unspecified(&without_shebang(&text))).unwrap();
    assert_eq!(exprs.len(), 2);
    assert_eq!((exprs[1].pos.line, exprs[1].pos.column), (3, 1));
}

// A lone "\r" before a CRLF is two line endings, as an editor counts them.
#[test]
fn a_lone_carriage_return_before_a_crlf_ends_a_line() {
    let exprs =
        parse(Origin::unspecified("let x = 1;\r\r\n  let y = x;\r\r\ny")).unwrap();
    let at: Vec<_> = exprs.iter().map(|e| (e.pos.line, e.pos.column)).collect();
    assert_eq!(at, [(1, 1), (3, 3), (5, 1)]);
    let msg = parse_program("let x = 1;\r\r\nlet y = ;\r\nx");
    assert!(msg.contains("line: 3, column: 9"), "{msg}");
    assert!(msg.contains("\n    let y = ;\n            ^"), "{msg}");
    let msg = parse_program("let x = 1;\r\r\nlet y = (2");
    assert!(msg.contains("note: at line: 3, column: 9"), "{msg}");
}

// A value literal that fails inside says what its parser expected there,
// or why it refused what it read, as a graphix string does.
#[test]
fn a_value_literal_failure_says_what_was_expected() {
    for (src, said) in [
        (
            "let a = error:\"\\q\";\na",
            "line: 1, column: 17\nUnexpected `q`\n\
             Expected `n`, `r`, `t`, `0`, `u{`, `\\` or `\"`\n",
        ),
        (
            "let a = error:\"\\u{4g}\";\na",
            "line: 1, column: 20\nUnexpected `g`\nExpected a hex digit or `}`\n",
        ),
        (
            "let a = error:\"\\u{d800}\";\na",
            "line: 1, column: 24\ninvalid unicode escape: a surrogate, not a character\n",
        ),
        (
            "let a = error:\"\\u{110000}\";\na",
            "line: 1, column: 26\ninvalid unicode escape: past 10FFFF, the last character\n",
        ),
        (
            "let a = x{\"\\q\"};\na",
            "line: 1, column: 13\nUnexpected `q`\n\
             Expected `n`, `r`, `t`, `0`, `\"`, `\\`, `[` or `]`\n",
        ),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(&format!("Parse error at {said}")), "{src}: {msg}");
    }
}

// An integer literal out of its type's range is told by its note, whether or
// not spaces sit around its `:`.
#[test]
fn an_out_of_range_integer_literal_names_its_range() {
    for (src, line, col) in [
        ("let a = u8:256;\na", 1, 15),
        ("let a = u8: 256;\na", 1, 16),
        ("let a = u8:\n256;\na", 2, 4),
    ] {
        let msg = parse_program(src);
        let head = format!(
            "Parse error at line: {line}, column: {col}\n\
             the parser could not continue past this point\n"
        );
        assert!(msg.contains(&head), "{src}: {msg}");
        assert!(
            msg.contains("note: at line: 1, column: 9: `256` is out of the range of u8"),
            "{src}: {msg}"
        );
    }
    let msg = parse_program("let s = [1, u8:300]");
    assert!(msg.contains("note: at line: 1, column: 13: `300` is out"), "{msg}");
}

// A value literal's failure is said only where no other reading of the
// text failed at its point: a struct's first field named like a literal's
// prefix is a field there, so the report says what the struct expected and
// never the literal's error.
#[test]
fn a_value_literal_failure_is_said_only_where_it_alone_failed() {
    let unclosed = |line, col| {
        format!("note: at line: {line}, column: {col}: this `{{` is not closed")
    };
    for (src, note) in [
        ("let s = {duration: 5", Some(unclosed(1, 9))),
        ("let s = {bytes: 1)", None),
        ("let n = 3;\nlet s = {bytes: n", Some(unclosed(2, 9))),
        ("let s = {f64: 1)", None),
        ("let duration = 5;\nlet y = { a: duration", Some(unclosed(2, 9))),
        ("let s = {u8:\n300", Some(unclosed(1, 9))),
        ("let s = {u8: 300", Some(unclosed(1, 9))),
        ("let s = {u8: 300)", None),
        ("let s = {u8:300", Some(unclosed(1, 9))),
        ("let s = {u8:300)", None),
    ] {
        let msg = parse_program(src);
        let body = msg.split_once('\n').map(|(_, b)| b).unwrap_or("");
        assert!(body.starts_with("Unexpected "), "{src}: {msg}");
        assert!(!msg.contains("out of the range"), "{src}: {msg}");
        assert!(!msg.contains("invalid unsigned integer"), "{src}: {msg}");
        assert!(!msg.contains("base64"), "{src}: {msg}");
        match note {
            Some(note) => assert!(msg.contains(&note), "{src}: {msg}"),
            None => assert!(!msg.contains("note:"), "{src}: {msg}"),
        }
    }
}

// A value literal read in a pattern or as a tuple index says what its
// parser expected where the expression's literal does.
#[test]
fn a_value_literal_failure_is_said_in_a_pattern_and_an_index() {
    for (src, said) in [
        (
            "let x = 1;\nlet a = select x { error:\"\\q\" => 1, _ => 0 };",
            "line: 2, column: 28\nUnexpected `q`\n\
             Expected `n`, `r`, `t`, `0`, `u{`, `\\` or `\"`\n",
        ),
        (
            "let x = 1;\nlet a = select x { `A(error:\"\\u{d800}\") => 1, _ => 0 };",
            "line: 2, column: 38\ninvalid unicode escape: a surrogate, not a character\n",
        ),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(&format!("Parse error at {said}")), "{src}: {msg}");
    }
    let msg = parse_program("let x = 1;\nlet a = x.99999999999999999999999;");
    assert!(msg.contains("Parse error at line: 2, column: 34\n"), "{msg}");
    let msg = parse_program("let x = 1;\nlet a = select x { u8:300 => 1, _ => 0 };");
    assert!(msg.contains("the parser could not continue past this point\n"), "{msg}");
    assert!(msg.contains("`300` is out of the range of u8"), "{msg}");
}

// A literal that fails having read no more than a word is a name: a
// reserved one is refused as one, and a tuple index that is no number
// leaves the `.` to what follows.
#[test]
fn a_word_short_of_a_literal_is_a_name() {
    let keyword = "can't use keyword as a function or variable name\n";
    for (src, at) in [
        ("let bytes = 1;", "line: 1, column: 5"),
        ("let x = 1;\nlet a = select x { bytes => 1, _ => 0 };", "line: 2, column: 20"),
        ("let bytes: i64 = 1;", "line: 1, column: 5"),
        ("let bytes: Array<u8> = [u8:1];", "line: 1, column: 5"),
        ("let f = |bytes: bytes| bytes;", "line: 1, column: 10"),
        ("let f = |bytes: i64| 1;", "line: 1, column: 10"),
        (
            "let x = 1;\nlet a = select x { bytes: n => 1, _ => 0 };",
            "line: 2, column: 20",
        ),
        (
            "let x = 1;\nlet a = select x { (bytes: n, 1) => 1, _ => 0 };",
            "line: 2, column: 21",
        ),
        (
            "let x = [1];\nlet a = select x { [bytes: n] => 1, _ => 0 };",
            "line: 2, column: 21",
        ),
        ("let x = (1, 2);\nlet (bytes: n, m) = x;", "line: 2, column: 6"),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(&format!("Parse error at {at}\n{keyword}")), "{src}: {msg}");
    }
    for (src, at) in [
        ("let x = (1, 2);\nlet a = x.", "line: 2, column: 10"),
        ("let x = (1, 2);\nlet a = x.0 + x.", "line: 2, column: 16"),
        ("let x = (1, 2);\nlet a = (x).", "line: 2, column: 12"),
        ("let a = 5..q", "line: 1, column: 10"),
        ("let x = (1, 2);\nlet a = x.-1;", "line: 2, column: 10"),
    ] {
        let msg = parse_program(src);
        assert!(
            msg.contains(&format!("Parse error at {at}\nUnexpected `.`\n")),
            "{src}: {msg}"
        );
    }
}

// A value literal prefix written as a struct literal's first field name is a
// field there, so the report gives the field expression's own error rather
// than the value literal's. Anywhere else, an array's, a tuple's or a call's
// item included, spaced or tight, the value literal's error is said.
#[test]
fn a_struct_field_name_is_no_literal() {
    for (src, col) in [
        ("let s = {datetime: \"\\u{41}\\q\", b: 1};", 22),
        ("let s = {error: \"\\u{41}\\u{d800}\"};", 19),
    ] {
        let msg = parse_program(src);
        let head = format!("Parse error at line: 1, column: {col}\nUnexpected `u`\n");
        assert!(msg.contains(&head), "{src}: {msg}");
    }
    let escapes = "Expected `n`, `r`, `t`, `0`, `u{`, `\\` or `\"`\n";
    for (src, said) in [
        ("let a = datetime: \"\\u{41}\\q\";", "Unexpected `q`\n"),
        ("let y = f(datetime:\"\\u{41}\\q\");", "Unexpected `q`\n"),
        ("let a = bytes: x;", "base64 decode failed\n"),
        ("let a = duration: 5;", "Expected `.` or `e`\n"),
        ("let x = 1;\nlet y = f(bytes: x);", "base64 decode failed\n"),
        ("let x = 1;\nlet y = f(1, bytes: x);", "base64 decode failed\n"),
        ("let y = f(duration: 5);", "Expected `.` or `e`\n"),
        ("let x = 1;\nlet y = [u8: x];", "Expected a digit\n"),
        ("let a = [u8: 300];", "`300` is out of the range of u8"),
        ("let a = [1, u8: 300];", "`300` is out of the range of u8"),
        ("let a = (u8: 300, 1);", "`300` is out of the range of u8"),
        ("let a = (error: \"\\q\", 1);", escapes),
        ("let y = f(error: \"\\q\");", escapes),
        ("let a = [duration: 5.xs];", "Expected a duration unit"),
        ("let a = [datetime: \"2020-13-01T00:00:00Z\"];", "invalid datetime"),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(said), "{src}: {msg}");
    }
    let msg = parse_program("let s = {datetime: \"\\q\"}");
    assert!(msg.contains("Expected `n`, `r`, `t`, `0`, `\"`, `\\`, `[` or `]`"), "{msg}");
    assert!(!msg.contains("u{"), "{msg}");
}

// A replay of a remembered parse leaves noted what reading it again
// would: its reason wins a tie with one noted at the same point since.
#[test]
fn a_replay_notes_its_reason_again() {
    use super::state::{Mode, State};
    let at = SourcePosition { line: 1, column: 3 };
    let mut g = State::new(Mode::Diag);
    let m = g.measure();
    g.note_reason(at, None, || "first".into());
    let effects = g.measured(m);
    g.note_reason(at, None, || "since".into());
    g.replay(&effects);
    let msg = g.report("abcd", at, None).msg;
    assert!(msg.contains("note: at line: 1, column: 3: first"), "{msg}");
}

// A string's splice prints on the string's line, so no comment stands
// inside one, at its top or deeper.
#[test]
fn a_splice_holds_no_comment() {
    for src in [
        "\"a [\n// c\nx] b\"",
        "\"a [select x {\n// c\n0 => 1, _ => 2}] b\"",
        "\"\"\"a \\[\n// c\nx] b\"\"\"",
    ] {
        assert!(parse_one(src).is_err(), "{src}");
    }
    let msg = format!("{:#}", parse_one("\"a [\n// c\nx] b\"").unwrap_err());
    assert!(msg.contains("a comment cannot stand inside a string's splice"), "{msg}");
    assert!(parse_one("\"a [x] b\"").is_ok());
}

// A lambda body and a `select` or `until` operand need no space before
// them, as a call's arguments need none.
#[test]
fn no_space_before_a_body_or_operand() {
    for (tight, spaced) in [
        ("|x|x + 1", "|x| x + 1"),
        ("|x|-x", "|x| -x"),
        ("|x||y|x + y", "|x| |y| x + y"),
        ("select(1) { _ => 2 }", "select (1) { _ => 2 }"),
        ("seq t { until(x); 1 }", "seq t { until (x); 1 }"),
    ] {
        assert_eq!(
            parse_one(tight).unwrap(),
            parse_one(spaced).unwrap(),
            "case: {tight}"
        );
    }
}

// A comment above an expression, at the end of a list item's line, or below
// a list's last item is captured into that expression's `dec`.

#[test]
fn comment_above_expr_captured() {
    let e = parse_one("// hello\n42").unwrap();
    let dec = e.dec.as_ref().expect("comment should attach to the expr below");
    assert_eq!(texts(&dec.comments), [literal!(" hello")]);
}

#[test]
fn comment_block_round_trips() {
    // comments print only as written, the formatter's mode
    crate::format_with_flags(crate::PrintFlag::AsWritten, || {
        let e = parse_one("// first\n// second\n42").unwrap();
        let e2 = parse_one(&e.to_string()).unwrap();
        let c = e2.dec.as_ref().expect("comments lost on round-trip");
        assert_eq!(texts(&c.comments), [literal!(" first"), literal!(" second")]);
    })
}

#[test]
fn comment_above_block_item() {
    let e = parse_one("{ let x = 1;\n// note\nx }").unwrap();
    match &e.kind {
        ExprKind::Block { exprs } => {
            let last = exprs.last().unwrap();
            assert_eq!(
                texts(&last.dec.as_ref().expect("comment lost").comments),
                [literal!(" note")],
            );
        }
        other => panic!("expected a do block, got {other:?}"),
    }
}

#[test]
fn interior_comment_is_error() {
    assert!(parse_one("1 +\n// nope\n2").is_err());
}

/// The decorations of `e`, or the empty ones.
fn dec_of(e: &Expr) -> Decorations {
    e.dec.as_deref().cloned().unwrap_or_default()
}

#[test]
fn comments_below_a_block_ride_its_last_statement() {
    for src in ["{ let x = 1; x\n// below\n}", "{ let x = 1; x;\n// below\n}"] {
        let e = parse_one(src).unwrap();
        let ExprKind::Block { exprs } = &e.kind else { panic!("{src}: not a block") };
        let last = exprs.last().unwrap();
        assert_eq!(texts(&dec_of(last).below), [literal!(" below")], "{src}");
    }
}

/// The text of each line of a comment list.
fn texts(lines: &[Comment]) -> Vec<ArcStr> {
    lines.iter().map(|c| c.text.clone()).collect()
}

/// Each line of a comment list, and whether a blank line stands above it.
fn spacing(lines: &[Comment]) -> Vec<(bool, ArcStr)> {
    lines.iter().map(|c| (c.spaced, c.text.clone())).collect()
}

// a run of blank lines between two comment lines rides the second as one;
// one before the first or after the last is not the list's
#[test]
fn a_blank_line_between_comment_lines_rides_the_next() {
    let want = [(false, literal!(" a")), (true, literal!(" b")), (false, literal!(" c"))];
    for src in [
        "\n// a\n\n  \n\n// b\n// c\n\n42",
        "// a\r\n\r\n// b\r\n// c\r\n42",
        "// a\r\r// b\r// c\r42",
        "// a\r\r\n// b\n// c\n42",
    ] {
        assert_eq!(spacing(&dec_of(&parse_one(src).unwrap()).comments), want, "{src:?}");
    }
    let e = parse_one("{ x; y\n\n// a\n\n// b\n// c\n\n}").unwrap();
    let ExprKind::Block { exprs } = &e.kind else { panic!("not a block") };
    assert_eq!(spacing(&dec_of(&exprs[1]).below), want);
    let e = parse_one("impl Show for Counter {\n// a\n\n// b\n// c\n}").unwrap();
    let ExprKind::Impl(i) = &e.kind else { panic!("not an impl") };
    assert_eq!(spacing(i.below.lines()), want);
}

fn comments_of(e: &Expr) -> Vec<ArcStr> {
    e.dec.as_ref().map(|d| texts(&d.comments)).unwrap_or_default()
}

fn arm_comments(e: &Expr) -> Vec<Vec<ArcStr>> {
    match &e.kind {
        ExprKind::Select(SelectExpr { arms, .. }) => {
            arms.iter().map(|(_, body)| comments_of(body)).collect()
        }
        other => panic!("expected a select, got {other:?}"),
    }
}

#[test]
fn comment_above_select_arm() {
    // comments print only as written, the formatter's mode
    crate::format_with_flags(crate::PrintFlag::AsWritten, || {
        // A comment above an arm's pattern belongs to the arm's body and
        // prints back above the pattern.
        let e = parse_one("select x {\n// zero\n0 => 1,\n// rest\n_ => 2\n}").unwrap();
        let want = vec![vec![literal!(" zero")], vec![literal!(" rest")]];
        assert_eq!(arm_comments(&e), want);
        assert_eq!(arm_comments(&parse_one(&e.to_string()).unwrap()), want);
        assert_eq!(arm_comments(&parse_one(&e.to_string_pretty(0)).unwrap()), want);
        let e =
            parse_one("select x {\n// zero\n0 => { 1; 2 },\n// rest\n_ => 3\n}").unwrap();
        assert_eq!(arm_comments(&parse_one(&e.to_string_pretty(0)).unwrap()), want);
    })
}

#[test]
fn comment_above_arm_and_after_arrow_keep_source_order() {
    let e = parse_one("select x {\n// arm\n_ =>\n// body\n1\n}").unwrap();
    assert_eq!(arm_comments(&e), vec![vec![literal!(" arm"), literal!(" body")]]);
}

#[test]
fn attr_above_select_arm() {
    let e = parse_one("select x {\n#[native]\n0 => 1,\n_ => 2\n}").unwrap();
    match &e.kind {
        ExprKind::Select(SelectExpr { arms, .. }) => {
            let dec = arms[0].1.dec.as_ref().expect("attribute lost");
            assert_eq!(&dec.attrs[0].name, &literal!("native"));
            assert!(arms[1].1.dec.is_none());
        }
        other => panic!("expected a select, got {other:?}"),
    }
}

#[test]
fn comments_below_the_last_arm_ride_its_body() {
    for src in ["select x { _ => 1\n// below\n}", "select x { _ => 1,\n// below\n}"] {
        let e = parse_one(src).unwrap();
        let ExprKind::Select(sel) = &e.kind else { panic!("{src}: not a select") };
        assert_eq!(texts(&dec_of(&sel.arms[0].1).below), [literal!(" below")], "{src}");
    }
}

fn method_comments(e: &Expr) -> Vec<Vec<ArcStr>> {
    match &e.kind {
        ExprKind::Impl(i) => i.methods.iter().map(comments_of).collect(),
        other => panic!("expected an impl, got {other:?}"),
    }
}

#[test]
fn comment_above_impl_method() {
    // comments print only as written, the formatter's mode
    crate::format_with_flags(crate::PrintFlag::AsWritten, || {
        let e = parse_one(
        "impl Show for Counter {\n// how it prints\nlet show = |c| \"c\";\n// twice\nlet twice = |c| \"cc\"\n}",
    )
    .unwrap();
        let want = vec![vec![literal!(" how it prints")], vec![literal!(" twice")]];
        assert_eq!(method_comments(&e), want);
        assert_eq!(method_comments(&parse_one(&e.to_string()).unwrap()), want);
        assert_eq!(method_comments(&parse_one(&e.to_string_pretty(0)).unwrap()), want);
    })
}

#[test]
fn a_comment_below_the_last_impl_method_rides_it_or_the_impl() {
    for src in [
        "impl Show for Counter { let show = |c| \"c\"\n// below\n}",
        "impl Show for Counter { let show = |c| \"c\";\n// below\n}",
    ] {
        let e = parse_one(src).unwrap();
        let ExprKind::Impl(i) = &e.kind else { panic!("{src}: not an impl") };
        assert_eq!(i.methods.len(), 1, "{src}");
        assert_eq!(texts(&dec_of(&i.methods[0]).below), [literal!(" below")], "{src}");
    }
    // with no method, the impl keeps it
    let e = parse_one("impl Show for Counter {\n// nothing\n}").unwrap();
    let ExprKind::Impl(i) = &e.kind else { panic!("not an impl") };
    assert!(i.methods.is_empty());
    assert_eq!(texts(i.below.lines()), [literal!(" nothing")]);
}

#[test]
fn impl_body_holds_only_methods() {
    assert!(parse_one("impl Show for Counter { 42 }").is_err());
    assert!(parse_one("impl Show for Counter { let (a, b) = (1, 2) }").is_err());
}

fn field_comments(e: &Expr) -> Vec<(ArcStr, Vec<ArcStr>)> {
    let fields: &[(ArcStr, Expr)] = match &e.kind {
        ExprKind::Struct(StructExpr { args }) => args,
        ExprKind::StructWith(StructWithExpr { replace, .. }) => replace,
        other => panic!("expected a struct literal, got {other:?}"),
    };
    fields.iter().map(|(n, v)| (n.clone(), comments_of(v))).collect()
}

#[test]
fn comment_above_struct_field() {
    // comments print only as written, the formatter's mode
    crate::format_with_flags(crate::PrintFlag::AsWritten, || {
        // A comment above a field belongs to its value; the printers keep the
        // shorthand.
        let e = parse_one("{\n// the host\nhost: \"h\",\n// the port\nport\n}").unwrap();
        let want = vec![
            (literal!("host"), vec![literal!(" the host")]),
            (literal!("port"), vec![literal!(" the port")]),
        ];
        assert_eq!(field_comments(&e), want);
        let printed = e.to_string();
        assert!(!printed.contains("port: port"), "{printed}");
        assert_eq!(field_comments(&parse_one(&printed).unwrap()), want);
        let pretty = e.to_string_pretty(0);
        assert!(!pretty.contains("port: port"), "{pretty}");
        assert_eq!(field_comments(&parse_one(&pretty).unwrap()), want);
    })
}

#[test]
fn comment_above_struct_with_field() {
    // comments print only as written, the formatter's mode
    crate::format_with_flags(crate::PrintFlag::AsWritten, || {
        let e = parse_one("{ s with\n// bump\nn: 1,\n// keep\nm\n}").unwrap();
        let want = vec![
            (literal!("n"), vec![literal!(" bump")]),
            (literal!("m"), vec![literal!(" keep")]),
        ];
        assert_eq!(field_comments(&e), want);
        assert_eq!(field_comments(&parse_one(&e.to_string()).unwrap()), want);
        assert_eq!(field_comments(&parse_one(&e.to_string_pretty(0)).unwrap()), want);
    })
}

#[test]
fn reserved_shorthand_field_still_needs_explicit_form() {
    assert!(parse_one("{ x: 1, type }").is_err());
    assert!(parse_one("{\n// c\ntype }").is_err());
    assert!(parse_one("{ x: 1, type: 2 }").is_ok());
}

// Zero width forces the pretty layouts; a short expression fits any
// other width and prints through `Display`.
#[test]
fn block_item_comment_pretty_round_trips() {
    // comments print only as written, the formatter's mode
    crate::format_with_flags(crate::PrintFlag::AsWritten, || {
        let e = parse_one("{ let x = 1;\n// note\nx }").unwrap();
        let e2 = parse_one(&e.to_string_pretty(0)).unwrap();
        match &e2.kind {
            ExprKind::Block { exprs } => {
                assert_eq!(comments_of(exprs.last().unwrap()), vec![literal!(" note")])
            }
            other => panic!("expected a do block, got {other:?}"),
        }
    })
}

// `#[name]` / `#[name(args)]` above an expression is captured into
// `dec.attrs` exactly where a comment would be.

#[test]
fn attr_above_expr_captured() {
    let e = parse_one("#[native]\n42").unwrap();
    let dec = e.dec.as_ref().expect("attribute should attach to the expr below");
    assert_eq!(dec.attrs.len(), 1);
    assert_eq!(&dec.attrs[0].name, &literal!("native"));
    assert!(dec.attrs[0].args.is_empty());
}

#[test]
fn attr_with_args_captured() {
    let e = parse_one("#[foo(1, 2)]\n42").unwrap();
    let dec = e.dec.as_ref().expect("attribute lost");
    assert_eq!(dec.attrs.len(), 1);
    assert_eq!(&dec.attrs[0].name, &literal!("foo"));
    assert_eq!(dec.attrs[0].args.len(), 2);
}

#[test]
fn whitespace_in_empty_delimiters() {
    // Each loose form must parse identically to its tight twin; the printer
    // never emits the loose forms.
    for (loose, tight) in [
        ("any( )", "any()"),
        ("any(\n)", "any()"),
        ("[ ]", "[]"),
        ("[\n  ]", "[]"),
        ("{ \n }", "{}"),
        ("| | 42", "|| 42"),
    ] {
        assert_eq!(parse_one(tight).unwrap(), parse_one(loose).unwrap(), "{loose}");
    }
    let e = parse_one("#[foo( )]\n42").unwrap();
    let dec = e.dec.as_ref().expect("attribute lost");
    assert!(dec.attrs[0].args.is_empty());
    assert_eq!(parse_type("fn( ) -> i64").unwrap(), parse_type("fn() -> i64").unwrap());
    assert_eq!(
        parse_structure_pattern("[ ]").unwrap(),
        parse_structure_pattern("[]").unwrap()
    );
    let call = parse_one("f()").unwrap();
    assert_eq!(call.to_string_pretty(0).trim_end(), "f()");
}

#[test]
fn attr_round_trips() {
    let e = parse_one("#[native]\n#[foo(1, 2)]\n42").unwrap();
    let e2 = parse_one(&e.to_string()).unwrap();
    let dec = e2.dec.as_ref().expect("attributes lost on round-trip");
    assert_eq!(dec.attrs.len(), 2);
    assert_eq!(&dec.attrs[0].name, &literal!("native"));
    assert_eq!(&dec.attrs[1].name, &literal!("foo"));
    assert_eq!(dec.attrs[1].args.len(), 2);
}

#[test]
fn comment_and_attr_interleave() {
    let e = parse_one("// note\n#[native]\n42").unwrap();
    let dec = e.dec.as_ref().expect("decorations lost");
    assert_eq!(texts(&dec.comments), [literal!(" note")]);
    assert_eq!(dec.attrs.len(), 1);
    assert_eq!(&dec.attrs[0].name, &literal!("native"));
}

#[test]
fn attr_above_block_item() {
    let e = parse_one("{ let x = 1;\n#[native]\nx }").unwrap();
    match &e.kind {
        ExprKind::Block { exprs } => {
            let last = exprs.last().unwrap();
            let dec = last.dec.as_ref().expect("attribute lost");
            assert_eq!(&dec.attrs[0].name, &literal!("native"));
        }
        other => panic!("expected a do block, got {other:?}"),
    }
}

#[test]
fn interior_attr_is_error() {
    assert!(parse_one("1 +\n#[native]\n2").is_err());
}

#[test]
fn interpolated0() {
    let p = call(
        refx("load"),
        [ExprKind::StringInterpolate {
            args: Arc::from_iter([
                ExprKind::Constant(Value::from("/foo/")).to_expr_nopos(),
                call(
                    refx("get"),
                    [ExprKind::StringInterpolate {
                        args: Arc::from_iter([
                            refx("sid"),
                            ExprKind::Constant(Value::from("_var")).to_expr_nopos(),
                        ]),
                    }
                    .to_expr_nopos()],
                ),
                ExprKind::Constant(Value::from("/baz")).to_expr_nopos(),
            ]),
        }
        .to_expr_nopos()],
    );
    let s = r#"load("/foo/[get("[sid]_var")]/baz")"#;
    assert_eq!(p, parse_one(s).unwrap());
}

#[test]
fn interpolated1() {
    let s = r#""[true]""#;
    let p = ExprKind::StringInterpolate {
        args: Arc::from_iter([ExprKind::Constant(Value::Bool(true)).to_expr_nopos()]),
    }
    .to_expr_nopos();
    assert_eq!(p, parse_one(s).unwrap());
}

#[test]
fn interpolated2() {
    let s = r#"a(a(a(get("[true]"))))"#;
    let p = call(
        refx("a"),
        [call(
            refx("a"),
            [call(
                refx("a"),
                [call(
                    refx("get"),
                    [ExprKind::StringInterpolate {
                        args: Arc::from_iter([
                            ExprKind::Constant(Value::Bool(true)).to_expr_nopos()
                        ]),
                    }
                    .to_expr_nopos()],
                )],
            )],
        )],
    );
    assert_eq!(p, parse_one(s).unwrap());
}

#[test]
fn apply_path() {
    let s = r#"load(path::concat("foo", "bar", baz))"#;
    let foo = ExprKind::Constant(Value::from("foo")).to_expr_nopos();
    let bar = ExprKind::Constant(Value::from("bar")).to_expr_nopos();
    let concat = call(refx("path::concat"), [foo, bar, refx("baz")]);
    assert_eq!(call(refx("load"), [concat]), parse_one(s).unwrap());
}

#[test]
fn var_ref() {
    assert_eq!(refx("sum"), parse_one("sum").unwrap());
}

#[test]
fn letbind() {
    assert_eq!(
        ExprKind::Bind(Arc::new(BindExpr {
            kind: BindKind::Plain,
            typ: None,
            pattern: StructurePattern::Bind(literal!("foo").into()),
            value: int(42)
        }))
        .to_expr_nopos(),
        parse_one("let foo = 42").unwrap()
    );
}

#[test]
fn letmutbind() {
    assert_eq!(
        ExprKind::Bind(Arc::new(BindExpr {
            kind: BindKind::Mut,
            typ: None,
            pattern: StructurePattern::Bind(literal!("foo").into()),
            value: int(42)
        }))
        .to_expr_nopos(),
        parse_one("let mut foo = 42").unwrap()
    );
    assert!(parse_one("let mut (a, b) = (1, 2)").is_ok());
    let err_rm = format!("{:#}", parse_one("let rec mut f = |x| x").unwrap_err());
    assert!(err_rm.contains("a recursive binding cannot be mutable"), "{err_rm}");
    assert!(!err_rm.contains("Expected rec"), "{err_rm}");
    assert!(err_rm.contains("line: 1, column: 9"), "{err_rm}");
    let err_mr = format!("{:#}", parse_one("let mut rec f = |x| x").unwrap_err());
    assert!(err_mr.contains("a recursive binding cannot be mutable"), "{err_mr}");
    assert!(!err_mr.contains("Expected rec"), "{err_mr}");
    assert!(err_mr.contains("line: 1, column: 9"), "{err_mr}");
    let err_eq = format!("{:#}", parse_one("let mut = 1").unwrap_err());
    assert!(!err_eq.contains("Expected rec"), "{err_eq}");
    assert!(parse_one("impl T for i64 { let mut f = |self| self }").is_err());
}

#[test]
fn letrecbind() {
    assert_eq!(
        ExprKind::Bind(Arc::new(BindExpr {
            kind: BindKind::Rec,
            typ: None,
            pattern: StructurePattern::Bind(literal!("foo").into()),
            value: int(42)
        }))
        .to_expr_nopos(),
        parse_one("let rec foo = 42").unwrap()
    );
}

#[test]
fn doc() {
    assert_eq!(
        Doc(Some(literal!(
            " here is a let bind\n there are many like it\n but this one is mine"
        ))),
        parse_doc(
            r#"
/// here is a let bind
/// there are many like it
/// but this one is mine
"#
        )
        .unwrap()
    );
}

#[test]
fn typed_letbind() {
    assert_eq!(
        ExprKind::Bind(Arc::new(BindExpr {
            kind: BindKind::Plain,
            typ: Some(Type::Primitive(Typ::I64.into())),
            pattern: StructurePattern::Bind(literal!("foo").into()),
            value: int(42)
        }))
        .to_expr_nopos(),
        parse_one("let foo: i64 = 42").unwrap()
    );
}

#[test]
fn keyword_rooted_typath() {
    for (s, path) in [
        ("let foo: super::m0::T = x", &["super", "m0", "T"][..]),
        ("let foo: package::m0::T = x", &["package", "m0", "T"]),
        ("let foo: self::T = x", &["self", "T"]),
        ("let foo: super::super::a::T = x", &["super", "super", "a", "T"]),
    ] {
        let e = parse_one(s).unwrap();
        let ExprKind::Bind(b) = &e.kind else { panic!("expected bind: {s}") };
        let Some(Type::Ref(r)) = &b.typ else { panic!("expected type ref: {s}") };
        assert_eq!(&r.name, &ModPath::from_iter(path.iter().copied()), "{s}");
    }
}

#[test]
fn nested_apply() {
    let src = call(
        refx("sum"),
        [
            ExprKind::Constant(Value::F32(1.)).to_expr_nopos(),
            call(
                refx("load"),
                [ExprKind::Constant(Value::String(literal!("/foo/bar",)))
                    .to_expr_nopos()],
            ),
            call(
                refx("max"),
                [
                    ExprKind::Constant(Value::F32(675.6)).to_expr_nopos(),
                    call(
                        refx("load"),
                        [ExprKind::Constant(Value::String(literal!("/foo/baz")))
                            .to_expr_nopos()],
                    ),
                ],
            ),
            call(refx("rand"), []),
        ],
    );
    let s = r#"sum(f32:1., load("/foo/bar"), max(f32:675.6, load("/foo/baz")), rand())"#;
    assert_eq!(src, parse_one(s).unwrap());
}

/// An expression's operator structure, every binary operation
/// parenthesized, written parens dropped.
fn shape(e: &Expr) -> String {
    match &e.kind {
        ExprKind::ExplicitParens(e) => shape(e),
        ExprKind::Not { expr } => format!("!{}", shape(expr)),
        ExprKind::BinOp { op, lhs, rhs } => {
            format!("({} {} {})", shape(lhs), op.token(), shape(rhs))
        }
        _ => format!("{e}"),
    }
}

#[test]
fn arith_precedence() {
    for (src, want) in [
        ("a == b", "(a == b)"),
        ("a != b", "(a != b)"),
        ("a > b", "(a > b)"),
        ("a < b", "(a < b)"),
        ("a >= b", "(a >= b)"),
        ("a <= b", "(a <= b)"),
        ("a + b + c", "((a + b) + c)"),
        ("a - b", "(a - b)"),
        ("a * b", "(a * b)"),
        ("a / b", "(a / b)"),
        ("a % b", "(a % b)"),
        ("8 / 2 * 2", "((8 / 2) * 2)"),
        ("7 % 4 * 2", "((7 % 4) * 2)"),
        ("a * b / c % d", "(((a * b) / c) % d)"),
        ("a /? b *? c", "((a /? b) *? c)"),
        ("a + b * c", "(a + (b * c))"),
        ("a - b / c - d", "((a - (b / c)) - d)"),
        ("(a + b) * c", "((a + b) * c)"),
        ("a / (b * c)", "(a / (b * c))"),
        ("a < b + c == d", "((a < (b + c)) == d)"),
        ("a || b && c", "(a || (b && c))"),
        ("t ~ a + b", "(t ~ (a + b))"),
        ("t ~! a || b", "(t ~! (a || b))"),
        ("1 +? 2", "(1 +? 2)"),
        ("1 -? 2", "(1 -? 2)"),
        ("1 *? 2", "(1 *? 2)"),
        ("1 /? 2", "(1 /? 2)"),
        ("1 %? 2", "(1 %? 2)"),
        ("1 +? 2 *? 3", "(1 +? (2 *? 3))"),
        ("1 +? 2 * 3", "(1 +? (2 * 3))"),
        ("1 -? 2 -? 3", "((1 -? 2) -? 3)"),
    ] {
        assert_eq!(shape(&parse_one(src).unwrap()), want, "{src}")
    }
}

#[test]
fn arith_nested() {
    let sum = ExprKind::BinOp {
        op: BinOp::Add,
        lhs: Arc::new(
            ExprKind::BinOp {
                op: BinOp::Add,
                lhs: Arc::new(refx("a")),
                rhs: Arc::new(refx("b")),
            }
            .to_expr_nopos(),
        ),
        rhs: Arc::new(refx("c")),
    }
    .to_expr_nopos();
    let sub = ExprKind::BinOp {
        op: BinOp::Sub,
        lhs: Arc::new(
            ExprKind::BinOp {
                op: BinOp::Sub,
                lhs: Arc::new(refx("a")),
                rhs: Arc::new(refx("b")),
            }
            .to_expr_nopos(),
        ),
        rhs: Arc::new(refx("c")),
    }
    .to_expr_nopos();
    let eq = ExprKind::BinOp { op: BinOp::Eq, lhs: Arc::new(sum), rhs: Arc::new(sub) }
        .to_expr_nopos();
    let exp = ExprKind::BinOp {
        op: BinOp::And,
        lhs: Arc::new(eq),
        rhs: Arc::new(ExprKind::Not { expr: Arc::new(refx("a")) }.to_expr_nopos()),
    }
    .to_expr_nopos();
    let s = r#"a + b + c == a - b - c && !a"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn select0() {
    let arms = Arc::from_iter([
        (
            Pattern {
                type_predicate: Some(Type::Primitive(Typ::I64.into())),
                structure_predicate: StructurePattern::Bind(literal!("a").into()),
                guard: Some(
                    ExprKind::BinOp {
                        op: BinOp::Lt,
                        lhs: Arc::new(refx("a")),
                        rhs: Arc::new(int(10)),
                    }
                    .to_expr_nopos(),
                ),
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            ExprKind::BinOp {
                op: BinOp::Mul,
                lhs: Arc::new(refx("a")),
                rhs: Arc::new(int(2)),
            }
            .to_expr_nopos(),
        ),
        (
            Pattern {
                type_predicate: None,
                structure_predicate: StructurePattern::Bind(literal!("a").into()),
                guard: None,
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            refx("a"),
        ),
    ]);
    let arg = Arc::new(call(refx("foo"), [refx("b")]));
    let exp = ExprKind::Select(SelectExpr { arg, arms }).to_expr_nopos();
    let s = r#"select foo(b) { i64 as a if a < 10 => a * 2, a => a }"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn select1() {
    let arms = Arc::from_iter([
        (
            Pattern {
                type_predicate: Some(Type::Array(TypArc::new(Type::Primitive(
                    Typ::I64.into(),
                )))),
                structure_predicate: StructurePattern::Slice {
                    list: false,
                    all: None,
                    binds: Arc::from_iter([
                        StructurePattern::Bind(literal!("a").into()),
                        StructurePattern::Ignore,
                        StructurePattern::Bind(literal!("b").into()),
                    ]),
                },
                guard: Some(
                    ExprKind::BinOp {
                        op: BinOp::Lt,
                        lhs: Arc::new(refx("a")),
                        rhs: Arc::new(int(10)),
                    }
                    .to_expr_nopos(),
                ),
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            ExprKind::BinOp {
                op: BinOp::Mul,
                lhs: Arc::new(refx("a")),
                rhs: Arc::new(int(2)),
            }
            .to_expr_nopos(),
        ),
        (
            Pattern {
                type_predicate: Some(Type::Array(TypArc::new(Type::Primitive(
                    Typ::I64.into(),
                )))),
                structure_predicate: StructurePattern::SlicePrefix {
                    list: false,
                    all: None,
                    prefix: Arc::from_iter([StructurePattern::Bind(
                        literal!("a").into(),
                    )]),
                    tail: Some(literal!("b").into()),
                },
                guard: None,
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            refx("a"),
        ),
        (
            Pattern {
                type_predicate: Some(Type::Array(TypArc::new(Type::Primitive(
                    Typ::I64.into(),
                )))),
                structure_predicate: StructurePattern::SliceSuffix {
                    all: None,
                    suffix: Arc::from_iter([StructurePattern::Bind(
                        literal!("b").into(),
                    )]),
                    head: Some(literal!("a").into()),
                },
                guard: None,
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            refx("a"),
        ),
        (
            Pattern {
                type_predicate: Some(Type::Array(TypArc::new(Type::Primitive(
                    Typ::I64.into(),
                )))),
                structure_predicate: StructurePattern::Slice {
                    list: false,
                    all: None,
                    binds: Arc::from_iter([
                        StructurePattern::literal(Value::I64(1)),
                        StructurePattern::literal(Value::I64(2)),
                        StructurePattern::literal(Value::I64(42)),
                        StructurePattern::Bind(literal!("a").into()),
                    ]),
                },
                guard: None,
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            refx("a"),
        ),
        (
            Pattern {
                type_predicate: Some(tref("Foo")),
                structure_predicate: StructurePattern::Struct {
                    all: None,
                    exhaustive: false,
                    binds: Arc::from_iter([
                        (literal!("bar"), StructurePattern::Ignore, WrittenAt::NOWHERE),
                        (
                            literal!("baz"),
                            StructurePattern::Bind(literal!("baz").into()),
                            WrittenAt::NOWHERE,
                        ),
                        (
                            literal!("foo"),
                            StructurePattern::literal(Value::I64(42)),
                            WrittenAt::NOWHERE,
                        ),
                        (
                            literal!("foobar"),
                            StructurePattern::Bind(literal!("a").into()),
                            WrittenAt::NOWHERE,
                        ),
                    ]),
                },
                guard: None,
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            refx("a"),
        ),
        (
            Pattern {
                type_predicate: None,
                structure_predicate: StructurePattern::Bind(literal!("a").into()),
                guard: None,
                pos: WrittenAt::NOWHERE,
                end: WrittenAt::NOWHERE,
            },
            refx("a"),
        ),
    ]);
    let arg = Arc::new(call(refx("foo"), [refx("b")]));
    let exp = ExprKind::Select(SelectExpr { arg, arms }).to_expr_nopos();
    let s = r#"
select foo(b) {
    Array<i64> as [a, _, b] if a < 10 => a * 2,
    Array<i64> as [a, b..] => a,
    Array<i64> as [a.., b] => a,
    Array<i64> as [1, 2, 42, a] => a,
    Foo as { foo: 42, bar: _, baz, foobar: a, .. } => a,
    a => a
}"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn pattern0() {
    let s = r#"i64 as a if a < 10"#;
    let p = parse_all(s, text_origin(s), false, false, patternexp::pattern).unwrap();
    assert_eq!(p.type_predicate, Some(Type::Primitive(Typ::I64.into())));
    assert!(
        matches!(&p.structure_predicate, StructurePattern::Bind(n) if &*n.name == "a")
    );
    assert_eq!(p.guard.map(|g| g.to_string()).as_deref(), Some("a < 10"));
}

#[test]
fn connect() {
    let exp = ExprKind::Connect {
        name: ModPath::from(["m", "foo"]),
        at: WrittenAt::NOWHERE,
        value: Arc::new(
            ExprKind::BinOp {
                op: BinOp::Add,
                lhs: Arc::new(refx("a")),
                rhs: Arc::new(int(1)),
            }
            .to_expr_nopos(),
        ),
        kind: ConnectKind::Direct,
    }
    .to_expr_nopos();
    let s = r#"m::foo <- a + 1"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn module() {
    let exp = ExprKind::Module {
        name: literal!("foo").into(),
        value: Arc::new(ModuleKind::Unresolved { from_interface: false }),
    }
    .to_expr_nopos();
    let s = r#"mod foo"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn usemodule() {
    let exp = ExprKind::Use {
        reexport: false,
        names: triomphe::Arc::from_iter([UseItem::plain(ModPath::from(["foo"]))]),
    }
    .to_expr_nopos();
    let s = r#"use foo"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn array() {
    let exp = ExprKind::Array {
        args: Arc::from_iter([
            ExprKind::Array {
                args: Arc::from_iter([
                    ExprKind::Constant(Value::from("foo")).to_expr_nopos(),
                    int(42),
                ]),
            }
            .to_expr_nopos(),
            ExprKind::Array {
                args: Arc::from_iter([
                    ExprKind::Constant(Value::from("bar")).to_expr_nopos(),
                    int(42),
                ]),
            }
            .to_expr_nopos(),
        ]),
    }
    .to_expr_nopos();
    let s = r#"[["foo", 42], ["bar", 42]]"#;
    let exp1 = parse_one(s).unwrap();
    assert_eq!(exp, exp1);
}

#[test]
fn doexpr() {
    let exp = ExprKind::Block {
        exprs: Arc::from_iter([
            ExprKind::Bind(Arc::new(BindExpr {
                kind: BindKind::Plain,
                typ: None,
                pattern: StructurePattern::Bind(literal!("baz").into()),
                value: int(42),
            }))
            .to_expr_nopos(),
            refx("baz"),
        ]),
    }
    .to_expr_nopos();
    let s = r#"{ let baz = 42; baz }"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn lambda() {
    let exp = ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: Default::default(),
        below: Default::default(),
        args: Arc::from_iter([
            Arg {
                comments: Default::default(),
                kind: ArgKind::Positional,
                pattern: StructurePattern::Bind("foo".into()),
                constraint: None,
                pos: Default::default(),
            },
            Arg {
                comments: Default::default(),
                kind: ArgKind::Positional,
                pattern: StructurePattern::Bind("bar".into()),
                constraint: None,
                pos: Default::default(),
            },
        ]),
        rtype: None,
        vargs: None,
        constraints: Arc::from_iter([]),
        throws: None,
        body: LambdaBody::Expr(
            ExprKind::BinOp {
                op: BinOp::Add,
                lhs: Arc::new(
                    ExprKind::BinOp {
                        op: BinOp::Add,
                        lhs: Arc::new(refx("a")),
                        rhs: Arc::new(refx("b")),
                    }
                    .to_expr_nopos(),
                ),
                rhs: Arc::new(refx("c")),
            }
            .to_expr_nopos(),
        ),
    }))
    .to_expr_nopos();
    let s = r#"|foo, bar| a + b + c"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn nested_lambda() {
    let e = ExprKind::BinOp {
        op: BinOp::Add,
        lhs: Arc::new(
            ExprKind::BinOp {
                op: BinOp::Add,
                lhs: Arc::new(refx("a")),
                rhs: Arc::new(refx("b")),
            }
            .to_expr_nopos(),
        ),
        rhs: Arc::new(refx("c")),
    }
    .to_expr_nopos();
    let exp = ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: Default::default(),
        below: Default::default(),
        args: Arc::from_iter([]),
        rtype: None,
        vargs: None,
        constraints: Arc::from_iter([]),
        throws: None,
        body: LambdaBody::Expr(
            ExprKind::Lambda(Arc::new(LambdaExpr {
                vargs_comments: Default::default(),
                below: Default::default(),
                args: Arc::from_iter([]),
                rtype: None,
                vargs: None,
                constraints: Arc::from_iter([]),
                throws: None,
                body: LambdaBody::Expr(e),
            }))
            .to_expr_nopos(),
        ),
    }))
    .to_expr_nopos();
    let s = r#"|| || a + b + c"#;
    assert_eq!(exp, parse_one(s).unwrap());
}

#[test]
fn apply_lambda() {
    let e = call(
        refx("a"),
        [ExprKind::Lambda(Arc::new(LambdaExpr {
            vargs_comments: Default::default(),
            below: Default::default(),
            args: Arc::from_iter([Arg {
                comments: Default::default(),
                kind: ArgKind::Positional,
                pattern: StructurePattern::Bind("a".into()),
                constraint: None,
                pos: Default::default(),
            }]),
            vargs: Some(None),
            rtype: None,
            constraints: Arc::from_iter([]),
            throws: None,
            body: LambdaBody::Builtin("a".into()),
        }))
        .to_expr_nopos()],
    );
    let s = "a(|a, @args| 'a)";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

// `'name` alone is a builtin; a name with a bound heads a lambda.
#[test]
fn bare_builtin() {
    let pe = parse_one("'str_trim").unwrap();
    assert_eq!(ExprKind::Builtin("str_trim".into()).to_expr_nopos(), pe);
    assert_eq!(format!("{pe}"), "'str_trim");
    let headed = parse_one("'a: Number |x: 'a| x").unwrap();
    assert!(matches!(headed.kind, ExprKind::Lambda(_)), "{headed:?}");
    let bound = parse_one("let trim = 'str_trim").unwrap();
    assert_eq!(format!("{bound}"), "let trim = 'str_trim");
}

#[test]
fn apply_typed_lambda() {
    let e = call(
        refx("a"),
        [ExprKind::Lambda(Arc::new(LambdaExpr {
            vargs_comments: Default::default(),
            below: Default::default(),
            args: Arc::from_iter([
                Arg {
                    comments: Default::default(),
                    kind: ArgKind::Positional,
                    pattern: StructurePattern::Bind("a".into()),
                    constraint: None,
                    pos: Default::default(),
                },
                Arg {
                    comments: Default::default(),
                    kind: ArgKind::Positional,
                    pattern: StructurePattern::Bind("b".into()),
                    constraint: Some(Type::Set(TypSlice::from_iter([
                        Type::Primitive(Typ::Null.into()),
                        tref("Number"),
                    ]))),
                    pos: Default::default(),
                },
            ]),
            vargs: Some(Some(Type::Primitive(Typ::String.into()))),
            rtype: Some(Type::Bottom),
            constraints: Arc::from_iter([]),
            throws: None,
            body: LambdaBody::Builtin("a".into()),
        }))
        .to_expr_nopos()],
    );
    let s = "a(|a, b: [null, Number], @args: string| -> _ 'a)";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn typed_array() {
    let e = ExprKind::Bind(Arc::new(BindExpr {
        kind: BindKind::Plain,
        pattern: StructurePattern::Bind(literal!("f").into()),
        typ: None,
        value: ExprKind::Lambda(Arc::new(LambdaExpr {
            vargs_comments: Default::default(),
            below: Default::default(),
            args: Arc::from_iter([Arg {
                comments: Default::default(),
                kind: ArgKind::Positional,
                pattern: StructurePattern::Bind("a".into()),
                constraint: Some(Type::Array(TypArc::new(Type::Param("a".into())))),
                pos: Default::default(),
            }]),
            vargs: None,
            constraints: Arc::from_iter([]),
            throws: None,
            rtype: Some(Type::Param("a".into())),
            body: LambdaBody::Expr(refx("a")),
        }))
        .to_expr_nopos(),
    }))
    .to_expr_nopos();
    let s = "let f = |a: Array<'a>| -> 'a a";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn labeled_argument_lambda() {
    let e = ExprKind::Bind(Arc::new(BindExpr {
        kind: BindKind::Plain,
        pattern: StructurePattern::Bind(literal!("a").into()),
        typ: Some(Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter([
                FnArgType {
                    kind: FnArgKind::Labeled {
                        name: "foo".into(),
                        default: Some(DefaultType::Param),
                    },
                    typ: tref("Number"),
                },
                FnArgType {
                    kind: FnArgKind::Labeled {
                        name: "bar".into(),
                        default: Some(DefaultType::Param),
                    },
                    typ: Type::Primitive(Typ::String.into()),
                },
                FnArgType {
                    kind: FnArgKind::Labeled { name: "a".into(), default: None },
                    typ: Type::Any,
                },
                FnArgType {
                    kind: FnArgKind::Positional { name: Some("baz".into()) },
                    typ: Type::Any,
                },
            ]),
            vargs: None,
            rtype: Type::Primitive(Typ::String.into()),
            throws: Type::Bottom,
            explicit_throws: false,
            ..Default::default()
        }))),
        value: ExprKind::Lambda(Arc::new(LambdaExpr {
            vargs_comments: Default::default(),
            below: Default::default(),
            args: Arc::from_iter([
                Arg {
                    comments: Default::default(),
                    pattern: StructurePattern::Bind("foo".into()),
                    kind: ArgKind::Defaulted(int(3)),
                    constraint: Some(tref("Number")),
                    pos: Default::default(),
                },
                Arg {
                    comments: Default::default(),
                    pattern: StructurePattern::Bind("bar".into()),
                    kind: ArgKind::Defaulted(
                        ExprKind::Constant("hello".into()).to_expr_nopos(),
                    ),
                    constraint: None,
                    pos: Default::default(),
                },
                Arg {
                    comments: Default::default(),
                    pattern: StructurePattern::Bind("a".into()),
                    kind: ArgKind::Labeled,
                    constraint: None,
                    pos: Default::default(),
                },
                Arg {
                    comments: Default::default(),
                    pattern: StructurePattern::Bind("baz".into()),
                    kind: ArgKind::Positional,
                    constraint: None,
                    pos: Default::default(),
                },
            ]),
            vargs: None,
            rtype: None,
            throws: None,
            constraints: Arc::from_iter([]),
            body: LambdaBody::Builtin("foo".into()),
        }))
        .to_expr_nopos(),
    }))
    .to_expr_nopos();
    let s = r#"
let a: fn(?#foo: Number, ?#bar: string, #a: Any, baz: Any) -> string =
  |#foo: Number = 3, #bar = "hello", #a, baz| 'foo
"#;
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn arrayref0() {
    let e = ExprKind::ArrayRef { source: Arc::new(refx("foo")), i: Arc::new(int(3)) }
        .to_expr_nopos();
    let s = "foo[3]";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn qop() {
    let e = ExprKind::Qop {
        written: None,
        arg: Arc::new(
            ExprKind::ArraySlice {
                source: Arc::new(refx("foo")),
                start: Some(Arc::new(int(1))),
                end: Some(Arc::new(int(10))),
            }
            .to_expr_nopos(),
        ),
    }
    .to_expr_nopos();
    let s = "foo[1..10]?";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn tuple0() {
    let e = ExprKind::Tuple {
        args: Arc::from_iter([int(42), refx("a"), call(refx("f"), [refx("b")])]),
    }
    .to_expr_nopos();
    let s = "(42, a, f(b))";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn tuple1() {
    let e = ExprKind::Bind(Arc::new(BindExpr {
        kind: BindKind::Plain,
        pattern: StructurePattern::Tuple {
            all: None,
            binds: Arc::from_iter([
                StructurePattern::Ignore,
                StructurePattern::Bind(literal!("x").into()),
                StructurePattern::Bind(literal!("y").into()),
            ]),
        },
        typ: None,
        value: ExprKind::Tuple {
            args: Arc::from_iter([int(42), refx("a"), call(refx("f"), [refx("b")])]),
        }
        .to_expr_nopos(),
    }))
    .to_expr_nopos();
    let s = "let (_, x, y) = (42, a, f(b))";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn struct0() {
    let e = ExprKind::Bind(Arc::new(BindExpr {
        kind: BindKind::Plain,
        pattern: StructurePattern::Bind(literal!("a").into()),
        typ: None,
        value: ExprKind::Struct(StructExpr {
            args: Arc::from_iter([
                ("foo".into(), int(42)),
                ("bar".into(), refx("a")),
                ("baz".into(), call(refx("f"), [refx("b")])),
                ("test".into(), refx("test")),
            ]),
        })
        .to_expr_nopos(),
    }))
    .to_expr_nopos();
    let s = "let a = { foo: 42, bar: a, baz: f(b), test }";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe);
    assert_ne!(
        parse_one("{ z: 1, a: 2 }").unwrap(),
        parse_one("{ a: 2, z: 1 }").unwrap(),
    );
    assert!(parse_one("{ z: 1, a: 2, z: 3 }").is_err());
    assert!(parse_one("{ s with z: 1, a: 2, z: 3 }").is_err());
}

#[test]
fn bindstruct() {
    let e = ExprKind::Bind(Arc::new(BindExpr {
        kind: BindKind::Plain,
        pattern: StructurePattern::Struct {
            all: None,
            exhaustive: true,
            binds: Arc::from_iter([
                (literal!("bar"), StructurePattern::Ignore, WrittenAt::NOWHERE),
                (
                    literal!("baz"),
                    StructurePattern::Bind(literal!("zam").into()),
                    WrittenAt::NOWHERE,
                ),
                (
                    literal!("foo"),
                    StructurePattern::Bind(literal!("foo").into()),
                    WrittenAt::NOWHERE,
                ),
            ]),
        },
        typ: None,
        value: ExprKind::Struct(StructExpr {
            args: Arc::from_iter([
                ("foo".into(), int(42)),
                ("bar".into(), refx("a")),
                ("baz".into(), call(refx("f"), [refx("b")])),
            ]),
        })
        .to_expr_nopos(),
    }))
    .to_expr_nopos();
    let s = "let { foo, bar: _, baz: zam } = { foo: 42, bar: a, baz: f(b) }";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn structref() {
    let e = ExprKind::StructRef {
        source: Arc::new(refx("a")),
        field: literal!("foo").into(),
    }
    .to_expr_nopos();
    let s = "a.foo";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

#[test]
fn tupleref() {
    let e = ExprKind::TupleRef { source: Arc::new(refx("a")), field: 2 }.to_expr_nopos();
    let s = "a.2";
    let pe = parse_one(s).unwrap();
    assert_eq!(e, pe)
}

// Postfix operators fold left: each chain link's source is the accumulated
// expression.

#[test]
fn struct_ref_chain() {
    let ab =
        ExprKind::StructRef { source: Arc::new(refx("a")), field: literal!("b").into() }
            .to_expr_nopos();
    let abc = ExprKind::StructRef { source: Arc::new(ab), field: literal!("c").into() }
        .to_expr_nopos();
    assert_eq!(abc, parse_one("a.b.c").unwrap());
}

#[test]
fn tuple_ref_chain() {
    let a0 = ExprKind::TupleRef { source: Arc::new(refx("a")), field: 0 }.to_expr_nopos();
    let a01 = ExprKind::TupleRef { source: Arc::new(a0), field: 1 }.to_expr_nopos();
    assert_eq!(a01, parse_one("a.0.1").unwrap());
}

#[test]
fn apply_chain() {
    let fx = call(refx("f"), [refx("x")]);
    let fxy = call(fx, [refx("y")]);
    assert_eq!(fxy, parse_one("f(x)(y)").unwrap());
}

#[test]
fn array_ref_chain() {
    let ai = ExprKind::ArrayRef { source: Arc::new(refx("a")), i: Arc::new(refx("i")) }
        .to_expr_nopos();
    let aij = ExprKind::ArrayRef { source: Arc::new(ai), i: Arc::new(refx("j")) }
        .to_expr_nopos();
    assert_eq!(aij, parse_one("a[i][j]").unwrap());
}

#[test]
fn map_then_struct_chain() {
    let mk = ExprKind::MapRef { source: Arc::new(refx("m")), key: Arc::new(refx("k")) }
        .to_expr_nopos();
    let mkf = ExprKind::StructRef { source: Arc::new(mk), field: literal!("f").into() }
        .to_expr_nopos();
    assert_eq!(mkf, parse_one("m{k}.f").unwrap());
}

#[test]
fn apply_then_struct_ref() {
    let fx = call(refx("f"), [refx("x")]);
    let fxb = ExprKind::StructRef { source: Arc::new(fx), field: literal!("b").into() }
        .to_expr_nopos();
    assert_eq!(fxb, parse_one("f(x).b").unwrap());
}

#[test]
fn paren_strip_before_postfix() {
    // (a).b strips the parens.
    let ab =
        ExprKind::StructRef { source: Arc::new(refx("a")), field: literal!("b").into() }
            .to_expr_nopos();
    assert_eq!(ab, parse_one("(a).b").unwrap());
}

#[test]
fn paren_no_postfix_is_explicit() {
    let pa = ExprKind::ExplicitParens(Arc::new(refx("a"))).to_expr_nopos();
    assert_eq!(pa, parse_one("(a)").unwrap());
}

#[test]
fn nested_parens() {
    let mut e = int(1);
    for _ in 0..4 {
        e = ExprKind::ExplicitParens(Arc::new(e)).to_expr_nopos();
    }
    assert_eq!(e, parse_one("((((1))))").unwrap());
}

/// Forty levels of each nest parse in time linear in depth; a parse that
/// read each level's inside twice would not return.
#[test]
fn nests_parse_once_per_level() {
    let nest = |open: &str, inner: &str, close: &str| {
        format!("{}{inner}{}", open.repeat(40), close.repeat(40))
    };
    assert!(parse_one(&nest("(", "1 +", ")")).is_err());
    parse_one(&nest("{ let x = ", "1", "; x }")).unwrap();
    parse_one(&nest("a[", "0", "]")).unwrap();
    parse_one(&nest("seq t { ", "1", " }")).unwrap();
    parse_one(&nest("{ ({ x; ", "1", " }); 2 }")).unwrap();
}

#[test]
fn qop_wraps_whole_chain() {
    let ab =
        ExprKind::StructRef { source: Arc::new(refx("a")), field: literal!("b").into() }
            .to_expr_nopos();
    let q = ExprKind::Qop { written: None, arg: Arc::new(ab) }.to_expr_nopos();
    assert_eq!(q, parse_one("a.b?").unwrap());
}

/// A lambda is an operator's last operand: its body takes the rest of the
/// chain, and the tree prints back to itself.
#[test]
fn lambda_is_a_last_operand() {
    for (src, inner) in [
        ("t ~ |x: i64| x + 1", "|x: i64| x + 1"),
        ("t ~! 'a: Number |x: 'a| -> 'a x + x", "'a: Number |x: 'a| -> 'a x + x"),
        ("a + b ~ || 1", "|| 1"),
    ] {
        let e = parse_one(src).unwrap();
        let ExprKind::BinOp { rhs: last, .. } = &e.kind else {
            panic!("a binary operator")
        };
        assert_eq!(**last, parse_one(inner).unwrap(), "{src}");
        assert_eq!(parse_one(&e.to_string()).unwrap(), e, "{src}");
    }
}

#[test]
fn print_bare_chains_round_trip() {
    // Bare chains and parenthesized non-chain sources round-trip to the
    // same AST.
    for (src, expect) in [
        ("a.b.c", "a.b.c"),
        ("f(x)(y)", "f(x)(y)"),
        ("a[i][j]", "a[i][j]"),
        ("m{k}.f", "m{k}.f"),
        ("f(x){k}", "f(x){k}"),
        ("(a + b).c", "(a + b).c"), // non-chain source stays parenthesized
        ("(42).0", "(42).0"),       // constant source stays parenthesized
        ("(1, 2).0", "(1, 2).0"),
        ("[1, 2][0]", "[1, 2][0]"),
        ("[<1, 2>][0]", "[<1, 2>][0]"),
        ("{a: 1}.a", "{ a: 1 }.a"),
        ("{ u$ with b: 5 }", "{ u$ with b: 5 }"),
        ("{ u? with b: 5 }", "{ u? with b: 5 }"),
        ("{ (u.a) with b: 5 }", "{ (u.a) with b: 5 }"),
        ("(select v { _ => (1, 2) }).0", "select v { _ => (1, 2) }.0"),
        ("(`A(1)).0", "`A(1).0"),
        ("(`A).0", "(`A).0"), // a bare tag would take a call's `(` as its payload
    ] {
        let e = parse_one(src).unwrap();
        let printed = format!("{e}");
        assert_eq!(printed, expect, "printing {src}");
        assert_eq!(e, parse_one(&printed).unwrap(), "round-trip {src}");
    }
}

// `<` must not swallow the `-` of a connect.

#[test]
fn connect_not_lt_neg() {
    let e = parse_one("a <- b").unwrap();
    assert!(matches!(&e.kind, ExprKind::Connect { .. }), "got {:?}", e.kind);
}

#[test]
fn lt_neg_with_space() {
    let e = parse_one("a < -b").unwrap();
    assert!(matches!(&e.kind, ExprKind::BinOp { op: BinOp::Lt, .. }), "got {:?}", e.kind);
}

#[test]
fn parenthesized_connect_round_trips() {
    // A parenthesized connect survives print -> parse as a connect.
    let e = parse_one("*(a <- b)").unwrap();
    let e2 = parse_one(&e.to_string()).unwrap();
    assert_eq!(e.kind, e2.kind);
}

// Keywords are legal struct field names; keyword shorthand stays refused.

#[test]
fn keyword_field_in_struct_literal() {
    let e = parse_one("{ duration: 3, string: \"x\" }").unwrap();
    match &e.kind {
        ExprKind::Struct(st) => {
            assert_eq!(&*st.args[0].0, "duration");
            assert_eq!(&*st.args[1].0, "string");
        }
        k => panic!("expected struct, got {k:?}"),
    }
    let e2 = parse_one(&e.to_string()).unwrap();
    assert_eq!(e.kind, e2.kind);
}

#[test]
fn keyword_field_in_struct_type() {
    let t = parse_type("{ duration: duration, i64: i64 }").unwrap();
    match &t {
        Type::Struct(fields) => {
            assert_eq!(&*fields[0].0, "duration");
            assert_eq!(&*fields[1].0, "i64");
        }
        t => panic!("expected struct type, got {t:?}"),
    }
}

#[test]
fn keyword_field_access() {
    let e = parse_one("x.duration.string").unwrap();
    match &e.kind {
        ExprKind::StructRef { field, .. } => assert_eq!(&**field, "string"),
        k => panic!("expected struct ref, got {k:?}"),
    }
    let e2 = parse_one(&e.to_string()).unwrap();
    assert_eq!(e.kind, e2.kind);
}

#[test]
fn keyword_field_in_struct_pattern() {
    let p = parse_structure_pattern("{ duration: d, .. }").unwrap();
    match &p {
        StructurePattern::Struct { binds, exhaustive, .. } => {
            assert!(!exhaustive);
            assert_eq!(&*binds[0].0, "duration");
        }
        p => panic!("expected struct pattern, got {p:?}"),
    }
}

#[test]
fn keyword_field_in_structwith() {
    let e = parse_one("{ s with duration: 9 }").unwrap();
    match &e.kind {
        ExprKind::StructWith(sw) => assert_eq!(&*sw.replace[0].0, "duration"),
        k => panic!("expected struct with, got {k:?}"),
    }
    let e2 = parse_one(&e.to_string()).unwrap();
    assert_eq!(e.kind, e2.kind);
}

// Type keywords may name bindings; control keywords and literals stay
// reserved.

#[test]
fn keyword_bindings_and_shorthand() {
    assert!(matches!(&parse_one("let duration = 5").unwrap().kind, ExprKind::Bind(_)));
    let e = parse_one("{ duration, x: 1 }").unwrap();
    match &e.kind {
        ExprKind::Struct(st) => {
            assert_eq!(&*st.args[0].0, "duration");
            assert!(matches!(&st.args[0].1.kind, ExprKind::Ref { .. }));
        }
        k => panic!("expected struct, got {k:?}"),
    }
    let e2 = parse_one(&e.to_string()).unwrap();
    assert_eq!(e.kind, e2.kind);
    assert!(parse_one("{ s with duration }").is_ok());
    match &parse_structure_pattern("{ duration, .. }").unwrap() {
        StructurePattern::Struct { binds, .. } => {
            assert!(
                matches!(&binds[0].1, StructurePattern::Bind(n) if &**n == "duration")
            )
        }
        p => panic!("expected struct pattern, got {p:?}"),
    }
}

#[test]
fn control_keyword_bindings_still_refused() {
    assert!(parse_one("let select = 5").is_err());
    // `let true = 5` parses as a literal-pattern let, so it is not listed.
    assert!(parse_one("let cast = 5").is_err());
    assert!(parse_one("{ true, x: 1 }").is_err());
    assert!(parse_one("{ s with cast }").is_err());
    assert!(parse_structure_pattern("{ null, .. }").is_err());
}

#[test]
fn type_as_pattern_and_bare_primitive_type_arm_refusal() {
    let p = parse_one(
        "select x { duration as d => d, duration as duration => duration, _ => 0 }",
    )
    .unwrap();
    match &p.kind {
        ExprKind::Select(sel) => {
            assert!(sel.arms[0].0.type_predicate.is_some());
            assert!(sel.arms[1].0.type_predicate.is_some());
            assert!(matches!(
                &sel.arms[1].0.structure_predicate,
                StructurePattern::Bind(n) if &**n == "duration"
            ));
        }
        k => panic!("expected select, got {k:?}"),
    }
    // Nested primitive-type binds inside compound patterns remain valid.
    assert!(parse_one("select x { (i64, string) => (i64, string) }").is_ok());
    assert!(parse_one("select x { { duration, .. } => duration }").is_ok());
    assert!(parse_one("select x { `A(string) => string }").is_ok());

    // A bare primitive type name as a whole select arm pattern is refused.
    for (src, name) in [
        ("select x { string => 1, _ => 0 }", "string"),
        ("select x { i64 => i64 + 1, _ => 0 }", "i64"),
        ("select x { duration => duration, _ => 0 }", "duration"),
        ("select x { error => 1, _ => 0 }", "error"),
        ("select x { string if string != \"\" => 1, _ => 0 }", "string"),
        ("select x { i64 | string => 1, _ => 0 }", "i64"),
    ] {
        let msg = parse_program(src);
        let want = format!("`{name}` binds a name; a type test is `{name} as _`");
        assert_leads_once(&msg, &want, src);
    }
}

#[test]
fn keyword_field_does_not_shadow_literals() {
    // A block whose first statement is a duration literal is still a block.
    let e = parse_one("{ duration:1.0s; 42 }").unwrap();
    assert!(matches!(&e.kind, ExprKind::Block { .. }), "got {:?}", e.kind);
}

#[test]
fn bytes_binds_nowhere_but_fields_work() {
    // `bytes` stays unbindable: `bytes:` is the base64 literal prefix.
    assert!(parse_one("let bytes = 3").is_err());
    assert!(parse_one("{ bytes, x: 1 }").is_err());
    let e = parse_one("{ bytes: 1 }").unwrap();
    assert!(matches!(&e.kind, ExprKind::Struct(_)));
    let e = parse_one("x.bytes").unwrap();
    assert!(matches!(&e.kind, ExprKind::StructRef { .. }));
}

#[test]
fn use_groups() {
    // Grouped use expands to the same AST as the ungrouped statements.
    let cases: &[(&str, &[&[&str]])] = &[
        ("use a", &[&["a"]]),
        ("use a::b", &[&["a", "b"]]),
        ("use a::{b, c}", &[&["a", "b"], &["a", "c"]]),
        ("use a::{b, c::d}", &[&["a", "b"], &["a", "c", "d"]]),
        ("use a::{self, b}", &[&["a"], &["a", "b"]]),
        ("use a::{b::{c, d}, e}", &[&["a", "b", "c"], &["a", "b", "d"], &["a", "e"]]),
        ("use {a, b::c}", &[&["a"], &["b", "c"]]),
        ("use a::{b, c,}", &[&["a", "b"], &["a", "c"]]),
    ];
    for (src, want) in cases {
        let e = parse_one(src).unwrap();
        let ExprKind::Use { reexport: false, names } = &e.kind else {
            panic!("not a use: {src} -> {e:?}")
        };
        assert_eq!(names.len(), want.len(), "case: {src}");
        for (n, w) in names.iter().zip(want.iter()) {
            assert_eq!(&n.path, *w, "case: {src}");
            assert_eq!(n.rename, None, "case: {src}");
        }
        let printed = e.to_string();
        let e2 = parse_one(&printed).unwrap();
        let ExprKind::Use { reexport: false, names: names2 } = &e2.kind else {
            panic!("reparse not a use: {printed}")
        };
        assert_eq!(names, names2, "roundtrip: {src} -> {printed}");
    }
    assert!(parse_one("use a::{}").is_err());
    assert!(parse_one("use self").is_err());
    assert!(parse_one("use {self}").is_err());
}

#[test]
fn use_new_grammar() {
    // Renames, globs, keyword path roots, pub use — as (segments, rename).
    let cases: &[(&str, &[(&[&str], Option<&str>)])] = &[
        ("use a::b as c", &[(&["a", "b"], Some("c"))]),
        ("use a::{b as c, d}", &[(&["a", "b"], Some("c")), (&["a", "d"], None)]),
        ("use a::{self as b, c}", &[(&["a"], Some("b")), (&["a", "c"], None)]),
        ("use a::*", &[(&["a", "*"], None)]),
        ("use a::{*, b}", &[(&["a", "b"], None), (&["a", "*"], None)]),
        (
            "use a::{d, c::e, c}",
            &[(&["a", "c"], None), (&["a", "c", "e"], None), (&["a", "d"], None)],
        ),
        ("use a::{b::*, c}", &[(&["a", "b", "*"], None), (&["a", "c"], None)]),
        ("use self::a", &[(&["self", "a"], None)]),
        ("use super::a", &[(&["super", "a"], None)]),
        ("use super::super::a::b", &[(&["super", "super", "a", "b"], None)]),
        ("use package::a::b", &[(&["package", "a", "b"], None)]),
        ("use super::*", &[(&["super", "*"], None)]),
        (
            "use package::{a, b as c}",
            &[(&["package", "a"], None), (&["package", "b"], Some("c"))],
        ),
        ("use {self::a, super::b}", &[(&["self", "a"], None), (&["super", "b"], None)]),
        (
            "use super::{Client, Response}",
            &[(&["super", "Client"], None), (&["super", "Response"], None)],
        ),
        ("use a::B as C", &[(&["a", "B"], Some("C"))]),
        (
            "use gui::style::{Palette, StyleSheet}",
            &[
                (&["gui", "style", "Palette"], None),
                (&["gui", "style", "StyleSheet"], None),
            ],
        ),
    ];
    for (src, want) in cases {
        let e = parse_one(src).unwrap();
        let ExprKind::Use { reexport: false, names } = &e.kind else {
            panic!("not a use: {src} -> {e:?}")
        };
        assert_eq!(names.len(), want.len(), "case: {src}");
        for (n, (wp, wr)) in names.iter().zip(want.iter()) {
            assert_eq!(&n.path, *wp, "case: {src}");
            assert_eq!(n.rename.as_ref().map(|r| r.as_str()), *wr, "case: {src}");
        }
        let printed = e.to_string();
        let e2 = parse_one(&printed).unwrap();
        let ExprKind::Use { reexport: false, names: names2 } = &e2.kind else {
            panic!("reparse not a use: {printed}")
        };
        assert_eq!(names, names2, "roundtrip: {src} -> {printed}");
    }
    let e = parse_one("pub use a::b").unwrap();
    let ExprKind::Use { reexport: true, names } = &e.kind else {
        panic!("not a pub use: {e:?}")
    };
    assert_eq!(&names[0].path, &["a", "b"]);
    let printed = e.to_string();
    assert_eq!(parse_one(&printed).unwrap().kind, e.kind);
    assert!(parse_one("use a::self::b").is_err(), "self mid-path");
    assert!(parse_one("use a::super::b").is_err(), "super mid-path");
    assert!(parse_one("use a::package::b").is_err(), "package mid-path");
    assert!(parse_one("use super").is_err(), "bare super");
    assert!(parse_one("use package").is_err(), "bare package");
    assert!(parse_one("use super::{self}").is_err(), "keyword-only via group self");
    assert!(parse_one("use a::* as b").is_err(), "renamed glob");
    assert!(parse_one("use a::{b, c} as d").is_err(), "renamed group");
    for src in
        ["use m::T as t", "use m::v as V", "use m::{self as M}", "use m::{T as u, v}"]
    {
        let msg = parse_program(src);
        assert!(msg.contains("a rename keeps its name's case"), "{src}: {msg}");
    }
    assert!(parse_one("let package = 5").is_err(), "package binds");
    assert!(parse_one("let super = 5").is_err(), "super binds");
    assert!(parse_one("let pub = 5").is_err(), "pub binds");
    // Expression paths accept the roots; resolution checks them later.
    let e = parse_one("super::a::b").unwrap();
    assert!(matches!(&e.kind, ExprKind::Ref { name } if name == &["super", "a", "b"]));
    let e = parse_one("package::a(1)").unwrap();
    assert!(matches!(&e.kind, ExprKind::Apply { .. }));
}

#[test]
fn list_is_a_reserved_type_name() {
    // A user typedef of a compiler-known type name refuses at parse.
    assert!(parse_one("type List<'a> = [`Cons('a, List<'a>), `Nil]").is_err());
    assert!(parse_one("type List = { cursor: i64 }").is_err());
    assert!(parse_one("type Array<'a> = i64").is_err());
    assert!(parse_one("type Map<'k> = i64").is_err());
    for name in [
        "Error",
        "Abstract",
        "Concrete",
        "Data",
        "Function",
        "Singleton",
        "OneNumber",
        "NoError",
        "NoFun",
        "Discernible",
        "Ordered",
        "PackData",
        "JsonData",
        "TomlData",
    ] {
        assert!(parse_one(&format!("type {name} = i64")).is_err(), "{name}");
    }
    parse_type("List<i64>").unwrap();
    // A reserved word is a legal variant tag in expression, type and
    // pattern position alike.
    assert!(parse_one("`List").is_ok());
    assert!(parse_one("select x { `List(n) => n, `Array => 2, _ => 0 }").is_ok());
    assert!(parse_one("type T = [`List(i64), `N]").is_ok());
}

#[test]
fn or_patterns_parse() {
    // Arm-level alternation, nested alternation, per-alternative capture.
    parse_one("select x { `A | `B => 0, _ => 1 }").unwrap();
    parse_one("select x { `C(1 | 2, y) => y, _ => 0 }").unwrap();
    parse_one("select x { (0, y) | (y, 0) if y > 10 => y, _ => 0 }").unwrap();
    parse_one("select x { t@ `D(_) | t@ `E(_) => t, _ => 0 }").unwrap();
    parse_one("select x { [a | b, c] => a, _ => 0 }").unwrap();
    parse_one("select x { [<h | i, r..>] => h, _ => 0 }").unwrap();
    parse_one("select x { {f: 1 | 2, ..} => 0, _ => 1 }").unwrap();
    // Top-level or-patterns are select-arm-only.
    assert!(parse_one("let a | b = x").is_err());
    assert!(parse_one("let rec a | b = x").is_err());
    // A nested or in an irrefutable position parses; refutability is
    // checked at compile time. A parameter list ends at its first `|`, so
    // a parameter's or is always nested.
    parse_one("let (a | b, c) = x").unwrap();
    let e = parse_one("|(a | b, c)| e").unwrap();
    let ExprKind::Lambda(l) = &e.kind else { panic!("not a lambda: {e}") };
    let StructurePattern::Tuple { binds, .. } = &l.args[0].pattern else {
        panic!("not a tuple: {e}")
    };
    assert!(matches!(&binds[0], StructurePattern::Or(alts) if alts.len() == 2), "{e}");
}

// Four slashes or more are a plain comment, as in Rust.
#[test]
fn a_slash_banner_is_a_comment() {
    let e = parse_one("////////\n//// section\n1").unwrap();
    assert_eq!(comments_of(&e), [literal!("//////"), literal!("// section")]);
}

#[test]
fn ok_is_a_name() {
    assert!(parse_one("{ let ok = 1; ok }").is_ok());
}

// A reserved word in a name position is named in the error when the
// failure lies on its line or before it.
#[test]
fn reserved_word_as_a_name_is_named() {
    let msg = parse_program("let x = 1;\nlet any = 2");
    assert!(msg.contains("`any` is a reserved word"), "{msg}");
    assert!(msg.contains("line: 2, column: 5"), "{msg}");
    // A construct keyword in a binding position is also named at the word.
    let msg = parse_program("let x = { let mod = 1; mod }");
    assert!(msg.contains("`mod` is a reserved word"), "{msg}");
    assert!(msg.contains("line: 1, column: 15"), "{msg}");
    let msg = parse_program("let x = 1;\nlet self = 2");
    assert!(msg.contains("`self` is a reserved word"), "{msg}");
    let msg = parse_program("let y = 1;\nlet z = (1 +");
    assert!(!msg.contains("reserved word"), "{msg}");
}

/// A program's parse failure, rendered as the shell shows it.
fn parse_program(text: &str) -> String {
    format!("{:#}", parse(vfs(text)).unwrap_err())
}

/// `text` as the file `/test`.
fn vfs(text: &str) -> crate::expr::Origin {
    crate::expr::Origin::new(
        None,
        crate::expr::Source::Vfs(literal!("/test")),
        ArcStr::from(text),
    )
}

/// A failure's summary, what an editor shows beside the caret.
fn summary(r: anyhow::Result<impl std::fmt::Debug>) -> String {
    let err = r.unwrap_err();
    err.downcast_ref::<ParseFailure>().expect("a parse failure").summary.clone()
}

// A refusal reads as its reason, no whitespace is ever the unexpected
// token, and input that ends inside a bracket points at the bracket.
#[test]
fn parse_errors_read_as_reasons() {
    let msg = parse_program("let select = 1");
    assert!(msg.contains("\ncan't use keyword as a function or variable name"), "{msg}");
    assert!(!msg.contains("Unexpected"), "{msg}");
    let msg = parse_program("{ 1 }\n");
    assert!(msg.contains("\na block must contain at least 2 expressions"), "{msg}");
    assert!(!msg.contains("Unexpected"), "{msg}");
    let msg = parse_program(
        "let s = \"a [str::len(\"x)\")] b\";\nlet f = r#\"{\"#;\nlet a = [1, (2\n",
    );
    assert!(
        msg.contains("note: at line: 3, column: 13: this `(` is not closed"),
        "{msg}"
    );
    let msg = parse_program("// a ( comment\nlet g = |x| {\n  x\n");
    assert!(
        msg.contains("note: at line: 2, column: 13: this `{` is not closed"),
        "{msg}"
    );
}

// A missing separator is named only before something that could start an
// item; a `;` inside a list is a list left open.
#[test]
fn separator_notes_only_where_an_item_follows() {
    let note = |src: &str| {
        let msg = parse_program(src);
        msg.lines().find(|l| l.contains("note:")).map(|l| l.trim().to_string())
    };
    let sep = "a `,` separates this item from the one before";
    assert!(note("let a = [1 2];\na").is_some_and(|n| n.ends_with(sep)));
    assert!(note("f(a b)").is_some_and(|n| n.ends_with(sep)));
    let semi = "a `;` separates this statement from the one before";
    assert!(note("{ let x = 1 let y = 2; y }").is_some_and(|n| n.ends_with(semi)));
    let open = "the list is not closed before this `;`";
    assert!(note("[`A, `B;").is_some_and(|n| n.ends_with(open)));
    assert!(note("let y = (x + 1;\ny").is_some_and(|n| n.ends_with(open)));
    assert!(note("let r = { a: 1; b: 2 };\nr").is_some_and(|n| n.ends_with(open)));
    // a block is no list, though its first statement could be a field
    let unclosed = "this `{` is not closed";
    assert!(note("{ a;").is_some_and(|n| n.ends_with(unclosed)));
    assert!(note("f({ a;").is_some_and(|n| n.ends_with(unclosed)));
    assert_eq!(note("{ a;)"), None);
    assert_eq!(note("let m = {\"a\": 1};\nm"), None);
    let msg = parse_program("let r = { a: 2, b c };\nr");
    assert!(msg.contains("line: 1, column: 19\n"), "{msg}");
    assert!(note("let r = { a: 2, b c };\nr").is_some_and(|n| n.contains(sep)), "{msg}");
    let msg = parse_program("let r = { a: 2, type };\nr");
    assert!(
        msg.contains(
            "Parse error at line: 1, column: 17\n\
             a reserved word field needs the explicit `name: value` form\n"
        ),
        "{msg}"
    );
    assert!(!msg.contains("note:"), "{msg}");
    let msg = parse_program("let r = { let x = 1 +; x };\nr");
    assert!(!msg.contains("reserved word"), "{msg}");
    assert_eq!(note("let f = |x: i64 -> i64 x;\nf"), None);
}

#[test]
fn parse_errors_report_the_furthest_point() {
    // The error names the furthest point any branch reached, with the
    // source line, a caret and any site note, not the last alternative
    // to fail (the select's head for every mistake below).
    let arm = |body: &str| {
        format!(
            "let x = 1;\nlet r = select x {{\n  1 => {{\n    {body}\n    y\n  }},\n  _ => 2\n}};\nr"
        )
    };
    let msg = parse_program(&arm("let y = x +;"));
    assert!(msg.contains("line: 4, column: 16"), "{msg}");
    assert!(msg.contains("    let y = x +;\n") && msg.contains("^"), "{msg}");
    assert!(!msg.contains("column: 15"), "{msg}");
    let msg = parse_program(&arm("let y = \"score [name] is [0, 1\";"));
    assert!(msg.contains("line: 4, column: 32"), "{msg}");
    assert!(msg.contains("`[` opens an interpolated expression"), "{msg}");
    let msg = parse_program(&arm("let y = duration:30.min;"));
    assert!(msg.contains("line: 4, column: 28"), "{msg}");
    assert!(msg.contains("`min` is not a duration unit"), "{msg}");
    let msg = parse_program(&arm("let y = {a: 1, b: };"));
    assert!(msg.contains("line: 4, column: 23"), "{msg}");
    let msg = parse_program("/// the doc\nlet x = 1;\nx");
    assert!(msg.contains("`///` is a doc comment"), "{msg}");
    // A note for a word that parsed as a literal elsewhere is scoped to
    // that word.
    let msg = parse_program("let x = true +;\nx");
    assert!(!msg.contains("reserved word"), "{msg}");
    assert!(msg.contains("line: 1, column: 15"), "{msg}");
    let msg = parse_program("let x = 1;\nlet r = select x { true => 1, _ => 0 } +;\nr");
    assert!(!msg.contains("reserved word"), "{msg}");
    assert!(msg.contains("line: 2, column: 41"), "{msg}");
}

#[test]
fn never_parses() {
    // `never` parses bare, typed and with arguments, round-trips, and is
    // refused as a name.
    for s in [
        "never()",
        "never<i64>()",
        "never<[`A, `B]>()",
        "never(a, b)",
        "never<string>(x)",
    ] {
        assert_eq!(parse_one(s).unwrap().to_string(), s);
    }
    assert!(parse_one("let never = 1").is_err());
    assert!(parse_one("never").is_err());
}

#[test]
fn on_parses() {
    for s in [
        "on k { 1 }",
        "on k{1}",
        "on (k) { x <- 1 }",
        "on f(t) { x <- 1; y <- 2 }",
        "on click ~ state { n <- n + 1 }",
        "on t.x { 1 }",
        "on t[0]? { 1 }",
        "on let c = f(t) { c }",
        "on let {a, b} = t { x <- a }",
        "on let c: i64 = t ~ x { c }",
        "on let (a, b) = pair() { a + b }",
        "on k { on j { 1 } }",
        "on k { select k { 1 => x <- 0, _ => never() }; `Stop }",
    ] {
        let e = parse_one(s).unwrap();
        let again = parse_one(&e.to_string()).unwrap();
        assert_eq!(again, e, "{s}");
        assert_eq!(parse_one(&e.to_string_pretty(0)).unwrap(), e, "{s}");
        match &e.kind {
            ExprKind::Seq(a) => {
                assert!(matches!(a.kind, SeqKind::On), "{s}");
                assert!(a.trigger.is_some() && a.abort.is_none(), "{s}")
            }
            k => panic!("{s} -> {k:?}"),
        }
    }
    // the event is required, a block has no clauses and `on` is no name
    assert!(parse_one("on { 1 }").is_err());
    assert!(parse_one("on k { }").is_err());
    assert!(parse_one("on k; abort(c) { 1 }").is_err());
    assert!(parse_one("let on = 1").is_err());
    assert!(parse_one("|on| on").is_err());
}

#[test]
fn fresh_parses() {
    for s in [
        "fresh k { 1 }",
        "fresh k{1}",
        "fresh (k) { x <- 1 }",
        "fresh f(t) { x <- 1; y <- 2 }",
        "fresh uniq(tab) { count(k) }",
        "fresh let c = f(t) { c }",
        "fresh let {a, b} = t { x <- a }",
        "fresh let c: i64 = t ~ x { c }",
        "fresh k { on j { 1 } }",
        "on k { fresh j { 1 } }",
        "fresh k { fresh j { 1 } }",
        "select t { a@ `A => fresh a { 1 }, _ => never() }",
    ] {
        let e = parse_one(s).unwrap();
        let again = parse_one(&e.to_string()).unwrap();
        assert_eq!(again, e, "{s}");
        assert_eq!(parse_one(&e.to_string_pretty(0)).unwrap(), e, "{s}");
    }
    match &parse_one("fresh let c = t { c }").unwrap().kind {
        ExprKind::Seq(a) => {
            assert!(matches!(a.kind, SeqKind::Fresh));
            assert!(a.trigger.is_some() && a.abort.is_none())
        }
        k => panic!("{k:?}"),
    }
    // the event is required, a block has no clauses and `fresh` is no name
    assert!(parse_one("fresh { 1 }").is_err());
    assert!(parse_one("fresh k { }").is_err());
    assert!(parse_one("fresh k; abort(c) { 1 }").is_err());
    assert!(parse_one("let fresh = 1").is_err());
    assert!(parse_one("|fresh| fresh").is_err());
}

#[test]
fn await_parses() {
    for s in [
        "seq t { let r = await(ev); r }",
        "seq t { await(ev); 1 }",
        "seq t { let r = await(f(x) ~ y); r }",
        "seq t { let r = try { let a = await(ev); a } with(e) { 0 }; r }",
    ] {
        let e = parse_one(s).unwrap();
        assert_eq!(parse_one(&e.to_string()).unwrap(), e, "{s}");
        assert_eq!(parse_one(&e.to_string_pretty(0)).unwrap(), e, "{s}");
    }
    assert!(matches!(parse_one("await(x)").unwrap().kind, ExprKind::Await(_)));
    // it takes one expression, and `await` is no name
    assert!(parse_one("await()").is_err());
    assert!(parse_one("await(a, b)").is_err());
    assert!(parse_one("let await = 1").is_err());
}

#[test]
fn seq_parses() {
    for s in [
        "seq { 1 }",
        "seq t { 1 }",
        "seq{1}",
        "seq (t) { 1 }",
        "seq { let x = 1; x }",
        "seq go { until ready; 1 }",
        "seq { catch(e) e; 1 }",
        "seq t { { let x = 1; x } }",
        "seq { { 1; 2 } }",
        "seqq { 1 }",
        "seqq request { let x = 1; x }",
        "seqq (request ~ value) { until ready; { 1; 2 } }",
        "seq f(t) { 1 }",
        "seqq sys::time::after_idle(duration:250.ms, t) { 1 }",
        "seq request ~ value { until ready; 1 }",
        "seq t.x { 1 }",
        "seq t[0]? { 1 }",
        "seq t{ 1 }",
        "seq let c = f(t) { c }",
        "seqq let {a, b} = t { a }",
        "seq let c: i64 = t ~ x { until ready; c }",
        "seq let (a, b) = pair() { a + b }",
        "seq let c = (t) { c }",
        "seq t; abort(cancel) { 1 }",
        "seq abort(cancel) { 1 }",
        "seq t; abort(m{k}) { 1 }",
        "seq let c = t; abort(sys::time::after_idle(duration:5.s, c)) { c }",
        "seqq t; flush(f) { 1 }",
        "seqq flush(f) { 1 }",
        "seqq t; abort(a ~ b); flush({ f; g }) { 1 }",
        "seqq (flush(s)) { 1 }",
    ] {
        let e = parse_one(s).unwrap();
        assert!(matches!(e.kind, ExprKind::Seq(_)), "{s} -> {:?}", e.kind);
        let again = parse_one(&e.to_string()).unwrap();
        assert_eq!(again, e, "{s}");
        assert_eq!(parse_one(&e.to_string_pretty(0)).unwrap(), e, "{s}");
        match (&e.kind, &again.kind) {
            (ExprKind::Seq(a), ExprKind::Seq(b)) => {
                assert_eq!(a.kind.queued(), s.starts_with("seqq"));
                assert_eq!(a.kind.queued(), b.kind.queued());
            }
            _ => panic!("round-trip of {s}: {e}"),
        }
    }
    let clauses = |s: &str| match &parse_one(s).unwrap().kind {
        ExprKind::Seq(s) => {
            (s.trigger.is_some(), s.abort.is_some(), s.kind.flush().is_some())
        }
        k => panic!("{s} -> {k:?}"),
    };
    assert_eq!(clauses("seq abort(cancel) { 1 }"), (false, true, false));
    assert_eq!(clauses("seqq t; abort(a); flush(f) { 1 }"), (true, true, true));
    assert_eq!(clauses("seqq flush(f) { 1 }"), (false, false, true));
    assert_eq!(clauses("seqq (flush(s)) { 1 }"), (true, false, false));
    assert!(parse_one("seqq t; flush(f); abort(a) { 1 }").is_err());
    assert!(parse_one("let abort = 1").is_err());
    assert!(parse_one("let seq = 1").is_err());
    assert!(parse_one("let seqq = 1").is_err());
    assert!(parse_one("seqq").is_err());
    assert!(parse_one("seq").is_err());
    // `until` parses as `try` does; where it stands is the compile's to refuse
    assert!(matches!(parse_one("until x").unwrap().kind, ExprKind::Until(_)));
    assert!(parse_one("let until = 1").is_err());
}

#[test]
fn try_with_parses() {
    for s in [
        "seq { try { 1 } with(e) { 2 } }",
        "seq { try { f()? } with(e: Error<`E>) { println(e); 0 } }",
        "seq { let x = try { let b = 1; b } with(_) { 0 }; x }",
        "seq { let x = try { f()? } with(_: Error<`E>) { 0 }; x }",
        "seq { x <- try { 1 } with(e) { e? } }",
        "seq go { try { try { 1 } with(e) { e? } } with(e) { 2 } }",
        "seq { try { { 1; 2 } } with(e) { until ready; 3 } }",
    ] {
        let e = parse_one(s).unwrap();
        let printed = e.to_string();
        let again = parse_one(&printed).unwrap();
        assert_eq!(again, e, "{s}");
        assert_eq!(parse_one(&e.to_string_pretty(0)).unwrap(), e, "{s}");
        let tries = e.fold(0usize, &mut |n, x| {
            n + usize::from(matches!(x.kind, ExprKind::TryWith(_)))
        });
        assert!(tries >= 1, "{s} -> {printed}");
    }
    assert!(parse_one("seq { try { } with(e) { 1 } }").is_err());
    assert!(parse_one("seq { try { 1 } with(e) { } }").is_err());
    assert!(parse_one("seq { try { 1 } }").is_err());
    assert!(parse_one("let try = 1").is_err());
}

#[test]
fn an_integer_before_dots_is_a_slice_bound() {
    let slice = |s: &str| match &parse_one(s).unwrap().kind {
        ExprKind::ArraySlice { start, end, .. } => (
            start.as_ref().map(|e| e.to_string()).unwrap_or_default(),
            end.as_ref().map(|e| e.to_string()).unwrap_or_default(),
        ),
        other => panic!("{s} is not a slice: {other:?}"),
    };
    assert_eq!(slice("a[0..n]"), ("0".into(), "n".into()));
    assert_eq!(slice("a[i + 1..n]"), ("i + 1".into(), "n".into()));
    assert_eq!(slice("a[-2..f(x)]"), ("-2".into(), "f(x)".into()));
    assert_eq!(slice("a[0.5..n]"), ("0.5".into(), "n".into()));
    assert_eq!(slice("a[1..]"), ("1".into(), "".into()));
    assert_eq!(slice("a[..]"), ("".into(), "".into()));
    assert_eq!(slice("a[..1]"), ("".into(), "1".into()));
    assert_eq!(slice("a[1..10]"), ("1".into(), "10".into()));
}

#[test]
fn a_prefix_trigger_leaves_the_body_alone() {
    for (src, trigger) in [
        ("seq *r { a }", "*r"),
        ("seq !b { a }", "!b"),
        ("seq -n { a }", "-n"),
        ("seq &x { a }", "&x"),
    ] {
        let e = parse_one(src).unwrap();
        let ExprKind::Seq(s) = &e.kind else { panic!("{e:?}") };
        let (Some(t), body) = (&s.trigger, &s.body) else { panic!("{e:?}") };
        assert_eq!(t.expr().to_string(), trigger, "{src}");
        assert_eq!(body.len(), 1, "{src}");
        assert_eq!(parse_one(&e.to_string()).unwrap(), e, "{src}");
        assert_eq!(parse_one(&e.to_string_pretty(0)).unwrap(), e, "{src}");
    }
}

#[test]
fn a_list_of_one_or_more_refuses_none() {
    for src in
        ["()", "`A()", "{ s with }", "let x: T<> = y", "let f: fn<>(x: i64) -> i64 = g"]
    {
        assert!(parse_one(src).is_err(), "{src}");
    }
    assert!(parse_one("select x { {} => 1 }").is_err());
    assert!(parse_one("select x { `A() => 1 }").is_err());
    assert!(parse_one("impl<> T for X").is_err());
    assert!(parse_one("use a::{}").is_err());
}

fn assert_leads_once(msg: &str, why: &str, src: &str) {
    let body = msg.split_once('\n').map(|(_, b)| b).unwrap_or("");
    assert!(body.starts_with(why), "{src}: {msg}");
    assert_eq!(msg.matches(why).count(), 1, "{src}: {msg}");
}

#[test]
fn a_refusal_says_why() {
    let cases = [
        ("let s = {x: 1, x: 2}", "struct fields must be unique"),
        ("let r = seq t {}", "a seq block must contain at least one step"),
        ("let r = seq t { }", "a seq block must contain at least one step"),
        ("let r = seq t {\n}", "a seq block must contain at least one step"),
        (
            "let r = seq t; flush(t); abort(t) { x }",
            "a seq head is `[trigger][; abort(..)][; flush(..)]`",
        ),
        (
            "let r = seq t; flush(t) { x }",
            "flush empties a queue, and a seq has none: write seqq, or abort(..)",
        ),
        (
            "let r = seq let rec x = t { x }",
            "a seq trigger cannot be rec: it has no self to recurse on",
        ),
        ("let s = { f(x) }", "a block must contain at least 2 expressions"),
    ];
    for (src, why) in cases {
        let msg = parse_program(src);
        assert_leads_once(&msg, why, src);
    }
}

#[test]
fn a_caseless_name_is_a_value_name() {
    parse_one("{ let 名 = 1; 名 + 1 }").unwrap();
    parse_one("|名| 名").unwrap();
    assert!(parse_one("let x: 名 = 1").is_err());
}

#[test]
fn a_qop_chain_counts_against_the_nesting_limit() {
    let src = format!("x{}", "$".repeat(max_nesting() + 1));
    let msg = format!("{:#}", parse_one(&src).unwrap_err());
    assert!(msg.contains("nesting too deep"), "{msg}");
    let src = format!("x{}", "$".repeat(3 * max_nesting()));
    assert!(parse_one(&src).is_err());
}

#[test]
fn a_seq_statement_carries_what_stands_above_it() {
    let e = parse_one("seq t {\n  // wait\n  #[native]\n  until ready;\n  x\n}").unwrap();
    let ExprKind::Seq(s) = &e.kind else { panic!("{e:?}") };
    let body = &s.body;
    let dec = body[0].dec.as_ref().expect("until lost its decorations");
    assert_eq!(texts(&dec.comments), [literal!(" wait")]);
    assert_eq!(&dec.attrs[0].name, "native");
    assert!(matches!(body[0].kind, ExprKind::Until(_)));
    assert!(body[0].end.get().is_some());
}

#[test]
fn whitespace_alone_is_an_empty_file() {
    let ori = |s: &str| crate::expr::Origin::unspecified(s);
    for text in ["", "\n", "\n\n", "  \n\t\n"] {
        parse(ori(text)).unwrap();
        assert!(parse_sig(ori(text)).unwrap().items.is_empty(), "{text:?}");
    }
}

#[test]
fn a_pattern_string_lexes_as_an_expression_string() {
    let e = parse_one(r#"select s { "a\[b" => 1, r"c\d" => 2, """e"f""" => 3, _ => 4 }"#)
        .unwrap();
    let ExprKind::Select(SelectExpr { arms, .. }) = &e.kind else { panic!("{e:?}") };
    let lit = |i: usize| match &arms[i].0.structure_predicate {
        StructurePattern::Literal { value: Value::String(s), .. } => s.clone(),
        p => panic!("{p:?}"),
    };
    assert_eq!(lit(0), "a[b");
    assert_eq!(lit(1), r"c\d");
    assert_eq!(lit(2), "e\"f");
    assert_eq!(parse_one(&e.to_string()).unwrap(), e);
    assert!(parse_one(r#"select s { "a[x]" => 1, _ => 2 }"#).is_err());
}

#[test]
fn a_capture_stands_over_a_literal() {
    let src = r#"select x { t@ 1 => t, s@ "go" => s, b@ true | b@ false => b, n@ null => n, (k@ 2, _) => k }"#;
    let e = parse_one(src).unwrap();
    let ExprKind::Select(SelectExpr { arms, .. }) = &e.kind else { panic!("{e:?}") };
    let captured = |p: &StructurePattern| match p {
        StructurePattern::Literal { all: Some(n), value, .. } => {
            (n.name.clone(), value.clone())
        }
        p => panic!("{p:?}"),
    };
    let top = |i: usize| captured(&arms[i].0.structure_predicate);
    assert_eq!(top(0), ("t".into(), Value::I64(1)));
    assert_eq!(top(1), ("s".into(), Value::String("go".into())));
    assert_eq!(top(3), ("n".into(), Value::Null));
    let StructurePattern::Or(alts) = &arms[2].0.structure_predicate else {
        panic!("{e:?}")
    };
    assert_eq!(captured(&alts[1]), ("b".into(), Value::Bool(false)));
    let StructurePattern::Tuple { binds, .. } = &arms[4].0.structure_predicate else {
        panic!("{e:?}")
    };
    assert_eq!(captured(&binds[0]), ("k".into(), Value::I64(2)));
    assert_eq!(e.to_string(), src);
    assert_eq!(parse_one(&e.to_string()).unwrap(), e);
    for src in ["select x { t@ _ => t }", "select x { t@ y => t }"] {
        let err = format!("{:?}", parse_one(src).unwrap_err());
        assert!(err.contains("takes a pattern that tests the value"), "{err}");
    }
}

#[test]
fn comments_above_trait_methods_are_kept() {
    let e =
        parse_one("trait T {\n  // a plain comment\n  val show: fn(self) -> string\n}")
            .unwrap();
    let ExprKind::Trait(t) = &e.kind else { panic!("{e:?}") };
    assert_eq!(texts(t.methods[0].comments.lines()), [literal!(" a plain comment")]);
    // a doc comment belongs in an interface
    let msg = parse_program("trait T {\n  /// a doc\n  val show: fn(self) -> string\n}");
    assert!(msg.contains("`///` is a doc comment"), "{msg}");
    let sig = parse_sig(crate::expr::Origin::unspecified(
        "// above\n/// the doc\nval x: i64;\ntrait T {\n  // c\n  /// d\n  val m: fn(self) -> i64\n}",
    ))
    .unwrap();
    assert_eq!(texts(sig.items[0].comments.lines()), [literal!(" above")]);
    let SigKind::Trait(t) = &sig.items[1].kind else { panic!() };
    assert_eq!(texts(t.methods[0].comments.lines()), [literal!(" c")]);
    assert_eq!(t.methods[0].doc.0.as_deref(), Some(" d"));
}

#[test]
fn a_reference_to_a_lambda_parses() {
    let e = parse_one("&|x| x + 1").unwrap();
    let ExprKind::ByRef(Mutability::Shared, inner) = &e.kind else { panic!("{e:?}") };
    assert!(matches!(inner.kind, ExprKind::Lambda(_)));
}

#[test]
fn mut_references_parse() {
    let e = parse_one("&mut x").unwrap();
    let ExprKind::ByRef(Mutability::Mut, inner) = &e.kind else { panic!("{e:?}") };
    assert!(matches!(inner.kind, ExprKind::Ref { .. }));
    let e = parse_one("&mutable").unwrap();
    assert!(matches!(e.kind, ExprKind::ByRef(Mutability::Shared, _)), "{e:?}");
    let e = parse_one("let f = |r: &mut [i64, null]| *r <- null").unwrap();
    assert_eq!(e.to_string(), "let f = |r: &mut [i64, null]| *r <- null");
}

#[test]
fn a_map_access_is_written_against_its_source() {
    assert!(matches!(parse_one("m{\"k\"}").unwrap().kind, ExprKind::MapRef { .. }));
    assert!(parse_one("m {\"k\"}").is_err());
}

#[test]
fn an_infinite_float_literal_is_refused_wherever_it_sits() {
    for src in ["1e999", "f32:1e39", "error:1e999", "error:f32:1e39"] {
        let e = parse_one(src).unwrap_err();
        assert!(
            format!("{e:#}").contains("a float literal out of its type's range"),
            "{src}: {e:#}"
        );
    }
    assert!(parse_one("error:1e300").is_ok());
}

#[test]
fn an_attribute_on_a_positional_argument() {
    for src in ["f(#[native] 1 + 2)", "f(1, #[native] 1 + 2)", "f(#x: 1, #[native] y)"] {
        let e = parse_one(src).unwrap();
        let ExprKind::Apply(a) = &e.kind else { panic!("{src}: {e:?}") };
        let (name, arg) = a.args.last().unwrap();
        assert!(name.is_none(), "{src}");
        let dec = arg.dec.as_ref().unwrap_or_else(|| panic!("{src}: attribute lost"));
        assert_eq!(&dec.attrs[0].name, &literal!("native"), "{src}");
    }
}

#[test]
fn a_lambda_by_reference_is_an_operand() {
    for (src, m) in
        [("t ~ &|x| x + 1", Mutability::Shared), ("t ~ &mut |x| x", Mutability::Mut)]
    {
        let e = parse_one(src).unwrap();
        let ExprKind::BinOp { op: BinOp::Sample, rhs, .. } = &e.kind else {
            panic!("{src}: {e:?}")
        };
        let ExprKind::ByRef(m1, l) = &rhs.kind else { panic!("{src}: {rhs:?}") };
        assert_eq!(*m1, m, "{src}");
        assert!(matches!(l.kind, ExprKind::Lambda(_)), "{src}");
    }
}

#[test]
fn a_variant_without_a_payload_ends_at_its_tag() {
    let e = parse_one("`B   ").unwrap();
    assert_eq!(e.end.get().unwrap().column, 3);
    assert!(parse_one("`B\n[0]").is_err());
    assert!(parse_one("`B (1)").is_ok());
}

#[test]
fn an_index_takes_i64_min() {
    let e = parse_one("a[-9223372036854775808..]").unwrap();
    let ExprKind::ArraySlice { start: Some(s), .. } = &e.kind else { panic!("{e:?}") };
    assert!(matches!(s.kind, ExprKind::Constant(Value::I64(i64::MIN))), "{s:?}");
}

#[test]
fn a_struct_pattern_has_one_rest_last() {
    for src in ["{x, .., ..}", "{.., x}"] {
        let e = parse_structure_pattern(src).unwrap_err();
        assert!(
            format!("{e:#}").contains("must be a struct pattern's last field"),
            "{src}: {e:#}"
        );
    }
    assert!(parse_structure_pattern("{x, ..}").is_ok());
}

#[test]
fn a_comment_ending_a_line_rides_the_item_before_it() {
    let block = parse_one("{ let y = 1; // c\n y }").unwrap();
    let ExprKind::Block { exprs } = &block.kind else { panic!("not a block") };
    assert_eq!(dec_of(&exprs[0]).eol, Some(literal!(" c")));
    let sel = parse_one("select x {\n0 => 1, // c\n_ => 2 // d\n}").unwrap();
    let ExprKind::Select(sel) = &sel.kind else { panic!("not a select") };
    assert_eq!(dec_of(&sel.arms[0].1).eol, Some(literal!(" c")));
    assert_eq!(dec_of(&sel.arms[1].1).eol, Some(literal!(" d")));
    // after an opening bracket there is no item to ride
    let msg = parse_program("select x { // c\n0 => 1,\n_ => 2\n}");
    assert!(msg.contains("a comment stands on a line of its own"), "{msg}");
    assert!(msg.contains("column: 12"), "{msg}");
}

#[test]
fn whitespace_before_a_use_tree_is_any() {
    for src in
        ["use  array::map", "use\n    array::map", "use array::{\n  map,\n  len\n}"]
    {
        parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
    }
}

#[test]
fn a_dynamic_module_with_a_sandbox_is_refused() {
    let e = parse_one(
        "mod m dynamic {\n  sandbox whitelist [core];\n  sig { val y: i64 };\n  source \"let y = 1\"\n}",
    )
    .unwrap_err();
    assert!(format!("{e:#}").contains("a dynamic module has no `sandbox`"), "{e:#}");
}

#[test]
fn a_one_element_tuple_is_refused() {
    for src in ["(1,)", "let t: (i64,) = (1, 2)", "let (x,) = t"] {
        let msg = format!("{:#}", parse_one(src).unwrap_err());
        assert_leads_once(&msg, "tuples must have at least 2 elements", src);
    }
    assert!(matches!(parse_one("(1)").unwrap().kind, ExprKind::ExplicitParens(_)));
    assert!(matches!(parse_one("(1, 2,)").unwrap().kind, ExprKind::Tuple { .. }));
    parse_one("let t: (i64) = 1").unwrap();
}

#[test]
fn a_fn_type_names_each_argument_once() {
    for src in [
        "let f = |g: fn(#a: i64, #a: string) -> string| 1",
        "let f = |g: fn(a: i64, #a: string) -> string| 1",
    ] {
        let msg = format!("{:#}", parse_one(src).unwrap_err());
        assert_leads_once(&msg, "arguments must have unique names", src);
    }
    parse_one("let f = |g: fn(#a: i64, b: string) -> string| 1").unwrap();
}

#[test]
fn a_fn_type_holds_each_quantifier_it_declares() {
    const WHY: &str = "'a is declared but the signature does not hold it";
    for src in [
        "let f: fn<'a: Number>(x: i64) -> i64 = |x| x",
        "type F = fn<'a: Number, 'b: Int>(x: 'b) -> 'b",
        "type F = fn<'a: Array<'b>, 'b: Int>(x: 'b) -> 'b",
    ] {
        let msg = format!("{:#}", parse_one(src).unwrap_err());
        assert!(msg.contains(WHY), "{src}: {msg}");
    }
    for src in [
        "trait T { val m: fn<'a: Number>(self) -> i64 }",
        "val f: fn<'a: Number>(x: i64) -> i64",
    ] {
        let msg = format!("{:#}", parse_sig(Origin::unspecified(src)).unwrap_err());
        assert!(msg.contains(WHY), "{src}: {msg}");
    }
    for src in [
        "type F = fn<'a: Number>(x: 'a) -> i64",
        "type F = fn<'a: Number>(x: i64) -> 'a",
        "type F = fn<'a: Number>(x: i64) -> i64 throws 'a",
        "type F = fn<'a: Array<'b>, 'b: Array<'c>, 'c: Int>(x: 'a) -> i64",
        "type F = fn<'a: Number>(g: fn(x: 'a) -> i64) -> i64",
    ] {
        parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
    }
}

/// A bound that reaches its own variable is refused where it is written:
/// directly, under a constructor or through another variable's bound. A
/// bound naming another variable is not.
#[test]
fn a_bound_reaching_its_own_variable_is_refused() {
    const NAMES: &str = "'a's bound names 'a: a bound may not reach its own variable";
    const THROUGH: &str = "'a's bound reaches 'a through 'b";
    for (src, why) in [
        ("type F = fn<'a: 'a>(x: 'a) -> 'a", NAMES),
        ("type F = fn<'a: Array<'a>>(x: 'a) -> 'a", NAMES),
        ("type F = fn<'a: [i64, Array<'a>]>(x: 'a) -> 'a", NAMES),
        ("type F = fn<'a: Number + fn(x: 'a) -> i64>(x: 'a) -> i64", NAMES),
        ("type F = fn<'a: 'b, 'b: 'a>(x: 'a, y: 'b) -> 'a", THROUGH),
        ("type F = fn<'a: Array<'b>, 'b: [i64, ('a, 'b)]>(x: 'a) -> i64", THROUGH),
        ("let f: fn<'a: (i64, 'a)>(x: 'a) -> i64 = g", NAMES),
    ] {
        let msg = format!("{:#}", parse_one(src).unwrap_err());
        assert!(msg.contains(why), "{src}: {msg}");
        assert!(msg.contains("`type T = [i64, Array<T>]`, `'a: T`"), "{src}: {msg}");
    }
    for src in [
        "type F = fn<'a: Array<'b>, 'b: Array<'c>, 'c: Int>(x: 'a) -> i64",
        "type F = fn<'a: [Any, 'a]>(x: 'a) -> 'a",
    ] {
        parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
    }
}

/// A refusal names the shortest path back, the first written: `'a` names
/// itself before it reaches itself through `'b`, whatever the names, and
/// so whatever order a hash map holds them in.
#[test]
fn a_bound_cycle_is_refused_with_one_message() {
    for i in 0..64 {
        let (a, b) = (format!("a{i}"), format!("b{}", 63 - i));
        let both = format!("[i64, ('{a}, '{b})]");
        let src = format!("type F = fn<'{a}: {both}, '{b}: {both}>(x: '{a}) -> i64");
        let msg = format!("{:#}", parse_one(&src).unwrap_err());
        let want = format!("'{a}'s bound names '{a}: a bound may not");
        assert!(msg.contains(&want), "{msg}");
    }
}

/// A variable bounded by two others keeps both bounds, in print and in
/// comparison, though equality is blind to an open variable's name.
#[test]
fn a_bound_naming_two_variables_keeps_both() {
    for src in [
        "type F = fn<'a: 'b + 'c>(x: 'a, y: 'b, z: 'c) -> i64",
        "type F = fn<'a: Array<'b> + Array<'c>>(x: 'a, y: 'b, z: 'c) -> i64",
    ] {
        assert_eq!(parse_one(src).unwrap().to_string(), src);
    }
    let both = parse_type("fn<'a: 'b + 'c>(x: 'a, y: 'b, z: 'c) -> i64").unwrap();
    let one = parse_type("fn<'a: 'b>(x: 'a, y: 'b, z: 'c) -> i64").unwrap();
    assert_ne!(both, one);
}

/// A function type declaring variables of its own inside another is
/// refused where it is written, in any position: a parameter, the result,
/// the throws, a bound, a variant's payload; one declaring none is not.
#[test]
fn a_quantified_signature_inside_another_is_refused() {
    const WHY: &str = "a function type with type variables of its own";
    for src in [
        "let f = |g: fn<'a: Int>(x: i64, h: fn<'a: Int>(y: 'a) -> 'a) -> i64| 1",
        "type F = fn<'a: Int>(g: fn<'b: Array<'a>>(x: 'b) -> i64) -> i64",
        "type F = fn(x: i64) -> fn<'a: 'a>(a: _) -> _ throws 'a",
        "type F = fn(x: i64) -> i64 throws fn<'a: Any>(a: 'a) -> 'a",
        "type F = fn<'a: fn<'a: Int>(x: 'a) -> 'a>(x: 'a) -> i64",
        "type F = Array<fn(g: fn<'b: Any>(x: 'b) -> 'b) -> i64>",
    ] {
        let msg = format!("{:#}", parse_one(src).unwrap_err());
        assert!(msg.contains(WHY), "{src}: {msg}");
    }
    for src in [
        "trait A { val a: fn(self) -> fn<'a: 'a>(a: _) -> _ throws 'a }",
        "val f: fn(a: `A(fn<'a: Array<'a>>(a: _) -> _ throws 'a)) -> _",
    ] {
        let msg = format!("{:#}", parse_sig(Origin::unspecified(src)).unwrap_err());
        assert!(msg.contains(WHY), "{src}: {msg}");
    }
    for src in [
        "type F = fn<'a: Int>(g: fn(x: 'a, h: fn(y: 'a) -> 'a) -> 'a) -> 'a",
        "type F = Array<fn<'b: Any>(x: 'b) -> 'b>",
    ] {
        parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
    }
}

/// A label a call may leave out writes the type of its default after its
/// own; one equal to the label's type is not printed, and a label a call
/// must pass writes none.
#[test]
fn a_default_type_is_written_on_an_optional_label() {
    for src in [
        "type F = fn(?#d: 'a = i64, x: i64) -> 'a",
        "type F = fn(?#d: [i64, string] = i64, x: i64) -> [i64, string]",
    ] {
        assert_eq!(parse_one(src).unwrap().to_string(), src);
    }
    let same = parse_one("type F = fn(?#d: i64 = i64, x: i64) -> i64").unwrap();
    assert_eq!(same.to_string(), "type F = fn(?#d: i64, x: i64) -> i64");
    let src = "type F = fn(#d: i64 = i64, x: i64) -> i64";
    let msg = format!("{:#}", parse_one(src).unwrap_err());
    assert!(msg.contains("only a label a call may leave out"), "{msg}");
}

/// A refusal reads as its reason: the token after the refused fn type is
/// not reported as unexpected.
#[test]
fn a_refused_fn_type_reads_as_its_reason() {
    let msg = parse_program("type F = fn<'a: Number>(x: i64) -> i64;\n0");
    assert!(!msg.contains("Unexpected"), "{msg}");
    assert!(
        msg.contains(
            "'a is declared but the signature does not hold it: write it on a \
             parameter, the return type, the throws or the bound of a quantifier \
             the signature holds, or remove it"
        ),
        "{msg}"
    );
    let msg = parse_program("type F = fn<'a: 'a>(x: 'a) -> 'a;\n0");
    assert!(!msg.contains("Unexpected"), "{msg}");
    assert!(msg.contains("'a's bound names 'a"), "{msg}");
}

#[test]
fn an_impl_records_where_each_trait_segment_was_written() {
    let e = parse_one("impl super::m::Show for i64").unwrap();
    let ExprKind::Impl(i) = &e.kind else { panic!("{e:?}") };
    let cols: Vec<i32> = i.head.trait_at.0.iter().map(|p| p.column).collect();
    assert_eq!(cols, [6, 13, 16]);
}

#[test]
fn a_literal_word_is_noted_only_where_used_as_a_name() {
    let msg = parse_program("let a = (1, false];\na");
    assert!(!msg.contains("reserved word"), "{msg}");
    let msg = parse_program("let a = 1;\nfalse <- 2;\na");
    assert!(msg.contains("`false` is a reserved word"), "{msg}");
}

#[test]
fn whitespace_may_close_an_index() {
    assert!(matches!(parse_one("a[\n  1\n]").unwrap().kind, ExprKind::ArrayRef { .. }));
    assert!(matches!(
        parse_one("a[1 ..\n 2\n]").unwrap().kind,
        ExprKind::ArraySlice { .. }
    ));
    assert!(matches!(
        parse_one("a[\n  1..\n]").unwrap().kind,
        ExprKind::ArraySlice { .. }
    ));
    assert!(matches!(parse_one("m{\n  k\n}").unwrap().kind, ExprKind::MapRef { .. }));
}

#[test]
fn a_byte_order_mark_and_shebang_are_skipped() {
    let exprs = parse(Origin::unspecified("\u{feff}let x = 1;\nx")).unwrap();
    assert_eq!(exprs.len(), 2);
    assert_eq!((exprs[0].pos.line, exprs[0].pos.column), (1, 1));
    parse_sig(Origin::unspecified("\u{feff}val x: i64")).unwrap();
    let exprs =
        parse(Origin::unspecified("\u{feff}#!/usr/bin/env graphix\nlet x = 1;\nx"))
            .unwrap();
    assert_eq!(exprs.len(), 2);
    assert_eq!((exprs[0].pos.line, exprs[0].pos.column), (2, 1));
    let exprs = parse(Origin::unspecified("#!/usr/bin/env graphix\r\n1 + 2")).unwrap();
    assert_eq!(exprs.len(), 1);
    assert_eq!((exprs[0].pos.line, exprs[0].pos.column), (2, 1));
    let err = format!(
        "{:#}",
        parse(Origin::unspecified("#!/usr/bin/env graphix\nlet x = 1 +")).unwrap_err()
    );
    assert!(err.contains("line: 2"), "{err}");
}

#[test]
fn a_try_with_binder_may_be_underscore() {
    for src in [
        "try { a? } with(_ : `E) { b }",
        "try { a? } with( _ ) { b }",
        "try { a? } with(_: `E) { b }",
    ] {
        let e = parse_one(src).unwrap();
        let ExprKind::TryWith(t) = &e.kind else { panic!("{src}: {e:?}") };
        assert_eq!(t.bind.name.as_str(), "_", "{src}");
    }
}

#[test]
fn a_literal_out_of_range_names_its_type() {
    for (src, note) in [
        (
            "let a = u8:256;\na",
            "note: at line: 1, column: 9: `256` is out of the range of u8",
        ),
        (
            "let a = 99999999999999999999;\na",
            "`99999999999999999999` is out of the range of i64",
        ),
        ("f(i8:-129)", "`-129` is out of the range of i8"),
        ("[v32:4294967296]", "`4294967296` is out of the range of v32"),
        (
            "let a = select 1 { u8:300 => 0, _ => 1 };\na",
            "note: at line: 1, column: 20: `300` is out of the range of u8",
        ),
        (
            "let a = duration:99999999999999999999.s;\na",
            "`99999999999999999999.s` is negative or longer than the longest duration",
        ),
        (
            "let a = duration:1e300y;\na",
            "note: at line: 1, column: 18: `1e300y` is negative or longer than the longest duration",
        ),
        ("let a = duration:1.5e-3es;\na", "`es` is not a duration unit"),
        ("let a = duration:1es;\na", "`es` is not a duration unit"),
        (
            "let a = select x { duration:-1.s => 0, _ => 1 };\na",
            "note: at line: 1, column: 29: `-1.s` is negative",
        ),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(note), "{src}: {msg}");
    }
    for src in [
        "u8:255",
        "i8:-128",
        "-9223372036854775808",
        "1e3",
        "duration:-0.s",
        "duration:1e-3s",
    ] {
        parse_one(src).unwrap();
    }
    parse_one("select x { u8:255 => 0, duration:-0.s => 1, _ => 2 }").unwrap();
    parse(Origin::unspecified(
        "let duration: duration = duration:1.5s;\nlet u8: u8 = 1;\nu8",
    ))
    .unwrap();
}

// a splice and an attribute print on one line, so no comment of any kind
// stands in one; the reason reaches the report where the splice spans lines
#[test]
fn no_comment_stands_inside_a_splice_or_an_attribute() {
    let splice = "a comment cannot stand inside a string's splice";
    for (src, note) in [
        ("let s = \"[{ let x = 1; // hi\n x }]\";\ns", splice),
        ("let s = \"[{ let x = 1;\n x\n // below\n }]\";\ns", splice),
        ("let s = \"a[f(\n  // above\n  1\n)]b\";\ns", splice),
        ("let s = \"a[[\n  1, // one\n  2\n][0]$]b\";\ns", splice),
        ("let s = \"\"\"a \\[f(\n // c\n 1)] b\"\"\";\ns", splice),
        ("let s = \"[{ trait T {\n // c\n val f: fn(self) -> i64 }; 1 }]\";\ns", splice),
        ("let s = \"[{ trait T {\n val f: fn(self) -> i64 // c\n }; 1 }]\";\ns", splice),
        (
            "let s = \"[{ trait T {\n val f: fn(self) -> i64;\n // c\n }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig { val x: i64 // c\n }; source \"let x = 1\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig { val x: i64;\n // c\n }; source \"let x = 1\" }; 1 }]\";\ns",
            splice,
        ),
        ("let s = \"[{ type T = {\n a: i64, // c\n b: i64\n }; 1 }]\";\ns", splice),
        (
            "let s = \"[{ mod m dynamic { sig { type T = [\n `A, // a\n `B\n ] }; source \"let x = 1\" }; 1 }]\";\ns",
            splice,
        ),
        // what an interface item holds: a trait's method comments and
        // default bodies, a use tree's comments and a `///` doc
        (
            "let s = \"[{ mod m dynamic { sig { trait T { val f: fn(self) -> i64 // c\n } }; source \"\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig { trait T { val f: fn(self) -> i64;\n // c\n } }; source \"\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig { trait T {\n // c\n val f: fn(self) -> i64 } }; source \"\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig {\n/// d\nval f: i64 }; source \"\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig { trait T {\n /// d\n val f: fn(self) -> i64 } }; source \"\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig { trait T { val f: fn(self) -> i64 = |x| { let y = 1; // c\ny } } }; source \"\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ mod m dynamic { sig { use core::{\n// c\nprint}; val f: i64 }; source \"\" }; 1 }]\";\ns",
            splice,
        ),
        (
            "let s = \"[{ trait T {\n/// d\nval f: fn(self) -> i64 }; 1 }]\";\ns",
            "`///` is a doc comment, legal only in a .gxi interface file",
        ),
        (
            "#[parallel(f(\n    1, // which\n    2\n))]\nlet a = f(1);\na",
            "a comment cannot stand inside an attribute",
        ),
        (
            "#[parallel({ mod m dynamic { sig {\n /// d\n val x: i64 }; source \"let x = 1\" }; 1 })]\nlet a = f(1);\na",
            "a comment cannot stand inside an attribute",
        ),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(note), "{src}: {msg}");
    }
}

// an attribute has no single-line form either, so none stands in a
// splice, whatever it decorates; a splice without one parses
#[test]
fn no_attribute_stands_inside_a_splice() {
    let attr = "an attribute cannot stand inside a string's splice";
    for src in [
        "let s = \"a [{ #[pure] let y = 1; y }] b\";\ns",
        "let s = \"\"\"a \\[#[pure] 1] b\"\"\";\ns",
        "let s = \"[{ trait T { #[pure] val f: fn(self) -> i64 }; 1 }]\";\ns",
        "let s = \"[{ mod m dynamic { sig { trait T { #[pure] val f: fn(self) -> i64 } }; source \"\" }; 1 }]\";\ns",
        "let s = \"[{ mod m dynamic { sig { trait T { val f: fn(self) -> i64 = |x| { #[pure] let y = |z| z; y(1) } } }; source \"\" }; 1 }]\";\ns",
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(attr), "{src}: {msg}");
    }
    parse_one("\"a [{ let y = 1; y }] b\"").unwrap();
    parse_one("\"\"\"a \\[1 + 1] b\"\"\"").unwrap();
}

// a `///` ending a line is refused as the doc comment it is, wherever a
// `//` may end one
#[test]
fn a_doc_comment_never_ends_a_line() {
    let msg = parse_program("let a = [1, /// first\n 2];\na");
    assert!(
        msg.contains("`///` is a doc comment, legal only in a .gxi interface file"),
        "{msg}"
    );
}

// a `//` that starts its line is never the comment ending the line above,
// whatever the item before it consumed
#[test]
fn a_comment_starting_a_line_stands_below() {
    let e = parse_one("{ a; impl T for i64\n// below\n}").unwrap();
    let ExprKind::Block { exprs } = &e.kind else { panic!("not a block") };
    let last = dec_of(exprs.last().unwrap());
    assert_eq!((last.eol, texts(&last.below)), (None, vec![literal!(" below")]));
}

#[test]
fn a_doc_comment_stands_on_a_line_of_its_own() {
    for (src, col) in [
        ("val x: i64; /// d\nval y: i64", 13),
        ("trait T {\n val m: fn(self) -> i64; /// d\n val n: fn(self) -> i64\n}", 26),
    ] {
        let msg = format!("{:#}", parse_sig(Origin::unspecified(src)).unwrap_err());
        assert!(
            msg.contains("a doc comment stands on a line of its own"),
            "{src}: {msg}"
        );
        assert!(msg.contains(&format!("column: {col}")), "{src}: {msg}");
    }
    let sig = parse_sig(Origin::unspecified("val x: i64;\n  /// d\nval y: i64")).unwrap();
    assert_eq!(sig.items[1].doc.0.as_deref(), Some(" d"));
}

#[test]
fn an_interface_impl_is_its_head_alone() {
    for (src, col) in [
        ("impl T for i64 { let m = |x| x }", 16),
        ("val x: i64;\nimpl<'a: C> T for Array<'a>\n{ }", 1),
        ("impl T for i64 {}", 16),
    ] {
        let msg = format!("{:#}", parse_sig(Origin::unspecified(src)).unwrap_err());
        assert!(
            msg.contains("an interface declares an impl without a body"),
            "{src}: {msg}"
        );
        assert!(msg.contains(&format!("column: {col}")), "{src}: {msg}");
    }
    let sig = parse_sig(Origin::unspecified("impl<'a: C> T for Array<'a>;\nval x: i64"))
        .unwrap();
    let SigKind::Impl(h) = &sig.items[0].kind else { panic!("not an impl") };
    assert_eq!(h.to_string(), "impl<'a: C> T for Array<'a>");
}

#[test]
fn a_trait_method_or_impl_variable_is_named_once() {
    let tr = |ns: &[&str]| {
        let ms: Vec<_> = ns.iter().map(|n| format!("val {n}: fn(self) -> i64")).collect();
        format!("trait T {{ {} }}", ms.join("; "))
    };
    for ns in [&["a", "b", "a"][..], &["a", "a"], &["a", "b", "c", "b"]] {
        let src = tr(ns);
        let msg = parse_program(&src);
        assert!(msg.contains("duplicate trait method"), "{src}: {msg}");
        let msg = format!("{:#}", parse_sig(Origin::unspecified(&src)).unwrap_err());
        assert!(msg.contains("duplicate trait method"), "{src}: {msg}");
    }
    let e = parse_one(&tr(&["a", "b", "c"])).unwrap();
    let ExprKind::Trait(t) = &e.kind else { panic!("{e:?}") };
    let names: Vec<_> = t.methods.iter().map(|m| m.name.name.as_str()).collect();
    assert_eq!(names, ["a", "b", "c"]);
    for src in ["impl<'a, 'b, 'a> T for X", "impl<'a: C, 'a> T for X"] {
        let msg = format!("{:#}", parse_sig(Origin::unspecified(src)).unwrap_err());
        assert!(msg.contains("duplicate impl type variable"), "{src}: {msg}");
    }
    parse_sig(Origin::unspecified("impl<'a, 'b> T for ('a, 'b)")).unwrap();
}

// one level of `(1 + …)` costs four of the limit
#[test]
fn a_parenthesized_sum_costs_four_levels() {
    let nest = |n: usize| format!("{}1{}", "(1 + ".repeat(n), ")".repeat(n));
    let n = max_nesting() / 4 - 1;
    parse_one(&nest(n)).unwrap();
    assert!(parse_one(&nest(n + 1)).is_err());
}

/// The nesting limit is reported where it was hit, with the line and a
/// caret, not at the outermost bracket.
#[test]
fn the_nesting_limit_is_reported_where_hit() {
    let src = format!(
        "let x = {}1{}",
        "{a: ".repeat(max_nesting() + 10),
        "}".repeat(max_nesting() + 10)
    );
    let msg = format!("{:#}", parse_one(&src).unwrap_err());
    assert!(msg.contains("nesting too deep") && msg.contains('^'), "{msg}");
    assert!(!msg.contains("column: 9\n"), "{msg}");
}

/// A failure inside a call's arguments or an index is reported there, not
/// at the callee: a `(` or `[` right after a term commits to the suffix.
#[test]
fn a_suffix_reports_its_own_failure() {
    let msg = parse_program("let f = |#a, #b| a + b;\nf(#a: 1, #b 2)");
    assert!(msg.contains("line: 2, column: 13"), "{msg}");
    let msg = parse_program("let a = [1];\nlet y = a[#x];\ny");
    assert!(msg.contains("line: 2, column: 11"), "{msg}");
}

/// The regex highlighters keep their own keyword lists: each names every
/// construct keyword and the contextual ones the grammar reads as keywords,
/// and the book's names every reserved type name.
#[test]
fn editor_keyword_lists_name_every_keyword() {
    fn between<'a>(src: &'a str, open: &str, close: &str) -> &'a str {
        let start = src.find(open).unwrap_or_else(|| panic!("no {open:?}")) + open.len();
        &src[start..start + src[start..].find(close).unwrap()]
    }
    let emacs = include_str!("../../../../ide/editors/emacs/graphix-mode.el");
    let vim = include_str!("../../../../ide/editors/vim/syntax/graphix.vim");
    let vscode =
        include_str!("../../../../ide/editors/vscode/syntaxes/graphix.tmLanguage.json");
    let vscode_words: Vec<&str> = between(vscode, "\"keywords\": {", "\"constants\"")
        .split("\\\\b(")
        .skip(1)
        .flat_map(|g| g[..g.find(")\\\\b").unwrap()].split('|'))
        .collect();
    let book = include_str!("../../../../book/theme/graphix-highlight.js");
    let book_words = |list: &str| -> Vec<&str> {
        between(book, &format!("const {list} ="), ";")
            .split(|c: char| c.is_whitespace() || c == '"' || c == '+')
            .filter(|w| !w.is_empty())
            .collect()
    };
    let book_types = book_words("TYPES");
    let lists: [(&str, Vec<&str>); 4] = [
        (
            "graphix-mode.el",
            between(emacs, "(let ((keywords '(", ")")
                .split_whitespace()
                .map(|w| w.trim_matches('"'))
                .collect(),
        ),
        (
            "graphix.vim",
            between(vim, "syntax keyword graphixKeyword ", "\n")
                .split_whitespace()
                .collect(),
        ),
        ("graphix.tmLanguage.json", vscode_words),
        ("graphix-highlight.js", book_words("KEYWORDS")),
    ];
    let contextual = [
        "val", "with", "as", "throws", "for", "abort", "flush", "dynamic", "sig",
        "source",
    ];
    let construct = KEYWORDS
        .iter()
        .filter_map(|(w, k)| matches!(k, Keyword::Construct).then_some(*w));
    for w in construct.chain(contextual) {
        for (file, words) in &lists {
            assert!(
                words.contains(&w),
                "{file} does not name the keyword {w}: {words:?}"
            );
        }
    }
    let type_names = KEYWORDS.iter().filter_map(|(w, k)| {
        (matches!(k, Keyword::Reserved) && w.starts_with(char::is_uppercase))
            .then_some(*w)
    });
    for w in type_names {
        assert!(
            book_types.contains(&w),
            "graphix-highlight.js does not name the type {w}: {book_types:?}"
        );
    }
}

#[test]
fn printed_scalars_stay_in_data_reader() {
    for src in [
        "2020-01-01 00:00:00.123456789 UTC",
        "1.5s",
        "1.µs",
        "2.m",
        "30.m",
        "1.h",
        "1.d",
        "100000000000000000000",
        "-100000000000000000000",
    ] {
        assert!(parse_literal_value(src).is_some(), "{src}");
        assert!(parse_one(src).is_err(), "{src}");
    }
    // a whole float past i64 prints with its point, which the integer reader
    // leaves to the float literal
    assert_eq!(parse_literal_value("100000000000000000000.0"), Some(Value::F64(1e20)));
    let a = parse_literal_value("[-100000000000000000000.0, 100000000000000000000.]");
    assert!(a.is_some() && a == parse_literal_value("[-1e20, 1e20]"), "{a:?}");
    assert!(matches!(parse_literal_value("NaN"), Some(Value::F64(n)) if n.is_nan()));
    assert_eq!(parse_literal_value("-inf"), Some(Value::F64(f64::NEG_INFINITY)));
    assert!(parse_literal_value("[NaN,").is_none());
    assert_eq!(parse_one("inf").unwrap(), refx("inf"));
}

#[test]
fn source_error_does_not_expect_printed_data() {
    let message = parse_program("let x = ;");
    assert_eq!(
        message,
        r####"at line: 1, column: 9 in module /test: Parse error at line: 1, column: 9
Unexpected `;`
Expected #[, mod, pub, use, catch, try, until, type, trait, impl, let, `&`, `|`, `'`, `*`, package, self, super, a name, `!`, a raw string, [<, `[`, select, seqq, seq, on, fresh, '`', cast, never, live, await, any, """, `"`, `{`, `(`, `-`, a value or a type name

    let x = ;
            ^"####
    );
}

// A word or a literal run into what follows names what it ran into.
#[test]
fn a_failure_after_a_whole_word_names_what_follows() {
    for (src, c) in [
        ("let x = 2.s", 's'),
        ("let x = sys::time::after_idle(100.ms, 0)", 'm'),
        ("let x = 1.0f32", 'f'),
        ("let x = 1;\nselect x { 0if true => 1, _ => 2 }", 'i'),
        ("let x = 1;\nselect x { 1.5x => 1, _ => 0 }", 'x'),
        ("seq { try { 1 } withx(e) { 2 } }", 'x'),
        ("type A;\nval-1make: fn(x: i64) -> A", 'm'),
    ] {
        let s = summary(parse(vfs(src)));
        assert!(s.starts_with(&format!("Unexpected `{c}`\n")), "{src}: {s}");
    }
    let s = summary(parse_fn_type("fnx(x: i64) -> i64"));
    assert!(s.starts_with("Unexpected `x`\n"), "{s}");
}

// A word that needs whitespace after it, run into what follows, says so.
#[test]
fn a_word_run_into_what_follows_expects_whitespace() {
    for (src, c) in [
        ("traitCast {\n    val x: fn(self) -> i64\n}", 'C'),
        ("valx: i64", 'x'),
        ("typeT = i64", 'T'),
        ("pub usea", 'a'),
        ("type T = i64;\nimpl Show for. T", '.'),
    ] {
        let s = summary(parse_sig(Origin::unspecified(src)));
        assert_eq!(s, format!("Unexpected `{c}`\nExpected whitespace\n"), "{src}");
    }
}

// A failure at a point where nothing was said still says something.
#[test]
fn a_report_is_never_empty() {
    let g = state::State::new(Mode::Labels(4));
    let pos = SourcePosition { line: 1, column: 5 };
    let p = g.report("let x", pos, Some(&g.labels));
    assert_eq!(p.summary, "the parser could not continue past this point");
}

/// Knots a quick parse of `text`'s statements enters, parsed or not.
fn knots(text: &str) -> usize {
    let mut i = Input::new(text, Mode::Quick, false, false);
    let _ = statements(&mut i, &|i| i.eof());
    i.g.knots
}

// An attribute's arguments are read once where a lookahead read them
// first, so nesting attributes costs what nesting anything else does.
#[test]
fn nested_attribute_arguments_parse_once() {
    let nest = |head: &str, inner: &str, tail: &str, n: usize| {
        format!("let x = 1;\nlet s = {}{inner}{}", head.repeat(n), tail.repeat(n))
    };
    let shapes = [
        ("{ #[a(", "1", ")] x: 1 }"),
        ("{ #[a(", "1", ")] x; y }"),
        ("select x{ #[a(", "1", ")] _ => 1 }"),
        ("{ #[a(", "1 +", ")] x: 1 }"),
    ];
    for (head, inner, tail) in shapes {
        let small = knots(&nest(head, inner, tail, 8));
        let large = knots(&nest(head, inner, tail, 16));
        assert!(large < 3 * small, "{head}{inner}: {small} knots at 8, {large} at 16");
    }
    for (head, inner, tail) in &shapes[..3] {
        assert!(parse(vfs(&nest(head, inner, tail, 40))).is_ok(), "{head}");
    }
    let msg = parse_program(&nest("{ #[a(", "1 +", ")] x: 1 }", 40));
    assert!(msg.contains("Parse error at line: 2, column: 252\nUnexpected `)`"), "{msg}");
}

/// Every node's `[pos, end)`, its decorations' attribute arguments'
/// included, in preorder.
fn spans(e: &Expr, out: &mut Vec<(SourcePosition, Option<SourcePosition>)>) {
    out.push((e.pos, e.end.get()));
    for a in e.dec.iter().flat_map(|d| d.attrs.iter()) {
        a.args.iter().for_each(|e| spans(e, out))
    }
    e.for_each_child(&mut |c| spans(c, out))
}

/// A parse of `text` as data a comparison reads: the tree with its spans,
/// or the failure's message.
fn outcome(text: &str) -> String {
    match parse(vfs(text)) {
        Err(e) => format!("{e:#}"),
        Ok(exprs) => {
            let mut s = Vec::new();
            exprs.iter().for_each(|e| spans(e, &mut s));
            format!("{exprs:?}\n{s:?}")
        }
    }
}

// Reading an attribute once decides and reports what reading it again
// does: every cut, deletion and stray closer of programs that nest them.
#[test]
fn a_remembered_attribute_parses_as_read_again() {
    let nest = |head: &str, inner: &str, tail: &str| {
        format!(
            "let x = 1;\nlet s = {{a: 1}};\nlet y = {}{inner}{}",
            head.repeat(4),
            tail.repeat(4)
        )
    };
    let programs = [
        nest("{ #[a(", "1", ")] x: 1 }"),
        nest("{ #[a(", "1", ")]\n// c\n x; y }"),
        nest("select x{ #[a(", "1", ")] _ => 1 }"),
        nest("{ #[a(", "1", ")] x => 1 }"),
        nest("{ #[b] #[a(", "[1, 2]", ", 3)] (s) with a: 1 }"),
        "let y = { #[a({ #[b(select x{ #[c([1, 2])] _ => 1 }, 2)] x: 1 })] x; y };\n\
         let w = m{ #[e(\"s\")] k };\nlet v = select x{ #[f({ #[g] x: 1 })] _ => 0 }"
            .to_string(),
    ];
    let both = |text: &str| {
        let remembered = outcome(text);
        input::FORGET.set(true);
        let read_again = outcome(text);
        input::FORGET.set(false);
        assert_eq!(remembered, read_again, "{text}");
    };
    for p in &programs {
        let at: Vec<usize> = p.char_indices().map(|(n, _)| n).collect();
        for &n in &at {
            both(&p[..n]);
            let next = p[n..].chars().next().unwrap().len_utf8();
            both(&format!("{}{}", &p[..n], &p[n + next..]));
            for c in [")", "}", "]", "+"] {
                both(&format!("{}{c}{}", &p[..n], &p[n..]));
            }
        }
    }
}

// A block's first statement is a knot deeper than a struct's first field,
// so arguments a lookahead read at the field's depth fit the limit there
// and not in the block.
#[test]
fn an_attribute_read_once_counts_as_deep_as_where_it_stands() {
    let nest = |n: usize, tail: &str| {
        format!("let y = {{ #[a({}1 + 1 + 1{})] {tail} }}", "(".repeat(n), ")".repeat(n))
    };
    assert!(parse(vfs(&nest(330, "x: 1"))).is_ok());
    assert!(parse(vfs(&nest(329, "x; y"))).is_ok());
    let msg = parse_program(&nest(330, "x; y"));
    assert!(msg.contains("Parse error at line: 1, column: 684\n"), "{msg}");
}

// Reading an attribute once puts the nesting limit where reading it again
// does: in an attribute a block reads after a lookahead did, and where a
// map access's probe met the limit in an attribute the arm reads again.
#[test]
fn a_remembered_attribute_meets_the_limit_where_read_again() {
    let shapes = [
        ("let x = 1;\nlet y = { #[a({ #[b(", "(", "-x", ")", ")] x; z })] y; w }"),
        ("let x = 1;\nlet m = 1;\nselect x{ #[a(m{ ", "[", "1", "]", " })] _ => 1 }"),
        ("let x = 1;\nlet m = 1;\nselect x{ #[a(m{ ", "(", "1", ")", " })] _ => 1 }"),
    ];
    let read_again = |text: &str| {
        input::FORGET.set(true);
        let o = outcome(text);
        input::FORGET.set(false);
        o
    };
    for (head, open, inner, close, tail) in shapes {
        let text = |n: usize| {
            format!("{head}{}{inner}{}{tail}", open.repeat(n), close.repeat(n))
        };
        let parses = |n: usize| {
            input::FORGET.set(true);
            let ok = parse(vfs(&text(n))).is_ok();
            input::FORGET.set(false);
            ok
        };
        let (mut deepest, mut refused) = (1, max_nesting());
        while deepest + 1 < refused {
            let n = (deepest + refused) / 2;
            match parses(n) {
                true => deepest = n,
                false => refused = n,
            }
        }
        assert!(deepest > 100, "{head}: {deepest}");
        for n in [deepest, refused] {
            assert_eq!(outcome(&text(n)), read_again(&text(n)), "{head}: {n}");
        }
    }
}

// Where a map access's probe meets the limit inside nested attributes, the
// arms read them again at a shallower depth, each once a depth: past the
// probe's limit (about 145 levels) the cost stays polynomial.
#[test]
fn nested_attributes_past_a_probes_limit_are_read_once_a_depth() {
    let nest = |n: usize| {
        format!(
            "let x = 1;\nlet s = {}1{}",
            "select x{ #[a(".repeat(n),
            ")] _ => 1 }".repeat(n)
        )
    };
    for n in [160, 300] {
        let k = knots(&nest(n));
        assert!(k < 1_000_000, "{n}: {k} knots");
        assert!(parse(vfs(&nest(n))).is_ok(), "{n}");
    }
}

// A map access's probe reads a select's arms as expressions, at more knots
// a level than the patterns they are; the probe's nesting refusal leaves
// the arms to the select.
#[test]
fn a_deep_pattern_after_an_unspaced_select_brace_parses() {
    let p = format!("{}x{}", "[".repeat(400), "]".repeat(400));
    for brace in ["v{", "v {"] {
        let src = format!("let v = 1;\nselect {brace} {p} => 1, _ => 0 }}");
        assert!(parse(vfs(&src)).is_ok(), "{brace}");
    }
}

/// `n` selects, each after a map access's probe, the next in the splice of
/// the string pattern of its first arm: `open` and `close` around each.
fn string_pattern_nest(open: &str, close: &str, n: usize) -> String {
    format!("{}1{}", open.repeat(n), close.repeat(n))
}

const STRING_PATTERNS: [(&str, &str); 2] =
    [("select x{ \"[", "]\" => 1 }"), ("select x{ \"\"\"\\[", "]\"\"\" => 1 }")];

// A select's arms read a string pattern's splice once, though the probe of
// a map access read it first: selects nested in the splices of their
// patterns cost what nesting anything else does, as source and as the data
// `str::parse` reads.
#[test]
fn string_patterns_after_a_probe_parse_once() {
    let data_knots = |text: &str| {
        let mut i = Input::new(text, Mode::Quick, true, false);
        let _ = expr(&mut i);
        i.g.knots
    };
    for (open, close) in STRING_PATTERNS {
        let source =
            |n| format!("let x = 1;\nlet y = {}", string_pattern_nest(open, close, n));
        let (small, large) = (knots(&source(9)), knots(&source(18)));
        assert!(large < 3 * small, "{open}: {small} knots at 9, {large} at 18");
        assert!(large < 2_000, "{open}: {large} knots at 18");
        let data = |n| string_pattern_nest(open, close, n);
        let (small, large) = (data_knots(&data(9)), data_knots(&data(18)));
        assert!(large < 3 * small, "{open}: {small} data knots at 9, {large} at 18");
        assert!(large < 2_000, "{open}: {large} data knots at 18");
    }
}

// Reading an expression once decides and reports what reading it again
// does: every cut, deletion and stray closer of programs whose string
// patterns and attributes a probe read first.
#[test]
fn a_remembered_expression_parses_as_read_again() {
    let mut programs: Vec<String> = STRING_PATTERNS
        .iter()
        .map(|(open, close)| {
            format!("let x = 1;\nlet y = {}", string_pattern_nest(open, close, 3))
        })
        .collect();
    programs.extend([
        "let x = 1;\nlet m = 1;\nlet y = select x{ \"[m{\"[x]\"}]\" => 1, _ => 0 }"
            .to_string(),
        "let x = 1;\nlet y = select x{ #[a(\"[x]\")] \"[#[b] 1]\" => 1 }".to_string(),
        "let x = 1;\nlet y = select x{ \"[{ #[a(1)] x: 1 }]\" if x => 1 }".to_string(),
    ]);
    let both = |text: &str| {
        let remembered = outcome(text);
        input::FORGET.set(true);
        let read_again = outcome(text);
        input::FORGET.set(false);
        assert_eq!(remembered, read_again, "{text}");
    };
    for p in &programs {
        let at: Vec<usize> = p.char_indices().map(|(n, _)| n).collect();
        for &n in &at {
            both(&p[..n]);
            let next = p[n..].chars().next().unwrap().len_utf8();
            both(&format!("{}{}", &p[..n], &p[n + next..]));
            for c in [")", "}", "]", "+", "\""] {
                both(&format!("{}{c}{}", &p[..n], &p[n..]));
            }
        }
    }
}

// Reading an expression once puts the nesting limit where reading it again
// does: in a string pattern's splice the probe read at more knots a level
// than the arm reads it.
#[test]
fn a_remembered_expression_meets_the_limit_where_read_again() {
    let read_again = |text: &str| {
        input::FORGET.set(true);
        let o = outcome(text);
        input::FORGET.set(false);
        o
    };
    for (open, close) in STRING_PATTERNS {
        let mut refused = 0;
        for n in (200..340).step_by(3) {
            let inner = format!("{}x{}", "(".repeat(n), ")".repeat(n));
            let text =
                format!("let x = 1;\nlet y = {}", string_pattern_nest(open, close, 1))
                    .replace("1]", &format!("{inner}]"));
            let o = outcome(&text);
            refused += o.contains("nesting too deep") as usize;
            assert_eq!(o, read_again(&text), "{open}: {n}");
        }
        assert!(refused > 0 && refused < 47, "{open}: {refused}");
    }
}

// a type definition's fields and members take comments, at any depth of
// fields and members, and the parse keeps each beside what it describes
#[test]
fn type_definitions_keep_comments_on_fields_and_members() {
    let src = "type C = {\n    // where\n    port: i64, // the port\n    mode: [\n        `Fast, // quick\n        Named\n        // below\n    ]\n};\n0";
    let exprs = parse(vfs(src)).unwrap();
    let ExprKind::TypeDef(td) = &exprs[0].kind else { panic!("{:?}", exprs[0]) };
    let TypeDefBody::Alias(body) = &td.body else { panic!("{td:?}") };
    let mut notes = vec![];
    td.notes.each_in(body, &mut |n| {
        notes.push(n.map(|n| {
            let (above, eol) = (texts(n.comments.above.lines()), n.comments.eol.text());
            format!("{above:?} {eol:?} {:?}", texts(n.below.lines()))
        }))
    });
    // canonical order: the fields by name, mode's members after mode, a
    // named type before a variant
    assert_eq!(
        notes,
        [
            None,
            Some(r#"[] None [" below"]"#.to_string()),
            Some(r#"[] Some(" quick") []"#.to_string()),
            Some(r#"[" where"] Some(" the port") []"#.to_string()),
        ]
    );
}

// the lines below a union's last item, a nested union, go below the
// member written last
#[test]
fn lines_below_a_nested_union_go_below_its_last_member() {
    let src = "type T = [\n    `A,\n    [`B, `C]\n    // below\n];\n0";
    let exprs = parse(vfs(src)).unwrap();
    let ExprKind::TypeDef(td) = &exprs[0].kind else { panic!("{:?}", exprs[0]) };
    let TypeDefBody::Alias(body) = &td.body else { panic!("{td:?}") };
    let mut notes = vec![];
    td.notes.each_in(body, &mut |n| notes.push(n.map(|n| texts(n.below.lines()))));
    assert_eq!(notes, [None, None, Some(vec![literal!(" below")])]);
}

// a refused comment is reported where it stands, not where its list closes
#[test]
fn a_refused_comment_is_reported_where_it_stands() {
    for (src, at) in [
        ("let x: [\n `A, // c\n `B\n] = `A;\nx", "line: 2, column: 6"),
        ("let x: {\n // c\n a: i64\n} = { a: 1 };\nx", "line: 2, column: 2"),
        ("let x: [\n `A,\n `B\n // c\n] = `A;\nx", "line: 4, column: 2"),
        ("type T = [\n i64, // c\n string\n];\n0", "line: 2, column: 7"),
        ("type T = [\n // c\n];\n0", "line: 2, column: 2"),
        ("type T = {\n // c\n};\n0", "line: 2, column: 2"),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(&format!("Parse error at {at}")), "{src}: {msg}");
    }
}

// a type list's refusal leads with its reason, where it was read, and
// says it once
#[test]
fn a_refused_type_list_leads_with_its_reason() {
    for (src, at, why) in [
        (
            "let x: {a: i64, a: string} = never();\n0",
            "line: 1, column: 27",
            "struct field names must be unique",
        ),
        (
            "type T = {};\n0",
            "line: 1, column: 12",
            "a struct type has at least one field",
        ),
        (
            "type T = [\n  `A,\n  // c\n  `A\n];\n0",
            "line: 4, column: 3",
            "a comment in a union describes one of two or more members",
        ),
        (
            "type T = [\n  [`B, `C\n    // below\n  ],\n  `A\n];\n0",
            "line: 2, column: 8",
            "comments below a nested union's last member have no place in the \
             union that holds it",
        ),
        (
            "let x: [\n `A, // c\n `B\n] = `A;\nx",
            "line: 2, column: 6",
            "a comment in a type stands only in a type definition, beside a field \
             or a union member outside any type argument, payload or function type",
        ),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(&format!("Parse error at {at}\n{why}")), "{src}: {msg}");
        assert_eq!(msg.matches(why).count(), 1, "{src}: {msg}");
    }
}

// a comment stands in a type only beside a type definition's field or
// variant or named type, which keeps it as written
#[test]
fn a_comment_elsewhere_in_a_type_is_refused() {
    let anywhere = "a comment in a type stands only in a type definition";
    let member = "a comment in a union stands beside a variant or a named type";
    for (src, note) in [
        ("let x: {\n a: i64, // c\n b: i64\n} = { a: 1, b: 2 };\nx", anywhere),
        ("let x: [\n `A, // c\n `B\n] = `A;\nx", anywhere),
        ("|x: {\n // c\n a: i64\n}| x.a", anywhere),
        ("type T = [`A({\n x: i64, // c\n y: i64\n}), `B];\n0", anywhere),
        ("type T = Array<{\n x: i64, // c\n y: i64\n}>;\n0", anywhere),
        ("type T = fn(x: {\n a: i64 // c\n}) -> i64;\n0", anywhere),
        ("type T = [\n i64, // c\n string\n];\n0", member),
        ("type T = [\n // c\n null,\n `A\n];\n0", member),
        ("type T = [\n i64,\n string\n // c\n];\n0", member),
        (
            "type T = [\n `A, // a\n `A,\n `B\n];\n0",
            "a commented member merges with another member of the union",
        ),
        (
            "type T = [\n `A // a\n];\n0",
            "a comment in a union describes one of two or more members",
        ),
        ("type T = [\n // c\n];\n0", "a comment here has no member to describe"),
        (
            "type T = [\n [\n `A,\n `B\n // below\n ],\n `C\n];\n0",
            "comments below a nested union's last member have no place",
        ),
        ("type T = {\n // c\n};\n0", "a comment here has no field to describe"),
    ] {
        let msg = parse_program(src);
        assert!(msg.contains(note), "{src}: {msg}");
    }
}

/// A value literal's strings read netidx's `\u{hex}`; graphix's own strings
/// do not.
#[test]
fn unicode_escape_reads_in_value_literals_alone() {
    let error = |s: &str| ExprKind::Constant(Value::error(arcstr::ArcStr::from(s)));
    assert_eq!(parse_one(r#"error:"\u{41}""#).unwrap(), error("A").to_expr_nopos());
    assert_eq!(parse_one(r#"error:"\u{1}""#).unwrap(), error("\u{1}").to_expr_nopos());
    let msg = |s: &str| format!("{:#}", parse_one(s).unwrap_err());
    let own = msg(r#""\u{41}""#);
    let want = "column: 3\nUnexpected `u`\n\
                Expected `n`, `r`, `t`, `0`, `\"`, `\\`, `[` or `]`\n";
    assert!(own.contains(want), "{own}");
    for s in [r#"error:"\u{d800}""#, r#"error:"\u{4g}""#, r#"error:"\u41""#] {
        assert!(parse_one(s).is_err(), "{s}")
    }
}

/// A union's members are told apart as written, a variable by its name
/// and bounds: two function types of other variables are two members,
/// and a member written twice is one.
#[test]
fn written_union_members_are_one_by_variable_name() {
    let members = |src: &str| match &parse_type(src).unwrap() {
        Type::Set(ms) => ms.len(),
        _ => 1,
    };
    for (src, n) in [
        ("[fn(x: 'c) -> i64, fn(x: 'd) -> i64]", 2),
        ("[fn(x: 'c) -> 'd, fn(x: 'd) -> 'c]", 2),
        ("[fn(x: 'c) -> 'c, fn(x: 'c) -> 'd]", 2),
        ("[Array<fn(x: 'c) -> i64>, Array<fn(x: 'd) -> i64>]", 2),
        ("[{g: fn(x: 'c) -> i64}, {g: fn(x: 'd) -> i64}]", 2),
        ("[fn<'a: Number>(x: 'a) -> 'a, fn<'a: Int>(x: 'a) -> 'a]", 2),
        ("[fn<'a: Number>(x: 'a) -> 'a, fn<'b: Number>(x: 'b) -> 'b]", 2),
        ("[fn(x: 'c) -> 'd, null, fn(x: 'c) -> 'd]", 2),
        ("[fn(x: 'c) -> i64, fn(x: 'c) -> i64]", 1),
        ("[fn<'a: Number>(x: 'a) -> 'a, fn<'a: Number>(x: 'a) -> 'a]", 1),
        ("[('c, 'd), ('c, 'd)]", 1),
        ("[Array<'c>, Array<'c>]", 1),
        ("['c, 'c]", 1),
        ("['c, 'd]", 2),
    ] {
        assert_eq!(members(src), n, "{src}")
    }
}

#[test]
fn expected_separator_is_independent_of_space_and_length() {
    for src in ["let a = [1", "let a = [1 ", "let a = [1, 2"] {
        let msg = parse_program(src);
        assert!(msg.contains("`,` or `]`"), "{src}: {msg}");
    }
    for src in ["let x = 1)", "let x = 1 )"] {
        let msg = parse_program(src);
        assert!(msg.contains("`;` or end of input"), "{src}: {msg}");
    }
}

#[test]
fn misplaced_labeled_argument_is_reported_at_its_hash() {
    let why = lambdaexp::LABELED_FIRST;
    for (src, col) in [
        ("let r = g(1, #a: 2);\nr", 14),
        ("let f = |x, #a = 1| x;\nf", 13),
        ("let f: fn(x: i64, #a: i64) -> i64 = g;\nf", 19),
    ] {
        let msg = parse_program(src);
        assert!(
            msg.contains(&format!("Parse error at line: 1, column: {col}\n{why}\n")),
            "{src}: {msg}"
        );
        assert_eq!(msg.matches(why).count(), 1, "{src}: {msg}");
    }
}

#[test]
fn committed_constructs_report_what_was_expected() {
    let generic = "the parser could not continue past this point";
    for (src, unexp) in [
        ("let s = {a: (1 + }; s", Some("Unexpected `}`")),
        ("let x = {a: {a: 1 +}}", Some("Unexpected `}`")),
        ("let x = 1; x <- (1 + ; x", Some("Unexpected `;`")),
        ("let x = 1; x <- f(1,, 2); x", Some("Unexpected `,`")),
        ("let s = \"a [1 + ] b\"; s", None),
        ("let f = |x| -> Array<i64 [x]; f(1)", Some("Unexpected `[`")),
        ("let t = 1; let s = seq (t + ) { 1 }; s", Some("Unexpected `)`")),
    ] {
        let msg = parse_program(src);
        assert!(!msg.contains(generic), "{src}: {msg}");
        if let Some(unexp) = unexp {
            assert!(msg.contains(unexp), "{src}: {msg}");
        }
        assert!(msg.contains("Expected "), "{src}: {msg}");
    }
    let splice = parse_program("let s = \"a [1 + ] b\"; s");
    assert!(splice.contains("write `\\[`"), "{splice}");
}

#[test]
fn failed_literals_do_not_leak_unrelated_diagnostics() {
    let msg = parse_program("let x = 5ms;\nx");
    assert!(msg.contains("Unexpected `m`\n"), "{msg}");
    assert!(!msg.contains("integer literal"), "{msg}");
    assert!(!msg.contains("Expected .."), "{msg}");
    let msg = parse_program("let x = 99999999999999999999;\nx");
    assert!(!msg.contains("expected int"), "{msg}");
    assert!(!msg.contains("Unexpected integer literal"), "{msg}");
    let msg = parse_program("let x = [1, 2];\nx[99999999999999999999]");
    assert!(!msg.contains("expected int"), "{msg}");
}

#[test]
fn template_escapes_report_after_backslash() {
    let msg = parse_program("let s = \"\"\"a\\qb\"\"\";\ns");
    assert!(
        msg.contains("Parse error at line: 1, column: 14\nUnexpected `q`\n"),
        "{msg}"
    );
    assert!(msg.contains("`[`"), "{msg}");
    let msg = parse_program("let s = \"\"\"a\\]b\"\"\";\ns");
    assert!(msg.contains("Parse error at line: 1, column: 14\nExpected "), "{msg}");
    assert!(msg.contains("`\\]` is not an escape in a \"\"\"template\"\"\""), "{msg}");
}

#[test]
fn construct_keywords_in_binding_positions_are_noted_at_the_word() {
    for (src, col, kw) in [
        ("let f = |abort| 1; 2", 10, "abort"),
        ("let f = |type| 1; 2", 10, "type"),
        ("let (a, select) = (1, 2); a", 9, "select"),
        ("let f = |a| a; f(#type: 1)", 19, "type"),
    ] {
        let msg = parse_program(src);
        assert!(
            msg.contains(&format!("Parse error at line: 1, column: {col}\n")),
            "{src}: {msg}"
        );
        assert!(
            msg.contains(&format!(
                "note: at line: 1, column: {col}: `{kw}` is a reserved word and cannot be used as a name"
            )),
            "{src}: {msg}"
        );
    }
}

#[test]
fn disallowed_doc_comment_names_sig_or_file_kind() {
    let in_sig = "`///` is a doc comment, legal only above an interface item or a trait method; use `//` here";
    let in_gx = "`///` is a doc comment, legal only in a .gxi interface file; a .gx file comments with `//`";
    for src in ["type S = {\n  /// field\n  a: i64\n}", "use m::{\n  /// item\n  a\n}"] {
        let msg = format!("{:#}", parse_sig(Origin::unspecified(src)).unwrap_err());
        assert!(msg.contains(in_sig), "{src}: {msg}");
        assert!(!msg.contains(".gx file"), "{src}: {msg}");
    }
    let dyn_src = "mod m dynamic {\n  sig {\n    type S = {\n      /// field\n      a: i64\n    }\n  };\n  source \"let x = 1\"\n}";
    let msg = parse_program(dyn_src);
    assert!(msg.contains(in_sig), "{msg}");
    assert!(!msg.contains(".gx file"), "{msg}");
    let gx_src = "let a = [\n  /// elem\n  1\n]";
    let msg = parse_program(gx_src);
    assert!(msg.contains(in_gx), "{msg}");
}

#[test]
fn dynamic_module_without_sandbox_does_not_expect_sandbox() {
    let msg = parse_program("mod m dynamic {\n  source \"let x = 1\"\n}");
    assert!(msg.contains("Expected sig"), "{msg}");
    assert!(!msg.contains("sandbox"), "{msg}");
}

#[test]
fn bare_self_in_use_path_is_refused() {
    for src in ["use self", "use m::self", "use m::{a::self}"] {
        let msg = parse_program(src);
        assert_leads_once(&msg, "`self` outside a use group", src);
    }
    let msg = parse_program("use {self}");
    assert_leads_once(
        &msg,
        "`self` in a use group needs a path before `{..}`",
        "use {self}",
    );
    assert!(parse_one("use m::{self, a}").is_ok());
}

#[test]
fn trait_method_accepts_comment_after_attribute() {
    let e = parse_one(
        "trait Show {\n  #[pure]\n  // above show\n  val show: fn(self) -> string\n}",
    )
    .unwrap();
    let ExprKind::Trait(t) = &e.kind else { panic!("{e:?}") };
    assert_eq!(t.methods[0].attrs.len(), 1);
    assert_eq!(&*t.methods[0].attrs[0].name, "pure");
    assert_eq!(texts(t.methods[0].comments.lines()), [literal!(" above show")]);
}

#[test]
fn blank_strings_and_comments_blanks_only_literals_and_comments() {
    // Plain strings with escapes and interpolations keep code inside `[..]`.
    assert_eq!(
        blank_strings_and_comments(r#"let s = "hi \"[x + 1]\""; s"#),
        r#"let s = "     [x + 1]  "; s"#
    );
    // Raw strings blank everything between quotes (preserving delimiters).
    assert_eq!(
        blank_strings_and_comments(r##"let r = r#"a " [x] // b"#; r"##),
        r##"let r = r#"            "#; r"##
    );
    // Template strings blank text and escapes (`\\`, `\"`), keep `\[expr]` code and newlines.
    assert_eq!(
        blank_strings_and_comments("let t = \"\"\"a\\\\b\n\\[x + 1]\"\"\""),
        "let t = \"\"\"    \n\\[x + 1]\"\"\""
    );
    // `//` comments are blanked up to line break, preserving `\n` and `\r\n`, ignoring quotes inside.
    assert_eq!(
        blank_strings_and_comments("let a = 1; // \"unclosed\r\nlet b = 2 // end"),
        "let a = 1;             \r\nlet b = 2       "
    );
    // An identifier ending in `r` before a string is not a raw string opener.
    assert_eq!(blank_strings_and_comments("let r = bar(\"x\");"), "let r = bar(\" \");");
}

#[test]
fn unnamed_positional_fn_param_types_round_trip() {
    for src in [
        "fn(i64) -> i64",
        "fn((i64, i64)) -> i64",
        "fn(_) -> i64",
        "fn('a) -> 'a",
        "fn(x: 'a, f: fn('a) -> 'b) -> 'b",
        "fn(fn('a) -> 'b, 'a) -> 'b",
        "fn(#a: i64, string, x: bool) -> null",
        "fn(?#a: i64, Array<string>, @args: f64) -> bool",
        "fn(&i64, &mut string) -> i64",
        "fn(m::T, self::U, package::V, super::W) -> i64",
        "fn(i64: string, i64) -> bool",
        "fn(self, i64) -> self",
    ] {
        let t =
            parse_type(src).unwrap_or_else(|e| panic!("failed to parse `{src}`: {e}"));
        let printed = format!("{t}");
        assert_eq!(printed, src, "printed form of `{src}`");
        let reparsed = parse_type(&printed)
            .unwrap_or_else(|e| panic!("failed to reparse `{printed}`: {e}"));
        assert_eq!(t, reparsed, "round-trip of `{src}`");
    }
    let parsed = parse_type("fn((i64, i64), x: string) -> bool").unwrap();
    let Type::Fn(ft) = &parsed else {
        panic!("expected fn type");
    };
    assert_eq!(ft.args.len(), 2);
    assert!(matches!(&ft.args[0].kind, FnArgKind::Positional { name: None }));
    assert!(
        matches!(&ft.args[1].kind, FnArgKind::Positional { name: Some(n) } if &**n == "x")
    );
    assert!(parse_one("let f: fn((i64, i64)) -> i64 = |(a, b)| a + b").is_ok());

    // Misplaced labeled arg after unnamed positional is still refused.
    assert!(parse_type("fn(i64, #a: string) -> bool").is_err());
    // Reserved word before `:` is still refused as a parameter name.
    let msg = parse_program("type F = fn(let: i64) -> i64;\n0");
    assert_leads_once(&msg, "can't use keyword as a function or variable name", "let:");
    assert!(
        msg.contains("`let` is a reserved word and cannot be used as a name"),
        "{msg}"
    );
    let msg = parse_program("type F = fn(self: i64) -> i64;\n0");
    assert_leads_once(&msg, "can't use keyword as a function or variable name", "self:");
    assert!(
        msg.contains("`self` is a reserved word and cannot be used as a name"),
        "{msg}"
    );
}

#[test]
fn throws_is_reserved_and_throws_prefix_ident_parses() {
    // t-parser-a-03: `throws` is reserved in binding positions, valid in throws clauses.
    for src in ["let throws = 1;\nthrows", "let f = |throws: i64| throws;\nf(1)"] {
        let msg = parse_program(src);
        assert!(
            msg.contains("`throws` is a reserved word and cannot be used as a name"),
            "{src}: {msg}"
        );
    }
    assert!(parse_one("|x: i64| -> i64 throws `A x").is_ok());

    // t-parser-a-02: identifier starting with `throws` after `-> fn(..) -> R` parses and formats.
    let src = "let throws_x = || 1;\nlet f = |x: i64| -> fn() -> i64 throws_x;\nf(1)()";
    assert!(parse(vfs(src)).is_ok(), "{src}");
    let paren = "let f = |x: i64| -> (fn() -> i64) throws_x; f";
    let formatted = crate::expr::format::format_source(
        crate::expr::format::SourceKind::Program,
        paren,
        &crate::expr::format::FormatConfig::default(),
    )
    .expect("formats");
    assert!(parse(vfs(&formatted)).is_ok(), "{formatted}");
}

#[test]
fn connect_target_permits_bare_self_and_refuses_qualified_self() {
    // t-parser-a-04
    assert!(parse_one("*self <- *self + 1").is_ok());
    assert!(parse_one("self <- 1").is_ok());
    let msg = parse_program("self::self <- 1");
    assert!(
        msg.contains("`self` is a reserved word and cannot be used as a name"),
        "{msg}"
    );
    let msg = parse_program("m::self <- 1");
    assert!(
        msg.contains("`self` is a reserved word and cannot be used as a name"),
        "{msg}"
    );
}

#[test]
fn printed_nonfinite_float_map_keys_parse() {
    // t-parser-a-05
    for s in [
        "{f32:-inf => 1, f32:1.0 => 2}",
        "{f32:inf => 1}",
        "{f32:NaN => 1}",
        "{f64:-inf => 1}",
        "{f64:inf => 1}",
        "{f64:NaN => 1}",
    ] {
        assert!(parse_literal_value(s).is_some(), "failed to parse {s}");
    }
}

#[test]
fn nested_typed_literal_braces_parse_in_linear_time() {
    // t-parser-a-01: 30-deep nested blocks/maps must not backtrack exponentially.
    let n = 30;
    let block_src = format!("{}{}{}", "{ i64:1 + ".repeat(n), "i64:1", "; 0 }".repeat(n));
    let t0 = std::time::Instant::now();
    assert!(parse_one(&block_src).is_ok());
    assert!(
        t0.elapsed() < std::time::Duration::from_secs(2),
        "block parse took {:?}",
        t0.elapsed()
    );
    let map_src = format!("{}{}{}", "{ f32:1.0 => ".repeat(n), "1", " }".repeat(n));
    let t1 = std::time::Instant::now();
    assert!(parse_literal_value(&map_src).is_some());
    assert!(
        t1.elapsed() < std::time::Duration::from_secs(2),
        "map parse took {:?}",
        t1.elapsed()
    );
}
