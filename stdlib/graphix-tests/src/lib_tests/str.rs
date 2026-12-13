use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, is, prints, refused},
};
use netidx::subscriber::Value;

const STR_STARTS_WITH: &str = r#"
  str::starts_with(#pfx:"foo", "foobarbaz")
"#;

run!(str_starts_with, STR_STARTS_WITH, |v: Result<&Value>| {
    match v {
        Ok(Value::Bool(true)) => true,
        _ => false,
    }
});

const STR_ENDS_WITH: &str = r#"
  str::ends_with(#sfx:"baz", "foobarbaz")
"#;

run!(str_ends_with, STR_ENDS_WITH, |v: Result<&Value>| {
    match v {
        Ok(Value::Bool(true)) => true,
        _ => false,
    }
});

const STR_CONTAINS: &str = r#"
  str::contains(#part:"bar", "foobarbaz")
"#;

run!(str_contains, STR_CONTAINS, |v: Result<&Value>| {
    match v {
        Ok(Value::Bool(true)) => true,
        _ => false,
    }
});

const STR_STRIP_PREFIX: &str = r#"
  str::strip_prefix(#pfx:"foo", "foobarbaz")
"#;

run!(str_strip_prefix, STR_STRIP_PREFIX, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "barbaz",
        _ => false,
    }
});

const STR_STRIP_SUFFIX: &str = r#"
  str::strip_suffix(#sfx:"baz", "foobarbaz")
"#;

run!(str_strip_suffix, STR_STRIP_SUFFIX, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "foobar",
        _ => false,
    }
});

const STR_TRIM: &str = r#"
  str::trim(" foobarbaz ")
"#;

run!(str_trim, STR_TRIM, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "foobarbaz",
        _ => false,
    }
});

const STR_TRIM_START: &str = r#"
  str::trim_start(" foobarbaz ")
"#;

run!(str_trim_start, STR_TRIM_START, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "foobarbaz ",
        _ => false,
    }
});

const STR_TRIM_END: &str = r#"
  str::trim_end(" foobarbaz ")
"#;

run!(str_trim_end, STR_TRIM_END, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == " foobarbaz",
        _ => false,
    }
});

const STR_REPLACE: &str = r#"
  str::replace(#pat:"foo", #rep:"baz", "foobarbazfoo")
"#;

run!(str_replace, STR_REPLACE, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "bazbarbazbaz",
        _ => false,
    }
});

const STR_DIRNAME: &str = r#"
  str::dirname("/foo/bar/baz")
"#;

run!(str_dirname, STR_DIRNAME, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "/foo/bar",
        _ => false,
    }
});

// A join whose first part is empty keeps its separator, and a split
// joins back to its source.
const STR_JOIN_EDGES: &str = r#"
  (str::join(#sep: ",", "", "b"), str::join(#sep: "/", str::split(#pat: "/", "/usr/bin")))
"#;

run!(str_join_edges, STR_JOIN_EDGES, prints(r#"[",b", "/usr/bin"]"#));

// A path with no parent has no dirname, and one a level below the root
// has the root; a trailing `/` names an empty leaf (netidx paths, not
// POSIX), so its dirname is the path before it.
const STR_DIRNAME_EDGES: &str = r#"
  (str::dirname("foo"), str::dirname(""), str::dirname("/foo"), str::dirname("/foo/"))
"#;

run!(str_dirname_edges, STR_DIRNAME_EDGES, prints(r#"[null, null, "/", "/foo"]"#));

const STR_BASENAME: &str = r#"
  str::basename("/foo/bar/baz")
"#;

run!(str_basename, STR_BASENAME, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "baz",
        _ => false,
    }
});

const STR_ROW_COL: &str = r#"
  str::row_col("/foo/bar/baz")
"#;

run!(str_row_col, STR_ROW_COL, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => s0 == "bar" && s1 == "baz",
            _ => false,
        },
        _ => false,
    }
});

const STR_ROW_COL_TWO: &str = r#"
  str::row_col("/foo/bar")
"#;

run!(str_row_col_two, STR_ROW_COL_TWO, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => s0 == "foo" && s1 == "bar",
            _ => false,
        },
        _ => false,
    }
});

const STR_ROW_COL_SINGLE: &str = r#"
  str::row_col("/foo")
"#;

run!(str_row_col_single, STR_ROW_COL_SINGLE, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
});

const STR_ROW_COL_ROOT: &str = r#"
  str::row_col("/")
"#;

run!(str_row_col_root, STR_ROW_COL_ROOT, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
});

const STR_ROW_COL_EMPTY: &str = r#"
  str::row_col("")
"#;

run!(str_row_col_empty, STR_ROW_COL_EMPTY, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
});

const STR_JOIN: &str = r#"
  str::join(#sep:"/", "/foo", "bar", ["baz", "zam"])
"#;

run!(str_join, STR_JOIN, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "/foo/bar/baz/zam",
        _ => false,
    }
});

const STR_CONCAT: &str = r#"
  str::concat("foo", "bar", ["baz", "zam"])
"#;

run!(str_concat, STR_CONCAT, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "foobarbazzam",
        _ => false,
    }
});

const STR_ESCAPE: &str = r#"
  str::escape("/foo/bar")
"#;

run!(str_escape, STR_ESCAPE, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "\\/foo\\/bar",
        _ => false,
    }
}; FuseExpect::Jit);

// The defaulted `#esc` marshals the site's compiled default node, so
// the common spelling fuses natively; the escape table is a
// thread-local `FastMemo` entry keyed by the config value.
const STR_ESCAPE_NATIVE: &str = r#"{
  let e = |s: string| { let r = #[native] str::escape(s)$; r };
  e("/foo/bar")
}"#;

run!(str_escape_native, STR_ESCAPE_NATIVE, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "\\/foo\\/bar",
        _ => false,
    }
});

const STR_UNESCAPE: &str = r#"
  str::unescape("\\/foo\\/bar")
"#;

run!(str_unescape, STR_UNESCAPE, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "/foo/bar",
        _ => false,
    }
}; FuseExpect::Jit);

const STR_SPLIT: &str = r#"
{
  let a = str::split(#pat:",", "foo, bar, baz");
  array::map(a, |s| str::trim(s))
}
"#;

run!(str_split, STR_SPLIT, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1), Value::String(s2)] => {
                s0 == "foo" && s1 == "bar" && s2 == "baz"
            }
            _ => false,
        },
        _ => false,
    }
}; FuseExpect::Jit);

const STR_RSPLIT: &str = r#"
{
  let a = str::rsplit(#pat:",", "foo, bar, baz");
  array::map(a, |s| str::trim(s))
}
"#;

run!(str_rsplit, STR_RSPLIT, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1), Value::String(s2)] => {
                s0 == "baz" && s1 == "bar" && s2 == "foo"
            }
            _ => false,
        },
        _ => false,
    }
}; FuseExpect::Jit);

const STR_SPLITN: &str = r#"
{
  let a = str::splitn(#pat:",", #n:2, "foo, bar, baz")?;
  array::map(a, |s| str::trim(s))
}
"#;

run!(str_splitn, STR_SPLITN, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => s0 == "foo" && s1 == "bar, baz",
            _ => false,
        },
        _ => false,
    }
}; FuseExpect::Jit);

const STR_RSPLITN: &str = r#"
{
  let a = str::rsplitn(#pat:",", #n:2, "foo, bar, baz")?;
  array::map(a, |s| str::trim(s))
}
"#;

run!(str_rsplitn, STR_RSPLITN, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => s0 == "baz" && s1 == "foo, bar",
            _ => false,
        },
        _ => false,
    }
}; FuseExpect::Jit);

const STR_SPLIT_ESCAPED: &str = r#"
{
  let a = str::split_escaped(#esc:"\\", #sep:",", "foo\\, bar, baz")?;
  array::map(a, |s| str::trim(s))
}
"#;

run!(str_split_escaped, STR_SPLIT_ESCAPED, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => s0 == "foo\\, bar" && s1 == "baz",
            _ => false,
        },
        _ => false,
    }
}; FuseExpect::Jit);

const STR_SPLITN_ESCAPED: &str = r#"
{
  let a = str::splitn_escaped(#n:2, #esc:"\\", #sep:",", "foo\\, bar, baz, bam")?;
  array::map(a, |s| str::trim(s))
}
"#;

run!(str_splitn_escaped, STR_SPLITN_ESCAPED, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => {
                s0 == "foo\\, bar" && s1 == "baz, bam"
            }
            _ => false,
        },
        _ => false,
    }
}; FuseExpect::Jit);

const STR_SPLIT_ONCE: &str = r#"
  str::split_once(#pat:", ", "foo, bar, baz")
"#;

run!(str_split_once, STR_SPLIT_ONCE, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => s0 == "foo" && s1 == "bar, baz",
            _ => false,
        },
        _ => false,
    }
});

const STR_RSPLIT_ONCE: &str = r#"
  str::rsplit_once(#pat:", ", "foo, bar, baz")
"#;

run!(str_rsplit_once, STR_RSPLIT_ONCE, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => match &a[..] {
            [Value::String(s0), Value::String(s1)] => s0 == "foo, bar" && s1 == "baz",
            _ => false,
        },
        _ => false,
    }
});

const STR_TO_LOWER: &str = r#"
  str::to_lower("FOO")
"#;

run!(str_to_lower, STR_TO_LOWER, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "foo",
        _ => false,
    }
});

const STR_TO_UPPER: &str = r#"
  str::to_upper("foo")
"#;

run!(str_to_upper, STR_TO_UPPER, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) => s == "FOO",
        _ => false,
    }
});

const STR_LEN: &str = r#"
  str::len("foo")
"#;

run!(str_len, STR_LEN, |v: Result<&Value>| {
    match v {
        Ok(Value::I64(3)) => true,
        _ => false,
    }
});

const STR_CHAR_LEN: &str = r#"
  (str::char_len("💖é"), str::len("💖é"))
"#;

run!(str_char_len, STR_CHAR_LEN, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => a[..] == [Value::I64(2), Value::I64(6)],
        _ => false,
    }
});

const STR_SUB: &str = r#"
  str::sub(#start:1, #len:2, "💗💖🍇")
"#;

run!(str_sub, STR_SUB, |v: Result<&Value>| {
    match v {
        Ok(Value::String(s)) if &*s == "💖🍇" => true,
        _ => false,
    }
});

// A range past the end is cut at it; the whole range is the string.
run!(
    str_sub_bounds,
    r#"{
  let s = "💗💖🍇";
  "[str::sub(#start:2, #len:5, s)]|[str::sub(#start:3, #len:1, s)]|[str::sub(#start:0, #len:3, s)]"
}"#,
    |v: Result<&Value>| {
        matches!(v, Ok(Value::String(s)) if &**s == "🍇||💗💖🍇")
    }; FuseExpect::Jit
);

// A `%s` precision counts bytes and never cuts inside a char; a missing
// or mistyped argument is a StrError, never a panic.
run!(
    str_sprintf_precision_and_errors,
    r#"{
  let hearts = str::sprintf("%.3s|%.5s|%.*s|", "💖💖💖💖", "💖💖💖💖", 9, "💖💖💖💖");
  let missing = select str::sprintf("%d %d", 1) { error as _ => "error", s => s };
  let mistyped = select str::sprintf("%d", "x") { error as _ => "error", s => s };
  "[hearts$] [missing] [mistyped]"
}"#,
    |v: Result<&Value>| {
        matches!(v, Ok(Value::String(s)) if &**s == "|💖|💖💖| error error")
    }
);

const STR_PARSE: &str = r#"{
  let v: i64 = str::parse("42")?;
  v
}"#;

run!(str_parse, STR_PARSE, |v: Result<&Value>| {
    match v {
        Ok(Value::I64(42)) => true,
        _ => false,
    }
}; FuseExpect::None);

// A read can't forge a reference: `Concrete` excludes one.
const STR_PARSE_REF_TARGET: &str = r#"{
  let x = 41;
  let r: &mut i64 = str::parse("u64:1")$;
  *r <- 1;
  x
}"#;

run!(parse_refuses_a_reference_target, STR_PARSE_REF_TARGET, refused("&mut i64 is not data: data holds no function and no reference"); FuseExpect::None);

// The result's own error member covers the annotation's, so the target
// takes only the reference, which `Concrete` refuses.
run!(
    parse_refuses_a_reference_beside_its_error,
    r#"{ let r: [&i64, Error<`ParseError(string)>] = str::parse("u64:7"); r }"#,
    refused("&i64 is not data: data holds no function and no reference");
    FuseExpect::None
);

// The target takes the annotation's member that is not the error.
run!(
    parse_target_is_not_its_own_error,
    r#"{ let r: [i64, Error<`ParseError(string)>] = str::parse("7"); r$ + 1 }"#,
    is(Value::I64(8));
    FuseExpect::Jit
);

// Text that is no value names itself and the target, not the value grammar.
run!(
    parse_error_names_the_text_and_target,
    r#"{ let r: [i64, Error<`ParseError(string)>] = str::parse("x1"); select r { error as e => e.0, _ => never() } }"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::Array(a)) if a[0] == Value::from("ParseError") && a[1] == Value::from("cannot parse \"x1\" as i64")
    )
);

// A number is read by the cast, so every u64 parses, and the cast's
// refusal is its message, never the variant it travels in.
run!(
    parse_reads_numbers_by_the_cast,
    r#"{
  type E = `ParseError(string);
  let big: Result<u64, E> = str::parse(cast<string>(u64:18446744073709551615)$);
  let byte: Result<u8, E> = str::parse("300");
  let pair: Result<(i64, string), E> = str::parse("1.5");
  let msg = |r: Any| select r { error as e => "[e]", v => "[v]" };
  "[big$] [msg(byte)] [msg(pair)]"
}"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if &**s == r#"18446744073709551615 error:`ParseError("cannot parse \"300\" as u8") error:`ParseError("can't cast 1.5 to (i64, string): not a tuple")"#
    )
);

// parse reads what Graphix prints: a string as its text, anything else
// as a literal cast to the target, or as bare text the cast reads.
run!(
    parse_reads_what_graphix_prints,
    r#"{
  type E = `ParseError(string);
  let t = (1, "a");
  let s = {x: 1, y: [<2, 3>]};
  let v: [`A, `B(i64)] = `B(3);
  let m = {"k" => [1.5]};
  let pt: Result<(i64, string), E> = str::parse("[t]");
  let ps: Result<{x: i64, y: List<i64>}, E> = str::parse("[s]");
  let pv: Result<[`A, `B(i64)], E> = str::parse("[v]");
  let pm: Result<Map<string, Array<f64>>, E> = str::parse("[m]");
  let a: Result<string, E> = str::parse("4.20");
  let b: Result<string, E> = str::parse("007");
  let d: Result<datetime, E> = str::parse("2020-01-01T00:00:00Z");
  let n: Result<(i64, i64), E> = str::parse("(1, x)");
  let n = select n { error as _ => "refused", _ => "read" };
  (pt$ == t, ps$ == s, pv$ == v, pm$ == m, a$, b$, d$ == datetime:"2020-01-01T00:00:00Z", n)
}"#,
    prints(r#"[true, true, true, true, "4.20", "007", true, "refused"]"#)
);

// A map literal's repeated key keeps its last binding, parsed as compiled.
run!(
    parse_map_repeated_key_keeps_the_last,
    r##"{
  let p: Result<Map<string, i64>, `ParseError(string)> = str::parse(r#"{"a" => 1, "a" => 2}"#);
  let lit = {"a" => 1, "a" => 2};
  (p$, p$ == lit)
}"##,
    prints(r#"[{"a" => i64:2}, true]"#)
);

// sprintf prints a composite as interpolation does, never its kind
// marker, and refuses to pad past its cap rather than allocate without
// bound.
run!(
    sprintf_prints_composites_and_caps_padding,
    r#"{
  let c = str::sprintf("%s|%s|%s|%s", (1, 2), {x: 1}, `Foo, [<1, 2>])$;
  let wide = select str::sprintf("<%*d>", 100000000000, 1) { error as e => "[e]", s => s };
  "[c] [wide]"
}"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if &**s == r#"(1, 2)|{x: 1}|`Foo|[<1, 2>] error:`StrError("the result exceeds the 67108864 byte limit")"#
    );
    FuseExpect::Jit
);

// A bad argument names itself and its plain value.
run!(
    sub_names_the_bad_argument,
    r#"{
  let r = str::sub(#start: -1, #len: 2, "héllo");
  let n = str::splitn(#pat: ",", #n: 0, "a,b");
  "[r] [n]"
}"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::String(s)) if &**s == r##"error:`StrError("#start must be non negative, got -1") error:`StrError("#n must be > 0, got 0")"##
    );
    FuseExpect::Jit
);

const STR_PARSE_STRUCT_TARGET: &str = r#"{
  let p = |s: string| -> {x: i64, y: string} { let r = str::parse(s)$; r };
  let {x, y} = p("\[\[\"x\", 41\], \[\"y\", \"z\"\]\]");
  (x + 1, y)
}"#;

run!(str_parse_struct_target, STR_PARSE_STRUCT_TARGET, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => {
            matches!(&a[..], [Value::I64(42), Value::String(s)] if &**s == "z")
        }
        _ => false,
    }
});

// An escape that is the separator would escape every separator: refused.
run!(
    str_split_escaped_same_char_refused,
    r#"{
  let a = str::split_escaped(#esc: ",", #sep: ",", "a,b");
  let b = str::splitn_escaped(#n: 2, #esc: ",", #sep: ",", "a,b");
  "[a] [b]"
}"#,
    |v: Result<&Value>| {
        matches!(v, Ok(Value::String(s)) if s.matches("escape and separator must differ").count() == 2)
    }
);

run!(parse_printed_primitive_composites, r#"{
    type E = `ParseError(string);
    let round = 'a: Data + Concrete + Discernible + NoError |v: 'a| {
        let r: Result<'a, E> = str::parse("[v]");
        select r { error as _ => false, got => got == v }
    };
    let inf = 7;
    let dt = datetime:"2020-01-01T00:00:00.123456789Z";
    let d = duration:1.5s;
    let b = bytes:AQI=;
    let nan: Result<Array<f64>, E> = str::parse("\[NaN\]");
    [round([dt]), round(dt), round([d]), round(d), round([b]), round(b),
     round(["a\[b\]", "a\]b", "a\"b"]),
     round([u64:18446744073709551615]),
     round({x: decimal:12345678901234567890.123456789}),
     round((u8:2, i16:-3, f32:1.25)),
     round([1.0 / 0.0, -1.0 / 0.0]),
     round((i8:-1, u16:2, i32:-3, u32:4, v32:5, z32:-6, v64:7, z64:-8)),
     round([duration:1.ns, duration:1.us, duration:1.ms]),
     round([duration:120.s, duration:1800.s, duration:3600.s, duration:86400.s]),
     round([duration:31557600.s, duration:2630016.s]), round(duration:1.y),
     round([1e20, -1e20, 1e100]),
     !is_err(nan), inf == 7]
}"#, prints("[true, true, true, true, true, true, true, true, true, true, true, true, true, true, true, true, true, true, true]"); FuseExpect::Jit);

run!(
    str_parse_nonfinite_float_map_keys,
    r#"{
    type E = `ParseError(string);
    let m: Map<f64, i64> = { -1.0 / 0.0 => 1, 1.0 / 0.0 => 2 };
    let r: Result<Map<f64, i64>, E> = str::parse("[m]");
    let m32: Map<f32, i64> = { f32:-1.0 / f32:0.0 => 3, f32:1.0 / f32:0.0 => 4 };
    let r32: Result<Map<f32, i64>, E> = str::parse("[m32]");
    let rnan: Result<Map<f64, i64>, E> = str::parse("{ NaN => 5 }");
    [
        select r { error as _ => false, got => got == m },
        select r32 { error as _ => false, got => got == m32 },
        !is_err(rnan)
    ]
}"#,
    prints("[true, true, true]");
    FuseExpect::Jit
);

run!(
    str_is_empty_repeat_and_pad,
    r#"(
  (str::is_empty(""), str::is_empty("a")),
  (str::repeat("ab", 3), str::repeat("ab", 0), str::repeat("ab", -2)),
  (str::pad_start(#fill: "0", "42", 5), str::pad_end("ab", 5)),
  (str::pad_start("abc", 1), str::pad_start(#fill: "xy", "a", 6)),
  (str::pad_end(#fill: "", "a", 4), str::pad_start(#fill: "é", "💖", 4))
)"#,
    prints(
        r#"[[true, false], ["ababab", "", ""], ["00042", "ab   "], ["abc", "xyxyxa"], ["a", "ééé💖"]]"#
    )
);

// An index of `find` counts characters, as `sub`'s `#start` does.
run!(
    str_find_counts_characters,
    r#"{
  let s = "💖é and é";
  let at = str::find(#pat: "é", s);
  (at, str::sub(#start: at$, #len: 1, s)$, str::find(#pat: "z", s), str::find(#pat: "", s))
}"#,
    prints(r#"[i64:1, "é", null, i64:0]"#)
);

run!(
    re_replace_all_matches,
    r#"(
  re::replace(#pat: r"(\w+)@(\w+)", #rep: "$2 at $1", "a@b c@d")$,
  re::replace(#pat: "x", #rep: "y", "abc")$,
  re::replace(#pat: r"\d", #rep: "$$", "a1b2")$,
  is_err(re::replace(#pat: "(", #rep: "y", "abc"))
)"#,
    prints(r#"["b at a d at c", "abc", "a$b$", true]"#);
    FuseExpect::None
);
