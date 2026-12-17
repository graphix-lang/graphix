use graphix_package_core::{run, testing::prints};

run!(
    parse_union_exact_numbers,
    r#"{
        let x: [decimal, null] = decimal:12345678901234567890.123456789;
        let s = "[x]";
        let back: Result<[decimal, null], `ParseError(string)> = str::parse(s);
        let u: [u64, null] = u64:18446744073709551615;
        let backu: Result<[u64, null], `ParseError(string)> = str::parse("[u]");
        let backs: Result<[decimal, string], `ParseError(string)> = str::parse(s);
        let bare: Result<decimal, `ParseError(string)> = str::parse(s);
        (back$, backu$, backs$, bare$)
    }"#,
    prints(
        "[decimal:12345678901234567890.123456789, u64:18446744073709551615, decimal:12345678901234567890.123456789, decimal:12345678901234567890.123456789]"
    )
);

run!(
    parse_unmarked_array_in_union,
    r#"{
        let x: [Array<i64>, (i64, i64)] = [1, 2];
        let y: [Array<i64>, (i64, i64)] = str::parse("[x]")$;
        let t: [Array<i64>, (i64, i64)] = str::parse("(1, 2)")$;
        let x4: [Array<Array<[string, i64]>>, {x: i64}] = [["x", 1]];
        let y4: [Array<Array<[string, i64]>>, {x: i64}] = str::parse("[x4]")$;
        let lone: (i64, i64) = str::parse("\[1, 2\]")$;
        (x == y, t == (1, 2), x4 == y4, lone == (1, 2))
    }"#,
    prints("[true, true, true, true]")
);
