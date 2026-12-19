use super::*;
use crate::{
    expr::{Comment, Source, parser},
    typ::{TVar, Type},
};

/// `src` parsed, and its package round trip.
fn packed(src: &str) -> (Arc<[Expr]>, Arc<[Expr]>) {
    let ori = Origin::new(None, Source::Vfs(ArcStr::from("/test")), ArcStr::from(src));
    let exprs = parser::parse(ori).unwrap_or_else(|e| panic!("parse `{src}`: {e}"));
    let packed = pack_module(&exprs).expect("pack");
    let dummy =
        Arc::new(Origin::new(None, Source::Vfs(ArcStr::from("/decoded")), ArcStr::new()));
    (exprs, unpack_module(&packed, dummy).expect("unpack"))
}

fn rt(src: &str) {
    let (exprs, unpacked) = packed(src);
    // `Expr` equality is kind-only, so this checks structure.
    assert_eq!(&exprs[..], &unpacked[..], "round-trip mismatch for: {src}");
}

/// A packed package's expressions keep where they are written, so a
/// scope one opens is named as its parsed source names it.
#[test]
fn positions_cross_the_wire() {
    let src = "let f = |x: i64| {\n    type L = i64;\n    let g = |y: L| select y {\n        0 => { let z = 1; z },\n        n => n\n    };\n    g(x)\n};\nlet h = { let a = 1; |b: i64| a + b }";
    let ori = Origin::new(None, Source::Vfs(ArcStr::from("/test")), ArcStr::from(src));
    let exprs = parser::parse(ori.clone()).expect("parse");
    let unpacked = unpack_module(&pack_module(&exprs).expect("pack"), Arc::new(ori))
        .expect("unpack");
    let names = |es: &[Expr]| {
        es.iter().fold(Vec::new(), |acc, e| {
            e.fold(acc, &mut |mut acc, e| {
                acc.push(crate::place_component("x", &e.ori, e.pos, None));
                acc
            })
        })
    };
    let (written, decoded) = (names(&exprs), names(&unpacked));
    assert!(written.len() > 20, "{written:?}");
    assert_eq!(written, decoded);
}

/// A fn type's declared quantifiers, in source order, and those of the
/// fn types inside it (none).
#[test]
fn quantifiers_cross_the_wire() {
    for src in [
        "let f: fn<'a: Number>(g: fn(x: 'a) -> 'a) -> 'a = h",
        "let f: fn<'b: Int, 'a: Number>(x: 'a, y: 'b) -> 'a = h",
        "let f: fn<'b: ['f, i64, 'f]>(x: 'b, y: 'f) -> 'b = h",
    ] {
        let (exprs, unpacked) = packed(src);
        assert_eq!(exprs[0].to_string(), unpacked[0].to_string(), "{src}");
        let quantifiers = |e: &Expr| match &e.kind {
            ExprKind::Bind(b) => match &b.typ {
                Some(Type::Fn(ft)) => ft.quantifiers.clone(),
                t => panic!("{t:?}"),
            },
            k => panic!("{k:?}"),
        };
        assert_eq!(quantifiers(&exprs[0]), quantifiers(&unpacked[0]), "{src}");
    }
}

/// A cell met inside its own contents has no syntax: the codec refuses
/// it, where it would write a bound that reads back without itself.
#[test]
fn a_cell_holding_itself_does_not_pack() {
    let tv = TVar::empty_named(arcstr::literal!("a"));
    tv.add_cell_constraint(Type::Array(crate::TypArc::new(Type::TVar(tv.clone()))));
    let t = Type::TVar(tv.clone());
    assert!(matches!(t.encode(&mut BytesMut::new()), Err(PackError::InvalidFormat)));
    tv.write_cell(|c| c.above.set([], []));
}

/// A blob from another build of the AST types is refused, whatever
/// version it names.
#[test]
fn another_layout_is_refused() {
    let e = crate::expr::parser::parse_one("1 + 2").unwrap();
    let mut packed = BytesMut::from(&pack_module(std::slice::from_ref(&e)).unwrap()[..]);
    let at = MAGIC.len() + 1 + VERSION.len();
    packed[at] ^= 1;
    let err = unpack_module(&packed, Arc::new(Origin::default())).unwrap_err();
    assert!(format!("{err}").contains("another build"), "{err}");
}

#[test]
fn roundtrip_surface() {
    rt("42");
    rt("f64:3.14");
    rt("\"hello [name]!\"");
    rt("[1, 2, 3]");
    rt("(1, \"two\", 3.0)");
    rt("{x: 10, y: 20}");
    rt("`Foo(42, \"x\")");
    rt("{ let x = i64:3; let y = x * x; -(y + 1) }");
    rt("|x: i64, y: f64| -> i64 x");
    rt("'a: Number |x: 'a, y: 'a| -> 'a x + y");
    rt("|#greeting = \"hi\", name| \"[greeting], [name]!\"");
    rt("select x { i64 as n => n + 1, string as s => 0, _ => 0 }");
    rt("select pair { (0, y) => y, (x, 0) => x, (x, y) => x + y }");
    rt("select arr { [x, rest..] => x, [] => 0 }");
    rt("a[1..3]");
    rt("m{\"key\"}");
    rt("let f = |x| x + 1");
    rt("// a comment\n#[native]\n(1 + 2)");
    rt("{ catch(e) 0; x? }");
    rt("let r = &v");
    rt("x <- x + 1");
    rt("*r <- 5");
    rt("use array");
    rt("cast<i64>(x)");
    rt("any(a, b, c)");
    rt("!done");
    rt("{point with x: 5, y: 6}");
    rt("type Point = {x: f64, y: f64}");
    rt("a.field");
    rt("t.0");
    rt("array::map(xs, f)");
    rt("a +? b");
    rt("p?");
    rt("v$");
    rt("seq (go ~ x) { until ready; x }");
    rt("seqq request { { let x = request; x }; 42 }");
}

#[test]
fn roundtrip_preserves_dec() {
    // `Expr` equality ignores `dec`; attributes are semantic and must
    // survive, so check `dec` directly.
    let ori = Origin::new(
        None,
        Source::Vfs(ArcStr::from("/dec")),
        ArcStr::from("#[native]\n// note\n\n// apart\n42"),
    );
    let exprs = parser::parse(ori).expect("parse");
    let packed = pack_module(&exprs).expect("pack");
    let dummy =
        Arc::new(Origin::new(None, Source::Vfs(ArcStr::from("/decoded")), ArcStr::new()));
    let unpacked = unpack_module(&packed, dummy).expect("unpack");
    let dec = unpacked[0].dec.as_ref().expect("dec dropped on round-trip");
    assert_eq!(dec.attrs.len(), 1, "attribute lost");
    assert_eq!(&dec.attrs[0].name, "native");
    let lines = [
        Comment { spaced: false, text: arcstr::literal!(" note") },
        Comment { spaced: true, text: arcstr::literal!(" apart") },
    ];
    assert_eq!(&dec.comments[..], &lines, "comment lost");
}

#[test]
fn roundtrip_type_annotations() {
    rt("let x: Array<i64> = [1, 2]");
    rt("let m: Map<string, i64> = {\"a\" => 1}");
    rt("let f: fn(x: i64) -> string = g");
    rt("let o: [i64, null] = null");
    rt("let e: Error<`MyErr> = error(`MyErr)");
    rt("let p: {x: f64, y: f64} = point");
    rt("let v: [`Foo, `Bar(i64)] = x");
    rt("let r: &i64 = y");
    rt("let t: (i64, string) = pair");
    rt("let f: fn(x: i64) -> string throws `E = g");
    rt("let n: decimal = z");
}

#[test]
fn expr_decode_bounds_nesting_depth_and_grows_stack() {
    let inner = parser::parse_one("true").unwrap();
    let outer = parser::parse_one("!true").unwrap();
    let mut inner_bytes = BytesMut::new();
    inner.encode(&mut inner_bytes).unwrap();
    let mut outer_bytes = BytesMut::new();
    outer.encode(&mut outer_bytes).unwrap();
    // `syntax_encode` writes: pos, kind (ending in inner `Expr`), dec (`None` = 1 byte).
    let suffix_len = 1;
    let prefix_len = outer_bytes.len() - inner_bytes.len() - suffix_len;
    let prefix = &outer_bytes[..prefix_len];
    let suffix = &outer_bytes[outer_bytes.len() - suffix_len..];

    let build = |depth: usize| {
        let mut buf = BytesMut::with_capacity(
            depth * (prefix.len() + suffix.len()) + inner_bytes.len(),
        );
        for _ in 0..depth {
            buf.put_slice(prefix);
        }
        buf.put_slice(&inner_bytes);
        for _ in 0..depth {
            buf.put_slice(suffix);
        }
        buf.freeze()
    };

    // Deep valid syntax expression decodes on a small stack.
    let deep_ok = build(900);
    let ok = std::thread::Builder::new()
        .stack_size(256 * 1024)
        .spawn(move || {
            let mut b = &deep_ok[..];
            Expr::decode(&mut b).is_ok() && !b.has_remaining()
        })
        .unwrap()
        .join()
        .unwrap();
    assert!(ok);

    // Excessively nested expression is rejected instead of exhausting the stack.
    let too_deep = build(MAX_EXPR_DECODE_DEPTH as usize + 8);
    let mut b = &too_deep[..];
    assert!(matches!(Expr::decode(&mut b), Err(PackError::InvalidFormat)));
}
