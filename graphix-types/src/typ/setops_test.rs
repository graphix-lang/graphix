use crate::{
    PrintFlag, TypArc, TypSlice,
    env::Env,
    expr::{ModPath, parser::parse_type},
    format_with_flags,
    typ::{
        TVar, Type,
        cast::tests::{parsed, typed, union_dag},
        matches::MATCH_PAIRS,
        node_addr,
        setops::{Alternatives, ERRORS_OVER_CUT, WALK_PAIRS, union_identical},
        tvar::{CHAIN_STEPS, Level, StandingEnds},
    },
};
use ahash::AHashMap;
use arcstr::literal;
use netidx_value::Typ;

/// `t` at the root of `env`, its variable 'c bound to i64.
fn bound(env: &Env, t: &str) -> Type {
    let t = parsed(env, t);
    let mut cells = AHashMap::default();
    t.collect_tvars(&mut cells);
    cells["c"].bind(Type::Primitive(Typ::I64.into()));
    t
}

/// The members of one alternative are apart however alike; those of two
/// are not. The alternatives' nodes are read once while no cell is
/// written, and again after a write.
#[test]
fn alternatives_read_their_nodes_once_while_no_cell_is_written() {
    let pair =
        |a: &Type, b: &Type| Type::Tuple(TypSlice::from_iter([a.clone(), b.clone()]));
    let (x, y, z) = (
        Type::Array(TypArc::new(Type::Primitive(Typ::I64.into()))),
        Type::Array(TypArc::new(Type::Primitive(Typ::I64.into()))),
        Type::Array(TypArc::new(Type::Primitive(Typ::String.into()))),
    );
    let cell = TVar::empty_named(literal!("c"));
    let held = Type::Array(TypArc::new(Type::TVar(cell.clone())));
    let beside = Type::Array(TypArc::new(Type::Primitive(Typ::Bool.into())));
    cell.bind(pair(&x, &held));
    let mut alts = Alternatives::new(
        [pair(&x, &y), pair(&z, &Type::TVar(cell.clone()))].into_iter().collect(),
    );
    super::HELD_READS.with(|n| n.set(0));
    for _ in 0..50 {
        assert!(alts.apart(&x, &y));
        assert!(alts.apart(&x, &held));
        assert!(alts.apart(&z, &x));
        assert!(!alts.apart(&y, &z));
        assert!(!alts.apart(&y, &beside));
    }
    assert_eq!(super::HELD_READS.with(|n| n.get()), 1);
    let other = TVar::empty_named(literal!("d"));
    other.bind(Type::Primitive(Typ::I64.into()));
    assert!(alts.apart(&x, &y));
    assert_eq!(super::HELD_READS.with(|n| n.get()), 2);
}

// A reference whose cell is open names the definition its name has
// in the env, as a filled one does: the union of the two is the one
// reference, whichever cells a walk filled before.
#[test]
fn an_open_reference_is_its_filled_twin() {
    let (env, filled) = typed(&[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")], "R<i64>");
    let open = || parse_type("R<i64>").unwrap().scope_refs(&ModPath::root());
    for (t0, t1) in [(filled.clone(), open()), (open(), filled.clone())] {
        let u = Type::union(&env, &[&t0, &t1]).unwrap();
        assert_eq!(u.to_string(), "R<i64>");
        assert!(t0.diff(&env, &t1).unwrap().is_uninhabited());
    }
}

// And a walk keys a type holding the name as one, whichever of its
// copies a walk filled first: a select's narrowing reads its memo by
// these keys, so its answer does not depend on what was asked before.
#[test]
fn a_name_inside_a_type_keys_alike_filled_or_open() {
    use crate::typ::{RefHist, RefPair};
    let (env, _) = typed(&[("U", "[`K(U), `N]")], "null");
    let open = || parse_type("`K(U)").unwrap().scope_refs(&ModPath::root());
    let filled = || parsed(&env, "`K(U)");
    for (t0, t1) in [(filled(), open()), (open(), filled())] {
        let mut hist = RefHist::<AHashMap<RefPair, usize>>::new();
        let (k0, k1) = (hist.ref_id(&t0, &env), hist.ref_id(&t1, &env));
        assert!(k0.is_some() && k0 == k1, "{t0} {k0:?}, {t1} {k1:?}");
    }
}

// Two open references a walk takes as one by their arguments stay
// open: the walk may run under an env that does not see their scope,
// where their name means an outer shadow, which a fill would keep for
// every later walk.
#[test]
fn a_shortcut_fills_no_open_pair() {
    let (env, _) = typed(&[("S<'a>", "['a, `X]"), ("I", "i64")], "null");
    let open = |t: &str| parse_type(t).unwrap().scope_refs(&ModPath::root());
    let (t0, t1) = (open("S<i64>"), open("S<I>"));
    t0.check_contains(&env, &t1).unwrap();
    for t in [&t0, &t1] {
        let Type::Ref(tr) = t else { panic!("{t} is a reference") };
        assert!(tr.is_open(), "{t} was filled")
    }
}

// diff reads a bound cell as its binding wherever it compares parts:
// a map's, a function's, an abstract type's parameters and an open
// constructor's argument, under one constructor cell.
#[test]
fn diff_reads_bound_cells_through() {
    let (env, _) = typed(&[("S", "Map<i64, i64>"), ("Box<'a>", "Abstract<'a>")], "null");
    let bound = |t: &str| bound(&env, t);
    let expanded = |t: Type| t.lookup_ref(&env).unwrap();
    let app = bound("'k<'c>");
    let Type::App(k, _) = &app else { unreachable!() };
    let app_i64 = Type::App(k.clone(), TypArc::new(Type::Primitive(Typ::I64.into())));
    for (t0, t1) in [
        (bound("Map<'c, i64>"), parsed(&env, "Map<i64, i64>")),
        (parsed(&env, "Map<i64, i64>"), bound("Map<'c, i64>")),
        (
            bound("[Error<Map<'c, i64>>, Array<Map<i64, i64>>]"),
            parsed(&env, "[Error<S>, Array<S>]"),
        ),
        (bound("fn(x: 'c) -> i64"), parsed(&env, "fn(x: i64) -> i64")),
        (expanded(bound("Box<'c>")), expanded(parsed(&env, "Box<i64>"))),
        (app, app_i64),
    ] {
        let d = t0.diff(&env, &t1).unwrap();
        assert!(d.is_uninhabited(), "{t0:?} - {t1:?} = {d:?}");
    }
}

// Two open cells are one type only when they are one cell, wherever
// diff compares parts: an array's or a list's element, a map's key, an
// error's payload, an abstract type's parameter and a constructor.
#[test]
fn diff_tells_two_open_cells_apart() {
    let (env, _) = typed(&[("Box<'a>", "Abstract<'a>")], "null");
    let expanded = |t: &str| parsed(&env, t).lookup_ref(&env).unwrap();
    for (t0, t1) in [
        (parsed(&env, "Array<'a>"), parsed(&env, "Array<'b>")),
        (parsed(&env, "List<'a>"), parsed(&env, "List<'b>")),
        (parsed(&env, "Array<Array<'a>>"), parsed(&env, "Array<Array<'b>>")),
        (parsed(&env, "Map<'a, i64>"), parsed(&env, "Map<'b, i64>")),
        (parsed(&env, "Error<Array<'a>>"), parsed(&env, "Error<Array<'b>>")),
        (expanded("Box<'a>"), expanded("Box<'b>")),
        (parsed(&env, "'k<i64>"), parsed(&env, "'j<i64>")),
    ] {
        let d = t0.diff(&env, &t1).unwrap();
        assert!(union_identical(&d, &t0), "{t0} - {t1} = {d}");
    }
}

// A cell bound to Any is Any where diff asks whether a part covers
// anything: at a tuple's position and as a map's, an array's or an
// error's every value.
#[test]
fn diff_reads_a_cell_bound_to_any_as_any() {
    let (env, _) = typed(&[], "null");
    let any = |t: &str| {
        let t = parsed(&env, t);
        let mut cells = AHashMap::default();
        t.collect_tvars(&mut cells);
        cells.values().for_each(|c| c.bind(Type::Any));
        t
    };
    let d = parsed(&env, "(i64, string)").diff(&env, &any("('c, string)")).unwrap();
    assert_eq!(d.to_string(), "[]");
    for (p, t) in
        [(Typ::Array, "Array<'c>"), (Typ::Map, "Map<'c, 'd>"), (Typ::Error, "Error<'c>")]
    {
        let d = Type::Primitive(p | Typ::I64).diff(&env, &any(t)).unwrap();
        assert_eq!(d.to_string(), "i64", "{p:?} - {t}");
    }
}

// A tuple, struct or variant goes whole where its subtrahend holds each of
// its positions, through a name and at any depth, and stays whole where a
// position keeps a value, as one where two open cells stand.
#[test]
fn diff_takes_a_product_held_at_every_position() {
    let (env, _) = typed(&[("P", "(i64, i64)")], "null");
    for (t0, t1, left) in [
        ("`A((i64, i64))", "`A((i64, Any))", "[]"),
        ("[`A(P), `B]", "`A((Any, i64))", "`B"),
        ("(`A((i64, i64)), i64)", "(`A((Any, i64)), Any)", "[]"),
        ("{a: i64, b: (i64, i64)}", "{a: i64, b: (Any, i64)}", "[]"),
        ("`A([(i64, i64), (i64, string)])", "`A((i64, Any))", "[]"),
        ("`A((i64, [i64, null]))", "`A((i64, i64))", "`A((i64, null))"),
        ("(i64, i64)", "(i64, string)", "(i64, i64)"),
        ("`A(('a, i64))", "`A(('b, Any))", "`A(('a, i64))"),
        ("`A('a)", "`A('b)", "`A('a)"),
    ] {
        let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
        assert_eq!(d.to_string(), left, "{t0} - {t1}");
    }
}

// A product the subtrahend holds at every position but one, where a
// union of the minuend loses whole members, keeps the rest of the union
// there, and is whole where more than one position differs or the
// difference is not a part of the union.
#[test]
fn diff_keeps_the_rest_of_a_union_at_the_one_differing_position() {
    let (env, _) = typed(
        &[("L", "[`Cons(i64, L), `Nil]"), ("O", "[i64, null]"), ("OptL", "[L, null]")],
        "null",
    );
    for (t0, t1, left) in [
        ("`A([i64, string])", "`A(i64)", "`A(string)"),
        ("`A([i64, string])", "`A([i64, string])", "[]"),
        ("`A([i64, string, null])", "`A(i64)", "`A([null, string])"),
        ("`A([Array<i64>, null])", "`A(Array<i64>)", "`A(null)"),
        ("`A([Array<i64>, null])", "`A(Array<string>)", "`A([null, Array<i64>])"),
        ("([i64, null], i64)", "(null, Any)", "(i64, i64)"),
        ("([i64, null], i64)", "(null, i64)", "(i64, i64)"),
        (
            "([i64, null], [i64, null])",
            "(i64, i64)",
            "[(null, [i64, null]), ([i64, null], null)]",
        ),
        ("{a: [i64, null], b: i64}", "{a: i64, b: Any}", "{ a: null, b: i64 }"),
        ("`A([`B, `C])", "`A(`B)", "`A(`C)"),
        ("(O, i64)", "(null, Any)", "(i64, i64)"),
        ("`K(O)", "`K(null)", "`K(i64)"),
        ("`K(OptL)", "`K(null)", "`K(L)"),
        ("`A(L)", "`A(`Nil)", "`A(L)"),
    ] {
        let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
        assert_eq!(d.to_string(), left, "{t0} - {t1}");
    }
}

// A position the subtrahend writes as a union or a name holds a minuend's
// position one of its members holds, member by member where the minuend's
// is a union, and a name of the subtrahend is read through.
#[test]
fn diff_takes_a_product_a_union_or_name_holds_at_a_position() {
    let (env, _) = typed(
        &[
            ("U", "[i64, string]"),
            ("N", "[I, R]"),
            ("I", "[i64, i32]"),
            ("R", "f64"),
            ("L", "[`Cons(i64, L), `Nil]"),
            ("M", "[`Cons([i64, string], M), `Nil]"),
        ],
        "null",
    );
    for (t0, t1, left) in [
        ("[(i64, i64), null]", "([i64, string], i64)", "null"),
        ("[`A(i64, `X), null]", "`A(i64, [`X, `Y])", "null"),
        ("[{a: i64, b: (null, i64)}, null]", "{a: i64, b: ([i64, null], i64)}", "null"),
        ("[(i64, [i64, null]), null]", "([i64, string], [i64, string, null])", "null"),
        ("[(i64, [`X, i64]), null]", "(i64, [`X, `Y, i64])", "null"),
        ("[(i64, i64), null]", "(U, i64)", "null"),
        ("[(i32, i64), null]", "(N, i64)", "null"),
        ("[([i32, f64], i64), null]", "(N, i64)", "null"),
        ("[`A(`Nil), null]", "`A(L)", "null"),
        ("[`A(`Cons(i64, `Nil)), null]", "`A(L)", "null"),
        ("[(i64, [i64, f64]), null]", "(i64, [i64, string])", "[null, (i64, f64)]"),
        ("[(f64, i64), null]", "(U, i64)", "[null, (f64, i64)]"),
        ("[(i64, i64), null]", "(['a, string], i64)", "[null, (i64, i64)]"),
        ("[`A(L), null]", "`A(M)", "[null, `A(L)]"),
    ] {
        let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
        assert_eq!(d.to_string(), left, "{t0} - {t1}");
    }
}

// A name the subtrahend writes is read again on a path only while the
// minuend reads none: a pair of recursive names stops at their first
// turn, and a finite minuend goes as deep as it is.
#[test]
fn held_reads_a_subtrahends_name_until_both_sides_recur() {
    let (env, _) = typed(
        &[("L", "[`Cons(i64, L), `Nil]"), ("M", "[`Cons([i64, string], M), `Nil]")],
        "null",
    );
    for (t0, t1, left, pairs) in [
        ("[`A(L), null]", "`A(M)", "[null, `A(L)]", 1),
        ("[`A(`Cons(i64, `Cons(i64, `Cons(i64, `Nil)))), null]", "`A(M)", "null", 4),
    ] {
        super::DIFF_PAIRS.with(|n| n.set(0));
        let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
        assert_eq!(d.to_string(), left, "{t0} - {t1}");
        assert_eq!(super::DIFF_PAIRS.with(|n| n.get()), pairs, "{t0} - {t1}");
    }
}

// A bind's cell holds a name's expansion, never the name: the name in
// the minuend is read through to meet it, a union, a recursive union
// and an abstract type alike, at a payload's top and inside a tuple.
#[test]
fn diff_reads_a_minuend_name_through_to_a_bound_expansion() {
    let (env, _) = typed(
        &[
            ("U", "[i64, string]"),
            ("L", "[`Cons(i64, L), `Nil]"),
            ("W", "Abstract<(i64, i64)>"),
        ],
        "null",
    );
    for (t0, t1, cell, left) in [
        ("[`A((U, i64)), `B]", "`A(('c, Any))", "U", "`B"),
        ("[`A(L), `B]", "`A('c)", "L", "`B"),
        ("[`A((L, i64)), `B]", "`A(('c, i64))", "L", "`B"),
        ("[`A(W), `B]", "`A('c)", "W", "`B"),
        ("[`A((U, i64)), `B]", "`A(('c, Any))", "L", "[`A((U, i64)), `B]"),
        ("[`A(W), `B]", "`A('c)", "U", "[`A(W), `B]"),
    ] {
        let t1 = parsed(&env, t1);
        let mut cells = AHashMap::default();
        t1.collect_tvars(&mut cells);
        cells["c"].bind(parsed(&env, cell).lookup_ref(&env).unwrap());
        let d = parsed(&env, t0).diff(&env, &t1).unwrap();
        assert_eq!(d.to_string(), left, "{t0} - {t1}, 'c = {cell}");
    }
}

/// Every difference of two of `pool` and could_match verdict of two,
/// and could_match of each of `pool` against each difference (the
/// question a select's next arm asks), bound cells printed.
fn memo_answers(env: &Env, pool: &[Type], memo: bool) -> Vec<String> {
    super::NO_MEMO.with(|m| m.set(!memo));
    let mut out = vec![];
    format_with_flags(PrintFlag::DerefTVars, || {
        for s in pool {
            for t in pool {
                let d = s.diff(env, t).unwrap();
                out.push(format!("{s} - {t} = {d}, {}", s.could_match(env, t).unwrap()));
                for a in pool {
                    out.push(format!("{a} ~ {d}: {}", a.could_match(env, &d).unwrap()));
                }
            }
        }
    });
    super::NO_MEMO.with(|m| m.set(false));
    out
}

fn memos_agree(env: &Env, pool: &[Type]) {
    let without = memo_answers(env, pool, false);
    let with = memo_answers(env, pool, true);
    for (a, b) in without.iter().zip(with.iter()) {
        assert_eq!(a, b);
    }
}

fn written_memos_agree(defs: &[(&str, &str)], pool: &[&str]) {
    let (env, _) = typed(defs, "null");
    let pool: Vec<Type> = pool.iter().map(|t| parsed(&env, t)).collect();
    memos_agree(&env, &pool)
}

/// `` (`A, .. `A, last) ``, `n` `A.
fn long_tuple(n: usize, last: &str) -> String {
    format!("({}{last})", "`A, ".repeat(n))
}

// Over names that recur through payloads (a pair met in progress
// subtracts nothing there, so where a cycle is cut decides what is
// left), over instantiations of an abstract type (built anew at each
// expansion), over a walk that grows past `NodePairs::EAGER` while a
// pair is in progress (K0, K1), and over cells (a key reads a bound
// one as its binding, and pairs a function type's by position), bound
// cells included as a program binds them, to a recursive name's
// expansion, the memos change no answer.
#[test]
fn diff_and_could_match_memos_change_no_answer() {
    written_memos_agree(
        &[
            ("At", "[Error<Bt>, Error<Ct>, `R]"),
            ("Bt", "[Error<At>, `P]"),
            ("Ct", "[Array<Ct>, Error<Bt>]"),
        ],
        &["At", "Bt", "Ct", "[At, Bt]", "[Bt, Ct]", "Error<Array<Ct>>", "`R"],
    );
    written_memos_agree(
        &[
            ("L", "[Error<M>, `A]"),
            ("M", "[Error<L>, `B, `C]"),
            ("X", "[Error<Y>, `A]"),
            ("Y", "[Error<X>, `B]"),
            ("Z", "[X, Y]"),
        ],
        &["L", "M", "X", "Y", "Z", "[L, M]"],
    );
    written_memos_agree(
        &[("H", "[Error<Error<K>>, `Q]"), ("K", "[Error<H>, Error<K>, `P]")],
        &["H", "K", "[H, K]", "Error<K>", "`Q"],
    );
    written_memos_agree(
        &[("Box<'a>", "Abstract<'a>"), ("W<'a>", "[Box<'a>, `X]")],
        &[
            "Box<i64>",
            "[Box<i64>, Box<string>]",
            "W<i64>",
            "W<string>",
            "[W<i64>, W<f64>]",
        ],
    );
    for n in [16, 24] {
        let (k0, k1) = (long_tuple(n, "`X"), long_tuple(n, "`Y"));
        written_memos_agree(
            &[
                ("K0", &k0),
                ("K1", &k1),
                ("L0", "(N0, `P)"),
                ("L1", "(N1, `Q)"),
                ("N0", "[Error<K0>, Error<L0>, `Y]"),
                ("N1", "[Error<K1>, Error<L1>, `W]"),
            ],
            &[
                "[Error<K0>, Error<L0>, Error<N0>]",
                "[Error<K1>, Error<L1>, Error<N1>]",
                "Error<N0>",
                "Error<Error<L1>>",
                "[Error<K1>, Error<L1>, `Z]",
            ],
        );
    }
    let (env, _) = typed(
        &[
            ("R<'p>", "Map<'p, i64>"),
            ("S", "Map<i64, i64>"),
            ("Box<'a>", "Abstract<'a>"),
            ("W<'a>", "[Box<'a>, `X]"),
            ("E<'p>", "[Error<R<'p>>, Array<R<'p>>]"),
            ("P", "[i64, (i64, `X)]"),
        ],
        "null",
    );
    let pool = [
        bound(&env, "R<'c>"),
        parsed(&env, "R<i64>"),
        bound(&env, "[Error<R<'c>>, Array<R<i64>>]"),
        bound(&env, "[Error<R<i64>>, Array<R<'c>>]"),
        bound(&env, "[Error<R<'c>>, Error<R<i64>>]"),
        bound(&env, "[R<'c>, R<i64>]"),
        parsed(&env, "[Error<S>, Array<S>]"),
        bound(&env, "W<'c>"),
        parsed(&env, "W<i64>"),
        bound(&env, "E<'c>"),
        parsed(&env, "E<i64>"),
        parsed(&env, "Error<R<i64>>"),
        parsed(&env, "[Error<R<'x>>, Error<R<'y>>, `D('x)]"),
        parsed(&env, "`D('z)"),
        parsed(&env, "[Error<fn(x: 'a) -> 'a>, Error<fn(x: 'b) -> 'b>]"),
        parsed(&env, "Error<fn(x: 'q) -> 'q>"),
    ];
    memos_agree(&env, &pool);
    let any = |t: &str| {
        let t = parsed(&env, t);
        let mut cells = AHashMap::default();
        t.collect_tvars(&mut cells);
        cells.values().for_each(|c| c.bind(Type::Any));
        t
    };
    let pool = [
        parsed(&env, "[Error<R<i64>>, Array<i64>, (i64, `X)]"),
        any("[Error<R<'c>>, Array<'d>, ('e, `X)]"),
        any("[Error<R<'c>>, Error<R<Any>>]"),
        parsed(&env, "[Error<R<Any>>, Array<Any>, (Any, `X)]"),
        any("[Array<'c>, Array<Any>, ('d, `X), (Any, `X)]"),
        parsed(&env, "[Error<S>, Array<i64>]"),
        Type::Set(TypSlice::from_iter([
            parsed(&env, "Error<P>"),
            parsed(&env, "Error<Error<P>>"),
        ])),
        Type::Set(TypSlice::from_iter([
            any("Error<('d, `X)>"),
            parsed(&env, "Error<Error<(Any, `X)>>"),
        ])),
    ];
    memos_agree(&env, &pool);
    let (env, _) = typed(
        &[
            ("Box<'a>", "Abstract<'a>"),
            ("W<'a>", "[Box<'a>, `X]"),
            ("N0", "[(N0, `U1), Error<N5>, `E]"),
            ("N1", "[Error<N5>, Map<string, N0>]"),
            ("N2", "[W<N0>, W<N1>]"),
            ("N4", "[Box<i64>, Error<Error<N5>>, N1, `T0(N5)]"),
            ("N5", "[(N4, `U0), N4]"),
        ],
        "null",
    );
    let expanded = |t: &str, name: &str| {
        let t = parsed(&env, t);
        let mut cells = AHashMap::default();
        t.collect_tvars(&mut cells);
        cells["c"].bind(parsed(&env, name).lookup_ref(&env).unwrap());
        t
    };
    let pool = [
        expanded("[Error<'c>, Error<N5>]", "N5"),
        expanded("Error<'c>", "N1"),
        expanded("`T0('c)", "N4"),
        expanded("[Error<'c>, `T0(N5)]", "N5"),
        expanded("W<'c>", "N0"),
        parsed(&env, "[N1, N2]"),
        parsed(&env, "Error<N5>"),
        parsed(&env, "N4"),
        parsed(&env, "N5"),
    ];
    memos_agree(&env, &pool);
}

// Generated names over the K0/K1 shape, Error towers over them and
// unions of towers: a select's coverage composes could_match over
// diff's output, and the memos change none of it.
#[test]
fn memos_change_no_composed_answer() {
    struct Rng(u64);
    impl Rng {
        fn below(&mut self, n: usize) -> usize {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            (self.0 % n as u64) as usize
        }
    }
    let err =
        |t: &str, k: usize| (0..k).fold(t.to_string(), |t, _| format!("Error<{t}>"));
    let tags = ["`P", "`Q", "`W", "`Y", "`Z"];
    for seed in 1..=40u64 {
        let mut r = Rng(seed.wrapping_mul(0x9E3779B97F4A7C15) | 1);
        let n = [2, 8, 16, 24, 40][r.below(5)];
        let mut defs: Vec<(String, String)> = vec![
            ("K0".into(), long_tuple(n, "`X")),
            ("K1".into(), long_tuple(n, "`Y")),
            ("L0".into(), format!("(N0, {})", tags[r.below(5)])),
            ("L1".into(), format!("(N1, {})", tags[r.below(5)])),
            ("N0".into(), format!("[Error<K0>, Error<L0>, {}]", tags[r.below(5)])),
            ("N1".into(), format!("[Error<K1>, Error<L1>, {}]", tags[r.below(5)])),
        ];
        let mut names: Vec<String> = defs.iter().map(|(n, _)| n.clone()).collect();
        for i in 0..1 + r.below(3) {
            let mut ms = std::collections::BTreeSet::from(["`Z".to_string()]);
            for _ in 0..2 + r.below(3) {
                let m = match r.below(10) {
                    0..5 => err(&names[r.below(names.len())], 1 + r.below(2)),
                    5..7 => tags[r.below(5)].to_string(),
                    _ => names[r.below(names.len())].clone(),
                };
                ms.insert(m);
            }
            let ms: Vec<String> = ms.into_iter().collect();
            defs.push((format!("D{i}"), format!("[{}]", ms.join(", "))));
            names.push(format!("D{i}"));
        }
        let mut pool: Vec<String> = vec![
            "[Error<K0>, Error<L0>, Error<N0>]".into(),
            "[Error<K1>, Error<L1>, Error<N1>]".into(),
        ];
        for _ in 0..6 {
            pool.push(err(&names[r.below(names.len())], 1 + r.below(3)));
        }
        for _ in 0..4 {
            let pivot = names[r.below(names.len())].clone();
            let mut ms = std::collections::BTreeSet::from([
                err(&pivot, 1),
                err(&pivot, 2 + r.below(2)),
            ]);
            if r.below(2) == 0 {
                ms.insert(err(&names[r.below(names.len())], 1 + r.below(3)));
            }
            let ms: Vec<String> = ms.into_iter().collect();
            pool.push(format!("[{}]", ms.join(", ")));
        }
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let pool: Vec<&str> = pool.iter().map(|t| &**t).collect();
        written_memos_agree(&defs, &pool);
    }
}

/// Error cycles `C<l>_j = [Error<C<l>_j+1 mod l>, tag]` of the lengths
/// `ls`, position 0 tagged `` `Mm `` where `shared`, `S` the union of
/// their heads, and `M0 = [Error<M0>, `Mm]`.
fn error_cycles(ls: &[usize], shared: bool) -> Vec<(String, String)> {
    let mut defs = vec![];
    for &l in ls {
        for j in 0..l {
            let tag = match j == 0 && shared {
                true => "`Mm".to_string(),
                false => format!("`K{l}_{j}"),
            };
            defs.push((
                format!("C{l}_{j}"),
                format!("[Error<C{l}_{}>, {tag}]", (j + 1) % l),
            ));
        }
    }
    let heads: Vec<String> = ls.iter().map(|l| format!("C{l}_0")).collect();
    defs.push(("S".into(), format!("[{}]", heads.join(", "))));
    defs.push(("M0".into(), "[Error<M0>, `Mm]".into()));
    defs
}

fn diff_pairs(defs: &[(String, String)], t: &str, less: &str) -> (String, usize) {
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, t);
    super::DIFF_PAIRS.with(|n| n.set(0));
    let rest = t.diff(&env, &parsed(&env, less)).unwrap();
    (rest.to_string(), super::DIFF_PAIRS.with(|n| n.get()))
}

// Over Error cycles of coprime lengths, whose exact residual repeats
// only after their lcm, the pairs diff walks grow with the lengths, not
// with their lcm.
#[test]
fn diff_over_error_cycles_walks_pairs_by_their_lengths() {
    let pairs = |ls: &[usize], shared| diff_pairs(&error_cycles(ls, shared), "M0", "S").1;
    let sets: [&[usize]; 4] = [&[2, 3], &[2, 3, 5], &[2, 3, 5, 7], &[2, 3, 5, 7, 11, 13]];
    let apart: Vec<usize> = sets.iter().map(|ls| pairs(ls, false)).collect();
    let shared: Vec<usize> = sets.iter().map(|ls| pairs(ls, true)).collect();
    assert_eq!((apart, shared), (vec![10, 17, 26, 54], vec![12, 22, 34, 62]));
}

// A name a subtrahend takes nothing from stays the name, at every
// depth, and a member it takes whole leaves nothing beside it: the
// residual of two recursive unions is built of their names, so a pair
// the walk left is the pair it comes back to.
#[test]
fn diff_keeps_a_name_it_takes_nothing_from() {
    let defs = [
        ("T0", "[Error<[T0, `A1]>, Error<T0>, `A0]"),
        ("T3", "[Error<T3>, null, `A3]"),
        ("U0", "[Error<[U0, U1]>, Error<U1>, `B0]"),
        ("U1", "[Error<U1>, `B1]"),
    ];
    let (env, t) = typed(&defs, "T0");
    let less = |t: &Type, less: &str| t.diff(&env, &parsed(&env, less)).unwrap();
    super::DIFF_PAIRS.with(|n| n.set(0));
    assert_eq!(less(&t, "U0").to_string(), "T0");
    assert_eq!(super::DIFF_PAIRS.with(|n| n.get()), 17);
    assert_eq!(less(&t, "i64").to_string(), "T0");
    assert_eq!(less(&parsed(&env, "[T0, T3]"), "T3").to_string(), "T0");
    assert_eq!(
        less(&parsed(&env, "Error<[T0, T3]>"), "Error<T3>").to_string(),
        "Error<T0>"
    );
}

// Names recurring through Error payloads leave a residual built of
// them, well inside the walk's pair budget.
#[test]
fn diff_over_names_recurring_through_errors_ends() {
    let defs: Vec<(String, String)> = [
        ("At", "[Error<Bt>, Error<Ct>, `R]"),
        ("Bt", "[Error<At>, `P]"),
        ("Ct", "[Array<Ct>, Error<Bt>]"),
        ("H", "[Error<Error<K>>, `Q]"),
        ("K", "[Error<H>, Error<K>, `P]"),
    ]
    .iter()
    .map(|(n, b)| (n.to_string(), b.to_string()))
    .collect();
    let rest = "[Error<Ct>, Error<Error<At>>, `R]".to_string();
    assert_eq!(diff_pairs(&defs, "At", "K"), (rest, 58));
}

/// How deep `t` nests Errors, each shared node walked once.
fn errors_nested(t: &Type) -> usize {
    fn go(t: &Type, seen: &mut AHashMap<usize, usize>) -> usize {
        let node = node_addr(t);
        if let Some(d) = node.and_then(|n| seen.get(&n)) {
            return *d;
        }
        let mut below = 0;
        t.for_each_child(&mut |c| below = below.max(go(c, seen)));
        let d = below + matches!(t, Type::Error(_)) as usize;
        if let Some(n) = node {
            seen.insert(n, d);
        }
        d
    }
    go(t, &mut AHashMap::default())
}

/// The pairs each of `arms` unfolds, taken in turn off `x`, and how
/// deep what it leaves nests Errors.
fn arms_cost(defs: &[(&str, &str)], x: &str, arms: &[&str]) -> Vec<(usize, usize)> {
    let (env, mut t) = typed(defs, x);
    let mut costs = vec![];
    for arm in arms {
        super::DIFF_PAIRS.with(|n| n.set(0));
        t = t.diff(&env, &parsed(&env, arm)).unwrap();
        costs.push((super::DIFF_PAIRS.with(|n| n.get()), errors_nested(&t)));
    }
    costs
}

// An Error whose payload's difference holds a minuend answered for a
// pair met again is rebuilt around it ERRORS_OVER_CUT deep and kept
// whole beyond.
#[test]
fn a_residual_nests_few_errors_over_a_pair_met_again() {
    let defs = [("T", "[Error<T>, `A, `C]"), ("U", "[Error<U>, `B, `C]")];
    let (env, _) = typed(&defs, "T");
    let nested = |name: &str, d: usize| {
        parsed(&env, &format!("{}{name}{}", "Error<".repeat(d), ">".repeat(d)))
    };
    let less = |d: usize| nested("T", d).diff(&env, &nested("U", d)).unwrap();
    assert_eq!(less(0).to_string(), "[Error<T>, `A]");
    assert_eq!(
        less(ERRORS_OVER_CUT).to_string(),
        nested("[Error<T>, `A]", ERRORS_OVER_CUT).to_string()
    );
    let whole = nested("T", ERRORS_OVER_CUT + 1);
    assert_eq!(less(ERRORS_OVER_CUT + 1).to_string(), whole.to_string());
}

// Arms testing recursive unions over a value of others, each taking a
// part of what reaches it through Errors: every walk ends inside its
// pair budget, on a residual a few Errors deep.
#[test]
fn residuals_over_two_families_of_recursive_unions_stay_shallow() {
    let through_arrays = [
        ("T0", "[Array<T1>, Error<T1>, Error<T0>, `A0]"),
        ("T1", "[Array<T1>, (T1, T0), Error<T1>, `A1]"),
        ("T2", "[Error<T2>, Error<[T1, T2]>, Array<T0>, `A2]"),
        ("U0", "[Array<U1>, Error<U1>, Error<U0>, `A0]"),
        ("U1", "[(U1, U0), Error<U1>, `A1]"),
        ("U2", "[Error<[U1, U2]>, Array<U0>, `A2]"),
    ];
    let costs = arms_cost(&through_arrays, "T2", &["U2", "Error<U1>"]);
    assert_eq!(costs, vec![(60, 1), (13, 4)]);
    let one_family = [
        ("T0", "[Error<T2>, Error<T3>, Error<T0>, `A0]"),
        ("T2", "[Error<[T2, T2]>, Array<T2>, `P2(T0), `A2]"),
        ("T3", "[Error<T0>, Error<[T0, T2]>, `A3]"),
    ];
    assert_eq!(arms_cost(&one_family, "T0", &["T3"]), vec![(479, 1)]);
    let four_a_side = [
        ("T0", "[Error<T2>, i64, Error<[T3, T0]>, `A0]"),
        ("T1", "[string, Error<T0>, `A1]"),
        ("T2", "[string, Error<T3>, Error<T2>, Array<T3>, `A2]"),
        ("T3", "[`P0(T1), Error<T2>, (T3, T1), Error<Error<T3>>, `A3]"),
        ("U0", "[Error<U2>, i64, Error<[U3, U0]>, `B0, null]"),
        ("U1", "[string, Error<U0>, `B1]"),
        ("U2", "[string, Error<U3>, Error<U2>, Array<U3>, `B2]"),
        ("U3", "[`P0(U1), (U3, U1), Error<Error<U3>>, `B3]"),
    ];
    let arms = ["U1", "Error<U2>", "U3", "U1", "Error<U2>"];
    let costs = arms_cost(&four_a_side, "T0", &arms);
    assert_eq!(costs, vec![(149, 4), (98, 4), (69, 4), (149, 4), (98, 4)]);
}

/// `T0 .. Tn-1`, each `[Error<Ti+1>, Error<Ti+2>, `Ai]` (indices mod
/// n), and `U0 .. Un-1` alike with `` `Bi ``: unions whose paths
/// branch at every level.
fn branching(n: usize) -> Vec<(String, String)> {
    let mut defs = vec![];
    for (name, tag) in [("T", "A"), ("U", "B")] {
        for i in 0..n {
            let (a, b) = ((i + 1) % n, (i + 2) % n);
            let body = format!("[Error<{name}{a}>, Error<{name}{b}>, `{tag}{i}]");
            defs.push((format!("{name}{i}"), body));
        }
    }
    defs
}

/// The steps diff takes (every part pair it walks) for `t` less `less`.
fn diff_steps(defs: &[(String, String)], t: &str, less: &str) -> usize {
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, t);
    super::DIFF_STEPS.with(|n| n.set(0));
    t.diff(&env, &parsed(&env, less)).unwrap();
    super::DIFF_STEPS.with(|n| n.get())
}

// Over branching recursive unions, an Error nesting `d` deep takes steps
// linear in `d`, and a family of `n` definitions stays within the pairs
// the walk may unfold.
#[test]
fn diff_over_branching_unions_is_bounded() {
    let nested = |d: usize| format!("{}`C{}", "Error<".repeat(d), ">".repeat(d));
    let deep: Vec<usize> =
        [8, 16].iter().map(|&d| diff_steps(&branching(2), "T0", &nested(d))).collect();
    let wide: Vec<usize> =
        [8, 16].iter().map(|&n| diff_steps(&branching(n), "T0", "U0")).collect();
    assert_eq!((deep, wide), (vec![99, 195], vec![14001, 14001]));
}

// could_match over a branching family answers an overlap once it has
// unfolded its pairs.
#[test]
fn could_match_over_branching_unions_is_bounded() {
    let defs: Vec<(String, String)> = branching(16);
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, "T0");
    MATCH_PAIRS.with(|n| n.set(0));
    let could = t.could_match(&env, &parsed(&env, "U0")).unwrap();
    let pairs = MATCH_PAIRS.with(|n| n.get());
    assert_eq!((could, pairs), (true, 14));
}

// A select over a DAG of named unions (Li = [Li-1, Mi-1], Mi = [Mi-1,
// Li-1]) takes an arm's test off each name once, and refutes a test
// nothing the names hold could match once per name, not once per path.
#[test]
fn diff_and_could_match_take_each_name_of_a_union_dag_once() {
    let defs = union_dag(20);
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, "L20");
    super::DIFF_PAIRS.with(|n| n.set(0));
    let rest = t.diff(&env, &parsed(&env, "`A")).unwrap();
    assert_eq!(rest.to_string(), "[`B, `C]");
    assert_eq!(super::DIFF_PAIRS.with(|n| n.get()), 39);
    MATCH_PAIRS.with(|n| n.set(0));
    assert!(!parsed(&env, "`D(i64)").could_match(&env, &t).unwrap());
    assert_eq!(MATCH_PAIRS.with(|n| n.get()), 39);
}

// Past the walk's budget a difference is wider than exact, and what it
// left out is no measure of what the subtrahend holds (the difference
// from it loses the error behind a name): diff_exact says so.
#[test]
fn diff_exact_past_the_budget_is_none() {
    let names: Vec<(String, String)> = (0..WALK_PAIRS + 100)
        .map(|i| (format!("N{i}"), format!("`N{i}")))
        .chain([("Zerr".to_string(), "Error<`E>".to_string())])
        .collect();
    let defs: Vec<(&str, &str)> = names.iter().map(|(n, b)| (&**n, &**b)).collect();
    let all = names.iter().map(|(n, _)| &**n).collect::<Vec<_>>().join(", ");
    let (env, t) = typed(&defs, &format!("[{all}, null]"));
    let error = Type::Primitive(Typ::Error.into());
    assert!(t.diff_exact(&env, &error).unwrap().is_none());
    let twice = t.diff(&env, &t.diff(&env, &error).unwrap()).unwrap();
    assert!(!twice.to_string().contains("Zerr"));
}

// Over names that each name the two before them, the paths to the
// first double at every level: each name is expanded once, and a
// member two names hold is one member, where it was first met.
#[test]
fn dispatch_members_expand_each_name_once() {
    let mut names = vec![
        ("L0".to_string(), "[`A, null, Error<`E>]".to_string()),
        ("M0".to_string(), "[`B, null]".to_string()),
    ];
    for i in 1..=40 {
        names.push((format!("L{i}"), format!("[L{}, M{}]", i - 1, i - 1)));
        names.push((format!("M{i}"), format!("[M{}, L{}]", i - 1, i - 1)));
    }
    let defs: Vec<(&str, &str)> = names.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, "L40");
    let members = Type::dispatch_members(&env, &t).unwrap();
    let printed = format_with_flags(PrintFlag::DerefTVars, || {
        members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
    });
    assert_eq!(printed, "null, Error<`E>, `A, `B");
}

// Two spellings of one type are one member, and a member another
// holds stands before it, whichever was met first.
#[test]
fn dispatch_arms_are_one_per_type_narrower_first() {
    let defs = [
        ("X", "[i64, string]"),
        ("Wide", "[Array<[i64, string]>, null]"),
        ("Narrow", "[Array<i64>, Array<X>, string]"),
        ("Zed", "[Array<i64>, Array<X>, string]"),
    ];
    let printed = |t: &str| {
        let (env, t) = typed(&defs, t);
        let members = Type::dispatch_arms(&env, &t).unwrap();
        format_with_flags(PrintFlag::DerefTVars, || {
            members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
        })
    };
    assert_eq!(printed("[Narrow, Wide]"), "string, Array<i64>, Array<X>, null");
    assert_eq!(printed("[Wide, Zed]"), "null, Array<i64>, Array<[i64, string]>, string");
    assert_eq!(
        printed("[Wide, Array<[null, i64, string]>, Narrow]"),
        "string, Array<i64>, Array<X>, null, Array<[i64, null, string]>"
    );
}

// A member whose every value the arms before it take is no arm, as
// the select over the arms would find it dead.
#[test]
fn dispatch_arms_leave_out_a_member_the_arms_before_cover() {
    let defs = [
        ("P", "[Error<`A>, null]"),
        ("Q", "[Error<`B>, string]"),
        ("R", "[Error<[`A, `B]>, i64]"),
        ("AB", "Error<[`A, `B]>"),
    ];
    let printed = |t: &str| {
        let (env, t) = typed(&defs, t);
        let members = Type::dispatch_arms(&env, &t).unwrap();
        format_with_flags(PrintFlag::DerefTVars, || {
            members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
        })
    };
    assert_eq!(printed("[R, Q, P]"), "null, Error<`A>, string, Error<`B>, i64");
    assert_eq!(printed("[AB, Error<`A>, Error<`B>]"), "Error<`A>, Error<`B>");
}

// Two members cross where one value may be of both and neither holds
// the other; the empty array is a value of every array type.
#[test]
fn dispatch_crossing_is_a_shared_value_neither_member_holds() {
    let defs = [
        ("S", "Array<[i64, string]>"),
        ("N", "Array<[i64, null]>"),
        ("Arr<'a>", "Array<'a>"),
        ("Rec<'a>", "{v: Array<'a>}"),
        ("L<'a>", "[`Cons('a, L<'a>), `Nil]"),
        ("P<'a>", "('a, i64)"),
    ];
    let crossing = |t: &str| {
        let (env, t) = typed(&defs, t);
        let members = Type::dispatch_members(&env, &t).unwrap();
        Type::dispatch_crossing(&env, &members).unwrap().is_some()
    };
    for t in [
        "[S, N]",
        "[Array<i64>, Array<string>]",
        "[List<i64>, List<string>]",
        "[Map<string, i64>, Map<string, string>]",
        "[(i64, [i64, string]), ([i64, null], i64)]",
        "[Error<[`A, `B]>, Error<[`B, `C]>]",
        "[`T(Array<i64>), `T(Array<string>)]",
        "[{a: Array<i64>}, {a: Array<string>}]",
        "[(i64, Array<i64>), (i64, Array<string>)]",
        "[(Arr<i64>, i64), (Arr<string>, i64)]",
        "[(Rec<i64>, i64), (Rec<string>, i64)]",
        "[(L<i64>, i64), (L<string>, i64)]",
        "[Error<Arr<i64>>, Error<Arr<string>>]",
    ] {
        assert!(crossing(t), "{t}")
    }
    for t in [
        "[Array<i64>, S]",
        "[Array<i64>, null, string]",
        "[(i64, i64), (string, string)]",
        "[(i64, i64), (i64, [i64, string])]",
        "[Error<`A>, Error<`B>, Error<[`A, `B]>]",
        "[`T(Array<i64>), `U(Array<string>)]",
        "[{a: Array<i64>}, {b: Array<string>}]",
        "[Array<i64>, Map<string, i64>, List<i64>]",
        "[(i64, Array<i64>), (string, Array<string>)]",
        "[(Arr<i64>, i64), (Arr<string>, string)]",
        "[(L<i64>, i64), (L<string>, string)]",
        "[(P<i64>, i64), (P<string>, i64)]",
        "[L<i64>, L<string>]",
    ] {
        assert!(!crossing(t), "{t}")
    }
}

// One definition applied to two open cells is two types, each
// expanded; applied to one cell twice, it is expanded once.
#[test]
fn dispatch_members_expand_a_name_per_open_cell() {
    let (env, t) = typed(&[("F<'t>", "['t, null]")], "(F<'a>, F<'b>, F<'a>)");
    let t = t.named_in(&mut AHashMap::default());
    let Type::Tuple(members) = &t else { unreachable!() };
    let t = Type::Set(members.clone());
    let members = Type::dispatch_members(&env, &t).unwrap();
    let printed = format_with_flags(PrintFlag::DerefTVars, || {
        members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
    });
    assert_eq!(printed, "null, 'a: unbound, 'b: unbound");
}

/// `T` and `U`, each `[Error<T>, Error<U>, tag]`, `T` less an Error
/// tower `d` deep of `` `A ``: a residual whose paths double at every
/// level, its parts shared.
fn residual(d: usize) -> (Env, Type) {
    let defs = [("T", "[Error<T>, Error<U>, `A]"), ("U", "[Error<T>, Error<U>, `B]")];
    let (env, t) = typed(&defs, "T");
    let tower = format!("{}`A{}", "Error<".repeat(d), ">".repeat(d));
    let r = t.diff(&env, &parsed(&env, &tower)).unwrap();
    (env, r)
}

/// The pairs and the steps diff takes for `t` less `less`, and the
/// difference, `None` where a budget widened it.
fn diff_cost(env: &Env, t: &Type, less: &str) -> (usize, usize, Option<Type>) {
    super::DIFF_PAIRS.with(|n| n.set(0));
    super::DIFF_STEPS.with(|n| n.set(0));
    let rest = t.diff_exact(env, &parsed(env, less)).unwrap();
    let pairs = super::DIFF_PAIRS.with(|n| n.get());
    (pairs, super::DIFF_STEPS.with(|n| n.get()), rest)
}

// A select's next arm subtracts from the residual the arms before it
// left, a DAG whose paths double at every level: each pair of its
// shared parts is walked once, through a named pair in progress below
// it, so the cost grows with the depth and the difference stays exact.
#[test]
fn diff_of_a_shared_residual_walks_each_part_once() {
    let costs: Vec<_> = [8, 12, 16]
        .iter()
        .map(|&d| {
            let (env, r) = residual(d);
            let (pairs, _, rest) = diff_cost(&env, &r, "Error<U>");
            let tower = format!("{}`B{}", "Error<".repeat(d + 1), ">".repeat(d + 1));
            let (_, steps, deeper) = diff_cost(&env, &r, &tower);
            let rest = rest.map(|r| r.to_string());
            (pairs, rest, steps, deeper.is_some())
        })
        .collect();
    let rest = Some("[Error<`A>, `A]".to_string());
    assert_eq!(
        costs,
        vec![
            (17, rest.clone(), 148, true),
            (25, rest.clone(), 198, true),
            (33, rest, 245, true)
        ]
    );
}

// Over residuals of the doubling family, where a pair's difference is
// kept only while the path holds nothing its walk reached, the memos
// change no answer.
#[test]
fn memos_change_no_answer_over_shared_residuals() {
    let (env, _) = residual(0);
    let mut pool: Vec<Type> = [2, 3, 5]
        .iter()
        .map(|&d| {
            let tower = format!("{}`A{}", "Error<".repeat(d), ">".repeat(d));
            parsed(&env, "T").diff(&env, &parsed(&env, &tower)).unwrap()
        })
        .collect();
    for t in ["T", "U", "Error<U>", "Error<Error<`B>>", "[Error<T>, `A]"] {
        pool.push(parsed(&env, t));
    }
    memos_agree(&env, &pool);
}

// A difference kept for a pair of shared unions is read again only
// where the path holds nothing its walk reached: V's rest less U's,
// each a residual of shared parts, meets a part first off the path of
// a pair its walk enters and again beneath that pair.
#[test]
fn memos_change_no_answer_over_shared_parts() {
    let (env, _) = typed(
        &[
            ("T", "[`C, Array<V>]"),
            ("U", "[Error<Error<U>>, Error<V>, Error<T>, `A]"),
            ("V", "[Array<W>, Error<Error<U>>, `B]"),
            ("W", "[Error<Error<T>>, Error<U>, List<T>, List<W>, `C]"),
        ],
        "null",
    );
    let less = |t: &str, arms: &[&str]| {
        arms.iter().fold(parsed(&env, t), |r, a| r.diff(&env, &parsed(&env, a)).unwrap())
    };
    let pool = [
        less(
            "U",
            &[
                "`A",
                "[Error<List<`B>>, Error<T>]",
                "List<U>",
                "Error<`B>",
                "Error<Error<Error<List<Error<Error<Error<`B>>>>>>>",
            ],
        ),
        less("V", &["Error<Array<Array<Error<Error<Error<`B>>>>>>"]),
    ];
    memos_agree(&env, &pool);
}

/// Walks asking whether a union is one of several, each holding the
/// cell at the head of one long chain of forwarding links, read the
/// chain's end once while no cell is written.
#[test]
fn walks_as_one_of_reads_a_long_chain_once() {
    let n = 2000;
    let cells: Vec<TVar> =
        (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
    for c in &cells {
        c.set_level(Level::TOP)
    }
    for w in cells.windows(2) {
        w[0].bind(Type::TVar(w[1].clone()))
    }
    let union = |t: Typ| {
        Type::Set(TypSlice::from_iter([
            Type::TVar(cells[0].clone()),
            Type::Primitive(t.into()),
        ]))
    };
    let members = [Typ::I64, Typ::F64, Typ::String, Typ::Bool].map(union);
    CHAIN_STEPS.with(|s| s.set(0));
    let mut ends = StandingEnds::default();
    assert!(!union(Typ::U8).walks_as_one_of(&members, &mut ends));
    assert!(!union(Typ::U16).walks_as_one_of(&members, &mut ends));
    let steps = CHAIN_STEPS.with(|s| s.get());
    assert!(steps <= n + 8, "{steps} links walked for {} members", members.len());
    assert!(union(Typ::Bool).walks_as_one_of(&members, &mut ends));
}

#[test]
fn a_cell_met_beside_itself_pairs_with_no_other() {
    let cell = |n: &str| Type::TVar(TVar::empty_generic(arcstr::ArcStr::from(n)));
    let written = |src: &str, cells: &[(&str, &Type)]| {
        let known: AHashMap<arcstr::ArcStr, Type> =
            cells.iter().map(|(n, t)| (arcstr::ArcStr::from(*n), (*t).clone())).collect();
        parse_type(src)
            .unwrap()
            .scope_refs(&crate::expr::ModPath::root())
            .replace_tvars(&known)
    };
    let (a, b, c) = (cell("a"), cell("b"), cell("c"));
    let f0 = written("fn<'a: Any>(x: 'a) -> 'a", &[("a", &a)]);
    let shared = written("fn<'a: Any, 'b: Any>(x: 'a) -> 'b", &[("a", &a), ("b", &b)]);
    let apart = written("fn<'c: Any, 'b: Any>(x: 'c) -> 'b", &[("c", &c), ("b", &b)]);
    let renamed = written("fn<'c: Any>(x: 'c) -> 'c", &[("c", &c)]);
    assert!(!union_identical(&f0, &shared));
    assert!(!union_identical(&shared, &f0));
    assert!(!union_identical(&f0, &apart));
    assert!(union_identical(&f0, &renamed));
    // Unquantified outer generic cells never alpha-pair.
    let unq_a = written("fn(x: 'a) -> 'a", &[("a", &a)]);
    let unq_c = written("fn(x: 'c) -> 'c", &[("c", &c)]);
    assert!(!union_identical(&unq_a, &unq_c));

    // Also when the shared cell stands inside a shared composite Arc or a bound cell.
    let arr_a = Type::Array(TypArc::new(a.clone()));
    let bound_c = cell("c");
    let Type::TVar(cv) = &bound_c else { unreachable!() };
    cv.bind(arr_a.clone());
    let g0 = written("fn(x: 'p) -> 'a", &[("p", &arr_a), ("a", &a)]);
    let g1 = written("fn(x: 'p) -> 'b", &[("p", &arr_a), ("b", &b)]);
    assert!(!union_identical(&g0, &g1));
    let h0 = written("fn(x: 'c) -> 'a", &[("c", &bound_c), ("a", &a)]);
    let h1 = written("fn(x: 'c) -> 'b", &[("c", &bound_c), ("b", &b)]);
    assert!(!union_identical(&h0, &h1));
}

#[test]
fn a_bound_cell_on_the_right_keeps_the_sides() {
    let cell = |n: &str| Type::TVar(TVar::empty_generic(arcstr::ArcStr::from(n)));
    let written = |src: &str, cells: &[(&str, &Type)]| {
        let known: AHashMap<arcstr::ArcStr, Type> =
            cells.iter().map(|(n, t)| (arcstr::ArcStr::from(*n), (*t).clone())).collect();
        parse_type(src)
            .unwrap()
            .scope_refs(&crate::expr::ModPath::root())
            .replace_tvars(&known)
    };
    let (a, b, c, e) = (cell("a"), cell("b"), cell("c"), cell("e"));
    let f0 = written("fn(x: Array<'a>, y: 'a) -> null", &[("a", &a)]);
    let Type::TVar(cv) = &c else { unreachable!() };
    cv.bind(written("Array<'b>", &[("b", &b)]));
    let bound = written("fn(x: 'c, y: 'e) -> null", &[("c", &c), ("e", &e)]);
    let plain = written("fn(x: Array<'b>, y: 'e) -> null", &[("b", &b), ("e", &e)]);
    assert!(!union_identical(&f0, &bound));
    assert!(!union_identical(&bound, &f0));
    assert!(!union_identical(&f0, &plain));
}

#[test]
fn members_of_one_alternative_collapse_only_as_they_stand() {
    let (env, _) = typed(&[("R<'f>", "{f: 'f}"), ("Pair<'f>", "('f, 'f)")], "null");
    let parse_pair = |written: &str| {
        let t = parsed(&env, written).named_in(&mut AHashMap::default());
        let Type::Set(ref ms) = t else { unreachable!("{t}") };
        (ms[0].clone(), ms[1].clone())
    };
    // Bare functions of one alternative stay two.
    let (p, q) = parse_pair("[fn(q: 'c) -> i64, fn(q: 'd) -> i64]");
    let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
    assert!(matches!(&u, Type::Set(ms) if ms.len() == 2), "{u}");
    // Linear applied typedef keeps both distinct function members inside the param.
    let (p, q) = parse_pair("[R<fn(q: 'c) -> i64>, R<fn(q: 'd) -> i64>]");
    let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
    assert!(
        matches!(&u, Type::Ref(r) if matches!(&r.params[0], Type::Set(ms) if ms.len() == 2)),
        "{u}"
    );
    // Non-linear applied typedef of one alternative stays two members.
    let (p, q) = parse_pair("[Pair<fn(q: 'c) -> i64>, Pair<fn(q: 'd) -> i64>]");
    let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
    assert!(matches!(&u, Type::Set(ms) if ms.len() == 2), "{u}");
    // Variant with two differing positions (one differing only by renaming) stays two.
    let (p, q) = parse_pair("[`P(fn(q: 'c) -> i64, i64), `P(fn(q: 'd) -> i64, string)]");
    let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
    assert!(matches!(&u, Type::Set(ms) if ms.len() == 2), "{u}");
}

#[test]
fn diff_subtracts_maps_and_open_cells_under_any() {
    let (env, _) = typed(&[], "null");
    for (t0, t1, empty) in [
        ("Map<string, i64>", "Map<Any, Any>", true),
        ("Map<string, i64>", "Map<string, Any>", true),
        ("Map<string, 'a>", "Map<string, Any>", true),
        ("Map<string, 'a>", "Map<Any, Any>", true),
        ("Map<string, i64>", "Map<i64, Any>", false),
        ("Array<'a>", "Array<Any>", true),
        ("List<'a>", "List<Any>", true),
        ("'a", "Any", true),
    ] {
        let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
        assert_eq!(d.is_uninhabited(), empty, "{t0} - {t1} = {d}");
    }
    // Open cell less another cell bound to Any is empty.
    let a = Type::TVar(TVar::empty_named(literal!("a")));
    let b_var = TVar::empty_named(literal!("b"));
    b_var.bind(Type::Any);
    let d = a.diff(&env, &Type::TVar(b_var)).unwrap();
    assert!(d.is_uninhabited(), "{d}");
}

#[test]
fn diff_one_part_keeps_lone_open_cell_after_subtracting_null() {
    let (env, _) = typed(&[], "null");
    let t0 = parsed(&env, "`B(['b, null])");
    let t1 = parsed(&env, "`B(null)");
    let d = t0.diff(&env, &t1).unwrap();
    assert_eq!(d.to_string(), "`B('b)");
    let t0 = parsed(&env, "(['b, null], i64)");
    let t1 = parsed(&env, "(null, Any)");
    let d = t0.diff(&env, &t1).unwrap();
    assert_eq!(d.to_string(), "('b, i64)");
}

#[test]
fn diff_of_two_tuple_dags_is_linear_in_their_nodes() {
    let env = Env::default();
    let dag = |leaf: &str, depth: usize| {
        let mut t = parsed(&env, leaf);
        for _ in 0..depth {
            t = Type::Tuple(TypSlice::from_iter([t.clone(), t.clone()]));
        }
        t
    };
    let bound_dag = |leaf: &str, depth: usize| {
        let mut t = parsed(&env, leaf);
        for i in 0..depth {
            let tv = TVar::empty_named(arcstr::format!("n{i}"));
            tv.bind(t);
            let v = Type::TVar(tv);
            t = Type::Tuple(TypSlice::from_iter([v.clone(), v]));
        }
        t
    };
    for depth in [16, 26] {
        let narrow = dag("(i64, i64)", depth);
        let wide = dag("([i64, null], i64)", depth);
        super::HELD_STEPS.with(|n| n.set(0));
        assert!(narrow.diff(&env, &wide).unwrap().is_uninhabited());
        let steps = super::HELD_STEPS.with(|n| n.get());
        assert!(
            steps <= depth * 8 + 128,
            "bare tuple DAG depth {depth} took {steps} Held steps"
        );

        let narrow_b = bound_dag("(i64, i64)", depth);
        let wide_b = bound_dag("([i64, null], i64)", depth);
        super::HELD_STEPS.with(|n| n.set(0));
        assert!(narrow_b.diff(&env, &wide_b).unwrap().is_uninhabited());
        let steps_b = super::HELD_STEPS.with(|n| n.get());
        assert!(
            steps_b <= depth * 12 + 128,
            "bound-cell DAG depth {depth} took {steps_b} Held steps"
        );
    }
}

#[test]
fn union_of_many_struct_alternatives_collapses_linearly() {
    let env = Env::default();
    let structs: Vec<Type> = (0..2000)
        .map(|_| {
            Type::Struct(TypSlice::from_iter([
                (literal!("x"), Type::Primitive(Typ::I64.into()), Default::default()),
                (literal!("y"), Type::Primitive(Typ::String.into()), Default::default()),
            ]))
        })
        .collect();
    let refs: Vec<&Type> = structs.iter().collect();
    super::HELD_READS.with(|n| n.set(0));
    let u = Type::union(&env, &refs).unwrap();
    assert_eq!(u.to_string(), "{ x: i64, y: string }");
    assert_eq!(super::HELD_READS.with(|n| n.get()), 0);
    // Indexed `apart` also handles many distinct alternatives in O(1) lookup.
    let mut alts = Alternatives::new(structs.iter().cloned().collect());
    super::HELD_READS.with(|n| n.set(0));
    for w in structs.windows(2) {
        assert!(!alts.apart(&w[0], &w[1]));
        assert!(alts.apart(&w[0], &w[0]));
    }
    assert_eq!(super::HELD_READS.with(|n| n.get()), 1);
}

#[test]
fn fn_union_identical_never_pairs_enclosing_live_written_or_rigid_cells() {
    use crate::{
        LambdaId,
        typ::{FnArgKind, FnArgType, FnType, tvar::Level},
    };
    let env = Env::default();
    let make_fn0 = |ret: &Type| {
        Type::Fn(TypArc::new(FnType {
            rtype: ret.clone(),
            throws: Type::Bottom,
            ..FnType::default()
        }))
    };

    // Enclosing rigid Level::Def variables (`'a`, `'b`) must not pair.
    let def_owner = LambdaId::new();
    let def_a = crate::typ::RigidRef::single(
        literal!("a"),
        [],
        [],
        Level::Def { depth: 1, owner: def_owner },
        true,
        0,
    );
    let def_b = crate::typ::RigidRef::single(
        literal!("b"),
        [],
        [],
        Level::Def { depth: 1, owner: def_owner },
        true,
        0,
    );
    let f_def_a = make_fn0(&Type::Rigid(def_a));
    let f_def_b = make_fn0(&Type::Rigid(def_b));
    assert!(!union_identical(&f_def_a, &f_def_b));
    assert!(union_identical(&f_def_a, &f_def_a));
    assert!(!super::union_collapses(&f_def_a, &f_def_b, &mut super::Collapsing::new()));

    // Non-rigid Level::Def variables must not pair either.
    let live_a = TVar::empty_named(literal!("la"));
    live_a.set_level(Level::Def { depth: 1, owner: def_owner });
    let live_b = TVar::empty_named(literal!("lb"));
    live_b.set_level(Level::Def { depth: 1, owner: def_owner });
    assert!(!union_identical(
        &make_fn0(&Type::TVar(live_a)),
        &make_fn0(&Type::TVar(live_b)),
    ));

    // Top-level cells must not pair.
    let top_a = TVar::empty_named(literal!("ta"));
    top_a.set_level(Level::Top);
    let top_b = TVar::empty_named(literal!("tb"));
    top_b.set_level(Level::Top);
    assert!(!union_identical(
        &make_fn0(&Type::TVar(top_a.clone())),
        &make_fn0(&Type::TVar(top_b.clone())),
    ));
    // `same_up_to_renaming` still equates separate definitions' top-level cells.
    assert!(
        make_fn0(&Type::TVar(top_a))
            .same_up_to_renaming(&env, &make_fn0(&Type::TVar(top_b)))
    );

    // Body-written Level::Written cells must not pair.
    let wr_a = TVar::empty_named(literal!("wa"));
    wr_a.set_level(Level::Written);
    let wr_b = TVar::empty_named(literal!("wb"));
    wr_b.set_level(Level::Written);
    assert!(
        !union_identical(&make_fn0(&Type::TVar(wr_a)), &make_fn0(&Type::TVar(wr_b)),)
    );

    // Rigid Level::Generic variables must not pair.
    let rg_a =
        crate::typ::RigidRef::single(literal!("ra"), [], [], Level::GENERIC, false, 0);
    let rg_b =
        crate::typ::RigidRef::single(literal!("rb"), [], [], Level::GENERIC, false, 0);
    assert!(!union_identical(
        &make_fn0(&Type::Rigid(rg_a)),
        &make_fn0(&Type::Rigid(rg_b))
    ));

    // Declared quantifier membership parity: declared vs undeclared generic
    // variables must not pair.
    let qa = TVar::empty_generic(literal!("a"));
    let ub = TVar::empty_generic(literal!("b"));
    let f_q0 = Type::Fn(
        FnType {
            args: TypSlice::from_iter([
                FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: Type::TVar(qa.clone()),
                },
                FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("y")) },
                    typ: Type::TVar(ub.clone()),
                },
            ]),
            rtype: Type::Tuple(TypSlice::from_iter([
                Type::TVar(qa.clone()),
                Type::TVar(ub),
            ])),
            throws: Type::Bottom,
            ..FnType::default()
        }
        .declaring(&[(qa, Type::Any)])
        .unwrap(),
    );
    let qc = TVar::empty_generic(literal!("c"));
    let ud = TVar::empty_generic(literal!("d"));
    let f_q1_swapped = Type::Fn(
        FnType {
            args: TypSlice::from_iter([
                FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: Type::TVar(ud.clone()),
                },
                FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("y")) },
                    typ: Type::TVar(qc.clone()),
                },
            ]),
            rtype: Type::Tuple(TypSlice::from_iter([
                Type::TVar(ud),
                Type::TVar(qc.clone()),
            ])),
            throws: Type::Bottom,
            ..FnType::default()
        }
        .declaring(&[(qc, Type::Any)])
        .unwrap(),
    );
    assert!(!union_identical(&f_q0, &f_q1_swapped));
}

#[test]
fn union_and_diff_handle_type_app_cells_and_sets() {
    let env = Env::default();
    let f = TVar::empty_generic(literal!("f"));
    let g = TVar::empty_generic(literal!("g"));
    let a = TVar::empty_generic(literal!("a"));
    let b = TVar::empty_generic(literal!("b"));
    let i64_ty = Type::Primitive(Typ::I64.into());
    let str_ty = Type::Primitive(Typ::String.into());
    let app = |c: &TVar, arg: &Type| {
        Type::App(TypArc::new(Type::TVar(c.clone())), TypArc::new(arg.clone()))
    };

    // Distinct open constructor applications must NOT collapse in union.
    let fa = app(&f, &Type::TVar(a.clone()));
    let gb = app(&g, &Type::TVar(b));
    let u = Type::union(&env, &[&fa, &gb]).unwrap();
    let Type::Set(ms) = &u else { panic!("expected 2-member Set, got {u}") };
    assert_eq!(ms.len(), 2);

    // Same cells collapse.
    let fa2 = app(&f, &Type::TVar(a));
    let u_same = Type::union(&env, &[&fa, &fa2]).unwrap();
    assert!(matches!(u_same, Type::App(..)));

    // Union with a Set flattens cleanly rather than nesting.
    let f_i64 = app(&f, &i64_ty);
    let g_i64 = app(&g, &i64_ty);
    let set_g_str = Type::Set(TypSlice::from_iter([g_i64.clone(), str_ty.clone()]));
    let u_flat = Type::union(&env, &[&f_i64, &set_g_str]).unwrap();
    let Type::Set(ms) = &u_flat else { panic!("expected 3-member Set, got {u_flat}") };
    assert_eq!(ms.len(), 3);

    // Filled `App` expands in `union` and `diff`.
    let h = TVar::empty_generic(literal!("h"));
    h.bind(Type::Array(TypArc::new(Type::Hole)));
    let h_i64 = app(&h, &i64_ty);
    let arr_i64 = Type::Array(TypArc::new(i64_ty.clone()));
    let u_filled = Type::union(&env, &[&h_i64, &arr_i64]).unwrap();
    assert_eq!(u_filled.to_string(), "Array<i64>");
    assert!(h_i64.diff(&env, &arr_i64).unwrap().is_uninhabited());

    // `Set.diff(App)` and `App.diff(Set)` handle `App` properly.
    let set_f_str = Type::Set(TypSlice::from_iter([f_i64.clone(), str_ty.clone()]));
    assert_eq!(set_f_str.diff(&env, &f_i64).unwrap(), str_ty);
    let kept = set_f_str.diff(&env, &g_i64).unwrap();
    let Type::Set(ms) = &kept else {
        panic!("expected unchanged 2-member Set, got {kept}")
    };
    assert_eq!(ms.len(), 2);
    assert!(f_i64.diff(&env, &set_f_str).unwrap().is_uninhabited());
}

#[test]
fn non_positive_cycle_matches_brute_force_on_small_matrices() {
    fn brute_has_other(
        n: usize,
        cost: &impl Fn(usize, usize) -> Option<usize>,
        forced: Option<(usize, usize)>,
    ) -> Option<(usize, usize)> {
        let limit: usize = (0..n).try_fold(0usize, |s, i| cost(i, i).map(|c| s + c))?;
        fn dfs(
            n: usize,
            i: usize,
            spent: usize,
            limit: usize,
            cost: &impl Fn(usize, usize) -> Option<usize>,
            forced: Option<(usize, usize)>,
            taken: &mut [bool],
            moved: Option<(usize, usize)>,
        ) -> Option<(usize, usize)> {
            if i == n {
                return moved;
            }
            for j in 0..n {
                if taken[j] {
                    continue;
                }
                if let Some((fi, fj)) = forced
                    && i == fi
                    && j != fj
                {
                    continue;
                }
                let Some(c) = cost(i, j) else { continue };
                if spent + c > limit {
                    continue;
                }
                taken[j] = true;
                let m = moved.or((i != j).then_some((i, j)));
                if let Some(ans) = dfs(n, i + 1, spent + c, limit, cost, forced, taken, m)
                {
                    taken[j] = false;
                    return Some(ans);
                }
                taken[j] = false;
            }
            None
        }
        let mut taken = vec![false; n];
        dfs(n, 0, 0, limit, cost, forced, &mut taken, None)
    }

    // Targeted edge cases: zero cycle + negative cycle together, 3-cycle,
    // missing diagonal, n < 2.
    assert_eq!(super::non_positive_cycle(1, |_, _| Some(1)), None);
    assert_eq!(
        super::non_positive_cycle(3, |i, j| (i != 1 || j != 1).then_some(1)),
        None
    );
    // Zero cycle (0 <-> 1) plus negative cycle (2 <-> 3).
    let mixed = [
        [Some(2), Some(2), None, None],
        [Some(2), Some(2), None, None],
        [None, None, Some(2), Some(1)],
        [None, None, Some(1), Some(2)],
    ];
    let got = super::non_positive_cycle(4, |i, j| mixed[i][j]).unwrap();
    assert_ne!(got.0, got.1);
    assert!(brute_has_other(4, &|i, j| mixed[i][j], Some(got)).is_some());

    // Randomized equivalence over n = 2..=6.
    let mut seed = 0x5eed_cafe_1234_5678u64;
    let mut next_u64 = || {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        seed
    };
    let mut found_some = 0usize;
    let mut found_none = 0usize;
    for n in 2..=6 {
        for _ in 0..200 {
            let mut mat = vec![None; n * n];
            for i in 0..n {
                mat[i * n + i] = Some((next_u64() % 4) as usize + 1);
                for j in 0..n {
                    if i != j && next_u64() % 4 != 0 {
                        mat[i * n + j] = Some((next_u64() % 5) as usize);
                    }
                }
            }
            let cost = |i: usize, j: usize| mat[i * n + j];
            let fast = super::non_positive_cycle(n, cost);
            let brute = brute_has_other(n, &cost, None);
            assert_eq!(fast.is_some(), brute.is_some(), "n={n} mat={mat:?}");
            if let Some((i, j)) = fast {
                found_some += 1;
                assert_ne!(i, j);
                assert!(cost(i, j).is_some());
                assert!(
                    brute_has_other(n, &cost, Some((i, j))).is_some(),
                    "returned ({i}, {j}) has no witnessing permutation in mat={mat:?}"
                );
            } else {
                found_none += 1;
            }
        }
    }
    assert!(found_some > 100 && found_none > 100, "{found_some} / {found_none}");
}

#[test]
fn another_pairing_large_union_is_polynomial() {
    use crate::typ::{FnArgKind, FnArgType, FnType};
    use std::time::Instant;

    // Direct n = 20 worst case (`cost(i, i) = 1`, `cost(i, j) = 2` for `i != j`):
    // would hang under O(n!) backtracking; finishes in milliseconds here.
    let n = 20;
    let t0 = Instant::now();
    assert_eq!(
        super::non_positive_cycle(n, |i, j| Some(if i == j { 1 } else { 2 })),
        None
    );
    // Same n = 20 with one cheap 2-cycle at the end.
    let cheap = super::non_positive_cycle(n, |i, j| {
        Some(if i == j || (i == 18 && j == 19) || (i == 19 && j == 18) { 1 } else { 2 })
    });
    assert_eq!(cheap, Some((18, 19)));

    // End-to-end `Type::Fn` with two n = 20 unions hitting `another_pairing`.
    let shared: Vec<TVar> =
        (0..n).map(|i| TVar::empty_generic(arcstr::format!("s{i}"))).collect();
    let left: Vec<TVar> =
        (0..n).map(|i| TVar::empty_generic(arcstr::format!("u{i}"))).collect();
    let right: Vec<TVar> =
        (0..n).map(|i| TVar::empty_generic(arcstr::format!("v{i}"))).collect();
    let make_fn = |a: &[TVar], b: &[TVar]| {
        let union =
            Type::Set(TypSlice::from_iter(a.iter().zip(b.iter()).map(|(x, y)| {
                Type::Tuple(TypSlice::from_iter([
                    Type::TVar(x.clone()),
                    Type::TVar(y.clone()),
                ]))
            })));
        let quantifiers =
            triomphe::Arc::from_iter(a.iter().chain(b.iter()).map(|tv| tv.name.clone()));
        Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("x")) },
                typ: union,
            }]),
            rtype: Type::Primitive(Typ::Null.into()),
            throws: Type::Bottom,
            quantifiers,
            ..FnType::default()
        }))
    };
    let f0 = make_fn(&shared, &left);
    let f1 = make_fn(&shared, &right);
    let mut collapsing = super::Collapsing::new();
    assert!(super::union_collapses(&f0, &f1, &mut collapsing));
    assert!(collapsing.ambiguity.is_none());

    // Swapping the last two shared cells yields an equal-cost 2-cycle (18, 19).
    let mut shared_dup = shared.clone();
    shared_dup[19] = shared[18].clone();
    let f2 = make_fn(&shared_dup, &left);
    let f3 = make_fn(&shared_dup, &right);
    let mut collapsing2 = super::Collapsing::new();
    assert!(super::union_collapses(&f2, &f3, &mut collapsing2));
    assert!(collapsing2.ambiguity.is_some());

    assert!(
        t0.elapsed().as_secs_f64() < 5.0,
        "n = 20 another_pairing took {:?}",
        t0.elapsed()
    );
}

#[test]
fn same_up_to_renaming_distinguishes_nested_parameterized_typedefs() {
    let (env, _) = crate::typ::cast::tests::typed(&[("Box<'a>", "`B('a)")], "null");
    let a = crate::typ::cast::tests::parsed(&env, "Box<Box<string>>");
    let b = crate::typ::cast::tests::parsed(&env, "`B(`B(i64))");
    let c = crate::typ::cast::tests::parsed(&env, "`B(`B(string))");
    assert!(!a.same_up_to_renaming(&env, &b));
    assert!(!b.same_up_to_renaming(&env, &a));
    assert!(a.same_up_to_renaming(&env, &c));
    assert!(c.same_up_to_renaming(&env, &a));
}
