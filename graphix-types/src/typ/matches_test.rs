use super::{MATCH_CALLS, MATCH_PAIRS, REST_STEPS};
use crate::typ::cast::tests::{parsed, typed};

fn shares_value(defs: &[(&str, &str)], t0: &str, t1: &str) -> bool {
    let (env, _) = typed(defs, "null");
    parsed(&env, t0).shares_value(&env, &parsed(&env, t1)).unwrap()
}

#[test]
fn recursive_types_share_a_value_only_where_a_finite_one_is_of_both() {
    let apart = [
        ("Ti", "[`L(i64), `N(Ti, Ti)]"),
        ("Ts", "[`L(string), `N(Ts, Ts)]"),
        ("Ei", "`N(Ei)"),
        ("Es", "`N(Es)"),
    ];
    assert!(!shares_value(&apart, "Ti", "Ts"));
    assert!(!shares_value(&apart, "`N(Ti, Ti)", "`N(Ts, Ts)"));
    assert!(!shares_value(&apart, "Ei", "Es"));
    assert!(shares_value(&apart, "Ti", "Ti"));
    let meet = [
        ("Ti", "[`L(i64), `N(Ti, Ti)]"),
        ("Tj", "[`L(i64), `N(Tj, Tj)]"),
        ("Lp", "[`L(i64), `L(string), `N(Lp, Lp)]"),
        ("Ts", "[`L(string), `N(Ts, Ts)]"),
    ];
    assert!(shares_value(&meet, "Ti", "Tj"));
    assert!(shares_value(&meet, "Ti", "Lp"));
    assert!(shares_value(&meet, "Ts", "Lp"));
}

// Ua against Ub is walked with the pair Ta, Tb in progress and read
// apart there; Ta, Tb then share `Z, so Ua, Ub, asked again beside it,
// share `M(`Z).
#[test]
fn a_pair_apart_on_one_in_progress_is_asked_again_when_that_pair_shares() {
    let defs = [
        ("Ta", "[`N(Ua), `Z]"),
        ("Tb", "[`N(Ub), `Z]"),
        ("Ua", "`M(Ta)"),
        ("Ub", "`M(Tb)"),
    ];
    assert!(shares_value(&defs, "Ta", "Tb"));
    assert!(shares_value(&defs, "(Ta, Ua)", "(Tb, Ub)"));
    assert!(shares_value(&defs, "(Ua, Ta)", "(Ub, Tb)"));
}

fn could_match(defs: &[(&str, String)], t0: &str, t1: &str) -> bool {
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (*n, &**b)).collect();
    let (env, _) = typed(&defs, "null");
    parsed(&env, t0).could_match(&env, &parsed(&env, t1)).unwrap()
}

// Error<N0> against Error<N1> walks a pair of names in progress
// (assumed to overlap) and fails, past the walk's first
// `NodePairs::EAGER` nodes when K0 and K1 are long: the answer is the
// same at every length.
#[test]
fn could_match_keeps_no_true_a_pair_in_progress_gave() {
    for n in [4, 8, 12, 16, 20, 24, 28, 32, 40] {
        let k = |last: &str| format!("({}{last})", "`A, ".repeat(n));
        let defs = [
            ("K0", k("`X")),
            ("K1", k("`Y")),
            ("L0", "(N0, `P)".into()),
            ("L1", "(N1, `Q)".into()),
            ("N0", "[Error<K0>, Error<L0>, `Y]".into()),
            ("N1", "[Error<K1>, Error<L1>, `W]".into()),
            ("S0", "[Error<K0>, Error<L0>, Error<N0>]".into()),
            ("S1", "[Error<K1>, Error<L1>, Error<N1>]".into()),
        ];
        assert!(!could_match(&defs, "S0", "S1"), "{n}");
    }
    for (n, m) in [(4, 3), (4, 4), (6, 4), (6, 6)] {
        let tags = |p: &str, n: usize| {
            let ts: Vec<String> = (0..n).map(|i| format!("`{p}{i}")).collect();
            format!("[{}]", ts.join(", "))
        };
        let defs = [
            ("PX", tags("Pa", n)),
            ("PY", tags("Pb", m)),
            ("PA", "[`K(PX), `L(PX)]".into()),
            ("PB", "[`K(PY), `L(PY)]".into()),
            ("EA", "Error<QA>".into()),
            ("EB", "Error<QB>".into()),
            ("QA", "[(EA, `X), `Na]".into()),
            ("QB", "[(EB, `Y), `Nb]".into()),
        ];
        let (t0, t1) = ("[`A(PA), `G(QA), `M(EA)]", "[`A(PB), `G(QB), `M(EB)]");
        assert!(!could_match(&defs, t0, t1), "{n} {m}");
    }
}

// A true a pair in progress gave goes when that pair fails: A against
// B walks C against D while the pair A, B is in progress, then fails
// at `K, `L, so C against D, asked again, fails too. P0 and P1 take
// the walk past `NodePairs::EAGER`. In the first,
// C against D reuses A2 against B2, which rests on A, B; in the
// second, A3 against B3 rests on A2, B2, which rests on A, B.
#[test]
fn a_true_resting_on_a_failed_pair_goes_with_it() {
    let pad = format!("({}`A)", "`A, ".repeat(70));
    let shapes = [
        vec![
            ("A2", "[Error<A>, `M]"),
            ("B2", "[Error<B>, `N]"),
            ("C", "[(A2, `Z), `Q]"),
            ("D", "[(B2, `Z), `R]"),
        ],
        vec![
            ("A2", "(A3, Error<A>)"),
            ("B2", "(B3, Error<B>)"),
            ("A3", "[Error<A2>, `S]"),
            ("B3", "[Error<B2>, `T]"),
            ("C", "[(A3, `Z), `Q]"),
            ("D", "[(B3, `Z), `R]"),
        ],
    ];
    for shape in shapes {
        let mut defs = vec![
            ("P0", pad.clone()),
            ("P1", pad.clone()),
            ("A", "(P0, A2, C, `K)".into()),
            ("B", "(P1, B2, D, `L)".into()),
        ];
        defs.extend(shape.into_iter().map(|(n, b)| (n, b.to_string())));
        assert!(!could_match(&defs, "[`F(A), `G(C)]", "[`F(B), `G(D)]"));
    }
}

/// could_match of `t0` and `t1` over `defs`, and how many pairs of
/// names it walked.
fn pairs_walked(defs: &[(String, String)], t0: &str, t1: &str) -> (bool, usize) {
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, _) = typed(&defs, "null");
    let (t0, t1) = (parsed(&env, t0), parsed(&env, t1));
    MATCH_PAIRS.with(|n| n.set(0));
    let could = t0.could_match(&env, &t1).unwrap();
    (could, MATCH_PAIRS.with(|n| n.get()))
}

/// `P_k = ([Error<P_k+1>, `K], C1, `A)` for k up to `n`, over a
/// chain `C1 .. Cm` whose last union holds an error of every `P_k`,
/// and a twin `Q_k` over `D1 .. Dm` with `B. `P_k` is written
/// `P<999 - k>`, so a union scan meets the innermost pair first.
fn nested_pairs(n: usize, m: usize) -> Vec<(String, String)> {
    let mut defs = vec![];
    for (chain, name, tag) in [("C", "P", "`A"), ("D", "Q", "`B")] {
        let named = |k: usize| format!("{name}{}", 999 - k);
        for j in 1..m {
            defs.push((format!("{chain}{j}"), format!("[({chain}{}, `Cc), `X]", j + 1)));
        }
        let errs: Vec<String> = (1..=n).map(|k| format!("Error<{}>", named(k))).collect();
        defs.push((format!("{chain}{m}"), format!("[{}]", errs.join(", "))));
        for k in 1..n {
            let body = format!("([Error<{}>, `K], {chain}1, {tag})", named(k + 1));
            defs.push((named(k), body));
        }
        defs.push((named(n), format!("({chain}1, {tag})")));
    }
    defs
}

/// A predicate whose ⊥ parts and bound cells a DAG of tuples shares
/// is read once a node, and keeps its sharing for the match.
#[test]
fn could_pass_reads_a_predicate_dag_once_a_node() {
    use crate::{
        TypSlice,
        env::Env,
        typ::{TVar, Type},
    };
    use arcstr::literal;
    let n = 20;
    let pair = |t: Type| Type::Tuple(TypSlice::from_iter([t.clone(), t]));
    let c = TVar::empty_named(literal!("c"));
    let i64 = parsed(&Env::default(), "i64");
    c.bind(i64.clone());
    let (mut p, mut q, mut t) = (Type::TVar(c), Type::Bottom, i64);
    for _ in 0..n {
        (p, q, t) = (pair(p), pair(q), pair(t));
    }
    for pred in [p, q] {
        super::BOTTOM_AS_ANY_STEPS.with(|n| n.set(0));
        MATCH_PAIRS.with(|n| n.set(0));
        assert!(pred.could_pass(&Env::default(), &t).unwrap());
        let steps = super::BOTTOM_AS_ANY_STEPS.with(|n| n.get());
        let pairs = MATCH_PAIRS.with(|n| n.get());
        assert!(steps <= 2 * n + 8, "{steps} reads of a DAG of depth {n}");
        assert!(pairs <= 4 * n + 128, "{pairs} pairs matched at depth {n}");
    }
}

// Each P_k fails at its tag and takes back the trues of the chain,
// which rest on it, so the level above walks the chain again; the
// node pairs that walk found apart stay apart, as a pair of names
// found apart does. A larger family meets the walk's pair budget and
// is still found apart.
#[test]
fn could_match_keeps_the_node_pairs_found_apart() {
    let walk = |n: usize, m: usize| {
        let defs = nested_pairs(n, m);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, _) = typed(&defs, "null");
        let (p, q) = (parsed(&env, "P998"), parsed(&env, "Q998"));
        MATCH_CALLS.with(|n| n.set(0));
        MATCH_PAIRS.with(|n| n.set(0));
        let could = p.could_match(&env, &q).unwrap();
        (could, MATCH_CALLS.with(|n| n.get()), MATCH_PAIRS.with(|n| n.get()))
    };
    assert_eq!(walk(16, 8), (false, 3868, 384));
    assert_eq!(walk(64, 32), (false, 9437, super::super::setops::WALK_PAIRS));
}

// Past the walk's pair budget could_match answers an overlap wherever a
// pair is met, beside the pair that spent it too: the nested pairs take
// n * (n + m) pairs, and once that passes the budget `H(Z0) against
// `H(Z1) overlaps, so the arm testing [`G(P998), `H(Z0)] is not found
// dead.
#[test]
fn could_match_answers_an_overlap_past_the_pair_budget() {
    let walk = |n: usize, m: usize| {
        let mut defs = nested_pairs(n, m);
        defs.push(("Z0".into(), "[`ZA]".into()));
        defs.push(("Z1".into(), "[`ZB]".into()));
        pairs_walked(&defs, "[`G(P998), `H(Z0)]", "[`G(Q998), `H(Z1)]")
    };
    assert_eq!(walk(18, 32), (false, 901));
    assert_eq!(walk(20, 32), (true, super::super::setops::WALK_PAIRS));
}

// Where every overlap rests on a pair in progress, the walk takes each
// pair of names a bounded number of times: a true is reused while
// nothing it rests on has failed, and a pair found apart stays apart.
#[test]
fn could_match_walks_each_pair_once_where_overlaps_are_assumed() {
    let named = |p: &str, i: usize, body: String| (format!("{p}{i}"), body);
    let linear = |n: usize, (could, pairs): (bool, usize), expect: bool| {
        assert_eq!(could, expect, "{n}");
        assert!(pairs <= 4 * n + 32, "{n}: {pairs} pairs");
    };
    for n in [8, 16, 24] {
        // a cycle of n names, each naming the next twice
        let mut defs = vec![];
        for (p, nil) in [("T", "`TNil"), ("U", "`UNil")] {
            for i in 0..n {
                let next = format!("{p}{}", (i + 1) % n);
                defs.push(named(p, i, format!("[({next}, {next}), {nil}]")));
            }
        }
        linear(n, pairs_walked(&defs, "T0", "U0"), true);
        // a chain of pairs back to its first name through Error or a
        // variant only
        for back in ["Error<{p}0>", "`A({p}0)"] {
            let mut defs = vec![];
            for (p, leaf) in [("T", "`Z"), ("S", "`Y")] {
                for i in 0..n {
                    defs.push(named(p, i, format!("({p}{}, {p}{})", i + 1, i + 1)));
                }
                let back = back.replace("{p}", p);
                defs.push(named(p, n, format!("[{back}, {leaf}]")));
            }
            linear(n, pairs_walked(&defs, "T0", "S0"), true);
        }
        // a DAG of pairs over two names that overlap by assumption only
        let mut defs = vec![
            named("T", 0, "[(T0, T0), `TNil]".into()),
            named("U", 0, "[(U0, U0), `UNil]".into()),
            named("D", 1, "(T0, T0)".into()),
            named("E", 1, "(U0, U0)".into()),
        ];
        for i in 2..=n {
            defs.push(named("D", i, format!("(D{}, D{})", i - 1, i - 1)));
            defs.push(named("E", i, format!("(E{}, E{})", i - 1, i - 1)));
        }
        linear(n, pairs_walked(&defs, &format!("D{n}"), &format!("E{n}")), true);
        // a DAG whose every level fails after the level below it
        // succeeded by assumption
        let mut defs = vec![
            named("P", 0, "[(P0, P0), `PNil]".into()),
            named("Q", 0, "[(Q0, Q0), `QNil]".into()),
        ];
        for i in 1..=n {
            let j = i - 1;
            defs.push(named("P", i, format!("[(P{j}, `A), (P{j}, `B)]")));
            defs.push(named("Q", i, format!("[(Q{j}, `C), (Q{j}, `D)]")));
        }
        let (t0, t1) = (format!("[`X(P{n}), `Y(P{n})]"), format!("[`X(Q{n}), `Y(Q{n})]"));
        linear(n, pairs_walked(&defs, &t0, &t1), false);
        // a level fails at its tag after asking the level below twice
        // and overlapping by itself in progress
        let mut defs = vec![
            named("P", 0, "[`Z0, `S(P0)]".into()),
            named("Q", 0, "[`Z1, `S(Q0)]".into()),
        ];
        for i in 1..=n {
            let j = i - 1;
            defs.push(named("P", i, format!("([`L(P{j}), `R(P{j}), `S(P{i})], `A)")));
            defs.push(named("Q", i, format!("([`L(Q{j}), `R(Q{j}), `S(Q{i})], `B)")));
        }
        linear(n, pairs_walked(&defs, &format!("P{n}"), &format!("Q{n}")), false);
    }
    // every level's trues rest on the outermost pair alone, and pairs
    // walked after them fail at their tags
    for n in [8, 16, 24] {
        let mut defs = vec![];
        for (p, f, bad, z) in [("T", "F", "`BadT", "`Z"), ("U", "G", "`BadU", "`Y")] {
            defs.push(named(p, 0, format!("[Error<{p}{n}>, {z}]")));
            for i in 1..=n {
                defs.push(named(f, i, format!("({p}{}, {bad})", i - 1)));
                defs.push(named(p, i, format!("[{f}{i}, ({p}{}, `Ok)]", i - 1)));
            }
        }
        let (t0, t1) = (format!("([`K, `M], T{n}, `X)"), format!("([`L, `M], U{n}, `Y)"));
        let (could, pairs) = pairs_walked(&defs, &t0, &t1);
        assert!(!could && pairs <= 8 * n + 32, "{n}: {pairs} pairs");
    }
}

// In a cycle of names every true rests on the outermost pair: each is
// linked to what it rests on once, never again as the pairs between
// finish.
#[test]
fn a_cycle_of_names_links_each_true_once() {
    for n in [50, 100, 200, 400] {
        let mut defs = vec![];
        for (p, nil) in [("T", "`TNil"), ("U", "`UNil")] {
            for i in 0..n {
                let next = format!("{p}{}", (i + 1) % n);
                defs.push((format!("{p}{i}"), format!("[({next}, {next}), {nil}]")));
            }
        }
        REST_STEPS.with(|s| s.set(0));
        let (could, pairs) = pairs_walked(&defs, "T0", "U0");
        let steps = REST_STEPS.with(|s| s.get());
        assert!(could && pairs <= 4 * n + 32 && steps <= 10 * n, "{n}: {pairs} {steps}");
    }
}

#[test]
fn same_definition_at_apart_params_checks_expansion() {
    let (env, _) = typed(
        &[
            ("T<'a>", "[`K('a), null]"),
            ("W<'a>", "`W(T<'a>)"),
            ("Box<'a>", "{ v: 'a }"),
            ("Rec<'a>", "[`Cons('a, Rec<'a>), `Nil]"),
            ("Stream<'a>", "`Step('a, Stream<'a>)"),
        ],
        "null",
    );
    let ty = |s: &str| parsed(&env, s);
    assert!(ty("W<i64>").could_match(&env, &ty("W<string>")).unwrap());
    assert!(ty("T<i64>").could_match(&env, &ty("T<string>")).unwrap());
    assert!(ty("Rec<i64>").could_match(&env, &ty("Rec<string>")).unwrap());
    assert!(!ty("Box<i64>").could_match(&env, &ty("Box<string>")).unwrap());
    assert!(!ty("Stream<i64>").could_match(&env, &ty("Stream<string>")).unwrap());
}

#[test]
fn could_match_primitive_uses_overlap_symmetrically() {
    use crate::typ::Type;
    use enumflags2::BitFlags;
    use netidx_value::Typ;

    let (env, _) = typed(&[], "null");
    let ty = |s: &str| parsed(&env, s);
    let prim = |t: Typ| Type::Primitive(t.into());
    let empty = Type::Primitive(BitFlags::empty());

    assert!(ty("Array<i64>").could_match(&env, &prim(Typ::Array)).unwrap());
    assert!(prim(Typ::Array).could_match(&env, &ty("Array<i64>")).unwrap());
    assert!(!ty("Array<i64>").could_match(&env, &prim(Typ::I64)).unwrap());

    assert!(ty("Map<string, i64>").could_match(&env, &prim(Typ::Map)).unwrap());
    assert!(prim(Typ::Map).could_match(&env, &ty("Map<string, i64>")).unwrap());
    assert!(!ty("Map<string, i64>").could_match(&env, &prim(Typ::I64)).unwrap());

    assert!(ty("Error<string>").could_match(&env, &prim(Typ::Error)).unwrap());
    assert!(prim(Typ::Error).could_match(&env, &ty("Error<string>")).unwrap());
    assert!(!ty("Error<string>").could_match(&env, &prim(Typ::I64)).unwrap());

    assert!(ty("[Array<i64>, string]").could_match(&env, &prim(Typ::Array)).unwrap());
    assert!(!ty("[i64, string]").could_match(&env, &prim(Typ::Array)).unwrap());

    let rigid_ty = Type::Rigid(crate::typ::RigidRef::single(
        arcstr::literal!("a"),
        [],
        [],
        crate::typ::tvar::Level::GENERIC,
        false,
        0,
    ));
    assert!(rigid_ty.could_match(&env, &prim(Typ::I64)).unwrap());
    assert!(prim(Typ::I64).could_match(&env, &rigid_ty).unwrap());

    // Empty primitive set matches nothing, including `Any` and open TVars.
    assert!(!Type::Any.could_match(&env, &empty).unwrap());
    assert!(!empty.could_match(&env, &Type::Any).unwrap());
    assert!(!rigid_ty.could_match(&env, &empty).unwrap());
    assert!(!empty.could_match(&env, &rigid_ty).unwrap());

    // `holds_what_it_meets` must see that `Array<i64>` meets `array` without
    // holding all of `array`.
    assert!(!ty("Array<i64>").holds_what_it_meets(
        &env,
        &[prim(Typ::Array)],
        Type::could_match,
    ));
}

#[test]
fn could_pass_preserves_contravariant_bottom_in_fn() {
    let (env, _) = typed(&[], "null");
    let ty = |s: &str| parsed(&env, s);
    assert!(ty("fn(x: _) -> _").could_pass(&env, &ty("fn(x: _) -> _")).unwrap());
    assert!(ty("fn(x: _) -> _").could_pass(&env, &ty("fn(x: i64) -> i64")).unwrap());
    assert!(
        ty("fn(cb: fn(x: _) -> i64) -> i64")
            .could_pass(&env, &ty("fn(cb: fn(x: i64) -> i64) -> i64"))
            .unwrap()
    );
    assert!(ty("fn(?#x: _) -> _").could_pass(&env, &ty("fn(?#x: i64) -> i64")).unwrap());
}

#[test]
fn could_pass_honors_d50_abstract_bottom_and_emptiness() {
    use crate::typ::Type;
    let (env, _) = typed(
        &[
            ("W<'a>", "Abstract<Array<'a>>"),
            ("Opt<'a>", "Abstract<['a, null]>"),
            ("Box<'a>", "Abstract<'a>"),
            ("OptSink<'a>", "Abstract<[null, fn('a) -> i64]>"),
            ("Pair<'a, 'b>", "Abstract<(Array<'a>, 'b)>"),
            ("Either<'a, 'b>", "Abstract<['a, 'b]>"),
        ],
        "null",
    );
    let ty = |s: &str| parsed(&env, s);

    // Read-only parameter with inhabited `<_>` rep passes across instantiations.
    assert!(ty("W<i64>").could_pass(&env, &ty("W<string>")).unwrap());
    assert!(ty("W<string>").could_pass(&env, &ty("W<i64>")).unwrap());
    assert!(ty("(W<i64>, _)").could_pass(&env, &ty("(W<string>, i64)")).unwrap());
    assert!(ty("W<i64>").could_pass(&env, &ty("W<_>")).unwrap());
    assert!(ty("W<_>").could_pass(&env, &ty("W<i64>")).unwrap());
    assert!(ty("Opt<i64>").could_pass(&env, &ty("Opt<string>")).unwrap());
    assert!(!ty("W<i64>").holds_what_it_meets(
        &env,
        &[ty("W<i64>"), ty("W<string>")],
        Type::could_pass,
    ));

    // Uninhabited `<_>` rep (`Box<_>`) and non-read-only parameter (`OptSink`) stay apart.
    assert!(!ty("Box<i64>").could_pass(&env, &ty("Box<string>")).unwrap());
    assert!(!ty("(Box<i64>, _)").could_pass(&env, &ty("(Box<string>, i64)")).unwrap());
    assert!(ty("Box<i64>").could_pass(&env, &ty("Box<i64>")).unwrap());
    assert!(!ty("OptSink<i64>").could_pass(&env, &ty("OptSink<string>")).unwrap());
    assert!(
        !ty("(OptSink<i64>, _)").could_pass(&env, &ty("(OptSink<string>, i64)")).unwrap()
    );

    // Multi-parameter abstracts check emptiness of the merged `<Bottom, ..>` instance.
    assert!(
        ty("Pair<i64, string>").could_pass(&env, &ty("Pair<string, string>")).unwrap()
    );
    assert!(!ty("Pair<i64, i64>").could_pass(&env, &ty("Pair<string, string>")).unwrap());
    assert!(!ty("Pair<i64, i64>").could_pass(&env, &ty("Pair<i64, string>")).unwrap());
    assert!(ty("Either<i64, i64>").could_pass(&env, &ty("Either<string, i64>")).unwrap());
    assert!(
        !ty("Either<i64, f64>").could_pass(&env, &ty("Either<string, bool>")).unwrap()
    );

    // Distinct abstract types never pass each other.
    assert!(!ty("W<i64>").could_pass(&env, &ty("Opt<i64>")).unwrap());
}
