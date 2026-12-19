use crate::{
    TypArc, TypSlice,
    expr::parser::parse_fn_type,
    typ::{FnArgKind, FnArgType, FnType, TVar, Type},
};

/// A walk that inlines a parameter's binding holding a cell named like
/// the signature's quantifier keeps the quantifier the signature's:
/// renamed apart where it stands in a position, the namesake renamed
/// where it is held through a bound alone.
#[test]
fn an_inlined_binding_captures_no_quantifier() {
    use crate::typ::{TVar, Type};
    use ahash::AHashMap;
    let quantifier = |ft: &super::FnType, name: &str| {
        let mut out = None;
        ft.each_quantifier(|q, tv| {
            if &**q == name {
                out = Some(tv.clone())
            }
        });
        out.unwrap()
    };
    let cell = |t: &Type| match t {
        Type::TVar(tv) => tv.cell_addr(),
        t => panic!("{t}"),
    };
    let element = |ft: &super::FnType| match &ft.args[0].typ {
        Type::Array(e) => cell(e),
        t => panic!("{t}"),
    };
    let walks = |ft: &super::FnType| {
        let p = match &ft.args[0].typ {
            Type::TVar(p) => p.clone(),
            t => panic!("{t}"),
        };
        p.bind(Type::Array(TypArc::new(Type::TVar(TVar::empty_named("a".into())))));
        [
            ("instantiate_owned", ft.instantiate_owned(&mut AHashMap::default())),
            ("rename_with", ft.rename_with(&AHashMap::default())),
            ("resolve_tvars", ft.resolve_tvars()),
        ]
    };
    let ft = parse_fn_type("fn<'a: Number>(y: 'p, x: 'a) -> 'a")
        .unwrap()
        .scope_refs(&crate::expr::ModPath::root());
    for (walk, copy) in walks(&ft) {
        let q = quantifier(&copy, &copy.quantifiers[0]);
        assert_eq!(q.cell_addr(), cell(&copy.args[1].typ), "{walk}: {copy}");
        assert!(!q.cell_above().is_empty(), "{walk}: {copy}");
    }
    let ft = parse_fn_type("fn<'a: Any, 'b: ['a, null]>(y: 'p, x: 'b) -> 'b")
        .unwrap()
        .scope_refs(&crate::expr::ModPath::root());
    for (walk, copy) in walks(&ft) {
        assert_ne!(quantifier(&copy, "a").cell_addr(), element(&copy), "{walk}: {copy}");
    }
}

/// A bound that reaches the cell it is seeded on is refused, whatever
/// the names said before the cells were aliased.
#[test]
fn a_seeded_bound_reaching_its_cell_is_refused() {
    use super::seed_conjuncts;
    use crate::{expr::parser::parse_type, typ::TVar};
    use ahash::AHashMap;
    let seed = |bounds: &[(&str, &str)]| {
        let declared: Vec<_> = bounds
            .iter()
            .map(|(q, b)| (TVar::empty_named((*q).into()), parse_type(b).unwrap()))
            .collect();
        let mut known: AHashMap<_, _> =
            declared.iter().map(|(q, _)| (q.name.clone(), q.clone())).collect();
        let bounds: Vec<_> =
            declared.iter().map(|(q, b)| (q, b.named_in(&mut known))).collect();
        seed_conjuncts(&known, bounds).map(|()| known)
    };
    for (bounds, q) in [
        (&[("a", "Array<'a>")][..], "a"),
        (&[("a", "fn(x: 'a) -> i64")], "a"),
        (&[("a", "Array<'b>"), ("b", "(i64, 'a)")], "b"),
        (&[("a", "'b"), ("b", "Number"), ("b", "fn() -> 'a")], "b"),
    ] {
        let msg = seed(bounds).unwrap_err().to_string();
        let want = format!("'{q}'s bound reaches '{q}: a bound may not reach");
        assert!(msg.starts_with(&want), "{bounds:?}: {msg}");
    }
    let known = seed(&[("a", "Array<'b>"), ("b", "Number"), ("c", "'a")]).unwrap();
    for q in ["a", "b", "c"] {
        assert_eq!(known[q].cell_above().len(), 1, "'{q}");
    }
}

/// The refusal names the first variable declared whose bound reaches
/// it, by the shortest path back its bounds' names lead to first:
/// what a breadth-first walk from each variable in turn finds.
#[test]
fn a_bound_cycle_is_the_first_a_walk_from_each_variable_finds() {
    use super::check_bounds_acyclic;
    use crate::typ::{TVar, Type};
    use std::collections::VecDeque;
    let name = |v: usize| format!("v{v}");
    // (variable, the variables its bound names), as declared
    let first_cycle = |decls: &[(usize, Vec<usize>)]| {
        let named_by = |v: usize| {
            let mut out = vec![];
            for (_, to) in decls.iter().filter(|(f, _)| *f == v) {
                let mut to: Vec<usize> = to
                    .iter()
                    .copied()
                    .filter(|t| decls.iter().any(|(d, _)| d == t))
                    .collect();
                to.sort_by_key(|t| name(*t));
                to.dedup();
                out.extend(to)
            }
            out
        };
        for (q, _) in decls {
            let mut seen = vec![];
            let mut todo: VecDeque<(usize, usize)> =
                named_by(*q).into_iter().map(|n| (n, n)).collect();
            while let Some((n, via)) = todo.pop_front() {
                if n == *q {
                    return Some((n, via));
                }
                if !seen.contains(&n) {
                    seen.push(n);
                    todo.extend(named_by(n).into_iter().map(|m| (m, via)));
                }
            }
        }
        None
    };
    let mut seed = 0x9e37_79b9_7f4a_7c15u64;
    let mut rand = |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    // the cases met: no cycle, a bound naming its variable, a cycle
    // through another
    let mut met = [0; 3];
    for _ in 0..4000 {
        let vars = 1 + rand(12);
        let decls: Vec<(usize, Vec<usize>)> = (0..1 + rand(14))
            .map(|_| (rand(vars), (0..rand(4)).map(|_| rand(vars + 2)).collect()))
            .collect();
        let constraints: Vec<(TVar, Type)> = decls
            .iter()
            .map(|(v, to)| {
                let tv = |v: usize| TVar::empty_named(name(v).into());
                let parts = to.iter().map(|t| Type::TVar(tv(*t)));
                (tv(*v), Type::Tuple(parts.chain([Type::Bottom]).collect()))
            })
            .collect();
        let got = check_bounds_acyclic(&constraints).map_err(|e| e.to_string());
        match first_cycle(&decls) {
            None => {
                met[0] += 1;
                assert!(got.is_ok(), "{decls:?}: {got:?}")
            }
            Some((q, via)) => {
                met[1 + (q != via) as usize] += 1;
                let (q, via) = (name(q), name(via));
                let want = match q == via {
                    true => format!("'{q}'s bound names '{q}:"),
                    false => format!("'{q}'s bound reaches '{q} through '{via}:"),
                };
                let got = got.unwrap_err();
                assert!(got.starts_with(&want), "{decls:?}: {got}, want {want}");
            }
        }
    }
    assert!(met.iter().all(|n| *n > 400), "{met:?}");
}

/// The variable `name`, for a signature to declare.
fn var(name: &str) -> TVar {
    TVar::empty_generic(name.into())
}

fn of(tv: &TVar) -> Type {
    Type::TVar(tv.clone())
}

fn array(t: Type) -> Type {
    Type::Array(TypArc::new(t))
}

fn written(src: &str) -> Type {
    crate::expr::parser::parse_type(src).unwrap()
}

/// A signature as a definition's check builds one, inside another where
/// a generic definition holds another and a parse refuses one: `bounds`
/// declared over the positional parameters `args` and the result.
fn sig(bounds: &[(&TVar, Type)], args: &[(&str, Type)], rtype: Type) -> Type {
    let args = args.iter().map(|(name, typ)| FnArgType {
        kind: FnArgKind::Positional { name: Some((*name).into()) },
        typ: typ.clone(),
    });
    let ft = FnType {
        args: TypSlice::from_iter(args),
        rtype,
        throws: Type::Bottom,
        ..FnType::default()
    };
    let bounds: Vec<(TVar, Type)> =
        bounds.iter().map(|(tv, t)| ((*tv).clone(), t.clone())).collect();
    Type::Fn(ft.declaring(&bounds).unwrap())
}

/// `n` signatures, each but `leaf` holding the next as `wrap` builds it.
fn nest(n: usize, leaf: Type, wrap: impl Fn(Type) -> Type) -> Type {
    (1..n).fold(leaf, |t, _| wrap(t))
}

fn nested_quantified(n: usize) -> Type {
    let level = |x: Type| {
        let a = var("a");
        sig(&[(&a, Type::Any)], &[("x", x)], of(&a))
    };
    nest(n, level(written("i64")), level)
}

/// Each signature the bound of the next one's variable.
fn nested_by_bound(n: usize) -> Type {
    let level = |bound: Type| {
        let a = var("a");
        sig(&[(&a, bound)], &[("x", of(&a))], of(&a))
    };
    nest(n, level(Type::Any), level)
}

/// Every signature names the outermost's `'z` beside its own variable.
fn nested_naming_outer(n: usize) -> Type {
    let z = var("z");
    let a = var("a");
    let leaf = sig(&[(&a, Type::Any)], &[("x", of(&z))], of(&a));
    let inner = nest(n, leaf, |s| {
        let a = var("a");
        sig(&[(&a, Type::Any)], &[("x", s), ("y", of(&z))], of(&a))
    });
    sig(&[(&z, Type::Any)], &[("x", inner)], of(&z))
}

/// Each signature the bound of the next one's variable, every one
/// naming the outermost's `'z`.
fn nested_by_bound_naming_outer(n: usize) -> Type {
    let z = var("z");
    let level = |bound: Type| {
        let a = var("a");
        sig(&[(&a, bound)], &[("x", of(&a)), ("y", of(&z))], of(&a))
    };
    let inner = nest(n, level(Type::Any), level);
    sig(&[(&z, Type::Any)], &[("x", inner)], of(&z))
}

/// Each signature the bound of a bound of the next one's variable, the
/// innermost alone naming the outermost's `'z`, by position.
fn nested_by_bound_of_bound_naming_outer(n: usize) -> Type {
    let z = var("z");
    let a = var("a");
    let leaf = sig(&[(&a, Type::Any)], &[("x", of(&a)), ("y", of(&z))], of(&a));
    let inner = nest(n, leaf, |s| {
        let (a, b) = (var("a"), var("b"));
        sig(&[(&a, of(&b)), (&b, s)], &[("x", of(&a))], of(&a))
    });
    sig(&[(&z, Type::Any)], &[("x", inner), ("w", of(&z))], of(&z))
}

/// Each signature's variable held only through the bound of the next
/// signature's, which the bound of the variable after it names.
fn nested_held_through_the_next_bound(n: usize) -> Type {
    let z: Vec<TVar> = (0..=n).map(|k| var(&format!("z{k}"))).collect();
    let b = var("b");
    let leaf = sig(&[(&b, array(of(&z[n])))], &[("y", of(&b))], of(&b));
    let inner = (1..=n).rev().fold(leaf, |s, k| {
        sig(&[(&z[k], array(of(&z[k - 1])))], &[("x", s)], written("i64"))
    });
    sig(&[(&z[0], Type::Any)], &[("m", inner)], written("i64"))
}

/// Each signature's variable held only through the bound of the next
/// signature's, which stands in the bound of a variable of its own.
fn nested_held_beside_the_next_bound(n: usize) -> Type {
    let z: Vec<TVar> = (0..=n).map(|k| var(&format!("z{k}"))).collect();
    let b = var("b");
    let leaf = sig(&[(&b, array(of(&z[n])))], &[("y", of(&b))], of(&b));
    let inner = (1..=n).rev().fold(leaf, |s, k| {
        let y = var(&format!("y{k}"));
        let bounds = [(&y, s), (&z[k], array(of(&z[k - 1])))];
        sig(&bounds, &[("x", of(&y))], written("i64"))
    });
    sig(&[(&z[0], Type::Any)], &[("m", inner)], written("i64"))
}

/// `n` written signatures declaring no variable, every one naming `'a`.
fn nested_naming_a_variable(n: usize) -> String {
    (1..n).fold(String::from("fn(x: 'a) -> 'a"), |s, _| format!("fn(x: {s}) -> 'a"))
}

// Each built nest prints as its signatures were declared, a nested
// signature's own variable apart from an enclosing one of its name.
#[test]
fn a_built_nest_prints_as_declared() {
    let q = "fn<'a: Any>(x: fn<'a: Any>(x: i64) -> 'a) -> 'a";
    let by_bound = "fn<'a: fn<'a: Any>(x: 'a) -> 'a>(x: 'a) -> 'a";
    let naming = "fn<'z: Any>(x: fn<'a: Any>(x: fn<'a: Any>(x: 'z) -> 'a, y: 'z) -> 'a) \
                      -> 'z";
    let by_bound_naming = "fn<'z: Any>(x: fn<'a: fn<'a: Any>(x: 'a, y: 'z) -> 'a>(x: \
                               'a, y: 'z) -> 'a) -> 'z";
    let of_bound = "fn<'z: Any>(x: fn<'a: 'b, 'b: fn<'a: Any>(x: 'a, y: 'z) -> \
                        'a>(x: 'a) -> 'a, w: 'z) -> 'z";
    let through = "fn<'z0: Any>(m: fn<'z1: Array<'z0>>(x: fn<'b: Array<'z1>>(y: 'b) \
                       -> 'b) -> i64) -> i64";
    let beside = "fn<'z0: Any>(m: fn<'y1: fn<'b: Array<'z1>>(y: 'b) -> 'b, 'z1: \
                      Array<'z0>>(x: 'y1) -> i64) -> i64";
    for (built, want) in [
        (nested_quantified(2), q),
        (nested_by_bound(2), by_bound),
        (nested_naming_outer(2), naming),
        (nested_by_bound_naming_outer(2), by_bound_naming),
        (nested_by_bound_of_bound_naming_outer(2), of_bound),
        (nested_held_through_the_next_bound(1), through),
        (nested_held_beside_the_next_bound(1), beside),
    ] {
        assert_eq!(built.to_string(), want);
    }
}

/// A nested signature's walk through bounds reads the bounds of its own
/// quantifiers alone: the bound of an enclosing variable it names, in a
/// position or through a bound, never brings in the enclosing `'z` under
/// the name of its own, at any call, whatever order a map holds them in.
#[test]
fn a_walk_through_bounds_finds_its_own_quantifier() {
    use ahash::AHashMap;
    use arcstr::ArcStr;
    // fn<'b: Array<'z>, 'z: Any>(x: fn<'d: 'z, 'z: i64>(y: 'd) -> 'b, w: 'z) -> 'b
    let held_by_position = || {
        let (b, outer, d, own) = (var("b"), var("z"), var("d"), var("z"));
        let nested =
            sig(&[(&d, of(&own)), (&own, written("i64"))], &[("y", of(&d))], of(&b));
        let bounds = [(&b, array(of(&outer))), (&outer, Type::Any)];
        sig(&bounds, &[("x", nested), ("w", of(&outer))], of(&b))
    };
    // fn<'f: Array<'z>, 'c: 'f, 'z: Any>(x: fn<'d: 'e, 'e: 'z, 'z: i64>(y: 'd,
    // v: 'c) -> i64, w: 'z) -> 'c
    let held_by_bound = || {
        let (f, c, outer) = (var("f"), var("c"), var("z"));
        let (d, e, own) = (var("d"), var("e"), var("z"));
        let bounds = [(&d, of(&e)), (&e, of(&own)), (&own, written("i64"))];
        let nested = sig(&bounds, &[("y", of(&d)), ("v", of(&c))], written("i64"));
        let bounds = [(&f, array(of(&outer))), (&c, of(&f)), (&outer, Type::Any)];
        sig(&bounds, &[("x", nested), ("w", of(&outer))], of(&c))
    };
    let builds: [fn() -> Type; 2] = [held_by_position, held_by_bound];
    for build in builds {
        for _ in 0..16 {
            let t = build();
            let Type::Fn(ft) = &t else { unreachable!() };
            let Type::Fn(nested) = &ft.args[0].typ else { panic!("{t}") };
            let mut found: AHashMap<ArcStr, TVar> = AHashMap::default();
            nested.collect_tvars_through_bounds(&mut found);
            let bound = found["z"].cell_above();
            assert_eq!(bound.iter().map(|t| t.to_string()).collect::<Vec<_>>(), ["i64"]);
        }
    }
}

fn walk_steps(f: impl FnOnce()) -> usize {
    super::TVAR_WALK_STEPS.with(|c| c.set(0));
    f();
    super::TVAR_WALK_STEPS.with(|c| c.get())
}

const HELD_THROUGH_BOUNDS: [(&str, fn(usize) -> Type); 2] = [
    ("bound of a bound naming outer", nested_by_bound_of_bound_naming_outer),
    ("held through the next bound", nested_held_through_the_next_bound),
];

// Reading the variables of a nest held through bounds (its constraints,
// its cells, printing it, comparing it, naming it) walks each signature
// a bounded number of times.
#[test]
fn nests_held_through_bounds_walk_in_linear_steps() {
    use crate::expr::print::PrettyDisplay;
    let walks: [(&str, fn(&Type, &Type)); 6] = [
        ("constraint_view", |t, _| {
            let Type::Fn(ft) = t else { unreachable!() };
            drop(ft.constraint_view())
        }),
        ("collect_tvars", |t, _| t.collect_tvars(&mut ahash::AHashMap::default())),
        ("print", |t, _| drop(t.to_string())),
        ("pretty", |t, _| drop(t.to_string_pretty(80).to_string())),
        ("compare", |t, u| assert!(t == u && t.cmp(u).is_eq())),
        ("name", |t, _| drop(t.named_in(&mut ahash::AHashMap::default()))),
    ];
    for (name, shape) in HELD_THROUGH_BOUNDS {
        for (walk, f) in walks {
            let steps = |n| {
                let (t, u) = (shape(n), shape(n));
                walk_steps(|| f(&t, &u))
            };
            let (a, b) = (steps(8), steps(16));
            assert!(b < a * 3, "{name}, {walk}: 8 deep: {a} steps, 16 deep: {b}");
            let (a, b) = (steps(40), steps(160));
            assert!(b < a * 6, "{name}, {walk}: 40 deep: {a} steps, 160 deep: {b}");
        }
    }
}

/// `(name, depth, cell)` of every variable `t` holds, by position and
/// through each cell's conjuncts, a signature's one deeper than the
/// signature holding it.
fn cells_by_depth(t: &Type) -> Vec<(String, usize, usize)> {
    fn go(
        t: &Type,
        depth: usize,
        seen: &mut ahash::AHashSet<usize>,
        out: &mut Vec<(String, usize, usize)>,
    ) {
        match t {
            Type::TVar(tv) => {
                out.push((tv.name.to_string(), depth, tv.cell_addr()));
                if seen.insert(tv.cell_addr()) {
                    for c in tv.cell_above() {
                        go(&c, depth, seen, out)
                    }
                }
            }
            Type::Fn(ft) => ft.for_each_type(&mut |t| go(t, depth + 1, seen, out)),
            t => t.for_each_child(&mut |c| go(c, depth, seen, out)),
        }
    }
    let mut out = vec![];
    go(t, 0, &mut ahash::AHashSet::default(), &mut out);
    out
}

// A nest of signatures that declare nothing names each written variable
// one cell, at every depth.
#[test]
fn a_nest_names_each_variable_once() {
    let t = Type::Fn(TypArc::new(
        parse_fn_type(&nested_naming_a_variable(6))
            .unwrap()
            .scope_refs(&crate::expr::ModPath::root()),
    ));
    let mut cells = cells_by_depth(&t).into_iter().map(|(_, _, c)| c).collect::<Vec<_>>();
    cells.sort();
    cells.dedup();
    assert_eq!(cells.len(), 1, "{t}");
}

// Printing a nest whose variables are held through a signature in the
// bound of a variable of their own reads each signature's cells a
// bounded number of times: a variable's bounds are read in its own
// signature's scope.
#[test]
fn nests_held_beside_a_bound_print_in_linear_steps() {
    use crate::expr::print::PrettyDisplay;
    let steps = |n| {
        let t = nested_held_beside_the_next_bound(n);
        walk_steps(|| {
            drop(t.to_string());
            drop(t.to_string_pretty(80).to_string())
        })
    };
    let (a, b) = (steps(40), steps(160));
    assert!(b < a * 6, "40 deep: {a} steps, 160 deep: {b}");
}

// Comparing two nests of quantified signatures reads each signature's
// variables a bounded number of times, the ones it names from outside
// included, under the guards of the walks around it too.
#[test]
fn nested_quantified_types_compare_in_linear_steps() {
    let shapes: [(&str, fn(usize) -> Type); 5] = [
        ("argument", nested_quantified),
        ("bound", nested_by_bound),
        ("naming outer", nested_naming_outer),
        ("bound naming outer", nested_by_bound_naming_outer),
        ("held beside the next bound", nested_held_beside_the_next_bound),
    ];
    for (name, shape) in shapes {
        let compare = |n| {
            let (t, u) = (shape(n), shape(n));
            walk_steps(|| assert!(t == u && t.cmp(&u).is_eq()))
        };
        let (a, b) = (compare(40), compare(160));
        assert!(b < a * 6, "{name}: 40 deep: {a} steps, 160 deep: {b}");
    }
}

// A variable the bound of an enclosing signature's quantifier names is
// the enclosing signature's, where a signature nested in it declares a
// quantifier of the same name: the nest prints as declared.
#[test]
fn a_nested_quantifier_takes_no_enclosing_bounds_variable() {
    let k = var("k");
    let middle = |inner: &dyn Fn(&TVar) -> Type| {
        let (a, z) = (var("a"), var("z"));
        let args = [("x0", inner(&z)), ("x1", of(&z)), ("q1", of(&a)), ("w", of(&k))];
        sig(&[(&a, written("Number")), (&z, array(of(&a)))], &args, of(&a))
    };
    let own_a = |x1: Type| {
        let a = var("a");
        sig(&[(&a, Type::Any)], &[("x1", x1), ("q0", of(&a))], of(&a))
    };
    let around = |m: Type| sig(&[], &[("x", m), ("k", of(&k))], written("i64"));
    let mid = "fn<'a: Number, 'z: Array<'a>>(x0: ";
    let tail = ", x1: 'z, q1: 'a, w: 'k) -> 'a";
    let q = var("q");
    let (b, d, inner_b) = (var("b"), var("d"), var("b"));
    let last = sig(&[(&inner_b, written("Number"))], &[("qb", of(&inner_b))], of(&d));
    let last = sig(&[(&d, array(of(&b)))], &[("x", of(&b)), ("qd", of(&d))], last);
    let cases = [
        (
            around(middle(&|z| own_a(of(z)))),
            format!("fn(x: {mid}fn<'a: Any>(x1: 'z, q0: 'a) -> 'a{tail}, k: 'k) -> i64"),
        ),
        (
            around(middle(&|z| own_a(sig(&[], &[("y", of(z))], written("i64"))))),
            format!(
                "fn(x: {mid}fn<'a: Any>(x1: fn(y: 'z) -> i64, q0: 'a) -> 'a{tail}, k: \
                     'k) -> i64"
            ),
        ),
        (
            sig(
                &[(&q, Type::Any)],
                &[
                    (
                        "x",
                        middle(&|z| {
                            let b = var("b");
                            let bounds = [(&b, Type::Any)];
                            own_a(sig(&bounds, &[("y", of(z)), ("qb", of(&b))], of(&b)))
                        }),
                    ),
                    ("k", of(&k)),
                ],
                of(&q),
            ),
            format!(
                "fn<'q: Any>(x: {mid}fn<'a: Any>(x1: fn<'b: Any>(y: 'z, qb: 'b) -> 'b, \
                     q0: 'a) -> 'a{tail}, k: 'k) -> 'q"
            ),
        ),
        (
            sig(&[(&b, Type::Any)], &[("qb", of(&b))], last),
            "fn<'b: Any>(qb: 'b) -> fn<'d: Array<'b>>(x: 'b, qd: 'd) -> fn<'b: \
                 Number>(qb: 'b) -> 'd"
                .into(),
        ),
    ];
    let rewritten = cases
        .into_iter()
        .filter_map(|(t, want)| {
            let printed = t.to_string();
            (printed != want).then_some((printed, want))
        })
        .collect::<Vec<_>>();
    assert!(rewritten.is_empty(), "{rewritten:#?}");
}

// What a nested signature names from outside itself is read again
// after a cell write: a conjunct added to its quantifier's cell is seen.
#[test]
fn a_cell_write_drops_the_free_cells_read_before_it() {
    let (z, b) = (var("z"), var("b"));
    let nested = sig(&[(&b, Type::Any)], &[("y", of(&b)), ("q", of(&z))], of(&b));
    let t = sig(&[], &[("x", nested)], of(&z));
    let Type::Fn(ft) = &t else { unreachable!() };
    let Type::Fn(nested) = &ft.args[0].typ else { panic!("{ft}") };
    let _scope = super::PartsDepth::enter();
    let mut before = ahash::AHashMap::default();
    ft.args[0].typ.collect_tvars(&mut before);
    assert!(before.contains_key("z") && !before.contains_key("w"));
    let mut own = None;
    nested.each_quantifier(|_, tv| own = Some(tv.clone()));
    own.unwrap().add_cell_constraint(Type::TVar(TVar::empty_named("w".into())));
    let mut after = ahash::AHashMap::default();
    ft.args[0].typ.collect_tvars(&mut after);
    assert!(after.contains_key("w"));
}

// The held walk reads a signature's positions in its own name scope: an
// unquantified signature in a position never passes the bound of an
// enclosing cell it names, so the enclosing `'d` that bound names is
// never taken for the nested signature's own `'d`.
#[test]
fn a_held_walk_reads_its_positions_in_its_own_name_scope() {
    use super::collect_held;
    // fn<'w: Array<'d>, 'd: Array<'u>, 'u: Any, 'v: Any>(x: fn<'d: Array<'v>>(y:
    // fn(q: 'w) -> i64, z: 'd) -> 'd, a: 'w, b: 'v) -> 'd
    let (w, d, u, v, own_d) = (var("w"), var("d"), var("u"), var("v"), var("d"));
    let y = sig(&[], &[("q", of(&w))], written("i64"));
    let nested =
        sig(&[(&own_d, array(of(&v)))], &[("y", y), ("z", of(&own_d))], of(&own_d));
    let bounds =
        [(&w, array(of(&d))), (&d, array(of(&u))), (&u, Type::Any), (&v, Type::Any)];
    let t = sig(&bounds, &[("x", nested), ("a", of(&w)), ("b", of(&v))], of(&d));
    let Type::Fn(ft) = &t else { unreachable!() };
    let Type::Fn(nested) = &ft.args[0].typ else { panic!("{ft}") };
    let mut held = ahash::AHashMap::default();
    collect_held(nested, &mut held);
    let mut names: Vec<_> = held.keys().map(|n| n.as_str()).collect();
    names.sort_unstable();
    assert_eq!(names, ["d", "v", "w"]);
}

// Printing a nest of quantified function types walks each node a
// bounded number of times: the steps grow linearly with the depth.
#[test]
fn nested_quantified_types_print_in_linear_steps() {
    use crate::expr::print::PrettyDisplay;
    let steps = |n| {
        let t = nested_quantified(n);
        walk_steps(|| {
            let flat = t.to_string();
            let pretty = t.to_string_pretty(80).to_string();
            assert!(flat.matches("fn<").count() == n);
            assert!(pretty.matches("fn<").count() == n);
        })
    };
    let (a, b) = (steps(40), steps(160));
    assert!(b < a * 6, "40 deep: {a} steps, 160 deep: {b}");
}

// A refused entry leaves the walk that holds the key holding it: every
// later entry is refused until that walk ends.
#[test]
fn a_refused_entry_leaves_the_key_held() {
    use super::{CONSTRAINING, Walking};
    let key = 8;
    let held = Walking::enter_key(&CONSTRAINING, key).unwrap();
    assert!(Walking::enter_key(&CONSTRAINING, key).is_none());
    assert!(Walking::enter_key(&CONSTRAINING, key).is_none());
    drop(held);
    assert!(Walking::enter_key(&CONSTRAINING, key).is_some());
}

// The held walk reads no bound of a cell whose bounds it is reading
// already, whichever signature holds the cell: a normalized copy of a
// signature is another signature holding the same cells.
#[test]
fn a_held_walk_cuts_a_cell_whose_bounds_it_is_reading() {
    use super::{FnType, HOLDING, Walking, collect_held};
    use crate::typ::Type;
    let ft = parse_fn_type("fn<'b: 'c, 'c: Array<'q>>(y: 'b) -> 'b")
        .unwrap()
        .scope_refs(&crate::expr::ModPath::root());
    let Type::TVar(b) = &ft.args[0].typ else { panic!("{ft}") };
    let Type::TVar(c) = &b.cell_above()[0] else { panic!("{ft}") };
    let mut held = ahash::AHashMap::default();
    collect_held(&ft, &mut held);
    assert!(held.contains_key("c") && held.contains_key("q"), "{held:?}");
    let copy: FnType = ft.clone();
    let _reading = Walking::enter_key(&HOLDING, c.cell_addr()).unwrap();
    let mut cut = ahash::AHashMap::default();
    collect_held(&copy, &mut cut);
    assert!(cut.contains_key("c") && !cut.contains_key("q"), "{cut:?}");
}

/// The pretty pipeline keeps the user-written `'a` on both
/// occurrences of a polymorphic sig.
#[test]
fn polymorphic_sig_preserves_tvar_names() {
    let ft = parse_fn_type("fn(a: Array<'a>, @args: 'a) -> Array<'a>").unwrap();
    let folded = ft.name_auto_variables(&[]);
    let resolved = folded.resolve_tvars();
    let s = format!("{}", crate::typ::Type::Fn(TypArc::new(resolved)));
    assert!(s.contains("'a"), "named tvar 'a should survive pretty-printing, got: {s}");
    assert!(!s.contains("'_"), "auto tvars should not leak into pretty output, got: {s}");
}

/// An implicit throws slot (an unbound auto TVar) is not printed.
#[test]
fn unbound_auto_throws_is_hidden() {
    let ft = parse_fn_type("fn(a: Array<'a>) -> i64").unwrap();
    let folded = ft.name_auto_variables(&[]);
    let resolved = folded.resolve_tvars();
    let s = format!("{}", crate::typ::Type::Fn(TypArc::new(resolved)));
    assert!(!s.contains("throws"), "unbound auto throws should not appear, got: {s}");
}

/// An explicit `throws T` is always printed, even for `Bottom` or
/// an auto TVar.
#[test]
fn explicit_throws_always_shown() {
    let ft = parse_fn_type("fn(x: 'a) -> 'a throws `Boom").unwrap();
    let s = format!("{}", crate::typ::Type::Fn(TypArc::new(ft)));
    assert!(s.contains("throws"), "explicit throws should be shown, got: {s}");
    assert!(s.contains("`Boom"), "throws variant should be printed, got: {s}");
}

#[test]
fn unnamed_positional_fn_types_round_trip() {
    for src in [
        "fn((i64, i64)) -> i64",
        "fn(i64, string) -> bool",
        "fn('a) -> 'b",
        "fn(x: 'a, f: fn('a) -> 'b) -> 'b",
    ] {
        let ft = parse_fn_type(src).unwrap();
        let printed = format!("{}", crate::typ::Type::Fn(TypArc::new(ft)));
        assert_eq!(printed, src);
        let reparsed = parse_fn_type(&printed).unwrap();
        assert_eq!(format!("{}", crate::typ::Type::Fn(TypArc::new(reparsed))), printed);
    }
}

#[test]
fn fn_could_match_is_contravariant_in_args_and_vargs_and_handles_defaults() {
    use crate::typ::cast::tests::{parsed, typed};

    let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
    let check = |s_src: &str, t_src: &str, want: bool| {
        let (s, t) = (parsed(&env, s_src), parsed(&env, t_src));
        assert_eq!(s.could_match(&env, &t).unwrap(), want, "{s}.could_match({t})");
        if s.decided_holds(&env, &t).unwrap() {
            assert!(want, "decided_holds({s}, {t}) implies could_match");
        }
    };
    // Parameter contravariance: `Bottom` on the left is held by `i64` on the right.
    check("fn(x: _) -> i64", "fn(x: i64) -> i64", true);
    check("fn(x: i64) -> i64", "fn(x: _) -> i64", false);
    // Passing a defaulted-label fn where the label is required is allowed;
    // omitting it is refused; matching defaults are covariant and reflexive.
    check("fn(#opt: i64, x: i64) -> i64", "fn(?#opt: Number = i64, x: i64) -> i64", true);
    check("fn(x: i64) -> i64", "fn(?#opt: Number = i64, x: i64) -> i64", false);
    check(
        "fn(?#x: [i64, string] = i64) -> i64",
        "fn(?#x: [i64, string] = string) -> i64",
        false,
    );
    check(
        "fn(?#x: [i64, string] = Number) -> i64",
        "fn(?#x: [i64, string] = i64) -> i64",
        true,
    );
    // Variadic argument contravariance and shape.
    check("fn(@args: _) -> i64", "fn(@args: i64) -> i64", true);
    check("fn(@args: i64) -> i64", "fn(@args: _) -> i64", false);
    check("fn(@args: i64) -> i64", "fn() -> i64", false);
}
