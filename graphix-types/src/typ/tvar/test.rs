use super::{
    narrow::{Narrowing, fresh_image},
    *,
};
use crate::{
    TypArc, TypSlice,
    typ::{FnType, Mutability},
};
use ahash::AHashSet;
use arcstr::literal;

fn array_of(tv: &TVar) -> Type {
    Type::Array(TypArc::new(Type::TVar(tv.clone())))
}

/// `n` open cells, each bounded by an array of the next.
fn chain_of_bounds(name: &str, n: usize) -> Vec<TVar> {
    let cells: Vec<TVar> =
        (0..n).map(|i| TVar::empty_named(arcstr::format!("{name}{i}"))).collect();
    for w in cells.windows(2) {
        w[0].add_cell_constraint(array_of(&w[1]))
    }
    cells
}

#[test]
fn add_body_bound_refuses_constructor_cycle() {
    let env = Env::default();
    let x = TVar::empty_named(literal!("x"));
    let err = x.add_body_bound(&env, array_of(&x)).unwrap_err();
    assert!(err.is::<super::super::mismatch::InfiniteType>(), "{err}");
    let y = TVar::empty_named(literal!("y"));
    x.add_body_bound(&env, array_of(&y)).unwrap();
    let err = y.add_body_bound(&env, array_of(&x)).unwrap_err();
    assert!(err.is::<super::super::mismatch::InfiniteType>(), "{err}");
    // a bare reflexive bound is finite and skipped
    let z = TVar::empty_named(literal!("z"));
    z.add_body_bound(&env, Type::TVar(z.clone())).unwrap();
    assert!(z.cell_above().is_empty());
}

#[test]
fn tvar_cycles_collect_and_deep_chains_drop() {
    crate::typ::bounds::scoped(|| {
        let a = TVar::empty_named(literal!("a"));
        let b = TVar::empty_named(literal!("b"));
        a.add_cell_constraint(array_of(&b));
        b.add_cell_constraint(array_of(&a));
        let _chain = chain_of_bounds("deep", 20_000);
    });
}

/// A var a merge left forwarding to another cell is that cell to an
/// ordering, an equality and a hash, open or bound, so the two sort
/// alike among the members of a union.
#[test]
fn a_forwarded_var_orders_as_the_cell_it_stands_for() {
    use netidx_value::Typ;
    use std::hash::{BuildHasher, RandomState};
    let cell = |n: &str| TVar::empty_named(ArcStr::from(n));
    let (a, b, c) = (cell("a"), cell("b"), cell("c"));
    a.bind(Type::TVar(b.clone()));
    let hasher = RandomState::new();
    for (x, y) in [(&a, &b), (&a, &c), (&c, &a)] {
        assert_eq!(x.cmp(y), Ordering::Equal);
        assert!(x == y);
        assert_eq!(hasher.hash_one(x), hasher.hash_one(y));
    }
    for members in [[&a, &c], [&c, &a], [&b, &a]] {
        assert!(members.map(array_of).is_sorted());
    }
    b.bind(Type::Primitive(Typ::I64.into()));
    let d = cell("d");
    d.bind(Type::Primitive(Typ::I64.into()));
    assert_eq!(a.cmp(&d), Ordering::Equal);
    assert!(a == d);
    assert_eq!(hasher.hash_one(&a), hasher.hash_one(&d));
    assert_eq!(c.cmp(&a), Ordering::Less);
    assert_eq!(a.cmp(&c), Ordering::Greater);
}

/// Parallel workers reading an enclosing scope's shared cells concurrently
/// while mutating their own thread-local scopes agree with a fresh walk on
/// every occurs check.
#[test]
fn parallel_snapshot_occurs_checks_answer_as_a_fresh_walk_does() {
    let reaches = |from: &TVar, to: &TVar| {
        let mut seen: LPooled<AddrSet> = LPooled::take();
        reached_afresh(&Type::TVar(from.clone()), &mut seen);
        seen.contains(&to.cell_addr())
    };
    for round in 0..16u64 {
        crate::typ::bounds::scoped(|| {
            let shared = chain_of_bounds("s", 64);
            let barrier = std::sync::Barrier::new(4);
            std::thread::scope(|s| {
                for thread in 0..4u64 {
                    let (shared, barrier) = (&shared, &barrier);
                    s.spawn(move || {
                        let (_, _, _) = arena::in_store(
                            SmallVec::from_iter([CellScope::new()]),
                            false,
                            || {
                                let mut seed =
                                    0x9E3779B97F4A7C15u64 ^ (round * 4 + thread);
                                let mut rand = |n: usize| {
                                    seed = seed
                                        .wrapping_mul(6364136223846793005)
                                        .wrapping_add(1442695040888963407);
                                    (seed >> 33) as usize % n
                                };
                                let own = chain_of_bounds("o", 40);
                                let (o, n) = (own.len(), own.len() + shared.len());
                                let any = |i: usize| {
                                    if i < o { &own[i] } else { &shared[i - o] }
                                };
                                barrier.wait();
                                for _ in 0..300 {
                                    let (a, b) = (&own[rand(o)], any(rand(n)));
                                    match rand(10) {
                                        0 => a.add_cell_constraint(array_of(b)),
                                        1 if !reaches(b, a) => {
                                            a.add_lower(Type::TVar(b.clone()))
                                        }
                                        2 if !a.is_bound() && !reaches(b, a) => {
                                            a.bind(array_of(b))
                                        }
                                        4 => a.unbind(),
                                        _ => (),
                                    }
                                    for _ in 0..4 {
                                        let (from, to) = (any(rand(n)), any(rand(n)));
                                        let found =
                                            would_cycle_tv(to, &Type::TVar(from.clone()));
                                        assert_eq!(
                                            found,
                                            reaches(from, to),
                                            "round {round}"
                                        );
                                    }
                                }
                            },
                        );
                    });
                }
            });
            for w in shared.windows(2) {
                let from = Type::TVar(w[0].clone());
                assert!(would_cycle_tv(&w[1], &from), "round {round}");
            }
        });
    }
}

/// The cells `t` reaches by the edges an occurs check walks, each
/// walked afresh.
fn reached_afresh(t: &Type, seen: &mut AddrSet) {
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if seen.insert(tv.cell_addr()) {
                let edges = tv.peek(|c| Toward::Any.edges(c));
                edges.iter().for_each(|e| reached_afresh(e, seen))
            }
        }
        t => t.for_each_child(&mut |c| reached_afresh(c, seen)),
    })
}

/// A copy of a chain of cells bound each to the next walks each link
/// once to find where the chain ends, not once per cell that asks.
#[test]
fn a_copy_walks_a_forwarding_chain_once() {
    let n = 2000;
    let cells: Vec<TVar> =
        (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
    for w in cells.windows(2) {
        w[0].bind(Type::TVar(w[1].clone()))
    }
    let head = Type::TVar(cells[0].clone());
    let end = |t: &Type| match t {
        Type::TVar(tv) => tv.open_cell().expect("open").cell_addr(),
        _ => panic!("a var"),
    };
    let copies = [(|t: &Type| t.reset_tvars()) as fn(&Type) -> Type, |t| {
        t.replace_tvars(&AHashMap::new())
    }];
    for copy in copies {
        CHAIN_STEPS.with(|s| s.set(0));
        let c = copy(&head);
        let steps = CHAIN_STEPS.with(|s| s.get());
        assert!(steps <= 2 * n, "{steps} links walked for a chain of {n}");
        assert_ne!(end(&c), cells[n - 1].cell_addr());
        assert!(matches!(&c, Type::TVar(tv) if tv.name == "a0"));
    }
}

/// The end of a long chain is read once while no cell is written, and
/// again once one is: a bound end is none.
#[test]
fn the_end_of_a_long_chain_is_read_once_while_no_cell_is_written() {
    let n = 2000;
    let cells: Vec<TVar> =
        (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
    for c in &cells {
        c.set_level(Level::TOP)
    }
    for w in cells.windows(2) {
        w[0].bind(Type::TVar(w[1].clone()))
    }
    let end = cells[n - 1].cell_addr();
    assert_eq!(cells[0].open_cell().unwrap().cell_addr(), end);
    let mut ends = StandingEnds::default();
    CHAIN_STEPS.with(|s| s.set(0));
    for _ in 0..100 {
        assert_eq!(ends.open_cell(&cells[0]), Some(end));
    }
    let steps = CHAIN_STEPS.with(|s| s.get());
    assert!(steps <= n + 8, "{steps} links walked for 100 reads of {n}");
    cells[n - 1].bind(Type::Primitive(netidx_value::Typ::I64.into()));
    assert_eq!(ends.open_cell(&cells[0]), None);
    assert_eq!(cells[0].open_cell(), None);
}

/// A copy from each cell of a chain, none of which it copies (a
/// settle's witnesses, each its own copy), walks no link: a copy that
/// holds no image yet has no image of the chain's end to name.
#[test]
fn copies_from_each_cell_of_a_chain_walk_no_link() {
    let n = 2000;
    let cells: Vec<TVar> =
        (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
    for c in &cells {
        c.set_level(Level::TOP)
    }
    for w in cells.windows(2) {
        w[0].bind(Type::TVar(w[1].clone()))
    }
    CHAIN_STEPS.with(|s| s.set(0));
    for c in &cells {
        let t = Type::TVar(c.clone());
        let r = t.reset_tvars_int(&mut LPooled::take(), Fresh::Generic);
        assert!(matches!(&r, Some(Type::TVar(r)) if r.same_cell(c)));
    }
    let steps = CHAIN_STEPS.with(|s| s.get());
    assert!(steps <= 2 * n, "{steps} links walked for {n} copies");
}

/// `n` pairs, each of one bound cell twice, the cell holding the pair
/// below it and the last one `leaf`.
fn pairs_through_cells(n: usize, leaf: Type) -> Type {
    (0..n).fold(leaf, |t, i| {
        let part = TVar::empty_named(arcstr::format!("p{i}"));
        part.bind(t);
        Type::Tuple(TypSlice::from_iter([Type::TVar(part.clone()), Type::TVar(part)]))
    })
}

/// Whether a union stands under a constructor of a pair DAG that
/// shares its parts through bound cells is asked once per pair of the
/// nodes the cells hold.
#[test]
fn a_split_is_asked_of_a_pair_through_cells_once() {
    let n = 24;
    let leaf = Type::Primitive(netidx_value::Typ::I64.into());
    let t = pairs_through_cells(n, leaf.clone());
    let pred = pairs_through_cells(n, leaf);
    SPLIT_STEPS.with(|s| s.set(0));
    assert!(!t.needs_split(&Env::default(), &pred).unwrap());
    let steps = SPLIT_STEPS.with(|s| s.get());
    assert!(steps <= 4 * n + 128, "{steps} steps over a DAG of depth {n}");
}

/// A static module check runs in its own arena with a read-only parent
/// snapshot: writes to its own cells succeed, writes to enclosing cells are
/// refused and recorded as `ForeignWrite`s, and `TaskContext::enter` stashes
/// and restores the thread's arena store cleanly.
#[test]
fn module_task_isolates_outer_cells_and_records_foreign_writes() {
    crate::typ::bounds::scoped(|| {
        let old = TVar::empty_named(literal!("a"));
        let older = TVar::empty_named(literal!("c"));
        let spawner = TaskContext::current();
        let (res, foreign, _) = crate::typ::bounds::in_module_task(false, None, || {
            {
                let _cx = spawner.clone().enter();
                // inside a stolen task, the module's arena store is stashed
                assert!(!arena::active());
            }
            assert!(arena::active());
            TVar::empty_named(literal!("b")).bind(Type::Bottom);
            older.bind(Type::Bottom);
            Ok(())
        });
        assert!(res.is_ok());
        assert_eq!(foreign.len(), 1);
        let w = &foreign[0];
        assert!(!older.is_bound(), "a decision about an enclosing cell is not made");
        assert!(
            w.held_by(&Type::Tuple(TypSlice::from_iter([Type::TVar(older.clone())])))
        );
        assert!(!w.held_by(&Type::TVar(old.clone())), "the write names its own cell");
    });
}

/// A copy knows what the source's checks learned of each cell.
#[test]
fn a_copy_keeps_its_cells_facts() {
    let tv = TVar::empty_named(literal!("a"));
    tv.bind(Type::Bottom);
    let all = CellFact::BottomRequired | CellFact::BottomFed;
    tv.write_cell(|c| c.facts = all);
    let copy = Type::TVar(tv.clone()).reset_tvars();
    let Type::TVar(copy) = &copy else { panic!() };
    assert!(!copy.same_cell(&tv));
    assert_eq!(copy.peek(|c| c.facts), all);
}

/// A union's cells print as what they hold, so two cells bound to one
/// type, or two names of one cell, print once.
#[test]
fn cells_bound_alike_print_once() {
    let i64 = Type::Primitive(netidx_value::Typ::I64.into());
    let string = Type::Primitive(netidx_value::Typ::String.into());
    let (a, b) = (TVar::empty_named(literal!("_1")), TVar::empty_named(literal!("_2")));
    a.bind(Type::Array(TypArc::new(i64.clone())));
    b.bind(Type::Array(TypArc::new(i64.clone())));
    let c = TVar::empty_named(literal!("_3"));
    let d = c.renamed(literal!("_4"));
    let shown = |members: Vec<Type>| {
        crate::format_with_flags(PrintFlag::DerefTVars, || {
            Type::Set(TypSlice::from_iter(members)).to_string()
        })
    };
    assert_eq!(shown(vec![Type::TVar(a.clone()), Type::TVar(b.clone())]), "Array<i64>");
    assert_eq!(
        shown(vec![Type::TVar(a), string.clone(), Type::TVar(b)]),
        "[Array<i64>, string]"
    );
    assert_eq!(shown(vec![Type::TVar(c), Type::TVar(d)]), "'_1: unbound");
    assert_eq!(shown(vec![i64, string]), "[i64, string]");
}

/// A type as a program writes it: a bound cell its binding, an open one
/// the union of its lower bounds, a named one its name, one the program
/// wrote its variable; one the checker made up has no written form.
#[test]
fn written_form_writes_each_cell() {
    let i64 = Type::Primitive(netidx_value::Typ::I64.into());
    let (bound, below, named, open) = (
        TVar::empty_named(literal!("_1")),
        TVar::empty_named(literal!("_2")),
        TVar::empty_named(literal!("_3")),
        TVar::empty_named(literal!("_4")),
    );
    bound.bind(Type::Array(TypArc::new(Type::TVar(named.clone()))));
    below.add_lower(i64.clone());
    below.add_lower(Type::Array(TypArc::new(i64.clone())));
    let t = Type::Tuple(TypSlice::from_iter(
        [&bound, &below, &open].map(|tv| Type::TVar(tv.clone())),
    ));
    let x = Type::TVar(TVar::empty_named(literal!("x")));
    let mut name = |tv: &TVar| tv.same_cell(&named).then(|| x.clone());
    assert_eq!(t.written_form(&mut name), None);
    let t = Type::Tuple(TypSlice::from_iter(
        [&bound, &below].map(|tv| Type::TVar(tv.clone())),
    ));
    let written = t.written_form(&mut name).unwrap();
    assert_eq!(written.to_string(), "(Array<'x>, [i64, Array<i64>])");
    let a = Type::TVar(TVar::empty_named(literal!("a")));
    assert_eq!(a.written_form(&mut |_| None).unwrap().to_string(), "'a");
    let i64_null = Type::Primitive(netidx_value::Typ::I64 | netidx_value::Typ::Null);
    let both = Type::Set(TypSlice::from_iter([i64, i64_null]));
    assert_eq!(both.written_form(&mut |_| None).unwrap().to_string(), "[i64, null]");
}

/// A copy's nested fn type collects the lambdas checked against the
/// copy alone.
#[test]
fn replaced_nested_fn_has_its_own_lambda_ids() {
    let t = crate::expr::parser::parse_type("{f: fn(x: i64) -> i64, g: 'a}").unwrap();
    let mut known: AHashMap<ArcStr, Type> = AHashMap::default();
    known.insert(literal!("a"), Type::Any);
    let copy = t.replace_tvars(&known);
    let ids = |t: &Type| match t {
        Type::Struct(fs) => match &fs[0].1 {
            Type::Fn(ft) => ft.lambda_ids.addr(),
            t => panic!("{t:?}"),
        },
        t => panic!("{t:?}"),
    };
    assert_ne!(ids(&t), ids(&copy));
}

/// Each scoping of a written type, a function type or one nested in a
/// struct, has a node of its own, tvars or not.
#[test]
fn scoped_fn_types_have_their_own_lambda_ids() {
    let root = ModPath::root();
    let addr = |t: &Type| match t {
        Type::Fn(ft) => ft.lambda_ids.addr(),
        Type::Struct(fs) => match &fs[0].1 {
            Type::Fn(ft) => ft.lambda_ids.addr(),
            t => panic!("{t:?}"),
        },
        t => panic!("{t:?}"),
    };
    for src in [
        "fn(?#d: 'q, x: i64) -> string",
        "fn(x: i64) -> string",
        "{f: fn(?#d: 'q, x: i64) -> string}",
        "{f: fn(x: i64) -> string}",
    ] {
        let t = crate::expr::parser::parse_type(src).unwrap();
        let (a, b) = (t.scope_refs(&root), t.scope_refs(&root));
        assert_ne!(addr(&a), addr(&b), "{src}");
        assert_ne!(addr(&a), addr(&t), "{src}");
    }
}

#[test]
fn settled_cause_blames_only_when_opening_settled_lifts_refusal() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let settled = TVar::empty_named(literal!("_1"));
    settled.bind(Type::Bottom);
    settled.settle_at_input_end();
    let arr_settled = Type::Array(TypArc::new(Type::TVar(settled)));
    let ori = Arc::new(Origin::unspecified("let e = []"));
    env.bind_variable(
        &ModPath::root(),
        "e",
        arr_settled.clone(),
        crate::SourcePosition { line: 1, column: 5 },
        ori,
    );
    let prim = |t: Typ| Type::Primitive(t.into());
    let set = |ts: Vec<Type>| Type::Set(TypSlice::from_iter(ts));
    let tuple = |ts: Vec<Type>| Type::Tuple(TypSlice::from_iter(ts));
    let arr_i64 = Type::Array(TypArc::new(prim(Typ::I64)));
    let arr_str = Type::Array(TypArc::new(prim(Typ::String)));

    // Unrelated union member (f64) fails [string, i64]: opening e does not lift it.
    let v = set(vec![arr_settled.clone(), prim(Typ::F64)]);
    let s = set(vec![prim(Typ::String), prim(Typ::I64)]);
    assert!(settled_cause_note(&env, &s, &v, false).is_none());

    // Unrelated tuple element (string vs i64) fails even with settled container part.
    let tc = tuple(vec![prim(Typ::I64), arr_settled.clone()]);
    let tv = tuple(vec![prim(Typ::String), arr_i64.clone()]);
    assert!(settled_cause_note(&env, &tc, &tv, false).is_none());

    // Union where settled-⊥ container member is the sole cause attaches the note.
    let uc = set(vec![prim(Typ::I64), arr_settled.clone()]);
    let uv = set(vec![prim(Typ::I64), arr_str.clone()]);
    let note = settled_cause_note(&env, &uc, &uv, false).expect("settled cause");
    assert!(note.contains("`e`"), "{note}");

    // Invariant &mut over a union blames settled-⊥ when other members match, not otherwise.
    let mr_ok = Type::ByRef(
        Mutability::Mut,
        TypArc::new(set(vec![prim(Typ::F64), arr_i64.clone()])),
    );
    let mr_v = Type::ByRef(Mutability::Mut, TypArc::new(v.clone()));
    let note = settled_cause_note(&env, &mr_ok, &mr_v, false).expect("mut union");
    assert!(note.contains("`e`"), "{note}");
    let mr_bad = Type::ByRef(
        Mutability::Mut,
        TypArc::new(set(vec![prim(Typ::String), arr_i64.clone()])),
    );
    assert!(settled_cause_note(&env, &mr_bad, &mr_v, false).is_none());

    // Exact mode blames settled-⊥ on contained side; covariant mode does not.
    assert!(settled_cause_note(&env, &arr_i64, &arr_settled, false).is_none());
    assert!(settled_cause_note(&env, &arr_i64, &arr_settled, true).is_some());

    // A cell settled at its upper bound (`Number`) is blamed when a narrower
    // type (`i64`) fits its bound, and not blamed when an incompatible type
    // (`string`) would fail even with the cell open.
    let num = Type::Primitive(Typ::number());
    let q = TVar::empty_named(literal!("q"));
    q.add_cell_constraint(num.clone());
    q.bind(Type::Settled(crate::typ::Settled::demanded(
        literal!("q"),
        num.clone(),
        [num],
        true,
    )));
    let fn_of = |a: Type, r: Type| {
        Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter([crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional { name: None },
                typ: a,
            }]),
            vargs: None,
            rtype: r,
            throws: Type::Bottom,
            explicit_throws: false,
            quantifiers: Arc::from_iter([]),
            bounds: TypSlice::from_iter([]),
            lambda_ids: Default::default(),
        }))
    };
    let fn_q = fn_of(Type::TVar(q.clone()), Type::TVar(q));
    let arr_fn_q = Type::Array(TypArc::new(fn_q.clone()));
    env.bind_variable(
        &ModPath::root(),
        "a",
        arr_fn_q,
        crate::SourcePosition { line: 1, column: 20 },
        Arc::new(Origin::unspecified("let (k, w) = { let a = [g, g]; ... }")),
    );
    let fn_i64 = fn_of(prim(Typ::I64), prim(Typ::I64));
    let note = settled_cause_note(&env, &fn_i64, &fn_q, false).expect("settled at bound");
    assert!(note.contains("`a`"), "{note}");
    let fn_str = fn_of(prim(Typ::String), prim(Typ::String));
    assert!(settled_cause_note(&env, &fn_str, &fn_q, false).is_none());
}

#[test]
fn cell_addr_is_monotonic_and_disjoint_from_node_tags() {
    let mut seen = ahash::AHashSet::default();
    for _ in 0..64 {
        let tv = TVar::default();
        let addr = tv.cell_addr();
        assert_eq!(addr & 0b111, 0b111);
        assert!(seen.insert(addr), "cell_addr reused after cell drop: {addr}");
    }
}

#[test]
fn generated_cells_number_per_message_from_one() {
    let a = TVar::empty_named(literal!("_8144"));
    let b = TVar::empty_named(literal!("_9999"));
    let c = TVar::empty_named(literal!("_8144"));
    let t = Type::Tuple(TypSlice::from_iter([
        Type::TVar(a.clone()),
        Type::TVar(b.clone()),
        Type::TVar(a.clone()),
        Type::TVar(c),
    ]));
    let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
    let first = crate::format_with_flags(flags, || format!("{t}"));
    assert_eq!(first, "('_1: unbound, '_2: unbound, '_1: unbound, '_3: unbound)");
    let second = crate::format_with_flags(flags, || format!("{t}"));
    assert_eq!(second, first);
    assert_eq!(format!("{t}"), "('_1, '_2, '_1, '_3)");
    assert_eq!(format!("{t}"), "('_1, '_2, '_1, '_3)");
    let shared = {
        let _msg = Message::enter();
        format!("{} vs {}", Type::TVar(a.clone()), Type::TVar(b.clone()))
    };
    assert_eq!(shared, "'_1 vs '_2");
    let same = {
        let _msg = Message::enter();
        format!("{} vs {}", Type::TVar(a.clone()), Type::TVar(a))
    };
    assert_eq!(same, "'_1 vs '_1");
    assert_eq!(
        format!("{}", OpenOverAny(literal!("_9643"))),
        "the type '_1 is not decided over Any"
    );
}

#[test]
fn claim_at_same_or_deeper_level_avoids_write() {
    crate::typ::bounds::scoped(|| {
        let chain = chain_of_bounds("top", 40);
        let top = &chain[0];
        top.set_level(Level::TOP);
        let own = TVar::empty_named(literal!("own"));
        assert!(!would_cycle_tv(&own, &Type::TVar(top.clone())));
        assert!(arena::standing_place(top.cell_id()).is_some());
        let before = cell_writes();
        let deeper = Level::Def { depth: 1, owner: LambdaId::new() };
        top.claim(Level::TOP);
        top.claim(deeper);
        assert_eq!(cell_writes(), before);
        assert!(arena::standing_place(top.cell_id()).is_some());

        let deep = TVar::empty_named(literal!("deep"));
        deep.set_level(deeper);
        let before = cell_writes();
        deep.claim(Level::TOP);
        assert_eq!(deep.level(), Level::TOP);
        assert!(cell_writes() > before);
    });
}

#[test]
fn undeclared_bound_uses_written_form_and_skips_self_reaching_conjunct() {
    let env = Env::default();
    let a =
        crate::typ::RigidRef::single(literal!("a"), [Type::Any], [], Level::TOP, true, 0);
    let d =
        crate::typ::RigidRef::single(literal!("d"), [Type::Any], [], Level::TOP, true, 0);
    let _decl = Declaring::enter([a.clone(), d.clone()]);

    let b = TVar::empty_named(literal!("b"));
    b.add_cell_constraint(Type::Array(TypArc::new(Type::Rigid(d))));
    let err = Type::TVar(b).check_contains(&env, &Type::Rigid(a.clone())).unwrap_err();
    let msg = format!("{err}");
    let note = msg.split_once(": the body needs").expect("note present").1;
    assert_eq!(
        note,
        " 'a within Array<'d>, which the signature does not declare: write 'a: \
             Array<'d>"
    );

    let b_self = TVar::empty_named(literal!("b"));
    b_self.add_cell_constraint(Type::Array(TypArc::new(Type::Rigid(a.clone()))));
    let err = Type::TVar(b_self).check_contains(&env, &Type::Rigid(a)).unwrap_err();
    let msg = format!("{err}");
    assert!(!msg.contains("the body needs"), "{msg}");
    assert!(!msg.contains("write 'a: Array<'a>"), "{msg}");
}

#[test]
fn undeclared_bound_for_lowered_trait_param_names_parameter() {
    let env = Env::default();
    let show = Type::Primitive(netidx_value::Typ::number());
    let s = crate::typ::RigidRef::single(literal!("#s"), [show], [], Level::TOP, true, 0);
    let _decl = Declaring::enter([s.clone()]);
    let tag_j = Type::Variant(literal!("J"), TypSlice::from_iter([]), Default::default());
    let note = s.undeclared_bound(&env, &[&tag_j]);
    assert_eq!(
        note,
        "the body needs `s` within `J, which the signature does not declare: write \
             'a: Number + `J |s: 'a|"
    );

    let existing_a =
        crate::typ::RigidRef::single(literal!("a"), [], [], Level::TOP, true, 0);
    let _decl2 = Declaring::enter([existing_a]);
    let note2 = s.undeclared_bound(&env, &[&tag_j]);
    assert_eq!(
        note2,
        "the body needs `s` within `J, which the signature does not declare: write \
             'a1: Number + `J |s: 'a1|"
    );
}

#[test]
fn declared_variable_keeps_its_name_while_callees_copy_numbers_apart() {
    let env = Env::default();
    let prog_a =
        crate::typ::RigidRef::single(literal!("a"), [Type::Any], [], Level::TOP, true, 0);
    let _decl = Declaring::enter([prog_a.clone()]);

    let callee_a = TVar::empty_named(literal!("a"));
    callee_a.add_cell_constraint(Type::Primitive(netidx_value::Typ::number()));
    let err = Type::TVar(callee_a)
        .check_contains(&env, &Type::Rigid(prog_a.clone()))
        .unwrap_err();
    assert_eq!(
        format!("{err}"),
        "type mismatch 'a1: unbound within Number does not contain 'a: unbound \
             within Any: the body needs 'a within Number, which the signature does not \
             declare: write 'a: Number"
    );

    let _check = crate::typ::bounds::Check::begin();
    let disc_a = TVar::empty_named(literal!("a"));
    disc_a.add_cell_constraint(Type::Bound(Bound::Discernible));
    let err = Type::TVar(disc_a).check_contains(&env, &Type::Rigid(prog_a)).unwrap_err();
    let msg = format!("{err}");
    assert!(msg.contains("the body needs 'a within Discernible"), "{msg}");
    assert!(!msg.contains("'a1: unbound within Any"), "{msg}");
}

#[test]
fn add_lower_and_tvar_comparisons_handle_nested_cells_and_unions() {
    use netidx_value::Typ;
    use std::hash::{BuildHasher, RandomState};
    let i64 = Type::Primitive(Typ::I64.into());
    let string = Type::Primitive(Typ::String.into());
    let x = TVar::empty_named(literal!("x"));
    x.add_lower(i64.clone());
    x.add_lower(i64.clone());
    assert_eq!(x.cell_lower().len(), 1);
    let union = Type::Set(TypSlice::from_iter([i64.clone(), string.clone()]));
    x.add_lower(union.clone());
    assert_eq!(x.cell_lower().len(), 1);
    assert_eq!(x.cell_lower()[0], union);
    x.add_lower(string.clone());
    assert_eq!(x.cell_lower().len(), 1);

    let a = TVar::empty_named(literal!("a"));
    let b = TVar::empty_named(literal!("b"));
    let inner = TVar::empty_named(literal!("in"));
    inner.bind(i64.clone());
    a.bind(array_of(&inner));
    b.bind(array_of(&inner));
    assert_eq!(a, b);
    assert_eq!(a.cmp(&b), Ordering::Equal);
    let hasher = RandomState::new();
    assert_eq!(hasher.hash_one(&a), hasher.hash_one(&b));
}

#[test]
fn requires_and_mark_settled_respect_bounds_and_task_ownership() {
    let tv = TVar::empty_named(literal!("v"));
    assert!(!tv.requires(Bound::Concrete));
    assert!(!tv.requires_concrete());
    assert!(!tv.requires_data());
    tv.add_cell_constraint(Type::Bound(Bound::Concrete));
    assert!(tv.requires_concrete());
    assert!(!tv.requires_data());
    tv.add_cell_constraint(Type::Bound(Bound::Data));
    assert!(tv.requires_data());

    let old = TVar::empty_named(literal!("old"));
    old.bind(Type::Bottom);
    crate::typ::bounds::scoped(|| {
        old.settle_at_input_end();
        assert!(!Type::TVar(old.clone()).is_settled_bottom());

        let own = TVar::empty_named(literal!("own"));
        own.bind(Type::Bottom);
        own.settle_at_input_end();
        assert!(Type::TVar(own).is_settled_bottom());
    });
}

#[test]
fn reaches_cell_and_check_tvars_declared_cover_composite_shapes() {
    let a = TVar::empty_named(literal!("a"));
    let b = TVar::empty_named(literal!("b"));
    let bound = TVar::empty_named(literal!("c"));
    bound.bind(array_of(&a));
    let t = Type::Tuple(TypSlice::from_iter([Type::TVar(bound)]));
    assert!(t.reaches_cell(a.cell_addr()));
    assert!(!t.reaches_cell(b.cell_addr()));

    let mut decl = AHashSet::default();
    decl.insert(literal!("a"));
    let ok = crate::expr::parser::parse_type("([Array<'a>, i64], {k: 'a})").unwrap();
    assert!(ok.check_tvars_declared(&decl).is_ok());
    let bad = crate::expr::parser::parse_type("([Array<'a>, i64], {k: 'b})").unwrap();
    assert!(bad.check_tvars_declared(&decl).is_err());
}

#[test]
fn narrow_pattern_over_nested_recursive_union_scales_linearly() {
    let depth = 20;
    let build_nested = |d: usize, leaf: Type| {
        (0..d).fold(leaf, |acc, _| {
            let w = TVar::default();
            Type::Tuple(TypSlice::from_iter([acc, Type::TVar(w)]))
        })
    };

    let (env1, t1) =
        Env::typed_at_root(&[("T", "[(T, i64), ([T, null], string), null]")], "T")
            .unwrap();
    let pred1 = build_nested(depth, Type::TVar(TVar::empty_named(literal!("v"))));
    NARROW_STEPS.with(|n| n.set(0));
    assert!(t1.narrow_pattern(&env1, &pred1).unwrap());
    let steps1 = NARROW_STEPS.with(|n| n.get());
    assert!(steps1 <= 20 * depth, "{steps1} steps for depth {depth}");

    let miss1 = build_nested(depth, Type::Primitive(netidx_value::Typ::Bool.into()));
    NARROW_STEPS.with(|n| n.set(0));
    assert!(!t1.narrow_pattern(&env1, &miss1).unwrap());
    let miss_steps = NARROW_STEPS.with(|n| n.get());
    assert!(miss_steps <= 20 * depth, "{miss_steps} steps for depth {depth}");

    let (env2, t2) = Env::typed_at_root(
        &[("T", "[(T, i64), (U, string)]"), ("U", "[(T, bool), (U, f64)]")],
        "T",
    )
    .unwrap();
    let pred2 = build_nested(depth, Type::TVar(TVar::empty_named(literal!("v"))));
    NARROW_STEPS.with(|n| n.set(0));
    assert!(t2.narrow_pattern(&env2, &pred2).unwrap());
    let steps2 = NARROW_STEPS.with(|n| n.get());
    assert!(steps2 <= 20 * depth, "{steps2} steps for depth {depth}");
}

#[test]
fn keep_open_below_does_not_forge_ground_over_lower_bound() {
    let x = TVar::empty_named(literal!("x"));
    let y = TVar::empty_named(literal!("y"));
    y.write_cell(|c| c.lower.push(Type::TVar(x.clone())));
    y.bind(Type::Primitive(netidx_value::Typ::I64.into()));
    let z = TVar::empty_named(literal!("z"));
    z.bind(Type::Array(TypArc::new(Type::TVar(y))));

    let epoch = ground_epoch();
    z.keep_open_below(epoch, &[]);
    assert!(
        would_cycle_open_tv(&x, &Type::TVar(z)),
        "keep_open_below must not mark z ground when a transitive bound cell reaches x via lower"
    );
}

#[test]
fn narrow_pattern_memo_preserves_open_cell_identity_and_correlated_parts() {
    use netidx_value::Typ;
    let env = Env::default();
    let prim = |t: Typ| Type::Primitive(t.into());
    let i64_or_str = Type::Set(TypSlice::from_iter([prim(Typ::I64), prim(Typ::String)]));

    // Distinct unbound cells in an open scrutinee must not collide under the
    // memo even when both parts narrow against the same shared sub-predicate.
    let a = TVar::empty_named(literal!("a"));
    a.add_cell_constraint(prim(Typ::I64));
    let b = TVar::empty_named(literal!("b"));
    b.add_cell_constraint(prim(Typ::String));
    let sub = Type::Tuple(TypSlice::from_iter([
        Type::Array(TypArc::new(prim(Typ::I64))),
        Type::TVar(TVar::default()),
    ]));
    let pair_pred = Type::Tuple(TypSlice::from_iter([sub.clone(), sub]));
    let scrut_bad = Type::Tuple(TypSlice::from_iter([
        Type::Tuple(TypSlice::from_iter([array_of(&a), i64_or_str.clone()])),
        Type::Tuple(TypSlice::from_iter([array_of(&b), i64_or_str.clone()])),
    ]));
    let scrut_ok = Type::Tuple(TypSlice::from_iter([
        Type::Tuple(TypSlice::from_iter([array_of(&a), i64_or_str.clone()])),
        Type::Tuple(TypSlice::from_iter([array_of(&a), i64_or_str.clone()])),
    ]));
    assert!(!scrut_bad.narrow_pattern(&env, &pair_pred).unwrap());
    assert!(scrut_ok.narrow_pattern(&env, &pair_pred).unwrap());

    // Correlated member parts: (i64, f64) matches neither ([i64, f64], string)
    // nor (bool, f64).
    let corr = Type::Set(TypSlice::from_iter([
        Type::Tuple(TypSlice::from_iter([
            Type::Set(TypSlice::from_iter([prim(Typ::I64), prim(Typ::F64)])),
            prim(Typ::String),
        ])),
        Type::Tuple(TypSlice::from_iter([prim(Typ::Bool), prim(Typ::F64)])),
    ]));
    let bad_corr = Type::Tuple(TypSlice::from_iter([prim(Typ::I64), prim(Typ::F64)]));
    let good_corr = Type::Tuple(TypSlice::from_iter([prim(Typ::I64), prim(Typ::String)]));
    assert!(!corr.narrow_pattern(&env, &bad_corr).unwrap());
    assert!(corr.narrow_pattern(&env, &good_corr).unwrap());

    // Closed scrutinee with a shared open sub-predicate across distinct siblings.
    let sub_open =
        Type::Tuple(TypSlice::from_iter([prim(Typ::I64), Type::TVar(TVar::default())]));
    let closed_pred = Type::Tuple(TypSlice::from_iter([sub_open.clone(), sub_open]));
    let bool_or_str =
        Type::Set(TypSlice::from_iter([prim(Typ::Bool), prim(Typ::String)]));
    let i64_or_bool = Type::Set(TypSlice::from_iter([prim(Typ::I64), prim(Typ::Bool)]));
    let closed_bad = Type::Tuple(TypSlice::from_iter([
        Type::Tuple(TypSlice::from_iter([i64_or_str.clone(), prim(Typ::I64)])),
        Type::Tuple(TypSlice::from_iter([bool_or_str, prim(Typ::I64)])),
    ]));
    let closed_ok = Type::Tuple(TypSlice::from_iter([
        Type::Tuple(TypSlice::from_iter([i64_or_str, prim(Typ::I64)])),
        Type::Tuple(TypSlice::from_iter([i64_or_bool, prim(Typ::I64)])),
    ]));
    assert!(!closed_bad.narrow_pattern(&env, &closed_pred).unwrap());
    assert!(closed_ok.narrow_pattern(&env, &closed_pred).unwrap());

    // fresh_image preserves open-cell alias topology.
    let (x, y, z) = (TVar::default(), TVar::default(), TVar::default());
    let aliased =
        Type::Tuple(TypSlice::from_iter([Type::TVar(x.clone()), Type::TVar(x)]));
    let aliased_copy =
        Type::Tuple(TypSlice::from_iter([Type::TVar(y.clone()), Type::TVar(y.clone())]));
    let unaliased = Type::Tuple(TypSlice::from_iter([Type::TVar(y), Type::TVar(z)]));
    let mut walk = Narrowing::new();
    assert!(fresh_image(
        &aliased,
        &aliased_copy,
        &mut walk,
        &mut SmallVec::new(),
        &mut SmallVec::new(),
    ));
    assert!(!fresh_image(
        &aliased,
        &unaliased,
        &mut walk,
        &mut SmallVec::new(),
        &mut SmallVec::new(),
    ));
    assert!(!fresh_image(
        &unaliased,
        &aliased_copy,
        &mut walk,
        &mut SmallVec::new(),
        &mut SmallVec::new(),
    ));
}

#[test]
fn tvar_free_matches_structural_tvars_for_mutable_and_frozen() {
    use crate::{
        expr::{ModPath, WrittenAt, parser::parse_type},
        typ::{AbstractId, MapType, TypeRef},
    };
    use netidx_value::Typ;

    let i64_t = Type::Primitive(Typ::I64.into());
    let str_t = Type::Primitive(Typ::String.into());
    let plain_fn = parse_type("fn(i64) -> string").unwrap();
    let plain_struct = Type::Struct(TypSlice::from_iter([
        (literal!("a"), i64_t.clone(), WrittenAt::default()),
        (literal!("b"), str_t.clone(), WrittenAt::default()),
    ]));
    let plain_ref = Type::Ref(TypArc::new(TypeRef::new(
        ModPath::root(),
        ModPath::from(["Color"]),
        TypSlice::from_iter([]),
        None,
        None,
    )));
    let plain_map =
        Type::Map(TypArc::new(MapType { key: str_t.clone(), value: i64_t.clone() }));
    let plain_abs = Type::Abstract {
        id: AbstractId::of(&ModPath::root(), "Handle"),
        params: TypSlice::from_iter([i64_t.clone()]),
    };

    for t in [&i64_t, &plain_fn, &plain_struct, &plain_ref, &plain_map, &plain_abs] {
        assert!(t.is_tvar_free(), "expected TVar-free: {t}");
    }

    let poly_fn = parse_type("fn<'a: Number>('a) -> 'a").unwrap();
    if let Type::Fn(ft) = &poly_fn {
        ft.generalize(0);
    }
    assert!(!poly_fn.is_tvar_free());
    let sealed_fn = crate::typ::SchemeGraph::seal_declared(&poly_fn);
    assert!(
        !sealed_fn.is_tvar_free(),
        "sealed schemes must stay non-tvar-free for O(1) is_tvar_free"
    );
    let wrapped_sealed = Type::Struct(TypSlice::from_iter([(
        literal!("f"),
        sealed_fn,
        WrittenAt::default(),
    )]));
    assert!(!wrapped_sealed.is_tvar_free());

    let mut_tv = Type::TVar(TVar::empty_named(literal!("x")));
    assert!(!mut_tv.is_tvar_free());
    assert!(!Type::Array(TypArc::new(mut_tv)).is_tvar_free());
}

#[test]
fn seal_scheme_preserves_sharing_and_constraints() {
    use crate::typ::{SchemeGraph, bounds::Solving, tvar::Level};
    use netidx_value::Typ;

    let a = TVar::empty_generic(literal!("a"));
    let b = TVar::empty_generic(literal!("b"));
    let c = TVar::empty_named(literal!("c"));
    c.set_level(Level::TOP);
    b.add_cell_constraint(Type::Array(TypArc::new(Type::TVar(a.clone()))));
    a.generalize();
    b.generalize();
    let a_renamed = a.renamed(literal!("a2"));
    let scheme = Type::Tuple(TypSlice::from_iter([
        Type::TVar(a.clone()),
        Type::TVar(a_renamed),
        Type::TVar(b.clone()),
        Type::TVar(c.clone()),
    ]));
    let sealed = SchemeGraph::seal(&scheme).typ;
    let Type::Tuple(parts) = &sealed else { unreachable!() };
    let (Type::Scheme(fa), Type::Scheme(fa2), Type::Scheme(fb), Type::TVar(fc)) =
        (&parts[0], &parts[1], &parts[2], &parts[3])
    else {
        unreachable!()
    };
    assert!(fc.same_cell(&c), "non-generic TVar must stay a TVar");
    assert!(fa.same_scheme(fa2), "renamed wrappers must share scheme slot");
    assert_eq!(fa2.name().as_str(), "a2");
    assert!(!fa.same_scheme(fb));

    let fb_cons = fb.declared();
    assert_eq!(fb_cons.len(), 1);
    let Type::Array(elem) = &fb_cons[0] else { unreachable!() };
    let Type::Scheme(cons_a) = &**elem else { unreachable!() };
    assert!(cons_a.same_scheme(fa), "constraints must share the scheme slot");

    let mut s = Solving::default();
    let inst = s.instantiate(&sealed, Level::GENERIC.depth() - 1, Level::TOP);
    let Type::Tuple(uparts) = &inst else { unreachable!() };
    let (Type::TVar(ua), Type::TVar(ua2), Type::TVar(_ub)) =
        (&uparts[0], &uparts[1], &uparts[2])
    else {
        unreachable!()
    };
    assert!(ua.same_cell(ua2));
    ua.bind(Type::Primitive(Typ::I64.into()));
    assert!(ua2.is_bound());
    assert!(
        sealed.has_scheme(),
        "mutating instantiated copy must not affect sealed scheme"
    );
}

#[test]
fn plain_body_typedef_shares_body_and_fn_typedef_mints_lambda_ids() {
    use crate::{
        SourcePosition,
        expr::{ModPath, Origin, TypeDefBody, parser::parse_type},
        typ::TypeRef,
    };

    let mut env = Env::default();
    let scope = ModPath::root();
    let data_body = parse_type("{ x: i64, y: string }").unwrap();
    env.deftype(
        &scope,
        "Point",
        Arc::from_iter([]),
        &TypeDefBody::Alias(data_body),
        true,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
    )
    .unwrap();
    let fn_body = parse_type("fn(i64) -> i64").unwrap();
    env.deftype(
        &scope,
        "Op",
        Arc::from_iter([]),
        &TypeDefBody::Alias(fn_body),
        true,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
    )
    .unwrap();

    let mk_ref = |name: &str| {
        Type::Ref(TypArc::new(TypeRef::new(
            scope.clone(),
            ModPath::from([name]),
            TypSlice::from_iter([]),
            None,
            None,
        )))
    };
    let point_ref = mk_ref("Point");
    let p1 = point_ref.lookup_ref(&env).unwrap();
    let p2 = point_ref.lookup_ref(&env).unwrap();
    let (Type::Struct(s1), Type::Struct(s2)) = (&p1, &p2) else { unreachable!() };
    assert!(TypSlice::ptr_eq(s1, s2), "plain_body typedef must return shared body");

    let op_ref = mk_ref("Op");
    let f1 = op_ref.lookup_ref(&env).unwrap();
    let f2 = op_ref.lookup_ref(&env).unwrap();
    let (Type::Fn(ft1), Type::Fn(ft2)) = (&f1, &f2) else { unreachable!() };
    assert_ne!(
        ft1.lambda_ids.addr(),
        ft2.lambda_ids.addr(),
        "fn-containing typedef must mint distinct lambda_ids per expansion"
    );
}

#[test]
fn sealed_scheme_survives_solver_paths_without_mutation() {
    use crate::{
        expr::parser::parse_type,
        typ::{
            SchemeGraph,
            bounds::{self, Solving},
            tvar::Level,
        },
    };
    use ahash::AHashMap;

    let env = Env::default();
    let raw = parse_type("fn('a) -> Array<'a>")
        .unwrap()
        .scope_refs(&crate::expr::ModPath::root());
    let mut raw_vars = AHashMap::default();
    raw.collect_tvars(&mut raw_vars);
    for tv in raw_vars.values() {
        tv.generalize();
    }
    let sealed = SchemeGraph::seal_declared(&raw);
    assert!(sealed.has_scheme());

    let declared =
        parse_type("fn('a) -> i64").unwrap().scope_refs(&crate::expr::ModPath::root());
    let res = bounds::fits(&env, &sealed, &declared, Level::TOP);
    assert!(res.is_err(), "fn('a) -> Array<'a> must not fit fn('a) -> i64");

    let mut s = Solving::default();
    let mark = s.mark();
    s.quantify(&sealed, 0);
    let mut copies = AHashMap::default();
    let inst =
        s.instantiate_into(&sealed, Level::GENERIC.depth() - 1, Level::TOP, &mut copies);
    assert!(!inst.has_scheme());
    assert_eq!(sealed.apply_row(&inst), Some(sealed.clone()));
    s.generalize(&env, &sealed, 0, mark).unwrap();
    s.finish(&env).unwrap();
    assert!(sealed.has_scheme());
}
