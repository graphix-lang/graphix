use super::*;
use crate::{
    TypArc,
    typ::{NodePairs, RefHist, RefPair},
};
use arcstr::literal;
use enumflags2::BitFlags;

// A walk's memo of node pairs keys a variant by its payload and its
// tag: a walk past its eager nodes that met `A(p) against `A(p) has
// not met `A(p) against `B(p) over the same payload.
#[test]
fn a_walks_node_pairs_tell_apart_variants_over_one_payload() {
    let ts: TypSlice<Type> = TypSlice::from_iter([Type::Primitive(Typ::I64.into())]);
    let v = |tag| Type::Variant(tag, ts.clone(), Default::default());
    let (a, b) = (v(literal!("A")), v(literal!("B")));
    let past_eager = |last: &Type| {
        let filler = (0..2 * NodePairs::EAGER as usize).map(|_| a.clone());
        Type::Tuple(TypSlice::from_iter(filler.chain([a.clone(), last.clone()])))
    };
    let (aa, ab) = (past_eager(&a), past_eager(&b));
    let env = Env::default();
    assert!(!aa.could_match(&env, &ab).unwrap());
    assert!(!strictly_identical(&aa, &ab));
    assert!(!union_identical(&aa, &ab));
    assert!(!strictly_identical(&a, &b));
    assert!(!union_identical(&a, &b));
}

/// `type T<'x> = Array<'x>` and an application of it to copy.
fn applicable() -> (Env, Type) {
    Env::typed_at_root(&[("T<'x>", "Array<'x>")], "T<i64>").unwrap()
}

/// `T<..T<leaf>..>`, `n` applications deep, outermost first: each
/// level's parameter is the next level's node.
fn applied(t: &Type, n: usize, leaf: Type) -> Vec<Type> {
    let Type::Ref(tr) = t else { unreachable!() };
    nested(n, leaf, |p| Type::Ref(TypArc::new(tr.with_params(TypSlice::from_iter([p])))))
}

/// `leaf` wrapped `n` times, outermost first.
fn nested(n: usize, leaf: Type, wrap: impl Fn(Type) -> Type) -> Vec<Type> {
    let mut levels: Vec<Type> = vec![];
    for _ in 0..n {
        let inner = levels.last().cloned().unwrap_or_else(|| leaf.clone());
        levels.push(wrap(inner));
    }
    levels.reverse();
    levels
}

fn tagged(n: usize, leaf: Type) -> Vec<Type> {
    nested(n, leaf, |p| {
        Type::Variant(literal!("V"), TypSlice::from_iter([p]), Default::default())
    })
}

fn part(t: &Type) -> Type {
    let mut part = None;
    t.for_each_child(&mut |c| part = Some(c.clone()));
    part.unwrap()
}

fn levels_of(tuple: &Type) -> Vec<Type> {
    let mut levels = vec![];
    tuple.for_each_child(&mut |c| levels.push(c.clone()));
    levels
}

/// Whether each of `levels` holds the next one's node.
fn nests_shared(levels: &[Type]) -> bool {
    levels.windows(2).all(|w| part(&w[0]).node_key() == w[1].node_key())
}

// A named type applied to parameters is a node a walk visits once; a
// bare name is a leaf.
#[test]
fn a_walk_visits_an_application_once() {
    let (_env, t) = applicable();
    let (_bare_env, bare) = Env::typed_at_root(&[("N", "i64")], "N").unwrap();
    assert!(node_addr(&t).is_some() && node_addr(&bare).is_none());
    let steps = |n: usize| {
        let levels = applied(&t, n, Type::TVar(var("a")));
        let all = Type::Tuple(TypSlice::from_iter(levels));
        crate::typ::fntyp::TVAR_WALK_STEPS.with(|c| c.set(0));
        let mut known = AHashMap::default();
        all.collect_tvars(&mut known);
        assert_eq!(known.len(), 1);
        crate::typ::fntyp::TVAR_WALK_STEPS.with(|c| c.get())
    };
    for n in [100, 200] {
        assert!(steps(n) <= 4 * n, "{n}: {} steps", steps(n));
    }
}

// A copy and a normal form of a chain of applications, or of tags,
// each level a node the level above shares, rebuild each level once:
// the result shares its levels as the source does.
#[test]
fn a_rewrite_of_a_chain_keeps_its_levels_shared() {
    let (_env, t) = applicable();
    let prim = |t: Typ| Type::Primitive(t.into());
    let unflat = || {
        let inner = Type::Set(TypSlice::from_iter([prim(Typ::String), prim(Typ::I64)]));
        Type::Set(TypSlice::from_iter([prim(Typ::I64), inner]))
    };
    for chain in [applied(&t, 50, unflat()), tagged(50, unflat())] {
        let all = Type::Tuple(TypSlice::from_iter(chain));
        let normal = levels_of(&all.normalize());
        assert_ne!(part(&normal[49]), unflat());
        assert!(nests_shared(&normal));
    }
    for chain in [applied(&t, 50, Type::TVar(var("a"))), tagged(50, Type::TVar(var("a")))]
    {
        let all = Type::Tuple(TypSlice::from_iter(chain.iter().cloned()));
        let copy = levels_of(&all.resolve_tvars());
        assert_ne!(copy[0].node_key(), chain[0].node_key());
        assert!(nests_shared(&copy));
    }
}

// The expansions of a chain of applications, each built anew over a
// level the chain shares, are hashed in a step or two each: a node
// that holds no cell is hashed once a walk.
#[test]
fn the_expansions_of_a_chain_hash_each_level_once() {
    use crate::typ::SHAPE_HASH_STEPS;
    let (env, t) = applicable();
    for n in [100, 200] {
        let levels = applied(&t, n, Type::Primitive(Typ::I64.into()));
        let mut hist: RefHist<AHashMap<RefPair, usize>> = RefHist::new();
        SHAPE_HASH_STEPS.with(|c| c.set(0));
        let ids: AHashSet<_> = levels
            .iter()
            .map(|l| hist.ref_id(&l.lookup_ref(&env).unwrap(), &env).unwrap())
            .collect();
        let steps = SHAPE_HASH_STEPS.with(|c| c.get());
        assert_eq!(ids.len(), n);
        assert!(steps <= 4 * n, "{n}: {steps} steps");
    }
}

// Function types apart in their parts are keyed apart by their shape
// hash, so keying many compares none with another; two whose cells
// differ only by name share a key, two that pair their cells otherwise
// do not.
#[test]
fn function_types_are_keyed_by_their_parts() {
    use crate::typ::setops::IDENTITY_STEPS;
    const N: usize = 200;
    let env = Env::default();
    let mut hist: RefHist<AHashMap<RefPair, usize>> = RefHist::new();
    IDENTITY_STEPS.with(|c| c.set(0));
    let ids: AHashSet<_> = (0..N)
        .map(|k| {
            let arg = format!("{}i64{}", "Array<".repeat(k), ">".repeat(k));
            hist.ref_id(&parsed(&format!("fn(x: {arg}) -> i64")), &env).unwrap()
        })
        .collect();
    let steps = IDENTITY_STEPS.with(|c| c.get());
    assert_eq!(ids.len(), N);
    assert!(steps <= N, "{steps} identity steps");
    let mut id = |s: &str| hist.ref_id(&parsed(s), &env).unwrap();
    assert_eq!(id("fn<'a: Any>(x: 'a) -> 'a"), id("fn<'b: Any>(x: 'b) -> 'b"));
    assert_ne!(id("fn<'a: Any>(x: 'a) -> 'a"), id("fn<'a: Any, 'b: Any>(x: 'a) -> 'b"));
    // Unquantified free vars in a fn type do not alpha-equate.
    assert_ne!(id("fn(x: 'a) -> 'a"), id("fn(x: 'b) -> 'b"));
}

// One cell standing outside a function type and inside it is hashed
// by its cell outside and alike any open cell inside; an unquantified
// free variable inside a function type does not alpha-pair with another,
// while a declared quantifier inside a function type does.
#[test]
fn a_cell_outside_and_inside_a_function_type_is_hashed_for_each() {
    let env = Env::default();
    let t = parsed("('a, fn(x: 'a) -> i64)");
    let Type::Tuple(ts) = &t else { unreachable!("a tuple") };
    let Type::Fn(f) = &ts[1] else { unreachable!("a function type") };
    match (&ts[0], &f.args[0].typ) {
        (Type::TVar(a), Type::TVar(b)) => assert!(a.same_cell(b)),
        _ => unreachable!("two vars"),
    }
    let twin =
        Type::Tuple(TypSlice::from_iter([ts[0].clone(), parsed("fn(x: 'b) -> i64")]));
    assert!(!union_identical(&t, &twin));
    let mut hist: RefHist<AHashMap<RefPair, usize>> = RefHist::new();
    assert_ne!(hist.ref_id(&t, &env), hist.ref_id(&twin, &env));

    let q0 = Type::Tuple(TypSlice::from_iter([
        ts[0].clone(),
        parsed("fn<'p: Any>(x: 'p) -> 'p"),
    ]));
    let q1 = Type::Tuple(TypSlice::from_iter([
        ts[0].clone(),
        parsed("fn<'q: Any>(x: 'q) -> 'q"),
    ]));
    assert!(union_identical(&q0, &q1));
    assert_eq!(hist.ref_id(&q0, &env), hist.ref_id(&q1, &env));
}

// A hash that read a cell is taken again: once the cell is bound the
// type is its binding's.
#[test]
fn a_shape_hash_that_read_a_cell_is_not_kept() {
    let env = Env::default();
    let tv = var("a");
    let open = Type::Array(TypArc::new(Type::TVar(tv.clone())));
    let closed = parsed("Array<i64>");
    let mut hist: RefHist<AHashMap<RefPair, usize>> = RefHist::new();
    assert_ne!(hist.ref_id(&open, &env), hist.ref_id(&closed, &env));
    tv.bind(Type::Primitive(Typ::I64.into()));
    assert_eq!(hist.ref_id(&open, &env), hist.ref_id(&closed, &env));
}

fn at_root(env: &Env, t: &str) -> Type {
    let t = parsed(t).scope_refs(&ModPath::root());
    t.seed_refs(env);
    t
}

// The trial gives the first array to `Array<'a>`, deciding 'a, and
// the placement to the member that holds it as it stands, deciding
// nothing: the union after it asks a trial of its own, since as
// written 'a would be `Array<i64>` and the `T` member refused.
#[test]
fn a_placement_leaves_its_trial_at_a_choice_between_members() {
    let (env, _) = Env::typed_at_root(&[], "i64").unwrap();
    let held = at_root(
        &env,
        "[`X([Array<'a>, Array<Array<['c, i64, Array<i64>]>>], [Array<'a>, `T('a)]), \
             `Y('d)]",
    );
    let t = at_root(
        &env,
        "[`X(Array<Array<[i64, Array<i64>]>>, \
             [Array<Array<i64>>, `T(Array<[i64, Array<i64>]>)]), \
             `Y(Array<Array<Array<Array<Array<Array<Array<i64>>>>>>>)]",
    );
    held.check_contains(&env, &t).unwrap();
}

// An open var's id (backed by a monotonic cell id) and an abstract
// type's (which reads its parameters' address) never collide with types
// created after the original was dropped.
#[test]
fn a_ref_id_holds_what_its_key_reads() {
    let env = Env::default();
    let mut hist: RefHist<AHashMap<RefPair, usize>> = RefHist::new();
    let first_tv = {
        let [c, d] = ["c", "d"].map(|n| TVar::empty_named(n.into()));
        let fc = hist.ref_id(&Type::TVar(c.clone()), &env).unwrap();
        let fd = hist.ref_id(&Type::TVar(d.clone()), &env).unwrap();
        Type::TVar(c).check_contains(&env, &Type::TVar(d)).unwrap();
        (fc, fd)
    };
    let later_tvs: Vec<Type> =
        (0..64).map(|_| Type::TVar(TVar::empty_named(literal!("t")))).collect();
    assert!(later_tvs.iter().all(|t| {
        let id = hist.ref_id(t, &env).unwrap();
        id != first_tv.0 && id != first_tv.1
    }));
    let abstract_over = |p: Typ| Type::Abstract {
        id: AbstractId::of(&ModPath::root(), "A"),
        params: TypSlice::from_iter([Type::Primitive(p.into())]),
    };
    let first = hist.ref_id(&abstract_over(Typ::I64), &env);
    let later: Vec<Type> = (0..64).map(|_| abstract_over(Typ::String)).collect();
    assert!(later.iter().all(|t| hist.ref_id(t, &env) != first));
}

fn parsed(s: &str) -> Type {
    crate::expr::parser::parse_type(s).unwrap().named_in(&mut LPooled::take())
}

/// A type that shares its parts: 2^60 nodes as a tree.
fn shared(tuple: bool) -> Type {
    let mut t = Type::Primitive(Typ::I64.into());
    for _ in 0..60 {
        t = match tuple {
            true => Type::Tuple(TypSlice::from_iter([t.clone(), t])),
            false => Type::Variant(
                literal!("A"),
                TypSlice::from_iter([t.clone(), t]),
                Default::default(),
            ),
        };
    }
    t
}

/// A diagnostic renders a type that shares its parts in time bounded
/// by its prefix, not 2^depth, a union's members included.
#[test]
fn brief_is_bounded() {
    let [pair, tags, alike] = shared_unions(60);
    let twin = Type::Set(TypSlice::from_iter([shared(true), shared(true)]));
    for t in [shared(true), shared(false), pair, tags, alike, twin] {
        let s = format_compact!("{}", Brief(&t));
        assert!(s.len() <= Brief::BYTES + '…'.len_utf8() && s.ends_with('…'), "{s}");
    }
    let small = Type::Primitive(Typ::I64.into());
    assert_eq!(format_compact!("{}", Brief(&small)), "i64");
}

/// A print where cells print as they stand stops at [`Brief::MOST`]: a
/// message that prints a type whole, the REPL's type of an input, a
/// hover. Over types without cells it prints as far as the plain print
/// does, but for the members a standing print prints once.
#[test]
fn a_standing_print_is_bounded() {
    let [pair, _, _] = shared_unions(16);
    let [_, tags, alike] = shared_unions(10);
    let deref: BitFlags<PrintFlag> = PrintFlag::DerefTVars.into();
    let hover = PrintFlag::ReplacePrims | PrintFlag::StandingHeaders;
    for (t, merges) in [(pair, false), (tags, false), (alike, true)] {
        let plain = format!("{t}");
        assert!(plain.len() > Brief::MOST, "{}", plain.len());
        for flags in [deref, hover] {
            let s = format_with_flags(flags, || format!("{t}"));
            assert!(
                s.len() <= Brief::MOST + '…'.len_utf8() && s.ends_with('…'),
                "{}",
                s.len()
            );
            if !merges {
                assert_eq!(Some(&plain[..Brief::MOST]), s.strip_suffix('…'));
            }
        }
    }
}

/// A capped union prints as far as the uncapped print does.
#[test]
fn brief_of_a_union_is_its_print_cut() {
    for depth in [2, 7] {
        for t in shared_unions(depth) {
            let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
            let whole = format_with_flags(flags, || format!("{t}"));
            let brief = format_compact!("{}", Brief(&t));
            match whole.len() > Brief::BYTES {
                true => {
                    assert_eq!(Some(&whole[..Brief::BYTES]), brief.strip_suffix('…'))
                }
                false => assert_eq!(whole, brief),
            }
        }
    }
}

/// Two members that print alike over two cells, each printing as the
/// one type it settles to, print once, capped or not, where the two
/// together pass what the cap leaves them and one does not: a union of
/// them, and a union holding it second.
#[test]
fn brief_of_a_union_prints_alike_members_once() {
    let i64s = |n| {
        Type::Tuple(TypSlice::from_iter((0..n).map(|_| Type::Primitive(Typ::I64.into()))))
    };
    let alike = |n| {
        let member = || {
            let cell = TVar::empty_named(literal!("_7"));
            cell.add_lower(Type::Primitive(Typ::I64.into()));
            Type::Tuple(TypSlice::from_iter([i64s(n), Type::TVar(cell)]))
        };
        Type::Set(TypSlice::from_iter([member(), member()]))
    };
    let behind =
        Type::Set(TypSlice::from_iter([i64s(40), Type::Array(TypArc::new(alike(50)))]));
    let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
    for t in [alike(60), behind] {
        let whole = format_with_flags(flags, || format!("{t}"));
        assert!(whole.len() <= Brief::BYTES, "{whole}");
        assert_eq!(format_compact!("{}", Brief(&t)), whole);
    }
}

/// Two open cells of one generated name, as two instances of one
/// inferred generic hold, print under two names, so a union over them
/// prints both members; a minted name numbers apart in its short form.
#[test]
fn two_open_cells_of_one_generated_name_print_apart() {
    let minted = format_compact!("_{}", crate::ids::MINT_BASE + 7);
    for name in [literal!("_7"), ArcStr::from(minted.as_str())] {
        let member = || {
            let cell = Type::TVar(TVar::empty_named(name.clone()));
            Type::Tuple(TypSlice::from_iter([Type::Primitive(Typ::I64.into()), cell]))
        };
        let t = Type::Set(TypSlice::from_iter([member(), member()]));
        let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
        let want = "[(i64, '_1: unbound), (i64, '_2: unbound)]";
        assert_eq!(format_with_flags(flags, || format!("{t}")), want);
        assert_eq!(format_compact!("{}", Brief(&t)), want);
    }
}

/// An open cell that prints as its one lower bound, `string`.
fn lowered() -> Type {
    let cell = TVar::empty_named(literal!("_7"));
    cell.add_lower(prim(Typ::String));
    Type::TVar(cell)
}

/// `[(t, c1), (t, c2)]` nested `depth` deep, `t` the level below and
/// `c1`, `c2` two cells `cell` makes.
fn alike_over_cells(depth: usize, cell: impl Fn() -> Type) -> Type {
    (0..depth).fold(prim(Typ::I64), |t, _| {
        let member = || Type::Tuple(TypSlice::from_iter([t.clone(), cell()]));
        Type::Set(TypSlice::from_iter([member(), member()]))
    })
}

/// The members printed to print `t` whole and under `Brief`, which
/// agree, and the text.
fn member_prints(t: &Type) -> (usize, usize, String) {
    let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
    let counted = |f: &dyn Fn() -> String| {
        crate::typ::print::MEMBER_PRINTS.with(|n| n.set(0));
        let s = f();
        (crate::typ::print::MEMBER_PRINTS.with(|n| n.get()), s)
    };
    let (whole_n, whole) = counted(&|| format_with_flags(flags, || format!("{t}")));
    let (brief_n, brief) = counted(&|| format!("{}", Brief(t)));
    assert_eq!(whole, brief);
    (whole_n, brief_n, whole)
}

/// Members alike but for two cells that print alike, nested: the part
/// they share prints once a level, not 2^depth times, whether the
/// cells print as their binding or as their one lower bound.
#[test]
fn members_alike_but_for_their_cells_print_a_shared_part_once() {
    let depth = 18;
    let bound = || {
        let cell = TVar::empty_named(literal!("_7"));
        cell.bind(prim(Typ::Bool));
        Type::TVar(cell)
    };
    for (cell, shown) in [(&bound as &dyn Fn() -> Type, "bool"), (&lowered, "string")] {
        let t = alike_over_cells(depth, cell);
        let expected =
            (0..depth).fold(String::from("i64"), |s, _| format!("({s}, {shown})"));
        assert_eq!(member_prints(&t), (depth, depth, expected));
    }
}

/// The parts decide only what the text would: cells that print apart
/// keep both members, and a cell prints as the type it is bound to.
#[test]
fn members_told_by_their_parts_print_as_their_text_would() {
    let named = |n: &'static str| move || Type::TVar(TVar::empty_named(ArcStr::from(n)));
    let pair = |a: Type, b: Type| {
        let shared = alike_over_cells(2, lowered);
        let member = |c| Type::Tuple(TypSlice::from_iter([shared.clone(), c]));
        Type::Set(TypSlice::from_iter([member(a), member(b)]))
    };
    let inner = "((i64, string), string)";
    let apart = pair(named("_7")(), named("_8")());
    assert_eq!(
        member_prints(&apart).2,
        format!("[({inner}, '_1: unbound), ({inner}, '_2: unbound)]")
    );
    let bound = TVar::empty_named(literal!("_9"));
    bound.bind(prim(Typ::I64));
    let to_binding = pair(Type::TVar(bound), prim(Typ::I64));
    assert_eq!(member_prints(&to_binding), (3, 3, format!("({inner}, i64)")));
}

/// Members alike but for cells each holding a copy of the level below,
/// nested over cells that print as their lower bound: a cell holding a
/// union is told by the members' text, each member printed as before
/// (2^(depth+1) - 2), not by their parts, which would print the level
/// below three times. Only the lowest level's are told by parts.
#[test]
fn members_alike_but_for_cells_holding_a_union_print_as_before() {
    fn level(depth: usize) -> Type {
        match depth {
            0 => lowered(),
            _ => {
                let member = || {
                    let cell = TVar::empty_named(literal!("_9"));
                    cell.bind(level(depth - 1));
                    Type::Tuple(TypSlice::from_iter([prim(Typ::I64), Type::TVar(cell)]))
                };
                Type::Set(TypSlice::from_iter([member(), member()]))
            }
        }
    }
    let depth = 10;
    let expected = (0..depth).fold(String::from("string"), |s, _| format!("(i64, {s})"));
    let prints = (1 << (depth + 1)) - 2 - (1 << (depth - 1));
    assert_eq!(member_prints(&level(depth)), (prints, prints, expected));
}

/// Two names of one cell, one generated, print in one form through a
/// message, so members alike but for them and for cells that print
/// alike are one member, as their text would be.
#[test]
fn members_over_one_cell_under_two_names_print_as_their_text_would() {
    let generated = TVar::empty_named(literal!("_5"));
    generated.bind(prim(Typ::String));
    let written = generated.renamed(literal!("a"));
    let member =
        |v: &TVar| Type::Tuple(TypSlice::from_iter([Type::TVar(v.clone()), lowered()]));
    let t = Type::Set(TypSlice::from_iter([member(&generated), member(&written)]));
    assert_eq!(member_prints(&t), (1, 1, String::from("(string, string)")));
}

/// A cell keeps the name it first printed under through a message,
/// whatever handle a later member reaches it by, so a kept member's
/// part reprints as it first did and a member whose text differs from
/// every kept one is kept.
#[test]
fn members_over_a_cell_named_by_a_later_member_print_as_their_text_would() {
    let c = || Type::TVar(TVar::empty_named(literal!("_7")));
    let x = TVar::empty_named(literal!("b"));
    let pair = |a: TVar, b: Type| Type::Tuple(TypSlice::from_iter([Type::TVar(a), b]));
    let k = pair(x.renamed(literal!("_6")), c());
    let t = pair(x.clone(), prim(Typ::I64));
    let u = pair(x.renamed(literal!("z")), c());
    let s = Type::Set(TypSlice::from_iter([k, t, u]));
    let want = "[('_1: unbound, '_2: unbound), ('_1: unbound, i64), \
                    ('_1: unbound, '_3: unbound)]";
    assert_eq!(member_prints(&s), (3, 3, String::from(want)));
}

fn var(name: &'static str) -> TVar {
    TVar::empty_named(ArcStr::from(name))
}

fn prim(t: Typ) -> Type {
    Type::Primitive(t.into())
}

/// A declared var `e` whose bound is a cell `z` bound to `i64`: neither
/// binds where `e` is rigid, so the relation is no cycle. `z ⊇ e` holds
/// by the bound, `e ⊇ z` does not (`e` holds only itself), and `e` keeps
/// its bound.
#[test]
fn a_declared_var_and_the_bound_cell_its_bound_names() {
    let env = Env::default();
    for (holder, holds) in [(true, true), (false, false)] {
        let z = var("z");
        z.bind(prim(Typ::I64));
        let e = crate::typ::RigidRef::single(
            arcstr::literal!("e"),
            [Type::TVar(z.clone())],
            [],
            crate::typ::tvar::Level::TOP,
            false,
            0,
        );
        let (tz, te) = (Type::TVar(z), Type::Rigid(e.clone()));
        let (t0, t1) = if holder { (&tz, &te) } else { (&te, &tz) };
        assert_eq!(t0.decided_holds(&env, t1).unwrap(), holds, "{t0} ⊇ {t1}");
        assert_eq!(e.bounds().len(), 1);
    }
}

#[test]
fn mismatch_message_is_bounded() {
    let env = Env::default();
    let small = Type::Primitive(Typ::I64.into());
    for (expected, actual) in [(&small, &shared(false)), (&shared(true), &small)] {
        let e = expected.check_contains(&env, actual).unwrap_err();
        let s = format_compact!("{e}");
        assert!(s.len() < 3 * Brief::BYTES, "{s}");
        assert!(s.starts_with("type mismatch "), "{s}");
    }
}

fn binding(t: &Type, i: usize) -> Option<Type> {
    match t {
        Type::Set(s) => s[i].deref_cloned(),
        _ => panic!("not a set: {t}"),
    }
}

// a reference can't be read from data: the run-time cast refuses one
#[test]
fn parse_into_a_reference_is_refused_at_run_time() {
    let env = Env::default();
    for t in ["&i64", "&mut i64", "{a: &string}", "(&i64, i64)"] {
        let v = parsed(t).cast_value(&env, netidx_value::Value::U64(1));
        assert!(matches!(v, netidx_value::Value::Error(_)), "{t}: {v}");
    }
}

// a member bound to an open cell is as free as that cell: the other
// side's free member aliases it, never captures a sibling
#[test]
fn a_member_linked_to_an_open_cell_is_free() {
    let env = Env::default();
    let c = TVar::empty_named(literal!("c"));
    let b = TVar::empty_named(literal!("b"));
    b.bind(Type::TVar(c.clone()));
    let linked = Type::Set(TypSlice::from_iter([
        Type::TVar(b.clone()),
        Type::Array(TypArc::new(Type::TVar(b))),
    ]));
    let free = parsed("['b, Array<'b>]");
    assert!(linked.contains(&env, &free).unwrap());
    assert!(binding(&free, 0).is_none(), "captured: {free}");
}

#[test]
fn a_bound_cell_the_other_side_mentions_answers_by_its_binding() {
    let env = Env::default();
    let a = TVar::empty_named(literal!("a"));
    a.bind(Type::Any);
    let array = Type::Array(TypArc::new(Type::TVar(a.clone())));
    assert!(Type::TVar(a).contains(&env, &array).unwrap());
}

/// Unions `depth` deep whose members share their parts, a tree of
/// 2^depth nodes each: `[(t, t), null]`, `` [`A(t, t), `B(t)] `` and
/// `` [`A(t, t), `A(t, i64)] ``, whose members print alike past the cap.
fn shared_unions(depth: usize) -> [Type; 3] {
    let leaf = || Type::Primitive(Typ::I64.into());
    let variant = |tag, ts: &[Type]| {
        Type::Variant(tag, TypSlice::from_iter(ts.iter().cloned()), Default::default())
    };
    let mut ts = [leaf(), leaf(), leaf()];
    for _ in 0..depth {
        let [pair, tags, alike] = &ts;
        ts = [
            [
                Type::Tuple(TypSlice::from_iter([pair.clone(), pair.clone()])),
                Type::Primitive(Typ::Null.into()),
            ],
            [
                variant(literal!("A"), &[tags.clone(), tags.clone()]),
                variant(literal!("B"), &[tags.clone()]),
            ],
            [
                variant(literal!("A"), &[alike.clone(), alike.clone()]),
                variant(literal!("A"), &[alike.clone(), leaf()]),
            ],
        ]
        .map(|members| Type::Set(TypSlice::from_iter(members)));
    }
    ts
}
