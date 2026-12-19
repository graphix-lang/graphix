use super::*;
use crate::{env::Env, expr::ModPath, typ::TypeRef};
use std::cmp::Ordering;

/// `S_k = [Error<S_k-1>, Error<T_k-1>, i64]` and `T_k` its twin with
/// `string`: two unions per level over the two below, a DAG whose tree
/// doubles at each level.
fn error_ladder(depth: usize) -> (Type, Type) {
    let mut s = Type::Primitive(Typ::I64.into());
    let mut t = Type::Primitive(Typ::String.into());
    for _ in 0..depth {
        let (es, et) = (Type::Error(TypArc::new(s)), Type::Error(TypArc::new(t)));
        s = Type::Set(TypSlice::from_iter([
            es.clone(),
            et.clone(),
            Type::Primitive(Typ::I64.into()),
        ]));
        t = Type::Set(TypSlice::from_iter([es, et, Type::Primitive(Typ::String.into())]));
    }
    (s, t)
}

/// Merging `Error<S_n>` with `Error<T_n>` compares their payloads
/// flattened, and each flattening merges the level below: every
/// union of the ladder is flattened once.
#[test]
fn nested_unions_flatten_once_per_node() {
    let depth = 16;
    let (s, t) = error_ladder(depth);
    let mut cx = FlatCx::default();
    let members = [Type::Error(TypArc::new(s)), Type::Error(TypArc::new(t))];
    let flat = Type::flatten_set_with(members.iter().cloned(), &mut cx);
    assert!(matches!(&flat, Type::Set(m) if m.len() == 2), "{flat}");
    assert_eq!(cx.flattened, 2 * depth);
}

/// Two function types that differ by a renaming of their cells stay
/// two members where nothing merges the cells: a normalize, a
/// flattening. The union of alternatives, which does, makes them one.
#[test]
fn only_a_union_that_merges_cells_collapses_a_renaming() {
    let parsed = crate::expr::parser::parse_type(
        "(fn<'c: Any>(x: 'c) -> i64, fn<'d: Any>(x: 'd) -> i64, fn<'c: Any>(x: 'c) -> i64)",
    );
    let t = parsed.unwrap().named_in(&mut AHashMap::default());
    let Type::Tuple(fs) = &t else { unreachable!() };
    let members = |t: &Type| match t {
        Type::Set(ms) => ms.len(),
        _ => 1,
    };
    assert_eq!(members(&Type::Set(fs.clone()).normalize()), 3);
    assert_eq!(members(&Type::flatten_set(fs.iter().cloned())), 3);
    let alternatives = Type::union(&Env::default(), &[&fs[0], &fs[1]]).unwrap();
    assert_eq!(members(&alternatives), 1);
}

/// A union standing in a function type's signature keeps the members
/// a renaming of the signature's cells would make one, live or
/// generic, and the union of alternatives merges none of those cells.
#[test]
fn a_union_of_alternatives_keeps_a_signature_union_of_renamings() {
    let sig = "fn(y: 'c, z: 'd) -> [fn(q: 'c) -> i64, fn(q: 'd) -> i64]";
    for generic in [false, true] {
        let t = crate::expr::parser::parse_type(sig)
            .unwrap()
            .scope_refs(&crate::expr::ModPath::root());
        let Type::Fn(ft) = &t else { unreachable!() };
        if generic {
            ft.generalize(0)
        }
        let read = Type::union(&Env::default(), &[&t]).unwrap();
        let Type::Fn(sig) = &read else { unreachable!() };
        assert!(matches!(&sig.rtype, Type::Set(ms) if ms.len() == 2), "{read}");
        let (Type::TVar(c), Type::TVar(d)) = (&sig.args[0].typ, &sig.args[1].typ) else {
            unreachable!()
        };
        assert!(c.stands_for() != d.stands_for(), "{read}");
    }
}

/// A node shared by both sides compares equal without walking it.
#[test]
fn ordering_does_not_walk_a_shared_node() {
    let (s, t) = error_ladder(64);
    let members = [Type::Error(TypArc::new(s)), Type::Error(TypArc::new(t))];
    let a = Type::Set(TypSlice::from_iter(members.iter().cloned()));
    let b = Type::Set(TypSlice::from_iter(members.iter().cloned()));
    assert_eq!(a.cmp(&b), Ordering::Equal);
}

/// The forward links from `tv` to the cell it stands for.
fn links(tv: &TVar) -> usize {
    let mut at = tv.clone();
    let mut n = 0;
    while let Some(Type::TVar(next)) = &at.binding() {
        (at, n) = (next.clone(), n + 1)
    }
    n
}

/// An array of the union of `cell` standing `k` times: the predicate
/// of a slice pattern of `k` positions once they are one cell.
fn slice_of(cell: &TVar, k: usize) -> Type {
    let elems = std::iter::repeat_n(Type::TVar(cell.clone()), k);
    Type::Array(TypArc::new(Type::Set(elems.collect())))
}

/// The one element cell slice arms leave an open scrutinee is alone
/// at each member's elements, a union of it or a cell bound to it: no
/// arm copies it, so none adds a link to it or a lower bound.
#[test]
fn narrowing_slice_arms_over_their_one_cell_copies_nothing() {
    let env = Env::default();
    let (c, e) = (TVar::empty_named("c".into()), TVar::empty_named("e".into()));
    c.add_lower(Type::Primitive(Typ::I64.into()));
    e.bind(Type::TVar(c.clone()));
    let mut arms: Vec<Type> = (2..=13).rev().map(|k| slice_of(&c, k)).collect();
    arms.push(Type::Array(TypArc::new(Type::TVar(e))));
    let scrut = Type::TVar(TVar::empty_named("x".into()));
    let Type::TVar(x) = &scrut else { unreachable!() };
    x.bind(Type::Set(TypSlice::from_iter(arms.iter().cloned())));
    for arm in arms.iter() {
        assert!(scrut.narrow_pattern(&env, arm).unwrap());
    }
    assert_eq!(links(&c), 0);
    assert_eq!(c.cell_lower().len(), 1);
}

/// A union of named or abstract members normalizes in linear time:
/// each is tried only against members it could merge with.
#[test]
fn named_and_abstract_members_are_keyed() {
    let abs = |name| Type::Abstract {
        id: AbstractId::of(&ModPath::root(), name),
        params: TypSlice::from_iter([]),
    };
    let named = |name: &str| {
        Type::Ref(TypArc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from([name]),
            TypSlice::from_iter([]),
        )))
    };
    let key = |t: &Type| MergeKey::of(t, &Members::AsTheyStand).expect("keyed");
    assert!(key(&abs("A")) == key(&abs("A")));
    assert!(key(&abs("A")) != key(&abs("B")));
    assert!(key(&named("A")) == key(&named("A")));
    assert!(key(&named("A")) != key(&named("B")));
}

fn open_cell() -> Type {
    Type::TVar(TVar::empty_named(arcstr::literal!("c")))
}

/// A union of products holding distinct open cells at one position
/// keeps every member without one identity walk of a pair.
#[test]
fn products_of_distinct_cells_are_not_walked_pairwise() {
    use crate::typ::setops::IDENTITY_STEPS;
    let i64t = Type::Primitive(Typ::I64.into());
    let tuple = |a, b| Type::Tuple(TypSlice::from_iter([a, b]));
    let variant = |a, b| {
        Type::Variant(
            arcstr::literal!("A"),
            TypSlice::from_iter([a, b]),
            WrittenAt::default(),
        )
    };
    for product in [&tuple as &dyn Fn(Type, Type) -> Type, &variant] {
        let members: Vec<Type> =
            (0..32).map(|_| product(i64t.clone(), open_cell())).collect();
        IDENTITY_STEPS.with(|s| s.set(0));
        let kept = Type::flatten_set(members);
        assert!(matches!(&kept, Type::Set(ms) if ms.len() == 32), "{kept:?}");
        assert_eq!(IDENTITY_STEPS.with(|s| s.get()), 0);
    }
}

/// Two products of one shape that hold different open cells at a
/// position are two members; the same cell there lets them merge.
#[test]
fn products_merge_only_through_one_cell() {
    let (c0, c1) = (open_cell(), open_cell());
    let (i, s) = (Type::Primitive(Typ::I64.into()), Type::Primitive(Typ::String.into()));
    let pair =
        |a: &Type, b: &Type| Type::Tuple(TypSlice::from_iter([a.clone(), b.clone()]));
    let apart = Type::flatten_set([pair(&i, &c0), pair(&i, &c1)]);
    assert!(matches!(&apart, Type::Set(ms) if ms.len() == 2), "{apart:?}");
    let joined = Type::flatten_set([pair(&i, &c0), pair(&s, &c0)]);
    assert!(matches!(&joined, Type::Tuple(_)), "{joined:?}");
}
