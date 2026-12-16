use super::*;
use crate::env::Env;

// A typedef applied to arguments is one node for each list of them,
// so a recursion that passes its parameter on is a cycle.
#[test]
fn an_applied_recursive_typedef_is_a_cycle() {
    let defs = [("R<'a>", "[`Nil, `Cons('a, R<'a>)]"), ("S", "[`Nil, `Cons(u64, S)]")];
    let typed = |t| Env::typed_at_root(&defs, t).unwrap();
    let ((_r_env, r), (_s_env, s)) = (typed("R<u64>"), typed("S"));
    let (_i_env, i) = typed("R<i64>");
    assert_eq!(key(&[r.clone()]), key(&[s]));
    assert_ne!(key(&[r]), key(&[i]));
}

// A non-recursive typedef applied to ever larger arguments down a
// finite chain is keyed as its expansion, whatever it is named.
#[test]
fn a_finite_chain_of_larger_arguments_is_keyed_by_its_expansion() {
    use crate::typ::cast::tests::typed_chain;
    let ((_o_env, o), (_p_env, p)) = (typed_chain("O", 8), typed_chain("P", 8));
    assert_eq!(key(&[o]), key(&[p]));
}

#[test]
fn a_union_of_one_regular_tree_keys_as_that_tree() {
    let defs = [
        ("R", "{a: i64}"),
        ("S", "{a: i64}"),
        ("T", "[Ra, Sa]"),
        ("Ra", "Array<T>"),
        ("Sa", "Array<T>"),
        ("U", "Array<U>"),
    ];
    let typed = |t| Env::typed_at_root(&defs, t).unwrap();
    let ((_e0, r), (_e1, rs)) = (typed("R"), typed("[R, S]"));
    let ((_e2, nested), (_e3, arr_r)) =
        (typed("[Array<[R, S]>, Array<R>]"), typed("Array<R>"));
    let ((_e4, rec_u), (_e5, rec_t)) = (typed("U"), typed("T"));
    let (_e6, distinct) = typed("[R, {a: string}]");
    assert_eq!(key(&[r.clone()]), key(&[rs]));
    assert_eq!(key(&[nested]), key(&[arr_r]));
    assert_eq!(key(&[rec_u]), key(&[rec_t]));
    assert_ne!(key(&[r]), key(&[distinct]));
}

#[test]
fn function_types_key_structurally() {
    let defs = [
        ("R", "{a: i64}"),
        ("S", "{a: i64}"),
        ("F", "fn(x: F) -> i64"),
        ("G", "fn(y: G) -> i64"),
    ];
    let typed = |t| Env::typed_at_root(&defs, t).unwrap();
    let eq = |a, b| {
        let ((_ea, a), (_eb, b)) = (typed(a), typed(b));
        assert_eq!(key(&[a]), key(&[b]));
    };
    let ne = |a, b| {
        let ((_ea, a), (_eb, b)) = (typed(a), typed(b));
        assert_ne!(key(&[a]), key(&[b]));
    };
    eq("fn(x: i64) -> i64", "fn(y: i64) -> i64");
    eq("fn(x: R) -> S", "fn(y: S) -> R");
    eq("fn(x: i64) -> i64 throws R", "fn(y: i64) -> i64 throws S");
    eq("fn(#a: R, #b: S) -> i64", "fn(#b: R, #a: S) -> i64");
    eq("fn(?#a: R) -> i64", "fn(?#a: S) -> i64");
    eq("fn(x: i64, @args: R) -> i64", "fn(y: i64, @args: S) -> i64");
    eq("F", "G");
    ne("fn(#a: i64) -> i64", "fn(#b: i64) -> i64");
    ne("fn(#a: i64) -> i64", "fn(?#a: i64) -> i64");
    ne("fn(x: i64) -> i64", "fn(#a: i64) -> i64");
    ne("fn(x: i64, @args: i64) -> i64", "fn(x: i64, y: i64) -> i64");
    ne("fn(x: i64) -> i64", "fn(x: i64) -> i64 throws string");
}
