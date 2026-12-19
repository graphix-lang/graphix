use super::*;
use crate::TypArc;
use arcstr::literal;

#[test]
fn settle_input_settles_and_marks_reached_cells() {
    let env = Env::default();
    let inner = TVar::empty_named(literal!("a1"));
    inner.set_level(Level::Top);
    let leaf = TVar::empty_named(literal!("a2"));
    leaf.set_level(Level::Top);
    inner
        .write_cell(|c| c.lower.push(Type::Array(TypArc::new(Type::TVar(leaf.clone())))));

    let top = TVar::empty_named(literal!("w"));
    top.set_level(Level::Top);
    top.write_cell(|c| c.lower.push(Type::Array(TypArc::new(Type::TVar(inner.clone())))));

    let t = Type::TVar(top.clone());
    settle_input(&env, &[&t]).unwrap();

    let Some(Type::Array(ref outer)) = top.binding() else {
        panic!("expected Array binding on top cell, got {:?}", top.binding());
    };
    let Type::TVar(c1) = &**outer else {
        panic!("expected TVar in Array binding, got {outer}");
    };
    let Some(Type::Array(ref nested)) = c1.binding() else {
        panic!("expected inner cell to be settled to Array, got {:?}", c1.binding());
    };
    let Type::TVar(c2) = &**nested else {
        panic!("expected nested TVar in Array binding, got {nested}");
    };
    assert!(Type::TVar(c2.clone()).is_settled_bottom());
}

#[test]
fn witness_copies_generic_cells_leaving_scheme_open() {
    let env = Env::default();
    let gen1 = TVar::empty_named(literal!("a1"));
    gen1.set_level(Level::Generic);
    let top = TVar::empty_named(literal!("w"));
    top.set_level(Level::Top);
    top.add_cell_constraint(Type::Array(TypArc::new(Type::TVar(gen1.clone()))));

    let w = top.witness(&env).unwrap().unwrap();
    let Type::Array(ref elem) = w else {
        panic!("expected Array witness, got {w}");
    };
    let Type::TVar(copy1) = &**elem else {
        panic!("expected fresh TVar in witness, got {elem}");
    };
    assert!(!copy1.same_cell(&gen1));
    assert!(!gen1.is_bound());
}
