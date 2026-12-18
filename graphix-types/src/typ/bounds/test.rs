use super::{Solving, Use, decided, select};
use crate::{
    LambdaId,
    env::Env,
    typ::{
        Bound, TVar, Type,
        cast::tests::{parsed, typed},
        tvar::{AtLevel, Level},
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;

/// A variable of the top level.
fn var(name: &str) -> (TVar, Type) {
    let _at = AtLevel::enter(Level::TOP);
    let tv = TVar::empty_named(ArcStr::from(name));
    (tv.clone(), Type::TVar(tv))
}

/// A variable of a definition nested `depth` deep.
fn var_at(name: &str, depth: u32) -> (TVar, Type) {
    let _at = AtLevel::enter(Level::Def { depth, owner: LambdaId::new() });
    let tv = TVar::empty_named(ArcStr::from(name));
    (tv.clone(), Type::TVar(tv))
}

/// `t` written at the root of `env`, each variable it names standing
/// for the type `vars` gives it.
fn over(env: &Env, t: &str, vars: &[(&str, &Type)]) -> Type {
    let known = vars.iter().map(|(n, t)| (ArcStr::from(*n), (*t).clone()));
    parsed(env, t).replace_tvars(&AHashMap::from_iter(known))
}

fn shown(ts: &[Type]) -> Vec<String> {
    ts.iter().map(|t| t.to_string()).collect()
}

#[test]
fn decided_types_are_related_as_they_are() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let t = |t: &str| parsed(&env, t);
    assert!(s.constrain(&env, &t("i64"), &t("[i64, string]")).is_ok());
    assert!(!s.attempt(&env, &t("string"), &t("i64")));
    assert!(s.constrain(&env, &t("Array<i64>"), &t("Array<[i64, null]>")).is_ok());
}

#[test]
fn a_lower_bound_meets_a_later_upper_bound() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (a, ta) = var("a");
    assert!(s.constrain(&env, &parsed(&env, "Array<i64>"), &ta).is_ok());
    assert!(s.constrain(&env, &ta, &parsed(&env, "Array<[i64, string]>")).is_ok());
    assert!(!s.attempt(&env, &ta, &parsed(&env, "Array<string>")));
    assert!(!a.is_bound());
    assert_eq!(shown(&a.cell_lower()), ["Array<i64>"]);
}

#[test]
fn an_upper_bound_meets_a_later_lower_bound() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (_, ta) = var("a");
    assert!(s.constrain(&env, &ta, &parsed(&env, "i64")).is_ok());
    assert!(!s.attempt(&env, &parsed(&env, "string"), &ta));
    assert!(s.constrain(&env, &parsed(&env, "i64"), &ta).is_ok());
}

#[test]
fn a_bound_passes_along_an_edge_between_two_variables() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((_, ta), (b, tb)) = (var("a"), var("b"));
    assert!(s.constrain(&env, &parsed(&env, "i64"), &ta).is_ok());
    assert!(s.constrain(&env, &ta, &tb).is_ok());
    assert!(shown(&b.cell_lower()).contains(&"i64".to_string()));
    assert!(!s.attempt(&env, &tb, &parsed(&env, "string")));
    assert!(b.cell_above().is_empty());
    assert!(s.constrain(&env, &tb, &parsed(&env, "[i64, null]")).is_ok());
    // what arrives later passes too
    assert!(!s.attempt(&env, &parsed(&env, "string"), &ta));
    assert!(s.constrain(&env, &parsed(&env, "null"), &ta).is_ok());
}

#[test]
fn a_function_takes_its_parameters_the_other_way() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (a, ta) = var("a");
    let f = over(&env, "fn(x: 'a) -> 'a", &[("a", &ta)]);
    let g = parsed(&env, "fn(x: i64) -> [i64, string]");
    assert!(s.constrain(&env, &f, &g).is_ok());
    assert_eq!(shown(&a.cell_lower()), ["i64"]);
    assert_eq!(shown(&a.cell_above()), ["[i64, string]"]);
    let h = parsed(&env, "fn(x: string) -> string");
    assert!(!s.attempt(&env, &f, &h));
}

#[test]
fn a_recursive_typedef_is_unfolded_to_its_variable() {
    let (env, _) = typed(&[("L<'a>", "[`C('a, L<'a>), `N]")], "null");
    let mut s = Solving::default();
    let (x, tx) = var("x");
    let list = over(&env, "L<'x>", &[("x", &tx)]);
    assert!(s.constrain(&env, &parsed(&env, "`C(i64, `C(i64, `N))"), &list).is_ok());
    assert_eq!(shown(&x.cell_lower()), ["i64"]);
    assert!(!s.attempt(&env, &tx, &parsed(&env, "string")));
    // and a list of the variable is a list of what holds it
    assert!(s.constrain(&env, &list, &parsed(&env, "L<[i64, null]>")).is_ok());
}

#[test]
fn a_writable_reference_holds_one_type() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (a, ta) = var("a");
    let r = over(&env, "&mut 'a", &[("a", &ta)]);
    assert!(s.constrain(&env, &r, &parsed(&env, "&mut i64")).is_ok());
    assert_eq!(shown(&a.cell_lower()), ["i64"]);
    assert_eq!(shown(&a.cell_above()), ["i64"]);
    let (_, tb) = var("b");
    let shared = over(&env, "&'b", &[("b", &tb)]);
    assert!(s.constrain(&env, &shared, &parsed(&env, "&[i64, string]")).is_ok());
    assert!(s.constrain(&env, &parsed(&env, "&i64"), &shared).is_ok());
}

#[test]
fn a_deeper_type_is_copied_out_to_the_cell_it_reaches() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((y, ty), (x, tx)) = (var("y"), var_at("x", 1));
    // an inner variable flows out: the outer cell holds a twin of it,
    // never the inner cell
    assert!(s.constrain(&env, &over(&env, "Array<'x>", &[("x", &tx)]), &ty).is_ok());
    let [Type::Array(elem)] = &y.cell_lower()[..] else { panic!() };
    let Type::TVar(twin) = &**elem else { panic!() };
    assert!(!twin.same_cell(&x));
    assert_eq!(twin.level().depth(), 0);
    // and what flows into the inner one reaches the twin
    assert!(s.constrain(&env, &parsed(&env, "i64"), &tx).is_ok());
    assert_eq!(shown(&twin.cell_lower()), ["i64"]);
    assert!(!s.attempt(&env, &ty, &parsed(&env, "Array<string>")));
    assert!(s.constrain(&env, &ty, &parsed(&env, "Array<[i64, null]>")).is_ok());
}

#[test]
fn a_declared_variable_is_its_bounds_and_takes_none() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (a, ta) = var_at("a", 1);
    a.cell().write().above.push_declared(parsed(&env, "[i64, null]"));
    let _gate = a.open_rigid();
    assert!(s.constrain(&env, &ta, &parsed(&env, "[i64, string, null]")).is_ok());
    assert!(!s.attempt(&env, &ta, &parsed(&env, "i64")));
    assert!(!s.attempt(&env, &parsed(&env, "i64"), &ta));
    assert!(a.cell_lower().is_empty());
    // its own values may flow out to an outer cell; a value from
    // outside may not be taken for one of its
    let (y, ty) = var("y");
    assert!(s.constrain(&env, &ta, &ty).is_ok());
    assert!(
        !y.cell_lower().iter().any(|l| matches!(l, Type::TVar(v) if v.same_cell(&a)))
    );
    let (_, tz) = var("z");
    assert!(s.constrain(&env, &tz, &ta).is_err());
}

#[test]
fn a_union_with_one_open_member_gives_it_what_the_others_do_not_take() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (a, ta) = var("a");
    let opt = over(&env, "['a, null]", &[("a", &ta)]);
    assert!(s.constrain(&env, &parsed(&env, "null"), &opt).is_ok());
    assert!(a.cell_lower().is_empty());
    assert!(s.constrain(&env, &parsed(&env, "[i64, null]"), &opt).is_ok());
    assert_eq!(shown(&a.cell_lower()), ["i64"]);
}

#[test]
fn what_one_cell_passes_to_an_open_member_arrives_as_one_feeder() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((_, te), (a, ta)) = (var("e"), var("a"));
    assert!(s.constrain(&env, &parsed(&env, "i64"), &te).is_ok());
    assert!(s.constrain(&env, &parsed(&env, "Array<i64>"), &te).is_ok());
    let opt = over(&env, "['a, null]", &[("a", &ta)]);
    assert!(s.constrain(&env, &te, &opt).is_ok());
    assert_eq!(a.cell_lower().len(), 2);
}

#[test]
fn a_choice_between_two_members_is_held() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((a, ta), (_, tx)) = (var("a"), var("x"));
    let both = over(&env, "[Array<'a>, Array<string>]", &[("a", &ta)]);
    let one = over(&env, "Array<'x>", &[("x", &tx)]);
    assert!(s.constrain(&env, &one, &both).is_ok());
    assert!(a.cell_lower().is_empty());
    assert_eq!(s.held.len(), 1);
    // a failed try takes back what it held
    assert!(!s.attempt(
        &env,
        &over(&env, "(Array<'x>, i64)", &[("x", &tx)]),
        &over(&env, "([Array<'a>, Array<string>], string)", &[("a", &ta)])
    ));
    assert_eq!(s.held.len(), 1);
}

fn fixed(v: &TVar) -> String {
    v.binding().map(|t| t.to_string()).unwrap_or_else(|| "open".into())
}

#[test]
fn a_cell_is_fixed_to_what_flows_into_it() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((join, tj), (one, to)) = (var("j"), var("o"));
    for t in ["i64", "string"] {
        assert!(s.constrain(&env, &parsed(&env, t), &tj).is_ok())
    }
    // one of the values a cell of one type takes may hold the others
    for t in ["i64", "[i64, null]"] {
        assert!(s.constrain(&env, &parsed(&env, t), &to).is_ok())
    }
    assert!(s.finish(&env).is_ok());
    assert_eq!(fixed(&join), "[i64, string]");
    assert_eq!(fixed(&one), "[i64, null]");
}

#[test]
fn a_cell_holds_the_union_of_what_flows_into_it() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (t, tt) = var("t");
    for t in ["i64", "string"] {
        assert!(s.constrain(&env, &parsed(&env, t), &tt).is_ok())
    }
    assert!(s.finish(&env).is_ok());
    assert_eq!(fixed(&t), "[i64, string]");
    // through another cell too
    let mut s = Solving::default();
    let ((_, te), (p, tp)) = (var("e"), var("p"));
    for t in ["i64", "string"] {
        assert!(s.constrain(&env, &parsed(&env, t), &te).is_ok())
    }
    assert!(s.constrain(&env, &te, &tp).is_ok());
    assert!(s.finish(&env).is_ok());
    assert_eq!(fixed(&p), "[i64, string]");
}

#[test]
fn a_cell_nothing_flows_into_is_what_its_uses_demand() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((a, ta), (b, tb), (c, _), (d, td)) = (var("a"), var("b"), var("c"), var("d"));
    s.declare(&a, Type::Bound(Bound::Concrete));
    s.declare(&b, Type::Bound(Bound::Concrete));
    assert!(s.constrain(&env, &ta, &parsed(&env, "[i64, string]")).is_ok());
    assert!(s.constrain(&env, &ta, &parsed(&env, "[i64, null]")).is_ok());
    assert!(s.constrain(&env, &tb, &parsed(&env, "Array<i64>")).is_ok());
    assert!(s.constrain(&env, &td, &parsed(&env, "Array<i64>")).is_ok());
    s.track(&c);
    assert!(s.finish(&env).is_ok());
    assert_eq!(fixed(&a), "i64");
    assert_eq!(fixed(&b), "Array<i64>");
    assert_eq!(fixed(&c), "_");
    assert_eq!(fixed(&d), "_");
}

#[test]
fn each_use_of_a_scheme_has_cells_of_its_own() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let mark = s.mark();
    let (a, ta) = var_at("a", 1);
    s.track(&a);
    let id = over(&env, "fn(x: 'a) -> 'a", &[("a", &ta)]);
    assert!(s.generalize(&env, &id, 0, mark).is_ok());
    assert!(!a.is_bound());
    let ((r0, t0), (r1, t1)) = (var("r"), var("r"));
    for (arg, out) in [("i64", &t0), ("string", &t1)] {
        let call = over(&env, &format!("fn(x: {arg}) -> 'r"), &[("r", out)]);
        let f = s.instantiate(&id, 0, Level::TOP);
        assert!(s.constrain(&env, &f, &call).is_ok())
    }
    assert!(s.finish(&env).is_ok());
    assert_eq!((fixed(&r0), fixed(&r1)), ("i64".into(), "string".into()));
    assert!(!a.is_bound());
}

#[test]
fn what_a_definition_leaves_undecided_its_instance_decides() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let mark = s.mark();
    let ((a, ta), (x, tx)) = (var_at("a", 1), var_at("x", 1));
    // an operand of arithmetic in the definition takes its parameter
    // and an i64: it is one numeric type in each instance
    s.track(&a);
    s.declare(&x, Type::Bound(crate::typ::Bound::Singleton));
    assert!(s.constrain(&env, &ta, &tx).is_ok());
    assert!(s.constrain(&env, &parsed(&env, "i64"), &tx).is_ok());
    let f = over(&env, "fn(p: 'a) -> i64", &[("a", &ta)]);
    assert!(s.generalize(&env, &f, 0, mark).is_ok());
    assert!(!x.is_bound());
    let ok = s.instantiate(&f, 0, Level::TOP);
    assert!(s.constrain(&env, &ok, &parsed(&env, "fn(p: i64) -> i64")).is_ok());
    assert!(s.finish(&env).is_ok());
    let no = s.instantiate(&f, 0, Level::TOP);
    assert!(s.constrain(&env, &no, &parsed(&env, "fn(p: f64) -> i64")).is_ok());
    assert!(s.finish(&env).is_err());
}

#[test]
fn a_held_choice_is_made_when_its_type_is_decided() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((a, ta), (x, tx)) = (var("a"), var("x"));
    let both = over(&env, "[Array<'a>, Array<string>]", &[("a", &ta)]);
    let one = over(&env, "Array<'x>", &[("x", &tx)]);
    assert!(s.constrain(&env, &one, &both).is_ok());
    assert!(s.constrain(&env, &parsed(&env, "i64"), &tx).is_ok());
    assert!(s.finish(&env).is_ok());
    assert_eq!((fixed(&x), fixed(&a)), ("i64".into(), "i64".into()));
}

#[test]
fn a_use_meets_each_value_as_it_arrives() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((_, tv), (out, to)) = (var("v"), var("out"));
    let read =
        super::Use::Field { field: ArcStr::from("a"), out: to.clone(), write: false };
    assert!(s.watch(&env, &tv, read).is_ok());
    assert!(s.constrain(&env, &parsed(&env, "{a: i64, b: string}"), &tv).is_ok());
    assert_eq!(shown(&out.cell_lower()), ["i64"]);
    assert!(!s.attempt(&env, &parsed(&env, "{b: string}"), &tv));
    // a call, of a cell that turns out to be a function
    let ((_, tf), (r, tr)) = (var("f"), var("r"));
    let args = [(None, parsed(&env, "i64"))];
    let (_, raised) = var("raised");
    let call =
        super::Use::Call { args: args.into_iter().collect(), out: tr, throws: raised };
    assert!(s.watch(&env, &tf, call).is_ok());
    assert!(s.constrain(&env, &parsed(&env, "fn(x: i64) -> string"), &tf).is_ok());
    assert_eq!(shown(&r.cell_lower()), ["string"]);
    assert!(!s.attempt(&env, &parsed(&env, "fn(x: string) -> string"), &tf));
}

#[test]
fn a_use_nothing_reaches_is_each_instances() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let mark = s.mark();
    let ((p, tp), (o, to)) = (var_at("p", 1), var_at("o", 1));
    s.track(&p);
    s.track(&o);
    let (field, from) = (ArcStr::from("a"), to.clone());
    let read = super::Use::Field { field, out: from, write: false };
    assert!(s.watch(&env, &tp, read).is_ok());
    let f = over(&env, "fn(p: 'p) -> 'o", &[("p", &tp), ("o", &to)]);
    assert!(s.generalize(&env, &f, 0, mark).is_ok());
    let ok = s.instantiate(&f, 0, Level::TOP);
    let has = parsed(&env, "fn(p: {a: i64}) -> i64");
    assert!(s.constrain(&env, &ok, &has).is_ok() && s.finish(&env).is_ok());
    let no = s.instantiate(&f, 0, Level::TOP);
    let lacks = parsed(&env, "fn(p: {b: i64}) -> i64");
    assert!(s.constrain(&env, &no, &lacks).is_err() || s.finish(&env).is_err());
}

#[test]
fn a_select_gives_each_arm_what_its_pattern_admits() {
    use super::{Arm, Pat, Use};
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((n, tn), (r, tr)) = (var("n"), var("r"));
    let arms = vec![
        Arm {
            pat: Pat::Test(parsed(&env, "i64"), Box::new(Pat::Any(Some(n.clone())))),
            guarded: false,
        },
        Arm { pat: Pat::Any(Some(r.clone())), guarded: false },
    ];
    let id = s.select(arms, ArcStr::from("here"));
    let scrutinee = parsed(&env, "[i64, string, null]");
    assert!(s.watch(&env, &scrutinee, Use::Select(id)).is_ok());
    assert_eq!(shown(&n.cell_lower()), ["i64"]);
    assert_eq!(shown(&r.cell_lower()), ["[null, string]"]);
    assert!(s.finish(&env).is_ok());
    let _ = (tn, tr);
}

#[test]
fn a_select_must_take_every_value_and_have_no_dead_arm() {
    use super::{Arm, Pat, Use};
    let (env, _) = typed(&[], "null");
    let test = |t: &str| Arm {
        pat: Pat::Test(parsed(&env, t), Box::new(Pat::Any(None))),
        guarded: false,
    };
    let mut s = Solving::default();
    let id = s.select(vec![test("i64")], ArcStr::from("here"));
    let scrutinee = parsed(&env, "[i64, string]");
    assert!(s.watch(&env, &scrutinee, Use::Select(id)).is_err());
    let mut s = Solving::default();
    let id = s.select(vec![test("i64"), test("string")], ArcStr::from("here"));
    assert!(s.watch(&env, &parsed(&env, "i64"), Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_err());
    // a test admits what the run time cannot tell from it
    let mut s = Solving::default();
    let (v, _) = var("v");
    let arm = Arm {
        pat: Pat::Test(parsed(&env, "&i64"), Box::new(Pat::Any(Some(v.clone())))),
        guarded: false,
    };
    let id = s.select(vec![arm], ArcStr::from("here"));
    let scrutinee = parsed(&env, "[&i64, &string]");
    assert!(s.watch(&env, &scrutinee, Use::Select(id)).is_ok());
    assert_eq!(shown(&v.cell_lower()), ["&[i64, string]"]);
}

#[test]
fn arithmetic_over_one_declared_variable() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((a, ta), (sum, ts)) = (var_at("a", 1), var_at("s", 1));
    s.declare(&a, parsed(&env, "[i64, f64]"));
    let _gate = a.open_rigid();
    assert!(s.constrain(&env, &ta, &ts).is_ok());
    assert!(s.constrain(&env, &ts, &ta).is_ok());
    s.constrain(&env, &ts, &parsed(&env, "[i64, f64]")).unwrap();
    let _ = sum;
}

#[test]
fn unmade_cell_stays_bottom_while_checking_transitive_ordered_bound() {
    let (env, _) = typed(&[], "null");
    // x <= join <= Ordered, x <= ret <= [i64, fn(y: i64) -> i64] => accepted, x = _
    let mut s = Solving::default();
    let ((x, tx), (join, tj), (ret, tr)) = (var("x"), var("join"), var("ret"));
    s.track(&x);
    s.track(&join);
    s.track(&ret);
    s.declare(&join, Type::Bound(Bound::Ordered));
    s.constrain(&env, &tx, &tj).unwrap();
    s.constrain(&env, &tx, &tr).unwrap();
    s.constrain(&env, &tr, &parsed(&env, "[i64, fn(y: i64) -> i64]")).unwrap();
    s.finish(&env).unwrap();
    assert_eq!(fixed(&x), "_");

    // When no member satisfies the transitive predicate on a non-copied
    // unmade cell, fixing must still refuse the contradictory demand.
    let mut s = Solving::default();
    let ((x, tx), (join, tj), (ret, tr)) = (var("x"), var("join"), var("ret"));
    s.track(&x);
    s.track(&join);
    s.track(&ret);
    s.declare(&join, Type::Bound(Bound::Ordered));
    s.constrain(&env, &tx, &tj).unwrap();
    s.constrain(&env, &tx, &tr).unwrap();
    s.constrain(&env, &tr, &parsed(&env, "fn(y: i64) -> i64")).unwrap();
    assert!(s.finish(&env).is_err());
}

#[test]
fn copied_unmade_cell_falls_back_to_bottom_on_whole_union_discernible_collision() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let mark = s.mark();
    let ((x, tx), (join, tj), (ret, tr)) =
        (var_at("x", 1), var_at("join", 1), var_at("ret", 1));
    s.track(&x);
    s.track(&join);
    s.track(&ret);
    s.declare(&join, Type::Bound(Bound::Discernible));
    s.constrain(&env, &tx, &tj).unwrap();
    s.constrain(&env, &tx, &tr).unwrap();
    let f = over(&env, "fn(x: 'x) -> 'r", &[("x", &tx), ("r", &tr)]);
    s.generalize(&env, &f, 0, mark).unwrap();
    let at = parsed(&env, "fn(x: _) -> [fn(i64) -> i64, fn(string) -> string]");
    let copies = super::instance(&env, &f, &at, &[]).unwrap();
    let x_copy = copies.get(&x.cell_addr()).expect("copied x");
    assert_eq!(fixed(x_copy), "_");
}

#[test]
fn made_cell_does_not_drop_non_data_union_members() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (x, tx) = var("x");
    s.track(&x);
    s.declare(&x, Type::Bound(Bound::Concrete));
    s.declare(&x, Type::Bound(Bound::Data));
    s.constrain(&env, &tx, &parsed(&env, "[i64, fn(y: i64) -> i64]")).unwrap();
    assert!(s.finish(&env).is_err());
}

#[test]
fn bottom_bound_feeder_stays_undecided_and_settled_keeps_demanded_binding() {
    let (env, _) = typed(&[], "null");
    let mut outer = Solving::default();
    let (d, td) = var("d");
    outer.track(&d);
    outer.declare(&d, Type::Bound(Bound::Singleton));
    let mark = outer.mark();
    let ((join, tj), (a, ta)) = (var_at("join", 1), var_at("a", 1));
    outer.track(&join);
    outer.track(&a);
    outer.declare(&a, Type::Bound(Bound::Concrete));
    // `d <= a` is recorded while `d` is still open; `join` is reached first
    // from `f`, so `instance` creates `join`'s copy before `a`'s copy.
    outer.constrain(&env, &td, &ta).unwrap();
    outer.constrain(&env, &ta, &parsed(&env, "[i64, f64]")).unwrap();
    outer.constrain(&env, &ta, &tj).unwrap();
    outer.constrain(&env, &parsed(&env, "string"), &tj).unwrap();
    let f = over(&env, "fn() -> Array<'j>", &[("j", &tj)]);
    outer.generalize(&env, &f, 0, mark).unwrap();
    outer.finish(&env).unwrap();
    assert_eq!(fixed(&d), "_");
    assert!(!decided(&a));

    let at = parsed(&env, "fn() -> Array<[i64, f64, string]>");
    let copies = super::instance(&env, &f, &at, &[]).unwrap();
    let a_copy = copies.get(&a.cell_addr()).expect("copied a");
    let join_copy = copies.get(&join.cell_addr()).expect("copied join");
    assert_eq!(fixed(a_copy), "[i64, f64]");
    assert_eq!(fixed(join_copy), "[i64, f64, string]");
}

#[test]
fn unread_routed_downstream_keeps_upstream_cell_at_bottom() {
    use select::{Arm, Pat};
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let ((tmp, ttmp), (x, tx)) = (var("tmp"), var("x"));
    s.track(&tmp);
    s.track(&x);
    let arms = vec![
        Arm {
            pat: Pat::Test(parsed(&env, "i64"), Box::new(Pat::Any(None))),
            guarded: false,
        },
        Arm { pat: Pat::Any(None), guarded: false },
    ];
    let id = s.select(arms, ArcStr::from("here"));
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    s.constrain(&env, &ttmp, &tx).unwrap();
    s.constrain(&env, &tx, &parsed(&env, "fn(i64) -> _")).unwrap();
    s.finish(&env).unwrap();
    assert_eq!(fixed(&tmp), "_");
    assert_eq!(fixed(&x), "_");
}

#[test]
fn waiting_select_pattern_bindings_quantify_for_each_instance() {
    use select::{Arm, Pat};
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let mark = s.mark();
    let ((p, tp), (r, tr), (out, tout)) =
        (var_at("p", 1), var_at("r", 1), var_at("out", 1));
    s.track(&p);
    s.track(&r);
    s.track(&out);
    let id = s.select(
        vec![
            Arm {
                pat: Pat::Tuple(
                    None,
                    vec![
                        Pat::Any(Some(r.clone())),
                        Pat::LitVal(parsed(&env, "i64"), netidx_value::Value::I64(1)),
                    ],
                ),
                guarded: false,
            },
            Arm { pat: Pat::Any(None), guarded: false },
        ],
        ArcStr::from("here"),
    );
    let pair = Type::Tuple(crate::GcSlice::from_iter([tp.clone(), parsed(&env, "i64")]));
    s.watch(&env, &pair, Use::Select(id)).unwrap();
    s.constrain(&env, &tr, &tout).unwrap();
    let f = over(&env, "fn(p: 'p) -> 'out", &[("p", &tp), ("out", &tout)]);
    s.generalize(&env, &f, 0, mark).unwrap();
    assert!(super::quantified(&r));
    assert!(r.level().is_generic());

    let ((r0, t0), (r1, t1)) = (var("r0"), var("r1"));
    for (arg, ret) in [("i64", &t0), ("string", &t1)] {
        let call = over(&env, &format!("fn(p: {arg}) -> 'ret"), &[("ret", ret)]);
        let inst = s.instantiate(&f, 0, Level::TOP);
        s.constrain(&env, &inst, &call).unwrap();
    }
    s.finish(&env).unwrap();
    assert_eq!(fixed(&r0), "i64");
    assert_eq!(fixed(&r1), "string");
    assert!(!r.is_bound());
}

#[test]
fn absorb_shifts_select_and_routed_uses_across_cells_chains_and_kept() {
    use super::{Chained, Kept, known_mut, uses};
    use select::{Arm, Pat};
    let (env, _) = typed(&[], "null");
    let mut outer = Solving::default();
    let outer_id = outer
        .select(vec![Arm { pat: Pat::Any(None), guarded: false }], ArcStr::from("outer"));
    assert_eq!(outer_id, 0);

    let (kept_cell, _) = var("kept_cell");
    let mut task = Solving::default();
    let task_id = task
        .select(vec![Arm { pat: Pat::Any(None), guarded: false }], ArcStr::from("task"));
    assert_eq!(task_id, 0);
    let tmpl = task.selects[task_id].template.clone();

    let (own_cell, _) = var("own_cell");
    task.track(&own_cell);
    known_mut(&own_cell, |k| {
        k.uses.push((Use::Routed(task_id, tmpl.clone()), false, None));
        k.uses.push((Use::Routed(usize::MAX, tmpl.clone()), false, None));
    });
    task.chains.push((Chained::Read(Use::Select(task_id), parsed(&env, "i64")), None));
    task.kept.push((
        kept_cell.clone(),
        Kept::Use(Use::Routed(task_id, tmpl.clone()), false, None),
    ));

    outer.absorb(task);
    let own_ids: Vec<usize> = uses(&own_cell)
        .into_iter()
        .filter_map(|(u, _, _)| match u {
            Use::Routed(id, _) => Some(id),
            _ => None,
        })
        .collect();
    assert_eq!(own_ids, vec![1, usize::MAX]);
    let kept_ids: Vec<usize> = uses(&kept_cell)
        .into_iter()
        .filter_map(|(u, _, _)| match u {
            Use::Routed(id, _) => Some(id),
            _ => None,
        })
        .collect();
    assert_eq!(kept_ids, vec![1]);
    assert!(matches!(&outer.chains[0].0, Chained::Read(Use::Select(1), _)));
}

#[test]
fn extrude_respects_polarity_across_mut_ref_abstract_app_and_typedef_variance() {
    let (env, _) = typed(
        &[
            ("Consumer<'a>", "fn('a) -> i64"),
            ("MutBox<'a>", "&mut 'a"),
            ("Maybe<'a>", "['a, null]"),
            ("Mixed<'a>", "['a, fn('a) -> i64]"),
        ],
        "null",
    );
    // Rigid 'a escaping through &mut 'a, Consumer<'a>, MutBox<'a>, Mixed<'a>, or App is refused.
    for ty in ["&mut 'a", "Consumer<'a>", "MutBox<'a>", "Mixed<'a>"] {
        let mut s = Solving::default();
        let (outer, t_outer) = var("outer");
        let (a, ta) = var_at("a", 1);
        let _gate = a.open_rigid();
        let t = over(&env, ty, &[("a", &ta)]);
        let err = s.constrain(&env, &t, &t_outer);
        assert!(err.is_err(), "{ty} with rigid 'a must not escape to depth 0");
        let _ = outer;
    }
    // Abstract<&mut 'a> and App<'c, 'a> with rigid 'a must not escape.
    {
        let mut s = Solving::default();
        let (_, t_outer) = var("outer");
        let (a, ta) = var_at("a", 1);
        let _gate = a.open_rigid();
        let abs = Type::Abstract {
            id: crate::typ::AbstractId::of(&crate::expr::ModPath::root(), "Box"),
            params: crate::GcSlice::from_iter([ta.clone()]),
        };
        assert!(s.constrain(&env, &abs, &t_outer).is_err());
        let (c, tc) = var_at("c", 1);
        let _cgate = c.open_rigid();
        let app = Type::App(crate::Gc::new(tc), crate::Gc::new(ta));
        assert!(s.constrain(&env, &app, &t_outer).is_err());
    }
    // Covariant walked typedef Maybe<'a> still extrudes covariantly (no false refusal).
    {
        let mut s = Solving::default();
        let (_, t_outer) = var("outer");
        let (a, ta) = var_at("a", 1);
        let _gate = a.open_rigid();
        let t = over(&env, "Maybe<'a>", &[("a", &ta)]);
        assert!(s.constrain(&env, &t, &t_outer).is_ok());
    }
}

#[test]
fn fix_in_terminates_on_quantified_cells() {
    use super::known_mut;
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (q, tq) = var("q");
    known_mut(&q, |k| k.quantified = true);
    q.generalize();
    s.fix_in(&env, &tq).unwrap();
    assert!(!q.is_bound());
}

#[test]
fn below_union_and_set_below_set_match_primitive_map() {
    use netidx_value::Typ;
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let map_prim = Type::Primitive(Typ::Map.into());
    let map_concrete = parsed(&env, "Map<string, bool>");
    let i64_ty = parsed(&env, "i64");
    let (b, tb) = var("b");
    s.track(&b);
    let lhs =
        Type::Set(crate::GcSlice::from_iter([map_concrete.clone(), i64_ty.clone()]));
    let rhs = Type::Set(crate::GcSlice::from_iter([map_prim.clone(), tb.clone()]));
    s.constrain(&env, &lhs, &rhs).unwrap();
    s.constrain(
        &env,
        &map_concrete,
        &Type::Set(crate::GcSlice::from_iter([map_prim, i64_ty.clone()])),
    )
    .unwrap();
    s.finish(&env).unwrap();
    assert_eq!(fixed(&b), "i64");
}

#[test]
fn labeled_call_on_open_cell_respects_function_subtyping_against_upper_bound() {
    let (env, _) = typed(&[], "null");
    let make_call = |d_ty: &str, pos_ty: &str| {
        let (r, tr) = var("r");
        let (_, te) = var("e");
        let u = Use::Call {
            args: smallvec::smallvec![
                (Some(ArcStr::from("d")), parsed(&env, d_ty)),
                (None, parsed(&env, pos_ty)),
            ],
            out: tr,
            throws: te,
        };
        (r, u)
    };

    // Upper bound before labeled call, and labeled call before upper bound.
    for upper_first in [true, false] {
        let mut s = Solving::default();
        let (_, tg) = var("g");
        let (r1, tr1) = var("r1");
        let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
        let (r2, call) = make_call("i64", "i64");
        if upper_first {
            s.constrain(&env, &tg, &upper).unwrap();
            s.watch(&env, &tg, call).unwrap();
        } else {
            s.watch(&env, &tg, call).unwrap();
            s.constrain(&env, &tg, &upper).unwrap();
        }
        s.constrain(&env, &parsed(&env, "fn(?#d: i64 = i64, x: i64) -> i64"), &tg)
            .unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&r1), "i64");
        assert_eq!(fixed(&r2), "i64");
    }

    // Contravariant parameter widening is permitted on subtype arrival.
    {
        let mut s = Solving::default();
        let (_, tg) = var("g");
        let (r1, tr1) = var("r1");
        let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
        let (r2, call) = make_call("i64", "string");
        s.constrain(&env, &tg, &upper).unwrap();
        s.watch(&env, &tg, call).unwrap();
        s.constrain(
            &env,
            &parsed(&env, "fn(?#d: i64 = i64, x: [i64, string]) -> i64"),
            &tg,
        )
        .unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&r1), "i64");
        assert_eq!(fixed(&r2), "i64");
    }

    // Plain fn, wrong label type, and required label must all be refused on arrival.
    for bad in [
        "fn(x: i64) -> i64",
        "fn(?#d: string = string, x: i64) -> i64",
        "fn(#d: i64, x: i64) -> i64",
    ] {
        let mut s = Solving::default();
        let (_, tg) = var("g");
        let (_, tr1) = var("r1");
        let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
        let (_, call) = make_call("i64", "i64");
        s.constrain(&env, &tg, &upper).unwrap();
        s.watch(&env, &tg, call).unwrap();
        assert!(
            s.constrain(&env, &parsed(&env, bad), &tg).is_err(),
            "expected refusal for {bad}"
        );
    }

    // Positional arity conflict against upper bound is refused immediately.
    {
        let mut s = Solving::default();
        let (_, tg) = var("g");
        let (_, tr1) = var("r1");
        let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
        s.constrain(&env, &tg, &upper).unwrap();
        let (_, tr2) = var("r2");
        let (_, te2) = var("e2");
        let too_many = Use::Call {
            args: smallvec::smallvec![
                (Some(ArcStr::from("d")), parsed(&env, "i64")),
                (None, parsed(&env, "i64")),
                (None, parsed(&env, "i64")),
            ],
            out: tr2,
            throws: te2,
        };
        assert!(s.watch(&env, &tg, too_many).is_err());
    }

    // Demand-fixed Function cell checks unmet Use::Call when fixed.
    {
        let mut s = Solving::default();
        let (q, tq) = var("q");
        s.declare(&q, Type::Bound(Bound::Function));
        let (r, call) = make_call("i64", "i64");
        s.constrain(&env, &tq, &parsed(&env, "fn(#d: i64, x: i64) -> i64")).unwrap();
        s.watch(&env, &tq, call).unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&r), "i64");
    }
    {
        let mut s = Solving::default();
        let (q, tq) = var("q");
        s.declare(&q, Type::Bound(Bound::Function));
        let (_, call) = make_call("i64", "i64");
        s.constrain(&env, &tq, &parsed(&env, "fn(x: i64) -> i64")).unwrap();
        s.watch(&env, &tq, call).unwrap();
        assert!(s.finish(&env).is_err());
    }
}

#[test]
fn trying_rolls_back_met_use_made_demanded() {
    use super::{Kept, demanded, uses};
    let is_made = |v: &TVar| v.peek(|c| c.solving.as_ref().is_some_and(|k| k.made));
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (w, tw) = var("w");
    let (r, tr) = var("r");
    s.track(&w);
    s.track(&r);
    let write_use = Use::Write { value: parsed(&env, "i64") };
    s.watch(&env, &tw, write_use).unwrap();
    assert_eq!(uses(&w).len(), 1);
    assert!(!uses(&w)[0].1);
    assert!(!is_made(&w));
    assert!(!demanded(&w));

    let ok = s.trying(false, |s| {
        let _ = s.write(&w, Kept::Made);
        let _ = s.write(&w, Kept::Demanded);
        s.constrain(&env, &tw, &parsed(&env, "&mut i64"))?;
        s.watch(
            &env,
            &tw,
            Use::Field { field: ArcStr::from("foo"), out: tr.clone(), write: false },
        )?;
        assert!(uses(&w)[0].1);
        assert_eq!(uses(&w).len(), 2);
        assert!(is_made(&w));
        assert!(demanded(&w));
        anyhow::bail!("abort probe")
    });
    assert!(!ok);
    assert_eq!(uses(&w).len(), 1);
    assert!(!uses(&w)[0].1);
    assert!(!is_made(&w));
    assert!(!demanded(&w));

    // After rollback, an incompatible upper bound is still rejected by the
    // restored unmet `Use::Write`.
    assert!(s.constrain(&env, &tw, &parsed(&env, "&mut string")).is_err());
}

#[test]
fn unifies_checks_predicate_bounds_and_held_unions() {
    let (env, _) = typed(&[], "null");
    let (a, ta) = var("a");
    a.cell().write().above.push_declared(Type::Bound(Bound::Ordered));
    let lhs = over(&env, "Array<'a>", &[("a", &ta)]);
    let fn_arr = parsed(&env, "Array<fn(x: i64) -> i64>");
    let int_arr = parsed(&env, "Array<i64>");
    assert!(!super::unifies(&env, &[(&lhs, &fn_arr)]));
    assert!(super::unifies(&env, &[(&lhs, &int_arr)]));

    let (b, tb) = var("b");
    b.cell().write().above.push_declared(Type::Bound(Bound::Ordered));
    let u = over(&env, "[Array<'a>, Array<'b>]", &[("a", &ta), ("b", &tb)]);
    assert!(!super::unifies(&env, &[(&u, &fn_arr)]));
    assert!(super::unifies(&env, &[(&u, &int_arr)]));
}

#[test]
fn standing_whole_memoizes_deep_dag() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (mut prev_v, mut prev_t) = var("c0");
    s.constrain(&env, &parsed(&env, "i64"), &prev_t).unwrap();
    for i in 1..=30 {
        let (v, tv) = var(&format!("c{i}"));
        let pair =
            Type::Tuple(crate::GcSlice::from_iter([prev_t.clone(), prev_t.clone()]));
        s.constrain(&env, &pair, &tv).unwrap();
        prev_v = v;
        prev_t = tv;
    }
    let whole = super::standing_whole(&prev_t);
    assert!(matches!(whole, Type::Tuple(ref ts) if ts.len() == 2));
    let _ = prev_v;
}

#[test]
fn iterative_reach_and_extrude_handle_deep_chains() {
    let h = std::thread::Builder::new()
        .stack_size(512 * 1024)
        .spawn(|| {
            let (env, _) = typed(&[], "null");
            // Deep chain generalized (`reach_above`) and instantiated (`reach`).
            let mut s = Solving::default();
            let mark = s.mark();
            let (x, mut prev) = var_at("a0", 1);
            s.track(&x);
            for i in 1..=6000 {
                let (v, tv) = var_at(&format!("a{i}"), 1);
                s.track(&v);
                let pair =
                    Type::Tuple(crate::GcSlice::from_iter([prev, parsed(&env, "i64")]));
                s.constrain(&env, &pair, &tv).unwrap();
                prev = tv;
            }
            let f = over(&env, "fn(x: 'x) -> 'r", &[("x", &Type::TVar(x)), ("r", &prev)]);
            s.generalize(&env, &f, 0, mark).unwrap();
            let inst = s.instantiate(&f, 0, Level::TOP);
            assert!(matches!(inst, Type::Fn(_)));

            // Deep chain extruded from depth 1 to depth 0.
            let mut s2 = Solving::default();
            let (outer, t_outer) = var("outer");
            s2.track(&outer);
            let (y, mut cur) = var_at("b0", 1);
            s2.track(&y);
            for i in 1..=3000 {
                let (v, tv) = var_at(&format!("b{i}"), 1);
                s2.track(&v);
                let pair =
                    Type::Tuple(crate::GcSlice::from_iter([cur, parsed(&env, "i64")]));
                s2.constrain(&env, &pair, &tv).unwrap();
                cur = tv;
            }
            s2.constrain(&env, &cur, &t_outer).unwrap();
        })
        .unwrap();
    h.join().unwrap();
}

#[test]
fn absorb_replays_demanded_on_buffered_upper_and_use() {
    use super::{Keeps, Kept};
    for upper_before_absorb in [true, false] {
        let (env, _) = typed(&[], "null");
        let mut outer = Solving::default();
        let (x, tx) = var("x");
        outer.track(&x);
        let _ = outer.write(&x, Kept::Made);
        outer.declare(&x, Type::Bound(Bound::Concrete));
        if upper_before_absorb {
            outer.constrain(&env, &tx, &parsed(&env, "{foo: i64}")).unwrap();
        }

        // Simulate a child module task watching `x.foo` (buffered into `kept`).
        let mut task = Solving { keeps: Keeps::All, ..Solving::default() };
        let (out, tout) = var("out");
        task.track(&out);
        task.watch(
            &env,
            &tx,
            Use::Field { field: ArcStr::from("foo"), out: tout, write: false },
        )
        .unwrap();

        outer.absorb(task);
        if !upper_before_absorb {
            outer.constrain(&env, &tx, &parsed(&env, "{foo: i64}")).unwrap();
        }
        outer.finish(&env).unwrap();
        assert_eq!(fixed(&out), "i64");
    }
}

#[test]
fn defaults_on_type_app_attaches_to_ctor_cell_and_replays() {
    use crate::{
        SourcePosition,
        env::{ImplDef, Map, TraitMethodRef, TraitMethodSig},
        expr::{ModPath, Origin},
    };
    use triomphe::Arc;

    let (mut env, _) = typed(&[], "null");
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let sig_t = parsed(&env, "fn(?#d: 'a, s: self<'a>) -> 'a");
    let Type::Fn(sig_ft) = &sig_t else { panic!() };
    let def = env
        .deftrait(
            &root,
            &ArcStr::from("C"),
            &[],
            false,
            std::iter::once(TraitMethodSig {
                name: ArcStr::from("m"),
                pos: pos.clone(),
                typ: sig_ft.clone(),
                self_index: Some(1),
                requires: Arc::from_iter([]),
            }),
            None,
            pos.clone(),
            ori.clone(),
        )
        .unwrap();
    let impl_fn = parsed(&env, "fn(?#d: i64 = i64, s: Array<'a>) -> 'a");
    let m_bind =
        env.bind_variable(&root, "__impl_m", impl_fn, pos.clone(), ori.clone()).id;
    let mut methods = Map::new();
    methods.insert_cow(compact_str::CompactString::from("m"), m_bind);
    env.register_impl(Arc::new(ImplDef {
        trait_id: def.id,
        trait_anchor: def.anchor,
        target: parsed(&env, "Array<'_>"),
        params: Arc::from_iter([]),
        scope: root.clone(),
        methods,
        declared: false,
        load: None,
        pos,
        ori,
    }))
    .unwrap();

    let method = TraitMethodRef { trait_id: def.id, index: 0 };
    let c_trait = parsed(&env, "C");

    for (elem, expect_ok) in [("i64", true), ("string", false)] {
        let mut s = Solving::default();
        let mark = s.mark();
        let (c, tc) = var_at("c", 1);
        s.track(&c);
        c.cell().write().above.push_declared(c_trait.clone());
        let gate = c.open_rigid();
        let elem_t = parsed(&env, elem);
        let app = Type::App(crate::Gc::new(tc.clone()), crate::Gc::new(elem_t.clone()));
        let u = Use::Defaults {
            method,
            name: ArcStr::from("m"),
            labels: smallvec::smallvec![(ArcStr::from("d"), elem_t.clone())],
            level: c.level(),
        };
        s.watch(&env, &app, u).unwrap();
        let f = over(&env, "fn(s: 'app) -> 'r", &[("app", &app), ("r", &elem_t)]);
        s.generalize(&env, &f, 0, mark).unwrap();
        drop(gate);
        s.own(&c);
        let inst = s.instantiate(&f, 0, Level::TOP);
        let call = parsed(&env, &format!("fn(Array<{elem}>) -> {elem}"));
        let res = s.constrain(&env, &inst, &call).and_then(|()| s.finish(&env));
        assert_eq!(res.is_ok(), expect_ok, "elem={elem}, res={res:?}");
    }
}

#[test]
fn copy_frozen_keeps_copied_var_fed_by_negative_upper_edge() {
    use super::known_mut;
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let mark = s.mark();
    let (x, tx) = var_at("_x", 1);
    let (a, ta) = var_at("a", 1);
    s.track(&x);
    s.track(&a);
    // Simulate a copied declared variable `a` reached only via `x <= a`
    // (an upper bound on negative parameter `x`, with empty `a.lower`).
    known_mut(&a, |k| k.copied = true);
    x.cell().write().above.push_upper(ta.clone());
    let inner = over(&env, "fn(x: 'x) -> 'a", &[("x", &tx), ("a", &ta)]);
    let outer = over(&env, "fn(k: i64) -> 'r", &[("r", &inner)]);
    s.generalize(&env, &outer, 0, mark).unwrap();
    let inst = s.instantiate(&outer, 0, Level::TOP);
    let call = parsed(&env, "fn(k: i64) -> fn(x: string) -> string");
    s.constrain(&env, &inst, &call).unwrap();
    s.finish(&env).unwrap();
}

#[test]
fn contract_passthrough_keeps_chained_wrappers_constant_size() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    // f0 = |x| x
    let m0 = s.mark();
    let (_x0, tx0) = var_at("_x0", 1);
    let (_r0, tr0) = var_at("_r0", 1);
    s.constrain(&env, &tx0, &tr0).unwrap();
    let f0 = over(&env, "fn(x: 'a) -> 'b", &[("a", &tx0), ("b", &tr0)]);
    s.generalize(&env, &f0, 0, m0).unwrap();

    let mut prev = f0;
    for i in 1..=20 {
        let mi = s.mark();
        let (xi, txi) = var_at(&format!("_x{i}"), 1);
        let (_ri, tri) = var_at(&format!("_r{i}"), 1);
        let (_ci, tci) = var_at(&format!("_c{i}"), 1);
        let inst = s.instantiate(&prev, 0, xi.level());
        let Type::Fn(ft) = &inst else { panic!("expected fn") };
        let arg_t = ft.args[0].typ.clone();
        let ret_t = ft.rtype.clone();
        s.constrain(&env, &txi, &arg_t).unwrap();
        s.constrain(&env, &ret_t, &tci).unwrap();
        s.constrain(&env, &tci, &tri).unwrap();
        let fi = over(&env, "fn(x: 'a) -> 'b", &[("a", &txi), ("b", &tri)]);
        s.generalize(&env, &fi, 0, mi).unwrap();
        let mut reached = super::Cells::new();
        s.reach_above(&fi, 0, None, &mut reached);
        assert!(
            reached.met.len() <= 2,
            "f{i} should keep <= 2 cells, got {}",
            reached.met.len()
        );
        prev = fi;
    }
    let inst = s.instantiate(&prev, 0, Level::TOP);
    let call = parsed(&env, "fn(x: i64) -> i64");
    s.constrain(&env, &inst, &call).unwrap();
    s.finish(&env).unwrap();
}

#[test]
fn meetable_all_scales_on_deep_chain_and_catches_conflict() {
    let (env, _) = typed(&[], "null");
    // Deep chain with uniform bound `Number` checks quickly and succeeds.
    let mut s = Solving::default();
    let m0 = s.mark();
    let num = parsed(&env, "[i64, f64]");
    let vars: Vec<(TVar, Type)> =
        (0..500).map(|i| var_at(&format!("_v{i}"), 1)).collect();
    for w in vars.windows(2) {
        s.constrain(&env, &w[0].1, &w[1].1).unwrap();
        s.constrain(&env, &w[0].1, &num).unwrap();
    }
    let f = over(&env, "fn(x: 'a) -> 'b", &[("a", &vars[0].1), ("b", &vars[499].1)]);
    s.generalize(&env, &f, 0, m0).unwrap();

    // Adding a conflicting bound at the end is still refused with the exact error.
    let mut s = Solving::default();
    let m1 = s.mark();
    let vars: Vec<(TVar, Type)> = (0..50).map(|i| var_at(&format!("_c{i}"), 1)).collect();
    for w in vars.windows(2) {
        s.constrain(&env, &w[0].1, &w[1].1).unwrap();
    }
    s.constrain(&env, &vars[10].1, &parsed(&env, "i64")).unwrap();
    s.constrain(&env, &vars[40].1, &parsed(&env, "string")).unwrap();
    let g = over(&env, "fn(x: 'a) -> 'b", &[("a", &vars[0].1), ("b", &vars[49].1)]);
    let err = s.generalize(&env, &g, 0, m1).unwrap_err().to_string();
    assert!(
        err.contains("nothing can be passed for it"),
        "expected meetable refusal, got: {err}"
    );
}

#[test]
fn extrude_tracks_unconstrained_negative_twins_for_inner_scope_close() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let m_outer = s.mark();
    let (x, tx) = var_at("_x", 1);
    let (join, tjoin) = var_at("_join", 1);
    s.constrain(&env, &parsed(&env, "i64"), &tx).unwrap();

    let m_inner = s.mark();
    let (_, ta1) = var_at("a1", 2);
    let (_, ta2) = var_at("a2", 2);
    let f1 = over(&env, "fn(v: 'a) -> 'a", &[("a", &ta1)]);
    let f2 = over(&env, "fn(v: 'a) -> 'a", &[("a", &ta2)]);
    s.constrain(&env, &f1, &tx).unwrap();
    s.constrain(&env, &f2, &tx).unwrap();
    let h = parsed(&env, "fn(z: i64) -> i64");
    s.generalize(&env, &h, 1, m_inner).unwrap();

    s.constrain(&env, &tx, &tjoin).unwrap();
    s.constrain(&env, &parsed(&env, "i64"), &tjoin).unwrap();
    s.declare(&join, Type::Bound(Bound::Discernible));
    let g = parsed(&env, "fn(b: i64) -> bool");
    s.generalize(&env, &g, 0, m_outer).unwrap();
    assert!(x.is_bound());
    s.finish(&env).unwrap();
}

#[test]
fn watch_registers_use_before_applying_to_existing_lower_bounds() {
    use super::{Arm, Pat};
    let (env, _) = typed(&[], "null");

    // Re-entrant lower bound produced while applying a select to an existing
    // lower bound must be routed by that select (and rejected if uncovered).
    let mut s = Solving::default();
    let (a, ta) = var("a");
    let (x, tx) = var("x");
    s.track(&a);
    s.track(&x);
    s.constrain(&env, &parsed(&env, "Array<i64>"), &ta).unwrap();
    s.constrain(&env, &tx, &ta).unwrap();
    let id = s.select(
        vec![
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(Some(x.clone()))],
                    open: Some(None),
                },
                guarded: false,
            },
            Arm {
                pat: Pat::Elems { all: None, list: false, elems: vec![], open: None },
                guarded: false,
            },
        ],
        ArcStr::from("here"),
    );
    let err = s.watch(&env, &ta, Use::Select(id)).unwrap_err().to_string();
    assert!(err.contains("nothing matches i64"), "expected uncovered i64, got: {err}");

    // With a fallback arm, the re-entrant i64 is routed to the fallback binder.
    let mut s = Solving::default();
    let (a, ta) = var("a");
    let (x, tx) = var("x");
    let (rest, _) = var("rest");
    s.track(&a);
    s.track(&x);
    s.track(&rest);
    s.constrain(&env, &parsed(&env, "Array<i64>"), &ta).unwrap();
    s.constrain(&env, &tx, &ta).unwrap();
    let id = s.select(
        vec![
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(Some(x.clone()))],
                    open: Some(None),
                },
                guarded: false,
            },
            Arm { pat: Pat::Any(Some(rest.clone())), guarded: false },
        ],
        ArcStr::from("here"),
    );
    s.watch(&env, &ta, Use::Select(id)).unwrap();
    s.finish(&env).unwrap();
    assert_eq!(fixed(&rest), "[i64, Array<i64>]");
}

#[test]
fn free_pick_prefers_source_scc_over_earlier_downstream_consumer() {
    use super::{
        Pending,
        fix::{FreeCandidate, pick_free_source_scc},
    };
    use ahash::AHashMap;
    use smallvec::smallvec;

    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (a_in, ta_in) = var("a_in");
    let (a_out, ta_out) = var("a_out");
    let (b_out, tb_out) = var("b_out");
    let (_join, tjoin) = var("join");
    let (scrut, tscrut) = var("scrut");
    // Cycle between Strip 0 (a_in -> a_out) and Strip 1 (a_out -> b_out -> a_in),
    // feeding downstream Select 0 (b_out -> join -> scrut) whose source position
    // (line 1, col 1) precedes both strips.
    s.constrain(&env, &ta_out, &ta_in).unwrap();
    s.constrain(&env, &tb_out, &ta_in).unwrap();
    s.constrain(&env, &tb_out, &tjoin).unwrap();
    s.constrain(&env, &tjoin, &tscrut).unwrap();

    let mut outs: AHashMap<usize, smallvec::SmallVec<[(Pending, usize); 1]>> =
        AHashMap::default();
    outs.insert(a_out.cell_addr(), smallvec![(Pending::Strip, 0)]);
    outs.insert(b_out.cell_addr(), smallvec![(Pending::Strip, 1)]);

    let candidates = [
        FreeCandidate {
            kind: 1,
            pending: Pending::Select,
            idx: 0,
            pos: (1, 1),
            ins: smallvec![scrut.clone()],
        },
        FreeCandidate {
            kind: 2,
            pending: Pending::Strip,
            idx: 0,
            pos: (1, 30),
            ins: smallvec![a_in.clone()],
        },
        FreeCandidate {
            kind: 2,
            pending: Pending::Strip,
            idx: 1,
            pos: (1, 20),
            ins: smallvec![a_out.clone()],
        },
    ];
    assert_eq!(
        pick_free_source_scc(&outs, &candidates),
        Some((2, 1)),
        "must pick earliest item in the upstream source SCC, never the earlier downstream select"
    );
}

#[test]
fn multi_held_places_finite_nested_union_and_refuses_recursive_choice() {
    let (env, _) = typed(
        &[(
            "D<'a0, 'a1, 'a2>",
            "[`Y(D<'a0, 'a1, null>), Error<D<'a1, 'a0, 'a2>>, `Y(D<'a1, 'a2, 'a0>), `U(fn(x0: 'a0, x1: 'a1, x2: 'a2) -> i64)]",
        )],
        "null",
    );
    let (a, ta) = var("a");
    let (b, tb) = var("b");
    let (c, tc) = var("c");
    let (d, td) = var("d");
    let nested = over(
        &env,
        "[Array<['a, 'b]>, Array<['c, 'd]>]",
        &[("a", &ta), ("b", &tb), ("c", &tc), ("d", &td)],
    );
    let mut s = Solving::default();
    s.constrain(&env, &parsed(&env, "Array<i64>"), &nested).unwrap();
    s.finish(&env).unwrap();
    for v in [&a, &b, &c, &d] {
        assert_eq!(fixed(v), "i64");
    }

    let (_, tq1) = var("q1");
    let (_, tq2) = var("q2");
    let rec_lhs = parsed(&env, "D<Any, Any, i64>");
    let rec_rhs = over(&env, "D<'q1, 'q1, 'q2>", &[("q1", &tq1), ("q2", &tq2)]);
    let mut s = Solving::default();
    s.constrain(&env, &rec_lhs, &rec_rhs).unwrap();
    let err = s.finish(&env).unwrap_err();
    assert!(
        err.to_string().contains("`Y(D<Any, i64, Any>) could go to more than one member"),
        "expected immediate recursive union refusal without unfolding, got {err:#}"
    );
}

#[test]
fn copied_instance_select_stays_pending_while_scrutinee_is_open() {
    use super::select::{Arm, Pat};

    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    // Simulate a generalized function body whose select (`y`) was copied into a
    // top-level instance (`select_copy` sets `instance = true`), fed by a
    // type-directed cell (`td: Concrete <= i64`), and consumed downstream by a
    // second select (`v7: List<'b>`).
    let (td, ttd) = var("td");
    s.declare(&td, Type::Bound(Bound::Concrete));
    s.constrain(&env, &ttd, &parsed(&env, "i64")).unwrap();
    let (_y, ty) = var("y");
    s.constrain(&env, &Type::Bottom, &ty).unwrap();
    s.constrain(&env, &ttd, &ty).unwrap();
    let (v, tv) = var("v");
    let def_id = s.select(
        vec![Arm {
            pat: Pat::Test(parsed(&env, "i64"), Box::new(Pat::Any(Some(v.clone())))),
            guarded: false,
        }],
        ArcStr::from("inner"),
    );
    let tpl = s.selects[def_id].template.clone();
    let inner_id = s.select_copy(&tpl, &mut |_, c| c.clone());
    s.select_scrutinee(inner_id, ty.clone());
    s.watch(&env, &ty, Use::Routed(inner_id, s.selects[inner_id].template.clone()))
        .unwrap();
    assert!(
        s.select_pending(inner_id),
        "copied instance select with an open scrutinee must stay pending"
    );

    let (b, tb) = var("b");
    s.constrain(&env, &tv, &tb).unwrap();
    let list_b = over(&env, "List<'b>", &[("b", &tb)]);
    let (h0, th0) = var("h0");
    let outer_id = s.select(
        vec![
            Arm {
                pat: Pat::ElemsPrefix {
                    all: None,
                    list: true,
                    elems: vec![Pat::Any(Some(h0.clone()))],
                    tail: None,
                },
                guarded: false,
            },
            Arm {
                pat: Pat::Elems { all: None, list: true, elems: vec![], open: None },
                guarded: false,
            },
        ],
        ArcStr::from("outer"),
    );
    s.select_scrutinee(outer_id, list_b.clone());
    s.select_wait(outer_id, list_b);
    let (r, tr) = var("r");
    s.constrain(&env, &th0, &tr).unwrap();
    s.constrain(&env, &parsed(&env, "i64"), &tr).unwrap();
    // Invariant demand (`&mut i64`): fails with `_ does not contain i64` if
    // `outer_id` runs before `inner_id` and fixes `'b := _`.
    s.constrain(&env, &tr, &parsed(&env, "i64")).unwrap();
    s.constrain(&env, &parsed(&env, "i64"), &tr).unwrap();
    s.finish(&env).unwrap();
    assert_eq!(fixed(&b), "i64");
    assert_eq!(fixed(&h0), "i64");
    assert_eq!(fixed(&r), "i64");
}
