use super::{Asked, Left, Solving, Use, decided, select};
use crate::{
    LambdaId,
    env::Env,
    typ::{
        Bound, RigidRef, TVar, Type,
        cast::tests::{parsed, typed},
        tvar::{AtLevel, Level},
    },
};
use ahash::AHashMap;
use arcstr::{ArcStr, literal};
use smallvec::smallvec;
use triomphe::Arc;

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

/// A rigid variable of a definition nested `depth` deep.
fn rigid_at(
    name: &str,
    depth: u32,
    bounds: impl IntoIterator<Item = Type>,
) -> (RigidRef, Type) {
    let r = RigidRef::single(
        ArcStr::from(name),
        bounds,
        [],
        Level::Def { depth, owner: LambdaId::new() },
        true,
        0,
    );
    (r.clone(), Type::Rigid(r))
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
    let (a, ta) = rigid_at("a", 1, [parsed(&env, "[i64, null]")]);
    assert!(s.constrain(&env, &ta, &parsed(&env, "[i64, string, null]")).is_ok());
    assert!(!s.attempt(&env, &ta, &parsed(&env, "i64")));
    assert!(!s.attempt(&env, &parsed(&env, "i64"), &ta));
    // its own values may flow out to an outer cell; a value from
    // outside may not be taken for one of its
    let (y, ty) = var("y");
    assert!(s.constrain(&env, &ta, &ty).is_ok());
    assert!(
        !y.cell_lower().iter().any(|l| matches!(l, Type::Rigid(v) if v.same_rigid(&a)))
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
    let ((_, ta), (sum, ts)) =
        (rigid_at("a", 1, [parsed(&env, "[i64, f64]")]), var_at("s", 1));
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

    // Under B4, unmade empty cells are uniformly `⊥ <: T` and never check
    // upper bounds against one another.
    let mut s = Solving::default();
    let ((x, tx), (join, tj), (ret, tr)) = (var("x"), var("join"), var("ret"));
    s.track(&x);
    s.track(&join);
    s.track(&ret);
    s.declare(&join, Type::Bound(Bound::Ordered));
    s.constrain(&env, &tx, &tj).unwrap();
    s.constrain(&env, &tx, &tr).unwrap();
    s.constrain(&env, &tr, &parsed(&env, "fn(y: i64) -> i64")).unwrap();
    s.finish(&env).unwrap();
    assert_eq!(fixed(&x), "_");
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
    let pair = Type::Tuple(crate::TypSlice::from_iter([tp.clone(), parsed(&env, "i64")]));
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
fn absorb_shifts_select_and_routed_uses_across_cells_and_kept() {
    use super::{Kept, known_mut, uses};
    use select::{Arm, Pat};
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
        let (_, ta) = rigid_at("a", 1, []);
        let t = over(&env, ty, &[("a", &ta)]);
        let err = s.constrain(&env, &t, &t_outer);
        assert!(err.is_err(), "{ty} with rigid 'a must not escape to depth 0");
        let _ = outer;
    }
    // Abstract<&mut 'a> and App<'c, 'a> with rigid 'a must not escape.
    {
        let mut s = Solving::default();
        let (_, t_outer) = var("outer");
        let (_, ta) = rigid_at("a", 1, []);
        let abs = Type::Abstract {
            id: crate::typ::AbstractId::of(&crate::expr::ModPath::root(), "Box"),
            params: crate::TypSlice::from_iter([ta.clone()]),
        };
        assert!(s.constrain(&env, &abs, &t_outer).is_err());
        let (_, tc) = rigid_at("c", 1, []);
        let app = Type::App(crate::TypArc::new(tc), crate::TypArc::new(ta));
        assert!(s.constrain(&env, &app, &t_outer).is_err());
    }
    // Covariant walked typedef Maybe<'a> still extrudes covariantly (no false refusal).
    {
        let mut s = Solving::default();
        let (_, t_outer) = var("outer");
        let (_, ta) = rigid_at("a", 1, []);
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
        Type::Set(crate::TypSlice::from_iter([map_concrete.clone(), i64_ty.clone()]));
    let rhs = Type::Set(crate::TypSlice::from_iter([map_prim.clone(), tb.clone()]));
    s.constrain(&env, &lhs, &rhs).unwrap();
    s.constrain(
        &env,
        &map_concrete,
        &Type::Set(crate::TypSlice::from_iter([map_prim, i64_ty.clone()])),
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
            args: smallvec![
                (Some(ArcStr::from("d")), parsed(&env, d_ty)),
                (None, parsed(&env, pos_ty)),
            ],
            out: tr,
            throws: te,
        };
        (r, u)
    };

    // Upper bound before labeled call, and labeled call before upper bound:
    // passing a defaulted-label fn where the label is required in the upper bound.
    for upper_first in [true, false] {
        let mut s = Solving::default();
        let (_, tg) = var("g");
        let (r1, tr1) = var("r1");
        let upper = over(&env, "fn(#d: i64, x: i64) -> 'r", &[("r", &tr1)]);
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
        let upper = over(&env, "fn(#d: i64, x: i64) -> 'r", &[("r", &tr1)]);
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

    // Plain fn, wrong label type, and omitted defaulted label must all be refused on arrival.
    for bad in [
        "fn(x: i64) -> i64",
        "fn(?#d: string = string, x: i64) -> i64",
        "fn(#d: i64, x: i64) -> i64",
        "fn(?#d: i64 = i64, x: i64) -> i64",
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

    // Positional arity conflict is refused when a matching function arrives.
    {
        let mut s = Solving::default();
        let (_, tg) = var("g");
        let (_, tr1) = var("r1");
        let upper = over(&env, "fn(x: i64) -> 'r", &[("r", &tr1)]);
        s.constrain(&env, &tg, &upper).unwrap();
        let (_, tr2) = var("r2");
        let (_, te2) = var("e2");
        let too_many = Use::Call {
            args: smallvec![
                (Some(ArcStr::from("d")), parsed(&env, "i64")),
                (None, parsed(&env, "i64")),
                (None, parsed(&env, "i64")),
            ],
            out: tr2,
            throws: te2,
        };
        s.watch(&env, &tg, too_many).unwrap();
        assert!(s.constrain(&env, &parsed(&env, "fn(x: i64) -> i64"), &tg).is_err());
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
        s.constrain(&env, &parsed(&env, "&mut i64"), &tw)?;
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

    // After rollback, an incompatible lower bound is still rejected by the
    // restored unmet `Use::Write`.
    assert!(s.constrain(&env, &parsed(&env, "&mut string"), &tw).is_err());
}

#[test]
fn unifies_checks_predicate_bounds_and_held_unions() {
    let (env, _) = typed(&[], "null");
    let (a, ta) = var("a");
    a.write_cell(|c| c.above.push_declared(Type::Bound(Bound::Ordered)));
    let lhs = over(&env, "Array<'a>", &[("a", &ta)]);
    let fn_arr = parsed(&env, "Array<fn(x: i64) -> i64>");
    let int_arr = parsed(&env, "Array<i64>");
    assert!(!super::unifies(&env, &[(&lhs, &fn_arr)]));
    assert!(super::unifies(&env, &[(&lhs, &int_arr)]));

    let (b, tb) = var("b");
    b.write_cell(|c| c.above.push_declared(Type::Bound(Bound::Ordered)));
    let u = over(&env, "[Array<'a>, Array<'b>]", &[("a", &ta), ("b", &tb)]);
    assert!(!super::unifies(&env, &[(&u, &fn_arr)]));
    assert!(!super::unifies(&env, &[(&u, &int_arr)]));
    let u_one = over(&env, "[Array<'a>, Array<i64>]", &[("a", &ta)]);
    assert!(super::unifies(&env, &[(&u_one, &int_arr)]));

    // `Concrete` admits an unconstrained open placeholder (`Array<Array<'x>>`),
    // but refuses both literal `Bottom` (`Array<Array<_>>`) and an open
    // placeholder forced to `Bottom` through another slot.
    let (e, te) = var("e");
    e.write_cell(|c| c.above.push_declared(Type::Bound(Bound::Concrete)));
    let arr_e = over(&env, "Array<'e>", &[("e", &te)]);
    let (_, tb2) = var("b2");
    let tri_e = over(&env, "('e, Array<'b2>, Array<'b2>)", &[("e", &te), ("b2", &tb2)]);
    let (_, tx) = var("x");
    let open_nested = over(&env, "Array<Array<'x>>", &[("x", &tx)]);
    let lit_bottom = parsed(&env, "Array<Array<_>>");
    let forced_tri = over(&env, "(Array<'x>, Array<'x>, Array<_>)", &[("x", &tx)]);
    let settled_bot = Type::Settled(crate::typ::Settled::bottom(literal!("_"), []));
    let forced_settled_tri = over(
        &env,
        "(Array<'x>, Array<'x>, Array<'s>)",
        &[("x", &tx), ("s", &settled_bot)],
    );
    let (_, ty) = var("y");
    let open_tri =
        over(&env, "(Array<'x>, Array<'x>, Array<'y>)", &[("x", &tx), ("y", &ty)]);
    assert!(super::unifies(&env, &[(&arr_e, &open_nested)]));
    assert!(super::unifies(&env, &[(&tri_e, &open_tri)]));
    assert!(!super::unifies(&env, &[(&arr_e, &lit_bottom)]));
    assert!(!super::unifies(&env, &[(&tri_e, &forced_tri)]));
    assert!(!super::unifies(&env, &[(&tri_e, &forced_settled_tri)]));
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
            Type::Tuple(crate::TypSlice::from_iter([prev_t.clone(), prev_t.clone()]));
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
                    Type::Tuple(crate::TypSlice::from_iter([prev, parsed(&env, "i64")]));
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
                    Type::Tuple(crate::TypSlice::from_iter([cur, parsed(&env, "i64")]));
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
    use super::Kept;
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
        let (out, task) = super::scoped(|| {
            let mut task = Solving::default();
            let (out, tout) = var("out");
            task.track(&out);
            task.watch(
                &env,
                &tx,
                Use::Field { field: ArcStr::from("foo"), out: tout, write: false },
            )
            .unwrap();
            let (res, scopes, _) = crate::typ::tvar::arena::in_store(
                smallvec::SmallVec::new(),
                false,
                || {
                    let mut inner = Solving::default();
                    let (out2, tout2) = var("out");
                    inner.track(&out2);
                    inner
                        .watch(
                            &env,
                            &tx,
                            Use::Field {
                                field: ArcStr::from("foo"),
                                out: tout2,
                                write: false,
                            },
                        )
                        .unwrap();
                    (out2, inner)
                },
            );
            let _ = (out, task);
            (res.0, (res.1, scopes))
        });
        crate::typ::tvar::arena::absorb(task.1);
        outer.absorb(task.0);
        if !upper_before_absorb {
            outer.constrain(&env, &tx, &parsed(&env, "{foo: i64}")).unwrap();
        }
        outer.finish(&env).unwrap();
        assert_eq!(fixed(&out), "i64");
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
    x.write_cell(|c| c.above.push_upper(ta.clone()));
    let inner = over(&env, "fn(x: 'x) -> 'a", &[("x", &tx), ("a", &ta)]);
    let outer = over(&env, "fn(k: i64) -> 'r", &[("r", &inner)]);
    s.generalize(&env, &outer, 0, mark).unwrap();
    let inst = s.instantiate(&outer, 0, Level::TOP);
    let call = parsed(&env, "fn(k: i64) -> fn(x: string) -> string");
    s.constrain(&env, &inst, &call).unwrap();
    s.finish(&env).unwrap();
}

#[test]
fn contract_keeps_chained_wrappers_constant_size() {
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
fn contract_keeps_doubling_arithmetic_comparison_unread_and_union_constant() {
    use crate::TypSlice;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let num = Type::Primitive(netidx_value::Typ::number());
        let single = Type::Bound(Bound::Singleton);
        let disc = Type::Bound(Bound::Discernible);
        let bool_t = parsed(&env, "bool");
        let i64_t = parsed(&env, "i64");

        // 1. Doubly-calling arithmetic DAG: f_i(x) = f_{i-1}(x) + f_{i-1}(x)
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_x0, tx0) = var_at("_x0", 1);
            let (_r0, tr0) = var_at("_r0", 1);
            s.constrain(&env, &tr0, &num).unwrap();
            s.constrain(&env, &tr0, &single).unwrap();
            s.constrain(&env, &tx0, &tr0).unwrap();
            s.constrain(&env, &tr0, &tx0).unwrap();
            let f0 = over(&env, "fn(x: 'a) -> 'b", &[("a", &tx0), ("b", &tr0)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = f0;
            for i in 1..=20 {
                let mi = s.mark();
                let (xi, txi) = var_at(&format!("_x{i}"), 1);
                let (_ri, tri) = var_at(&format!("_r{i}"), 1);
                s.constrain(&env, &tri, &num).unwrap();
                s.constrain(&env, &tri, &single).unwrap();
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, xi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &txi, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &tri).unwrap();
                    s.constrain(&env, &tri, &ft.rtype).unwrap();
                }
                let fi = over(&env, "fn(x: 'a) -> 'b", &[("a", &txi), ("b", &tri)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                let slots = sealed.map.len();
                assert!(
                    slots <= 2,
                    "arith f{i} should keep <= 2 sealed slots, got {slots}"
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: i64) -> i64")).unwrap();
            s.finish(&env).unwrap();
        }

        // 2. Doubly-calling comparison DAG: f0(x) = x == x; f_i(x) = f_{i-1}(x) && f_{i-1}(x)
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_x0, tx0) = var_at("_x0", 1);
            let (_c0, tc0) = var_at("_c0", 1);
            s.constrain(&env, &tx0, &tc0).unwrap();
            s.declare(&_c0, disc.clone());
            s.compare(tc0.clone(), tc0.clone(), false);
            let f0 = over(&env, "fn(x: 'a) -> bool", &[("a", &tx0)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = f0;
            for i in 1..=20 {
                let mi = s.mark();
                let (xi, txi) = var_at(&format!("_x{i}"), 1);
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, xi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &txi, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &bool_t).unwrap();
                }
                let fi = over(&env, "fn(x: 'a) -> bool", &[("a", &txi)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                let slots = sealed.map.len();
                assert!(
                    slots <= 2,
                    "cmp f{i} should keep <= 2 sealed slots, got {slots}"
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: i64) -> bool")).unwrap();
            s.finish(&env).unwrap();
        }

        // 3. Doubly-calling with unread let: f_i(x) = { let _ = f_{i-1}(x); f_{i-1}(x) }
        {
            let mut s = Solving::default();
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
                // First call's result goes to an unread local cell.
                let inst0 = s.instantiate(&prev, 0, xi.level());
                let Type::Fn(ft0) = &inst0 else { panic!("expected fn") };
                s.constrain(&env, &txi, &ft0.args[0].typ).unwrap();
                // Second call's result is returned.
                let inst1 = s.instantiate(&prev, 0, xi.level());
                let Type::Fn(ft1) = &inst1 else { panic!("expected fn") };
                s.constrain(&env, &txi, &ft1.args[0].typ).unwrap();
                s.constrain(&env, &ft1.rtype, &tri).unwrap();
                let fi = over(&env, "fn(x: 'a) -> 'b", &[("a", &txi), ("b", &tri)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                let slots = sealed.map.len();
                assert!(
                    slots <= 2,
                    "unread f{i} should keep <= 2 sealed slots, got {slots}"
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: i64) -> i64")).unwrap();
            s.finish(&env).unwrap();
        }

        // 4. Doubly-calling union-of-tuples return with per-arm call-result and
        // select-result cells (real Call/Select graph):
        // g0(y) = (y, i64); g_i(y) = select k { 0 => g_{i-1}(y), _ => g_{i-1}(y) }
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_y0, ty0) = var_at("_y0", 1);
            let (_r0, tr0) = var_at("_r0", 1);
            let tup0 = Type::Tuple(TypSlice::from_iter([ty0.clone(), i64_t.clone()]));
            s.constrain(&env, &tup0, &tr0).unwrap();
            let g0 = over(&env, "fn(y: 'a) -> 'b", &[("a", &ty0), ("b", &tr0)]);
            s.generalize(&env, &g0, 0, m0).unwrap();

            let mut prev = g0;
            for i in 1..=20 {
                let mi = s.mark();
                let (yi, tyi) = var_at(&format!("_y{i}"), 1);
                let (_sel, tsel) = var_at(&format!("_sel{i}"), 1);
                let (_ri, tri) = var_at(&format!("_r{i}"), 1);
                for arm in 0..2 {
                    let (_call, tcall) = var_at(&format!("_c{i}_{arm}"), 1);
                    let inst = s.instantiate(&prev, 0, yi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &tyi, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &tcall).unwrap();
                    s.constrain(&env, &tcall, &tsel).unwrap();
                }
                s.constrain(&env, &tsel, &tri).unwrap();
                let gi = over(&env, "fn(y: 'a) -> 'b", &[("a", &tyi), ("b", &tri)]);
                s.generalize(&env, &gi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&gi);
                let slots = sealed.map.len();
                assert!(
                    slots <= 2,
                    "select-union g{i} should keep <= 2 sealed slots, got {slots}"
                );
                if let Type::Fn(ft) = &sealed.typ {
                    assert!(
                        !matches!(&ft.rtype, Type::Set(_)),
                        "select-union g{i} return should collapse duplicates, got {}",
                        ft.rtype
                    );
                }
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(y: string) -> (string, i64)"))
                .unwrap();
            s.finish(&env).unwrap();
        }

        // 5. A numeric helper squeezed to f64 (f64 <= x <= f64), which each
        // helper calls twice.
        {
            let f64_t = parsed(&env, "f64");
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_x, tx) = var_at("_x", 1);
            let (_op, top) = var_at("_op", 1);
            let (_mid, tmid) = var_at("_mid", 1);
            let (_r, tr) = var_at("_r", 1);
            s.constrain(&env, &f64_t, &top).unwrap();
            s.constrain(&env, &top, &f64_t).unwrap();
            s.constrain(&env, &tx, &top).unwrap();
            s.constrain(&env, &top, &tx).unwrap();
            s.constrain(&env, &top, &num).unwrap();
            s.constrain(&env, &top, &single).unwrap();
            s.constrain(&env, &top, &tmid).unwrap();
            s.constrain(&env, &tmid, &f64_t).unwrap();
            s.constrain(&env, &tmid, &tr).unwrap();
            let f = over(&env, "fn(x: 'a) -> 'b", &[("a", &tx), ("b", &tr)]);
            s.generalize(&env, &f, 0, m0).unwrap();
            let mut prev = f;
            for i in 1..=10 {
                let mi = s.mark();
                let (xi, txi) = var_at(&format!("_x{i}"), 1);
                let (_ri, tri) = var_at(&format!("_r{i}"), 1);
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, xi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &txi, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &tri).unwrap();
                }
                let fi = over(&env, "fn(x: 'a) -> 'b", &[("a", &txi), ("b", &tri)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                let slots = sealed.map.len();
                assert!(slots <= 3, "squeezed f{i} should keep <= 3 slots, got {slots}");
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: f64) -> f64")).unwrap();
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: i64) -> f64")).unwrap_err();
            s.finish(&env).unwrap();
        }

        // 6. Intermediate single-non-var-lower cell feeding a dead-end constraint
        // sink (`_t <= sink <= Ordered`, both declared and via `compare`, matching
        // `t < t` and `json::write_str(t)`) must NOT be contracted away: `sink` is
        // only reachable via `_t.upper`, so contracting `_t` would drop `Ordered`
        // and orphan `sink`.
        for (sink_name, with_compare) in [("_cmp", false), ("_cmp", true), ("a", false)] {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_y, ty) = var_at("_y", 1);
            let (_t, tt) = var_at("_t", 1);
            let (sink, tsink) = var_at(sink_name, 1);
            let (_r, tr) = var_at("_r", 1);
            let tup = Type::Tuple(TypSlice::from_iter([ty.clone(), i64_t.clone()]));
            s.constrain(&env, &tup, &tt).unwrap();
            s.constrain(&env, &tt, &tsink).unwrap();
            s.declare(&sink, Type::Bound(Bound::Ordered));
            if with_compare {
                s.compare(tsink.clone(), tsink.clone(), true);
            }
            s.constrain(&env, &tt, &tr).unwrap();
            let g = over(&env, "fn(y: 'a) -> 'b", &[("a", &ty), ("b", &tr)]);
            s.generalize(&env, &g, 0, m0).unwrap();
            let sealed = crate::typ::SchemeGraph::seal(&g);
            if sink_name == "a" {
                assert!(
                    sealed.map.contains_key(&sink.cell_addr()),
                    "pinned dead-end Ordered sink must remain sealed (sink={sink_name}, cmp={with_compare})"
                );
            }
            let inst = s.instantiate(&sealed.typ, 0, Level::TOP);
            let fn_arg = parsed(&env, "fn(z: i64) -> i64");
            let call = over(&env, "fn(y: 'a) -> ('a, i64)", &[("a", &fn_arg)]);
            let res = s.constrain(&env, &inst, &call).and_then(|()| s.finish(&env));
            assert!(
                res.is_err(),
                "calling g0 with non-Ordered fn must be refused (sink={sink_name}, cmp={with_compare})"
            );
        }
    });
}

#[test]
fn set_with_open_self_below_cell_relates_member_by_member() {
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, ta) = var_at("_a", 0);
        let u = Type::Set(crate::TypSlice::from_iter([parsed(&env, "i64"), ta.clone()]));
        s.constrain(&env, &u, &ta).unwrap();
        s.finish(&env).unwrap();
        assert_eq!(a.binding(), Some(parsed(&env, "i64")));
    });
}

#[test]
fn fixes_skips_generic_cells_for_inner_scope_close() {
    crate::typ::bounds::scoped(|| {
        let (v, _) = var_at("_inner", 2);
        assert!(super::fixes(&v, 1));
        v.generalize();
        assert!(!super::fixes(&v, 1));
        assert!(super::fixes(&v, 0));
    });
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
fn multi_held_refuses_ambiguous_multi_member_unions() {
    let (env, _) = typed(
        &[(
            "D<'a0, 'a1, 'a2>",
            "[`Y(D<'a0, 'a1, null>), Error<D<'a1, 'a0, 'a2>>, `Y(D<'a1, 'a2, 'a0>), `U(fn(x0: 'a0, x1: 'a1, x2: 'a2) -> i64)]",
        )],
        "null",
    );
    let (_, ta) = var("a");
    let (_, tb) = var("b");
    let (_, tc) = var("c");
    let (_, td) = var("d");
    let nested = over(
        &env,
        "[Array<['a, 'b]>, Array<['c, 'd]>]",
        &[("a", &ta), ("b", &tb), ("c", &tc), ("d", &td)],
    );
    let mut s = Solving::default();
    s.constrain(&env, &parsed(&env, "Array<i64>"), &nested).unwrap();
    let err = s.finish(&env).unwrap_err();
    assert!(
        err.to_string().contains("could go to more than one member"),
        "expected ambiguous multi-member refusal, got {err:#}"
    );

    let (_, tq1) = var("q1");
    let (_, tq2) = var("q2");
    let rec_lhs = parsed(&env, "D<Any, Any, i64>");
    let rec_rhs = over(&env, "D<'q1, 'q1, 'q2>", &[("q1", &tq1), ("q2", &tq2)]);
    let mut s = Solving::default();
    s.constrain(&env, &rec_lhs, &rec_rhs).unwrap();
    let err = s.finish(&env).unwrap_err();
    assert!(
        err.to_string()
            .contains("`Y(D<Any, Any, null>) could go to more than one member"),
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

#[test]
fn quantify_fed_and_seal_closure_leave_no_leaked_def_cells() {
    use super::known_mut;
    use crate::typ::SchemeGraph;

    let (env, _) = typed(&[], "null");

    // 1) A cell (`mid`) fed via `lower` by a scheme variable (`a`), whose own
    //    `feeders` hold another `Def(1)` cell (`src`): `quantify_fed` must
    //    quantify `src` alongside `mid` so `SchemeGraph::seal` leaves no
    //    unbound `Def(1)` external TVar for a sibling lambda to hijack.
    let mut s = Solving::default();
    let mark = s.mark();
    let (a, ta) = var_at("a", 1);
    let (mid, tmid) = var_at("_mid", 1);
    let (src, tsrc) = var_at("src", 1);
    let (ret, tret) = var_at("_ret", 1);
    s.track(&a);
    s.track(&mid);
    s.track(&src);
    s.track(&ret);
    s.constrain(&env, &parsed(&env, "i64"), &tsrc).unwrap();
    s.constrain(&env, &ta, &tret).unwrap();
    mid.write_cell(|c| c.lower.push(ta.clone()));
    src.write_cell(|c| c.above.push_upper(tmid.clone()));
    known_mut(&mid, |k| k.feeders.push(src.clone()));
    let f = over(&env, "fn(x: i64) -> 'r", &[("r", &tret)]);
    s.generalize(&env, &f, 0, mark).unwrap();
    let sealed = SchemeGraph::seal_closing(&f, Some(0));
    assert!(
        sealed.map.contains_key(&src.cell_addr()),
        "feeder cell of a quantified-by-feed cell must be sealed into the scheme"
    );
    assert!(
        !sealed.typ.has_tvar(),
        "sealed top-level scheme must carry no external TVar: {:?}",
        sealed.typ
    );

    // 2) A `Def(2)` callee cell held back by `fix_scope(2)` because its
    //    `Use::Call` outputs are quantified into the closing scheme: sealing
    //    over depth 1 must drop the unquantified local `from` link rather than
    //    leaking `callee` or pulling it out of body-level fixing.
    let mut s = Solving::default();
    let mark = s.mark();
    let (callee, tcallee) = var_at("_callee", 2);
    let (out, tout) = var_at("_out", 2);
    let (throws, tthrows) = var_at("_throws", 2);
    let (arg, targ) = var_at("_arg", 2);
    s.track(&callee);
    s.track(&out);
    s.track(&throws);
    s.track(&arg);
    s.constrain(&env, &Type::Bottom, &tcallee).unwrap();
    s.watch(
        &env,
        &tcallee,
        Use::Call {
            args: smallvec![(None, parsed(&env, "i64"))],
            out: tout.clone(),
            throws: tthrows.clone(),
        },
    )
    .unwrap();
    let g = over(&env, "fn(a: 'a) -> 'r", &[("a", &targ), ("r", &tout)]);
    s.generalize(&env, &g, 1, mark).unwrap();
    let sealed = SchemeGraph::seal_closing(&g, Some(1));
    assert!(
        !sealed.typ.has_tvar(),
        "unquantified local Def(2) `from` link must not leak into SchemeGraph: {:?}",
        sealed.typ
    );
    assert!(
        !sealed.map.contains_key(&callee.cell_addr()),
        "local body cell referenced only through `from` must remain unquantified for body fixing"
    );
    s.finish(&env).unwrap();
    assert_eq!(fixed(&callee), "_");
}

#[test]
fn inflow_walks_follow_feeders_for_negative_open_and_fed_by_any() {
    use super::{collect_negative_open, fed_by_any, known_mut};
    use ahash::AHashSet;

    let (env, _) = typed(&[], "null");
    let (param, tparam) = var_at("p", 0);
    let (src, tsrc) = var_at("src", 0);
    let (dst, tdst) = var_at("dst", 0);
    let fn_ty = over(&env, "fn(x: 'p) -> i64", &[("p", &tparam)]);
    src.write_cell(|c| c.lower.push(fn_ty));
    known_mut(&dst, |k| k.feeders.push(src.clone()));

    let mut neg = AHashSet::default();
    collect_negative_open(&tdst, &mut neg);
    assert!(
        neg.contains(&param.cell_addr()),
        "collect_negative_open must follow cross-depth feeders to find negative open cells"
    );
    assert!(
        fed_by_any(&tdst, |addr| addr == src.cell_addr()),
        "fed_by_any must follow cross-depth feeders"
    );
    assert!(
        !fed_by_any(&tsrc, |addr| addr == dst.cell_addr()),
        "fed_by_any must remain directed (upstream only)"
    );
}

#[test]
fn relate_fn_skips_instantiating_identical_scheme() {
    use crate::{TypArc, typ::SchemeGraph};
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let mark = s.mark();
        let (px, tx) = var_at("x", 1);
        let (pr, tr) = var_at("r", 1);
        s.track(&px);
        s.track(&pr);
        s.constrain(&env, &tx, &tr).unwrap();
        let f_open = over(&env, "fn(x: 'x) -> 'r", &[("x", &tx), ("r", &tr)]);
        s.generalize(&env, &f_open, 0, mark).unwrap();
        let sealed = SchemeGraph::seal_closing(&f_open, Some(0));
        let f_sealed = &sealed.typ;
        let f_clone = match f_sealed {
            Type::Fn(ft) => Type::Fn(TypArc::new((**ft).clone())),
            _ => panic!("expected fn"),
        };
        let cells_before = s.cells.len();
        s.constrain(&env, f_sealed, &f_clone).unwrap();
        assert_eq!(
            s.cells.len(),
            cells_before,
            "relating a sealed fn signature to an identical copy must not instantiate it"
        );
        let target = parsed(&env, "fn(x: i64) -> i64");
        s.constrain(&env, f_sealed, &target).unwrap();
        assert!(
            s.cells.len() > cells_before,
            "relating a sealed fn signature to a distinct target must instantiate it"
        );
        s.finish(&env).unwrap();
    });
}

#[test]
fn type_seen_deep_nested_ref_is_linear() {
    use super::{Prints, TypeSeen};
    use crate::typ::{Settled, setops::IDENTITY_STEPS};
    crate::typ::bounds::scoped(|| {
        const DEPTH: usize = 300;
        let src = format!("{}i64{}", "W<".repeat(DEPTH), ">".repeat(DEPTH));
        let (env, root) = typed(&[("W<'a>", "'a")], &src);
        let mut chain = Vec::with_capacity(DEPTH);
        let mut cur = root;
        for _ in 0..DEPTH {
            let next = cur.lookup_ref(&env).unwrap();
            chain.push(cur);
            cur = next;
        }
        IDENTITY_STEPS.with(|c| c.set(0));
        let mut seen = TypeSeen::new();
        for t in &chain {
            assert!(seen.insert(t.clone()));
        }
        let steps_insert = IDENTITY_STEPS.with(|c| c.get());
        assert!(
            steps_insert < 20 * DEPTH,
            "inserting {DEPTH} nested W<..> into TypeSeen took {steps_insert} identity steps"
        );
        IDENTITY_STEPS.with(|c| c.set(0));
        for t in &chain {
            assert!(seen.contains(t));
            assert!(!seen.insert(t.clone()));
        }
        let steps_lookup = IDENTITY_STEPS.with(|c| c.get());
        assert!(
            steps_lookup < 20 * DEPTH,
            "looking up {DEPTH} nested W<..> took {steps_lookup} identity steps"
        );
        let root_ref = &chain[0];
        IDENTITY_STEPS.with(|c| c.set(0));
        assert!(
            root_ref
                .one_number_holds(&env, false, crate::typ::tvar::RigidCheck::None)
                .unwrap()
        );
        let steps_one_number = IDENTITY_STEPS.with(|c| c.get());
        assert!(
            (1..20 * DEPTH).contains(&steps_one_number),
            "one_number_holds on {DEPTH} nested W<..> took {steps_one_number} identity steps"
        );
        IDENTITY_STEPS.with(|c| c.set(0));
        assert!(
            !root_ref
                .may_be_error(&env, false, crate::typ::tvar::RigidCheck::None)
                .unwrap()
        );
        let steps_may_be_error = IDENTITY_STEPS.with(|c| c.get());
        assert!(
            (1..20 * DEPTH).contains(&steps_may_be_error),
            "may_be_error on {DEPTH} nested W<..> took {steps_may_be_error} identity steps"
        );
        let mid = &chain[DEPTH / 2];
        let settled = Type::Settled(Settled::demanded(
            literal!("x"),
            mid.clone(),
            smallvec::SmallVec::<[Type; 2]>::new(),
            false,
        ));
        assert!(seen.contains(&settled));

        // Prints matches Type::Settled to its inner type and handles cyclic TVar bindings.
        let mut prints = Prints::default();
        let p_mid = prints.of(mid).expect("acyclic ref print");
        let p_settled = prints.of(&settled).expect("settled ref print");
        assert_eq!(p_mid.hash, p_settled.hash);

        let (cyc_v, cyc_t) = var_at("cyc", 0);
        cyc_v.write_cell(|c| {
            c.set_binding(Some(Type::Array(crate::TypArc::new(cyc_t.clone()))))
        });
        assert!(prints.of(&cyc_t).is_none());
        assert!(seen.insert(cyc_t.clone()));
        assert!(seen.contains(&cyc_t));
        assert!(!seen.insert(cyc_t));
    });
}

#[test]
fn type_seen_finds_a_type_whose_cell_was_bound_after_it_was_added() {
    use super::TypeSeen;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let (cell, var) = var_at("x", 1);
        let mut seen = TypeSeen::new();
        for t in ["i64", "string", "bool", "f64", "bytes"] {
            assert!(seen.insert(parsed(&env, t)));
        }
        assert!(seen.insert(Type::Array(crate::TypArc::new(var))));
        assert!(!seen.contains(&parsed(&env, "Array<i64>")));
        cell.bind(parsed(&env, "i64"));
        assert!(seen.contains(&parsed(&env, "Array<i64>")));
        assert!(!seen.insert(parsed(&env, "Array<i64>")));
    });
}

#[test]
fn fixed_keeps_open_reads_type_member_for_pending_strip() {
    use super::Kept;
    use crate::TypSlice;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");

        // With downstream demand after `$`, `'b` stays in `reply`'s union and
        // resolves to `Array<string>` instead of fixing `reply` to `Error<...>` alone.
        let mut s = Solving::default();
        let (b, tb) = var("b");
        let (_reply, treply) = var("reply");
        let (out, tout) = var("out");
        s.declare(&b, Type::Bound(Bound::Concrete));
        s.write(&b, Kept::Made);
        let union =
            Type::Set(TypSlice::from_iter([tb.clone(), parsed(&env, "Error<string>")]));
        s.constrain(&env, &union, &treply).unwrap();
        s.hold_strip(treply.clone(), tout.clone(), None, Default::default());
        s.constrain(&env, &tout, &parsed(&env, "Array<string>")).unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&b), "Array<string>");
        assert_eq!(fixed(&out), "Array<string>");

        // Without downstream demand, `'b` still refuses as unknown.
        let mut s = Solving::default();
        let (b, tb) = var("b");
        let (_reply, treply) = var("reply");
        let (_out, tout) = var("out");
        s.declare(&b, Type::Bound(Bound::Concrete));
        s.write(&b, Kept::Made);
        let union =
            Type::Set(TypSlice::from_iter([tb.clone(), parsed(&env, "Error<string>")]));
        s.constrain(&env, &union, &treply).unwrap();
        s.hold_strip(treply, tout, None, Default::default());
        let err = s.finish(&env).unwrap_err();
        assert!(
            format!("{err:#}").contains("must be known here"),
            "unexpected error: {err:#}"
        );
    });
}

#[test]
fn made_by_calls_skips_nested_fn_params_and_marks_nested_fn_return() {
    let is_made = |v: &TVar| v.peek(|c| c.solving.as_ref().is_some_and(|k| k.made));
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");

        // Returning a function whose `Concrete` variable is only in a parameter
        // must not mark that parameter as `Kept::Made`.
        let mut s = Solving::default();
        let (a, ta) = var("a");
        s.declare(&a, Type::Bound(Bound::Concrete));
        let inner = over(&env, "fn(#on_write: 'a) -> null", &[("a", &ta)]);
        let outer = match over(&env, "fn() -> 'r", &[("r", &inner)]) {
            Type::Fn(ref ft) => ft.clone(),
            _ => unreachable!(),
        };
        let (_out, tout) = var("out");
        s.call(&env, &outer, &[], &tout).unwrap();
        assert!(!is_made(&a));
        s.finish(&env).unwrap();

        // Returning a function whose `Concrete` variable is in its return
        // position marks it as `Kept::Made`, so leaving it unannotated fails.
        let mut s = Solving::default();
        let (b, tb) = var("b");
        s.declare(&b, Type::Bound(Bound::Concrete));
        let inner = over(&env, "fn(s: string) -> 'b", &[("b", &tb)]);
        let outer = match over(&env, "fn() -> 'r", &[("r", &inner)]) {
            Type::Fn(ref ft) => ft.clone(),
            _ => unreachable!(),
        };
        let (_out, tout) = var("out");
        s.call(&env, &outer, &[], &tout).unwrap();
        assert!(is_made(&b));
        let err = s.finish(&env).unwrap_err();
        assert!(
            format!("{err:#}").contains("an operation reads it to know what to make"),
            "unexpected error: {err:#}"
        );

        // Calling an identity function on a `Concrete` parameter must not
        // follow the formal's lower bound to mark the caller's parameter made.
        let mut s = Solving::default();
        let (p, tp) = var("p");
        let (_t, tt) = var("t");
        s.declare(&p, Type::Bound(Bound::Concrete));
        let id = match over(&env, "fn(x: 't) -> 't", &[("t", &tt)]) {
            Type::Fn(ref ft) => ft.clone(),
            _ => unreachable!(),
        };
        let (_out, tout) = var("out");
        s.call(&env, &id, &[(None, tp)], &tout).unwrap();
        assert!(!is_made(&p));
    });
}

#[test]
fn positive_open_cells_stops_at_fn_avoiding_false_strip_cycle() {
    use super::select::{Arm, Pat};

    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (param, tparam) = var("p");
        let (elem, telem) = var("v");
        let (_sel_out, tsel_out) = var("sel");
        let sel_id = s.select(
            vec![Arm {
                pat: Pat::Tuple(None, vec![Pat::Any(None), Pat::Any(Some(elem.clone()))]),
                guarded: false,
            }],
            ArcStr::from("param_destr"),
        );
        s.select_scrutinee(sel_id, tparam.clone());
        s.watch(&env, &tparam, Use::Select(sel_id)).unwrap();
        s.constrain(&env, &telem, &tsel_out).unwrap();

        let lam = over(&env, "fn(p: 'p) -> 'r", &[("p", &tparam), ("r", &tsel_out)]);
        let (_opt, topt) = var("opt");
        s.constrain(&env, &lam, &topt).unwrap();
        s.constrain(&env, &parsed(&env, "null"), &topt).unwrap();

        let (stripped, tstripped) = var("f");
        s.hold_strip(topt, tstripped.clone(), None, Default::default());
        let (call_out, tcall_out) = var("res");
        s.watch(
            &env,
            &tstripped,
            Use::Call {
                args: smallvec![(None, parsed(&env, "(i64, string)"))],
                out: tcall_out,
                throws: Type::Bottom,
            },
        )
        .unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&param), "(i64, string)");
        assert_eq!(fixed(&elem), "string");
        assert_eq!(fixed(&call_out), "string");
        assert_eq!(
            stripped.binding().unwrap().resolve_tvars().to_string(),
            "fn(p: (i64, string)) -> string"
        );
    });
}

#[test]
fn relate_sub_memoizes_shared_composite_dag() {
    use crate::TypSlice;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (a, mut da) = var("a");
        let mut db = parsed(&env, "i64");
        for _ in 0..60 {
            da = Type::Tuple(TypSlice::from_iter([da.clone(), da]));
            db = Type::Tuple(TypSlice::from_iter([db.clone(), db]));
        }
        let fa =
            over(&env, "fn(x: 'a) -> 'r", &[("a", &Type::TVar(a.clone())), ("r", &da)]);
        let fb = over(&env, "fn(x: i64) -> 'r", &[("r", &db)]);
        s.constrain(&env, &fa, &fb).unwrap();
        s.finish(&env).unwrap();
        assert_eq!(fixed(&a), "i64");
    });
}

#[test]
fn trying_rolls_back_related_cache_after_mid_attempt_epoch_reset() {
    use crate::TypSlice;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();
        let (_x, tx) = var("x");
        let (_y, ty) = var("y");
        let (other, _) = var("other");
        let pair_a = Type::Tuple(TypSlice::from_iter([tx.clone(), tx.clone()]));
        let pair_b =
            Type::Tuple(TypSlice::from_iter([parsed(&env, "i64"), parsed(&env, "i64")]));
        let pair_c = Type::Tuple(TypSlice::from_iter([ty.clone(), ty.clone()]));
        let key_outer = (pair_a.part_key().unwrap(), pair_b.part_key().unwrap());
        let key_inner = (pair_c.part_key().unwrap(), pair_b.part_key().unwrap());
        // Simulate an active outer `relate_sub` with an outer `trying` that
        // logged 2 entries, followed by an inner `trying` where `bind_epoch()`
        // advances (clearing `related`/`related_log`), then logs 1 new key and
        // fails: rollback must clear the inner key rather than keeping it.
        s.relate_depth = 1;
        s.related_epoch = crate::typ::tvar::bind_epoch();
        let kept = s.trying(true, |s| -> anyhow::Result<()> {
            s.related.insert(key_outer);
            s.related_log.push(key_outer);
            s.related_log.push(key_outer);
            let inner_ok = s.trying(true, |s| -> anyhow::Result<()> {
                other.bind(parsed(&env, "i64"));
                s.related.clear();
                s.related_log.clear();
                s.related_epoch = crate::typ::tvar::bind_epoch();
                s.related.insert(key_inner);
                s.related_log.push(key_inner);
                anyhow::bail!("rollback inner")
            });
            assert!(!inner_ok);
            assert!(
                !s.related.contains(&key_inner),
                "inner rollback after epoch reset must evict inner key"
            );
            Ok(())
        });
        assert!(kept);
        s.relate_depth = 0;
        s.related.clear();
        s.related_log.clear();
        s.related_keep.clear();
    });
}

#[test]
fn negative_cells_respects_typedef_alias_variance() {
    use super::generalize::negative_cells;
    use smallvec::SmallVec;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(
            &[
                ("Opt<'a>", "['a, null]"),
                ("Opt2<'a>", "Opt<'a>"),
                ("Page<'a>", "{items: Array<'a>, next: [string, null]}"),
                ("Wrap<'a>", "Page<Opt2<'a>>"),
                ("Sink<'a>", "fn(x: 'a) -> i64"),
                ("DoubleSink<'a>", "Sink<Sink<'a>>"),
                ("Cell<'a>", "&mut 'a"),
                ("Loop<'a>", "[`Done, `Next(Loop<'a>)]"),
                ("RList<'a>", "[`Cons('a, RList<'a>), `Nil]"),
                ("Flip<'a>", "fn(x: Flip<'a>) -> 'a"),
            ],
            "null",
        );
        env.seed_typedef_refs();

        let neg_addrs = |ty_str: &str, positive: bool| -> Vec<usize> {
            let (a, ta) = var("a");
            let ty = over(&env, ty_str, &[("a", &ta)]);
            ty.seed_refs(&env);
            let mut out: SmallVec<[TVar; 8]> = SmallVec::new();
            negative_cells(&ty, positive, &mut out);
            out.into_iter().filter(|v| v.same_cell(&a)).map(|v| v.cell_addr()).collect()
        };

        // Covariant aliases: negative only when the outer position is negative.
        for ty in
            ["Opt<'a>", "Opt2<'a>", "Page<'a>", "Wrap<'a>", "DoubleSink<'a>", "RList<'a>"]
        {
            assert!(
                neg_addrs(ty, true).is_empty(),
                "{ty} at positive polarity must not mark 'a negative"
            );
            assert!(
                !neg_addrs(ty, false).is_empty(),
                "{ty} at negative polarity must mark 'a negative"
            );
        }

        // Contravariant alias: negative when outer position is positive, positive when negative.
        assert!(!neg_addrs("Sink<'a>", true).is_empty());
        assert!(neg_addrs("Sink<'a>", false).is_empty());

        // Invariant aliases: negative in both polarities.
        for ty in ["Cell<'a>", "Flip<'a>"] {
            assert!(!neg_addrs(ty, true).is_empty(), "{ty} must be invariant (+)");
            assert!(!neg_addrs(ty, false).is_empty(), "{ty} must be invariant (-)");
        }

        // Unused parameter alias: never negative in either polarity.
        assert!(neg_addrs("Loop<'a>", true).is_empty());
        assert!(neg_addrs("Loop<'a>", false).is_empty());
    });
}

/// Layers that each call the one below twice, shaped as `max`,
/// `array::map` and a select over null.
#[test]
fn contract_bounds_doubling_library_shapes() {
    use super::select::{Arm, Pat};
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let array = |t: &Type| Type::Array(crate::TypArc::new(t.clone()));

        // max: f0(x, y) = max(x, y); f_i = max(f_{i-1}(x, y), f_{i-1}(y, x))
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_x, tx) = var_at("_x0", 1);
            let (_y, ty) = var_at("_y0", 1);
            let (_m, tm) = var_at("_m0", 1);
            s.constrain(&env, &tx, &tm).unwrap();
            s.constrain(&env, &ty, &tm).unwrap();
            let sig = "fn(x: 'a, y: 'b) -> 'm";
            let f0 = over(&env, sig, &[("a", &tx), ("b", &ty), ("m", &tm)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=12 {
                let mi = s.mark();
                let (xi, tx) = var_at(&format!("_x{i}"), 1);
                let (_y, ty) = var_at(&format!("_y{i}"), 1);
                let (_m, tm) = var_at(&format!("_m{i}"), 1);
                for (a, b) in [(&tx, &ty), (&ty, &tx)] {
                    let inst = s.instantiate(&prev, 0, xi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, a, &ft.args[0].typ).unwrap();
                    s.constrain(&env, b, &ft.args[1].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &tm).unwrap();
                }
                let fi = over(&env, sig, &[("a", &tx), ("b", &ty), ("m", &tm)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 4,
                    "max f{i} should keep <= 4 slots, got {}",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            s.finish(&env).unwrap();
        }

        // array::map: f0(a) = map(a, |x| x); f_i = concat(f_{i-1}(a), f_{i-1}(a))
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_a, ta) = var_at("_a0", 1);
            let (_e, te) = var_at("_e0", 1);
            let (_o, to) = var_at("_o0", 1);
            s.constrain(&env, &ta, &array(&te)).unwrap();
            s.constrain(&env, &te, &to).unwrap();
            let sig = "fn(a: 'x) -> 'r";
            let f0 = over(&env, sig, &[("x", &ta), ("r", &array(&to))]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=12 {
                let mi = s.mark();
                let (ai, ta) = var_at(&format!("_a{i}"), 1);
                let (_e, te) = var_at(&format!("_e{i}"), 1);
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, ai.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &ta, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &array(&te)).unwrap();
                }
                let fi = over(&env, sig, &[("x", &ta), ("r", &array(&te))]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 4,
                    "map f{i} should keep <= 4 slots, got {}",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            s.finish(&env).unwrap();
        }

        // f0(s) = select s { null => null, v => v };
        // f_i(s) = select f_{i-1}(s) { null => f_{i-1}(s), v => v }
        {
            let null = parsed(&env, "null");
            let arms = |v| {
                vec![
                    Arm {
                        pat: Pat::LitVal(null.clone(), netidx_value::Value::Null),
                        guarded: false,
                    },
                    Arm { pat: Pat::Any(Some(v)), guarded: false },
                ]
            };
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_s, ts) = var_at("_s0", 1);
            let (v, tv) = var_at("_v0", 1);
            let (_r, tr) = var_at("_r0", 1);
            let sid = s.select(arms(v), ArcStr::from("null_sel"));
            s.select_scrutinee(sid, ts.clone());
            s.watch(&env, &ts, Use::Select(sid)).unwrap();
            s.constrain(&env, &null, &tr).unwrap();
            s.constrain(&env, &tv, &tr).unwrap();
            let sig = "fn(s: 'a) -> 'b";
            let f0 = over(&env, sig, &[("a", &ts), ("b", &tr)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=12 {
                let mi = s.mark();
                let (si, ts) = var_at(&format!("_s{i}"), 1);
                let (v, tv) = var_at(&format!("_v{i}"), 1);
                let (_r, tr) = var_at(&format!("_r{i}"), 1);
                let [a, b] = [(); 2].map(|()| {
                    let inst = s.instantiate(&prev, 0, si.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &ts, &ft.args[0].typ).unwrap();
                    ft.rtype.clone()
                });
                let sid = s.select(arms(v), ArcStr::from("null_sel"));
                s.select_scrutinee(sid, a.clone());
                s.watch(&env, &a, Use::Select(sid)).unwrap();
                s.constrain(&env, &b, &tr).unwrap();
                s.constrain(&env, &tv, &tr).unwrap();
                let fi = over(&env, sig, &[("a", &ts), ("b", &tr)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 2 * i + 4,
                    "null select f{i} should grow linearly, got {} slots",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            s.finish(&env).unwrap();
        }
    });
}

#[test]
fn contract_keeps_doubling_helpers_constant_across_shapes() {
    use super::select::{Arm, Pat};
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let num = Type::Primitive(netidx_value::Typ::number());
        let single = Type::Bound(Bound::Singleton);
        let disc = Type::Bound(Bound::Discernible);
        let ord = Type::Bound(Bound::Ordered);
        let bool_t = parsed(&env, "bool");
        let i64_t = parsed(&env, "i64");

        // 1. Two-argument swapped comparison: f_i(x, y) = f_{i-1}(x, y) || f_{i-1}(y, x)
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_x0, tx0) = var_at("_x0", 1);
            let (_y0, ty0) = var_at("_y0", 1);
            let (cx0, tcx0) = var_at("_cx0", 1);
            let (cy0, tcy0) = var_at("_cy0", 1);
            s.constrain(&env, &tx0, &tcx0).unwrap();
            s.constrain(&env, &ty0, &tcy0).unwrap();
            s.declare(&cx0, disc.clone());
            s.declare(&cy0, disc.clone());
            s.compare(tcx0, tcy0, true);
            let f0 = over(&env, "fn(x: 'a, y: 'b) -> bool", &[("a", &tx0), ("b", &ty0)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=20 {
                let mi = s.mark();
                let (xi, txi) = var_at(&format!("_x{i}"), 1);
                let (_yi, tyi) = var_at(&format!("_y{i}"), 1);
                for (a_arg, b_arg) in [(&txi, &tyi), (&tyi, &txi)] {
                    let inst = s.instantiate(&prev, 0, xi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, a_arg, &ft.args[0].typ).unwrap();
                    s.constrain(&env, b_arg, &ft.args[1].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &bool_t).unwrap();
                }
                let fi =
                    over(&env, "fn(x: 'a, y: 'b) -> bool", &[("a", &txi), ("b", &tyi)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 3,
                    "swapped cmp f{i} should keep <= 3 slots, got {}",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: i64, y: i64) -> bool"))
                .unwrap();
            s.finish(&env).unwrap();
        }

        // 2. Struct field access: f0(s) = s.a; f_i(s) = f_{i-1}(s) + f_{i-1}(s)
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_s0, ts0) = var_at("_s0", 1);
            let (_f0r, tf0r) = var_at("_f0", 1);
            s.watch(
                &env,
                &ts0,
                Use::Field { field: ArcStr::from("a"), out: tf0r.clone(), write: false },
            )
            .unwrap();
            let f0 = over(&env, "fn(s: 'a) -> 'b", &[("a", &ts0), ("b", &tf0r)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=20 {
                let mi = s.mark();
                let (si, tsi) = var_at(&format!("_s{i}"), 1);
                let (_ri, tri) = var_at(&format!("_r{i}"), 1);
                s.constrain(&env, &tri, &num).unwrap();
                s.constrain(&env, &tri, &single).unwrap();
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, si.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &tsi, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &tri).unwrap();
                    s.constrain(&env, &tri, &ft.rtype).unwrap();
                }
                let fi = over(&env, "fn(s: 'a) -> 'b", &[("a", &tsi), ("b", &tri)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 3,
                    "field access f{i} should keep <= 3 slots, got {}",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(s: {a: i64}) -> i64")).unwrap();
            s.finish(&env).unwrap();
        }

        // 3. Covariant compound upper (array::sort shape):
        //    f0(a) = sort(a); f_i(a) = concat(f_{i-1}(a), f_{i-1}(a))
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_a0, ta0) = var_at("_a0", 1);
            let (e0, te0) = var_at("a", 1);
            s.declare(&e0, ord.clone());
            let arr_e0 = Type::Array(crate::TypArc::new(te0));
            s.constrain(&env, &ta0, &arr_e0).unwrap();
            let f0 = over(&env, "fn(a: 'x) -> 'r", &[("x", &ta0), ("r", &arr_e0)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=20 {
                let mi = s.mark();
                let (ai, tai) = var_at(&format!("_a{i}"), 1);
                let (_ei, tei) = var_at("a", 1);
                let arr_out = Type::Array(crate::TypArc::new(tei));
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, ai.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &tai, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &arr_out).unwrap();
                }
                let fi = over(&env, "fn(a: 'x) -> 'r", &[("x", &tai), ("r", &arr_out)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 4,
                    "sort-like f{i} should keep <= 4 slots, got {}",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(a: Array<i64>) -> Array<i64>"))
                .unwrap();
            s.finish(&env).unwrap();
        }

        // 4. Declared leaf `'a: Number + Singleton |x: 'a| -> 'a x + x`
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (a0, ta0) = var_at("a", 1);
            s.declare(&a0, num.clone());
            s.declare(&a0, single.clone());
            let f0 = over(&env, "fn(x: 'a) -> 'a", &[("a", &ta0)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=20 {
                let mi = s.mark();
                let (xi, txi) = var_at(&format!("_x{i}"), 1);
                let (_ri, tri) = var_at(&format!("_r{i}"), 1);
                s.constrain(&env, &tri, &num).unwrap();
                s.constrain(&env, &tri, &single).unwrap();
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, xi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &txi, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &tri).unwrap();
                    s.constrain(&env, &tri, &ft.rtype).unwrap();
                }
                let fi = over(&env, "fn(x: 'a) -> 'b", &[("a", &txi), ("b", &tri)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 3,
                    "declared leaf f{i} should keep <= 3 slots, got {}",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: i64) -> i64")).unwrap();
            s.finish(&env).unwrap();
        }

        // 5. Select on a literal doubled across 15 layers.
        {
            let mut s = Solving::default();
            let m0 = s.mark();
            let (_x0, tx0) = var_at("_x0", 1);
            let (n0, tn0) = var_at("_n0", 1);
            let (_r0, tr0) = var_at("_r0", 1);
            let sid = s.select(
                vec![
                    Arm { pat: Pat::Lit(i64_t.clone(), false), guarded: false },
                    Arm { pat: Pat::Any(Some(n0)), guarded: false },
                ],
                ArcStr::from("lit_sel"),
            );
            s.select_scrutinee(sid, tx0.clone());
            s.watch(&env, &tx0, Use::Select(sid)).unwrap();
            s.constrain(&env, &i64_t, &tr0).unwrap();
            s.constrain(&env, &tn0, &tr0).unwrap();
            let f0 = over(&env, "fn(x: 'a) -> 'b", &[("a", &tx0), ("b", &tr0)]);
            s.generalize(&env, &f0, 0, m0).unwrap();

            let mut prev = crate::typ::SchemeGraph::seal(&f0).typ;
            for i in 1..=15 {
                let mi = s.mark();
                let (xi, txi) = var_at(&format!("_x{i}"), 1);
                let (_ri, tri) = var_at(&format!("_r{i}"), 1);
                s.constrain(&env, &tri, &num).unwrap();
                s.constrain(&env, &tri, &single).unwrap();
                for _ in 0..2 {
                    let inst = s.instantiate(&prev, 0, xi.level());
                    let Type::Fn(ft) = &inst else { panic!("expected fn") };
                    s.constrain(&env, &txi, &ft.args[0].typ).unwrap();
                    s.constrain(&env, &ft.rtype, &tri).unwrap();
                    s.constrain(&env, &tri, &ft.rtype).unwrap();
                }
                let fi = over(&env, "fn(x: 'a) -> 'b", &[("a", &txi), ("b", &tri)]);
                s.generalize(&env, &fi, 0, mi).unwrap();
                let sealed = crate::typ::SchemeGraph::seal(&fi);
                assert!(
                    sealed.map.len() <= 4,
                    "select lit f{i} should keep <= 4 slots, got {}",
                    sealed.map.len()
                );
                prev = sealed.typ;
            }
            let inst = s.instantiate(&prev, 0, Level::TOP);
            s.constrain(&env, &inst, &parsed(&env, "fn(x: i64) -> i64")).unwrap();
            s.finish(&env).unwrap();
        }
    });
}

#[test]
fn contract_batches_many_calls_to_one_parameter_linearly() {
    use crate::typ::setops::IDENTITY_STEPS;
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();

        // g = |x| x
        let mg = s.mark();
        let (_gx, tgx) = var_at("_gx", 1);
        let (_gr, tgr) = var_at("_gr", 1);
        s.constrain(&env, &tgx, &tgr).unwrap();
        let g = over(&env, "fn(x: 'a) -> 'b", &[("a", &tgx), ("b", &tgr)]);
        s.generalize(&env, &g, 0, mg).unwrap();
        let g_sealed = crate::typ::SchemeGraph::seal(&g).typ;

        // f = |x| [g(x), g(x), ..] (800 calls on one untyped parameter)
        let mf = s.mark();
        let (fx, tfx) = var_at("_fx", 1);
        let (_elem, telem) = var_at("_elem", 1);
        for _ in 0..800 {
            let inst = s.instantiate(&g_sealed, 0, fx.level());
            let Type::Fn(ft) = &inst else { panic!("expected fn") };
            s.constrain(&env, &tfx, &ft.args[0].typ).unwrap();
            s.constrain(&env, &ft.rtype, &telem).unwrap();
        }
        let arr_r = Type::Array(crate::TypArc::new(telem));
        let f = over(&env, "fn(x: 'a) -> 'r", &[("a", &tfx), ("r", &arr_r)]);
        IDENTITY_STEPS.with(|c| c.set(0));
        s.generalize(&env, &f, 0, mf).unwrap();
        let steps = IDENTITY_STEPS.with(|c| c.get());
        assert!(steps <= 800, "{steps} comparisons generalizing 800 calls");
        let sealed = crate::typ::SchemeGraph::seal(&f);
        assert!(
            sealed.map.len() <= 2,
            "800 calls should collapse to <= 2 slots, got {}",
            sealed.map.len()
        );
        let inst = s.instantiate(&sealed.typ, 0, Level::TOP);
        s.constrain(&env, &inst, &parsed(&env, "fn(x: i64) -> Array<i64>")).unwrap();
        s.finish(&env).unwrap();
    });
}

/// Check that the work of checking and closing a definition over one untyped
/// parameter, whose body `body` makes from a number, is no more than in
/// proportion to that number.
fn closes_in_linear_steps(what: &str, body: fn(&mut Solving, &Env, &TVar, usize)) {
    use super::LIST_STEPS;
    use crate::typ::setops::IDENTITY_STEPS;
    let steps = |n: usize| {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let m = s.mark();
            let (x, tx) = var_at("_x", 1);
            LIST_STEPS.with(|c| c.set(0));
            IDENTITY_STEPS.with(|c| c.set(0));
            body(&mut s, &env, &x, n);
            let f = over(&env, "fn(x: 'a) -> null", &[("a", &tx)]);
            s.generalize(&env, &f, 0, m).unwrap();
            LIST_STEPS.with(|c| c.get()) + IDENTITY_STEPS.with(|c| c.get())
        })
    };
    let (few, many) = (steps(200), steps(800));
    assert!(few > 200, "{what}: nothing was counted ({few})");
    assert!(many < few * 6, "{what}: {few} steps at 200, {many} at 800")
}

fn field_of(s: &mut Solving, env: &Env, of: &TVar, field: &str) -> TVar {
    let (out, tout) = var_at("_out", 1);
    let field = ArcStr::from(field);
    s.watch(env, &Type::TVar(of.clone()), Use::Field { field, out: tout, write: false })
        .unwrap();
    out
}

#[test]
fn many_reads_of_one_parameter_close_in_linear_steps() {
    closes_in_linear_steps("one field read many times", |s, env, x, n| {
        for _ in 0..n {
            field_of(s, env, x, "a");
        }
    });
    closes_in_linear_steps("many fields", |s, env, x, n| {
        for i in 0..n {
            field_of(s, env, x, &format!("a{i}"));
        }
    });
    closes_in_linear_steps("many calls of a function that reads two", |s, env, x, n| {
        let m = s.mark();
        let (r, tr) = var_at("_r", 1);
        field_of(s, env, &r, "a");
        field_of(s, env, &r, "b");
        let g = over(env, "fn(x: 'a) -> null", &[("a", &tr)]);
        s.generalize(env, &g, 0, m).unwrap();
        let g = crate::typ::SchemeGraph::seal(&g).typ;
        for _ in 0..n {
            let Type::Fn(ref ft) = s.instantiate(&g, 0, x.level()) else {
                panic!("no fn")
            };
            s.constrain(env, &Type::TVar(x.clone()), &ft.args[0].typ).unwrap()
        }
    });
    closes_in_linear_steps("a value that meets many reads", |s, env, _, n| {
        let (y, ty) = var_at("_y", 1);
        for _ in 0..n {
            field_of(s, env, &y, "a");
        }
        s.constrain(env, &parsed(env, "{a: i64}"), &ty).unwrap()
    });
    closes_in_linear_steps("two chains of reads, one as the other", |s, env, x, n| {
        let (mut a, mut b) = (x.clone(), x.clone());
        for _ in 0..n / 2 {
            a = field_of(s, env, &a, "a");
            b = field_of(s, env, &b, "a")
        }
    });
    // every call of the two chains may raise to one cell
    closes_in_linear_steps("two chains of calls, one as the other", |s, env, x, n| {
        let (_, raised) = var_at("_t", 1);
        let mut call = |f: &TVar| {
            let (r, tr) = var_at("_r", 1);
            let g =
                over(env, "fn(x: i64) -> 'r throws 't", &[("r", &tr), ("t", &raised)]);
            s.constrain(env, &Type::TVar(f.clone()), &g).unwrap();
            r
        };
        let (mut a, mut b) = (x.clone(), x.clone());
        for _ in 0..n / 2 {
            (a, b) = (call(&a), call(&b))
        }
    });
}

#[test]
fn dead_arm_over_untyped_param_refused_with_declared_helper() {
    use super::select::{Arm, Pat};
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let num = Type::Primitive(netidx_value::Typ::number());
        let single = Type::Bound(Bound::Singleton);
        let null_t = parsed(&env, "null");
        let i64_t = parsed(&env, "i64");

        // dbd = 'a: Number + Singleton |x: 'a| -> 'a x + x
        let mut s = Solving::default();
        let md = s.mark();
        let (da, tda) = var_at("a", 1);
        s.declare(&da, num.clone());
        s.declare(&da, single.clone());
        let dbd = over(&env, "fn(x: 'a) -> 'a", &[("a", &tda)]);
        s.generalize(&env, &dbd, 0, md).unwrap();
        let dbd_sealed = crate::typ::SchemeGraph::seal(&dbd).typ;

        // g = |x| { let a = select x { null as _ => 0, v => 1 }; let d = dbd(x); a }
        let mg = s.mark();
        let (x, tx) = var_at("_x", 1);
        let (v, _tv) = var_at("_v", 1);
        let sid = s.select(
            vec![
                Arm { pat: Pat::Test(null_t, Box::new(Pat::Any(None))), guarded: false },
                Arm { pat: Pat::Any(Some(v)), guarded: false },
            ],
            ArcStr::from("null_arm"),
        );
        s.select_scrutinee(sid, tx.clone());
        s.watch(&env, &tx, Use::Select(sid)).unwrap();
        let inst = s.instantiate(&dbd_sealed, 0, x.level());
        let Type::Fn(ft) = &inst else { panic!("expected fn") };
        s.constrain(&env, &tx, &ft.args[0].typ).unwrap();
        let g = over(&env, "fn(x: 'a) -> 'r", &[("a", &tx), ("r", &i64_t)]);
        s.generalize(&env, &g, 0, mg).unwrap();
        let err = s.finish(&env).unwrap_err();
        assert!(
            format!("{err:#}").contains("will never match"),
            "expected dead-arm refusal, got: {err:#}"
        );

        // Chained declared bounds `'a: Number + Singleton, 'b: 'a |x: 'b| -> 'b`
        let mut s = Solving::default();
        let md = s.mark();
        let (da, tda) = var_at("a", 1);
        let (db, tdb) = var_at("b", 1);
        s.declare(&da, num);
        s.declare(&da, single);
        s.declare(&db, tda);
        let dbd2 = over(&env, "fn(x: 'b) -> 'b", &[("b", &tdb)]);
        s.generalize(&env, &dbd2, 0, md).unwrap();
        let dbd2_sealed = crate::typ::SchemeGraph::seal(&dbd2).typ;

        let mg = s.mark();
        let (x, tx) = var_at("_x", 1);
        let (v, _tv) = var_at("_v", 1);
        let sid = s.select(
            vec![
                Arm {
                    pat: Pat::Test(parsed(&env, "null"), Box::new(Pat::Any(None))),
                    guarded: false,
                },
                Arm { pat: Pat::Any(Some(v)), guarded: false },
            ],
            ArcStr::from("null_arm_chained"),
        );
        s.select_scrutinee(sid, tx.clone());
        s.watch(&env, &tx, Use::Select(sid)).unwrap();
        let inst = s.instantiate(&dbd2_sealed, 0, x.level());
        let Type::Fn(ft) = &inst else { panic!("expected fn") };
        s.constrain(&env, &tx, &ft.args[0].typ).unwrap();
        let g = over(&env, "fn(x: 'a) -> 'r", &[("a", &tx), ("r", &i64_t)]);
        s.generalize(&env, &g, 0, mg).unwrap();
        let err = s.finish(&env).unwrap_err();
        assert!(
            format!("{err:#}").contains("will never match"),
            "expected chained declared dead-arm refusal, got: {err:#}"
        );
    });
}

#[test]
fn contract_keeps_covariant_upper_cells_with_negative_lower_occurrences_apart() {
    crate::typ::bounds::scoped(|| {
        let (env, _) = typed(&[], "null");
        let mut s = Solving::default();

        // sink_of = |a: Array<'e>| -> fn('e) -> 'e |x: 'e| x
        let ms = s.mark();
        let (_e, te) = var_at("e", 1);
        let sink_of = over(&env, "fn(a: Array<'e>) -> fn(x: 'e) -> 'e", &[("e", &te)]);
        s.generalize(&env, &sink_of, 0, ms).unwrap();
        let sink_sealed = crate::typ::SchemeGraph::seal(&sink_of).typ;

        // f = |a| { let cb1 = sink_of(a); let cb2 = sink_of(a); (cb1, cb2) }
        // Each call's result sits in its own cell's `cell_lower()` (`fn('e_i) -> 'e_i`),
        // so `'e1` and `'e2` occur negatively via `cell_lower()` and must NOT merge.
        let mf = s.mark();
        let (a, ta) = var_at("_a", 1);
        let (_cb1, tcb1) = var_at("_cb1", 1);
        let (_cb2, tcb2) = var_at("_cb2", 1);
        for tcb in [&tcb1, &tcb2] {
            let inst = s.instantiate(&sink_sealed, 0, a.level());
            let Type::Fn(ft) = &inst else { panic!("expected fn") };
            s.constrain(&env, &ta, &ft.args[0].typ).unwrap();
            s.constrain(&env, &ft.rtype, tcb).unwrap();
        }
        let f = over(
            &env,
            "fn(a: 'a) -> ('c1, 'c2)",
            &[("a", &ta), ("c1", &tcb1), ("c2", &tcb2)],
        );
        s.generalize(&env, &f, 0, mf).unwrap();
        let f_sealed = crate::typ::SchemeGraph::seal(&f).typ;

        // Calling f([1]) yields two independent closures: cb1 widens to [i64, string]
        // and cb2 widens to [i64, bool] without coupling.
        let inst = s.instantiate(&f_sealed, 0, Level::TOP);
        let call_t = parsed(
            &env,
            "fn(a: Array<i64>) -> (fn(x: string) -> [i64, string], fn(x: bool) -> [i64, bool])",
        );
        s.constrain(&env, &inst, &call_t).unwrap();
        s.finish(&env).unwrap();
    });
}

#[test]
fn one_type_asked_two_predicates_is_two_checks_left() {
    let env = Env::default();
    let array = parsed(&env, "Array<i64>");
    let asked = |p| {
        let preds = smallvec![Type::Bound(p)];
        Left::Asked(Arc::new(Asked(array.clone(), preds, literal!("a"))))
    };
    assert!(asked(Bound::Ordered).same(&asked(Bound::Ordered)));
    assert!(!asked(Bound::Ordered).same(&asked(Bound::NoError)));
}
