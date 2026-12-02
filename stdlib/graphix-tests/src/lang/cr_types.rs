use graphix_package_core::{
    run,
    testing::{FuseExpect, is, refused},
};
use netidx::publisher::Value;

// An or-pattern of array and list slices over Collection unions both
// alternatives regardless of their order.
const OR_SLICE_COLLECTION_ARRAY_FIRST: &str = r#"
{
    let rest = 'c: Collection |c: 'c| select c { [h, t..] | [<h, t..>] => t, _ => never() };
    let t = rest([<10, 20, 30>]);
    array::len(t)
}
"#;

run!(
    or_slice_collection_array_first_refused,
    OR_SLICE_COLLECTION_ARRAY_FIRST,
    refused("does not contain");
    FuseExpect::None
);

const OR_SLICE_COLLECTION_LIST_FIRST: &str = r#"
{
    let rest = 'c: Collection |c: 'c| select c { [<h, t..>] | [h, t..] => t, _ => never() };
    let t = rest([10, 20, 30]);
    list::len(t)
}
"#;

run!(
    or_slice_collection_list_first_refused,
    OR_SLICE_COLLECTION_LIST_FIRST,
    refused("does not contain");
    FuseExpect::None
);

// A partial struct pattern inside a slice or list pattern completes against
// an applied constructor's element type.
const PARTIAL_STRUCT_IN_CTOR_SLICE: &str = r#"
{
    let fa = 'c: Collection |c: 'c<{a: i64, b: i64}>| select c { [{a, ..}, ..] => a, _ => 0 };
    let fl = 'c: Collection |c: 'c<{a: i64, b: i64}>| select c { [<{a, ..}, ..>] => a, _ => 0 };
    let ft = 'c: Collection |p: ('c<{a: i64, b: i64}>, i64)| select p {
        ([{a, ..}, ..], n) => a + n,
        ([<{a, ..}, ..>], n) => a * n,
        _ => 0
    };
    (
        fa([{a: 1, b: 2}]),
        fa([<{a: 3, b: 4}>]),
        fl([{a: 1, b: 2}]),
        fl([<{a: 3, b: 4}>]),
        ft(([{a: 5, b: 6}], 10)),
        ft(([<{a: 5, b: 6}>], 10))
    )
}
"#;

run!(
    partial_struct_in_ctor_slice,
    PARTIAL_STRUCT_IN_CTOR_SLICE,
    is(Value::Array(
        [
            Value::I64(1),
            Value::I64(0),
            Value::I64(0),
            Value::I64(3),
            Value::I64(15),
            Value::I64(50),
        ]
        .into_iter()
        .collect()
    ));
    FuseExpect::Jit
);

// A partial struct pattern inside an abstract payload completes against the
// declared representation, never against the scrutinee.
const PARTIAL_STRUCT_UNDER_ABSTRACT: &str = r#"
{
    type W = Abstract<{a: i64, b: i64}>;
    let w = W({a: 1, b: 2});
    let W({a: a1, ..}) = w;
    let (W({a: a2, ..}), _) = (w, 1);
    let f_any = |x: Any| select x { W({a, ..}) => a, _ => 0 };
    let f_unann = |x| select x { W({a, ..}) => a };
    let f_union_any = |x: [((W, i64), i64), (Any, i64)]| select x {
        [((W, i64), i64), (Any, i64)] as ((W({a, ..}), _), n) => a + n,
        _ => 0
    };
    (a1, a2, f_any(w), f_unann(w), f_union_any(((w, 0), 10)))
}
"#;

run!(
    partial_struct_under_abstract,
    PARTIAL_STRUCT_UNDER_ABSTRACT,
    is(Value::Array(
        [
            Value::I64(1),
            Value::I64(1),
            Value::I64(1),
            Value::I64(1),
            Value::I64(11),
        ]
        .into_iter()
        .collect()
    ));
    FuseExpect::Jit
);
