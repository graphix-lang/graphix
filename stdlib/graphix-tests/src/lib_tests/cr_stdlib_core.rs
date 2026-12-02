use anyhow::Result;
use graphix_package_core::{run, testing::FuseExpect};
use netidx::subscriber::Value;

const ONCE_RESURFACE_AFTER_BOTTOM: &str = r#"
{
    let n = 0;
    n <- select n { k if k < 6 => k + 1, _ => never() };
    let d = 10 / (n % 3);
    let f = |x: i64| x + 1;
    let is_on = once(d);
    let p_tup = (-1, 0); p_tup <- (n, once(d));
    let p_let = (-1, 0); p_let <- (n, is_on);
    let p_sel = (-1, 0); p_sel <- (n, select once(d) { x => x + 2 });
    let p_call = (-1, 0); p_call <- (n, f(once(d)));
    let p_map = (-1, [0]); p_map <- (n, array::map([once(d)], |x: i64| x + 3));
    let p_max = (-1, 0); p_max <- (n, max(once(d), 0));
    let ln = -1; ln <- n;
    select ln {
        6 => (ln, p_tup.0, p_let.0, p_sel.0, p_call.0, p_map.0, p_max.0),
        _ => never()
    }
}
"#;

run!(
    once_resurface_after_bottom,
    ONCE_RESURFACE_AFTER_BOTTOM,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => matches!(
            &a[..],
            [
                Value::I64(6),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
            ]
        ),
        _ => false,
    };
    FuseExpect::Jit
);

const TAKE_FILTER_QUEUE_RESURFACE_AFTER_BOTTOM: &str = r#"
{
    let n = 0;
    n <- select n { k if k < 6 => k + 1, _ => never() };
    let d = 10 / (n % 3);
    let tk = take(#n: 1, d);
    let fl = filter(d, |x: i64| x == 10 && n == 1);
    let q = queue(#clock: select n { 1 => true, _ => never() }, d);
    let p_tk = (-1, 0); p_tk <- (n, tk);
    let p_fl = (-1, 0); p_fl <- (n, fl);
    let p_q = (-1, 0); p_q <- (n, q);
    let p_tk_max = (-1, 0); p_tk_max <- (n, max(tk, 0));
    let p_fl_max = (-1, 0); p_fl_max <- (n, max(fl, 0));
    let p_q_max = (-1, 0); p_q_max <- (n, max(q, 0));
    let ln = -1; ln <- n;
    select ln {
        6 => (ln, p_tk.0, p_fl.0, p_q.0, p_tk_max.0, p_fl_max.0, p_q_max.0),
        _ => never()
    }
}
"#;

run!(
    take_filter_queue_resurface_after_bottom,
    TAKE_FILTER_QUEUE_RESURFACE_AFTER_BOTTOM,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => matches!(
            &a[..],
            [
                Value::I64(6),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
                Value::I64(5),
            ]
        ),
        _ => false,
    };
    FuseExpect::Jit
);

const QUEUEFN_STANDING_ARG_NEW_SLOT: &str = r#"
{
    let c = 0;
    c <- select c { n if n < 5 => n + 1, _ => never() };
    let k = 100;
    let f = |x: i64, y: i64| -> i64 x + y;
    let q = queuefn(#clock: c, f);
    let xs = select c { n if n < 2 => [1], _ => [1, 2] };
    let rq = array::map(xs, |x| q(x, k));
    select c { 5 => rq, _ => never() }
}
"#;

run!(
    queuefn_standing_arg_new_slot,
    QUEUEFN_STANDING_ARG_NEW_SLOT,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => matches!(&a[..], [Value::I64(101), Value::I64(102)]),
        _ => false,
    };
    FuseExpect::Jit
);
