use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints},
};
use netidx::subscriber::Value;

const ONCE_RESURFACE_AFTER_BOTTOM: &str = r#"
{
    let mut n = 0;
    n <- select n { k if k < 6 => k + 1, _ => never() };
    let d = 10 / (n % 3);
    let f = |x: i64| x + 1;
    let is_on = once(d);
    let mut p_tup = (-1, 0); p_tup <- (n, once(d));
    let mut p_let = (-1, 0); p_let <- (n, is_on);
    let mut p_sel = (-1, 0); p_sel <- (n, select once(d) { x => x + 2 });
    let mut p_call = (-1, 0); p_call <- (n, f(once(d)));
    let mut p_map = (-1, [0]); p_map <- (n, array::map([once(d)], |x: i64| x + 3));
    let mut p_max = (-1, 0); p_max <- (n, max(once(d), 0));
    let mut ln = -1; ln <- n;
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
                Value::I64(6),
                Value::I64(6),
                Value::I64(6),
                Value::I64(6),
                Value::I64(6),
                Value::I64(6),
            ]
        ),
        _ => false,
    };
    FuseExpect::Jit
);

const TAKE_FILTER_QUEUE_RESURFACE_AFTER_BOTTOM: &str = r#"
{
    let mut n = 0;
    n <- select n { k if k < 6 => k + 1, _ => never() };
    let d = 10 / (n % 3);
    let tk = take(#n: 1, d);
    let fl = filter(d, |x: i64| x == 10 && n == 1);
    let q = queue(#clock: select n { 1 => true, _ => never() }, d);
    let mut p_tk = (-1, 0); p_tk <- (n, tk);
    let mut p_fl = (-1, 0); p_fl <- (n, fl);
    let mut p_q = (-1, 0); p_q <- (n, q);
    let mut p_tk_max = (-1, 0); p_tk_max <- (n, max(tk, 0));
    let mut p_fl_max = (-1, 0); p_fl_max <- (n, max(fl, 0));
    let mut p_q_max = (-1, 0); p_q_max <- (n, max(q, 0));
    let mut ln = -1; ln <- n;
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
                Value::I64(6),
                Value::I64(5),
                Value::I64(5),
                Value::I64(6),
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
    let mut c = 0;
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

const ONCE_TAKE_FILTER_LET_VS_INLINE: &str = r#"
{
    let mut step = 0;
    step <- select step { k if k < 6 => k + 1, _ => never() };
    let mode: [`On, `Off] = select step { 2 | 3 => `Off, _ => `On };
    let g = select mode {
        `On => select step { 0 => 7, _ => 9 },
        `Off => never()
    };
    let o_let = once(g);
    let t1_let = take(#n: 1, g);
    let fl_let = filter(g, |x: i64| x == 7);
    let mk = |x: i64| |q: i64| q + x;
    let c = select step { 5 => 100, 6 => 200, _ => 1 };
    let f = select mode { `On => mk(c), `Off => never() };
    let h = once(f);
    let mut log_o: Array<(i64, i64, i64)> = [];
    log_o <- (step, o_let, once(g)) ~ array::push(log_o, (step, o_let, once(g)));
    let mut log_t1: Array<(i64, i64, i64)> = [];
    log_t1 <- (step, t1_let, take(#n: 1, g)) ~ array::push(log_t1, (step, t1_let, take(#n: 1, g)));
    let mut log_fl: Array<(i64, i64, i64)> = [];
    log_fl <- (step, fl_let, filter(g, |x: i64| x == 7)) ~ array::push(log_fl, (step, fl_let, filter(g, |x: i64| x == 7)));
    let mut log_h: Array<(i64, i64)> = [];
    log_h <- (step, h(1)) ~ array::push(log_h, (step, h(1)));
    let mut done = -1;
    done <- step;
    select done {
        6 => (log_o, log_t1, log_fl, log_h),
        _ => never()
    }
}
"#;

run!(
    once_take_filter_let_vs_inline,
    ONCE_TAKE_FILTER_LET_VS_INLINE,
    prints("[[[i64:0, i64:7, i64:7], [i64:1, i64:7, i64:7], [i64:2, i64:7, i64:7], [i64:3, i64:7, i64:7], [i64:4, i64:7, i64:7], [i64:5, i64:7, i64:7], [i64:6, i64:7, i64:7]], [[i64:0, i64:7, i64:7], [i64:1, i64:7, i64:7], [i64:2, i64:7, i64:7], [i64:3, i64:7, i64:7], [i64:4, i64:7, i64:7], [i64:5, i64:7, i64:7], [i64:6, i64:7, i64:7]], [[i64:0, i64:7, i64:7], [i64:1, i64:7, i64:7], [i64:4, i64:7, i64:7], [i64:5, i64:7, i64:7], [i64:6, i64:7, i64:7]], [[i64:0, i64:2], [i64:1, i64:2], [i64:2, i64:2], [i64:3, i64:2], [i64:4, i64:2], [i64:5, i64:101], [i64:6, i64:201]]]");
    FuseExpect::Jit
);

const FILTER_ERR_RIDES_ON_OK: &str = r#"
{
    let mut n = 1;
    n <- select n { k if k < 5 => k + 1, _ => never() };
    let r: Result<i64, [`E1, `E2]> = select n {
        1 => error(`E1),
        2 => 0,
        3 => never(),
        4 => 0,
        _ => error(`E2)
    };
    let fe_let = filter_err(r);
    let c_let = count(fe_let);
    let c_inl = count(filter_err(r));
    let mut log: Array<(i64, i64, i64)> = [];
    log <- (n, c_let, c_inl) ~ array::push(log, (n, c_let, c_inl));
    let mut done = 0;
    done <- n;
    select done {
        5 => log,
        _ => never()
    }
}
"#;

run!(
    filter_err_rides_on_ok,
    FILTER_ERR_RIDES_ON_OK,
    prints("[[i64:1, i64:1, i64:1], [i64:2, i64:1, i64:1], [i64:4, i64:1, i64:1], [i64:5, i64:2, i64:2]]");
    FuseExpect::Jit
);

const ITERQ_REENTRY_NO_OLD_ELEMENT: &str = r#"
{
    let mut is_on = true;
    let mut clk = 0;
    let out = select is_on { true => array::iterq(#clock: clk, [10, 11, 12, 13]), false => -1 };
    clk <- out ~ clk + 1;
    is_on <- select out { 11 => false, -1 => true, _ => never() };
    let mut log: Array<i64> = [];
    log <- out ~ array::push(log, out);
    select array::len(log) { 5 => log, _ => never() }
}
"#;

run!(
    iterq_reentry_no_old_element,
    ITERQ_REENTRY_NO_OLD_ELEMENT,
    prints("[i64:10, i64:11, i64:-1, i64:12, i64:13]");
    FuseExpect::Jit
);

const QUEUE_REENTRY_NO_OLD_ELEMENT: &str = r#"
{
    let src = array::iter([10, 11, 12, 13]);
    let mut is_on = true;
    let mut clk = 0;
    let out = select is_on { true => queue(#clock: clk, src), false => -1 };
    clk <- out ~ clk + 1;
    is_on <- select out { 11 => false, -1 => true, _ => never() };
    let mut log: Array<i64> = [];
    log <- out ~ array::push(log, out);
    select array::len(log) { 5 => log, _ => never() }
}
"#;

run!(
    queue_reentry_no_old_element,
    QUEUE_REENTRY_NO_OLD_ELEMENT,
    prints("[i64:10, i64:11, i64:-1, i64:12, i64:13]");
    FuseExpect::Jit
);

const GROUP_REENTRY_NO_OLD_ELEMENT: &str = r#"
{
    let src = array::iter([10, 11, 99, 12, 13]);
    let mut is_on = true;
    let out = select is_on {
        true => array::group(src, |n, _| n == 2),
        false => [-1]
    };
    is_on <- select out {
        [10, 11] => false,
        [-1] => true,
        _ => never()
    };
    let mut log: Array<Array<i64>> = [];
    log <- out ~ array::push(log, out);
    select array::len(log) { 3 => log, _ => never() }
}
"#;

run!(
    group_reentry_no_old_element,
    GROUP_REENTRY_NO_OLD_ELEMENT,
    prints("[[i64:10, i64:11], [i64:-1], [i64:12, i64:13]]");
    FuseExpect::Jit
);
