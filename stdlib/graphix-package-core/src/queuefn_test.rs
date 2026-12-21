use crate::{run, testing::prints};

run!(
    queuefn_release_kept_across_sleep_in_release_cycle,
    r#"{
        let mut c = 0;
        c <- select c { n if n < 10 => n + 1, _ => never() };
        let trig: Any = select c { 2 => null, 7 => null, _ => never() };
        let mut calls = "";
        let q = queuefn(#clock: trig, |x: i64| -> i64 {
            calls <- x ~ "[calls][x],";
            x
        });
        let mode = uniq(select c { n if n < 2 => `On, n if n < 5 => `Off, _ => `On });
        let x = select c { 0 => 10, 1 => 11, 5 => 15, _ => never() };
        let _ = select mode { `On => q(x), `Off => never() };
        select c { 10 => calls, _ => never() }
    }"#,
    prints(r#""10,11,15,""#)
);

run!(
    queuefn_release_kept_across_sleep_in_landing_cycle,
    r#"{
        let mut c = 0;
        c <- select c { n if n < 10 => n + 1, _ => never() };
        let trig: Any = select c { 2 => null, 7 => null, _ => never() };
        let mut calls = "";
        let q = queuefn(#clock: trig, |x: i64| -> i64 {
            calls <- x ~ "[calls][x],";
            x
        });
        let mode = uniq(select c { n if n < 3 => `On, n if n < 5 => `Off, _ => `On });
        let x = select c { 0 => 10, 1 => 11, 5 => 15, _ => never() };
        let _ = select mode { `On => q(x), `Off => never() };
        select c { 10 => calls, _ => never() }
    }"#,
    prints(r#""10,11,15,""#)
);

run!(
    queuefn_release_one_cycle_blink_no_double_delivery,
    r#"{
        let mut c = 0;
        c <- select c { n if n < 10 => n + 1, _ => never() };
        let trig: Any = select c { 2 => null, 7 => null, _ => never() };
        let mut calls = "";
        let q = queuefn(#clock: trig, |x: i64| -> i64 {
            calls <- x ~ "[calls][x],";
            x
        });
        let mode = uniq(select c { 2 => `Off, _ => `On });
        let x = select c { 0 => 10, 1 => 11, 5 => 15, _ => never() };
        let _ = select mode { `On => q(x), `Off => never() };
        select c { 10 => calls, _ => never() }
    }"#,
    prints(r#""10,11,15,""#)
);

run!(
    queuefn_standing_arg_after_bottom,
    r#"{
        let mut c = 0;
        c <- select c { n if n < 4 => n + 1, _ => never() };
        let f = |x: i64, y: i64| -> (i64, i64) (x, y);
        let q = queuefn(#clock: c, f);
        let x = 5;
        let y: [i64, null] = select c { 0 => null, 2 => 7, _ => never() };
        let rd = f(x, y$);
        let rq = q(x, y$);
        let mut ld = "";
        ld <- rd ~ "[ld][rd];";
        let mut lq = "";
        lq <- rq ~ "[lq][rq];";
        select c { 4 => (ld, lq, ld == lq), _ => never() }
    }"#,
    prints(r#"["(5, 7);", "(5, 7);", true]"#)
);

run!(
    queuefn_standing_arg_in_late_arm,
    r#"{
        let mut c = 0;
        c <- select c { n if n < 6 => n + 1, _ => never() };
        let f = |x: i64, y: i64| -> (i64, i64) (x, y);
        let q = queuefn(#clock: c, f);
        let mode = uniq(select c { n if n < 2 => `A, _ => `B });
        let rd = select mode { `B => f(c, 2), `A => never() };
        let rq = select mode { `B => q(c, 2), `A => never() };
        let mut ld = "";
        ld <- rd ~ "[ld][rd];";
        let mut lq = "";
        lq <- rq ~ "[lq][rq];";
        select c { 6 => (ld == lq, lq), _ => never() }
    }"#,
    prints(r#"[true, "(2, 2);(3, 2);(4, 2);(5, 2);"]"#)
);

run!(
    queuefn_moved_arg_reaches_f_after_wake,
    r#"{
        let mut c = 0;
        c <- select c { n if n < 8 => n + 1, _ => never() };
        let f = |x: i64, y: i64| -> (i64, i64) (x, y);
        let q = queuefn(#clock: c, f);
        let mut k = 1;
        k <- select c { 3 => 2, _ => never() };
        let mode = uniq(select c { n if n < 2 => `On, n if n < 5 => `Off, _ => `On });
        let rd = select mode { `On => f(c, k), `Off => never() };
        let rq = select mode { `On => q(c, k), `Off => never() };
        let mut ld = "";
        ld <- rd ~ "[ld][rd];";
        let mut lq = "";
        lq <- rq ~ "[lq][rq];";
        select c { 8 => (ld == lq, lq), _ => never() }
    }"#,
    prints(r#"[true, "(0, 1);(1, 1);(5, 2);(6, 2);(7, 2);"]"#)
);

run!(
    queuefn_seq_step_paid_and_unpaid,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 30 => n + 1, _ => never() };
        let go = select step { 1 | 10 | 20 => step, _ => never() };
        let q2 = queuefn(#clock: step, |y: i64| -> i64 y + 1);
        let r = seq go { let a = q2(go); let b = q2(a); let d = q2(b); (a, b, d) };
        let mut log_paid = "";
        log_paid <- r ~ "[log_paid][r];";
        let t = select step { n if n < 4 => n, _ => never() };
        let qf = queuefn(#clock: never(), |x: i64| -> i64 x * 10);
        let ru = seqq t { qf(t) };
        let mut log_unpaid = "";
        log_unpaid <- ru ~ "[log_unpaid][ru],";
        select step { 30 => (log_paid, log_unpaid), _ => never() }
    }"#,
    prints(r#"["(2, 3, 4);(11, 12, 13);(21, 22, 23);", "0,"]"#)
);

run!(
    queuefn_seqq_paid_answers_each_run,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 35 => n + 1, _ => never() };
        let t = select step { n if n <= 6 => n, _ => never() };
        let qf = queuefn(#clock: step, |x: i64| -> i64 x * 10);
        let r = seqq t { qf(t) };
        let mut log = "";
        log <- r ~ "[log][r],";
        select step { 35 => log, _ => never() }
    }"#,
    prints(r#""0,10,20,30,40,50,60,""#)
);
