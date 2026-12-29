use super::*;

/// The shapes the rule turns on are all drawn: a shadowed read, a
/// lambda and a writer made in the block, a nested block, a constant
/// the event fires, a call of two arguments, an arm a live read wakes
/// over a constant, and every clock form.
#[test]
fn on_twin_shapes_are_drawn() {
    let mut rng = Rng::new(7);
    const N: usize = 400;
    let mut seen = [0usize; 11];
    for _ in 0..N {
        let p = gen_on_twin(&mut rng);
        let on = p.lines().find(|l| l.starts_with("  let va = ")).unwrap();
        let hand = p.lines().find(|l| l.starts_with("  let vb = ")).unwrap();
        let marks = [
            on.contains("|q"),
            on.matches("on ").count() > 1,
            on.contains("on let "),
            on.contains("live("),
            on.contains("*r"),
            hand.contains("~! *r_at"),
            hand.contains("let rr = r"),
            hand.contains("let lit"),
            on.contains("h2("),
            on.contains("select (live("),
            ["x", "y", "late", "c"].iter().any(|v| on.contains(&format!("let {v} ="))),
        ];
        for (n, m) in seen.iter_mut().zip(marks) {
            *n += m as usize
        }
    }
    for (i, n) in seen.iter().enumerate() {
        assert!(n * 100 / N >= 10, "shape {i} in only {n}/{N}")
    }
    // Independent `Hand` oracle shapes: waking-arm derefs/borrows/0-arg/byref-deref/
    // indexed-place/defaults, nested `on` calls to outer lambdas, select inside
    // lambdas, external HOFs, nested `on` trigger in lambdas, `fresh` and `seq`
    // inside `on`, 0-arg live-capture calls in arms (statement and arm-value),
    // late references, live re-firing references, escaped lambdas, live refs in
    // outer block lambdas, waking-arm `&rows2[i]` writes, and called defaults.
    let mut rng = Rng::new(19);
    let mut new_seen = [0usize; 22];
    for _ in 0..N {
        let p = gen_on_twin(&mut rng);
        let on = p.lines().find(|l| l.starts_with("  let va = ")).unwrap();
        let hand = p.lines().find(|l| l.starts_with("  let vb = ")).unwrap();
        if hand.contains("let rr = r") {
            continue;
        }
        let marks = [
            hand.contains("uniq(aw"),
            on.contains("{ let p = &x; *p }"),
            on.contains("array::map([&x]"),
            on.contains("&(*rs).v"),
            on.contains("(*rq).v"),
            on.contains(" = || "),
            on.contains("|#d = "),
            on.contains("hof_a("),
            on.contains("on let tv = rd_t(0)"),
            on.contains("fresh j { rd_f(&x) }"),
            on.contains("|q") && on.contains("select (q"),
            on.contains("live0()"),
            on.contains("late_ref(r)"),
            on.contains("live(y) ~ &x"),
            on.contains("fresh let fv = rfe("),
            hand.contains("any(p_at") && hand.contains("(#d:"),
            on.contains("0 => live0()"),
            on.contains("*(live(rk))"),
            on.contains("&rows2[c % 2]"),
            on.contains("seq k {") || on.contains("seq j {"),
            on.contains("once(on k { |p: &i64| *p })"),
            on.contains("once(on k { |q: i64| q + *ry })"),
        ];
        for (n, m) in new_seen.iter_mut().zip(marks) {
            *n += m as usize;
        }
    }
    for (i, n) in new_seen.iter().enumerate() {
        assert!(*n >= 20, "independent oracle shape {i} in only {n}/{N}");
    }
}

/// Independent `Hand` oracle holds on waking-arm derefs/borrows/0-arg/defaults,
/// nested `on` blocks calling outer deref lambdas, HOFs, nested triggers, and
/// `fresh` inside `on`, and catches `Fault::StaleWake` and `Fault::OuterClock`.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn on_twin_independent_oracle_covers_wakes_and_nested_clocks() {
    use crate::{Pair, check};
    use std::time::Duration;

    let timeout = Duration::from_secs(60);
    let mut rng = Rng::new(0x045f);
    for _ in 0..80 {
        let p = gen_on_twin(&mut rng);
        let d = check(&p, timeout).await;
        assert!(d.is_none(), "on twin diverged: {d:?}\n{p}");
    }
    for (fault, least) in [(Fault::StaleWake, 8), (Fault::OuterClock, 4)] {
        let mut rng = Rng::new(0x0460);
        let mut caught = 0;
        for _ in 0..48 {
            let p = gen_on_twin_faulty(&mut rng, fault);
            if matches!(check(&p, timeout).await, Some(d) if d.pair == Pair::Twin) {
                caught += 1;
            }
        }
        assert!(caught >= least, "{fault:?} caught in only {caught}/48");
    }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
#[ignore]
async fn on_twin_soak_300_seeds() {
    use crate::check;
    use std::time::Duration;

    let timeout = Duration::from_secs(60);
    let mut rng = Rng::new(0x1228_0450);
    let mut set = tokio::task::JoinSet::new();
    for seed in 0..300usize {
        let p = gen_on_twin(&mut rng);
        set.spawn(async move { (seed, check(&p, timeout).await, p) });
        if set.len() >= 4 {
            let (seed, d, p) = set.join_next().await.unwrap().unwrap();
            assert!(d.is_none(), "on twin seed {seed} diverged: {d:?}\n{p}");
        }
    }
    while let Some(res) = set.join_next().await {
        let (seed, d, p) = res.unwrap();
        assert!(d.is_none(), "on twin seed {seed} diverged: {d:?}\n{p}");
    }
}

/// Untaken select arms holding 0-arg calls, `?`, `1/0`, and `&mut <const>`
/// appear in generated on twins, hold cleanly, and `Fault::HoistUntaken`
/// trips `Pair::Twin`.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn on_twin_untaken_arms_hold_and_catch_hoist_fault() {
    use crate::{Pair, check};
    use std::time::Duration;

    let mut rng = Rng::new(0x0a77);
    let mut seen = [0usize; 4];
    let mut hold_progs = Vec::new();
    for _ in 0..200 {
        let p = gen_on_twin(&mut rng);
        let on = p.lines().find(|l| l.starts_with("  let va = ")).unwrap();
        let marks = [
            on.contains("booma()"),
            on.contains("cast<i64>(\"bad\")?"),
            on.contains("1 / 0"),
            on.contains("&mut 0"),
        ];
        for (c, m) in seen.iter_mut().zip(marks) {
            *c += m as usize;
        }
        if hold_progs.len() < 8 && marks.iter().any(|&m| m) {
            hold_progs.push(p);
        }
    }
    for (i, c) in seen.iter().enumerate() {
        assert!(*c >= 8, "untaken kind {i} in only {c}/200");
    }
    let timeout = Duration::from_secs(60);
    for p in &hold_progs {
        let d = check(p, timeout).await;
        assert!(d.is_none(), "untaken on twin diverged: {d:?}\n{p}");
    }
    let mut rng = Rng::new(0x0a78);
    let mut caught = 0;
    for _ in 0..32 {
        let p = gen_on_twin_faulty(&mut rng, Fault::HoistUntaken);
        if matches!(check(&p, timeout).await, Some(d) if d.pair == Pair::Twin) {
            caught += 1;
        }
    }
    assert!(caught >= 4, "Fault::HoistUntaken caught in only {caught}/32");
}

/// A naming twin holds, and one whose other side reads the reference live trips
/// `Pair::Twin`, so what a late read gives is compared.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_reference_reads_the_same_under_any_name() {
    use crate::{Pair, check};
    use std::time::Duration;

    let timeout = Duration::from_secs(60);
    let mut rng = Rng::new(0x0d104);
    let (mut held, mut caught) = (0, 0);
    while held < 12 {
        let p = gen_on_twin(&mut rng);
        if p.contains("let rr = r") {
            let d = check(&p, timeout).await;
            assert!(d.is_none(), "naming twin diverged: {d:?}\n{p}");
            held += 1
        }
    }
    for _ in 0..32 {
        let p = gen_on_twin_faulty(&mut rng, Fault::LiveNamed);
        if matches!(check(&p, timeout).await, Some(d) if d.pair == Pair::Twin) {
            caught += 1
        }
    }
    assert!(caught >= 4, "Fault::LiveNamed caught in only {caught}/32");
}
