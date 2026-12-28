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
