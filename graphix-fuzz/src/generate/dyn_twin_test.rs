use super::*;
use crate::{Pair, check};
use std::time::Duration;

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn dyn_twins_hold_and_catch_injected_faults() {
    let timeout = Duration::from_secs(30);
    for seed in 1..=6u64 {
        let mut rng = Rng::new(seed);
        for prog in [
            gen_reload_retire_twin(&mut rng, Fault::None),
            gen_slot_delete_twin(&mut rng, Fault::None),
            gen_nested_reload_twin(&mut rng, Fault::None),
        ] {
            let d = check(&prog, timeout).await;
            assert!(d.is_none(), "seed {seed} diverged: {d:?}\n{prog}");
        }
    }
    // Verify each fault trips `Pair::Twin`
    for (fault, make) in [
        (Fault::MissedRetire, gen_reload_retire_twin as fn(&mut Rng, Fault) -> String),
        (Fault::FailedReloadRetired, gen_reload_retire_twin),
        (Fault::StaleSigImpl, gen_reload_retire_twin),
        (Fault::SlotDeleteMissedRetire, gen_slot_delete_twin),
        (Fault::MissedRetire, gen_nested_reload_twin),
    ] {
        let mut rng = Rng::new(42);
        let prog = make(&mut rng, fault);
        let d = check(&prog, timeout).await;
        assert!(
            matches!(&d, Some(d) if d.pair == Pair::Twin),
            "fault {fault:?} was not caught: {d:?}\n{prog}"
        );
    }
}
