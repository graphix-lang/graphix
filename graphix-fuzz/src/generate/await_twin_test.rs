use super::*;

/// The model: a fire from before the run is not the run's, one from
/// its trigger's cycle is, the latest unread fire is taken at an
/// entry, and one fire completes one await.
#[test]
fn the_model_follows_the_rule() {
    let two = [Step::Await, Step::Await];
    // fires at 3 and 9; the run starts at 5: the first await waits for 9
    assert_eq!(run(&[3, 9], 5, &[Step::Await], Fault::None).unwrap().1, [9]);
    // a fire in the trigger's cycle is the run's
    assert_eq!(run(&[5, 9], 5, &[Step::Await], Fault::None).unwrap().1, [5]);
    // a wait until 12 leaves 7 and 9 unread: the latest is taken
    let waited = [Step::Wait(7), Step::Await];
    assert_eq!(run(&[7, 9, 20], 5, &waited, Fault::None).unwrap().1, [9]);
    // two awaits take two fires, and one fire leaves the second waiting
    assert_eq!(run(&[6, 7], 5, &two, Fault::None).unwrap().1, [6, 7]);
    assert!(run(&[6], 5, &two, Fault::None).is_none());
    // the faults say otherwise
    assert_eq!(run(&[3, 9], 5, &[Step::Await], Fault::Leftover).unwrap().1, [3]);
    assert_eq!(run(&[6, 9], 5, &two, Fault::Shared).unwrap().1, [6, 6]);
}
