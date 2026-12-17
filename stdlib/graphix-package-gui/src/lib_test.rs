use super::*;
use std::time::Duration;

#[tokio::test]
async fn a_stopped_event_loop_releases_a_queued_stop() {
    let (stop_tx, stop_rx) = oneshot::channel();
    let (done_tx, mut done_rx) = oneshot::channel();
    done_tx.send(()).unwrap();
    tokio::time::timeout(
        Duration::from_millis(100),
        wait_for_stop(stop_rx, &mut done_rx),
    )
    .await
    .expect("clear waited for a stopped event loop");
    assert!(stop_tx.is_closed());
}

#[test]
fn stop_only_ends_its_own_session() {
    let s1 = GuiSessionId::new();
    let s2 = GuiSessionId::new();
    assert!(stop_matches(s1, s1, None));
    assert!(!stop_matches(s2, s1, None));
    let (tx, rx) = oneshot::channel();
    assert!(stop_matches(s1, s1, Some(&tx)));
    assert!(!stop_matches(s2, s1, Some(&tx)));
    drop(rx);
    assert!(!stop_matches(s1, s1, Some(&tx)));
}
