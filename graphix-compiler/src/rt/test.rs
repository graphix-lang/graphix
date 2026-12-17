use super::*;

#[test]
fn gx_event_stays_small() {
    assert!(
        std::mem::size_of::<GXEvent>() <= 32,
        "GXEvent grew to {} bytes",
        std::mem::size_of::<GXEvent>()
    );
}
