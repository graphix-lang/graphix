use super::*;
use std::{cell::Cell, panic::panic_any};

#[test]
fn an_unpresented_frame_drops_before_unwinding_resumes() {
    struct Frame<'a>(&'a Cell<Option<bool>>);
    impl Drop for Frame<'_> {
        fn drop(&mut self) {
            self.0.set(Some(std::thread::panicking()));
        }
    }
    let unwinding = Cell::new(None);
    let panic = catch_unwind(AssertUnwindSafe(|| {
        draw_frame(Frame(&unwinding), |_| panic_any(42_u8));
    }))
    .unwrap_err();
    assert_eq!(panic.downcast_ref::<u8>(), Some(&42));
    assert_eq!(unwinding.get(), Some(false));
}

#[test]
fn redraw_waits_for_the_cursor_deadline_unless_dirty() {
    let now = Instant::now();
    let blink = now + Duration::from_millis(500);
    assert_eq!(redraw_deadline(false, Some(blink), now), Some(blink));
    assert_eq!(redraw_deadline(true, Some(blink), now), Some(now));
    assert_eq!(redraw_deadline(false, None, now), None);
    assert!(redraw_deadline(false, Some(now), blink).unwrap() <= blink);
}

#[test]
fn a_failed_window_does_not_skip_later_windows() {
    let bids = [BindId::new(), BindId::new(), BindId::new()];
    let mut visited = 0;
    let result = open_windows(&bids, |bid| {
        assert_eq!(bid, bids[visited]);
        visited += 1;
        if visited == 2 { Ok(()) } else { anyhow::bail!("window {visited}") }
    });
    assert_eq!(visited, 3);
    assert_eq!(result.unwrap_err().to_string(), "window 1");
    assert!(open_windows(&bids, |_| Ok(())).is_ok());
}
