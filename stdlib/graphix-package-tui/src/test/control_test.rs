//! With no display running (every harness is headless) a suspend
//! request has no taker: a rising edge answers with an error at once,
//! and the level's false side asks nothing of a display.

use crate::testing::TuiTestHarness;
use anyhow::Result;

#[tokio::test(flavor = "multi_thread")]
async fn suspend_without_a_display_is_an_error() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::paragraph::{self, *};
let idle = tui::suspend(false);
let s = tui::suspend(true);
let status = select (is_err(idle), is_err(s)) {
  (false, true) => "error: [s]",
  (false, false) => "suspended",
  (true, _) => "idle errored: [idle]"
};
let result = paragraph(&status)
"#,
        100,
        10,
    )
    .await?;
    h.wait_for(|h| {
        let lines = h.render_lines()?;
        if lines.iter().any(|l| l.contains("suspended") || l.contains("idle errored")) {
            anyhow::bail!(
                "suspend(true) did not error, or suspend(false) did:\n{}",
                lines.join("\n")
            );
        }
        Ok(lines.iter().any(|l| {
            l.starts_with("error: ") && l.contains("no terminal display is running")
        }))
    })
    .await
}

/// A wait nothing outstanding can end fails when the runtime settles, not
/// at a wall deadline.
#[tokio::test(flavor = "multi_thread")]
async fn a_wait_the_program_cannot_end_fails_when_it_settles() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::paragraph::{self, *};
let result = paragraph(&"static")
"#,
    )
    .await?;
    let e = h.wait_for(|_| Ok(false)).await.unwrap_err();
    assert!(format!("{e:#}").contains("settled without an update"), "{e:#}");
    let e = h.await_update().await.unwrap_err();
    assert!(format!("{e:#}").contains("settled without an update"), "{e:#}");
    assert!(!h.next_update(std::time::Duration::from_millis(20)).await?);
    Ok(())
}

#[tokio::test]
async fn suspend_receiver_survives_an_unwinding_display() -> Result<()> {
    use futures::StreamExt;
    let control = crate::TuiControl::default();
    let e = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        let _receiver = crate::SuspendReceiver::take(&control).unwrap();
        panic!("display failure");
    }))
    .unwrap_err();
    assert_eq!(e.downcast_ref::<&str>(), Some(&"display failure"));
    let mut receiver = crate::SuspendReceiver::take(&control)?;
    assert!(crate::SuspendReceiver::take(&control).is_err());
    let (ack, done) = tokio::sync::oneshot::channel();
    control.0.suspend_tx.unbounded_send(crate::Suspend { ack })?;
    let request = receiver.rx.as_mut().unwrap().next().await.unwrap();
    let (resume, _) = tokio::sync::oneshot::channel();
    request.ack.send(Ok(resume)).unwrap();
    let _ = done.await??;
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn mouse_is_written_through_its_exported_mut_ref() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::paragraph::paragraph;
*tui::mouse <- true;
let label = "mouse=[*tui::mouse]";
let result = paragraph(&label)
"#,
    )
    .await?;
    h.wait_for(|h| Ok(h.render_lines()?.iter().any(|l| l.contains("mouse=true"))))
        .await?;
    let err = TuiTestHarness::new(
        r#"
use tui::paragraph::paragraph;
tui::mouse <- true;
let result = paragraph(&"x")
"#,
    )
    .await
    .err()
    .expect("direct write to tui::mouse must be refused");
    let msg = format!("{err:#}");
    assert!(msg.contains("belongs to module tui, not this module"), "{msg}");
    Ok(())
}

#[tokio::test]
async fn stale_exit_and_suspend_after_display_ends_do_not_affect_next_display()
-> Result<()> {
    use futures::StreamExt;
    use graphix_compiler::expr::ExprId;
    use graphix_package::Ended;

    let control = crate::TuiControl::default();
    let old_exit_top = ExprId::new();
    let display1_root = ExprId::new();

    // Display 1 starts and runs.
    let (stop1, mut stopped1) = tokio::sync::oneshot::channel();
    control.install_stop(Some(display1_root), stop1);
    let recv1 = crate::SuspendReceiver::take(&control)?;

    // A suspend queued while Display 1 is running, before it ends.
    let (queued_ack, queued_done) = tokio::sync::oneshot::channel();
    control.request_suspend(crate::Suspend { ack: queued_ack }).unwrap();

    // Display 1 ends via Ctrl-C (`Ended::Left`) and drops its receiver.
    control.finish(Ok(Ended::Left));
    assert!(matches!(stopped1.try_recv(), Ok(Ok(Ended::Left))));
    drop(recv1);

    // Queued suspend was refused when Display 1 ended.
    assert!(queued_done.await?.is_err());

    // A later suspend while no display is running is refused immediately.
    let (late_ack, _late_done) = tokio::sync::oneshot::channel();
    assert!(control.request_suspend(crate::Suspend { ack: late_ack }).is_err());

    // A stale `tui::exit` from before Display 1 ended is dropped.
    control.request_exit(old_exit_top);

    // Display 2 starts: it must NOT exit immediately or receive any queued suspend.
    let display2_root = ExprId::new();
    let (stop2, mut stopped2) = tokio::sync::oneshot::channel();
    control.install_stop(Some(display2_root), stop2);
    let mut recv2 = crate::SuspendReceiver::take(&control)?;
    assert!(stopped2.try_recv().is_err(), "stale exit ended Display 2");
    assert!(
        recv2.rx.as_mut().unwrap().try_recv().is_err(),
        "stale suspend leaked into Display 2"
    );

    // A suspend asked while Display 2 is running succeeds.
    let (live_ack, live_done) = tokio::sync::oneshot::channel();
    control.request_suspend(crate::Suspend { ack: live_ack }).unwrap();
    let req = recv2.rx.as_mut().unwrap().next().await.unwrap();
    let (resume, _) = tokio::sync::oneshot::channel();
    req.ack.send(Ok(resume)).unwrap();
    assert!(live_done.await?.is_ok());

    // End Display 2, then verify a fresh expression's own first-cycle exit still works.
    drop(recv2);
    let display3_root = ExprId::new();
    control.request_exit(display3_root);
    let (stop3, mut stopped3) = tokio::sync::oneshot::channel();
    control.install_stop(Some(display3_root), stop3);
    assert!(matches!(stopped3.try_recv(), Ok(Ok(Ended::Requested))));
    Ok(())
}
