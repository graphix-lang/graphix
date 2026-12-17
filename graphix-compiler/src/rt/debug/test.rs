use super::*;
use tokio::io::AsyncWriteExt;

#[tokio::test]
async fn bounded_lines_rejects_oversized_and_handles_crlf_chunks() {
    let (mut tx, rx) = tokio::io::duplex(64);
    let mut lines = BoundedLines::new(rx, 8);
    let writer = tokio::spawn(async move {
        // Exact max (8 bytes) with \r\n split across chunks
        tx.write_all(b"12345678\r").await.unwrap();
        tx.flush().await.unwrap();
        tokio::task::yield_now().await;
        tx.write_all(b"\nok\n").await.unwrap();
        // Oversized (9 bytes) without newline
        tx.write_all(b"123456789").await.unwrap();
        tx.flush().await.unwrap();
    });
    assert_eq!(lines.next_line().await.unwrap().as_deref(), Some("12345678"));
    assert_eq!(lines.next_line().await.unwrap().as_deref(), Some("ok"));
    let err = lines.next_line().await.unwrap_err();
    assert!(format!("{err:#}").contains("exceeds maximum length"), "{err:#}");
    writer.await.unwrap();
}

#[tokio::test]
async fn send_times_out_on_stalled_peer() -> Result<()> {
    let ctx = crate::rt::GXRt::new_state()?;
    let (tx, _rx) = mpsc::channel(4);
    let gx = crate::rt::GXConfig::builder(ctx, tx).build()?.start().await?;
    let (ours, _never_read) = tokio::io::duplex(16);
    let (_etx, events) = mpsc::channel(4);
    let mut session = Session {
        attached: Attached { gx: gx.clone(), id: SessionId::new() },
        joining: None,
        show: show_type,
        out: ours,
        events,
        shown: None,
        kept: Arc::new(Mutex::new(Vec::new())),
        made: 0,
        tokens: 0,
        waits: SmallVec::new(),
        env: Env::default(),
    };
    let big = "x".repeat(128);
    let err = session.send_within(&big, Duration::from_millis(50)).await.unwrap_err();
    assert!(format!("{err:#}").contains("timed out writing"), "{err:#}");
    drop(session);
    gx.shutdown().await;
    Ok(())
}
