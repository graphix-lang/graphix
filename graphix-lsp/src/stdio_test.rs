use super::*;
use std::io::Cursor;

#[test]
fn rejects_oversized_content_length() {
    for raw in [
        "Content-Length: 9999999999999999999\r\n\r\n",
        "Content-Length: 100000000000\r\n\r\n",
        &format!("Content-Length: {}\r\n\r\n", MAX_FRAME_BYTES + 1),
    ] {
        let mut cur = Cursor::new(raw.as_bytes());
        let (mut hdr, mut body) = (Vec::new(), Vec::new());
        let err = read_frame(&mut cur, &mut hdr, &mut body).unwrap_err();
        assert_eq!(err.kind(), ErrorKind::InvalidData, "for {raw:?}: {err}");
        assert_eq!(body.capacity(), 0);
    }
}

#[test]
fn rejects_oversized_header_line() {
    let mut data = vec![b'X'; MAX_HEADER_LINE + 64];
    data.extend_from_slice(b"\r\n\r\n");
    let mut cur = Cursor::new(data);
    let (mut hdr, mut body) = (Vec::new(), Vec::new());
    let err = read_frame(&mut cur, &mut hdr, &mut body).unwrap_err();
    assert_eq!(err.kind(), ErrorKind::InvalidData);
    assert!(hdr.len() <= MAX_HEADER_LINE);
}

#[test]
fn rejects_too_many_headers() {
    let mut raw = String::new();
    for i in 0..=MAX_HEADERS {
        raw.push_str(&format!("X-H-{i}: v\r\n"));
    }
    raw.push_str("Content-Length: 2\r\n\r\n{}");
    let mut cur = Cursor::new(raw.as_bytes());
    let (mut hdr, mut body) = (Vec::new(), Vec::new());
    let err = read_frame(&mut cur, &mut hdr, &mut body).unwrap_err();
    assert_eq!(err.kind(), ErrorKind::InvalidData);
}

#[test]
fn truncated_large_content_length_returns_eof_without_huge_alloc() {
    let raw = format!("Content-Length: {MAX_FRAME_BYTES}\r\n\r\n");
    let mut cur = Cursor::new(raw.as_bytes());
    let (mut hdr, mut body) = (Vec::new(), Vec::new());
    let err = read_frame(&mut cur, &mut hdr, &mut body).unwrap_err();
    assert_eq!(err.kind(), ErrorKind::UnexpectedEof);
    assert!(
        body.capacity() <= INITIAL_BODY_RESERVE * 2,
        "unexpectedly large reserve: {}",
        body.capacity()
    );
}

#[test]
fn reads_valid_frame() {
    let payload = br#"{"jsonrpc":"2.0","method":"exit"}"#;
    let mut raw = format!("Content-Length: {}\r\n\r\n", payload.len()).into_bytes();
    raw.extend_from_slice(payload);
    let mut cur = Cursor::new(raw);
    let (mut hdr, mut body) = (Vec::new(), Vec::new());
    assert!(read_frame(&mut cur, &mut hdr, &mut body).unwrap());
    assert_eq!(body.as_slice(), payload);
    assert!(!read_frame(&mut cur, &mut hdr, &mut body).unwrap());
}
