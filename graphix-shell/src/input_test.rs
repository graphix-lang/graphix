use super::*;
use std::io::Cursor;

#[test]
fn non_utf8_piped_line_is_reported_and_reading_continues() {
    let mut cursor = Cursor::new(b"let a = 1\n\xff\xfe\na + 1\n".as_slice());
    assert!(matches!(
        read_piped_line(&mut cursor).unwrap(),
        Read::Signal(Signal::Success(ref s)) if s == "let a = 1\n"
    ));
    assert!(matches!(read_piped_line(&mut cursor).unwrap(), Read::BadLine(_)));
    assert!(matches!(
        read_piped_line(&mut cursor).unwrap(),
        Read::Signal(Signal::Success(ref s)) if s == "a + 1\n"
    ));
    assert!(matches!(read_piped_line(&mut cursor).unwrap(), Read::Signal(Signal::CtrlD)));
}
