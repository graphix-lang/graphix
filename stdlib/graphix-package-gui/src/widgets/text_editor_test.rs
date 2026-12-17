use super::*;

#[test]
fn rewritten_editor_clamps_utf8_and_selection() {
    let editor = text_editor::Content::with_text("a\né");
    let pos = |line, column| Position { line, column };
    for (cursor, expected) in [
        (
            Cursor { position: pos(5, 8), selection: Some(pos(0, 0)) },
            Cursor { position: pos(1, 2), selection: None },
        ),
        (
            Cursor { position: pos(1, 1), selection: None },
            Cursor { position: pos(1, 0), selection: None },
        ),
        (
            Cursor { position: pos(0, 1), selection: Some(pos(1, 1)) },
            Cursor { position: pos(0, 1), selection: None },
        ),
        (
            Cursor { position: pos(0, 1), selection: Some(pos(1, 2)) },
            Cursor { position: pos(0, 1), selection: Some(pos(1, 2)) },
        ),
    ] {
        assert_eq!(clamp_cursor(&editor, cursor), expected);
    }
    let editor = text_editor::Content::new();
    assert_eq!(
        clamp_cursor(&editor, Cursor { position: pos(2, 3), selection: None }).position,
        pos(0, 0)
    );
}
