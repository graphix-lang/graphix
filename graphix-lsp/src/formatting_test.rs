use super::*;

#[test]
fn replaces_the_whole_document() {
    let text = "let  x=1;\nlet s = \"é\"";
    let got = edits(
        SourceKind::Program,
        text,
        &FormatConfig::default(),
        PositionEncoding::Utf16,
    )
    .unwrap();
    assert_eq!(got.len(), 1);
    assert_eq!(got[0].new_text, "let x = 1;\nlet s = \"é\"\n");
    assert_eq!(got[0].range.start, Position { line: 0, character: 0 });
    assert_eq!(got[0].range.end, Position { line: 1, character: 11 });
}

#[test]
fn a_trailing_newline_ends_the_range_on_the_next_line() {
    let got = edits(
        SourceKind::Program,
        "let  x=1\n",
        &FormatConfig::default(),
        PositionEncoding::Utf16,
    );
    assert_eq!(got.unwrap()[0].range.end, Position { line: 1, character: 0 });
}

/// A lone "\r" ends a line for the client, so the range covers every one.
#[test]
fn lone_carriage_returns_end_lines() {
    let got = edits(
        SourceKind::Program,
        "let x = 1;\rlet y = 2;\rx + y\r",
        &FormatConfig::default(),
        PositionEncoding::Utf16,
    );
    assert_eq!(got.unwrap()[0].range.end, Position { line: 3, character: 0 });
}

#[test]
fn formatted_text_needs_no_edit() {
    let got = edits(
        SourceKind::Interface,
        "val v: i64\n",
        &FormatConfig::default(),
        PositionEncoding::Utf16,
    );
    assert!(got.unwrap().is_empty());
}

#[test]
fn unparseable_text_is_an_error_the_handler_swallows() {
    let got = edits(
        SourceKind::Program,
        "let x = ",
        &FormatConfig::default(),
        PositionEncoding::Utf16,
    );
    assert!(got.unwrap_err().downcast_ref::<Refused>().is_none());
}
