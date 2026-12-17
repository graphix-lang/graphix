use super::*;

fn at(line: u32, character: u32) -> Position {
    Position { line, character }
}

#[test]
fn lines_break_as_lsp_does() {
    let got: Vec<&str> = lines("a\r\nb\rc\n\nd\n").collect();
    assert_eq!(got, ["a", "b", "c", "", "d", ""]);
    assert_eq!(lines("").collect::<Vec<_>>(), [""]);
    let index = LineIndex::new(&arcstr::literal!("x\n"));
    assert_eq!(index.char_col(at(1, 0), PositionEncoding::Utf16), Some(0));
    assert_eq!(index.char_col(at(2, 0), PositionEncoding::Utf16), None);
    let index = LineIndex::new(&ArcStr::from("a\r\nb𝒜c\rd"));
    assert_eq!(index.position(1, 2, PositionEncoding::Utf16), at(1, 3));
    assert_eq!(index.char_col(at(2, 1), PositionEncoding::Utf32), Some(1));
    assert_eq!(index.position(5, 2, PositionEncoding::Utf16), at(5, 0));
}

#[test]
fn ascii_all_encodings_equivalent() {
    let line = "let x = 1";
    for enc in [PositionEncoding::Utf16, PositionEncoding::Utf32] {
        for col in 0..=line.len() {
            assert_eq!(
                position_to_char_col(line, at(0, col as u32), enc),
                col,
                "encoding {:?} col {}",
                enc,
                col
            );
            assert_eq!(
                char_col_to_position(line, 0, col, enc),
                at(0, col as u32),
                "reverse encoding {:?} col {}",
                enc,
                col
            );
        }
    }
}

#[test]
fn utf16_supplementary_plane() {
    // 𝒜 (U+1D49C) is 2 UTF-16 units, 1 char.
    let line = "a𝒜b";
    // Cursor right after 𝒜: utf16 3, utf32 2 → char col 2.
    assert_eq!(position_to_char_col(line, at(0, 3), PositionEncoding::Utf16), 2);
    assert_eq!(position_to_char_col(line, at(0, 2), PositionEncoding::Utf32), 2);

    // Reverse direction.
    assert_eq!(char_col_to_position(line, 0, 2, PositionEncoding::Utf16), at(0, 3));
    assert_eq!(char_col_to_position(line, 0, 2, PositionEncoding::Utf32), at(0, 2));
}

#[test]
fn utf16_position_inside_surrogate_clamps_down() {
    // character=2 is mid surrogate pair; clamp to the boundary before.
    let line = "a𝒜b";
    assert_eq!(position_to_char_col(line, at(0, 2), PositionEncoding::Utf16), 1);
}

#[test]
fn utf16_bmp_non_ascii() {
    // ñ (U+00F1) is BMP — 1 utf16 unit, 1 char.
    let line = "señor";
    // utf16 col 4 → after "seño" → char col 4
    // utf32 col 4 → char col 4
    assert_eq!(position_to_char_col(line, at(0, 4), PositionEncoding::Utf16), 4);
    assert_eq!(position_to_char_col(line, at(0, 4), PositionEncoding::Utf32), 4);
}

#[test]
fn out_of_range_clamps_to_end() {
    let line = "abc";
    assert_eq!(position_to_char_col(line, at(0, 99), PositionEncoding::Utf16), 3);
    assert_eq!(position_to_char_col(line, at(0, 99), PositionEncoding::Utf32), 3);
}

#[test]
fn empty_line() {
    assert_eq!(position_to_char_col("", at(0, 0), PositionEncoding::Utf16), 0);
    assert_eq!(position_to_char_col("", at(0, 5), PositionEncoding::Utf16), 0);
}

#[test]
fn from_kind_default_is_utf16() {
    assert_eq!(PositionEncoding::from_kind(None), PositionEncoding::Utf16);
    assert_eq!(
        PositionEncoding::from_kind(Some(&PositionEncodingKind::UTF8)),
        PositionEncoding::Utf16
    );
    assert_eq!(
        PositionEncoding::from_kind(Some(&PositionEncodingKind::UTF32)),
        PositionEncoding::Utf32
    );
}
