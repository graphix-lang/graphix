//! LSP `Position` ↔ char-column conversion under the negotiated
//! position encoding (UTF-16 code units or UTF-32 scalars). The compiler and the cursor helpers speak char columns, so
//! these translate at the LSP boundary; ASCII lines are a no-op.

use ahash::AHashMap;
use arcstr::ArcStr;
use graphix_types::expr::parser::lines;
use lsp_types::{Position, PositionEncodingKind};
use poolshark::local::LPooled;

/// Position encoding negotiated with the client: the UTF-16 default, or
/// UTF-32 when the client offers it (the server never picks UTF-8).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PositionEncoding {
    Utf16,
    Utf32,
}

impl PositionEncoding {
    /// Map the negotiated `PositionEncodingKind` (absent or unrecognized
    /// means the UTF-16 default) into our enum.
    pub fn from_kind(kind: Option<&PositionEncodingKind>) -> Self {
        match kind {
            Some(k) if *k == PositionEncodingKind::UTF32 => Self::Utf32,
            _ => Self::Utf16,
        }
    }
}

/// Convert an LSP `Position` to a char-column offset within its line.
/// `line_text` is the line at `position.line`, with the line terminator
/// already stripped (i.e. the same string `str::lines()` yields).
///
/// Out-of-range character offsets clamp to the end of the line, as the
/// LSP spec mandates.
pub fn position_to_char_col(
    line_text: &str,
    position: Position,
    encoding: PositionEncoding,
) -> usize {
    let target = position.character as u32;
    if target == 0 {
        return 0;
    }
    match encoding {
        PositionEncoding::Utf32 => line_text.chars().take(target as usize).count(),
        PositionEncoding::Utf16 => {
            let mut units = 0u32;
            let mut chars = 0usize;
            for c in line_text.chars() {
                let next = units + c.len_utf16() as u32;
                if next > target {
                    break;
                }
                units = next;
                chars += 1;
                if units == target {
                    break;
                }
            }
            chars
        }
    }
}

/// Build an LSP `Position` from a (line, char-column) pair; inverse of
/// `position_to_char_col`. `char_col` is clamped to the line length.
pub fn char_col_to_position(
    line_text: &str,
    line: u32,
    char_col: usize,
    encoding: PositionEncoding,
) -> Position {
    let character = match encoding {
        PositionEncoding::Utf32 => char_col.min(line_text.chars().count()) as u32,
        PositionEncoding::Utf16 => {
            line_text.chars().take(char_col).map(|c| c.len_utf16() as u32).sum()
        }
    };
    Position { line, character }
}

/// A text's lines, found once: each conversion indexes them where a
/// scan would read the text from its top.
pub struct LineIndex {
    text: ArcStr,
    /// Each line's byte range, its break left out.
    lines: LPooled<Vec<(usize, usize)>>,
}

impl LineIndex {
    pub fn new(text: &ArcStr) -> Self {
        let base = text.as_ptr() as usize;
        let mut index: LPooled<Vec<(usize, usize)>> = LPooled::take();
        index.extend(lines(text).map(|l| {
            let start = l.as_ptr() as usize - base;
            (start, start + l.len())
        }));
        Self { text: text.clone(), lines: index }
    }

    fn line(&self, line: u32) -> Option<&str> {
        self.lines.get(line as usize).map(|&(start, end)| &self.text[start..end])
    }

    /// `position_to_char_col` at `position`'s line; `None` if there is
    /// no such line.
    pub fn char_col(
        &self,
        position: Position,
        encoding: PositionEncoding,
    ) -> Option<usize> {
        Some(position_to_char_col(self.line(position.line)?, position, encoding))
    }

    /// `char_col_to_position` at `line`; `character: 0` if there is no
    /// such line.
    pub fn position(
        &self,
        line: u32,
        char_col: usize,
        encoding: PositionEncoding,
    ) -> Position {
        char_col_to_position(self.line(line).unwrap_or(""), line, char_col, encoding)
    }
}

/// The [`LineIndex`] of each text a request converts positions in,
/// built at its first conversion.
#[derive(Default)]
pub struct LineIndexes(AHashMap<usize, LineIndex>);

impl LineIndexes {
    pub fn of(&mut self, text: &ArcStr) -> &LineIndex {
        self.0.entry(text.as_ptr() as usize).or_insert_with(|| LineIndex::new(text))
    }
}

#[cfg(test)]
#[path = "position_test.rs"]
mod tests;
