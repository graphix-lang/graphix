use crate::{
    position::{PositionEncoding, char_col_to_position},
    state::ServerState,
    uri::canonical_uri_path,
};
use anyhow::Result;
use graphix_types::expr::{
    format::{FormatConfig, Refused, SourceKind, format_source},
    parser::lines,
};
use lsp_types::{DocumentFormattingParams, Position, Range, TextEdit};

/// The edit that turns `text` into its formatted form: none when it is
/// formatted already, else one that replaces the whole document.
fn edits(
    kind: SourceKind,
    text: &str,
    cfg: &FormatConfig,
    encoding: PositionEncoding,
) -> Result<Vec<TextEdit>> {
    let formatted = format_source(kind, text, cfg)?;
    if *formatted == text {
        return Ok(vec![]);
    }
    let (line, last_line) = lines(text).enumerate().last().unwrap_or((0, ""));
    let end =
        char_col_to_position(last_line, line as u32, last_line.chars().count(), encoding);
    let range = Range { start: Position { line: 0, character: 0 }, end };
    Ok(vec![TextEdit { range, new_text: formatted.to_string() }])
}

/// `Err` when the formatter refused its own output or `graphixfmt.json`
/// is malformed. A document that does not parse has nothing to format,
/// and its diagnostics say why.
pub fn handle(
    state: &ServerState,
    params: DocumentFormattingParams,
) -> Result<Option<Vec<TextEdit>>> {
    let Some(path) = canonical_uri_path(&params.text_document.uri) else {
        return Ok(None);
    };
    let Some(doc) = state.documents.get(&path) else {
        return Ok(None);
    };
    let kind = SourceKind::of_path(&path);
    let cfg = FormatConfig::for_file(&path)?;
    match edits(kind, &doc.text, &cfg, state.position_encoding) {
        Ok(edits) => Ok(Some(edits)),
        Err(e) if e.is::<Refused>() => Err(e),
        Err(_) => Ok(None),
    }
}

#[cfg(test)]
mod tests {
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
}
