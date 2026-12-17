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
#[path = "formatting_test.rs"]
mod tests;
