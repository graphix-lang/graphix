//! Where a failed check says its error is. A parse error carries a
//! `ParserContext`; a compile error an `ErrorSite` (the expression it
//! arose in) under any number of `ErrorContext`s.

use crate::text::zero_based;
use graphix_types::{
    SourcePosition,
    expr::{ErrorContext, ErrorSite, ParserContext, Source, Told, WrittenAt, parser},
};
use lsp_types::Position;
use std::path::PathBuf;

#[derive(Debug, Clone, Default)]
pub struct ErrorLocation {
    pub position: Option<Position>,
    /// Where the erring expression ends; a parse error is a point.
    pub end: Option<Position>,
    pub file: Option<PathBuf>,
}

/// The most specific position in the chain. `downcast_ref` finds the
/// outermost context of a type, so an error wrapped without `At::at`
/// falls back to the outermost `ErrorContext`.
pub fn error_location(err: &anyhow::Error) -> ErrorLocation {
    if let Some(site) = err.downcast_ref::<ErrorSite>() {
        let e = site.expr();
        return location(&e.ori.source, e.pos, e.end);
    }
    if let Some(pc) = err.downcast_ref::<ParserContext>() {
        return location(&pc.ori.source, pc.pos, WrittenAt::NOWHERE);
    }
    match err.downcast_ref::<ErrorContext>() {
        Some(c) => location(&c.expr().ori.source, c.expr().pos, c.expr().end),
        None => ErrorLocation::default(),
    }
}

fn location(source: &Source, pos: SourcePosition, end: WrittenAt) -> ErrorLocation {
    let file = match source {
        Source::File(p) => Some(p.clone()),
        _ => None,
    };
    let end = end.get().map(zero_based);
    ErrorLocation { position: Some(zero_based(pos)), end, file }
}

/// The chain's leaf is the human-readable failure text, a parse failure's
/// without the position and source line its squiggle shows, led by what
/// the check told above it.
pub fn error_leaf_message(err: &anyhow::Error) -> String {
    let leaf = match err.downcast_ref::<parser::ParseFailure>() {
        Some(p) => p.summary.clone(),
        None => {
            err.chain().last().map(|c| c.to_string()).unwrap_or_else(|| "error".into())
        }
    };
    match err.downcast_ref::<Told>() {
        None => leaf,
        Some(told) => {
            let mut message = String::new();
            for line in told.lines() {
                message.push_str(line);
                message.push('\n');
            }
            message.push_str(&leaf);
            message
        }
    }
}

#[cfg(test)]
#[path = "diagnostics_test.rs"]
mod tests;
