use arcstr::ArcStr;
use compact_str::CompactString;
use graphix_compiler::{env::Env, expr::ModPath, typ::Type};
use graphix_lsp::{display_type, text};
use log::debug;
use lsp_types::Position;
use netidx::path::Path;
use reedline::{Completer, CompletionResult, Span, Suggestion};

#[derive(Debug)]
enum CompletionContext {
    Bind(Span, CompactString),
    ArgLbl { span: Span, function: CompactString, arg: CompactString },
}

impl CompletionContext {
    /// The name being typed at the end of `s`: a label after `#`, of the
    /// call whose `(` is open there, or else a binding (the language
    /// server's reading of the text, over one line).
    fn from_str(s: &str) -> Option<Self> {
        let cursor = Position { line: 0, character: s.chars().count() as u32 };
        let path = text::typed_before(s, cursor)?.path;
        let span = Span { start: s.len() - path.len(), end: s.len() };
        Some(match text::label_start(s, cursor) {
            Some(_) => {
                Self::ArgLbl { span, function: text::call_context(s, cursor)?, arg: path }
            }
            None => Self::Bind(span, path),
        })
    }
}

pub(super) struct BComplete(pub Env);

impl Completer for BComplete {
    fn complete(&mut self, line: &str, pos: usize) -> CompletionResult {
        debug!("{line}: {pos}");
        let mut res = vec![];
        let s = line.get(0..pos);
        debug!("{s:?}");
        if let Some(s) = s {
            let cc = CompletionContext::from_str(s);
            debug!("{cc:?}");
            match cc {
                None => (),
                Some(CompletionContext::Bind(span, s)) => {
                    let part = ModPath::from_iter(s.split("::"));
                    for m in self.0.lookup_matching_modules(&ModPath::root(), &part) {
                        let value = format!("{m}");
                        res.push(Suggestion {
                            span,
                            value,
                            description: Some("module".into()),
                            style: None,
                            extra: None,
                            append_whitespace: false,
                            match_indices: None,
                            display_override: None,
                        })
                    }
                    for (value, id) in self.0.lookup_matching(&ModPath::root(), &part) {
                        let description = match self.0.by_id.get(&id) {
                            None => format!("_"),
                            Some(b) => format!(
                                "{} {}",
                                display_type(&b.typ),
                                b.doc.as_deref().unwrap_or("")
                            ),
                        };
                        let value = match Path::dirname(&part.0) {
                            None => String::from(value.as_str()),
                            Some(dir) => {
                                let path = Path::from(ArcStr::from(dir)).append(&*value);
                                format!("{}", ModPath(path))
                            }
                        };
                        res.push(Suggestion {
                            span,
                            value,
                            description: Some(description),
                            style: None,
                            extra: None,
                            append_whitespace: false,
                            match_indices: None,
                            display_override: None,
                        })
                    }
                }
                Some(CompletionContext::ArgLbl { span, function, arg: part }) => {
                    let function = ModPath::from_iter(function.split("::"));
                    if let Some((_, b)) =
                        self.0.lookup_bind(&ModPath::root(), &function).ok().flatten()
                    {
                        if let Type::Fn(ft) = &b.typ {
                            for arg in ft.args.iter() {
                                if let Some(lbl) = arg.label() {
                                    if lbl.starts_with(part.as_str()) {
                                        let description =
                                            Some(display_type(&arg.typ).to_string());
                                        res.push(Suggestion {
                                            span,
                                            value: lbl.as_str().into(),
                                            description,
                                            style: None,
                                            extra: None,
                                            append_whitespace: false,
                                            match_indices: None,
                                            display_override: None,
                                        })
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
        CompletionResult::fresh(res)
    }
}

#[cfg(test)]
#[path = "completion_test.rs"]
mod tests;
