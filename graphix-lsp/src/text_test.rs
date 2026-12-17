use super::*;

fn at(line: u32, character: u32) -> Position {
    Position { line, character }
}

#[test]
fn paths_and_receivers() {
    let text = "let q = p.inner.na + array::ma";
    assert_eq!(ident_at(text, at(0, 22)).as_deref(), Some("array"));
    let t = typed_before(text, at(0, 18)).unwrap();
    assert_eq!(
        (t.path.as_str(), t.receiver.as_slice()),
        ("na", &[CompactString::from("p"), CompactString::from("inner")][..])
    );
    let t = typed_before(text, at(0, 28)).unwrap();
    assert_eq!((t.path.as_str(), t.receiver.len()), ("array::", 0));
}

/// The empty line after a file's last newline is a line to type on.
#[test]
fn the_last_empty_line_is_a_line() {
    let t = typed_before("let x = 1;\n", at(1, 0)).unwrap();
    assert_eq!((t.path.as_str(), t.receiver.len()), ("", 0));
}

#[test]
fn extents() {
    let text = "let z = f(util::bump, \"no\")  ";
    assert_eq!(extent(text, at(0, 10)), at(0, 20));
    assert_eq!(extent(text, at(0, 22)), at(0, 27));
    assert_eq!(extent(text, at(3, 0)), at(3, 0));
}

#[test]
fn use_paths() {
    let path = |text: &str| {
        let line = text.lines().count() as u32 - 1;
        let col = text.lines().last().unwrap().chars().count() as u32;
        use_path(text, at(line, col))
            .map(|u| (u.prefix.join("::"), u.partial.to_string()))
    };
    let in_group = |text: &str| {
        let col = text.chars().count() as u32;
        use_path(text, at(0, col)).unwrap().in_group
    };
    let is = |p: &str, partial: &str| Some((p.to_string(), partial.to_string()));
    assert_eq!(path("use "), is("", ""));
    assert_eq!(path("let x = 1;\nuse tu"), is("", "tu"));
    assert_eq!(path("use tui::"), is("tui", ""));
    assert_eq!(path("use tui::{line, sp"), is("tui", "sp"));
    assert_eq!(
        path("use super::{\n  A, b,\n  ceremony::{\n    Answer, "),
        is("super::ceremony", "")
    );
    assert_eq!(path("use super::{a, ceremony::{X, y}, z"), is("super", "z"));
    assert_eq!(path("use tui::{overlay::{self, La"), is("tui::overlay", "La"));
    assert_eq!(path("let f = || { use array::m"), is("array", "m"));
    assert_eq!(path("use str::join as "), None);
    assert_eq!(path("use str::join as sj"), None);
    assert_eq!(path("let user = a::b"), None);
    assert_eq!(path("use a::b;\nfoo::"), None);
    assert!(in_group("use tui::{overlay::{se") && !in_group("use tui::{overlay::se"));
}

#[test]
fn call_contexts() {
    let text = "let q = array::map(xs, |x| f(x, [1, ";
    assert_eq!(call_context(text, at(0, 22)).as_deref(), Some("array::map"));
    assert_eq!(call_context(text, at(0, 31)).as_deref(), Some("f"));
    assert_eq!(call_context(text, at(0, 36)), None);
}
