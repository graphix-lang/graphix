use super::*;
use crate::{
    PrintFlag,
    env::Env,
    expr::{ModPath, parser::parse_one},
};

fn lowered(src: &str) -> String {
    let e = parse_one(src).unwrap_or_else(|e| panic!("{src}: {e:#}"));
    let l = crate::expr::seq::desugar(&e, &Env::default(), &ModPath::root())
        .unwrap_or_else(|e| panic!("{src}: {e:#}"));
    let event = format_compact!("{EVENT}{}", e.id.inner());
    crate::format_with_flags(PrintFlag::Lowered, || l.to_string())
        .replace(event.as_str(), EVENT)
}

/// The block is a function of its event, called with it; nothing in it
/// is rewritten.
#[test]
fn a_fresh_block_is_a_call_of_its_body() {
    let l = lowered("fresh k { n <- n + 1; count(k) }");
    assert_eq!(l, "(|#frv| { n <- n + 1; count(k) })(k)");
}

/// `fresh let` names the event's value in the body.
#[test]
fn the_event_is_named() {
    let l = lowered("fresh let (a, b) = e { a + b }");
    assert_eq!(l, "(|#frv| { let (a, b) = #frv; a + b })(e)");
}
