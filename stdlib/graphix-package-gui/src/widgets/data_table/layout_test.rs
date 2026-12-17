use super::*;
use std::cell::Cell;

#[test]
fn auto_fit_measures_each_distinct_text_once() {
    let calls = Cell::new(0);
    let measure = |text: &str| {
        calls.set(calls.get() + 1);
        text.len() as f32
    };
    let texts = [arcstr::literal!("short"), arcstr::literal!("widest text")];
    let mut widths: LPooled<AHashMap<ArcStr, f32>> = LPooled::take();
    for _ in 0..3 {
        let rows = texts.iter().cycle().take(30_000).cloned();
        assert_eq!(widest_text(&mut widths, rows, measure), 11.0);
    }
    assert_eq!(calls.get(), 2);
}
