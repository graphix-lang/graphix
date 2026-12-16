use super::*;
use crate::expr::Source;
use arcstr::literal;
use smallvec::smallvec;

#[test]
fn forked_ide_sees_parent_lowered_without_duplicating_on_join() {
    // t-misc-01
    let parent_ide = Arc::new(Mutex::new(Ide::new()));
    let ori = Arc::new(Origin::new(None, Source::Unspecified, literal!("")));
    let decl_pos = SourcePosition { line: 2, column: 17 };
    let use_pos = SourcePosition { line: 3, column: 22 };
    parent_ide.lock().note_lowered(
        literal!("#seqt1_t"),
        Lowered {
            written: literal!("t"),
            decl: Some((decl_pos, ori.clone())),
            sites: smallvec![use_pos],
        },
    );
    let mode = IdeMode::Lsp(Some(parent_ide.clone()));
    let f1 = mode.fork();
    let f2 = mode.fork();
    let nested = f1.fork();
    for m in [&f1, &f2, &nested] {
        let guard = m.sink().unwrap().lock();
        let entry = guard.lowered_entry("#seqt1_t").expect("must see parent lowered");
        assert_eq!(entry.written.as_str(), "t");
        assert_eq!(entry.sites.as_slice(), &[use_pos]);
    }
    // Child records a new lowered cell; joining back merges only child's own entries.
    let child_pos = SourcePosition { line: 9, column: 5 };
    f1.sink().unwrap().lock().note_lowered(
        literal!("#seqt2_u"),
        Lowered { written: literal!("u"), decl: None, sites: smallvec![child_pos] },
    );
    let record = WarningRecord::default();
    f1.join(nested, &record);
    mode.join(f1, &record);
    mode.join(f2, &record);
    let guard = parent_ide.lock();
    assert_eq!(guard.lowered["#seqt1_t"].sites.as_slice(), &[use_pos]);
    assert_eq!(guard.lowered["#seqt2_u"].sites.as_slice(), &[child_pos]);
}
