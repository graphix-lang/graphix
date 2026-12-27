//! Module compile tasks write no type variable an earlier task made: the
//! task audit stays silent on a cold check, interfaces and typedefs in the
//! modules included, so a write elaboration makes stands out.

use super::common;
use common::graphix;
use std::fs;

#[test]
fn a_cold_check_writes_no_foreign_variable() {
    let dir = tempfile::tempdir().expect("tempdir");
    fs::write(
        dir.path().join("m.gxi"),
        "type P<'a> = ['a, Array<'a>];\nval v: P<i64>;\n",
    )
    .expect("write gxi");
    fs::write(
        dir.path().join("m.gx"),
        "type Q<'b> = {x: 'b, y: 'b};\nlet q: Q<i64> = {x: 1, y: 2};\nlet v: P<i64> = q.x\n",
    )
    .expect("write gx");
    let args = ["--no-cache", "--check"];
    let ran =
        graphix(dir.path(), "mod m;\nm::v\n", &args, &[("GRAPHIX_TASK_AUDIT", "1")]);
    assert!(ran.status.success(), "{}", ran.stderr);
    // CR claude for claude: [test-gap/medium] This assertion cannot fail: no code reads
    // `GRAPHIX_TASK_AUDIT` or prints `FOREIGN-WRITE`, and neither string is in the
    // binary. The arena now refuses a write to a cell the active scope does not own,
    // and records the refusal only while a static module's check runs. That half is
    // still held here, by `status.success()`: such a module is refused. A decision
    // elaboration tries to make about a check's cell is dropped where it is made, and
    // nothing says so unless a later relation happens to fail on it. Either print the
    // refusal under the variable in `arena::try_decide_write` and `arena::decide`, with
    // a case here that shows the message can appear and one that elaborates the module
    // (`--expand`; `--check` elaborates only the packages), or delete this assertion
    // and the variable's entries in design/debugging.md, design/parallel_compile.md and
    // design/parallel_eval.md. probe:
    // design/review-2026-12-26/repro/x-parallel-task-audit-dead.sh Also reported as
    // (c-module-02), (t-tvar-a-02) with t-tvar-a-task-audit-prints-nothing.sh.
    // (x-parallel-02)
    assert!(!ran.stderr.contains("FOREIGN-WRITE"), "{}", ran.stderr);
}
