//! The end of the process waits for the runtime's teardown: what the
//! runtime drops as it stops reaches the disk.

use super::common;
use common::graphix;
use std::fs;

/// A db insert followed by `sys::exit` is on disk once the process has
/// ended: the database's last handle drops as the runtime stops and its
/// flush is part of the exit, not a race with it.
#[test]
fn a_db_write_before_sys_exit_reaches_the_disk() {
    const TRIES: usize = 8;
    let root = tempfile::tempdir().expect("tempdir");
    fs::create_dir_all(root.path().join("w")).expect("writer dir");
    fs::create_dir_all(root.path().join("r")).expect("reader dir");
    for i in 0..TRIES {
        // a database of its own, so a run reads what only its own write
        // could have put there
        let db_path =
            root.path().join(format!("db{i}")).to_string_lossy().replace('\\', "\\\\");
        let open = format!(
            "let db = db::open(\"{db_path}\")$;\n\
             let t: db::Tree<string, i64> = db::tree(db, \"t\")$;\n"
        );
        let writer =
            format!("{open}let r = db::insert(t, \"k\", 42)$;\nsys::exit(r ~ 0);\nr\n");
        let reader = format!(
            "{open}let r = db::get(t, \"k\")$;\n\
             sys::exit(sys::time::after_idle(duration:200.ms, r ~ 0));\n\
             r\n"
        );
        let ran = graphix(&root.path().join("w"), &writer, &[], &[]);
        assert!(ran.status.success(), "write {i} failed:\n{}", ran.stderr);
        let ran = graphix(&root.path().join("r"), &reader, &[], &[]);
        assert!(ran.status.success(), "read {i} failed:\n{}", ran.stderr);
        assert!(
            ran.stdout.trim() == "42",
            "run {i} lost its write: read [{}] in a loop of {TRIES}\n{}",
            ran.stdout.trim(),
            ran.stderr
        );
    }
}
