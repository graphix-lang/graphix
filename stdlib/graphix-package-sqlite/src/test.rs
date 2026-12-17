use super::*;

// A query's work is on a blocking thread no drop stops, so its site
// counts it until it ends, as it does the other sqlite calls.
#[test]
fn a_query_finishes_across_a_sleep() {
    assert!(!<QueryEv as EvalCachedAsync>::CANCEL_SAFE);
    assert!(!<__sqlite_exec_ev as EvalCachedAsync>::CANCEL_SAFE);
    assert!(!<__sqlite_close_ev as EvalCachedAsync>::CANCEL_SAFE);
}
