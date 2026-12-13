#!/bin/sh
# Title: checked_default and typecheck_static_defaults omit ActiveLoads::called_in and name_kept_impls in with_restored
# Command: sh design/review-2026-12-12/repro/t-env-b-default-with-restored-load.sh
# Expected:
#   Case 1 (load-private impl): prints 42 (matching identical closure in function body)
#   Case 2 (load retirement): prints 2 before reload, then retires on reload with "callee belongs to a retired dynamic module load" (must not print 3)
# Observed:
#   Case 1: stderr "d::cb_default(d::w): binding the callee failed: a run-time bind at d::cb_default(d::w) did not type" and prints nothing (bottom); identical body-created closure prints 42
#   Case 2: prints 2, then after reload keeps evaluating and prints 3 (closure never retired)

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMPDIR_WORK=$(mktemp -d)
trap 'rm -rf "$TMPDIR_WORK"' EXIT

cat <<'EOF' > "$TMPDIR_WORK/case1_impl.gx"
trait Show {
  val show: fn(self) -> i64
};
let mk_default = 'a: Show |#f: fn(x: 'a) -> i64 = |x| Show::show(x), y: 'a| -> fn(x: 'a) -> i64 f;
let mk_body = 'a: Show |y: 'a| -> fn(x: 'a) -> i64 |x| Show::show(x);
let _ = mod d dynamic {
  sig {
    use super::{Show, mk_default, mk_body};
    type W;
    val w: W;
    val cb_default: fn(x: W) -> i64;
    val cb_body: fn(x: W) -> i64
  };
  source "
    type W = Abstract<i64>;
    impl Show for W { let show = |w| w.0 + 1 };
    let w = W(41);
    let cb_default = mk_default(w);
    let cb_body = mk_body(w)
  "
};
let r_body = d::cb_body(d::w);
let r_def = d::cb_default(d::w);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(r_body, r_def)
EOF

cat <<'EOF' > "$TMPDIR_WORK/case2_retire.gx"
let mk_default = |#f: fn(x: i64) -> i64 = |x| x + 1, y: i64| -> fn(x: i64) -> i64 f;
let saved_def: [fn(x: i64) -> i64, null] = null;
let src = "let cb_def = mk_default(1)";
let _ = mod d dynamic {
  sig {
    use super::mk_default;
    val cb_def: fn(x: i64) -> i64
  };
  source src
};
saved_def <- once(d::cb_def);
let tick = 1;
tick <- sys::time::after_idle(duration:80.ms, 2);
src <- sys::time::after_idle(duration:30.ms, "let cb_def = mk_default(2)");
let r_def = saved_def$(tick);
sys::exit(sys::time::after_idle(duration:150.ms, 0));
r_def
EOF

echo "=== Case 1: Omitted default fails to see caller dynamic load's private impl ==="
timeout -s KILL 15 "$BIN" --no-cache "$TMPDIR_WORK/case1_impl.gx"
echo "Case 1 exit: $?"

echo "=== Case 2: Closure from omitted default survives dynamic module reload ==="
timeout -s KILL 15 "$BIN" --no-cache "$TMPDIR_WORK/case2_retire.gx"
echo "Case 2 exit: $?"
