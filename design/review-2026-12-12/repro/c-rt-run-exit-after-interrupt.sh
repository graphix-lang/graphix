#!/usr/bin/env bash
# Title: GX::run ignores control.interrupted() after do_cycle before process_exit() / run_exited()
#
# Command:
#   bash design/review-2026-12-12/repro/c-rt-run-exit-after-interrupt.sh
#
# Expected:
#   When a cycle triggers `sys::exit(0)` and then trips `GRAPHIX_ACTIVATION_BUDGET`
#   in the same cycle, the runtime stops because it was interrupted rather than
#   entering `run_exited()` (or calling `std::process::exit(0)` when no ExitRequest
#   is installed). The debugger reports `error: the program has ended`, matching a
#   budget abort without `sys::exit(0)`.
#
# Observed:
#   Because `GX::run` checks `process_exit()` and `exited()` after `do_cycle` without
#   checking `control.interrupted()`, it enters `run_exited()` and invokes
#   `self.debug.fail_pending_exited()`, telling the waiting debugger session
#   `error: the program has exited` even though the cycle aborted on
#   `GRAPHIX_ACTIVATION_BUDGET`. In an embedder without `ExitRequest`, line 2385
#   calls `std::process::exit(0)` instead of stopping with the abort error.

set -u
GRAPHIX_BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="${GRAPHIX_BIN_DIR}/graphix"

TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT
export XDG_CACHE_HOME="${TMPDIR}/cache"

cat >"${TMPDIR}/control.gx" <<'EOF'
let trigger = 0;
let rec boom = |n: i64| -> i64 select n { 0 => 0, n => 1 + boom(n + 1) };
let _ = select trigger { k if k == 2 => sys::exit(k ~ 0), _ => never() };
let _ = select trigger { k if k == 1 => boom(k), _ => never() };
trigger
EOF

cat >"${TMPDIR}/exit_and_abort.gx" <<'EOF'
let trigger = 0;
let rec boom = |n: i64| -> i64 select n { 0 => 0, n => 1 + boom(n + 1) };
let _ = select trigger { k if k == 1 => sys::exit(k ~ 0), _ => never() };
let _ = select trigger { k if k == 1 => boom(k), _ => never() };
trigger
EOF

echo "=== Control (budget abort only -> 'error: the program has ended') ==="
GRAPHIX_ACTIVATION_BUDGET=100 timeout -s KILL 30 "$GRAPHIX" debug \
    --run "${TMPDIR}/control.gx" -c 'set trigger = 1'
echo "exit=$?"

echo ""
echo "=== Bug (sys::exit(0) + budget abort in same cycle -> falsely enters run_exited: 'error: the program has exited') ==="
GRAPHIX_ACTIVATION_BUDGET=100 timeout -s KILL 30 "$GRAPHIX" debug \
    --run "${TMPDIR}/exit_and_abort.gx" -c 'set trigger = 1'
echo "exit=$?"
