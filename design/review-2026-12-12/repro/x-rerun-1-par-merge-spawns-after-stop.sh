#!/bin/sh
# Title: x-recursion-01 variant: merge_in_order replays forked siblings' RtOp::Spawn
#   after ctx.control.interrupted(), executing async effects in a stopped cycle and
#   diverging between serial (GRAPHIX_PAR=off) and parallel (default GRAPHIX_PAR=auto).
#
# Command:
#   sh design/review-2026-12-12/repro/x-rerun-1-par-merge-spawns-after-stop.sh
#
# Expected: both GRAPHIX_PAR=off and default GRAPHIX_PAR=auto stop on cycle 9 (budget
#   exceeded) and leave `account 8 balance 800` in the output file.
#
# Observed:
#   GRAPHIX_PAR=off:  file = account 8 balance 800
#   GRAPHIX_PAR=auto: file = account 9 balance 900
#   (and the same under GRAPHIX_PAR=force): branch 1 queues RtOp::Spawn(write_all)
#   while branch 0 hits GRAPHIX_ACTIVATION_BUDGET; after join, merge_in_order calls
#   ctx.rt.merge(rt) without checking ctx.control.interrupted() and spawns the write.
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
G="$BIN_DIR/graphix"
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
cat > "$D/prog.gx" <<'GX'
let rec f = |n: i64| -> i64 select n { 0 => 0, _ => 1 + f(n - 1) };
let balance = |x: i64| -> i64 x * 100 + count(x) * 0;
let clk = sys::time::timer(duration:150.ms, 10);
let i = 1;
i <- clk ~ i + 1;
let d = select i { 9 => 100000000, _ => 10 };
let b = balance(i);
let spin = |k: i64| array::fold(array::init(200000, |j| j + k), 0, |acc, j| acc + j);
let t = #[parallel] (
    { let s = spin(i); f(d) + s * 0 },
    { let s = spin(i); let _ = sys::fs::write_all(#path: "out.txt", "account [i] balance [b]\n"); s * 0 }
);
(i, t.0, b)
GX
cd "$D" || exit 1
for par in off auto; do
  rm -f "$D/out.txt"
  GRAPHIX_PAR=$par GRAPHIX_ACTIVATION_BUDGET=20000 timeout -s KILL 30 "$G" --no-cache "$D/prog.gx" >/dev/null 2>&1
  rc=$?
  printf 'GRAPHIX_PAR=%-4s exit=%d file=%s\n' "$par" "$rc" "$(cat "$D/out.txt" 2>/dev/null || echo '(none)')"
done
