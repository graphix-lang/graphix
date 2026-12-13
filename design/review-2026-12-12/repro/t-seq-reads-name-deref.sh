#!/usr/bin/env bash
# Title: reads_name ignores deref connects (*r <- v), causing wrong-target writes in seq r, r undefined in seqq let abort, and leaked #seqqrun undefined in seqq flush
# Command: bash design/review-2026-12-12/repro/t-seq-reads-name-deref.sh
# Expected:
#   - Case 1 (seq r { until live(ready); *r <- 42; 0 }): writes a=42, b=0 (r snapshotted at run start when r=&mut a)
#   - Case 2 (seqq r; flush({ *r <- 1; fl }) { 0 }): compiles cleanly (--check exits 0)
#   - Case 3 (seqq let r = r0; abort({ *r <- 1; cancel }) { 0 }): compiles cleanly (--check exits 0)
# Observed:
#   - Case 1: writes a=0, b=42 (wrong target: r was never snapshotted)
#   - Case 2: fails with `#seqqrun... is undefined` (leaks internal lowered name)
#   - Case 3: fails with `r is undefined`

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/case1.gx" <<'EOF'
let a = 0;
let b = 0;
let r = &mut a;
let ready = false;
let step = 0;
step <- sys::time::timer(duration:30.ms, true) ~ step + 1;
select step {
    k@ 1 => r <- k ~ &mut a,
    k@ 2 => r <- k ~ &mut b,
    k@ 3 => ready <- k ~ true,
    k@ 5 => sys::exit(k ~ 0),
    _ => never()
};
seq r {
    until live(ready);
    *r <- 42;
    0
};
(step, a, b)
EOF

cat > "$TMP/case2.gx" <<'EOF'
let a = 0;
let r = &mut a;
let fl = never();
seqq r; flush({ *r <- 1; fl }) { 0 }
EOF

cat > "$TMP/case3.gx" <<'EOF'
let a = 0;
let r0 = &mut a;
let cancel = never();
seqq let r = r0; abort({ *r <- 1; cancel }) { 0 }
EOF

echo "=== Case 1 (seq r trigger deref write: step, a, b) ==="
timeout -s KILL 10 "$BIN" --no-cache "$TMP/case1.gx"
echo "=== Case 2 (seqq r flush deref write) ==="
timeout -s KILL 10 "$BIN" --no-cache --check "$TMP/case2.gx" 2>&1 || true
echo "=== Case 3 (seqq let r abort deref write) ==="
timeout -s KILL 10 "$BIN" --no-cache --check "$TMP/case3.gx" 2>&1 || true
