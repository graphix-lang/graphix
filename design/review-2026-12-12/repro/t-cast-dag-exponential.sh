#!/usr/bin/env bash
# Exponential O(2^n) blowup in compared_ref (--expand) and shares_form (--check) on shared tuple DAGs
# Command: bash design/review-2026-12-12/repro/t-cast-dag-exponential.sh
# Expected: linear time in n for shared tuple DAGs (e.g. < 0.05s at n=24/28)
# Observed: ~4x growth per +2 levels (~0.7s at n=20, ~2.3s at n=22, ~9.0s at n=24 for compared_ref; ~0.5s at n=24, ~1.6s at n=26, ~5.9s at n=28 for shares_form)
set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

run_timed() {
    python3 -c '
import subprocess, sys, time
t0 = time.monotonic()
r = subprocess.run(sys.argv[1:], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
print(f"exit={r.returncode} time={time.monotonic()-t0:.2f}s")
' "$@"
}

echo "=== compared_ref (--expand) ==="
for n in 18 20 22 24; do
    {
        echo "let x = 1;"
        for _ in $(seq 1 "$n"); do echo "let x = (x, x);"; done
        echo "x == x"
    } > "$TMP/cmp_$n.gx"
    printf "n=%d: " "$n"
    run_timed timeout -s KILL 30 "$BIN" --no-cache --expand "$TMP/cmp_$n.gx"
done

echo "=== shares_form (--check) ==="
for n in 22 24 26 28; do
    {
        echo "let f = 'a: Discernible |p: 'a| {"
        echo "let x = 1;"
        for _ in $(seq 1 "$n"); do echo "let x = (x, x);"; done
        echo "let u = select true { true => x, false => p }; u == u"
        echo "}; f"
    } > "$TMP/sf_$n.gx"
    printf "n=%d: " "$n"
    run_timed timeout -s KILL 30 "$BIN" --no-cache --check "$TMP/sf_$n.gx"
done
