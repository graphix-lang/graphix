#!/usr/bin/env bash
# Title: bounds::standing_whole unfolds DAGs into 2^n trees without memoization, called eagerly in Select::check_by_bounds
# Command: timeout -s KILL 120 bash design/review-2026-12-12/repro/t-typ-mod-standing-whole-select-exponential.sh
# Expected: Linear O(n) check time for `select x_n { (_, _) => 1 }` (comparable to ~0.13s for `select x_n { _ => 1 }` and `let (u, v) = x_n; 1`).
# Observed: `select x_n { _ => 1 }` takes ~0.13s at n=22, while `select x_n { (_, _) => 1 }` blows up O(2^n) in `--check` (~0.15s at n=14, ~0.44s at n=18, ~5.2s at n=22) because `Select::check_by_bounds` eagerly calls `bounds::standing_whole(&scrut)`.

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

python3 - "$BIN" "$TMP" <<'PY'
import subprocess, sys, time

bin_dir, tmp = sys.argv[1], sys.argv[2]

def run_case(label, tail, n):
    lines = ["let mk = |x| (x, x);", "let x0 = 1;"]
    for i in range(1, n + 1):
        lines.append(f"let x{i} = mk(x{i-1});")
    lines.append(tail.format(n=n))
    path = f"{tmp}/{label}_{n}.gx"
    open(path, "w").write("\n".join(lines) + "\n")
    t0 = time.monotonic()
    r = subprocess.run([f"{bin_dir}/graphix", "--no-cache", "--check", path], capture_output=True, text=True, timeout=30)
    dt = time.monotonic() - t0
    assert r.returncode == 0, r.stderr
    print(f"{label:10s} n={n:2d}: {dt:.3f}s")

run_case("sel_wild", "select x{n} {{ _ => 1 }}", 22)
for n in [14, 18, 22]:
    run_case("sel_tuple", "select x{n} {{ (_, _) => 1 }}", n)
PY
