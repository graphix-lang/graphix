#!/usr/bin/env bash
# Title: Exponential O(3^d) typecheck blowup in Solving::route_in on 2-arm nested 2-element slice patterns (elems_left drops RouteMemo)
# Command: bash design/review-2026-12-12/repro/t-bounds-select-a-elems-left-exponential.sh
# Expected: Linear-sized 2-arm nested slice patterns (d=8..14, <=230 bytes) typecheck in milliseconds, matching 1-arm nested slices and 2-arm nested tuples.
# Observed: Runtime grows ~10x per +2 nesting depth (d=8 ~0.04s, d=10 ~0.17s, d=12 ~1.6s, d=14 >10s KILLED) because the elems_left arm clones subpatterns into a fresh Pat::Tuple and passes None for RouteMemo.
set -eu

BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="$BIN_DIR/graphix"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

python3 - "$GRAPHIX" "$TMP_DIR" <<'PY'
import os, subprocess, sys, time

graphix, tmp_dir = sys.argv[1], sys.argv[2]

def nest(d, leaf):
    s = leaf
    for _ in range(d):
        s = f"[{s}, {leaf}]"
    return s

for d in (8, 10, 12, 14):
    src = (
        "type A = [Array<A>, i64];\n"
        "let x: A = 0;\n"
        "select x {\n"
        f"  {nest(d, '0')} => 0,\n"
        f"  {nest(d, '1')} => 1,\n"
        "  _ => 2\n"
        "}\n"
    )
    path = os.path.join(tmp_dir, f"d{d}.gx")
    with open(path, "w") as f:
        f.write(src)
    t0 = time.monotonic()
    p = subprocess.run(
        ["timeout", "-s", "KILL", "10", graphix, "--no-cache", "--check", path],
        capture_output=True,
        text=True,
    )
    dt = time.monotonic() - t0
    status = "TIMEOUT (>10s, KILLED)" if p.returncode in (137, -9) else f"exit={p.returncode}"
    print(f"depth={d:2d} bytes={len(src):3d} elapsed={dt:6.3f}s {status}")
PY
