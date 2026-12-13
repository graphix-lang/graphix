#!/usr/bin/env bash
# Title: Type::named_defs skips node_addr memoization for Type::Ref, causing O(2^n) blowup during DefTable specialization/imaging
# Command: timeout -s KILL 120 bash design/review-2026-12-12/repro/t-typ-mod-named-defs-typeref-dag-exponential.sh
# Expected: Linear O(n) time for both plain-tuple and Type::Ref DAGs (both under ~0.4s at n=22).
# Observed: Plain tuple DAG is flat (~0.27s at n=14, 18, 22), while the identical Type::Ref DAG `P<'a, 'b> = ('a, 'b)` scales O(2^n) inside `DefTable::imaged -> specialized -> own_typedefs -> Type::named_defs` (~0.33s at n=14, ~1.3s at n=18, ~16s at n=22).

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

python3 - "$BIN" "$TMP" <<'PY'
import subprocess, sys, time

bin_dir, tmp = sys.argv[1], sys.argv[2]

def run_case(kind, header, n):
    lines = [
        header,
        "let outer = |x: 'a| {",
        "  let inner = |y: i64| (x, y);",
        "  inner(1)",
        "};",
        "let x0 = 1;",
    ]
    for i in range(1, n + 1):
        lines.append(f"let x{i} = mk(x{i-1});")
    lines.append(f"select (x{n}, 0) {{ (v, _) => outer(v).1 }}")
    path = f"{tmp}/{kind}_{n}.gx"
    open(path, "w").write("\n".join(lines) + "\n")
    t0 = time.monotonic()
    r = subprocess.run([f"{bin_dir}/graphix-fuzz", "run", path], capture_output=True, text=True, timeout=30)
    dt = time.monotonic() - t0
    assert r.returncode == 0, r.stderr
    print(f"{kind:5s} n={n:2d}: {dt:.3f}s")

for n in [14, 18, 22]:
    run_case("tuple", "let mk = |x| (x, x);", n)
for n in [14, 18, 22]:
    run_case("ref", "type P<'a, 'b> = ('a, 'b);\nlet mk = |x: 'a| -> P<'a, 'a> (x, x);", n)
PY
