#!/usr/bin/env bash
# Title: Type::Hash and TypeRef::Hash walk shared DAGs as trees, causing O(2^n) check blowup in bounds::chain_status
# Command: timeout -s KILL 120 bash design/review-2026-12-12/repro/t-typ-mod-type-hash-dag-exponential.sh
# Expected: Linear O(n) check time for both plain-tuple and Type::Ref DAGs (~0.13s at n=28).
# Observed: Plain tuple DAG is flat (~0.13s at n=22..28), while the identical Type::Ref DAG `P<'a, 'b> = ('a, 'b)` scales O(2^n) in `--check` (~0.17s at n=22, ~0.31s at n=24, ~0.84s at n=26, ~2.97s at n=28) when `bounds::chain_status` hashes the `deep()`-resolved Type::Ref DAG into `AHashSet<Type>`.

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

python3 - "$BIN" "$TMP" <<'PY'
import subprocess, sys, time

bin_dir, tmp = sys.argv[1], sys.argv[2]

def run_case(kind, header, n):
    lines = [header, "let x0 = 1;"]
    for i in range(1, n + 1):
        lines.append(f"let x{i} = mk(x{i-1});")
    lines.append(f"error(x{n})?")
    path = f"{tmp}/{kind}_{n}.gx"
    open(path, "w").write("\n".join(lines) + "\n")
    t0 = time.monotonic()
    r = subprocess.run([f"{bin_dir}/graphix", "--no-cache", "--check", path], capture_output=True, text=True, timeout=30)
    dt = time.monotonic() - t0
    assert r.returncode == 0, r.stderr
    print(f"{kind:5s} n={n:2d}: {dt:.3f}s")

for n in [22, 24, 26, 28]:
    run_case("tuple", "let mk = |x| (x, x);", n)
for n in [22, 24, 26, 28]:
    run_case("ref", "type P<'a, 'b> = ('a, 'b);\nlet mk = |x: 'a| -> P<'a, 'a> (x, x);", n)
PY
