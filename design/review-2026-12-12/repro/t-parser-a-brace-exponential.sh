#!/usr/bin/env bash
# Exponential O(2^N) backtracking in brace/structure on nested typed-literal blocks and str::parse
# Command: bash design/review-2026-12-12/repro/t-parser-a-brace-exponential.sh
# Expected: parse time scales linearly with nesting depth N (under ~0.2s for N=18)
# Observed: parse time doubles at every level N (N=14 ~0.26s, N=16 ~0.68s, N=18 ~2.3s),
#           affecting both valid Graphix source (--check) and untrusted input to str::parse.
set -euo pipefail
GRAPHIX="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

python3 - "$GRAPHIX" "$TMP" <<'PY'
import os, subprocess, sys, time
graphix, tmp = sys.argv[1], sys.argv[2]

print("=== --check on valid nested blocks `{ i64:1 + ...; 0 }` ===")
for n in (10, 14, 16, 18):
    src = "{ i64:1 + " * n + "i64:1" + "; 0 }" * n
    f = os.path.join(tmp, f"block_{n}.gx")
    open(f, "w").write(src + "\n")
    t0 = time.monotonic()
    r = subprocess.run(["timeout", "-s", "KILL", "15", graphix, "--no-cache", "--check", f],
                       capture_output=True, text=True)
    dt = time.monotonic() - t0
    print(f"n={n:2d} len={len(src):3d} rc={r.returncode} time={dt:.4f}s")

print("=== str::parse on untrusted input string ===")
for n in (12, 16, 18):
    s = "{ i64:1 + " * n + "i64:1" + "; 0 }" * n
    prog = f'let r: [{{a: i64}}, Error<`ParseError(string)>] = str::parse("{s}"); sys::exit(r ~ 0); r\n'
    f = os.path.join(tmp, f"parse_{n}.gx")
    open(f, "w").write(prog)
    t0 = time.monotonic()
    r = subprocess.run(["timeout", "-s", "KILL", "15", graphix, "--no-cache", f],
                       capture_output=True, text=True)
    dt = time.monotonic() - t0
    print(f"n={n:2d} len={len(s):3d} rc={r.returncode} time={dt:.4f}s")
PY
