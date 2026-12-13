#!/usr/bin/env bash
# Title: Exponential O(2^d) blowup in `GX::why` on diamond DAGs freezes the runtime thread
# Command: bash design/review-2026-12-12/repro/c-debug-why-dag-exponential.sh
# Expected: `why a15` on a 32-binding DAG finishes in milliseconds (visiting each binding once).
# Observed: `why a15` takes ~7 s (and doubles with each layer, freezing the runtime for
#   minutes at depth 20 and OOMing well before `WHY_DEPTH = 32`).
set -euo pipefail

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/dag.gx" << 'EOF'
let a0: i64 = never(); let b0: i64 = never();
let a1 = a0 + b0; a1 <- never(); let b1 = a0 - b0; b1 <- never();
let a2 = a1 + b1; a2 <- never(); let b2 = a1 - b1; b2 <- never();
let a3 = a2 + b2; a3 <- never(); let b3 = a2 - b2; b3 <- never();
let a4 = a3 + b3; a4 <- never(); let b4 = a3 - b3; b4 <- never();
let a5 = a4 + b4; a5 <- never(); let b5 = a4 - b4; b5 <- never();
let a6 = a5 + b5; a6 <- never(); let b6 = a5 - b5; b6 <- never();
let a7 = a6 + b6; a7 <- never(); let b7 = a6 - b6; b7 <- never();
let a8 = a7 + b7; a8 <- never(); let b8 = a7 - b7; b8 <- never();
let a9 = a8 + b8; a9 <- never(); let b9 = a8 - b8; b9 <- never();
let a10 = a9 + b9; a10 <- never(); let b10 = a9 - b9; b10 <- never();
let a11 = a10 + b10; a11 <- never(); let b11 = a10 - b10; b11 <- never();
let a12 = a11 + b11; a12 <- never(); let b12 = a11 - b11; b12 <- never();
let a13 = a12 + b12; a13 <- never(); let b13 = a12 - b12; b13 <- never();
let a14 = a13 + b13; a14 <- never(); let b14 = a13 - b13; b14 <- never();
let a15 = a14 + b14; a15 <- never(); let b15 = a14 - b14; b15 <- never();
println("[a15] [b15]")
EOF

python3 - "$BIN" "$TMP/dag.gx" << 'PY'
import subprocess, sys, time
bin_path, prog = sys.argv[1], sys.argv[2]
for target in ("a11", "a13", "a15"):
    t0 = time.monotonic()
    res = subprocess.run(
        ["timeout", "-s", "KILL", "30", bin_path, "--no-cache", "debug", "--run", prog, "-c", f"why {target}"],
        capture_output=True, text=True
    )
    dt = time.monotonic() - t0
    lines = res.stdout.count("\n")
    print(f"why {target}: {dt:.3f}s, output={lines} lines ({len(res.stdout)} bytes), rc={res.returncode}")
PY
