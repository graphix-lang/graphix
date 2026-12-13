#!/usr/bin/env bash
# Title: Exponential O(2^D) blowup in cast::in_own_class on recursive overlapping unions
# Command: bash design/review-2026-12-12/repro/x-panics-cast-in-own-class-exp.sh
# Expected: cast<T> and pack::read finish in O(D) (~milliseconds) for depth 16..22 (35..47 bytes)
# Observed: time quadruples every +2 nesting levels (~0.3s at d=16, ~1.5s at d=19, ~7-10s at d=22; d=24 exceeds 10s)

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

python3 - "$BIN" "$TMP" <<'PY'
import os, subprocess, sys, time

bin_path, tmp = sys.argv[1], sys.argv[2]
for mode in ["cast", "pack"]:
    for d in [16, 19, 22]:
        arr = "[" * d + '"x"' + "]" * d
        if mode == "cast":
            src = f"""use sys;
type T = [i64, Array<T>, List<T>];
let x: Any = {arr};
let r = cast<T>(x);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
r
"""
        else:
            src = f"""use sys;
use pack;
type T = [i64, Array<T>, List<T>];
let raw = pack::write_bytes({arr})$;
let r: Result<T, Any> = pack::read(raw);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
r
"""
        p = os.path.join(tmp, f"{mode}_{d}.gx")
        with open(p, "w") as f:
            f.write(src)
        t0 = time.time()
        r = subprocess.run(["timeout", "-s", "KILL", "20", bin_path, "--no-cache", p],
                           capture_output=True, text=True)
        dt = time.time() - t0
        print(f"{mode:4s} depth={d} (input_bytes={len(arr)}): rc={r.returncode} elapsed={dt:.3f}s out={r.stdout.strip()[:60]}")
PY
