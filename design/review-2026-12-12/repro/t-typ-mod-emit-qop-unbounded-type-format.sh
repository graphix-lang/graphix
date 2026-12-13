#!/usr/bin/env bash
# Title: fusion/emit/flow.rs formats huge DAG types without Brief after FUSION_SIZE_CAP rejects freezing, hanging --expand
# Command: timeout -s KILL 120 bash design/review-2026-12-12/repro/t-typ-mod-emit-qop-unbounded-type-format.sh
# Expected: O(n) build time (~0.14s) once `FUSION_SIZE_CAP` declines fusion of the region.
# Observed: `--check` is flat ~0.13s through n=24, while `--expand` (still exiting 0) blows up O(2^n) (~0.14s at n=14, ~0.23s at n=18, ~1.45s at n=22, ~5.5s at n=24) because `emit_qop_node` formats `inner.typ()` without `Brief` into a discarded fusion-bailout error string.

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

python3 - "$BIN" "$TMP" <<'PY'
import subprocess, sys, time

bin_dir, tmp = sys.argv[1], sys.argv[2]

for n in [14, 18, 22, 24]:
    lines = [
        "type P<'a, 'b> = Array<['a, 'b]>;",
        "let mk = |x: 'a| -> P<'a, 'a> [x];",
        "let h = |u: i64, v: Error<'v>| { catch(e) u; { let r = (select u > 0 { true => v, false => u + 1 })?; r + 2 } };",
        "let f = |a: i64| {",
        "  let x0 = a + 1;",
    ]
    for i in range(1, n + 1):
        lines.append(f"  let x{i} = mk(x{i-1});")
    lines += [f"  h(a, error(x{n}))", "};", "f(1)"]
    path = f"{tmp}/qop_{n}.gx"
    open(path, "w").write("\n".join(lines) + "\n")
    times = {}
    for flag in ["--check", "--expand"]:
        t0 = time.monotonic()
        r = subprocess.run([f"{bin_dir}/graphix", "--no-cache", flag, path], capture_output=True, text=True, timeout=30)
        dt = time.monotonic() - t0
        assert r.returncode == 0, f"{flag} rc={r.returncode} {r.stderr[:200]}"
        times[flag] = dt
    print(f"n={n:2d}: --check={times['--check']:.3f}s  --expand={times['--expand']:.3f}s")
PY
