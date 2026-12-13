#!/usr/bin/env python3
# Title: coretraits::call_hook_over ignores ctx.control.interrupted(), so Eq::hash self-recursion blows past GRAPHIX_STACK_BUDGET
# Command: timeout -s KILL 30 python3 design/review-2026-12-12/repro/c-traits-hash-hook-ignores-interrupt.py
# Expected: Runtime exits with stack budget error once GRAPHIX_STACK_BUDGET=1M is exceeded.
# Observed: Logs "stack budget (1048576 bytes) exceeded by a recursion — aborting the runtime",
#   allocates a +32 MiB stack segment, and keeps recursing and growing RSS indefinitely until killed.

import os
import subprocess
import tempfile
import time

bin_dir = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
graphix = os.path.join(bin_dir, "graphix")

nest = "a"
for _ in range(64):
    nest = f"({nest}, 1)"

prog = f"""type W = Abstract<i64>;
impl Eq for W {{
    let eq = |a, b| a.0 == b.0;
    let hash = |a| {nest}
}};
let r = array::dedup([W(1)]);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
r
"""

with tempfile.NamedTemporaryFile("w", suffix=".gx", delete=False) as f:
    f.write(prog)
    path = f.name

try:
    env = os.environ.copy()
    env["RUST_LOG"] = "error"
    env["GRAPHIX_STACK_BUDGET"] = "1M"
    p = subprocess.Popen(
        [graphix, "--no-cache", path],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        env=env,
        text=True,
    )
    for i in range(12):
        time.sleep(0.5)
        if p.poll() is not None:
            print(f"exited cleanly at t={(i+1)*0.5:.1f}s rc={p.returncode}")
            break
        with open(f"/proc/{p.pid}/status") as sf:
            st = [l.strip() for l in sf if l.startswith(("VmSize:", "VmRSS:"))]
        print(f"t={(i+1)*0.5:.1f}s " + " ".join(st), flush=True)
    else:
        print("STILL RUNNING after 6s — killing", flush=True)
        p.kill()
    out, err = p.communicate()
    if out:
        print("STDOUT:", out[:400])
    if err:
        print("STDERR:", err[:600])
finally:
    os.unlink(path)
