#!/usr/bin/env python3
# FusionCtx::fingerprints.by_instance and Emission::caches.referenced leak
# unboundedly on failed fusion attempts.
#
#   timeout -s KILL 120 python3 design/review-2026-12-12/repro/x-leaks-fusion-attempt-cache.py
#
# Feeds the REPL N expression inputs (each dropped before the next, so
# forget_failures cleans FusionStats::failed and bound_failures): each input
# defines a chain of 16 lambdas whose leaf calls `count(x)` (declined by
# fusion). build_lambda_kernel inserts every callee into
# FusionCtx::fingerprints.by_instance (cleared only in kernel_node when a
# kernel splices) and Emission::cache_kernel inserts them into
# Emission::caches.referenced (which Emission::forget_attempt never cleans,
# and Emission::forget skips clearing when caches.kernels is empty).
#
# expected: RSS stays flat with fusion on, matching `--no-fusion`.
# observed:
#   fusion_on:  n=1000:94MB n=2000:97MB n=3000:100MB n=4000:104MB n=5000:107MB
#   fusion_off: n=1000:93MB n=2000:93MB n=3000:93MB  n=4000:93MB  n=5000:93MB
#   massif pins the growth to BodyPrint::new / HashMap<LambdaInstanceId, BodyPrint>
#   in FusionCtx::fingerprint_rec and Emission::cache_kernel.
import os, subprocess, tempfile

BIN = os.environ.get(
    "GRAPHIX",
    os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix"),
)
N = int(os.environ.get("N", "5000"))

def make_line(i):
    return (
        "{ let f0 = |x: i64| count(x) + " + str(i) + "; "
        + " ".join(f"let f{k} = |x: i64| f{k-1}(x) + {k};" for k in range(1, 16))
        + " f15(1) }"
    )

def run_case(name, extra_args):
    with tempfile.NamedTemporaryFile("w", suffix=".txt", delete=False) as f:
        for i in range(N):
            f.write(make_line(i) + "\n")
        path = f.name
    p = subprocess.Popen(
        [BIN, "--no-cache"] + extra_args,
        stdin=open(path), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
    )
    n, samples = 0, []
    try:
        for line in p.stdout:
            if line.startswith(b"-:"):
                n += 1
                if n % 1000 == 0:
                    rss = "?"
                    try:
                        for l in open(f"/proc/{p.pid}/status"):
                            if l.startswith("VmRSS:"):
                                rss = f"{int(l.split()[1]) // 1024}MB"
                    except FileNotFoundError:
                        pass
                    samples.append(f"n={n}:{rss}")
                    print(f"[{name}] n={n} rss={rss}", flush=True)
    finally:
        if p.poll() is None:
            p.kill()
        p.communicate(timeout=10)
        os.unlink(path)
    print(f"[{name}] DONE ({' '.join(samples)})", flush=True)

run_case("fusion_on", [])
run_case("fusion_off", ["--no-fusion"])
