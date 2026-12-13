#!/usr/bin/env python3
# Escaped closures fused after Lambda::delete leak compiled JIT machine code,
# BodyRecords, emission caches, and arena generations forever.
#
#   timeout -s KILL 120 python3 design/review-2026-12-12/repro/x-leaks-escaped-jit.py
#
# Feeds the REPL N pairs of inputs:
#   `escaped`: input 1 defines `f` and `g` (calling `f`) and stores `saved <- g`
#     without calling `g`; input 2 drops input 1 (running Lambda::delete while
#     em.mentions_def(f.id) is false, so forget_def is a no-op) and then calls
#     `saved(i)`, which fuses `g` and `f` into Emission and the JIT Generation.
#     When `saved` is overwritten, `f` is never forgotten and keeps its
#     BodyRecord refcount > 1, inflating Generation::live so mostly_dead stops
#     triggering reclamation.
#   `control`: calls `g(i)` inside input 1 before it is dropped (forget_def
#     succeeds and Generation::sweep/relocate reclaims every dead kernel).
#
# expected: RSS stays flat for both `escaped` and `control`.
# observed:
#   escaped: n=1000:97MB n=2000:102MB n=3000:108MB n=4000:114MB
#   control: n=1000:97MB n=2000:100MB n=3000:98MB  n=4000:100MB
#   massif pins the heap growth to fusion::emit::jit::backend
#   <- Jit::link <- CallSite::fuse_bound.
import os, subprocess, tempfile

BIN = os.environ.get(
    "GRAPHIX",
    os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix"),
)
N = int(os.environ.get("N", "2000"))

def big_body(i):
    terms = " + ".join(f"(y * {k} + {i + k})" for k in range(1, 35))
    return f"let f = |y: i64| {terms}; let g = |x: i64| f(x) + f(x + 1)"

def run_case(name, escaped):
    with tempfile.NamedTemporaryFile("w", suffix=".txt", delete=False) as f:
        f.write("let saved: fn(i64) -> i64 = |x| x\n")
        for i in range(N):
            b = big_body(i)
            if escaped:
                f.write(f"{{ {b}; saved <- g; 0 }}\n")
                f.write(f"saved({i})\n")
            else:
                f.write(f"{{ {b}; g({i}) }}\n")
                f.write(f"{i}\n")
        path = f.name
    p = subprocess.Popen(
        [BIN, "--no-cache"],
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

run_case("escaped", True)
run_case("control", False)
