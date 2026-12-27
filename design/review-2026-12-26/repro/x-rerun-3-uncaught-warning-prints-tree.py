# The "raised from function call .. will not be caught" warning prints the error's type
# whole: 2^depth bytes for a type that shares its parts. (a variant of t-cast-06)
#
# Run:      python3 x-rerun-3-uncaught-warning-prints-tree.py [path to graphix]
# Expected: the type cut at `Brief::BYTES` (512), as every type mismatch cuts it:
#           `let e: null = error(x); e` in place of the last two lines writes 875 bytes
# Observed: bytes on stderr of `graphix --check` (exit 0, one warning):
#           depth 16: 458,915   20: 7,340,195   22: 29,360,291   24: 117,440,675
import os, subprocess, sys, tempfile
BIN = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"
TAILS = {
    "warning": "let f = |v| error(v)?;\nf(x)\n",
    "refusal": "let e: null = error(x);\ne\n",
}
with tempfile.TemporaryDirectory() as d:
    for name, tail in TAILS.items():
        for n in (4, 16, 20, 22, 24):
            p = os.path.join(d, "p.gx")
            with open(p, "w") as f:
                f.write("let x = 1;\n" + "let x = (x, x);\n" * n + tail)
            r = subprocess.run(["timeout", "-s", "KILL", "60", BIN, "--no-cache", "--check", p],
                               capture_output=True)
            print(f"{name}  depth {n}: {len(r.stderr)} bytes, exit {r.returncode}", flush=True)
