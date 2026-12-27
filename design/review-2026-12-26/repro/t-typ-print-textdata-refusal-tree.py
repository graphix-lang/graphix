#!/usr/bin/env python3
"""Title: a JsonData or TomlData refusal prints whole types, 2^depth bytes for
       a type that shares its parts
Command: python3 design/review-2026-12-26/repro/t-typ-print-textdata-refusal-tree.py [GRAPHIX]
Expected: a message of a bounded size, as the mismatch over the same x is.
Observed (0ea245d8e): the json and toml refusals double with each line:
  about 58 KB at n=12, 918 KB at n=16, 3.7 MB at n=18; the mismatch is 757
  bytes at every n from 12.
"""
import os, subprocess, sys, tempfile

G = sys.argv[1] if len(sys.argv) > 1 else os.path.join(
    os.environ.get("GRAPHIX_BIN_DIR", "/home/eric/tmp/review-2026-12-26/bin"), "graphix")
TAILS = {
    "json": 'json::write_str(select c { true => x, false => "a" })\n',
    "toml": "toml::write_str(x)\n",
    "mismatch": "let z: i64 = x; z\n",
}
for name, tail in TAILS.items():
    for n in (3, 12, 16, 18):
        with tempfile.TemporaryDirectory() as d:
            p = os.path.join(d, "p.gx")
            open(p, "w").write(
                "let c = true;\nlet x = 1;\n" + "let x = (x, x);\n" * n + tail)
            r = subprocess.run(["timeout", "-s", "KILL", "60", G, "--no-cache", "--check", p],
                               capture_output=True)
            print(f"{name:9} {n:3} lines: exit={r.returncode} {len(r.stdout + r.stderr):9} bytes",
                  flush=True)
