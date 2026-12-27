#!/usr/bin/env python3
"""Title: a refused record never says which field is wrong or missing, and past
       512 bytes the message does not show it
Command: python3 design/review-2026-12-26/repro/t-typ-print-record-field-unnamed.py [GRAPHIX]
Expected: each message names the field: "field_39 is string, not i64" for the
  first, "field_39 is missing" for the second.
Observed (0ea245d8e): both programs get the same message, "type mismatch S does
  not contain { field_00: i64, .., field_33: i64, ..." cut at 512 bytes: every
  field it shows is right, and field_39 is in neither.
"""
import os, subprocess, sys, tempfile

G = sys.argv[1] if len(sys.argv) > 1 else os.path.join(
    os.environ.get("GRAPHIX_BIN_DIR", "/home/eric/tmp/review-2026-12-26/bin"), "graphix")
names = [f"field_{i:02}" for i in range(40)]
typ = "type S = {" + ", ".join(f"{n}: i64" for n in names) + "};\n"
rows = {
    "field_39 is a string": [f"{n}: 1" for n in names[:-1]] + ['field_39: "a"'],
    "field_39 is missing": [f"{n}: 1" for n in names[:-1]],
}
said = []
for what, fields in rows.items():
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, "p.gx")
        open(p, "w").write(typ + "let s: S = {" + ", ".join(fields) + "};\ns\n")
        r = subprocess.run(["timeout", "-s", "KILL", "30", G, "--no-cache", "--check", p],
                           capture_output=True, text=True)
        msg = [l.strip() for l in (r.stdout + r.stderr).splitlines() if "type mismatch" in l]
        said.append(msg)
        print(f"--- {what} (exit {r.returncode})", *msg, sep="\n")
print("same message:", said[0] == said[1], " names field_39:", "field_39" in str(said))
