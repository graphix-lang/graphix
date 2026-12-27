#!/usr/bin/env python3
"""A record updated field by field with `{st with f: v}` checks in time 4^fields

command:  python3 t-bounds-mod-update-exponential.py    (GRAPHIX=path/to/graphix to override)
expected: flat in the number of fields, as the same writes spelled as literals are
          (`st <- {f0: st.f0, .., f3: v}`, the last column)
observed: seconds of `graphix --check`, debug build
          fields    nulls   messages    literal
               8     0.4        0.2        0.2
              10     5.6        0.9        0.2
              11    25          3.1        0.2
              12    > 30       12          0.2
          The type inferred for `st` is the union of all 2^fields records, each field at its
          first type or at its written one (GRAPHIX_BOUNDS_DEBUG=cells lists them).
"""
import os, subprocess, tempfile, time

G = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")

def nulls(n):
    return ("let mut st = {" + ", ".join(f"f{i}: null" for i in range(n)) + "};\n"
            + "\n".join(f"st <- {{st with f{i}: {i}}};" for i in range(n)) + "\nst")

def messages(n):
    init = ", ".join(f"f{i}: " + ("null" if i % 2 else "[]") for i in range(n))
    arms = ",\n".join(
        f"  `M{i}(v) => " + (f"{{st with f{i}: v}}" if i % 2
                             else f"{{st with f{i}: array::push(st.f{i}, v)}}")
        for i in range(n))
    return (f"let mut msg = never();\nlet mut st = {{{init}}};\nst <- select msg {{\n{arms}\n}};\n"
            + "\n".join(f"msg <- `M{i}({i});" for i in range(n)) + "\nst")

def literal(n):
    return ("let mut st = {" + ", ".join(f"f{i}: null" for i in range(n)) + "};\n"
            + "\n".join("st <- {" + ", ".join(f"f{j}: " + (str(i) if i == j else f"st.f{j}")
                                              for j in range(n)) + "};" for i in range(n))
            + "\nst")

with tempfile.TemporaryDirectory() as d:
    print("fields" + "".join(f"{f.__name__:>11}" for f in (nulls, messages, literal)))
    for n in (6, 8, 10, 11, 12):
        row = f"{n:6}"
        for f in (nulls, messages, literal):
            p = os.path.join(d, "p.gx")
            open(p, "w").write(f(n))
            t = time.time()
            rc = subprocess.run(["timeout", "-s", "KILL", "30", G, "--no-cache", "--check", p],
                                capture_output=True).returncode
            row += f"{time.time() - t:11.2f}" if rc == 0 else f"{'rc=' + str(rc):>11}"
        print(row, flush=True)
