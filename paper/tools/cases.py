#!/usr/bin/env python3
"""Run the programs behind the paper's rules through `graphix --check`.

usage: cases.py GRAPHIX data/rules.cases

A line is `ID | EXPECT | PROGRAM`. EXPECT is `ok`, `no "text"` (refused, with
that text in the message) or `same G` (every line of group G gets one verdict).
Prints one line a program and exits 1 if any expectation fails.
"""
import os, re, subprocess, sys, tempfile

def check(binary, prog, path):
    with open(path, "w") as f:
        f.write(prog + "\n")
    try:
        r = subprocess.run([binary, "--no-cache", "--check", path],
                           capture_output=True, text=True, timeout=120)
    except subprocess.TimeoutExpired:
        return None, "timeout"
    out = [l.strip() for l in (r.stdout + r.stderr).splitlines()
           if l.strip() and not l.lstrip().startswith("warning")]
    return r.returncode == 0, " ".join(out)

def main():
    binary, cases = sys.argv[1:3]
    tmp = os.path.join(tempfile.mkdtemp(), "p.gx")
    bad, groups = 0, {}
    for line in open(cases):
        line = line.rstrip("\n")
        if not line.strip() or line.startswith("#"):
            continue
        ident, expect, prog = [s.strip() for s in line.split(" | ", 2)]
        ok, msg = check(binary, prog, tmp)
        verdict = "timeout" if ok is None else ("ok" if ok else "no")
        m = re.fullmatch(r'no "(.*)"', expect)
        if expect == "ok":
            good = ok is True
        elif m:
            good = ok is False and m.group(1) in msg
        elif expect.startswith("same "):
            groups.setdefault(expect[5:], []).append((ident, verdict))
            good = True
        else:
            sys.exit(f"{ident}: bad expectation {expect!r}")
        bad += not good
        note = "" if good else f"   WANTED {expect}; got: {msg[-200:]}"
        print(f"{'pass' if good else 'FAIL'} {ident:8} {verdict:3}{note}")
    for g, vs in groups.items():
        if len({v for _, v in vs}) != 1:
            bad += 1
            print(f"FAIL group {g}: " + ", ".join(f"{i}={v}" for i, v in vs))
    print(f"{bad} failed")
    sys.exit(1 if bad else 0)

main()
