#!/usr/bin/env python3
"""Count Rust lines under a path at a commit, test code apart.

usage: loc.py REPO COMMIT PATH [PATH..]
Test code is a file named test.rs or *_test.rs, or a top-level
`#[cfg(test)] mod name { .. }` block (closed by a `}` in column 0, as rustfmt
leaves it). Prints: commit, path, code lines, test lines.
With SLOC=1 in the environment, blank lines and `//` comment lines are not
counted on either side.
"""
import os, subprocess, sys

SLOC = os.environ.get("SLOC") == "1"

def counts(line):
    t = line.strip()
    return not SLOC or (t != "" and not t.startswith("//"))

def git(repo, *args):
    return subprocess.run(["git", "-C", repo, *args], check=True,
                          capture_output=True, text=True, errors="replace").stdout

def split(text):
    code = test = 0
    lines = text.split("\n")
    i, n = 0, len(lines)
    while i < n:
        if lines[i].startswith("#[cfg(test)]"):
            j = i + 1
            while j < n and lines[j].startswith("#["):
                j += 1
            if j < n and lines[j].startswith(("mod ", "pub mod ", "pub(crate) mod ")):
                if lines[j].rstrip().endswith(";"):
                    test += sum(counts(l) for l in lines[i:j + 1])
                    i = j + 1
                    continue
                k = j
                while k < n and lines[k] != "}":
                    k += 1
                test += sum(counts(l) for l in lines[i:k + 1])
                i = k + 1
                continue
        code += counts(lines[i])
        i += 1
    return code, test

def main():
    repo, commit, *paths = sys.argv[1:]
    for path in paths:
        files = [f for f in git(repo, "ls-tree", "-r", "--name-only", commit, "--", path).split("\n")
                 if f.endswith(".rs")]
        code = test = 0
        for f in files:
            text = git(repo, "show", f"{commit}:{f}")
            base = f.rsplit("/", 1)[-1]
            if base == "test.rs" or base.endswith("_test.rs") or "/tests/" in f:
                test += sum(counts(l) for l in text.split("\n")) if SLOC else text.count("\n")
            else:
                c, t = split(text)
                code += c
                test += t
        print(f"{commit[:9]} {path} code={code} test={test} files={len(files)}")

main()
