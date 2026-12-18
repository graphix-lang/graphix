#!/usr/bin/env python3
"""Run the programs behind the semantics paper's rules in three engine modes.

usage: sem_cases.py GRAPHIX data/sem.cases [-j N] [-r N] [-v] [--tmp DIR]
                    [--wrap "CMD"] [ID ...]

A line is `ID | RULES | EXPECTED | PROGRAM`. EXPECTED is the exact sequence of
lines the program prints on stdout, separated by ` / ` (`-` for none). Each
program runs with `--no-cache` in three modes: node-walk only (`--no-fusion`),
default, and forked (`GRAPHIX_PAR=force`), `-r N` times a mode (default 1). A
case passes when every run prints EXPECTED. A failing case is marked MODES
DIFFER when two modes printed different things, and NONDETERMINISTIC when two
runs of one mode did.

A line starting `#!` is a directive. `#! forked-any-order ID ...` lets the
named cases print EXPECTED's lines in any order in forked mode: a forked
cycle performs its effects in no fixed order, and each such case's lines name
the cycle they belong to.

`--wrap "CMD"` puts CMD (split as a shell would) before every run, for a
memory or time cap, e.g. `--wrap "systemd-run --user --wait --collect -q
--pipe -p MemoryMax=8G -p RuntimeMaxSec=60"`; program files are passed by
absolute path, so a wrapper that changes directory is fine. `-j N` runs N
programs at once (default 4); `--tmp DIR` puts the program files under DIR;
`-v` prints every run's output and stderr. Exits 1 if any case fails.
"""
import concurrent.futures as cf
import os, shlex, subprocess, sys, tempfile

MODES = [
    ("walk", ["--no-fusion"], []),
    ("default", [], []),
    ("forked", [], ["GRAPHIX_PAR=force"]),
]


def parse(path):
    cases, any_order = [], set()
    for n, line in enumerate(open(path), 1):
        line = line.rstrip("\n")
        if line.startswith("#!"):
            words = line[2:].split()
            if not words or words[0] != "forked-any-order":
                sys.exit(f"{path}:{n}: unknown directive {line!r}")
            any_order.update(words[1:])
            continue
        if not line.strip() or line.startswith("#"):
            continue
        parts = [s.strip() for s in line.split(" | ", 3)]
        if len(parts) != 4:
            sys.exit(f"{path}:{n}: want `ID | RULES | EXPECTED | PROGRAM`")
        ident, rules, expect, prog = parts
        want = [] if expect == "-" else [s.strip() for s in expect.split(" / ")]
        cases.append((ident, rules, want, prog))
    return cases, any_order


def run(wrap, binary, path, flags, env):
    cmd = list(wrap) + (["env"] + env if env else []) + [binary, "--no-cache"] + flags + [path]
    try:
        r = subprocess.run(cmd, capture_output=True, text=True, timeout=90)
    except subprocess.TimeoutExpired:
        return ("<timeout>",), ""
    out = [l.rstrip() for l in r.stdout.splitlines() if l.strip()]
    if r.returncode != 0:
        out.append(f"<exit {r.returncode}>")
    return tuple(out), r.stderr


def one(wrap, binary, tmp, repeat, case):
    ident, rules, want, prog = case
    path = os.path.join(tmp, f"{ident}.gx")
    with open(path, "w") as f:
        f.write(prog + "\n")
    return case, {name: [run(wrap, binary, path, flags, env) for _ in range(repeat)]
                  for name, flags, env in MODES}


def take(args, flag, default):
    if flag not in args:
        return default
    i = args.index(flag)
    value = args[i + 1]
    del args[i:i + 2]
    return value


def main():
    args = sys.argv[1:]
    verbose = "-v" in args
    args = [a for a in args if a != "-v"]
    jobs = int(take(args, "-j", 4))
    repeat = int(take(args, "-r", 1))
    scratch = take(args, "--tmp", None)
    wrap = shlex.split(take(args, "--wrap", ""))
    if scratch:
        os.makedirs(scratch, exist_ok=True)
    if len(args) < 2:
        sys.exit(__doc__)
    binary, cases_path, only = os.path.abspath(args[0]), args[1], set(args[2:])
    cases, any_order = parse(cases_path)
    cases = [c for c in cases if not only or c[0] in only]
    tmp = os.path.abspath(tempfile.mkdtemp(prefix="semcases-", dir=scratch))
    bad = differ = nondet = 0
    with cf.ThreadPoolExecutor(jobs) as pool:
        results = list(pool.map(lambda c: one(wrap, binary, tmp, repeat, c), cases))
    for (ident, rules, want, _), got in results:
        want = tuple(want)
        seen = {name: {out for out, _ in runs} for name, runs in got.items()}

        def fits(name, out):
            if name == "forked" and ident in any_order:
                return sorted(out) == sorted(want)
            return out == want

        good = all(fits(name, o) for name, outs in seen.items() for o in outs)
        modes_differ = len({frozenset(o) for o in seen.values()}) > 1
        mode_nondet = any(len(o) > 1 for o in seen.values())
        bad += not good
        differ += modes_differ and not good
        nondet += mode_nondet
        marks = [m for m, on in (("MODES DIFFER", modes_differ),
                                 ("NONDETERMINISTIC", mode_nondet)) if on]
        tag = " ".join(["pass" if good else "FAIL"] + marks)
        print(f"{tag:34} {ident:6} {rules}")
        if not good or verbose or marks:
            print(f"    want    {' / '.join(want) or '-'}")
            for name, outs in seen.items():
                for o in sorted(outs):
                    if o != want or verbose:
                        n = sum(1 for out, _ in got[name] if out == o)
                        print(f"    {name:7} {' / '.join(o) or '-'}   ({n} of {repeat})")
            errs = {e.strip() for runs in got.values() for _, e in runs if e.strip()}
            for e in sorted(errs) if verbose or not good else []:
                print("    stderr: " + e.replace("\n", "\n            ")[:1500])
    print(f"{len(results)} cases, {len(results) - bad} pass in all three modes "
          f"({repeat} run{'s' if repeat > 1 else ''} a mode), {bad} fail, "
          f"{differ} failing with modes that differ, {nondet} with a mode that varied")
    sys.exit(1 if bad else 0)


main()
