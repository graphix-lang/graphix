#!/usr/bin/env python3
"""Run the programs behind the runtime paper's statements, each in the modes
its case names.

usage: rt_cases.py GRAPHIX data/rt.cases [-j N] [-v] [--tmp DIR]
                   [--wrap "CMD"] [--tex DIR] [ID ...]

A line is `ID | MODES | EXPECTED | PROGRAM`.

MODES is a space-separated list of mode names (below) and `NAME=VALUE`
words; every run of the case gets the `NAME=VALUE` words in its environment,
and the case runs once in each named mode.

  walk         --no-fusion: the walker alone
  jit          the default: fusion on
  walk-forked  --no-fusion, GRAPHIX_PAR=force: every fork point forks
  jit-forked   GRAPHIX_PAR=force
  unpruned     --no-fusion, GRAPHIX_PRUNE=off: every boundary walked
  prune-audit  --no-fusion, GRAPHIX_PRUNE=audit: every boundary pruning
               would skip is walked and must change nothing
  quiet-audit  GRAPHIX_QUIET=audit: a reader that takes a quiet value must
               find the value it holds
  par-audit    GRAPHIX_PAR=force, GRAPHIX_PAR_AUDIT=1: no forked branch may
               read what a sibling published in the same cycle
  stats        --fusion-stats: the output is the `fusion:` line it writes
               to stderr
  regions      GRAPHIX_DBG_REGION=1: the output is one line for each region
               that fused, naming the bindings it reads from outside, the
               lines sorted (fusion runs in parallel, so its order is not
               fixed)
  expand       --expand: build without running

EXPECTED is the exact sequence of lines a run prints on stdout, separated
by ` / ` (`-` for none), with `<exit N>` last when the exit status is N, not
0. `no "TEXT" ...` instead says the run exits with a nonzero status and
every TEXT occurs in its stderr.

PROGRAM is the program's text on one line, or `listing NAME`: the
lstlisting environment with `name=NAME` in the paper's sections (`--tex`,
default runtime/ beside data/), followed by the line
`sys::exit(sys::time::after_idle(duration:100.ms, 0))` unless the listing
calls `sys::exit` itself. A listing is also checked as printed, alone, with
`--check`.

Every run uses `--no-cache`. `--wrap "CMD"` puts CMD (split as a shell
would) before every run, for a memory or time cap. `-j N` runs N cases at
once (default 4). Exits 1 if any case fails.
"""
import concurrent.futures as cf
import glob
import os
import re
import shlex
import subprocess
import sys
import tempfile

EXIT = "sys::exit(sys::time::after_idle(duration:100.ms, 0))"

MODES = {
    "walk": (["--no-fusion"], []),
    "jit": ([], []),
    "walk-forked": (["--no-fusion"], ["GRAPHIX_PAR=force"]),
    "jit-forked": ([], ["GRAPHIX_PAR=force"]),
    "unpruned": (["--no-fusion"], ["GRAPHIX_PRUNE=off"]),
    "prune-audit": (["--no-fusion"], ["GRAPHIX_PRUNE=audit"]),
    "quiet-audit": ([], ["GRAPHIX_QUIET=audit"]),
    "par-audit": ([], ["GRAPHIX_PAR=force", "GRAPHIX_PAR_AUDIT=1"]),
    "stats": (["--fusion-stats"], []),
    "regions": ([], ["GRAPHIX_DBG_REGION=1"]),
    "expand": (["--expand"], []),
}


def listings(tex_dir):
    found = {}
    for path in sorted(glob.glob(os.path.join(tex_dir, "*.tex"))):
        text = open(path).read()
        pat = r"\\begin\{lstlisting\}\[([^\]]*)\]\n(.*?)\n\\end\{lstlisting\}"
        for m in re.finditer(pat, text, re.S):
            opts = dict(o.split("=", 1) for o in m.group(1).split(",") if "=" in o)
            if "name" in opts:
                found[opts["name"].strip()] = m.group(2)
    return found


def parse(path, tex):
    cases = []
    for n, line in enumerate(open(path), 1):
        line = line.rstrip("\n")
        if not line.strip() or line.startswith("#"):
            continue
        parts = [s.strip() for s in line.split(" | ", 3)]
        if len(parts) != 4:
            sys.exit(f"{path}:{n}: want `ID | MODES | EXPECTED | PROGRAM`")
        ident, modes, expect, prog = parts
        env = [w for w in modes.split() if "=" in w]
        names = [w for w in modes.split() if "=" not in w]
        for m in names:
            if m not in MODES:
                sys.exit(f"{path}:{n}: unknown mode {m!r}")
        refusal = re.fullmatch(r'no( "[^"]*")+', expect)
        want = (Refusal(re.findall(r'"([^"]*)"', expect)) if refusal else
                tuple([] if expect == "-" else [s.strip() for s in expect.split(" / ")]))
        listing = None
        if prog.startswith("listing "):
            name = prog.split(None, 1)[1]
            if name not in tex:
                sys.exit(f"{path}:{n}: no listing named {name!r}")
            listing = tex[name]
            prog = listing if "sys::exit" in listing else listing + "\n" + EXIT
        cases.append((ident, names, env, want, prog, listing))
    return cases


def regions(stderr):
    inputs = {}
    for m in re.finditer(r"^DBGREGION (\S+) input\[\d+\] name=(\S+)", stderr, re.M):
        inputs.setdefault(m.group(1), []).append(m.group(2))
    return sorted(" ".join(sorted(names)) for names in inputs.values())


def run(wrap, binary, path, flags, env):
    env_words = ["env"] + env if env else []
    cmd = list(wrap) + env_words + [binary, "--no-cache"] + flags + [path]
    try:
        r = subprocess.run(cmd, capture_output=True, text=True, timeout=90)
    except subprocess.TimeoutExpired:
        return ("<timeout>",), "", -1
    out = [l.rstrip() for l in r.stdout.splitlines() if l.strip()]
    if "--fusion-stats" in flags:
        out = [l.rstrip() for l in r.stderr.splitlines() if l.startswith("fusion:")]
    if "GRAPHIX_DBG_REGION=1" in env:
        out = regions(r.stderr)
    if r.returncode != 0:
        out.append(f"<exit {r.returncode}>")
    return tuple(out), r.stderr, r.returncode


def fits(want, got):
    out, err, code = got
    if refused(want):
        return code not in (0, -1) and all(t in err for t in want)
    return out == want


class Refusal(tuple):
    """The texts a refused run's stderr must hold."""


def refused(want):
    return isinstance(want, Refusal)


def one(wrap, binary, tmp, case):
    ident, names, env, want, prog, listing = case
    path = os.path.join(tmp, f"{ident}.gx")
    with open(path, "w") as f:
        f.write(prog + "\n")
    got = {m: run(wrap, binary, path, MODES[m][0], env + MODES[m][1]) for m in names}
    checked = None
    if listing is not None:
        lpath = os.path.join(tmp, f"{ident}-listing.gx")
        with open(lpath, "w") as f:
            f.write(listing + "\n")
        checked = run(wrap, binary, lpath, ["--check"], [])
    return case, got, checked


def take(args, flag, default):
    if flag not in args:
        return default
    i = args.index(flag)
    value = args[i + 1]
    del args[i:i + 2]
    return value


def show(want):
    if refused(want):
        return "no " + " ".join(f'"{t}"' for t in want)
    return " / ".join(want) or "-"


def main():
    args = sys.argv[1:]
    verbose = "-v" in args
    args = [a for a in args if a != "-v"]
    jobs = int(take(args, "-j", 4))
    scratch = take(args, "--tmp", None)
    wrap = shlex.split(take(args, "--wrap", ""))
    tex_dir = take(args, "--tex", None)
    if len(args) < 2:
        sys.exit(__doc__)
    binary, cases_path, only = os.path.abspath(args[0]), args[1], set(args[2:])
    tex_dir = tex_dir or os.path.join(
        os.path.dirname(os.path.abspath(cases_path)), "..", "runtime")
    if scratch:
        os.makedirs(scratch, exist_ok=True)
    cases = [c for c in parse(cases_path, listings(tex_dir)) if not only or c[0] in only]
    tmp = os.path.abspath(tempfile.mkdtemp(prefix="rtcases-", dir=scratch))
    bad = 0
    with cf.ThreadPoolExecutor(jobs) as pool:
        results = list(pool.map(lambda c: one(wrap, binary, tmp, c), cases))
    for (ident, names, env, want, _, listing), got, checked in results:
        good = all(fits(want, g) for g in got.values())
        listing_ok = checked is None or checked[2] == 0
        ok = good and listing_ok
        bad += not ok
        label = " ".join(env + names)
        print(f"{'pass' if ok else 'FAIL':5} {ident:6} {label}")
        if not ok or verbose:
            print(f"    want    {show(want)}")
            for m, (out, err, code) in got.items():
                if verbose or not fits(want, (out, err, code)):
                    print(f"    {m:12} {' / '.join(out) or '-'}")
                    if err.strip():
                        print("        stderr: " + err.strip().replace("\n", "\n        ")[:1500])
            if not listing_ok:
                print("    the listing as printed does not pass --check:")
                print("        " + checked[1].strip().replace("\n", "\n        ")[:1500])
    print(f"{len(results)} cases, {len(results) - bad} pass, {bad} fail")
    sys.exit(1 if bad else 0)


main()
