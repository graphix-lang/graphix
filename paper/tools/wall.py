#!/usr/bin/env python3
"""wall.py FILE.gx NAME=BIN [NAME=BIN..]: wall-clock time of `--check --no-cache`
on one input under several binaries, the median, least and most of 21 runs taken in
turn, each at real-time priority and pinned to CPUs 8-15 (so that other work on the
machine does not take the cores; it still shares caches and memory with it)."""
import subprocess, time, statistics, sys
f = sys.argv[1]; bins = dict(a.split('=') for a in sys.argv[2:]); n = 21
ts = {k: [] for k in bins}
for i in range(n):
    for k, b in bins.items():
        t = time.perf_counter()
        subprocess.run(['chrt', '-f', '50', 'taskset', '-c', '8-15', 'timeout', '30', b, '--no-cache', '--check', f], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        ts[k].append((time.perf_counter() - t) * 1000)
for k in bins: print(k, 'median %.1f ms  min %.1f  max %.1f' % (statistics.median(ts[k]), min(ts[k]), max(ts[k])))
