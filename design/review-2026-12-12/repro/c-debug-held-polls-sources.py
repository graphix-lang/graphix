#!/usr/bin/env python3
# Title: Held runtime keeps polling watch sources, defeating backpressure and growing memory
# Command: timeout -s KILL 30 python3 design/review-2026-12-12/repro/c-debug-held-polls-sources.py
# Expected: While held (`pause`), `GX::run` stops polling `watches` (design/debugger.md),
#   so `sys::fs::watch`'s bounded `mpsc::channel(10)` backpressures and host RSS stays flat.
# Observed: `GX::run` keeps polling `watches` while held (`peek!` and unguarded `select!`
#   arms in `GX::run`) and drains every batch into the unbounded local `custom_tasks` Vec,
#   growing host RSS by ~20+ MiB on 15,000 events while paused.
import os
import shutil
import socket
import subprocess
import tempfile
import time

BIN = os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix")


def rss_mb(pid: int) -> float:
    with open(f"/proc/{pid}/status") as f:
        for line in f:
            if line.startswith("VmRSS:"):
                return int(line.split()[1]) / 1024.0
    return 0.0


tmp = tempfile.mkdtemp(prefix="c-debug-held-poll-")
try:
    wdir = os.path.join(tmp, "watched")
    os.makedirs(wdir)
    prog = os.path.join(tmp, "watch.gx")
    sock = os.path.join(tmp, "debug.sock")
    with open(prog, "w") as f:
        f.write(
            f'let watcher = sys::fs::watch::create(#poll_batch_size: 1, null)$;\n'
            f'let w = sys::fs::watch::watch(watcher, "{wdir}")$;\n'
            f'let ev = sys::fs::watch::events(w);\n'
            f'let n = 0;\n'
            f'n <- ev ~ n + 1;\n'
            f'println("[n]")\n'
        )
    p = subprocess.Popen(
        [BIN, "--no-cache", f"--debug={sock}", prog],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    try:
        for _ in range(200):
            if os.path.exists(sock):
                break
            time.sleep(0.05)
        time.sleep(0.2)
        s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        s.settimeout(5)
        s.connect(sock)
        f = s.makefile("rwb", buffering=0)
        f.readline()
        f.write(b'{"graphix_debug":1}\n{"id":1,"cmd":"pause"}\n')
        print("PAUSE:", f.readline().decode().strip())
        r0 = rss_mb(p.pid)
        for i in range(15000):
            open(os.path.join(wdir, f"f{i}"), "w").close()
        time.sleep(0.5)
        r1 = rss_mb(p.pid)
        f.write(b'{"id":2,"cmd":"print","target":"n"}\n')
        n_held = f.readline().decode().strip()
        print(f"While HELD (15k new files, mpsc cap 10): RSS {r0:.1f} -> {r1:.1f} MiB (delta {r1 - r0:+.1f} MiB)")
        print("PRINT n while held:", n_held)
        s.close()
    finally:
        p.kill()
        p.wait()
finally:
    shutil.rmtree(tmp, ignore_errors=True)
