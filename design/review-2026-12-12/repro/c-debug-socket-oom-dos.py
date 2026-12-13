#!/usr/bin/env python3
# Title: Unbounded debugger line reads and event queues allow a client to OOM the host program
# Command: timeout -s KILL 30 python3 design/review-2026-12-12/repro/c-debug-socket-oom-dos.py
# Expected:
#   Case 1: Oversized line without newline is rejected with bounded memory usage.
#   Case 2: A stalled/non-reading session has bounded event buffering or is dropped,
#     keeping host program RSS bounded.
# Observed:
#   Case 1: Sending 64 MiB without '\n' before hello grows host RSS by ~64 MiB immediately.
#   Case 2: A stalled session watching a live counter grows host RSS by >100 MiB in 1.6 s
#     (~65 MiB/s) without bound until OOM.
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


def wait_sock(path: str) -> None:
    for _ in range(200):
        if os.path.exists(path):
            return
        time.sleep(0.05)
    raise RuntimeError(f"socket {path} did not appear")


tmp = tempfile.mkdtemp(prefix="c-debug-oom-")
try:
    # Case 1: Unbounded line read before hello
    prog1 = os.path.join(tmp, "idle.gx")
    sock1 = os.path.join(tmp, "line.sock")
    with open(prog1, "w") as f:
        f.write('let x = 1;\nx <- never();\nprintln("[x]")\n')

    p1 = subprocess.Popen(
        [BIN, "--no-cache", f"--debug={sock1}", prog1],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    try:
        wait_sock(sock1)
        base1 = rss_mb(p1.pid)
        s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        s.connect(sock1)
        chunk = b"a" * (1024 * 1024)
        for _ in range(64):
            s.sendall(chunk)
        time.sleep(0.3)
        after1 = rss_mb(p1.pid)
        print(f"Case 1 (64 MiB without newline): RSS {base1:.1f} -> {after1:.1f} MiB (delta {after1 - base1:+.1f} MiB)")
        s.close()
    finally:
        p1.kill()
        p1.wait()

    # Case 2: Stalled client (never reads) with an active watch
    prog2 = os.path.join(tmp, "counter.gx")
    sock2 = os.path.join(tmp, "hang.sock")
    with open(prog2, "w") as f:
        f.write("let n = 0;\nn <- n + 1;\nnever()\n")

    p2 = subprocess.Popen(
        [BIN, "--no-cache", f"--debug={sock2}", prog2],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    try:
        wait_sock(sock2)
        base2 = rss_mb(p2.pid)
        s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        s.connect(sock2)
        s.sendall(b'{"graphix_debug":1}\n{"id":1,"cmd":"watch","target":"n"}\n')
        for step in range(1, 5):
            time.sleep(0.4)
            cur = rss_mb(p2.pid)
            print(f"Case 2 (stalled client, t={step * 0.4:.1f}s): RSS {cur:.1f} MiB (delta {cur - base2:+.1f} MiB)")
        s.close()
    finally:
        p2.kill()
        p2.wait()
finally:
    shutil.rmtree(tmp, ignore_errors=True)
