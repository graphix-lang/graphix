#!/usr/bin/env python3
# Title: Type::read_off walks type DAGs as trees, causing exponential O(2^n) hang/OOM in LSP hover and REPL
# Command: python3 design/review-2026-12-12/repro/t-holds-readoff-dag-blowup.py
# Expected: LSP textDocument/hover completes in O(n) time (< 0.5s at n=22), matching `graphix --check` (~0.13s at n=25)
# Observed: Hover scales as ~4x per +2 levels (n=14: ~0.17s, n=16: ~0.23s, n=18: ~0.60s, n=20: ~3.0s, n=22: >10s timeout)

import json, os, subprocess, tempfile, time

bin_dir = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
graphix = os.path.join(bin_dir, "graphix")

def lsp_msg(obj):
    body = json.dumps(obj).encode("utf-8")
    return f"Content-Length: {len(body)}\r\n\r\n".encode("ascii") + body

def read_msg(proc):
    headers = {}
    while True:
        line = proc.stdout.readline()
        if not line:
            return None
        if line in (b"\r\n", b"\n"):
            break
        k, v = line.decode("ascii").split(":", 1)
        headers[k.strip().lower()] = v.strip()
    return json.loads(proc.stdout.read(int(headers["content-length"])))

with tempfile.TemporaryDirectory() as tmp:
    for n in [14, 16, 18, 20, 22]:
        path = os.path.join(tmp, f"dag_{n}.gx")
        lines = ["let f = |x| {", "  let p0 = (x, x);"]
        for i in range(1, n):
            lines.append(f"  let p{i} = (p{i-1}, p{i-1});")
        lines += [f"  p{n-1}", "};", "0"]
        text = "\n".join(lines) + "\n"
        with open(path, "w") as f:
            f.write(text)

        t_chk = time.monotonic()
        chk = subprocess.run(
            ["timeout", "-s", "KILL", "10", graphix, "--no-cache", "--check", path],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        )
        dt_chk = time.monotonic() - t_chk

        proc = subprocess.Popen(
            ["timeout", "-s", "KILL", "10", graphix, "--no-cache", "lsp"],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        )
        uri = "file://" + path
        proc.stdin.write(lsp_msg({
            "jsonrpc": "2.0", "id": 1, "method": "initialize",
            "params": {"processId": None, "rootUri": "file://" + tmp, "capabilities": {}},
        }))
        proc.stdin.flush()
        while True:
            m = read_msg(proc)
            if m is None or m.get("id") == 1:
                break
        proc.stdin.write(lsp_msg({"jsonrpc": "2.0", "method": "initialized", "params": {}}))
        proc.stdin.write(lsp_msg({
            "jsonrpc": "2.0", "method": "textDocument/didOpen",
            "params": {"textDocument": {"uri": uri, "languageId": "graphix", "version": 1, "text": text}},
        }))
        proc.stdin.flush()
        t0 = time.monotonic()
        proc.stdin.write(lsp_msg({
            "jsonrpc": "2.0", "id": 2, "method": "textDocument/hover",
            "params": {"textDocument": {"uri": uri}, "position": {"line": 0, "character": 4}},
        }))
        proc.stdin.flush()
        got = None
        while True:
            m = read_msg(proc)
            if m is None:
                break
            if m.get("id") == 2:
                got = m
                break
        dt_lsp = time.monotonic() - t0
        proc.kill()
        proc.wait()
        print(f"n={n}: --check={dt_chk:.3f}s (rc={chk.returncode}), lsp hover={dt_lsp:.3f}s (reply={got is not None})")
