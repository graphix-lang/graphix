#!/usr/bin/env python3
# Hovers every `let NAME` of a .gx file through `graphix lsp` and prints the
# answers (the REPL's `-:` line prints a type by the same `display_type`).
# Usage: GRAPHIX=<graphix binary> python3 t-keys-hover.py FILE.gx [RUNS]
# With RUNS > 1 it starts that many servers and prints each distinct answer
# with how many of them gave it.
import collections, json, os, re, subprocess, sys

G = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")


def hovers(path):
    path = os.path.abspath(path)
    text = open(path).read()
    uri = "file://" + path
    p = subprocess.Popen(
        ["timeout", "-s", "KILL", "60", G, "--no-cache", "lsp"],
        stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
    )

    def send(o):
        b = json.dumps({"jsonrpc": "2.0", **o}).encode()
        p.stdin.write(b"Content-Length: %d\r\n\r\n" % len(b) + b)
        p.stdin.flush()

    def answer(i):
        while True:
            n = 0
            while (l := p.stdout.readline().strip()):
                if l.lower().startswith(b"content-length:"):
                    n = int(l.split(b":")[1])
            m = json.loads(p.stdout.read(n))
            if m.get("id") == i:
                return m.get("result")

    send({"id": 1, "method": "initialize", "params": {
        "processId": None, "rootUri": "file://" + os.path.dirname(path), "capabilities": {}}})
    answer(1)
    send({"method": "initialized", "params": {}})
    send({"method": "textDocument/didOpen", "params": {"textDocument": {
        "uri": uri, "languageId": "graphix", "version": 1, "text": text}}})
    out, i = [], 2
    for ln, l in enumerate(text.split("\n")):
        if l.startswith("//"):
            continue
        for m in re.finditer(r"\blet ([a-z_][a-z0-9_]*)", l):
            send({"id": i, "method": "textDocument/hover", "params": {
                "textDocument": {"uri": uri}, "position": {"line": ln, "character": m.start(1)}}})
            r = answer(i)
            out.append(r["contents"]["value"].split("\n")[1] if r else "no hover")
            i += 1
    p.kill()
    p.wait()
    return out


runs = int(sys.argv[2]) if len(sys.argv) > 2 else 1
seen = collections.OrderedDict()
for _ in range(runs):
    for h in hovers(sys.argv[1]):
        seen[h] = seen.get(h, 0) + 1
for h, n in sorted(seen.items(), key=lambda x: x[0]) if runs > 1 else seen.items():
    print(f"{n:3} {h}" if runs > 1 else h)
