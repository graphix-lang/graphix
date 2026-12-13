#!/usr/bin/env python3
# Title: IdeMode::fork drops Ide::lowered, breaking LSP queries in parallel static modules
# Command: python3 design/review-2026-12-12/repro/t-misc-ide-fork-lowered.py
# Expected: Both single-module (mod a) and multi-module (mod a; mod b) projects return
#           the definition, hover ("t: i64"), and 2 references (decl + use) for `t`
#           inside `|z: i64| t + x + z` in `a.gx`.
# Observed: Single-module returns definition, hover ("t: i64"), and 2 references;
#           multi-module (where typecheck0_modules calls IdeMode::fork) returns
#           definition=None, hover=None, and only 1 reference (missing the use in the lambda).

import json
import os
import subprocess
import sys
import tempfile

BIN_DIR = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
GRAPHIX = os.path.join(BIN_DIR, "graphix")


def send(p, msg):
    body = json.dumps(msg).encode("utf-8")
    p.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode("ascii") + body)
    p.stdin.flush()


def recv(p):
    hdr = {}
    while True:
        line = p.stdout.readline()
        if not line:
            return None
        line = line.decode("ascii").strip()
        if not line:
            break
        k, v = line.split(":", 1)
        hdr[k.strip().lower()] = v.strip()
    return json.loads(p.stdout.read(int(hdr["content-length"])).decode("utf-8"))


def query_project(multi: bool):
    with tempfile.TemporaryDirectory(prefix="t-misc-ide-fork-") as d:
        with open(os.path.join(d, "a.gxi"), "w") as f:
            f.write("val y: i64\n")
        a_src = (
            "let x = 1;\n"
            "let y = seq let t = x {\n"
            "    let f = |z: i64| t + x + z;\n"
            "    f(2)\n"
            "}\n"
        )
        with open(os.path.join(d, "a.gx"), "w") as f:
            f.write(a_src)
        if multi:
            with open(os.path.join(d, "b.gxi"), "w") as f:
                f.write("val w: i64\n")
            with open(os.path.join(d, "b.gx"), "w") as f:
                f.write("let w = 2\n")
            main_src = "mod a;\nmod b;\n(a::y, b::w)\n"
        else:
            main_src = "mod a;\na::y\n"
        with open(os.path.join(d, "main.gx"), "w") as f:
            f.write(main_src)

        p = subprocess.Popen(
            [GRAPHIX, "lsp"],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            cwd=d,
        )
        try:
            a_uri = f"file://{d}/a.gx"
            m_uri = f"file://{d}/main.gx"
            send(p, {
                "jsonrpc": "2.0",
                "id": 1,
                "method": "initialize",
                "params": {"processId": None, "rootUri": f"file://{d}", "capabilities": {}},
            })
            while True:
                m = recv(p)
                if m is None or m.get("id") == 1:
                    break
            send(p, {"jsonrpc": "2.0", "method": "initialized", "params": {}})
            for uri, text in [(m_uri, main_src), (a_uri, a_src)]:
                send(p, {
                    "jsonrpc": "2.0",
                    "method": "textDocument/didOpen",
                    "params": {
                        "textDocument": {
                            "uri": uri,
                            "languageId": "graphix",
                            "version": 1,
                            "text": text,
                        }
                    },
                })
            # 2: references on `t` at declaration (line 1, char 16)
            send(p, {
                "jsonrpc": "2.0",
                "id": 2,
                "method": "textDocument/references",
                "params": {
                    "textDocument": {"uri": a_uri},
                    "position": {"line": 1, "character": 16},
                    "context": {"includeDeclaration": True},
                },
            })
            # 3: definition on `t` inside lambda (line 2, char 21)
            send(p, {
                "jsonrpc": "2.0",
                "id": 3,
                "method": "textDocument/definition",
                "params": {
                    "textDocument": {"uri": a_uri},
                    "position": {"line": 2, "character": 21},
                },
            })
            # 4: hover on `t` inside lambda (line 2, char 21)
            send(p, {
                "jsonrpc": "2.0",
                "id": 4,
                "method": "textDocument/hover",
                "params": {
                    "textDocument": {"uri": a_uri},
                    "position": {"line": 2, "character": 21},
                },
            })
            res = {}
            while len(res) < 3:
                m = recv(p)
                if m is None:
                    break
                if m.get("id") in (2, 3, 4):
                    res[m["id"]] = m.get("result")
            send(p, {"jsonrpc": "2.0", "id": 99, "method": "shutdown", "params": None})
            p.stdin.close()
            p.wait(timeout=10)
            return res
        finally:
            if p.poll() is None:
                p.kill()
                p.wait()


def main():
    single = query_project(multi=False)
    multi = query_project(multi=True)
    print(f"single: refs={len(single.get(2) or [])} def={single.get(3) is not None} hover={single.get(4)}")
    print(f"multi:  refs={len(multi.get(2) or [])} def={multi.get(3) is not None} hover={multi.get(4)}")
    if single.get(3) is not None and multi.get(3) is None and multi.get(4) is None:
        print("BUG REPRODUCED: multi-module parallel typecheck0 dropped lowered seq references")
        sys.exit(1)
    sys.exit(0)


if __name__ == "__main__":
    main()
