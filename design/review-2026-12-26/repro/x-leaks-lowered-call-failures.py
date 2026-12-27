#!/usr/bin/env python3
# Every http request leaves a FusionFailure record behind, and so does every
# run-time bind of a function with a lowered trait call whose result does not
# fuse.
#
# run:      python3 x-leaks-lowered-call-failures.py [SECS]     (default 40 a run)
# expected: memory holds steady in all four runs: a request's (a bind's)
#           instance is deleted once it answered, and with it what it left.
# observed: with fusion on both programs climb for as long as they run, ~130-190
#           bytes a request and ~270 a round; with --no-fusion both are flat.
#           A heap profile of the growth is FusionCtx::record_failure, each entry
#           "a region of type _ has no kernel return" for the http server, under
#           an ExprId of its own (GXDBG_FREEZE_RET=1 prints the ids).
import os, subprocess, sys, tempfile, time

GRAPHIX = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")
SECS = float(sys.argv[1]) if len(sys.argv) > 1 else 40.0

HTTP = """
let hd = |req: http::Request| { body: "hello [req.method]", headers: [], status: u16:200 };
let server = http::serve(#addr: "127.0.0.1:0", #handler: hd)$;
let addr = http::server_addr(server);
let client = http::default_client(server)$;
let mut n = 0;
let mut go = 0;
go <- addr ~ 1;
let resp = http::request(client, go ~ "http://[addr]/")$;
let body = buffer::to_string_lossy(sys::io::Read::read_all(resp.body)$);
go <- body ~ go + 1;
n <- body ~ n + 1;
sys::time::timer(duration:1.s, true) ~ n
"""
UNION = """
trait Mk { val mk: fn(self) -> fn(x: i64) -> i64 };
impl Mk for string { let mk = |s| |x: i64| x + str::len(s) };
impl Mk for i64 { let mk = |s| |x: i64| x + s };
let mut n = 0;
n <- n + 1;
let f = |x: i64| -> i64 {
  let c = count(x);
  let v: [i64, string] = select x % 3 { 0 => x, _ => "a" };
  let k = Mk::mk(v);
  k(x) + c
};
let mut g: fn(x: i64) -> i64 = |x: i64| x;
g <- select n % 2 { 0 => f, _ => |x: i64| x };
let r = g(n);
sys::time::timer(duration:1.s, true) ~ (r ~ n)
"""


def child(pid):
    for k in open(f"/proc/{pid}/task/{pid}/children").read().split():
        if os.path.basename(os.readlink(f"/proc/{k}/exe")) == "graphix":
            return int(k)
        if (found := child(k)) is not None:
            return found


def anon_mb(pid):
    for l in open(f"/proc/{pid}/status"):
        if l.startswith("RssAnon"):
            return int(l.split()[1]) / 1024


with tempfile.TemporaryDirectory() as tmp:
    for name, text in (("http", HTTP), ("union", UNION)):
        path = f"{tmp}/{name}.gx"
        open(path, "w").write(text)
        for flags in ([], ["--no-fusion"]):
            log = open(f"{tmp}/log", "w+")
            cmd = ["timeout", "-s", "KILL", str(int(SECS + 10)), GRAPHIX, "--no-cache"]
            p = subprocess.Popen(cmd + flags + [path], stdout=log, stderr=log)
            rows, real = [], None
            for _ in range(8):
                time.sleep(SECS / 8)
                real = real or child(p.pid)
                rows.append(anon_mb(real))
            os.kill(real, 9)
            p.wait()
            log.seek(0)
            count = [l for l in log.read().split("\n") if l.strip().isdigit()][-1]
            shown = " ".join(f"{r:5.1f}" for r in rows)
            print(f"{name:6}{' '.join(flags):12} {shown}  MB anonymous RSS, {count} rounds", flush=True)
