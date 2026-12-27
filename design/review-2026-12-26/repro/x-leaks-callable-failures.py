#!/usr/bin/env python3
# A compiled callable's fusion failures are never forgotten: every handler a
# UI rebuilds leaves its FusionFailure records in the runtime for good.
#
# run:      python3 x-leaks-callable-failures.py [SECS]     (default 50 a program)
# expected: "rebuilt" (each tick makes 12 new key handlers and drops the 12
#           before them) holds as steady a heap as "kept" (the same handlers,
#           made once): what a tick makes goes with the next one.
# observed: "rebuilt" climbs for as long as it runs and "kept" does not; a heap
#           profile puts the growth under FusionCtx::record_failure, called from
#           GX::compile_callable (~1.7 KB a handler compiled).
import fcntl, os, pty, select, shutil, struct, sys, tempfile, termios, time

GRAPHIX = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")
SECS = float(sys.argv[1]) if len(sys.argv) > 1 else 50.0
WORK = tempfile.mkdtemp()

PROGRAM = """
use tui::{{ input_handler::{{Event, input_handler, on_press}}, text::text }};
let mut n = 0;
let mut hits = 0;
n <- sys::time::timer(duration:20.ms, true) ~ n + 1;
let mk = |i: i64| {{
  let h = |e: Event| on_press(e, |k| on k {{ select k.code {{
    `Char("a") => {{ hits <- hits + i; `Stop }},
    `Char("b") => {{ hits <- hits - i; `Stop }},
    `Up => {{ hits <- 0; `Stop }},
    _ => `Continue
  }} }});
  h
}};
let nest = |i: i64| array::fold(array::init(12, |j| j + i), text(&"n=[n]"), |w, j| input_handler(#handle: &mk(j), &w));
{tail}
"""
PROGRAMS = {
    "kept": PROGRAM.format(tail="nest(0)"),
    "rebuilt": PROGRAM.format(tail="fresh n { nest(n) }"),
}


def child(pid):
    """The graphix process under the wrapper scripts `pid` runs."""
    for k in open(f"/proc/{pid}/task/{pid}/children").read().split():
        exe = os.readlink(f"/proc/{k}/exe")
        if os.path.basename(exe) == "graphix":
            return int(k)
        if (found := child(k)) is not None:
            return found
    return None


def anon_mb(pid):
    for l in open(f"/proc/{pid}/status"):
        if l.startswith("RssAnon"):
            return int(l.split()[1]) / 1024


for name, text in PROGRAMS.items():
    path = f"{WORK}/{name}.gx"
    open(path, "w").write(text)
    pid, fd = pty.fork()
    if pid == 0:
        os.environ["TERM"] = "xterm-256color"
        kill = ["timeout", "--foreground", "-s", "KILL", str(int(SECS + 10))]
        os.execvp("timeout", kill + [GRAPHIX, "--no-cache", path])
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 100, 0, 0))
    start, rows, real = time.time(), [], None
    while (at := time.time() - start) < SECS:
        if select.select([fd], [], [], 0.05)[0]:
            try:
                os.read(fd, 65536)
            except OSError:
                break
        if at > SECS / 10 * (len(rows) + 1):
            real = real or child(pid)
            rows.append(anon_mb(real))
    print(f"{name:8}", " ".join(f"{r:6.1f}" for r in rows), "MB anonymous RSS")
    if real:
        os.kill(real, 9)
    os.waitpid(pid, 0)
shutil.rmtree(WORK)
