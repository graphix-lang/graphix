#!/usr/bin/env python3
# Title: node_composite_source misclassifies normalized string Ref as Borrowed, leaking ArcStr per call
# Command: python3 design/review-2026-12-12/repro/f-scaffold-body-string-ref-double-clone-leak.py
# Expected: JIT peak RSS stays close to --no-fusion peak RSS (~85 MB, no leak)
# Observed: JIT leaks one 64 KB ArcStr per cycle (~340 MB peak RSS vs ~83 MB with --no-fusion)

import os
import resource
import subprocess
import sys
import tempfile

PROG = """\
{
  let big = array::fold(array::init(16, |_| "0123456789abcdef"), "x", |a, _| "[a][a]");
  let g = |c: bool, x: 'a, y: string| -> [['a, string], i64] #[native] {
    let s: ['a, string] = select c {
      true => never(),
      false => "[y]!"
    };
    let v: [['a, string], i64] = s;
    v
  };
  let n = 0;
  n <- select n < 4000 { true => n + 1, false => never() };
  let r = g(false, never(), n ~ big);
  let len = select r { string as s => str::len(s), _ => 0 };
  sys::exit(select n == 4000 { true => 0, false => never() });
  select n == 4000 { true => len, false => never() }
}
"""


def measure(gx_bin: str, prog_path: str, extra: list[str]) -> tuple[int, int, str]:
    code = f"""
import resource, subprocess
p = subprocess.run(
    ["timeout", "-s", "KILL", "30", {gx_bin!r}, "--no-cache"] + {extra!r} + [{prog_path!r}],
    capture_output=True,
    text=True,
)
rss = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
print(p.returncode, rss, p.stdout.strip())
"""
    p = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True, check=True)
    rc_s, rss_s, *out = p.stdout.strip().split(" ", 2)
    return int(rc_s), int(rss_s), out[0] if out else ""


def main() -> int:
    bin_dir = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
    gx_bin = os.path.join(bin_dir, "graphix")
    with tempfile.NamedTemporaryFile("w", suffix=".gx", delete=False) as f:
        f.write(PROG)
        prog_path = f.name
    try:
        rc_interp, rss_interp, out_interp = measure(gx_bin, prog_path, ["--no-fusion"])
        rc_jit, rss_jit, out_jit = measure(gx_bin, prog_path, [])
    finally:
        os.unlink(prog_path)
    diff_mb = (rss_jit - rss_interp) / 1024.0
    print(f"no-fusion: rc={rc_interp} out={out_interp} maxrss_kb={rss_interp}")
    print(f"jit:       rc={rc_jit} out={out_jit} maxrss_kb={rss_jit}")
    print(f"delta_mb={diff_mb:.1f}")
    if rc_interp != 0 or rc_jit != 0 or out_interp != "65537" or out_jit != "65537":
        return 2
    # 4000 iterations * 64 KB = ~256 MB leaked in JIT
    return 1 if diff_mb > 150.0 else 0


if __name__ == "__main__":
    sys.exit(main())
