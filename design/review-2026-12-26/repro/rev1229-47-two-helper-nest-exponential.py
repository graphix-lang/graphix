# title: a nest whose levels branch through two local helpers still builds 2^D static instances
# command: GRAPHIX=.. python3 cap-still-exponential.py [D ..]
# expected: time and memory linear in D, as `h(|x0| h(|x1| ..))` over `h = |cb| cb(0) + cb(1)` now is
# observed on head, --expand: D 10: 3.0 s of cpu; 12: 11 s; 14: 46 s and 2.3 GB
# observed on base: the same (2.8 s, 11 s, 48 s and 2.3 GB)
import os, subprocess, sys, time, tempfile
for D in [int(a) for a in sys.argv[1:]] or [8, 10, 12]:
    e = "1"
    for i in reversed(range(D)):
        e = (f"h(|x{i}: i64| {{ let a = |u: i64| -> i64 {e}; let p = |u: i64| -> i64 a(u); "
             f"let q = |u: i64| -> i64 a(u + 1); p(x{i}) + q(x{i}) }})")
    src = f"let h = |cb: fn(x: i64) -> i64| -> i64 cb(0);\nlet r = {e};\nprintln(r)\n"
    with tempfile.NamedTemporaryFile("w", suffix=".gx", dir=os.path.dirname(os.path.abspath(__file__)), delete=False) as f:
        f.write(src)
    t = time.time()
    p = subprocess.run([os.environ["GRAPHIX"], "--no-cache", "--expand", f.name], capture_output=True)
    print(f"D={D} exit={p.returncode} {time.time() - t:.1f}s")
    os.unlink(f.name)
