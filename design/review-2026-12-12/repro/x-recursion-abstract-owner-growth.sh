#!/bin/bash
# Title: an abstract type declared in a body that is built again (a `fresh`
# block, a call whose function value changes) grows by an owner record at
# every build, never pruned while the program runs, and every build scans
# them all: memory without bound, time quadratic in the number of builds.
#
# Command: bash design/review-2026-12-12/repro/x-recursion-abstract-owner-growth.sh
#   (GRAPHIX=/path/to/graphix overrides the binary)
#
# Each program runs LIMIT cycles and exits. The control declares a plain
# struct type in the same place.
#
# Expected: peak RSS independent of LIMIT, time linear in LIMIT (the control:
# 82 MB at every size, 44 s at 640000).
# Observed at 35c244f57 (debug build):
#   rebind, Abstract   LIMIT=80000   6.4 s   92 MB
#   rebind, Abstract   LIMIT=320000  32 s   134 MB
#   rebind, Abstract   LIMIT=640000  82 s   193 MB   (~170 bytes a build; 4x the builds, 5x the time)
#   fresh,  Abstract   LIMIT=5000 -> 40000   79 -> 85 MB
# The Dec 3 and Dec 10 builds grow the same way.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-12/bin/graphix}
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
rss() {
python3 - "$G" "$1" <<'PY'
import sys, subprocess, resource, time
s = time.time()
p = subprocess.run(["timeout", "-s", "KILL", "175", sys.argv[1], "--no-cache", sys.argv[2]],
                   stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
last = p.stdout.decode(errors="replace").strip().split("\n")[-1]
mb = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss / 1024
print(f"exit={p.returncode} last={last} s={time.time()-s:.1f} peak={mb:.0f}MB")
PY
}
rebind() { # name limit decl
cat > "$D/$1_$2.gx" <<GX
let i = 0;
select i { n if n < $2 => i <- i + 1, _ => never() };
let g = select i % 2 {
  0 => |x: i64| -> i64 { $3 + 1 },
  _ => |x: i64| -> i64 { $3 + 2 }
};
let r = g(i);
sys::exit(select i { $2 => 0, _ => never() });
(i, r)
GX
echo -n "rebind $1 LIMIT=$2: "; rss "$D/$1_$2.gx"
}
for L in 80000 320000 640000; do
  rebind abstract $L 'type W = Abstract<i64>; let w = W(x); w.0'
done
rebind struct_control 640000 'type P = {a: i64}; let p: P = {a: x}; p.a'
for L in 5000 40000; do
  cat > "$D/fresh_$L.gx" <<GX
let i = 0;
select i { n if n < $L => i <- i + 1, _ => never() };
let r = fresh i { type W = Abstract<i64>; let w = W(i); w.0 + 1 };
sys::exit(select i { $L => 0, _ => never() });
(i, r)
GX
  echo -n "fresh abstract LIMIT=$L: "; rss "$D/fresh_$L.gx"
done
