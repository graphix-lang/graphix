#!/usr/bin/env bash
# A select's first evaluation walks the type tree of a parameterized typedef
# nested N deep, although the type is a DAG of N nodes: Type::has_bottom, which
# Type::could_pass calls on each typedef's parameters, keeps no memo.
# (t-typ-mod-04 at another site; the same shape with a plain tuple in place of
# the typedef is linear.)
#
# run:      bash x-rerun-2-has-bottom-dag-exponential.sh
#           (BIN=<dir of the graphix binary> to use another build)
# expected: the run times of both shapes stay flat as N grows, as --check's do
# observed: `ref` runs double with each level (debug build, N=20/22/24/26:
#           0.2 0.25 0.5 1.5 s); `tuple` runs and every --check stay near 0.2 s
BIN=${BIN:-/home/eric/tmp/review-2026-12-26/bin}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
gen() { # kind N
  if [ "$1" = ref ]; then
    echo "type P<'a, 'b> = ('a, 'b);"
    echo "let mk = |x: 'a| -> P<'a, 'a> (x, x);"
  else
    echo "let mk = |x| (x, x);"
  fi
  echo "let outer = |x: 'a| { let inner = |y: i64| (x, y); inner(1) };"
  echo "let x0 = 1;"
  for i in $(seq 1 "$2"); do echo "let x$i = mk(x$((i - 1)));"; done
  echo "let r = select (x$2, 0) { (v, _) => outer(v).1 };"
  echo "sys::exit(r ~ 0);"
  echo "r"
}
secs() { local s; s=$(date +%s%N); timeout -s KILL 100 "$BIN/graphix" "$@" >/dev/null 2>&1; echo "$(( ($(date +%s%N) - s) / 1000000 )) ms"; }
for kind in tuple ref; do
  for n in 20 22 24 26 27; do
    gen $kind $n > "$D/$kind$n.gx"
    echo "$kind N=$n: check $(secs --check "$D/$kind$n.gx"), run $(secs --no-cache "$D/$kind$n.gx")"
  done
done
