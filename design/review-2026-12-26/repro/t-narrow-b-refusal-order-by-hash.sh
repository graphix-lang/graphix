#!/bin/bash
# Which of a select arm's names is refused first changes from run to run
#
# bash t-narrow-b-refusal-order-by-hash.sh   (GRAPHIX=<the graphix binary>)
#
# Expected: 40 checks of one file print one message.
# Observed: two, about half the runs each:
#   type mismatch datetime does not contain i64
#   type mismatch duration does not contain null
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
cat > "$D/p.gx" <<'GX'
|x: [`A(i64, null), `B(null, i64), `C]| select x {
  [`A(i64, null), `B(null, i64)] as `A(a, b) | `B(b, a) => {
    let p: datetime = a;
    let q: duration = b;
    0
  },
  `C => 1
}
GX
for _ in $(seq 40); do timeout -s KILL 60 "$G" --no-cache --check "$D/p.gx" 2>&1 | tail -1; done | sort | uniq -c
