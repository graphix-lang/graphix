#!/bin/sh
# Title: refusals that print a type without typ::Brief print a type that
#        shares its parts as a tree: 117 MB of stderr from a 26-line program
#
# Command: sh design/review-2026-12-26/repro/x-rerun-4-refusal-unbounded.sh [GRAPHIX] [DEPTH]
#
# let x0 = 1; let x1 = (x0, x0); .. let x24 = (x23, x23); then one mistake.
#
# Expected: a message cut at Brief::BYTES, as `let y: string = x24` gives
#   (under 1 KB of stderr).
# Observed (0ea245d8e, DEPTH 24), bytes of stderr: mismatch 916, dead arm
#   117440799, == 117440789, < 117440799, `?` 117440891, one runtime form
#   117440810; it doubles with each let.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
N=${2:-24}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
while IFS='|' read -r name tail; do
    {
        echo 'let x0 = 1;'
        i=1
        while [ "$i" -le "$N" ]; do
            echo "let x$i = (x$((i - 1)), x$((i - 1)));"
            i=$((i + 1))
        done
        echo "$tail" | sed "s/XN/x$N/g"
    } > "$D/p.gx"
    timeout -s KILL 60 "$G" --no-cache --check "$D/p.gx" 2>&1 >/dev/null | wc -c \
        | sed "s/^/$name: bytes of stderr /"
done <<'EOS'
mismatch|let y: string = XN; 0
dead arm|select XN { `A => 1, _ => 2 }
==|XN == "a"
<|XN < "a"
?|XN?
one runtime form|let q = select 1 { 1 => &XN, _ => &1 }; select q { &i64 as _ => 1, _ => 2 }
EOS
