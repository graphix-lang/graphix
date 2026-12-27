#!/bin/bash
# A held union choice is paid while another pending choice or `$` still feeds
# the union's members: swapping two statements flips the verdict, both ways.
#
# Run:      GRAPHIX=/path/to/graphix bash t-bounds-fix-held-choice-order.sh
# Expected: 1 and 2 agree (one program, two statements swapped); 3 and 4 agree;
#           5 and 6 agree (m is [f64, null] in both, written or annotated).
# Observed: 1 accepted, 2 refused "[f64, string] does not contain i64";
#           3 refused "string does not contain i64", 4 accepted;
#           5 accepted, 6 refused "[f64, string] does not contain i64".
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
d=$(mktemp -d)
t() { printf '%s\n' "$2" > "$d/p.gx"; out=$(timeout -s KILL 30 "$G" --no-cache --check "$d/p.gx" 2>&1); echo "$1 exit=$? $(echo "$out" | grep mismatch)"; }
G1="let g = |v: ['c, 'd], q: 'd| -> 'c never(); let mut m = never();"
F1="let f = |v: ['a, 'b], p: 'a, q: 'b| -> 'a p;"
t 1 "$F1 $G1 let r = f(1, m, \"s\"); m <- g(2.5, \"t\"); r"
t 2 "$F1 $G1 m <- g(2.5, \"t\"); let r = f(1, m, \"s\"); r"
F2="let f = |v: ['a, 'b], q: 'b, w: 'b| -> 'b q;"
t 3 "$F2 $G1 let r = f(1, \"s\", m); m <- g(5, \"t\"); r"
t 4 "$F2 $G1 m <- g(5, \"t\"); let r = f(1, \"s\", m); r"
t 5 "$F1 let mut m = never(); m <- 2.5; m <- null; f(1, m\$, \"s\")"
t 6 "$F1 let m: [f64, null] = 2.5; f(1, m\$, \"s\")"
rm -rf "$d"
