#!/bin/sh
# Title: "missing match cases" names every case of the scrutinee, covered ones
#        too, where the scrutinee's type came through a call's parameter or a step
# Command: sh design/review-2026-12-26/repro/x-diagnostics-missing-names-all.sh [GRAPHIX]
# Expected: "nothing matches `C" in each, as in 2 and 4.
# Observed (0ea245d8e): 1 and 3 say "nothing matches [`A(i64), `B, `C]"; 5 says
#   "nothing matches Result<string, IOError(..)>" where only the error is missing.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1 a call's result" <<'P'
let f = |t: [`A(i64), `B, `C]| t;
select f(`A(1)) { `A(n) => n, `B => 1 }
P
check "2 the same, bound with its type" <<'P'
let f = |t: [`A(i64), `B, `C]| t;
let v: [`A(i64), `B, `C] = f(`A(1));
select v { `A(n) => n, `B => 1 }
P
check "3 in a seq step" <<'P'
let t: [`A(i64), `B, `C] = `C;
let go = 1;
seq go { let u = 1; select t { `A(n) => n, `B => u } }
P
check "4 outside the seq" <<'P'
let t: [`A(i64), `B, `C] = `C;
select t { `A(n) => n, `B => 1 }
P
check "5 a stdlib result" <<'P'
select sys::fs::read_all("x") { string as s => s }
P
