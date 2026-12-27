#!/bin/sh
# Title: misusing a value unwrapped by `$` or `?` from a call is refused at the
#        `$`, and the use that is wrong is never named
# Command: sh design/review-2026-12-26/repro/x-diagnostics-strip-misuse-site.sh [GRAPHIX]
# Expected: the refusal names the use, `str::len(t)` at line 4, as programs 2
#   and 3 (the call's result annotated; no `$`) do.
# Observed (0ea245d8e): 1 says "at line: 2, column: 9" (the `f(1)$`) and only
#   "string does not contain i64"; 4 to 6 the same, and 5 also loses the
#   "n is .. and cannot hold .." wording of a refused write.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1 at the \$, line 2" <<'P'
let f = |x: i64| -> Result<i64, `E> x;
let t = f(1)$;
let u = 1;
str::len(t)
P
check "2 the operand's type decided first: at the use, line 5" <<'P'
let f = |x: i64| -> Result<i64, `E> x;
let r: Result<i64, `E> = f(1);
let t = r$;
let u = 1;
str::len(t)
P
check "3 no \$: at the use" <<'P'
let f = |x: i64| -> i64 x;
let t = f(1);
let u = 1;
str::len(t)
P
check "4 the read of a file used as a number" <<'P'
let u = 1;
let t = sys::fs::read_all("x")$;
let label = "size";
t + u
P
check "5 a write" <<'P'
let f = |x: i64| -> Result<i64, `E> x;
let mut n = "";
let t = f(1)$;
let g: string = n;
n <- t
P
check "6 in a seq" <<'P'
let mut go = never();
seq go {
  let s = sys::fs::read_all("1")?;
  let u = 2;
  s + 1
}
P
