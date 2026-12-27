#!/bin/sh
# Title: a function that raises, where the wanted type declares no throws, is
#        refused "_ does not contain Error<..>": throws is never mentioned
# Command: sh design/review-2026-12-26/repro/x-diagnostics-throws-mismatch.sh [GRAPHIX]
# Expected: a refusal that says the function throws and the type wanted does not,
#   and what to write: "throws Error<ErrChain<`E>>" in the type, or handle the
#   error in the function (`$`, catch). 2 and 5 write it, and pass.
# Observed (0ea245d8e): 1 "type mismatch _ does not contain Error<ErrChain<'_1:
#   unbound>>", which does not even name `E; 3 "_ does not contain Error<ErrChain<`E>>";
#   4 "val f is declared fn(x: i64) -> i64 but implemented fn(x: i64) -> i64: type
#   mismatch _ does not contain Error<ErrChain<`E>>": the two types print the same.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1 a callback" <<'P'
let save = |x: i64| -> Result<i64, `E> x;
let button = |f: fn(x: i64) -> i64| f(1);
button(|x| save(x)?)
P
check "2 with throws written: passes" <<'P'
let save = |x: i64| -> Result<i64, `E> x;
let button = |f: fn(x: i64) -> i64 throws Error<ErrChain<`E>>| f(1);
button(|x| save(x)?)
P
check "3 a method" <<'P'
trait Show { val show: fn(self) -> string };
let read = |x: i64| -> Result<string, `E> "a";
impl Show for i64 { let show = |x| read(x)? };
0
P
module() {
    echo "--- $1"; printf '%s\n' "$2" > "$D/a.gxi"
    printf 'let save = |x: i64| -> Result<i64, `E> x;\nlet f = |x| save(x)?\n' > "$D/a.gx"
    printf 'mod a;\n0\n' > "$D/main.gx"
    echo "a.gxi: $(cat "$D/a.gxi")"; echo "a.gx: $(cat "$D/a.gx")"
    timeout -s KILL 30 "$G" --no-cache --check "$D/main.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
module "4 an interface" 'val f: fn(x: i64) -> i64;'
module "5 with throws written: passes" 'val f: fn(x: i64) -> i64 throws Error<ErrChain<`E>>;'
