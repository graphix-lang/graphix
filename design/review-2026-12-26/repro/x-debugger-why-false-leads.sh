#!/usr/bin/env bash
# `why` stops short of where the nothing starts, and says something untrue there: through a module's interface,
# in a collection callback, through a reference, at a `$` over a binding, and at a variable a `<-` writes
# command:  ./x-debugger-why-false-leads.sh [interface|callback|deref|dollar|written]   (GRAPHIX=path to override)
# expected:
#   interface  m::waiting is bound by `let waiting = inp + base` in m.gx, and inp has no value
#   callback   be is 1, 2, 3 and bv 2, 3, 4: only nope has no value
#   deref      *r has no value because src has none
#   dollar     the `$` strips a null (cfg), or drops the error res holds, as it says for `arr[7]$`
#   written    role waits on `role <- select run ..`, which has written nothing
# observed:
#   interface  "nothing in the program's nodes binds it"
#   callback   follows ("nop")(collection_element), an instance that never runs: be "never written", "everything it
#              reads has a value: the nothing starts in this expression"; `print be` shows no value either
#   deref      r has a value, "everything it reads has a value: the nothing starts in this expression"
#   dollar     the same sentence, for cfg$ and for res$
#   written    "`never()` never has a value", and no word of the `<-`
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
ask() { timeout -s KILL 40 "$G" --no-cache --no-netidx --no-fusion debug --run "$D/$1.gx" "${@:2}" 2>&1 | grep -v '^\['; }
printf 'mod m;\nlet miss = m::waiting + 1;\nmiss\n' > "$D/interface.gx"
printf 'val waiting: i64;\n' > "$D/m.gxi"
printf 'let mut inp: i64 = never();\nlet base = 10;\nlet waiting = inp + base;\n' > "$D/m.gx"
cat > "$D/callback.gx" <<'GX'
let arr = [1, 2, 3];
let nope: i64 = never();
let bad = array::map(arr, |be| { let bv = be + 1; let bw = bv + nope; bw });
bad
GX
cat > "$D/deref.gx" <<'GX'
let mut src: i64 = never();
let r = &src;
let v = *r + 1;
v
GX
cat > "$D/dollar.gx" <<'GX'
let mut cfg: [string, null] = null;
let shown = "cfg: [cfg$]";
let res = sys::fs::read_all("/nonexistent");
let body = res$;
(shown, body)
GX
cat > "$D/written.gx" <<'GX'
let mut run: [`Install(string), `Idle] = `Idle;
let mut role: string = never();
role <- select run { `Install(r) => r, _ => never() };
"role [role]"
GX
for c in ${1:-interface callback deref dollar written}; do
  echo "=== $c"
  case $c in
    interface) ask $c -c 'why miss' ;;
    callback) ask $c -c 'why bad' -c 'print be' ;;
    deref) ask $c -c 'why v' ;;
    dollar) ask $c -c 'why shown' -c 'eval 1' -c 'why body' ;;
    written) ask $c -c 'why role' ;;
  esac
done
