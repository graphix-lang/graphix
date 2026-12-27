#!/bin/sh
# A builtin lambda in parens or at a block's tail takes its types from a trait
# method's declaration but not from an interface `val`: the two annotators,
# `annotate_lambda` and `annotate_val_lambda`, are separate walks.
#
# Command: sh t-expr-block-tail-builtin-val.sh [graphix binary] [str's Graphix source]
# Expected: all three accepted ("a"), since str's interface declares trim.
# Observed:
#   method: "a"
#   val, parens: refused, "... or declare the binding's name in its module's
#     interface (`val f: fn(..) -> ..`), which gives them" (it is declared there)
#   val, block: refused the same way
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
S=${2:-/home/eric/tmp/review-2026-12-26/pin/graphix/stdlib/graphix-package-str/src/graphix}
D=$(mktemp -d)
echo 'sys::exit(sys::time::after_idle(duration:100.ms, 0)); str::trim(" a ")' > "$D/m.gx"
run() {
    echo "$1: $(timeout -s KILL 30 "$G" --no-cache --package str="$D/str" "$D/m.gx" 2>&1 | tail -1)"
    rm -r "$D/str"
}
cp -r "$S" "$D/str"
echo "; trait Q { val t: fn(self) -> string }; impl Q for string { let t = { let q = 1; |s| 'str_trim } }" >> "$D/str/mod.gx"
run method
cp -r "$S" "$D/str"; sed -i "s/^let trim = .*/let trim = (|s| 'str_trim);/" "$D/str/mod.gx"
run "val, parens"
cp -r "$S" "$D/str"; sed -i "s/^let trim = .*/let trim = { let q = 1; |s| 'str_trim };/" "$D/str/mod.gx"
run "val, block"
rm -r "$D"
