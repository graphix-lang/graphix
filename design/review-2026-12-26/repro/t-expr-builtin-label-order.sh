#!/bin/sh
# A builtin bound with its labels in another order than its package's build
# read is accepted, and its Rust side reads one label's value as the other's:
# `Built::admits` compares the parameters' kinds and count, not their names.
#
# Command: sh t-expr-builtin-label-order.sh [graphix binary] [str's Graphix source]
#   (str's source is overridden from disk with --package, one line changed to
#   `let replace = |#rep, #pat, s| 'str_replace;`; its interface is unchanged)
# Expected: bbc, as with the source unchanged (labels are taken by name), or a
#   refusal, as a binding under another kind or count is refused:
#   "'str_replace was built ... and is bound here ...".
# Observed:
#   unchanged: bbc
#   reordered: aac     (pat and rep swapped, nothing reported)
#   other count: refused, "'str_replace was built with 3 parameters and is ..."
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
S=${2:-/home/eric/tmp/review-2026-12-26/pin/graphix/stdlib/graphix-package-str/src/graphix}
D=$(mktemp -d)
cat > "$D/m.gx" <<'X'
sys::exit(sys::time::after_idle(duration:200.ms, 0));
println(str::replace(#pat: "a", #rep: "b", "aac"));
null
X
run() {
    cp -r "$S" "$D/str"
    sed -i "s/^let replace = .*/$2/" "$D/str/mod.gx"
    echo "$1: $(timeout -s KILL 30 "$G" --no-cache --package str="$D/str" "$D/m.gx" 2>&1 | grep -v '^null$' | tail -1)"
    rm -r "$D/str"
}
run unchanged "let replace = 'str_replace;"
run reordered "let replace = |#rep, #pat, s| 'str_replace;"
run "other count" "let replace = |#rep: string, s: string| -> string 'str_replace;"
rm -r "$D"
