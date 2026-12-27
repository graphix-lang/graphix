#!/usr/bin/env bash
# A debugger `set` of a tree is exponential in its depth and hangs or kills the program
# command:  ./c-rt-admit-exponential.sh        (GRAPHIX=path/to/graphix to override)
# expected: `set t = tree(10)` answers as fast as `eval { t <- tree(10); 1 }` does
# observed: set tree(6) 0.2 s, tree(8) 1.7 s, tree(10) 55 s, all of it on the runtime's
#           thread; tree(16) runs the program out of memory (SIGKILL by a 6 GB cap).
#           evaluating or storing the same trees takes 0.2 s.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
cat > "$D/tree.gx" <<'GX'
type Node = [
    {children: Array<Node>, dir: string},
    {children: Array<Node>, link: string},
    {children: Array<Node>, file: string}
];
let rec tree = |n: i64| -> Node select n {
    0 => {children: [], file: "f"},
    n => { let c = tree(n - 1); {children: [c, c], dir: "d"} }
};
let mut t: Node = tree(0);
array::len(t.children)
GX
run() {
  local s=$(date +%s%N)
  timeout -s KILL 90 "$G" --no-cache debug --timeout 80 --run "$D/tree.gx" -c "$1" 2>&1 | cut -c1-70 | tail -1
  echo "   $1: $(( ($(date +%s%N) - s) / 1000000 )) ms"
}
run 'eval tree(10)'
run 'eval { t <- tree(10); 1 }'
for d in 4 6 8 10; do run "set t = tree($d)"; done
run 'set t = tree(16)'
