#!/bin/bash
# In the REPL two imports of one name are accepted in a block and in a file module, and the second
# changes what a function above it means.
# Command: bash design/review-2026-12-26/repro/t-env-a-replace-imports-in-lists.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: both refused in the REPL as in a script: "`len` is already imported here ..; rename one".
#   Only an input's own top-level `use` replaces an earlier input's.
# Observed at 0ea245d8e: the REPL loads `mod dup` and answers dup::b = 2, and answers 2 for the block;
#   it refuses `mod dup2` with "string does not contain Array<i64>", since the second `use` turned
#   the `len` in `f` above it into str::len. Run as scripts, all are refused for the repeated import.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
B='{ use array::len; use str::len; len("ab") }'
echo 'use array::len; let a = len([1, 2, 3]); use str::len; let b = len("ab")' > "$D/dup.gx"
echo 'use array::len; let f = |a| len(a); let b = f([1, 2]); use str::len' > "$D/dup2.gx"
echo '== REPL'
{ sleep 2; for l in 'mod dup' 'dup::b' "$B" 'mod dup2'; do echo ">> $l" >&2; echo "$l"; sleep 0.7; done; } |
  GRAPHIX_MODPATH="$D" timeout -s KILL 30 "$G" --no-cache --no-netidx --no-init 2>&1 | grep -v '^ *$'
for p in 'mod dup; dup::b' "$B" 'mod dup2; dup2::b'; do echo "== script: $p"; echo "$p" > "$D/s.gx"
  timeout -s KILL 5 "$G" --no-cache "$D/s.gx" 2>&1 | grep -v '^ *$' | tail -1; done
