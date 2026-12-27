#!/bin/bash
# The debugger's `eval` compiles a `use` by a script's rule, not the REPL's: an import once made there
# can be neither repeated nor replaced for the rest of the program's run.
# Command: bash design/review-2026-12-26/repro/t-env-a-debugger-use-refused.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: as in the REPL, whose input design/debugger.md says an `eval` is: the second `use` is
#   accepted, `use str::len` replaces the import and `len("abc")` is 3.
# Observed at 0ea245d8e: "`len` is already imported here: remove the repeated import", then "rename
#   one", then `len("abc")` is refused as an array's. A `let` typed twice is accepted.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
echo 'let clock = sys::time::timer(duration:1.s, true); clock' > "$D/p.gx"
timeout -s KILL 60 "$G" debug --run "$D/p.gx" -c 'use array::len' -c 'len([1, 2])' -c 'use array::len' \
  -c 'use str::len' -c 'len("abc")' 2>&1 | grep -v '^ *$'
echo '== control: a let'
timeout -s KILL 60 "$G" debug --run "$D/p.gx" -c 'let k = 1' -c 'let k = 2' -c 'k' 2>&1 | grep -v '^ *$'
