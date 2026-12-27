#!/bin/bash
# In the REPL a `use` deletes a session binding of a kind its target does not have.
# Command: bash design/review-2026-12-26/repro/t-env-a-repl-use-drops-value.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: `sys::net` is a module and nothing else, so `net` is still 5 after `use sys::net`, as it
#   is in the script.
# Observed at 0ea245d8e: the first `net` prints 5, the one after the `use` "net not defined"; the
#   script prints 5.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
echo '== REPL'
{ sleep 2; for l in 'let net = 5' 'net' 'use sys::net' 'net'; do echo ">> $l" >&2; echo "$l"; sleep 0.5; done; } |
  timeout -s KILL 30 "$G" --no-cache --no-netidx --no-init 2>&1 | grep -v '^ *$'
echo '== script'
echo 'let net = 5; use sys::net; net' > "$D/s.gx"
timeout -s KILL 5 "$G" --no-cache "$D/s.gx" 2>&1 | tail -1
