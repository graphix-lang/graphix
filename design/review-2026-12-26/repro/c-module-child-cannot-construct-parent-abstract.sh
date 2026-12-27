#!/bin/bash
# A submodule cannot construct, read or match an abstract type its parent module
# declares, though it reads every other private item of the parent.
#
# Run:      bash c-module-child-cannot-construct-parent-abstract.sh [graphix binary]
#           (writes its programs in a new temporary directory and leaves them there)
# Expected: every case exits 0. "A private item is visible to the defining module
#           and its descendants, uniformly for values and types"
#           (design/module_system.md; book/src/modules/interfaces.md).
# Observed: control exits 0; construct, payload, pattern and script exit 1,
#           "the definition of T is not visible here, so .."
set -eu
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
TOP=$(mktemp -d)
check() { # name
  rc=0
  out=$(cd "$TOP/$1" && timeout -s KILL 30 "$G" --no-cache --check main.gx < /dev/null 2>&1) || rc=$?
  printf '%-9s exit=%s %s\n' "$1" "$rc" "$(grep -o 'the definition of.*' <<< "$out" || true)"
}
child() { # name, body of a/c.gx
  mkdir -p "$TOP/$1/a"
  echo 'mod a; a::v' > "$TOP/$1/main.gx"
  echo 'type T; val v: T; mod c;' > "$TOP/$1/a.gxi"
  echo 'type T = Abstract<i64>; type P = {n: i64}; let secret: P = {n: 41}; let v = T(1)' > "$TOP/$1/a.gx"
  echo "$2" > "$TOP/$1/a/c.gx"
  check "$1"
}
child control   'use super::P; let k: P = {super::secret with n: 2}; let t: super::T = super::v'
child construct 'use super::T; let k = T(2)'
child payload   'let k = |t: super::T| t.0'
child pattern   'use super::T; let k = |t: T| select t { T(n) => n }'
# the script is the module that declares T
mkdir "$TOP/script"
echo 'type T = Abstract<i64>; mod c; c::k' > "$TOP/script/main.gx"
echo 'use super::T; let k = T(2)' > "$TOP/script/c.gx"
check script
