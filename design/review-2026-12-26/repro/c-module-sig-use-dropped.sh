#!/bin/bash
# A signature reports only the first of its unresolved `use`s: any other is
# dropped, so an import that names nothing passes the check and every load fails.
#
# Run:      bash c-module-sig-use-dropped.sh [graphix binary]
#           (writes its programs in a new temporary directory and leaves them there)
# Expected: "both" is refused by --check as "alone" is ("An import that names
#           nothing above the module is refused at the check").
# Observed: alone --check exit=1 use: no module `nosuch` in scope
#           both  --check exit=0
#           both  run: DynamicLoadError(".. use: no module `nosuch` in scope")
set -eu
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
TOP=$(mktemp -d)
prog() { # uses
  echo "let st = mod m dynamic { sig { $1 val v: i64 }; source \"let v = 1\" };"
  echo 'sys::exit(sys::time::after_idle(duration:200.ms, st ~ 0)); st'
}
prog 'use nosuch::list;' > "$TOP/alone.gx"
prog 'use list::len; use nosuch::list;' > "$TOP/both.gx"
for p in alone both; do
  rc=0
  out=$(timeout -s KILL 30 "$G" --no-cache --check "$TOP/$p.gx" < /dev/null 2>&1) || rc=$?
  echo "$p --check exit=$rc $(grep -o 'use: no module.*' <<< "$out" || true)"
done
echo "both run: $(timeout -s KILL 30 "$G" --no-cache "$TOP/both.gx" < /dev/null 2>&1 | tr '\n' ' ')"
