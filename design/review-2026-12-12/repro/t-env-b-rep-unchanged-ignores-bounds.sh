#!/bin/sh
# Title: Env::rep_unchanged ignores parameter bounds, allowing ill-bounded abstract construction and causing false refusals after redeclaration
# Command: sh design/review-2026-12-12/repro/t-env-b-rep-unchanged-ignores-bounds.sh
# Expected:
#   Case 1 (REPL): either refuse redeclaring Box with changed parameter bounds, or enforce the new `'a: i64` bound and refuse `Box("oops")`
#   Case 2 (REPL): either refuse redeclaring Box with changed parameter bounds, or enforce the new `'a: string` bound and accept `Box("hello")`
#   Case 3 (debug dynamic module): either refuse redeclaring Box with changed bounds, or enforce `'a: i64` and refuse `Box("oops")`
# Observed:
#   Case 1: accepts `type Box<'a: i64> = Abstract<'a>` and constructs `Box("oops")` typed `Box<string>` (violating `'a: i64`)
#   Case 2: accepts `type Box<'a: string> = Abstract<'a>` and then refuses `Box("hello")` with `type mismatch i64 does not contain string` (from the old `Box<'a: i64>`)
#   Case 3: accepts `type Box<'a: i64> = Abstract<'a>` and returns `Box("oops")`

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

echo "=== Case 1 (REPL): Unbound Box<'a> shadowed, redeclared as Box<'a: i64> -> constructs Box<string> ==="
printf 'type Box<'\''a> = Abstract<'\''a>;\nuse core::Option as Box;\ntype Box<'\''a: i64> = Abstract<'\''a>;\nlet b = Box("oops");\nb\n' \
  | timeout -s KILL 15 "$BIN" --no-cache

echo "=== Case 2 (REPL): Box<'a: i64> shadowed, redeclared as Box<'a: string> -> refuses Box(\"hello\") ==="
printf 'type Box<'\''a: i64> = Abstract<'\''a>;\nuse core::Option as Box;\ntype Box<'\''a: string> = Abstract<'\''a>;\nlet b = Box("hello");\nb\n' \
  | timeout -s KILL 15 "$BIN" --no-cache

echo "=== Case 3 (debug): mod m with Box<'a> deleted, redeclared with Box<'a: i64> -> constructs Box(\"oops\") ==="
timeout -s KILL 20 "$BIN" --no-cache debug --run /dev/null \
  -c 'select mod m dynamic { sig { type Box<'\''a>; val mk: fn(i64) -> Box<i64> }; source "type Box<'\''a> = Abstract<'\''a>; let mk = |x: i64| -> Box<i64> Box(x)" } { v => v }' \
  -c '0' \
  -c 'select mod m dynamic { sig { type Box<'\''a: i64>; val bad: fn(string) -> Any }; source "type Box<'\''a: i64> = Abstract<'\''a>; let bad = |s: string| -> Any { let b = Box(s); b }" } { v => v }' \
  -c 'm::bad("oops")'
