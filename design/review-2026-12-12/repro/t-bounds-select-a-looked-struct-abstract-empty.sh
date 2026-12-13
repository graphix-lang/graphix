#!/usr/bin/env bash
# Title: looked() omits Struct/Abs/Elems and empty()/route_in mishandle empty-payload Abstract, falsely refusing valid destructuring
# Command: bash design/review-2026-12-12/repro/t-bounds-select-a-looked-struct-abstract-empty.sh
# Expected: All three valid programs pass `--check` (matching `let (a, b) = (1, p); b + 1` and `let x = `A(never()); select x { `A(b) => 1 }`, which both pass).
# Observed: All three are falsely refused by `--check`: struct destructuring fails with `the type 'b must be known here`, abstract destructuring over `str::parse` fails with `missing match cases: nothing matches W<_>`, and selecting on `W(never())` fails with `missing match cases: nothing matches W<_>`.
set -u

BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="$BIN_DIR/graphix"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

cat >"$TMP_DIR/struct_destr.gx" <<'EOF'
let p = str::parse("42")$;
let {a, b} = {a: 1, b: p};
b + 1
EOF

cat >"$TMP_DIR/abs_destr.gx" <<'EOF'
type W<'a> = Abstract<'a>;
let p = str::parse("42")$;
select W(p) { W(b) => b + 1 }
EOF

cat >"$TMP_DIR/abs_empty.gx" <<'EOF'
type W<'a> = Abstract<'a>;
let x = W(never());
select x { W(b) => 1 }
EOF

for f in struct_destr abs_destr abs_empty; do
    echo "=== $f ==="
    "$GRAPHIX" --no-cache --check "$TMP_DIR/$f.gx" 2>&1
    echo "exit=$?"
done
