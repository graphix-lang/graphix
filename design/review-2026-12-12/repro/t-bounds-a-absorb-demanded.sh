#!/usr/bin/env bash
# Title: Solving::watch and Solving::absorb skip demanded() on buffered Kept::Use/Kept::Upper (order-dependent module refusal)
# Command: timeout -s KILL 30 bash design/review-2026-12-12/repro/t-bounds-a-absorb-demanded.sh
# Expected: Both `main_after.gx` (`mod a; let p: {foo: i64} = x;`) and `main_before.gx` (`let p: {foo: i64} = x; mod a;`)
#           pass `--check` (exit 0), as does sibling module `main_ab.gx` (`mod a; mod b;`).
# Observed: `main_after.gx` exits 0, while `main_before.gx` and `main_ab.gx` exit 1 with
#           `reading a struct needs its type known here: annotate the binding`.
set -euo pipefail

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/a.gxi" <<'EOF'
val r: i64
EOF
cat > "$TMP/a.gx" <<'EOF'
let r = super::x.foo + 1
EOF

cat > "$TMP/b.gxi" <<'EOF'
val p: {foo: i64}
EOF
cat > "$TMP/b.gx" <<'EOF'
let p: {foo: i64} = super::x
EOF

cat > "$TMP/main_after.gx" <<'EOF'
let x = json::read(r#"{"foo": 1}"#)$;
mod a;
let p: {foo: i64} = x;
a::r
EOF

cat > "$TMP/main_before.gx" <<'EOF'
let x = json::read(r#"{"foo": 1}"#)$;
let p: {foo: i64} = x;
mod a;
a::r
EOF

cat > "$TMP/main_ab.gx" <<'EOF'
let x = json::read(r#"{"foo": 1}"#)$;
mod a;
mod b;
a::r
EOF

echo "=== main_after.gx (expected: pass) ==="
"$BIN" --no-cache --check "$TMP/main_after.gx"
echo "main_after exit=0"

echo "=== main_before.gx (expected: pass, observed: fail) ==="
set +e
"$BIN" --no-cache --check "$TMP/main_before.gx"
rc_before=$?
echo "main_before exit=$rc_before"

echo "=== main_ab.gx (expected: pass, observed: fail) ==="
"$BIN" --no-cache --check "$TMP/main_ab.gx"
rc_ab=$?
echo "main_ab exit=$rc_ab"
set -e

if [ "$rc_before" -ne 0 ] || [ "$rc_ab" -ne 0 ]; then
    exit 1
fi
