#!/usr/bin/env bash
# fnshared commits on `"throws"` prefix before word_end, rejecting `throws_x` after `-> fn(..) -> R`
# Command: bash design/review-2026-12-12/repro/t-parser-a-fn-throws-prefix.sh
# Expected: both `--check` and `fmt` succeed (exit 0) because `throws_x` is an ordinary identifier
# Observed: `--check` fails to parse (`Unexpected '_', Expected whitespace`), and `fmt` on the
#           parenthesized workaround `|x: i64| -> (fn() -> i64) throws_x` fails with
#           `Error: formatter bug: the formatted text does not parse`.
set -u
GRAPHIX="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat >"$TMP/prog.gx" <<'EOF'
let throws_x = || 1;
let f = |x: i64| -> fn() -> i64 throws_x;
f(1)()
EOF

echo "=== --check |x: i64| -> fn() -> i64 throws_x ==="
"$GRAPHIX" --no-cache --check "$TMP/prog.gx"
echo "rc=$?"

echo "=== fmt |x: i64| -> (fn() -> i64) throws_x ==="
printf '%s' 'let f = |x: i64| -> (fn() -> i64) throws_x; f' | "$GRAPHIX" fmt --stdout
echo "rc=$?"
