#!/usr/bin/env bash
# Unreserved `throws` identifier rejected in lambda bodies and breaks `graphix fmt` round-trip
# Command: bash design/review-2026-12-12/repro/t-parser-a-lambda-throws-ident.sh
# Expected: either `throws` is reserved consistently everywhere (in KEYWORDS), or valid bindings
#           named `throws` parse in lambda bodies and round-trip through `graphix fmt`.
# Observed: `let f = |throws: i64| throws; f(1)` passes `--check`, but `|throws: i64| throws + 1`,
#           `|throws: i64| throws\n` (with trailing newline), and `graphix fmt` on
#           `|throws: i64| throws` all fail to parse (`Error: formatter bug: the formatted text does not parse`).
set -u
GRAPHIX="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

printf '%s\n' 'let f = |throws: i64| throws; f(1)' >"$TMP/ok.gx"
printf '%s\n' 'let f = |throws: i64| throws + 1; f(1)' >"$TMP/plus.gx"
printf '%s\n' 'let throws = 1;' '|x: i64| throws' >"$TMP/nl.gx"

echo "=== --check |throws: i64| throws; f(1) ==="
"$GRAPHIX" --no-cache --check "$TMP/ok.gx"
echo "rc=$?"

echo "=== --check |throws: i64| throws + 1; f(1) ==="
"$GRAPHIX" --no-cache --check "$TMP/plus.gx"
echo "rc=$?"

echo "=== --check |x: i64| throws<LF> ==="
"$GRAPHIX" --no-cache --check "$TMP/nl.gx"
echo "rc=$?"

echo "=== fmt |throws: i64| throws ==="
printf '%s' '|throws: i64| throws' | "$GRAPHIX" fmt --stdout
echo "rc=$?"
