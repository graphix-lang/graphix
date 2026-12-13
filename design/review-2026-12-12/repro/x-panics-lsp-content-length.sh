#!/usr/bin/env bash
# Title: graphix-lsp stdio transport panics / OOM-aborts on uncapped Content-Length header
# Command: bash design/review-2026-12-12/repro/x-panics-lsp-content-length.sh
# Expected: Rejects oversized Content-Length cleanly with an I/O / protocol error (no panic or SIGABRT)
# Observed:
#   Case 1 (9999999999999999999): thread 'lsp reader' panicked at raw_vec: capacity overflow (rc=1)
#   Case 2 (100000000000):        memory allocation of 100000000000 bytes failed -> SIGABRT (rc=134)

set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

echo "=== Case 1: capacity overflow panic ==="
printf 'Content-Length: 9999999999999999999\r\n\r\n' | timeout -s KILL 10 "$BIN" lsp
echo "case1_rc=$?"

echo "=== Case 2: OOM SIGABRT ==="
printf 'Content-Length: 100000000000\r\n\r\n' | timeout -s KILL 10 "$BIN" lsp
echo "case2_rc=$?"
