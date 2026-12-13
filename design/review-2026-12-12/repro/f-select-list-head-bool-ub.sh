#!/usr/bin/env bash
# Title: install_arm_binds unguarded cast_u64_to_prim(..., PrimType::Bool) materializes invalid Value::Bool (UB)
# Command: timeout -s KILL 30 bash design/review-2026-12-12/repro/f-select-list-head-bool-ub.sh
# Expected: In block6 (SelectArmBind::ListHead for PrimType::Bool), the raw payload from graphix_list_head_borrowed is zeroed when clean_disc != value_disc::BOOL (0x4000) before ireduce.i8 / TagValue construction.
# Observed: block6 executes `iconst.i64 0x4000` and `ireduce.i8 v72` directly on `i64(42)` with no disc check, widens via `uextend.i64` in block7, spills `(0x6000_0000_0000_4000, 42)` to `ss3` in block10, and calls `graphix_value_drop` on `ss3` in block14 (transmuting `[0x4000, 42]` into `Value::Bool`, immediate Rust UB).

set -euo pipefail

BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP_GX="$(mktemp /tmp/f-select-list-head-bool-ub.XXXXXX.gx)"
trap 'rm -f "$TMP_GX"' EXIT

cat > "$TMP_GX" <<'EOF'
let f = |x: [`A(List<bool>), `A(List<i64>), `B(i64)], flag: bool| select x {
  `A(List<i64>) as _ => 0,
  `A([<v, ..>]) | `B(v) if flag => select v { bool as _ => 1, i64 as n => n },
  _ => 2
};
f(`A([<42>]), true)
EOF

OUT="$(GRAPHIX_DUMP_CLIF=1 "$BIN_DIR/graphix-fuzz" run "$TMP_GX" 2>&1)"
printf '%s\n' "$OUT" | awk '
  /^(Interp|Jit)\/InLanguage:|  fusion:/ { print }
  /^;; clif f$/ && !seen_f { in_f = 1; seen_f = 1; print; next }
  /^;; clif / { in_f = 0 }
  in_f && /^block(6:|7\(|10\(|14:)/ { show = 1 }
  in_f && /^$/ { show = 0 }
  in_f && show { print }
'
