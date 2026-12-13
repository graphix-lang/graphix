#!/usr/bin/env bash
# IsAFlags::MatchAbstract skips GxAbstract parameter checks (line 2063) and accepts arbitrary
# non-GxAbstract Value::Abstract values (refs, lambdas, other Rust abstracts) (line 2080).
# Command: bash design/review-2026-12-12/repro/t-cast-match-abstract-unsound.sh
# Expected:
#   1. W<&mut string> does not match narrowed W<&mut i64> guarded arm; prints (0, 5)
#   2. &i64 does not match narrowed W guarded arm; graphix-fuzz check agrees (no leak of &a into W)
# Observed:
#   1. runtime panic: kernel param `s`: runtime I64(42) does not match the compiled String slot
#   2. graphix-fuzz check DIVERGENCE: interp Trace([]) vs jit Trace([1:(0, 1)]) (&a bound to W)
set -u
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/gx_params.gx" <<'EOF'
type W<'a> = Abstract<'a>;
let s = "hello";
let v: [W<&mut i64>, W<&mut string>] = W(&mut s);
let r = select v {
    W<&mut string> as _ => 0,
    w if { let p = w.0; *p <- w ~ 42; true } => 1,
    _ => 2
};
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(r, str::len(s))
EOF

cat > "$TMP/non_gx_abs.gx" <<'EOF'
type W = Abstract<i64>;
let a = 1;
let v: [&i64, W] = &a;
let log = never();
let r = select v {
    &i64 as _ => 0,
    w if { log <- w; true } => 1,
    _ => 2
};
let use_w = |x: W| x.0 + 1;
(r, use_w(log))
EOF

echo "=== 1. GxAbstract param bypass (runtime panic) ==="
timeout -s KILL 30 "$BIN_DIR/graphix" --no-cache "$TMP/gx_params.gx" 2>&1
echo "run_exit=$?"
echo "=== 2. non-GxAbstract Value::Abstract bypass (ref bound as W, interp/JIT divergence) ==="
timeout -s KILL 60 "$BIN_DIR/graphix-fuzz" check "$TMP/non_gx_abs.gx"
echo "fuzz_exit=$?"
