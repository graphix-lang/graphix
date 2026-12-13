#!/usr/bin/env bash
# Title: check_settled_fn_returns misses throws/args out-channels and unsafely exempts params
# Command: bash design/review-2026-12-12/repro/t-settle-settled-fn-soundness.sh
# Expected: Every `let f = mk(0)` is refused at check/settle time ("the type 'a must be known here").
# Observed: All 5 cases accept `let f = mk(0)` and panic the JIT runtime at kernel.rs:316
#           with `runtime String("hello") does not match the compiled Scalar(I64) slot`.
set -u
GRAPHIX="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

run_case() {
    local name="$1"
    local input="$2"
    echo "=== $name ==="
    timeout -s KILL 10 "$GRAPHIX" -n -i --no-cache <<<"$input" 2>&1 | grep -E "panicked at|kernel param|Error:|must be known" || true
}

run_case "1_never_param_bypass" 'let mk = |u| '\''a: Concrete + NoError |x: '\''a| -> '\''a str::parse("\"hello\"")$
let f = mk(0)
let n: i64 = f(never())
n + 1'

run_case "2_byref_param_bypass" 'let mk = |u| '\''a: Concrete + NoError |x: &'\''a| -> '\''a str::parse("\"hello\"")$
let f = mk(0)
let z = never()
let n: i64 = f(&z)
n + 1'

run_case "3_throws_channel" 'let mk = |u| '\''a: Concrete + NoError |x: i64| -> i64 throws Error<ErrChain<`E('\''a)>> { let p: '\''a = str::parse("\"hello\"")$; error(`E(p))?; 0 }
let f = mk(0)
let got: i64 = never()
{ catch(e) got <- select e.0.error { `E(v) => v }; f(1) }
got + 1'

run_case "4_callback_covariant_arg" 'let mk = |u| '\''a: Concrete + NoError |cb: fn(v: '\''a) -> i64| -> i64 cb(str::parse("\"hello\"")$)
let f = mk(0)
f(|v: i64| v + 1)'

run_case "5_mut_ref_arg" 'let mk = |u| '\''a: Concrete + NoError |r: &mut '\''a| -> i64 { *r <- str::parse("\"hello\"")$; 0 }
let f = mk(0)
let z = never()
f(&mut z)
let n: i64 = z
n + 1'
