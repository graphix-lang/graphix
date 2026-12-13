#!/usr/bin/env bash
# ti-29 (narrow): Impl::compile neither defers unresolved names nor seeds
# TypeRef cells in impl head constraints (`target` / `params`), causing two
# defects:
#   1. A forward-declared trait bound with type arguments (or an undefined
#      bound) in `impl<'a: Late<i64>>` passes `--check` and runs when methods
#      are not inline lambdas, silently discarding `<i64>`.
#   2. Even a valid `impl<'a: Late> A for Array<'a> {}` using a trait default
#      method passes `--check` but fails elaboration (`graphix-fuzz check`
#      DIVERGENCE) because `Late`'s `TypeRef` cell remains `Open` when the
#      default method elaborates in `trait A`'s earlier lexical env.
#
# command:  bash design/review-2026-12-12/repro/x-xcr-cast-env-ti29-impl-head-unchecked.sh
# expected: Case 1 refused (`trait Late takes no type arguments`); Case 2 AGREE (42).
# observed: Case 1 passes `--check` and prints `42`; Case 2 fails `graphix-fuzz check`
#           with `DIVERGENCE — the check accepted what the build refused`.
set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat <<'EOF' > "$TMP/case1_bypass.gx"
trait A { val a: fn(self) -> i64 };
let helper = |_| 42;
impl<'a: Late<i64>> A for Array<'a> { let a = helper };
trait Late { val g: fn(self) -> i64 };
impl Late for string { let g = |_| 5 };
sys::exit(sys::time::after_idle(duration:100.ms, 0));
A::a(["not i64"])
EOF

cat <<'EOF' > "$TMP/case2_divergence.gx"
trait A { val a: fn(self) -> i64 = |_| 42 };
trait Late { val g: fn(self) -> i64 };
impl<'a: Late> A for Array<'a> {};
impl Late for string { let g = |_| 5 };
A::a(["not i64"])
EOF

echo "=== Case 1: impl<'a: Late<i64>> bypass (--check + run) ==="
timeout -s KILL 15 "$BIN/graphix" --no-cache --check "$TMP/case1_bypass.gx"
echo "check_exit=$?"
timeout -s KILL 15 "$BIN/graphix" --no-cache "$TMP/case1_bypass.gx"
echo "run_exit=$?"

echo "=== Case 2: impl<'a: Late> default method check-vs-build divergence ==="
timeout -s KILL 60 "$BIN/graphix-fuzz" check "$TMP/case2_divergence.gx"
echo "fuzz_exit=$?"
