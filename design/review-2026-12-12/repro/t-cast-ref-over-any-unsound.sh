#!/usr/bin/env bash
# Type::ref_over_any misses 2-hop aliases, primitive array/error, Collection<Any>,
# rigid bounded TVars, and parameterized Rust-backed abstracts over Any.
# Command: bash design/review-2026-12-12/repro/t-cast-ref-over-any-unsound.sh
# Expected: --check refuses every case (cannot test a reference or parameterized Rust abstract under Any)
# Observed: --check accepts all 5; cases 1-4 panic the runtime on slot type mismatch, case 5 corrupts db::Tree<string, Array<i64>> with a string
set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/two_hop.gx" <<'EOF'
type A = Any;
type B = A;
let s = "hello";
let x: (B, i64) = (&mut s, 1);
let r = select x { (&mut i64, i64) as (p, n) => { *p <- n ~ 42; 1 }, _ => 0 };
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(r, str::len(s))
EOF

cat > "$TMP/prim_array.gx" <<'EOF'
let s = "hello";
let a: array = [&mut s];
let r = select a { Array<&mut i64> as xs => { let p = xs[0]$; *p <- xs ~ 42; 1 }, _ => 0 };
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(r, str::len(s))
EOF

cat > "$TMP/app_collection.gx" <<'EOF'
let f = 'c: Collection |x: 'c<Any>| select x { Array<&mut i64> as xs => { let p = xs[0]$; *p <- xs ~ 42; 1 }, _ => 0 };
let s = "hello";
let r = f([&mut s]);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(r, str::len(s))
EOF

cat > "$TMP/rigid_tvar.gx" <<'EOF'
let f = 'a: (Any, i64) |x: 'a| select x { (&mut i64, i64) as (p, n) => { *p <- n ~ 42; 1 }, _ => 0 };
let s = "hello";
let r = f((&mut s, 1));
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(r, str::len(s))
EOF

cat > "$TMP/rust_abs_any.gx" <<EOF
use db;
let d = db::open("$TMP/db_store")\$;
let t: db::Tree<string, Array<i64>> = db::tree(d, "t1")\$;
let x: Any = t;
let bad = select x {
    db::Tree<string, string> as tr => db::insert(tr, "k", "corrupted")\$,
    _ => never()
};
let got = db::get(bad ~ t, "k");
sys::exit(sys::time::after_idle(duration:200.ms, 0));
got
EOF

for name in two_hop prim_array app_collection rigid_tvar rust_abs_any; do
    echo "=== $name (--check) ==="
    timeout -s KILL 30 "$BIN" --no-cache --check "$TMP/$name.gx"
    echo "check_exit=$?"
    echo "=== $name (run) ==="
    timeout -s KILL 30 "$BIN" --no-cache "$TMP/$name.gx" 2>&1 | head -n 6
    echo "run_exit=${PIPESTATUS[0]}"
done
