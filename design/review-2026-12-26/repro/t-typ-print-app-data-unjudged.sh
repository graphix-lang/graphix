#!/bin/sh
# Title: JsonData and TomlData pass a value typed by a constructor application
#        (`Collection<X>`, `'f<X>`) that they refuse as the type it fills to
# Command: sh design/review-2026-12-26/repro/t-typ-print-app-data-unjudged.sh [GRAPHIX]
# Expected: 1, 2 and 3 are refused as 1c, 2c and 3c are: each pair writes the
#   same value, and the c variant only names the filled type first.
# Observed (0ea245d8e): 1, 2 and 3 check. Run, 1 writes ["5",1], which the type
#   cannot read back; 2's call always errors "unsupported array type".
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" > "$D/out" 2>&1; rc=$?
    grep -v "^Error\|^Caused\|^$" "$D/out" | sed "s|$D/||g"; echo "check exit=$rc"
}
check "1" <<'P'
let keep = |c: Collection<[i64, string]>| c;
json::write_str(keep(["5", 1]))
P
check "1c" <<'P'
let keep = |c: Collection<[i64, string]>| c;
let r: Array<[i64, string]> = keep(["5", 1]);
json::write_str(r)
P
check "2" <<'P'
let keep = |c: Collection<i64>| c;
toml::write_str(keep([1]))
P
check "2c" <<'P'
let keep = |c: Collection<i64>| c;
let r: Array<i64> = keep([1]);
toml::write_str(r)
P
check "3" <<'P'
let f = 'f: Collection |c: 'f<i64>| -> 'f<[i64, string]>
    Collection::map(c, |x| select x { 1 => "5", x => x });
json::write_str(f([1, 2]))
P
check "3c" <<'P'
let f = 'f: Collection |c: 'f<i64>| -> 'f<[i64, string]>
    Collection::map(c, |x| select x { 1 => "5", x => x });
let r: Array<[i64, string]> = f([1, 2]);
json::write_str(r)
P
cat > "$D/r.gx" <<'P'
let keep = |c: Collection<[i64, string]>| c;
let root = |c: Collection<i64>| c;
println("json: [json::write_str(keep(["5", 1]))]");
println("toml: [toml::write_str(root([1]))]");
sys::exit(sys::time::after_idle(duration:300.ms, 0))
P
echo "--- run"; timeout -s KILL 30 "$G" --no-cache "$D/r.gx"
