#!/bin/sh
# Title: 'c<T> inside a union never matches a constructor-trait type that is a variant or union alias
# Command: sh x-rerun-1-ctor-app-in-union-union-alias.sh   (GX and WORK override the binary and scratch dir)
# Expected: every program passes --check and prints its value, as each does with
#   `let l: Array<i64> = [1, 2]` in place of the L<i64> (the "array" cases, which pass):
#   static `C(1, `N), dynamic `C(1, `N), param 1, assign `C(1, `N)
# Observed (debug build at 0ea245d8e):
#   static   check 0, run panics: "BUG: InstanceTypes::copied succeeded but bounds::instance failed ..
#            an instance at fn(c: L<i64>) -> [null, L<i64>] of a definition typed fn<'c: Collection>(..)"
#   dynamic  check 0, run logs "binding the callee failed .. did not type: an instance at .." and prints no value
#   param    check 1: type mismatch [null, 'c<i64>] does not contain L<i64>
#   assign   check 1: type mismatch .. does not contain 'c
GX=${GX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
WORK=${WORK:-/home/eric/tmp/review-2026-12-26/work/x-rerun-1/ctor}
mkdir -p "$WORK"
cat > "$WORK/hdr" <<'GXE'
type L<'a> = [`C('a, L<'a>), `N];
let rec fold_l = |l: L<'a>, acc: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e| -> 'b throws 'e
    select l { `N => acc, `C(x, rest) => fold_l(rest, f(acc, x), f) };
let rec filter_map_l = |l: L<'a>, f: fn(x: 'a) -> [`Keep('b), null] throws 'e| -> L<'b> throws 'e
    select l {
        `N => `N,
        `C(x, rest) => select f(x) {
            null as _ => filter_map_l(rest, f),
            `Keep(y) => `C(y, filter_map_l(rest, f))
        }
    };
let rec append_l = |a: L<'a>, b: L<'a>| -> L<'a>
    select a { `N => b, `C(x, rest) => `C(x, append_l(rest, b)) };
let rec flat_map_l = |l: L<'a>, f: fn(x: 'a) -> L<'b> throws 'e| -> L<'b> throws 'e
    select l { `N => `N, `C(x, rest) => append_l(f(x), flat_map_l(rest, f)) };
impl Collection for L<'_> {
    let fold = |l, init, f| fold_l(l, init, f);
    let filter_map = |l, f| filter_map_l(l, f);
    let flat_map = |l, f| flat_map_l(l, f)
};
GXE
one() { # name type value body
    { cat "$WORK/hdr"; printf 'let l: %s = %s;\n%s\n' "$2" "$3" "$4"; } > "$WORK/$1.gx"
    echo "== $1"
    timeout -s KILL 30 "$GX" --no-cache --check "$WORK/$1.gx" 2>&1 | grep -v '^$' | tail -1; 
    timeout -s KILL 30 "$GX" --no-cache --check "$WORK/$1.gx" >/dev/null 2>&1; echo "check exit=$?"
    timeout -s KILL 4 "$GX" --no-cache "$WORK/$1.gx" 2>&1 | grep -v 'RUST_BACKTRACE\|^$' | cut -c1-330 | tail -4
}
V='`C(1, `N)'
STATIC="let some = 'c: Collection |c: 'c<i64>| -> ['c<i64>, null] select Collection::is_empty(c) { true => null, false => c };
some(l)"
DYN="let some = 'c: Collection |c: 'c<i64>| -> ['c<i64>, null] select Collection::is_empty(c) { true => null, false => c };
let fs = [some];
fs[0]\$(l)"
PARAM="let total = 'c: Collection |c: ['c<i64>, null]| select c { null as _ => 0, c => Collection::fold(c, 0, |a, x| a + x) };
total(l)"
assign() { echo "let some = 'c: Collection |c: 'c<i64>| -> ['c<i64>, null] select Collection::is_empty(c) { true => null, false => c };
let g: fn(c: $1) -> [$1, null] = some;
g(l)"; }
one static 'L<i64>' "$V" "$STATIC"
one dynamic 'L<i64>' "$V" "$DYN"
one param 'L<i64>' "$V" "$PARAM"
one assign 'L<i64>' "$V" "$(assign 'L<i64>')"
one static-array 'Array<i64>' '[1]' "$STATIC"
one dynamic-array 'Array<i64>' '[1]' "$DYN"
one param-array 'Array<i64>' '[1]' "$PARAM"
one assign-array 'Array<i64>' '[1]' "$(assign 'Array<i64>')"
