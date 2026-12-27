#!/bin/sh
# Title: a program reached through a symlink silently loses the .gxi beside the
#        link (t-resolver-01's root case): the shell resolves the link before
#        RootFile::load, whose refusal of a stray interface never runs
#
# Command: sh design/review-2026-12-26/repro/x-rerun-4-root-link-gxi.sh [GRAPHIX]
#
# plain/root.gx  beside plain/root.gxi             refused, missing implementation
# link/root.gx -> real/root.gx, beside link/root.gxi, no real/root.gxi
#
# Expected: the link is refused, "link/root.gxi is no interface: the module is
#   real/root.gx, and its interface goes beside it", as `mod m` through a
#   symlinked m.gx is and as RootFile::load does when handed the link.
# Observed (0ea245d8e): the link checks and runs (prints 1, exit 0); the
#   interface is never read.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
mkdir "$D/real" "$D/link" "$D/plain"
printf 'let x = 1;\nsys::exit(sys::time::after_idle(duration:50.ms, 0));\nx\n' > "$D/real/root.gx"
cp "$D/real/root.gx" "$D/plain/root.gx"
ln -s "$D/real/root.gx" "$D/link/root.gx"
echo 'val nothere: i64' | tee "$D/plain/root.gxi" > "$D/link/root.gxi"
for d in plain link; do
    echo "== $d"
    timeout -s KILL 30 "$G" --no-cache --check "$D/$d/root.gx" > "$D/out" 2>&1
    rc=$?; tail -1 "$D/out"; echo "check exit=$rc"
    timeout -s KILL 30 "$G" --no-cache "$D/$d/root.gx" > "$D/out" 2>&1
    rc=$?; tail -1 "$D/out"; echo "run exit=$rc"
done
