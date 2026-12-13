#!/usr/bin/env bash
# Title: Symlinked .gx/mod.gx silently drops a distinct .gxi beside the link, exposing privates
# Command: bash design/review-2026-12-12/repro/t-resolver-symlink-drops-link-gxi.sh
# Expected: Both `mod m` (FilesResolver) and `--package mylib` (PackageFilesResolver) refuse
#           the stray .gxi beside the symlink (or enforce it), never exposing `secret`.
# Observed: Both silently drop the .gxi beside the symlink and print `2` and `99`.

set -euo pipefail
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GX="$BIN_DIR/graphix"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

# 1) FilesResolver: proj/m.gx -> shared/m.gx, proj/m.gxi hides `secret`
mkdir -p "$tmp/shared" "$tmp/proj"
printf 'let x = 1;\nlet secret = 2\n' > "$tmp/shared/m.gx"
ln -s "$tmp/shared/m.gx" "$tmp/proj/m.gx"
printf 'val x: i64\n' > "$tmp/proj/m.gxi"
printf 'mod m;\nprintln(m::secret);\nsys::exit(sys::time::after_idle(duration:50.ms, 0))\n' > "$tmp/proj/main.gx"

echo "--- FilesResolver (symlinked m.gx + local m.gxi) ---"
timeout -s KILL 30 "$GX" --no-cache --no-netidx "$tmp/proj/main.gx"

# 2) PackageFilesResolver: pkg_link/mod.gx -> pkg_real/mod.gx, pkg_link/mod.gxi hides `secret`
mkdir -p "$tmp/pkg_real" "$tmp/pkg_link"
printf 'let x = 1;\nlet secret = 99\n' > "$tmp/pkg_real/mod.gx"
ln -s "$tmp/pkg_real/mod.gx" "$tmp/pkg_link/mod.gx"
printf 'val x: i64\n' > "$tmp/pkg_link/mod.gxi"
printf 'println(mylib::secret);\nsys::exit(sys::time::after_idle(duration:50.ms, 0))\n' > "$tmp/use_pkg.gx"

echo "--- PackageFilesResolver (symlinked mod.gx + local mod.gxi) ---"
timeout -s KILL 30 "$GX" --no-cache --no-netidx --package "mylib=$tmp/pkg_link" "$tmp/use_pkg.gx"
