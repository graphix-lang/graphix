#!/bin/sh
# Title: db::tree stored_type::Graph::node (and render) overflows the stack
#        on a deep composite type before its MAX_NODES cap can fire
#
# Command: sh design/review-2026-12-12/repro/x-stack-db-stored-type-deep.sh [GRAPHIX] [LETS] [NEST]
#          (GRAPHIX defaults to ${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix,
#           LETS to 160, NEST to 250 -> 40,000-deep Array type)
#
# Each `let` stays well below the parser nesting cap (NEST=250 < 1000):
#
#   let a0 = 1;
#   let a1 = [[[...a0...]]];   // 250 brackets
#   ..
#   let a160 = [[[...a159...]]];
#   let d: db::Db = never();
#   let t = db::tree(d, "t")$;
#   let r = db::insert(t, 1, a160)$;
#   0
#
# `--check --no-cache` accepts it (exit 0), and the same 40,000-deep array
# without `db::tree` runs cleanly (exit 0). Under `--expand --no-cache` (or
# normal execution, with zero filesystem access), `TreeTypes::of` calls
# `stored_type::Graph::node`, which has no `ensure_sufficient` and checks
# `self.nodes.len() >= MAX_NODES` at entry while recursing on children BEFORE
# pushing any node (`self.nodes.len()` stays 0 all the way down).
#
# Expected: `--expand` succeeds (or returns a clean error), exit 0.
# Observed (LETS=160, NEST=250, debug build at 669c64ea4):
#   thread 'graphix-eval-..' (..) has overflowed its stack
#   fatal runtime error: stack overflow, aborting          (exit 134)
# gdb: thousands of consecutive frames of
#   <graphix_package_db::tree::stored_type::Graph>::node.
GRAPHIX=${1:-${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix}
LETS=${2:-160}
NEST=${3:-250}
DIR=$(mktemp -d)
trap 'rm -rf "$DIR"' EXIT
python3 - "$LETS" "$NEST" > "$DIR/prog.gx" << 'PY'
import sys
k, n = int(sys.argv[1]), int(sys.argv[2])
print("let a0 = 1;")
pre, suf = "[" * n, "]" * n
for i in range(1, k + 1):
    print(f"let a{i} = {pre}a{i-1}{suf};")
print("let d: db::Db = never();")
print('let t = db::tree(d, "t")$;')
print(f"let r = db::insert(t, 1, a{k})$;")
print("0")
PY
XDG_CACHE_HOME="$DIR/cache" timeout -s KILL 30 "$GRAPHIX" --expand --no-cache "$DIR/prog.gx"
echo "exit=$?"
