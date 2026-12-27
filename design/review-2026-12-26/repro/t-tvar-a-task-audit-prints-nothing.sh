#!/bin/bash
# GRAPHIX_TASK_AUDIT is read by nothing, so the test that asserts its
# silence (graphix-shell/tests/shell/task_audit.rs) cannot fail on it.
#
# Command: bash t-tvar-a-task-audit-prints-nothing.sh [path/to/graphix [path/to/its/ELF]]
#
# The module below does write a cell the code around it made (the check
# refuses it for that), which is what the audit is documented to print.
# Expected: a FOREIGN-WRITE line; the variable's name is in the binary.
# Observed at 0ea245d8e: refused=1 FOREIGN-WRITE lines=0
#   GRAPHIX_TASK_AUDIT in binary=0 GRAPHIX_ELAB_AUDIT in binary=2
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
E=${2:-/home/eric/tmp/review-2026-12-26/bin/real/graphix}
D=$(mktemp -d "${TMPDIR:-/tmp}/t-tvar-a.XXXXXX")
trap 'rm -rf "$D"' EXIT
printf 'let h = {f: |x| x};\nmod m;\nm::v\n' > "$D/main.gx"
printf 'val v: i64\n' > "$D/m.gxi"
printf 'let v: i64 = super::h.f(1)\n' > "$D/m.gx"
out=$(GRAPHIX_TASK_AUDIT=1 timeout -s KILL 30 "$G" --no-cache --check "$D/main.gx" 2>&1)
echo "refused=$(grep -c 'the code around the module left open' <<<"$out") FOREIGN-WRITE lines=$(grep -c FOREIGN-WRITE <<<"$out")"
for v in GRAPHIX_TASK_AUDIT GRAPHIX_ELAB_AUDIT; do
    echo "$v in binary=$(strings -a "$E" | grep -c "$v")"
done
