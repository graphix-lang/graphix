#!/bin/bash
# GRAPHIX_TASK_AUDIT is read by nothing, so its test cannot fail
#
# Command: bash x-parallel-task-audit-dead.sh [checkout] [graphix binary, not a wrapper]
# Expected: the compiler reads GRAPHIX_TASK_AUDIT and prints FOREIGN-WRITE when
#           a compile task writes a cell made outside it, as design/debugging.md,
#           design/parallel_compile.md and
#           graphix-shell/tests/shell/task_audit.rs say.
# Observed: no .rs file but the test itself names either string, and neither
#           is in the binary (GRAPHIX_PAR_AUDIT, a live one, is). So
#           `assert!(!ran.stderr.contains("FOREIGN-WRITE"))` holds whatever
#           the check does. The five names design/parallel_compile.md's
#           ownership rule rests on are in no .rs file either.
T=${1:-/home/eric/tmp/review-2026-12-26/pin/graphix}
B=${2:-/home/eric/tmp/review-2026-12-26/bin/real/graphix}
cd "$T" || exit 2
echo "== .rs files naming the variable or its message"
git grep -n 'GRAPHIX_TASK_AUDIT\|FOREIGN-WRITE' -- '*.rs'
echo "== occurrences in the binary"
for s in GRAPHIX_TASK_AUDIT FOREIGN-WRITE GRAPHIX_PAR_AUDIT; do
    echo "$s: $(grep -a -c -- "$s" "$B")"
done
echo "== names design/parallel_compile.md cites: uses in .rs files, lines in the doc"
for s in 'new_task' 'InTask' 'tvar::earlier_task\|fn earlier_task' 'OwnWrites' \
    'a_stolen_job_runs_under_its_spawners_context'; do
    echo "$s: $(git grep -h -- "$s" -- '*.rs' | wc -l) in .rs," \
        "doc lines $(grep -n -- "$s" design/parallel_compile.md | cut -d: -f1 | tr '\n' ' ')"
done
