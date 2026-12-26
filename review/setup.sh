#!/bin/bash
# setup.sh: pin a worktree at HEAD for the reviewers to read (WORK/pin/graphix,
# with netidx beside it), build the debug binaries from it and install the
# memory-capped wrappers they run (WORK/bin/graphix, WORK/bin/graphix-fuzz).
# REVIEW_DATE=YYYY-MM-DD review/setup.sh
set -euo pipefail
: "${REVIEW_DATE:?set REVIEW_DATE=YYYY-MM-DD}"
HERE=$(cd "$(dirname "$0")" && pwd); REPO=$(dirname "$HERE")
W=$HOME/tmp/review-$REVIEW_DATE; B=$W/bin
P=$W/pin/graphix
mkdir -p "$B/real" "$W/work" "$W/pin" "$HOME/ptmp/reviews/review-$REVIEW_DATE/repro"
[ -d "$P" ] || git -C "$REPO" worktree add --detach "$P" HEAD
[ -e "$W/pin/netidx" ] || ln -s "$(realpath "$REPO/../netidx")" "$W/pin/netidx"
cd "$P"
export CARGO_TARGET_DIR=$W/target
cargo build --bin graphix --bin graphix-fuzz
cp "$W/target/debug/graphix" "$W/target/debug/graphix-fuzz" "$B/real/"
cp "$HERE/probe-run" "$B/probe-run"; chmod +x "$B/probe-run"
printf '#!/bin/bash\n# Memory-capped probe binary: see probe-run (OOM kill => message + exit 251).\nexec %s/probe-run 6G %s/real/graphix "$@"\n' "$B" "$B" > "$B/graphix"
cat > "$B/graphix-fuzz" <<WRAP
#!/bin/bash
# Memory-capped probe binary: see probe-run. One program at a time: no soaks.
case "\$1" in check|run|minimize|typemorph) ;; *) echo "graphix-fuzz: only check|run|minimize|typemorph <file> here" >&2; exit 2;; esac
exec $B/probe-run 10G $B/real/graphix-fuzz "\$@"
WRAP
chmod +x "$B/graphix" "$B/graphix-fuzz"
git rev-parse --short=9 HEAD > "$W/HEAD"
echo "binaries at $(cat "$W/HEAD") in $B"
