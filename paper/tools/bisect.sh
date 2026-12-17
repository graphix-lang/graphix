#!/bin/bash
# bisect.sh GOOD BAD: among the first-parent commits after GOOD up to BAD, find the
# first at which `--check` of 200 copies of `let fN = |r| r.id; let rN = fN({id: 1});`
# costs over THRESH (default 2e9) user instructions (linear cost is about 1e9).
# Each commit is exported with `git archive`, with the netidx commit of its date
# beside it, and built in a fresh target directory. A commit that does not build,
# or refuses the program, is skipped for its neighbour. Log: $W/log.txt.
R=${GRAPHIX:-$HOME/proj/graphix}; NX=${NETIDX:-$HOME/proj/netidx}; W=${WORK:-$HOME/tmp/bounds-paper/bisect}
mkdir -p $W
python3 -c "print(''.join(f'let f{i} = |r| r.id; let r{i} = f{i}({{id: 1}});\n' for i in range(200)) + '0')" > $W/probe.gx
mapfile -t C < <(git -C $R rev-list --first-parent --reverse $1..$2)
verdict() { # commit -> good | bad | skip
  local c=$1 d=$W/src-$1
  rm -rf $d $W/target; mkdir -p $d/graphix $d/netidx
  git -C $R archive $c | tar -x -C $d/graphix
  local nc=$(git -C $NX rev-list -1 --before="$(git -C $R log -1 --format=%cI $c)" HEAD)
  git -C $NX archive $nc | tar -x -C $d/netidx
  if ! (cd $d/graphix && CARGO_TARGET_DIR=$W/target cargo build --profile quick -p graphix-shell > $W/build-$c.txt 2>&1); then
    rm -rf $d $W/target; echo skip; return; fi
  cp $W/target/quick/graphix $W/graphix-$c; rm -rf $d $W/target
  if ! timeout 300 $W/graphix-$c --no-cache --check $W/probe.gx > /dev/null 2>&1; then echo skip; return; fi
  local ins=$(perf stat -x, -e instructions:u timeout 300 $W/graphix-$c --no-cache --check $W/probe.gx 2>&1 >/dev/null | awk -F, '/instructions/ {print $1}')
  echo "$c instructions $ins" >> $W/log.txt
  if [ "${ins:-0}" -gt "${THRESH:-2000000000}" ]; then echo bad; else echo good; fi
}
lo=-1; hi=$((${#C[@]} - 1))
echo "bisect over ${#C[@]} commits $1..$2" >> $W/log.txt
while [ $((hi - lo)) -gt 1 ]; do
  mid=$(((lo + hi) / 2)); try=$mid; v=skip
  while [ "$v" = skip ] && [ $try -lt $hi ]; do
    v=$(verdict ${C[$try]}); echo "$(date +%H:%M:%S) index $try ${C[$try]:0:9} $(git -C $R log -1 --format=%cd --date=short ${C[$try]}) $v" >> $W/log.txt
    [ "$v" = skip ] && try=$((try + 1))
  done
  if [ "$v" = skip ]; then
    try=$((mid - 1))
    while [ "$v" = skip ] && [ $try -gt $lo ]; do
      v=$(verdict ${C[$try]}); echo "$(date +%H:%M:%S) index $try ${C[$try]:0:9} $v (below)" >> $W/log.txt
      [ "$v" = skip ] && try=$((try - 1))
    done
  fi
  case $v in good) lo=$try;; bad) hi=$try;; skip) echo "every commit between skipped" >> $W/log.txt; break;; esac
done
echo "first bad: ${C[$hi]} $(git -C $R log -1 --format='%cd %s' --date=short ${C[$hi]})" >> $W/log.txt
[ $lo -ge 0 ] && echo "last good: ${C[$lo]} $(git -C $R log -1 --format='%cd %s' --date=short ${C[$lo]})" >> $W/log.txt
