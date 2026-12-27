#!/usr/bin/env bash
# One `graphix debug -c info` makes a program stop closing what it drops: the cycle log keeps every delivered value
# command:  ./x-debugger-log-keeps-values-alive.sh      (GRAPHIX=path/to/graphix to override)
# expected: the same with and without a session: one child running (each new one replaces the last,
#           whose dropped handle kills it), and "the second is gone" for the replaced temporary directory
# observed: after one `info`, 5 children running, and "the second is still there: /tmp/.tmp.."
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
cat > "$D/kill.gx" <<'GX'
let clk = sys::time::timer(duration:100.ms, true);
let mut n = 0;
n <- clk ~ n + 1;
let go = select n % 10 { 1 => n, _ => never() };
let child = sys::process::spawn(go ~ sys::process::options(
    #args: ["-c", "sleep 7777"], #kill_on_drop: true, "/bin/sh"))$;
let pid = child.pid;
"[pid]"
GX
cat > "$D/tempdir.gx" <<'GX'
let clk = sys::time::timer(duration:100.ms, true);
let mut n = 0;
n <- clk ~ n + 1;
let td = sys::fs::tempdir::create(select n % 10 { 0 => n, _ => never() })$;
let path = sys::fs::tempdir::path(td);
let mut paths: Array<string> = [];
paths <- path ~ array::push(paths, path);
let old = select n { k@ 25 => k ~ paths[1]$, _ => never() };
select sys::fs::is_dir(old) {
    error as _ => "the second is gone",
    p => "the second is still there: [p]"
}
GX
for ask in no yes; do
  echo "--- session attached: $ask"
  for p in kill tempdir; do
    timeout -s KILL 5 "$G" --no-cache --no-netidx --debug="$D/$p.sock" "$D/$p.gx" > "$D/$p.out" 2>/dev/null &
    while [ ! -S "$D/$p.sock" ]; do sleep 0.05; done
    [ $ask = yes ] && timeout -s KILL 10 "$G" debug "$D/$p.sock" -c info > /dev/null
    sleep 4.3
    if [ $p = kill ]; then   # the program prints the pid of each child it starts
      live=(); for c in $(tr -d '"' < "$D/kill.out"); do kill -0 "$c" 2>/dev/null && live+=("$c"); done
      echo "children running: ${#live[@]}"
    fi
    wait 2>/dev/null; rm -f "$D/$p.sock"
    [ $p = kill ] && kill "${live[@]}" 2>/dev/null
  done
  cat "$D/tempdir.out"
done
