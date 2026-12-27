#!/bin/bash
# Title: the debugger's cycle log pins a whole buffer through a short `bytes` slice of it
# command: GRAPHIX=path/to/graphix ./rev1227-39-debugger-log-pins-buffers.sh
# expected: memory after an `info` about what it was before it
# observed: each message's 8-byte header is a slice of its 2 MB buffer, and the log keeps 256 of them (b30e3195f and 02006be5a: 53 MB before, 255 MB after)
G=${GRAPHIX:-graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; export XDG_CACHE_HOME=$D
cat > $D/p.gx <<'GX'
let clk = sys::time::timer(duration:10.ms, true);
let mut n = 0;
n <- clk ~ n + 1;
let msg = buffer::encode([`I64(n), `Pad(u64:2000000)]);
let mut hdr: bytes = never();
let mut len = u64:8;
let rest = buffer::decode(msg, [`Bytes(&len, &mut hdr)]);
let k = is_err(rest);
sys::exit(select n { 900 => 0, _ => never() });
select n % 100 { 0 => println("[n] [k] [buffer::len(hdr)]"), _ => never() }
GX
$G --no-cache --no-netidx --debug=$D/s $D/p.gx > $D/out 2>&1 &
while [ ! -S $D/s ]; do sleep 0.05; done
P() { for p in $(pgrep -f -- "--debug=$D/s"); do awk '/^RssAnon/{print int($2/1024)}' /proc/$p/status 2>/dev/null; done | sort -n | tail -1; }
sleep 2; echo "before: $(P) MB"
$G debug $D/s -c info >/dev/null
sleep 5; echo "5 s after one info: $(P) MB"; $G debug $D/s -c 'print n' | head -2; tail -2 $D/out
pkill -KILL -f -- "--debug=$D/s"; wait 2>/dev/null
