#!/usr/bin/env python3
"""A session's attach triples the memory of a program that rewrites a large array, and a watcher that stops reading grows it 25 times
command:  timeout -s KILL 90 python3 x-debugger-log-memory.py    (GRAPHIX=path/to/graphix to override)
expected: resident memory about what it was before a session attached, and bounded by the program's own values
observed: alone 104 MB; after one `info` 316 MB, for as long as it runs; a watch whose client
          reads nothing: + 260 MB a second, 2489 MB when the session is dropped after 10 s
"""
import json, os, socket, subprocess, tempfile, time
G = os.environ.get('GRAPHIX', '/home/eric/tmp/review-2026-12-26/bin/graphix')
D = tempfile.mkdtemp(); P = D + '/s.sock'
open(D + '/p.gx', 'w').write('''let clk = sys::time::timer(duration:5.ms, true);
let mut rows = array::init(100000, |i| i);
rows <- clk ~ array::push(rows, 1);
array::len(rows)
''')
pr = subprocess.Popen(['timeout', '-s', 'KILL', '60', G, '--no-cache', '--no-netidx', '--debug=' + P, D + '/p.gx'],
                      stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, env=dict(os.environ, XDG_CACHE_HOME=D))
def rss():
    best = 0
    for q in os.popen('pgrep -f -- "--debug=%s"' % P).read().split():
        try:
            for l in open('/proc/%s/status' % q):
                if l.startswith('VmRSS'): best = max(best, int(l.split()[1]) // 1024)
        except OSError: pass
    return '%d MB' % best
while not os.path.exists(P): time.sleep(0.05)
time.sleep(2); print('alone', rss())
k = socket.socket(socket.AF_UNIX); k.connect(P); f = k.makefile('rb'); f.readline()
def ask(i, **c):
    k.sendall((json.dumps(dict(id=i, **c)) + '\n').encode())
    while json.loads(f.readline()).get('id') != i: pass
k.sendall(b'{"graphix_debug":1}\n'); ask(1, cmd='info')
time.sleep(4); print('4 s after an `info`', rss())
ask(2, cmd='watch', target='rows')
for i in range(1, 13): time.sleep(1); print(i, 's after a watch nobody reads', rss())
pr.kill(); pr.wait()
