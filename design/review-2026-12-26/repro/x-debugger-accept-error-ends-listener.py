#!/usr/bin/env python3
"""One failed accept (the program is out of file descriptors) ends the debugger for good, and a held program stays held
command:  timeout -s KILL 60 python3 x-debugger-accept-error-ends-listener.py    (GRAPHIX=path/to/graphix to override)
expected: once the descriptors are free again a session attaches and `continue` lets the program run
observed: "connect: Connection refused" from then on; the paused program prints nothing more and nothing can release it
"""
import json, os, socket, subprocess, tempfile, time
G = os.environ.get('GRAPHIX', '/home/eric/tmp/review-2026-12-26/bin/graphix')
D = tempfile.mkdtemp(); P = D + '/s.sock'
open(D + '/p.gx', 'w').write('let clk = sys::time::timer(duration:50.ms, true);\nlet mut n = 0;\nn <- clk ~ n + 1;\nn\n')
out = open(D + '/out', 'w')
pr = subprocess.Popen(['bash', '-c', 'ulimit -n 64; exec "$@"', 'x', 'timeout', '-s', 'KILL', '40', G, '--no-cache', '--no-netidx',
                       '--debug=' + P, D + '/p.gx'], stdout=out, stderr=subprocess.DEVNULL, env=dict(os.environ, XDG_CACHE_HOME=D))
def ask(cmd):
    k = socket.socket(socket.AF_UNIX); k.settimeout(5); k.connect(P); f = k.makefile('rb'); f.readline()
    k.sendall(b'{"graphix_debug":1}\n' + json.dumps(dict(id=1, cmd=cmd)).encode() + b'\n')
    while True:
        m = json.loads(f.readline())
        if m.get('id') == 1: k.close(); return m
def grew():
    a = os.path.getsize(D + '/out'); time.sleep(1); return os.path.getsize(D + '/out') - a
while not os.path.exists(P): time.sleep(0.05)
time.sleep(1); print('running: printed', grew(), 'bytes in 1 s'); print('pause:', ask('pause'))
ks = []
for i in range(80):
    k = socket.socket(socket.AF_UNIX); k.connect(P); ks.append(k)
time.sleep(1)
for k in ks: k.close()
time.sleep(1)
try: print('continue:', ask('continue'))
except Exception as e: print('continue: connect:', e.strerror)
print('printed', grew(), 'bytes in 1 s')
pr.kill(); pr.wait()
