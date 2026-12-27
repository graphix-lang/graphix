# A union of more than 1000 members is refused against the same union by name.
# Command:  python3 t-sub-wide-union-limit.py
# Expected: both accepted
# Observed: 800 members exit 0; 1100 members exit 1, "type check exceeded the recursive expansion
#           limit (1000 pairs) comparing T and `V..(i64): annotate the types" (nothing here is recursive)
import subprocess, tempfile
B = '/home/eric/tmp/review-2026-12-26/bin/graphix'
for n in (800, 1100):
    u = '[' + ', '.join(f'`V{i}(i64)' for i in range(n)) + ']'
    with tempfile.NamedTemporaryFile('w', suffix='.gx') as f:
        f.write(f'type T = {u};\nlet x: {u} = `V0(1);\nlet y: T = x; 0\n'); f.flush()
        r = subprocess.run(['timeout', '-s', 'KILL', '100', B, '--no-cache', '--check', f.name],
                           capture_output=True, text=True)
        print(n, 'exit', r.returncode, (r.stdout + r.stderr)[-150:].strip())
