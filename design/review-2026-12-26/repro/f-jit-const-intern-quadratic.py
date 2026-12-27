# Interning a kernel's constants scans every constant already interned, for each use.
#
# Writes an array literal of N strings, distinct or all the same.
# Run:
#   for k in same distinct; do for n in 25000 50000 100000; do
#     python3 f-jit-const-intern-quadratic.py $n $k > /tmp/s.gx
#     GRAPHIX_PROFILE=1 timeout -s KILL 100 graphix --expand /tmp/s.gx 2>&1 | grep 'phase=Clif '; done; done
# Expected: the Clif phase is linear in N for both.
# Observed (debug build, Clif self time): same 0.03 s, 0.06 s; distinct 0.61 s, 2.66 s, 11.1 s (100,000).
import sys
n, kind = int(sys.argv[1]), sys.argv[2]
el = {"distinct": lambda i: f'"s{i}"', "same": lambda i: '"s"'}[kind]
print("let t = #[native] [" + ",\n".join(el(i) for i in range(n)) + "];\narray::len(t)")
