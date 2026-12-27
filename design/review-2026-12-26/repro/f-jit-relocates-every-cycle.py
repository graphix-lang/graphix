# When the live code is larger than one arena, every kernel is moved at every cycle, for good.
#
# Writes 1024 small #[native] regions over a counter that runs 1200 cycles.
#
# Run (the small arena stands in for a program whose live code passes the default 64 MiB on
# AArch64 or 256 MiB on x86-64):
#   python3 f-jit-relocates-every-cycle.py > /tmp/r.gx
#   for a in 196608 1048576; do time GRAPHIX_JIT_ARENA=$a RUST_LOG=info \
#     timeout -s KILL 60 graphix --no-cache /tmp/r.gx > /tmp/out 2> /tmp/err; tail -1 /tmp/out; \
#     grep -c exhausted /tmp/err; grep -c 'moved .* JIT kernels' /tmp/err; done
# Expected: after an exhaustion or two the kernels settle in a large enough arena; no more moves.
# Observed: arena 196608: 2.94 s, 1202 exhaustions and 1201 moves over the 1200 cycles, so it never
# settles. Arena 1048576: 0.72 s, no exhaustion, no move. Both print 1201.
import sys
n, k = (int(a) for a in (sys.argv[1:] or ["1024", "1200"]))
print("let mut x = 0;\nx <- select x { x if x < %d => x + 1, _ => never() };" % k)
for i in range(n): print(f"let r{i} = #[native] (x * {i} + 1);")
print("sys::exit(select x { %d => 0, _ => never() });" % k)
print("r1")
