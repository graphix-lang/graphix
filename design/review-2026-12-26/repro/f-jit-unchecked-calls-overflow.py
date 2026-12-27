# Fused kernels overflow the stack: up to 8 nested kernel calls run with no stack check, and
# each frame may take 256 KiB of explicit slots, twice the 1 MiB the last check left free.
#
# Writes a program: f1 .. f7 each call the one below, each with 230 calls of a 64-argument `max`
# (16 bytes of explicit slot an argument, about 230 KiB a frame, under MAX_FRAME), reached from the
# base of a 72-deep recursion that leaves the native stack near its end.
#
# Run:
#   python3 f-jit-unchecked-calls-overflow.py > /tmp/o.gx
#   timeout -s KILL 60 graphix --no-cache /tmp/o.gx; echo "exit $?"
#   timeout -s KILL 90 graphix --no-cache --no-fusion /tmp/o.gx; echo "exit $?"
# Expected: both print 1003620 and exit 0.
# Observed: the node-walk prints 1003620, exit 0. The fused run aborts, exit 134:
#   thread 'graphix-runtime' has overflowed its stack
#   fatal runtime error: stack overflow, aborting
# Depths 52 to 70 of the same program (last argument) print their value: only some land near the end
# of the stack.
import sys
levels, calls, rcalls, depth = (int(a) for a in (sys.argv[1:] or ["7", "230", "200", "72"]))
args = ", ".join(str(i) for i in range(63))
def table(n, base):
    calls_ = ",\n".join(f"max(x, {args})" for _ in range(n))
    return f"array::fold([\n{calls_}\n], {base}, |a, b| a + b)"
for j in range(1, levels + 1):
    base = "0" if j == 1 else f"f{j-1}(x)"
    print(f"let f{j} = |x: i64| -> i64 {table(calls, base)};")
print("let rec r = |x: i64| -> i64 select x {")
print(f"  0 => f{levels}(x),\n  x => {table(rcalls, 'r(x - 1)')}\n}};")
print(f"let out = #[native] r({depth});")
print("sys::exit(select sys::time::after_idle(duration:1.ms, out) { _ => 0 });")
print("out")
