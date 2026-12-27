# f-jit-unchecked-calls-overflow.py with fewer functions: an outlined loop's chunk is a second
# frame of its kernel with a limit of its own, so a kernel takes up to 512 KiB between checks.
#
# Run: python3 f-jit-unchecked-calls-chunk-frames.py > /tmp/c.gx
#      timeout -s KILL 60 graphix --no-cache /tmp/c.gx; echo "exit $?"
# Expected: a number, exit 0 (as at depths 66 to 73). Observed: stack overflow, exit 134.
# Arguments: functions, calls in each frame, calls in the recursion's frame, depth.
import sys
levels, calls, rcalls, depth = (int(a) for a in (sys.argv[1:] or ["2", "230", "200", "74"]))
args = ", ".join(str(i) for i in range(63))
def table(x, n):
    c = ",\n".join(f"max({x}, {args})" for _ in range(n))
    return f"array::fold([\n{c}\n], 0, |a, b| a + b)"
for j in range(1, levels + 1):
    base = "0" if j == 1 else f"f{j-1}(y)"
    print(f"let f{j} = |x: i64| -> i64 {{ let s = {table('x', calls)}; let m = array::map([x], |y| {base} + {table('y', calls)}); s + array::fold(m, 0, |a, b| a + b) }};")
print("let rec r = |x: i64| -> i64 select x {")
print(f"  0 => f{levels}(x),\n  x => r(x - 1) + {table('x', rcalls)}\n}};")
print(f"let out = #[native] r({depth});")
print("sys::exit(select sys::time::after_idle(duration:1.ms, out) { _ => 0 });")
print("out")
