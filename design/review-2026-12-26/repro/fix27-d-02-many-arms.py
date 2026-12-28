# An evaluator with a helper per arm: `python3 fix27-d-02-many-arms.py N > p.gx`, then
# `GRAPHIX_PROFILE=1 graphix --no-cache p.gx` and read the StaticBind calls.
import sys

arms = range(int(sys.argv[1]))
k = "fn(x: i64) -> i64"
ops = ", ".join(f"`Op{i}(E)" for i in arms)
print(f"type E = [`Lit(i64), {ops}];")
for i in arms:
    print(f"let op{i} = |ev: fn(e: E, k: {k}) -> i64, a: E, k: {k}| -> i64 ev(a, |x| k(x + {i}));")
sel = ", ".join(f"`Op{i}(a) => op{i}(eval, a, k)" for i in arms)
print(f"let rec eval = |e: E, k: {k}| -> i64 select e {{ `Lit(x) => k(x), {sel} }};")
print('println("[eval(`Op0(`Op1(`Lit(1))), |x| x)]");')
print("sys::exit(sys::time::after_idle(duration:300.ms, 0))")
