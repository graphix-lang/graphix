#!/usr/bin/env python3
"""Layers of helpers, two a layer, each calling both of the layer below; the bottom one recursive (`rec`) or not.
usage: rev1227-38-layers-over-recursion.py N rec|plain > prog.gx
expected: seconds that grow with N, not double with each layer (graphix --no-cache prog.gx, CPU)
observed, b30e3195f then 02006be5a: rec N=26 10.76, 10.67; N=28 39.5, 41.4; plain N=26 9.65, 0.48; N=28 28.9, 0.22"""
import sys
n=int(sys.argv[1]); rec=sys.argv[2]=='rec'
print("let app = |f: fn(x: i64) -> i64, x: i64| -> i64 select x { 0 => f(x), _ => x };")
if rec: print("let rec down = |x: i64| -> i64 select x { 0 => 0, _ => down(x - 1) };")
else: print("let down = |x: i64| -> i64 x;")
print("let a0 = |x: i64| -> i64 down(x);\nlet b0 = |x: i64| -> i64 down(x) + 1;")
for i in range(1,n):
    print(f"let a{i} = |x: i64| -> i64 a{i-1}(x) + b{i-1}(x);\nlet b{i} = |x: i64| -> i64 a{i-1}(x) - b{i-1}(x);")
# never called: only passed
print(f"let pick = |f: fn(x: i64) -> i64, x: i64| -> i64 x + 1;")
print(f"println(\"[pick(a{n-1}, 3)]\");")
print("sys::exit(sys::time::after_idle(duration:50.ms, 0))")
