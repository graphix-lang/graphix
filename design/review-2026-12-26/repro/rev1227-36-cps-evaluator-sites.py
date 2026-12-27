#!/usr/bin/env python3
"""A continuation-passing evaluator with N recursive call sites (one per operator)
usage: rev1227-36-cps-evaluator-sites.py N > prog.gx; graphix --no-cache prog.gx
expected: no dearer than before. observed, CPU s, b30e3195f then 02006be5a: N=20 0.79, 3.06; N=30 1.11, 10.90; N=60 2.45, 1.66; N=120 6.94, 10.04"""
import sys
n=int(sys.argv[1])
print("type E = [`Lit(i64), "+", ".join(f"`Op{i}(E)" for i in range(n))+"];")
print("let rec eval = |e: E, k: fn(x: i64) -> i64| -> i64 select e {\n  `Lit(x) => k(x),")
print(",\n".join(f"  `Op{i}(a) => eval(a, |x| k(x + {i}))" for i in range(n))+"\n};")
print("println(\"[eval(`Op0(`Op1(`Op2(`Lit(1)))), |x| x)]\");\nsys::exit(sys::time::after_idle(duration:50.ms, 0))")
