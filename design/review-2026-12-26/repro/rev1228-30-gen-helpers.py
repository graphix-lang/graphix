import sys
# N operators, each arm a helper of its own (local lambdas / outer helpers taking eval)
n=int(sys.argv[1]); shape=sys.argv[2]
two = 'two' in shape
print("type E = [`Lit(i64), "+", ".join(f"`Op{i}(E{', E' if two else ''})" for i in range(n))+"];")
if shape.startswith("outer"):
    for i in range(n):
        if two:
            print(f"let op{i} = |ev: fn(e: E, k: fn(x: i64) -> i64) -> i64, a: E, b: E, k: fn(x: i64) -> i64| -> i64 ev(a, |x| ev(b, |y| k(x + y + {i})));")
        else:
            print(f"let op{i} = |ev: fn(e: E, k: fn(x: i64) -> i64) -> i64, a: E, k: fn(x: i64) -> i64| -> i64 ev(a, |x| k(x + {i}));")
    print("let rec eval = |e: E, k: fn(x: i64) -> i64| -> i64 select e {\n  `Lit(x) => k(x),")
    print(",\n".join(f"  `Op{i}(a{', b' if two else ''}) => op{i}(eval, a{', b' if two else ''}, k)" for i in range(n))+"\n};")
else: # inner
    print("let rec eval = |e: E, k: fn(x: i64) -> i64| -> i64 {")
    for i in range(n):
        print(f"  let op{i} = |a: E| -> i64 eval(a, |x| k(x + {i}));")
    print("  select e {\n  `Lit(x) => k(x),")
    print(",\n".join(f"  `Op{i}(a) => op{i}(a)" for i in range(n))+"\n} };")
arg = "`Op0(`Lit(1), `Lit(2))" if two else "`Op0(`Op1(`Lit(1)))"
print(f"println(\"[eval({arg}, |x| x)]\");\nsys::exit(sys::time::after_idle(duration:50.ms, 0))")
