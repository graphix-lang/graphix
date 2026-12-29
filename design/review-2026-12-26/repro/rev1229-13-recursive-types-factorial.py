# python3 rev1229-13-recursive-types-factorial.py 10 > t.gx; graphix --no-cache --check t.gx   (n = number of types: 8, 9, 10 take 0.4 s, 2.5 s, 23 s; ee2c0d2c3 0.1 s each)
import sys
n=int(sys.argv[1]); pure='#[pure] ' if len(sys.argv)>2 and 'p' in sys.argv[2] else ''; deg=int(sys.argv[3]) if len(sys.argv)>3 else n
o=[f'trait S {{ {pure}val s: fn(self) -> string }};']
for i in range(n):
    o.append(f'type T{i} = Abstract<{{'+', '.join(f'k{j}: Array<T{j}>' for j in range(n) if (j-i)%n<deg)+', v: i64}>;')
for i in range(n):
    o.append(f'impl S for T{i} {{ let s = |t| "[t.0.v]'+''.join(f' [array::map(t.0.k{j}, |x| S::s(x))]' for j in range(n) if (j-i)%n<deg)+'" };')
o.append('impl Display for T0 { let fmt = |t| S::s(t) };')
o.append('println("[T0({'+', '.join(f'k{j}: []' for j in range(n) if j<deg)+', v: 1})]");\nsys::exit(sys::time::after_idle(duration:200.ms, 0))')
print('\n'.join(o))
