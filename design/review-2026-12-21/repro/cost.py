#!/usr/bin/env python3
"""Programs whose `graphix --check` time grows faster than their size.

    cost.py SHAPE N > prog.gx && time graphix --no-cache --check prog.gx

capture   rev1221-03   N closures, each with a local helper capturing one computed let
selects   rev1221-04   N definitions, each a select over a variant
strips    rev1221-05   N `array::find(..)$` lets in a script
held      rev1221-05   N calls of a function whose parameter is a union of two variables
pending   rev1221-06   one unresolved `$`, then N definitions
nopending rev1221-06   the control: the same N definitions with no `$`
orpat     rev1221-16   one arm of N alternatives, each fixing 4 of 4*N bools
ordalias  rev1221b-02  a declared variable bounded by N aliases, each naming the one before twice
showunion rev1221b-02  the same over a union, each alias naming both unions of the level before
showcycle rev1221c-05  N levels of pairs of the level before, the last naming the first again
"""
import sys

shape, n = sys.argv[1], int(sys.argv[2])
out = []
if shape == "capture":
    out.append("let cfg = max(1, 2);")
    out += [f"let c{i} = |a: i64| {{ let help = |q| cfg + q + a; help({i}) }};" for i in range(1, n + 1)]
    out.append("0")
elif shape == "selects":
    out += [f"let c{i} = |e: [`Up, `Down, `Key(i64)]| select e {{ `Up => {i}, `Down => 0, `Key(k) => k }};" for i in range(1, n + 1)]
    out.append("0")
elif shape == "strips":
    out.append("let xs = [1, 2, 3];")
    out += [f"let a{i} = array::find(xs, |x| x == {i})$;" for i in range(1, n + 1)]
    out.append("0")
elif shape == "held":
    out.append("let f = |x: ['a, Array<'b>], y: 'a| -> 'a y;")
    out += [f'let a{i} = f([{i}], "s");' for i in range(1, n + 1)]
    out.append(f"a{n}")
elif shape in ("pending", "nopending"):
    out.append("let o = select true { true => 1, false => null };")
    out.append("let first = o$;" if shape == "pending" else "let first = 1;")
    out += [f"let f{i} = |q| {{ let t = [q, {i}]; array::len(t) + {i} }};" for i in range(1, n + 1)]
    out.append("first")
elif shape == "orpat":
    m = 4
    ty = "(" + ", ".join(["bool"] * (m * n)) + ")"
    alts = ["(" + ", ".join("true" if j // m == i else "_" for j in range(m * n)) + ")" for i in range(n)]
    out.append(f"|x: {ty}| select x {{ {' | '.join(alts)} => 1, _ => 0 }}")
elif shape == "ordalias":
    out.append("type T0<'p> = ('p, 'p);")
    out += [f"type T{i}<'p> = (T{i-1}<'p>, T{i-1}<'p>);" for i in range(1, n + 1)]
    out.append("let g = 'c: Ord |x: 'c, y: 'c| x < y;")
    out.append(f"let f = 'b: Ord, 'a: T{n}<'b> |x: 'a, y: 'a, z: 'b| g(x, y);")
    out.append("0")
elif shape == "showunion":
    out.append("trait Show { val show: fn(self) -> string };")
    out.append("type A0 = `Aa0; type B0 = `Bb0;")
    out += [f"type A{i} = [`Aa{i}, A{i-1}, B{i-1}]; type B{i} = [`Bb{i}, A{i-1}, B{i-1}];" for i in range(1, n + 1)]
    out += [f'impl Show for `{c}{i} {{ let show = |self| "a" }};' for i in range(n + 1) for c in ("Aa", "Bb")]
    out.append("let g = 'c: Show |x: 'c| Show::show(x);")
    out.append(f"let f = 'a: A{n} |x: 'a| g(x);")
    out.append("0")
elif shape == "showcycle":
    out.append("trait Show { val show: fn(self) -> string };")
    out.append("impl<'e: Show, 'f: Show> Show for ('e, 'f) { let show = |self| \"r\" };")
    out.append(f"type A0 = [`Aa0, (A{n}, B{n})]; type B0 = [`Bb0, (B{n}, A{n})];")
    out += [f"type A{i} = [`Aa{i}, (A{i-1}, B{i-1})]; type B{i} = [`Bb{i}, (B{i-1}, A{i-1})];" for i in range(1, n + 1)]
    out += [f'impl Show for `{c}{i} {{ let show = |self| "a" }};' for i in range(n + 1) for c in ("Aa", "Bb")]
    out.append("let g = 'c: Show |x: 'c| Show::show(x);")
    out.append(f"let f = 'a: A{n} |x: 'a| g(x);")
    out.append("0")
else:
    sys.exit(__doc__)
print("\n".join(out))
