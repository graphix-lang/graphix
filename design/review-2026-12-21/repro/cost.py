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
else:
    sys.exit(__doc__)
print("\n".join(out))
