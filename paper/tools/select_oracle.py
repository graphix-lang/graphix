#!/usr/bin/env python3
"""Compare `graphix --check` with an exact oracle on selects over arrays.

usage: select_oracle.py GRAPHIX [N] [SEED]

Generates N selects (default 900) over an array whose element takes two or
three values, alone or as the second part of a pair with a bool. An arm is
an exact pattern `[a, b]`, one open at the end `[a, b, ..]`, one open at the
start `[.., a, b]`, or `_`; an element is a value or `_`. With at most P
elements tested at either end and exact patterns of at most C, an array of
P + P elements or more is matched by its first P and last P elements alone,
so enumerating the arrays up to max(2P, C) + 1 elements decides whether the
arms cover every array and which arms nothing reaches. The check must refuse
exactly the selects that miss a case or hold a dead arm.

Prints the count of each outcome and exits 1 if any verdict differs.
"""
import itertools, os, random, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor


class Domain:
    """K element values, tests of at most `ps` elements, exact ones of `cl`."""

    def __init__(self, k, ps, cl):
        self.k, self.ps, self.cl = k, ps, cl
        vals = tuple(range(k))
        top = max(2 * ps, cl) + 1
        self.arrays = [a for n in range(top + 1)
                       for a in itertools.product(vals, repeat=n)]
        self.pool = (
            [("prefix", es) for n in range(1, ps + 1)
             for es in itertools.product(vals, repeat=n)]
            + [("suffix", es) for n in range(1, ps + 1)
               for es in itertools.product(vals, repeat=n)]
            + [("exact", es) for n in range(cl + 1)
               for es in itertools.product(vals, repeat=n)])

    def universe(self, shape):
        heads = (0, 1) if shape == "pair" else (0,)
        return [(h, a) for h in heads for a in self.arrays]


def elem_matches(p, v):
    return p is None or p == v


def array_matches(pat, a):
    kind, es = pat
    if kind == "any":
        return True
    if kind == "exact":
        return len(a) == len(es) and all(map(elem_matches, es, a))
    if len(a) < len(es):
        return False
    part = a[:len(es)] if kind == "prefix" else a[len(a) - len(es):]
    return all(map(elem_matches, es, part))


def arm_matches(arm, val):
    return elem_matches(arm[0], val[0]) and array_matches(arm[1], val[1])


def truth(dom, shape, arms):
    left, dead = set(dom.universe(shape)), False
    for arm in arms:
        hit = {v for v in left if arm_matches(arm, v)}
        dead |= not hit
        left -= hit
    return not left, dead


def random_arm(r, dom, shape):
    elem = lambda: None if r.random() < 0.2 else r.randrange(dom.k)
    k = r.random()
    if k < 0.40:
        arr = ("prefix", tuple(elem() for _ in range(r.randint(1, dom.ps))))
    elif k < 0.75:
        arr = ("suffix", tuple(elem() for _ in range(r.randint(1, dom.ps))))
    else:
        arr = ("exact", tuple(elem() for _ in range(r.randint(0, dom.cl))))
    if shape != "pair":
        return (None, arr)
    if r.random() < 0.15:
        arr = ("any", ())
    return (None if r.random() < 0.25 else r.randint(0, 1), arr)


def complete(r, dom, shape, arms):
    """Append arms that each take something uncovered until nothing is left."""
    arms = list(arms)
    left = set(dom.universe(shape))
    for arm in arms:
        left -= {v for v in left if arm_matches(arm, v)}
    heads = (0, 1, None) if shape == "pair" else (None,)
    cands = [(h, p) for h in heads for p in dom.pool]
    while left and len(arms) < 14:
        r.shuffle(cands)
        best = None
        for c in cands[:40 if r.random() < 0.7 else 6]:
            n = sum(1 for v in left if arm_matches(c, v))
            if n and (best is None or n > best[0]):
                best = (n, c)
        if best:
            arms.append(best[1])
            left -= {v for v in left if arm_matches(best[1], v)}
    if left:
        arms.append((None, ("any", ())))
    return arms


def show(dom, shape, arms):
    names = ("`A", "`B", "`C") if shape == "variant" else ("false", "true", "null")
    elem = lambda p, ns: "_" if p is None else ns[p]

    def array(pat):
        kind, es = pat
        if kind == "any":
            return "_"
        body = ", ".join(elem(p, names) for p in es)
        return {"exact": f"[{body}]", "prefix": f"[{body}, ..]",
                "suffix": f"[.., {body}]"}[kind]

    out = []
    for i, (head, arr) in enumerate(arms):
        if shape != "pair":
            pat = array(arr)
        elif head is None and arr[0] == "any" and i == len(arms) - 1:
            pat = "_"
        else:
            pat = f"({elem(head, ('false', 'true'))}, {array(arr)})"
        out.append(f"{pat} => {i}")
    el = "bool" if dom.k == 2 else "[bool, null]"
    vt = "[`A, `B]" if dom.k == 2 else "[`A, `B, `C]"
    ty = {"plain": f"Array<{el}>", "variant": f"Array<{vt}>",
          "pair": f"(bool, Array<{el}>)"}[shape]
    return f"|x: {ty}| select x {{ {', '.join(out)} }}"


def generate(r, dom):
    shape = r.choice(["plain", "plain", "variant", "pair", "pair"])
    base = [random_arm(r, dom, shape) for _ in range(r.randint(1, 4))]
    mode = r.random()
    if mode < 0.80:
        arms = complete(r, dom, shape, base)
        if mode >= 0.55 and len(arms) > 1:
            del arms[r.randrange(len(arms))]
        if r.random() < 0.3:
            r.shuffle(arms)
    else:
        arms = base + ([(None, ("any", ()))] if r.random() < 0.3 else [])
    return show(dom, shape, arms), truth(dom, shape, arms)


def check(binary, path):
    r = subprocess.run([binary, "--no-cache", "--check", path],
                       capture_output=True, text=True, timeout=300)
    return r.returncode == 0, r.stdout + r.stderr


def main():
    binary = sys.argv[1]
    n = int(sys.argv[2]) if len(sys.argv) > 2 else 900
    r = random.Random(int(sys.argv[3]) if len(sys.argv) > 3 else 1)
    domains = [Domain(2, 3, 4), Domain(2, 4, 5), Domain(3, 2, 3)]
    tmp = tempfile.mkdtemp()
    cases = []
    for i in range(n):
        prog, (covers, dead) = generate(r, domains[i % len(domains)])
        path = os.path.join(tmp, f"p{i}.gx")
        with open(path, "w") as f:
            f.write(prog + "\n")
        cases.append((prog, covers, dead, path))
    with ThreadPoolExecutor(max_workers=max(1, (os.cpu_count() or 2) // 2)) as ex:
        results = list(ex.map(lambda c: check(binary, c[3]), cases))
    counts, wrong = {}, []
    for (prog, covers, dead, _), (ok, msg) in zip(cases, results):
        want = "ok" if covers and not dead else "missing" if not covers else "dead"
        said = ("ok" if ok else "missing" if "missing match cases" in msg
                else "dead" if "will never match" in msg else "other")
        # a select that both misses a case and holds a dead arm may be
        # refused for either
        good = said == want or (not covers and dead and said == "dead")
        key = f"{'agree' if good else 'DIFFER'}: oracle {want}, check {said}"
        counts[key] = counts.get(key, 0) + 1
        if not good:
            wrong.append((prog, key))
    for key in sorted(counts):
        print(f"{counts[key]:6}  {key}")
    for prog, key in wrong[:20]:
        print(f"\n{key}\n  {prog}")
    print(f"{n} selects, {len(wrong)} differ")
    sys.exit(1 if wrong else 0)


main()
