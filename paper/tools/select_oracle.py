#!/usr/bin/env python3
"""Compare `graphix --check` with an exact oracle on selects over arrays.

usage: select_oracle.py GRAPHIX [N] [SEED]

Generates N selects (default 900) over an array whose element takes two or
three values, alone, as the second part of a pair with a bool, in a union
with i64 alongside type-test arms, or with sub-element array type-test arms.
An arm is an exact pattern `[a, b]`, one open at the end `[a, b, ..]`, one
open at the start `[.., a, b]`, a type test (`Array<T> as _`,
`[Array<T>, i64] as a`), or `_`; an element is a value or `_`. With at most P
elements tested at either end and exact patterns of at most C, an array of
P + P elements or more is matched by its first P and last P elements alone
(and an array of length >= K + 1 can contain every element value for
sub-element type tests), so enumerating arrays up to max(2P, C, K) + 1
decides exhaustiveness, dead arms, and binder soundness.

Requires exact agreement whenever every slice pattern has only irrefutable
elements (and no sub-element array type test is used), and checks soundness
where refutable slice element patterns or sub-element type tests over-
approximate the remainder.

Prints the count of each outcome and exits 1 if any verdict differs.
"""
import itertools, os, random, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor


class Domain:
    """K element values, tests of at most `ps` elements, exact ones of `cl`."""

    def __init__(self, k, ps, cl):
        self.k, self.ps, self.cl = k, ps, cl
        vals = tuple(range(k))
        top = max(2 * ps, cl, k) + 1
        self.arrays = [a for n in range(top + 1)
                       for a in itertools.product(vals, repeat=n)]
        self.pool = (
            [("prefix", es) for n in range(1, ps + 1)
             for es in itertools.product(vals, repeat=n)]
            + [("suffix", es) for n in range(1, ps + 1)
               for es in itertools.product(vals, repeat=n)]
            + [("exact", es) for n in range(cl + 1)
               for es in itertools.product(vals, repeat=n)])
        self.len_pool = (
            [("prefix", (None,) * n) for n in range(1, ps + 1)]
            + [("suffix", (None,) * n) for n in range(1, ps + 1)]
            + [("exact", (None,) * n) for n in range(cl + 1)])
        self.subsets = [
            s for r in range(1, k)
            for s in itertools.combinations(vals, r)
        ]

    def universe(self, shape):
        if shape in ("pair", "length_pair"):
            return [(h, a) for h in (0, 1) for a in self.arrays]
        if shape in ("union_test", "length_union", "sub_union_test"):
            return [("int", None)] + [("arr", a) for a in self.arrays]
        return [(0, a) for a in self.arrays]


def elem_matches(p, v):
    return p is None or p == v


def array_matches(pat, a):
    kind, es = pat
    if kind == "any":
        return True
    if kind == "exact":
        return len(a) == len(es) and all(map(elem_matches, es, a))
    if kind == "type_arr":
        return True
    if kind == "type_sub":
        return all(v in es for v in a)
    if len(a) < len(es):
        return False
    part = a[:len(es)] if kind == "prefix" else a[len(a) - len(es):]
    return all(map(elem_matches, es, part))


def arm_matches(arm, val):
    head, pat = arm
    if head == "int":
        return val[0] == "int"
    if head == "union_full" or head == "union_full_add":
        return True
    if head == "union_sub" or head == "union_sub_add":
        return val[0] == "int" or all(v in pat[1] for v in val[1])
    if head == "arr_only":
        return val[0] == "arr" and array_matches(pat, val[1])
    if head == "any_val":
        return True
    return elem_matches(head, val[0]) and array_matches(pat, val[1])


def truth(dom, shape, arms):
    left, dead, bad_add = set(dom.universe(shape)), False, False
    for arm in arms:
        hit = {v for v in left if arm_matches(arm, v)}
        dead |= not hit
        if arm[0] in ("union_full_add", "union_sub_add"):
            if any(v[0] == "arr" for v in hit):
                bad_add = True
        left -= hit
    return not left, dead, bad_add


def random_arm(r, dom, shape):
    length_only = shape in ("length", "length_pair", "length_union")
    elem = (lambda: None) if length_only else (lambda: None if r.random() < 0.2 else r.randrange(dom.k))
    k = r.random()
    if k < 0.40:
        arr = ("prefix", tuple(elem() for _ in range(r.randint(1, dom.ps))))
    elif k < 0.75:
        arr = ("suffix", tuple(elem() for _ in range(r.randint(1, dom.ps))))
    else:
        arr = ("exact", tuple(elem() for _ in range(r.randint(0, dom.cl))))
    if shape == "sub_test":
        if r.random() < 0.30:
            arr = ("type_sub", r.choice(dom.subsets))
        return (None, arr)
    if shape in ("union_test", "length_union"):
        u = r.random()
        if u < 0.22:
            return ("union_full_add" if r.random() < 0.6 else "union_full", ("any", ()))
        if u < 0.38:
            return ("arr_only", ("type_arr", ()))
        if u < 0.50:
            return ("int", ("any", ()))
        return ("arr_only", arr)
    if shape == "sub_union_test":
        u = r.random()
        if u < 0.28:
            sub = r.choice(dom.subsets)
            return ("union_sub_add" if r.random() < 0.6 else "union_sub", ("type_sub", sub))
        if u < 0.44:
            return ("arr_only", ("type_sub", r.choice(dom.subsets)))
        if u < 0.54:
            return ("int", ("any", ()))
        return ("arr_only", arr)
    if shape not in ("pair", "length_pair"):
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
    pool = dom.len_pool if shape in ("length", "length_pair", "length_union") else dom.pool
    if shape in ("pair", "length_pair"):
        cands = [(h, p) for h in (0, 1, None) for p in pool]
    elif shape == "sub_test":
        cands = [(None, p) for p in pool] + [(None, ("type_sub", s)) for s in dom.subsets]
    elif shape in ("union_test", "length_union"):
        cands = (
            [("arr_only", p) for p in pool]
            + [("arr_only", ("type_arr", ())), ("int", ("any", ())),
               ("union_full", ("any", ())), ("union_full_add", ("any", ()))]
        )
    elif shape == "sub_union_test":
        cands = (
            [("arr_only", p) for p in pool]
            + [("arr_only", ("type_sub", s)) for s in dom.subsets]
            + [("int", ("any", ()))]
            + [("union_sub", ("type_sub", s)) for s in dom.subsets]
            + [("union_sub_add", ("type_sub", s)) for s in dom.subsets]
        )
    else:
        cands = [(None, p) for p in pool]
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
        if shape in ("union_test", "length_union", "sub_union_test"):
            arms.append(("any_val", ("any", ())))
        else:
            arms.append((None, ("any", ())))
    return arms


def irrefutable_slices(arms):
    for _, (kind, es) in arms:
        if kind in ("exact", "prefix", "suffix") and any(e is not None for e in es):
            return False
    return True


def show(dom, shape, arms):
    use_variants = shape in ("variant", "sub_test", "sub_union_test")
    names = ("`A", "`B", "`C") if use_variants else ("false", "true", "null")
    elem = lambda p, ns: "_" if p is None else ns[p]
    el = "bool" if dom.k == 2 else "[bool, null]"
    vt = "[`A, `B]" if dom.k == 2 else "[`A, `B, `C]"

    def sub_ty(es):
        if len(es) == 1:
            return names[es[0]]
        return "[" + ", ".join(names[v] for v in es) + "]"

    def array(pat):
        kind, es = pat
        if kind == "any":
            return "_"
        if kind == "type_arr":
            return f"Array<{el}> as _"
        if kind == "type_sub":
            return f"Array<{sub_ty(es)}> as _"
        body = ", ".join(elem(p, names) for p in es)
        return {"exact": f"[{body}]", "prefix": f"[{body}, ..]",
                "suffix": f"[.., {body}]"}[kind]

    out = []
    for i, (head, arr) in enumerate(arms):
        if shape in ("union_test", "length_union", "sub_union_test"):
            if head == "any_val":
                out.append(f"_ => {i}")
            elif head == "int":
                out.append(f"i64 as _ => {i}")
            elif head == "union_full":
                out.append(f"[Array<{el}>, i64] as _ => {i}")
            elif head == "union_full_add":
                out.append(f"[Array<{el}>, i64] as a => a + 1")
            elif head == "union_sub":
                out.append(f"[Array<{sub_ty(arr[1])}>, i64] as _ => {i}")
            elif head == "union_sub_add":
                out.append(f"[Array<{sub_ty(arr[1])}>, i64] as a => a + 1")
            else:
                out.append(f"{array(arr)} => {i}")
        elif shape not in ("pair", "length_pair"):
            out.append(f"{array(arr)} => {i}")
        elif head is None and arr[0] == "any" and i == len(arms) - 1:
            out.append(f"_ => {i}")
        else:
            pat = f"({elem(head, ('false', 'true'))}, {array(arr)})"
            out.append(f"{pat} => {i}")
    ty = {
        "length": f"Array<{el}>",
        "length_pair": f"(bool, Array<{el}>)",
        "length_union": f"[Array<{el}>, i64]",
        "plain": f"Array<{el}>",
        "variant": f"Array<{vt}>",
        "pair": f"(bool, Array<{el}>)",
        "union_test": f"[Array<{el}>, i64]",
        "sub_test": f"Array<{vt}>",
        "sub_union_test": f"[Array<{vt}>, i64]",
    }[shape]
    return f"|x: {ty}| select x {{ {', '.join(out)} }}"


def generate(r, dom):
    shape = r.choice([
        "length", "length_pair", "length_union",
        "plain", "variant", "pair",
        "union_test", "sub_test", "sub_union_test",
    ])
    base = [random_arm(r, dom, shape) for _ in range(r.randint(1, 4))]
    mode = r.random()
    if mode < 0.80:
        arms = complete(r, dom, shape, base)
        if mode >= 0.55 and len(arms) > 1:
            del arms[r.randrange(len(arms))]
        if r.random() < 0.3:
            r.shuffle(arms)
    else:
        tail = ("any_val", ("any", ())) if shape in ("union_test", "length_union", "sub_union_test") else (None, ("any", ()))
        arms = base + ([tail] if r.random() < 0.3 else [])
    return shape, arms, show(dom, shape, arms), truth(dom, shape, arms)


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
        shape, arms, prog, (covers, dead, bad_add) = generate(r, domains[i % len(domains)])
        path = os.path.join(tmp, f"p{i}.gx")
        with open(path, "w") as f:
            f.write(prog + "\n")
        cases.append((shape, arms, prog, covers, dead, bad_add, path))
    with ThreadPoolExecutor(max_workers=max(1, (os.cpu_count() or 2) // 2)) as ex:
        results = list(ex.map(lambda c: check(binary, c[6]), cases))
    counts, wrong = {}, []
    for (shape, arms, prog, covers, dead, bad_add, _), (ok, msg) in zip(cases, results):
        said = ("ok" if ok else "missing" if "missing match cases" in msg
                else "dead" if "will never match" in msg
                else "type" if "does not contain" in msg else "other")
        exact_shape = (
            shape in ("length", "length_pair", "length_union")
            or (shape in ("plain", "variant", "pair", "union_test")
                and irrefutable_slices(arms))
        )
        if exact_shape:
            want = ("type" if bad_add else "ok" if covers and not dead
                    else "missing" if not covers else "dead")
            # a select with multiple errors may report any of them
            errs = set()
            if bad_add:
                errs.add("type")
            if not covers:
                errs.add("missing")
            if dead:
                errs.add("dead")
            good = (said == "ok") if not errs else (said in errs)
        else:
            # refutable slice element patterns and sub-element array tests
            # over-approximate the remainder: check soundness (never accept
            # non-exhaustive or bad_add; never falsely flag a reachable arm
            # dead; never produce an unexpected error)
            want = ("type" if bad_add else "ok" if covers and not dead
                    else "missing" if not covers else "dead")
            if bad_add or not covers:
                good = said not in ("ok", "other")
            elif not dead:
                good = said in ("ok", "missing", "type")
            else:
                good = said in ("ok", "missing", "dead", "type")
        key = f"{'agree' if good else 'DIFFER'}: {shape} oracle {want}, check {said}"
        counts[key] = counts.get(key, 0) + 1
        if not good:
            wrong.append((prog, key, msg.strip()))
    for key in sorted(counts):
        print(f"{counts[key]:6}  {key}")
    for prog, key, msg in wrong[:20]:
        print(f"\n{key}\n  {prog}\n  -> {msg}")
    print(f"{n} selects, {len(wrong)} differ")
    sys.exit(1 if wrong else 0)


main()
