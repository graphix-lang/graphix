#!/usr/bin/env python3
# A cast into an abstract type walks the type's parameters for every value it
# makes (Type::seed_refs, and params_key_for in GxAbstract::new), so a list of
# phantom-typed ids costs in proportion to the size of the phantom type
#
# run: GRAPHIX=/path/to/graphix timeout -s KILL 170 python3 t-rep-cast-params-key.py
# (writes its programs to a temporary directory)
#
# expected: about the first line's cost on every line, as for the constructor,
#   which makes the key once a site
# observed (debug binary):
#   cast to Id, no parameter:         0.3 us a value
#   cast to Id<User>, 5 fields:       7.8 us a value
#   cast to Id<Row>, 30 fields:     225.7 us a value
#   constructor of Id<Row>:           0.2 us a value
import os, subprocess, tempfile, time

B = os.environ.get("GRAPHIX", "graphix")
USER = "type User = {name: string, email: [string, null], tags: Array<string>, addr: {street: string, city: string, zip: u32}, kind: [`Admin, `Staff(string), `Guest(i64, i64)]};"
ROW = "type Row = {" + ", ".join(f"f{i}: [string, null, Array<{{a{i}: i64, b{i}: string}}>]" for i in range(30)) + "};"
ID = "type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a> {};"
CAST = "let ys = cast<Array<{}>>(xs)$;"

def run(d, decl, make, n):
    path = os.path.join(d, "p.gx")
    with open(path, "w") as f:
        f.write(f"{decl}\nlet xs = array::init({n}, |i| i);\n{make}\nsys::exit(array::len(ys) ~ 0);\narray::len(ys)\n")
    best = 1e9
    for _ in range(3):
        t = time.time()
        r = subprocess.run([B, "--no-cache", path], capture_output=True, text=True, timeout=60)
        best = min(best, time.time() - t)
        assert r.stdout.strip() == str(n), (r.stdout, r.stderr)
    return best

with tempfile.TemporaryDirectory() as d:
    for name, decl, make in [
        ("cast to Id, no parameter", "type Id = Abstract<i64>; impl Cast for Id {};", CAST.format("Id")),
        ("cast to Id<User>, 5 fields", ID + USER, CAST.format("Id<User>")),
        ("cast to Id<Row>, 30 fields", ID + ROW, CAST.format("Id<Row>")),
        ("constructor of Id<Row>", ID + ROW, "let mk = |x: i64| -> Id<Row> Id(x); let ys = array::map(xs, |x| mk(x));"),
    ]:
        a, b = run(d, decl, make, 1000), run(d, decl, make, 50000)
        print(f"{name}: {(b - a) / 49000 * 1e6:.1f} us a value", flush=True)
