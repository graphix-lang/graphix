#!/usr/bin/env python3
"""t-cast: a cast from a map to an array of pairs is exponential in the depth
of the data where the reading fails: a 127 byte JSON document takes seconds.

command: python3 t-cast-map-to-pairs-exponential.py <path to graphix>

expected: both targets answer in the same time at every depth.
observed (debug build, seconds with 0.15 of startup in each):
  depth  bytes  Map<string, J>  Array<(string, J)>
      8     82            0.16                0.22
     10    100            0.16                0.49
     12    118            0.17                2.03
     13    127            0.17                4.47
a cast out of an abstract value over the same data (cast<J>(W(x)), with
`impl Cast for W {}`) takes the same times as the array of pairs.
"""
import json, subprocess, sys, tempfile, time

J = "[null, bool, i64, Array<J>, Map<string, J>]"
print(f"{'depth':>5}{'bytes':>7}  {'Map<string, J>':>14}  {'Array<(string, J)>':>18}")
for depth in (8, 10, 12, 13):
    v = "x"
    for _ in range(depth):
        v = [["1", v]]
    doc = json.dumps({"k": v})
    text = doc.replace('"', '\\"').replace("[", "\\[").replace("]", "\\]")
    took = []
    for target in ("Map<string, J>", "Array<(string, J)>"):
        src = f"""type J = {J};
let doc: Map<string, Any> = json::read("{text}")$;
let r = cast<{target}>(doc);
println("[is_err(r)]");
sys::exit(sys::time::after_idle(duration:10.ms, 0))"""
        with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
            f.write(src)
            f.flush()
            t = time.time()
            subprocess.run(
                ["timeout", "-s", "KILL", "100", sys.argv[1], "--no-cache", "--no-netidx", f.name],
                stdout=subprocess.DEVNULL,
            )
            took.append(time.time() - t)
    print(f"{depth:>5}{len(doc):>7}  {took[0]:>14.2f}  {took[1]:>18.2f}", flush=True)
