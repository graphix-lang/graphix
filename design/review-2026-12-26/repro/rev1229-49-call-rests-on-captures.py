# title: a call that may run its own function or its callback re-reads every function its own one captures, at each call
# command: GRAPHIX=.. python3 search-cost.py
# expected: the cost of an event does not grow with the program around the call
# observed on head (instructions, 20000 events, --no-fusion): N=1 2.00 G, 300 4.39 G, 1000 10.01 G
# observed on base: 1.97 G, 2.62 G, 4.18 G (the growth there is the build)
import os, subprocess
here = os.path.dirname(os.path.abspath(__file__))
for N in (1, 300, 1000):
    s = "type F = fn(x: i64) -> i64;\nlet c0 = |x: i64| -> i64 x;\n"
    s += "".join(f"let c{i} = |x: i64| -> i64 c{i-1}(x) + 1;\n" for i in range(1, N))
    s += f"""let own: F = |x| select x > 1000000 {{ true => c{N-1}(x), false => x }};
let h = |open: bool, body: F, x: i64| -> i64 {{
    let f = select x < 0 {{ true => own, false => body }};
    select open {{ true => f(x), false => -1 }}
}};
let mut n = 0;
n <- select n {{ n if n < 20000 => n + 1, _ => never() }};
let r = h(true, |x| h(true, |x| x + 1, x), n);
select n {{ t@ 20000 => println(t ~ r), _ => never() }};
sys::exit(sys::time::after_idle(duration:100.ms, select n {{ t@ 20000 => t ~ 0, _ => never() }}))
"""
    f = f"{here}/search-cost-{N}.gx"; open(f, "w").write(s)
    p = subprocess.run(["perf", "stat", "-x,", "-e", "instructions:u", os.environ["GRAPHIX"], "--no-cache", "--no-fusion", f], capture_output=True, text=True)
    print(N, p.stdout.strip(), [l.split(",")[0] for l in p.stderr.splitlines() if "instructions" in l]); os.unlink(f)
