#!/usr/bin/env python3
# Title: Emission::forget leaks cached lambda kernels keyed by QopCoverage, retired AbstractId, and RegionLayout::Scoped
# Command: python3 design/review-2026-12-12/repro/f-jit-emission-cache-leak.py
# Expected: Reloading a dynamic module that calls a persistent function retains bounded kernels and flat RSS.
# Observed: All three transient KernelCacheKey classes (local catch QopCoverage, retired AbstractId in FnType,
#           and >64-capture RegionLayout::Scoped) rebuild and retain a new kernel on every reload (21/21 builds
#           for 20 reloads vs 1 for controls), and JIT RSS grows linearly across reloads while --no-fusion and
#           the persistent-catch control stay flat.
import os
import subprocess
import sys
import tempfile
import time

BIN = os.path.join(
    os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"),
    "graphix",
)


def add_chain(var: str, n: int) -> str:
    parts = [f"let a0 = {var};"]
    for i in range(1, n + 1):
        parts.append(f"let a{i} = a{i-1} + {i};")
    parts.append(f"a{n}")
    return " ".join(parts)


def prog_qop(reloads: int, local_catch: bool, chain_len: int) -> str:
    f_body = add_chain("x?", chain_len)
    if local_catch:
        outer = ""
        src = (
            "let e: [i64, Error<`E>] = 1; "
            "let v = { catch(err) { let _ = err; 0 }; #[native] super::f(e) }"
        )
    else:
        outer = "catch(err: Error<ErrChain<`E>>) { let _ = err; 0 };\n"
        src = "let e: [i64, Error<`E>] = 1; let v = #[native] super::f(e)"
    return (
        f"let f = |x: [i64, Error<`E>]| {{ {f_body} }};\n"
        f"{outer}"
        f"let tick = 0;\n"
        f"tick <- select tick < {reloads} {{ true => tick + 1, false => never() }};\n"
        f'let src = tick ~ r"{src}";\n'
        f"let st = mod m dynamic {{ sig {{ use super::f; val v: i64 }}; source src }};\n"
        f"sys::exit(select tick == {reloads} {{ true => 0, false => never() }});\n"
        f"(tick, m::v)\n"
    )


def prog_abstract(reloads: int) -> str:
    return (
        "let wrap = |x| (x, x);\n"
        "let tick = 0;\n"
        f"tick <- select tick < {reloads} {{ true => tick + 1, false => never() }};\n"
        'let src = tick ~ r"type T = Abstract<i64>; let v = #[native] super::wrap(T(1)).0.0";\n'
        "let st = mod m dynamic { sig { use super::wrap; val v: i64 }; source src };\n"
        f"sys::exit(select tick == {reloads} {{ true => 0, false => never() }});\n"
        "(tick, m::v)\n"
    )


def prog_scoped(reloads: int, ncaps: int) -> str:
    lets = "\n".join(f"let c{i} = {i};" for i in range(ncaps))
    expr = " + ".join(f"c{i}" for i in range(ncaps))
    return (
        f"{lets}\n"
        f"let f = |x: i64| x + {expr};\n"
        "let tick = 0;\n"
        f"tick <- select tick < {reloads} {{ true => tick + 1, false => never() }};\n"
        'let src = tick ~ r"let v = #[native] super::f(1)";\n'
        "let st = mod m dynamic { sig { use super::f; val v: i64 }; source src };\n"
        f"sys::exit(select tick == {reloads} {{ true => 0, false => never() }});\n"
        "(tick, m::v)\n"
    )


def count_builds(tmpdir: str, name: str, source: str) -> int:
    gx = os.path.join(tmpdir, f"{name}.gx")
    log = os.path.join(tmpdir, f"{name}.log")
    with open(gx, "w") as fp:
        fp.write(source)
    env = os.environ.copy()
    env["GRAPHIX_DBG_KERNELS"] = "1"
    with open(log, "w") as errf:
        res = subprocess.run(
            [BIN, "--no-cache", gx],
            stdout=subprocess.DEVNULL,
            stderr=errf,
            env=env,
            timeout=60,
        )
    if res.returncode != 0:
        raise RuntimeError(f"{name} exited with {res.returncode}")
    builds = 0
    with open(log) as errf:
        for line in errf:
            if line.startswith("KERNEL BUILT "):
                builds += 1
    return builds


def measure_peak_rss(tmpdir: str, name: str, source: str, extra_args=()) -> int:
    gx = os.path.join(tmpdir, f"{name}.gx")
    log = os.path.join(tmpdir, f"{name}.log")
    with open(gx, "w") as fp:
        fp.write(source)
    peak = 0
    with open(log, "w") as errf:
        p = subprocess.Popen(
            [BIN, "--no-cache", *extra_args, gx],
            stdout=subprocess.DEVNULL,
            stderr=errf,
        )
        t0 = time.monotonic()
        while p.poll() is None:
            try:
                with open(f"/proc/{p.pid}/status") as sf:
                    for line in sf:
                        if line.startswith("VmHWM:"):
                            peak = max(peak, int(line.split()[1]))
                            break
            except OSError:
                pass
            if time.monotonic() - t0 > 60:
                p.kill()
                raise RuntimeError(f"{name} timed out")
            time.sleep(0.02)
        rc = p.wait()
    if rc != 0:
        raise RuntimeError(f"{name} exited with {rc}")
    return peak


def main() -> int:
    with tempfile.TemporaryDirectory(prefix="f-jit-leak-") as tmpdir:
        reloads = 20
        b_qop_ctrl = count_builds(tmpdir, "b_qop_ctrl", prog_qop(reloads, False, 4))
        b_qop_leak = count_builds(tmpdir, "b_qop_leak", prog_qop(reloads, True, 4))
        b_abs_leak = count_builds(tmpdir, "b_abs_leak", prog_abstract(reloads))
        b_s64_ctrl = count_builds(tmpdir, "b_s64_ctrl", prog_scoped(reloads, 64))
        b_s65_leak = count_builds(tmpdir, "b_s65_leak", prog_scoped(reloads, 65))

        print(f"Kernel builds across {reloads} reloads:")
        print(f"  qop persistent catch (control): {b_qop_ctrl}")
        print(f"  qop local catch      (leaked) : {b_qop_leak}")
        print(f"  retired AbstractId   (leaked) : {b_abs_leak}")
        print(f"  64 region captures   (control): {b_s64_ctrl}")
        print(f"  65 region captures   (leaked) : {b_s65_leak}")

        rss_ctrl_100 = measure_peak_rss(tmpdir, "ctrl100", prog_qop(100, False, 40))
        rss_ctrl_600 = measure_peak_rss(tmpdir, "ctrl600", prog_qop(600, False, 40))
        rss_nf_100 = measure_peak_rss(tmpdir, "nf100", prog_qop(100, True, 40), ("--no-fusion",))
        rss_nf_600 = measure_peak_rss(tmpdir, "nf600", prog_qop(600, True, 40), ("--no-fusion",))
        rss_leak_100 = measure_peak_rss(tmpdir, "leak100", prog_qop(100, True, 40))
        rss_leak_600 = measure_peak_rss(tmpdir, "leak600", prog_qop(600, True, 40))

        d_ctrl = rss_ctrl_600 - rss_ctrl_100
        d_nf = rss_nf_600 - rss_nf_100
        d_leak = rss_leak_600 - rss_leak_100
        print("Peak RSS growth across 500 reloads (100 -> 600):")
        print(f"  JIT persistent catch : {rss_ctrl_100} KB -> {rss_ctrl_600} KB (delta {d_ctrl:+d} KB)")
        print(f"  --no-fusion local    : {rss_nf_100} KB -> {rss_nf_600} KB (delta {d_nf:+d} KB)")
        print(f"  JIT local catch      : {rss_leak_100} KB -> {rss_leak_600} KB (delta {d_leak:+d} KB)")

        leaked = (
            b_qop_ctrl == 1
            and b_qop_leak == reloads + 1
            and b_abs_leak == reloads + 1
            and b_s64_ctrl == 1
            and b_s65_leak == reloads + 1
            and d_leak > d_ctrl + 4096
        )
        if leaked:
            print("LEAK CONFIRMED")
            return 1
        return 0


if __name__ == "__main__":
    sys.exit(main())
