#!/usr/bin/env python3
"""
Title: CallSite::materialize self-deadlocks when install_restored fails

Command:
    python3 design/review-2026-12-12/repro/c-image-materialize-deadlock.py

Expected:
    When installing a restored deferred instance's JIT kernels fails (e.g. due
    to a corrupt relocation in a cached program image or JIT arena OOM),
    CallSite::materialize deletes the decoded GXLambda, logs a warning, and
    falls back to resolving the call site afresh, printing `12` and exiting 0.

Observed:
    CallSite::materialize holds `dec = shared.lock()` (a non-reentrant
    parking_lot::Mutex<ImageDecoder>) across `ctx.fusion.install_restored()`
    and its error-path `Apply::delete(&mut g, ctx)`, after `DecodeImage::with`
    has already cleared the thread-local decoder. `Node::delete` calls
    `self.0.spec().id` on every node in the body (`Block`, `Bind`, `Lambda`,
    `Module` all store `image::LazySpec`, whose `Deref` calls
    `decode_lazy_with` -> `decoder.lock()`; `Lambda::delete` also calls
    `def.shared.get()` -> `decoder.lock()`), permanently self-deadlocking the
    runtime thread until killed by timeout (exit -9 / 137) with no fallback
    warning or output.
"""

import glob
import os
import shutil
import struct
import subprocess
import sys
import tempfile
import zlib

BIN_DIR = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
GRAPHIX = os.path.join(BIN_DIR, "graphix")

PROGRAM = """\
let outer = |x: i64| {
    let v = #[native] (x + 1) * 2;
    let _ = sys::time::now(x);
    v
};
let r = outer(5);
let _ = sys::exit(sys::time::after_idle(duration:100.ms, 0));
r
"""

# Reloc::Abs8 to `graphix_record_jit_invocation` inside outer's deferred wrapper.
RELOC_MARKER = b"\x00\x00\x00\x19\x01\x00\x1dgraphix_record_jit_invocation"


def dec_varint(buf: bytes, pos: int) -> tuple[int, int]:
    v = 0
    shift = 0
    while True:
        b = buf[pos]
        pos += 1
        v |= (b & 0x7F) << shift
        if not (b & 0x80):
            return v, pos
        shift += 7


def reseal(raw: bytearray, gxim_off: int) -> None:
    crc = zlib.crc32(raw[gxim_off + 9 :]) & 0xFFFFFFFF
    struct.pack_into(">I", raw, gxim_off + 5, crc)


def run_graphix(args: list[str], env: dict[str, str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(
        ["timeout", "-s", "KILL", str(timeout_s), GRAPHIX, *args],
        env=env,
        capture_output=True,
        text=True,
    )


def main() -> int:
    tmp = tempfile.mkdtemp(prefix="gx-mat-deadlock-")
    try:
        cache = os.path.join(tmp, "cache")
        os.makedirs(cache, mode=0o700)
        os.chmod(cache, 0o700)
        gx = os.path.join(tmp, "prog.gx")
        with open(gx, "w") as f:
            f.write(PROGRAM)

        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = cache
        env["RUST_LOG"] = "warn"

        # 1. Warm the cache so `outer(5)` is stored as a deferred heap instance.
        r = run_graphix(["--warm", gx], env, 30)
        if r.returncode != 0:
            print(f"warm failed: rc={r.returncode} stderr={r.stderr}", file=sys.stderr)
            return 2

        # Baseline: unpatched warm run prints 12 and exits 0.
        base = run_graphix([gx], env, 5)
        if base.returncode != 0 or base.stdout.strip() != "12":
            print(f"baseline failed: rc={base.returncode} out={base.stdout!r} err={base.stderr!r}")
            return 2
        print(f"baseline warm: rc={base.returncode} out={base.stdout.strip()!r}")

        imgs = sorted(glob.glob(os.path.join(cache, "**", "*.img"), recursive=True), key=os.path.getsize)
        prog_img = imgs[-1]
        orig = open(prog_img, "rb").read()
        gxim_off = orig.find(b"GXIM")
        assert gxim_off >= 0, "GXIM header not found"

        # Locate heap_at to run a control where GXLambda::image_decode fails before install_restored.
        pos = gxim_off + 9
        isa_len, pos = dec_varint(orig, pos)
        pos += isa_len + 8
        heap_at = struct.unpack_from(">Q", orig, pos)[0]

        # 2. Control: corrupt heap decode -> fails before install_restored, falls back cleanly.
        ctrl = bytearray(orig)
        ctrl[gxim_off + heap_at] ^= 0xFF
        reseal(ctrl, gxim_off)
        with open(prog_img, "wb") as f:
            f.write(ctrl)
        r_ctrl = run_graphix([gx], env, 5)
        print(f"control (decode error): rc={r_ctrl.returncode} out={r_ctrl.stdout.strip()!r} err={r_ctrl.stderr.strip()!r}")
        assert r_ctrl.returncode == 0 and r_ctrl.stdout.strip() == "12"

        # 3. Repro: corrupt deferred wrapper relocation (Abs8 -> Abs4) so
        #    GXLambda::image_decode succeeds, install_restored() returns Err,
        #    and Apply::delete(&mut g, ctx) self-deadlocks on `shared.lock()`.
        bad = bytearray(orig)
        idx = bad.find(RELOC_MARKER, gxim_off)
        assert idx >= 0, "expected wrapper relocation marker not found"
        bad[idx + 4] = 0x00  # Reloc::Abs8 (1) -> Reloc::Abs4 (0)
        reseal(bad, gxim_off)
        with open(prog_img, "wb") as f:
            f.write(bad)
        r_bad = run_graphix([gx], env, 3)
        print(f"repro (install_restored error): rc={r_bad.returncode} out={r_bad.stdout!r} err={r_bad.stderr!r}")

        if r_bad.returncode in (-9, 137) and r_bad.stdout == "":
            print("BUG REPRODUCED: runtime thread self-deadlocked during CallSite::materialize")
            return 0
        print("UNEXPECTED: did not deadlock (bug may be fixed)")
        return 1
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
