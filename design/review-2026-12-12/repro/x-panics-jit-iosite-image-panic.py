#!/usr/bin/env python3
# Title: Unvalidated KernelConst::IoSite in cached fused image panics graphix-runtime on cycle 0
# Command: python3 design/review-2026-12-12/repro/x-panics-jit-iosite-image-panic.py
# Expected: Corrupt cached program image is rejected at decode (InvalidFormat) and shell compiles cold, printing "hi 1\n2"
# Observed: thread 'graphix-runtime' panicked at graphix-compiler/src/fusion/kernel.rs:614:25:
#           internal error: entered unreachable code: core_XXXXXXX is not an Effect::Io builtin (rc=1)

import os
import struct
import subprocess
import tempfile
import zlib

BIN = os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix")


def main() -> None:
    with tempfile.TemporaryDirectory() as tmp:
        cache = os.path.join(tmp, "cache")
        os.makedirs(cache, mode=0o700, exist_ok=True)
        os.chmod(cache, 0o700)
        gx = os.path.join(tmp, "prog.gx")
        with open(gx, "w") as f:
            f.write(
                "use sys;\n"
                'let f = |x: i64| { println("hi [x]"); x + 1 };\n'
                "let r = f(1);\n"
                "sys::exit(sys::time::after_idle(duration:100.ms, 0));\n"
                "r\n"
            )
        env = dict(os.environ, XDG_CACHE_HOME=cache)
        cold = subprocess.run(
            ["timeout", "-s", "KILL", "15", BIN, gx],
            env=env,
            capture_output=True,
            text=True,
        )
        assert cold.returncode == 0, f"cold run failed: {cold.stderr}"

        mutated = False
        for root, _, files in os.walk(cache):
            for fn in files:
                p = os.path.join(root, fn)
                with open(p, "rb") as f:
                    data = f.read()
                if not data.startswith(b"GXDEPS\x00\x01"):
                    continue
                deps_len = struct.unpack("<Q", data[8:16])[0]
                img_off = ((16 + deps_len + 63) // 64) * 64
                img = bytearray(data[img_off:])

                # Overwrite builtin name in KernelConst::IoSite (tag 10 = 0x0a) with same-length unknown name.
                needle = b"\x0a\x0ccore_println"
                idx = img.rfind(needle)
                assert idx != -1, "could not locate KernelConst::IoSite in program image"
                img[idx + 2 : idx + 14] = b"core_XXXXXXX"

                crc = zlib.crc32(img[9:]) & 0xFFFFFFFF
                img[5:9] = struct.pack(">I", crc)
                with open(p, "wb") as f:
                    f.write(data[:img_off] + bytes(img))
                os.chmod(p, 0o600)
                mutated = True

        assert mutated, "program image not found"
        warm = subprocess.run(
            ["timeout", "-s", "KILL", "15", BIN, gx],
            env=env,
            capture_output=True,
            text=True,
        )
        print(f"warm_rc={warm.returncode}")
        if warm.stdout:
            print("STDOUT:", warm.stdout, end="")
        if warm.stderr:
            print("STDERR:", warm.stderr, end="")


if __name__ == "__main__":
    main()
