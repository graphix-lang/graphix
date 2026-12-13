#!/usr/bin/env python3
"""
Title: decode_at re-decodes already-populated ordinals across types, causing O(2^N) hang and silent corruption

Command:
    python3 design/review-2026-12-12/repro/t-image-decode-at-type-confusion-exp.py

Expected:
    Every crafted image with cross-type ordinal references (`Type` referencing ordinals already
    populated as `Obj::Path`) is rejected immediately with `PackError::InvalidFormat` in O(N) time.

Observed:
    `shared_decode` misses `built::<Type>(ord)` on `Some(Obj::Path(..))` and falls through to
    `decode_at`, which neither checks `d.objects[ord].is_some()` nor checks trailing bytes in
    `image[at..end]`. `object_decode` then ignores `enter() == Ok(false)` and returns the
    un-cached `Type::App` value. The corrupt image silently succeeds (exit 0, no warning) while
    taking O(2^N) time and memory:
      N=18 (~2.3 KB): ~0.07s
      N=20 (~2.4 KB): ~0.25s
      N=22 (~2.4 KB): ~0.99s
      N=24 (~2.5 KB): ~3.95s  (4x per +2 ordinals; N=30 hangs/OOMs)
"""

import glob
import os
import struct
import subprocess
import sys
import tempfile
import time
import zlib

BIN_DIR = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
GRAPHIX = os.path.join(BIN_DIR, "graphix")


def decode_varint(buf, pos):
    val = 0
    shift = 0
    while True:
        b = buf[pos]
        pos += 1
        val |= (b & 0x7F) << shift
        if not (b & 0x80):
            return val, pos
        shift += 7


def encode_varint(v):
    out = bytearray()
    while True:
        b = v & 0x7F
        v >>= 7
        if v:
            out.append(b | 0x80)
        else:
            out.append(b)
            return bytes(out)


def build_image(header_prefix, offsets_at, n):
    # Ordinals 0..n: polyglot definitions that are BOTH:
    #   - valid ModPath of length 16 (all ASCII bytes < 0x80)
    #   - valid Type::App(REF (i+1), REF (i+1)) followed by 12 ignored padding bytes
    # Ordinal n: polyglot ModPath("") / Type::Bottom (bytes: [DEF, 0])
    # Ordinal n+1: Origin(None, Unspecified, "", 0)
    # Ordinal n+2: real Type::Bottom
    defs = bytearray()
    offsets = []
    for i in range(n):
        at = len(defs)
        defs += bytes([1, 16, 0, i + 1, 0, i + 1]) + b"a" * 12
        offsets.append((at, len(defs) - at))
    at = len(defs)
    defs += bytes([1, 0])
    offsets.append((at, len(defs) - at))
    ord_ori = n + 1
    at = len(defs)
    defs += bytes([1, 0, 3, 0, 0, 0, 0, 0])
    offsets.append((at, len(defs) - at))
    ord_bot = n + 2
    at = len(defs)
    defs += bytes([1, 0])
    offsets.append((at, len(defs) - at))

    # Env: empty lexical (5 zeros), by_id with n+1 Binds populating d.objects[0..=n] as Obj::Path
    env_b = bytearray([0] * 5)
    env_b += encode_varint(n + 1)
    for i in range(n + 1):
        env_b += encode_varint(i << 1)  # key BindId(i)
        env_b += encode_varint(i << 1)  # Bind.id
        env_b += bytes([0]) + encode_varint(ord_bot)  # Bind.typ = Type::Bottom
        env_b += bytes([0])  # Bind.doc = None
        env_b += bytes([0]) + encode_varint(i)  # Bind.scope = REF i -> populates Obj::Path
        env_b += bytes([0])  # Bind.name = ""
        env_b += bytes([0] * 8)  # Bind.pos = (0, 0)
        env_b += bytes([0]) + encode_varint(ord_ori)  # Bind.ori
        env_b += bytes([0])  # Bind.binder = ExprId(0)
    env_b += bytes([0] * 9)  # rest of Env empty

    body = bytearray(env_b)
    body += bytes([0] * 9)  # empty Tables
    body += bytes([0])  # 0 nodes
    body += bytes([0]) + encode_varint(n) + bytes([2])  # root Scope: lexical=REF n, dynamic=ROOT
    # ProgramRoot with typ = REF 0: triggers 2^n un-memoized Type::App decodes over Obj::Path slots
    body += bytes([1, 0, 0, 0, 0, 0])

    empty_span = encode_varint((1 << 64) - 1) + encode_varint(0)

    def dom(ext):
        res = (encode_varint(0) + encode_varint(ext)) if ext else empty_span
        return res + empty_span

    id_counts = dom(n + 1) + dom(0) + dom(0) + dom(1) + dom(0)

    img = bytearray(header_prefix) + b"\x00" * 24 + body
    heap_at = len(img)
    defs_base = len(img)
    img += defs
    table_at = len(img)
    img += encode_varint(0) + encode_varint(len(offsets))
    for at, ln in offsets:
        img += encode_varint(defs_base + at) + encode_varint(ln)
    counts_at = len(img)
    img += id_counts
    img[offsets_at : offsets_at + 24] = struct.pack(">QQQ", heap_at, table_at, counts_at)
    img[5:9] = struct.pack(">I", zlib.crc32(img[9:]) & 0xFFFFFFFF)
    return bytes(img)


def main():
    with tempfile.TemporaryDirectory() as tmp:
        prog = os.path.join(tmp, "p.gx")
        with open(prog, "w") as f:
            f.write("1 + 2\n")
        base_cache = os.path.join(tmp, "base_cache")
        os.makedirs(base_cache, mode=0o700)
        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = base_cache
        subprocess.run([GRAPHIX, "--warm", prog], env=env, check=True, timeout=60)

        reg_src = None
        for p in glob.glob(os.path.join(base_cache, "graphix", "registration", "*", "*.img")):
            with open(p, "rb") as f:
                if f.read(4) == b"GXIM":
                    reg_src = p
                    break
        assert reg_src is not None
        orig = open(reg_src, "rb").read()
        pos = 9
        isa_len, pos = decode_varint(orig, pos)
        offsets_at = pos + isa_len + 8
        header_prefix = orig[:offsets_at]
        rel_reg = os.path.relpath(reg_src, base_cache)

        times = {}
        for n in (18, 20, 22, 24):
            cdir = os.path.join(tmp, f"cache_{n}")
            target = os.path.join(cdir, rel_reg)
            os.makedirs(os.path.dirname(target), mode=0o700)
            os.chmod(cdir, 0o700)
            for d in (
                os.path.join(cdir, "graphix"),
                os.path.join(cdir, "graphix", "registration"),
                os.path.dirname(target),
            ):
                os.chmod(d, 0o700)
            img = build_image(header_prefix, offsets_at, n)
            with open(target, "wb") as f:
                f.write(img)
            os.chmod(target, 0o600)

            env_n = os.environ.copy()
            env_n["XDG_CACHE_HOME"] = cdir
            env_n["RUST_LOG"] = "warn"
            t0 = time.monotonic()
            r = subprocess.run(
                [GRAPHIX, "--check", prog],
                env=env_n,
                capture_output=True,
                text=True,
                timeout=30,
            )
            dt = time.monotonic() - t0
            times[n] = dt
            print(
                f"N={n:2d} img={len(img):4d}B exit={r.returncode} "
                f"time={dt:.3f}s warn={'YES' if r.stderr.strip() else 'NONE'}"
            )
            if r.stderr.strip():
                print("  stderr:", r.stderr.strip())
                sys.exit(0)  # fixed: image was rejected

        ratio = times[24] / max(times[22], 1e-6)
        print(f"Observed silent acceptance + exponential growth: t(24)/t(22) = {ratio:.2f}x")
        assert ratio > 3.0, f"expected ~4x growth, got {ratio:.2f}x"
        sys.exit(1)


if __name__ == "__main__":
    main()
