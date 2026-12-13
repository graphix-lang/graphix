#!/usr/bin/env python3
"""
Title: Unbounded recursion in Pat::image_decode aborts graphix-runtime with stack overflow

Command:
    python3 design/review-2026-12-12/repro/t-image-pat-stack-overflow.py

Expected:
    A crafted/corrupt registration image with deeply nested `Pat` frames in a `TVar` cell's
    `Known` is cleanly rejected with `PackError::InvalidFormat` (never aborting the process).

Observed:
    `Pat::image_decode` (reached from `cell_decode` via `Known::image_decode`) recurses with
    `stack::ensure_sufficient` and no depth cap. A ~601 KB crafted image containing 300,000
    nested `Pat::Or` frames decodes into a 300,000-deep `Pat` tree; because `Pat` has no
    stack-guarded `Drop`, dropping it on rollback or teardown aborts the process with SIGABRT:
      `thread 'graphix-runtime' has overflowed its stack`
      `fatal runtime error: stack overflow, aborting`
"""

import glob
import os
import struct
import subprocess
import sys
import tempfile
import zlib

BIN_DIR = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
GRAPHIX = os.path.join(BIN_DIR, "graphix")
DEPTH = 300_000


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


def build_pat_image(header_prefix, offsets_at, depth):
    defs = bytearray()
    offsets = []
    # ord 0: ModPath "/"
    at = len(defs)
    defs += bytes([1, 1]) + b"/"
    offsets.append((at, len(defs) - at))
    # ord 1: Type::TVar -> DEF(1), tag::TVAR(6), REF(0), ord(2)
    at = len(defs)
    defs += bytes([1, 6, 0, 2])
    offsets.append((at, len(defs) - at))
    # ord 2: TVar -> DEF(1), name=""(0), tvar_id=0, cell=REF(0)+ord(3)
    at = len(defs)
    defs += bytes([1, 0, 0, 0, 3])
    offsets.append((at, len(defs) - at))
    # ord 3: Cell with Known containing `depth` nested Pat::Or([Pat::Or([...])])
    at = len(defs)
    cell = bytearray([1, 0, 0, 0, 0, 0, 0, 1])  # DEF, None, [], [], [], facts=0, level=0, solving=true
    cell += bytes([0] * 8)  # feeders, sinks, from, 5 bools
    cell += bytes([1, 5, 1])  # uses len=1, Use::Routed(5), arms len=1
    cell += bytes([7, 1]) * depth  # Pat::Or([Pat::Or([...])])
    cell += bytes([0, 0])  # Pat::Any(None)
    cell += bytes([0, 0, 0, 0, 0])  # guarded=0, at="", let_pattern=None, met=0, left=0
    defs += cell
    offsets.append((at, len(defs) - at))

    body = bytearray([0] * 15)  # empty Env
    body += bytes([0] * 9)  # empty Tables
    body += bytes([0])  # 0 nodes
    body += bytes([0, 0, 2])  # root Scope: lexical=REF 0, dynamic=ROOT
    body += bytes([1, 0, 0, 0, 1, 0, 0xFF])  # ProgramRoot(typ=REF 1) + trailing byte to trigger rollback

    empty_span = encode_varint((1 << 64) - 1) + encode_varint(0)

    def dom(ext):
        res = (encode_varint(0) + encode_varint(ext)) if ext else empty_span
        return res + empty_span

    id_counts = dom(0) + dom(0) + dom(0) + dom(1) + dom(1)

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
        cache = os.path.join(tmp, "cache")
        os.makedirs(cache, mode=0o700)
        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = cache
        subprocess.run([GRAPHIX, "--warm", prog], env=env, check=True, timeout=60)

        reg_path = None
        for p in glob.glob(os.path.join(cache, "graphix", "registration", "*", "*.img")):
            with open(p, "rb") as f:
                hdr = f.read(8)
            if hdr.startswith(b"GXIM"):
                reg_path = p
            else:
                os.remove(p)
        assert reg_path is not None

        orig = open(reg_path, "rb").read()
        pos = 9
        isa_len, pos = decode_varint(orig, pos)
        offsets_at = pos + isa_len + 8
        img = build_pat_image(orig[:offsets_at], offsets_at, DEPTH)
        with open(reg_path, "wb") as f:
            f.write(img)
        os.chmod(reg_path, 0o600)

        r = subprocess.run(
            [GRAPHIX, "--check", prog], env=env, capture_output=True, text=True, timeout=30
        )
        print(f"image={len(img)}B exit={r.returncode} stderr={r.stderr.strip()}")
        if r.returncode < 0 or "stack overflow" in r.stderr:
            print("BUG REPRODUCED: process aborted with stack overflow")
            sys.exit(1)
        print("OK: crafted deep Pat rejected without crashing")
        sys.exit(0)


if __name__ == "__main__":
    main()
