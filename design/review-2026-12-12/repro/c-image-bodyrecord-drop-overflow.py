#!/usr/bin/env python3
"""
Title: Recursive Drop of decoded BodyRecord chain aborts process with stack overflow

Command:
    python3 design/review-2026-12-12/repro/c-image-bodyrecord-drop-overflow.py

Expected:
    A corrupted registration image (~2.9 MB) containing a deeply nested
    `BodyRecord::callees` chain is rejected cleanly and `graphix` falls back to
    a cold start, printing `1` and exiting 0.

Observed:
    `record_decode` (`graphix-compiler/src/fusion/emit/record.rs`) guards
    recursive decoding with `stack::ensure_sufficient` and enforces no depth
    cap, so a 150,000-deep `BodyRecord` chain decodes without overflowing.
    `BodyRecord` has no custom iterative `Drop` (unlike `DynNode` / `Node`).
    When `decode_registration` fails after decoding the `FusedKernel` node and
    drops `ImageDecoder::objects` in ordinal order `0..N-1` (callees-first),
    dropping the final entry recursively drops all 150,000 `Arc<BodyRecord>`
    nodes on the native stack, aborting the process with:
        thread 'graphix-runtime' has overflowed its stack
        fatal runtime error: stack overflow, aborting (exit -6 / SIGABRT).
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
let _ = sys::exit(sys::time::after_idle(duration:50.ms, 0));
1
"""


def enc_varint(v: int) -> bytes:
    out = bytearray()
    while True:
        b = v & 0x7F
        v >>= 7
        if v:
            out.append(b | 0x80)
        else:
            out.append(b)
            return bytes(out)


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


def build_image(hdr_prefix: bytes, depth: int) -> bytes:
    buf = bytearray(hdr_prefix)
    offsets_at = len(buf)
    buf += b"\x00" * 24

    # Empty Env (15 zero bytes) + empty Tables (9 zero bytes)
    buf += b"\x00" * 24
    # 1 root node: ExprId(0), NodeTag::Fused (59)
    buf += enc_varint(1)
    buf += enc_varint(0)
    buf += bytes([59])
    buf += b"\x00" + enc_varint(depth + 2)  # spec = NOP Expr
    buf += b"\x00" + enc_varint(depth + 1)  # typ = Type::Bottom
    buf += b"\x00"                           # facts = empty
    buf += b"\x00"                           # feeders = []
    buf += b"\x00"                           # fork = None
    buf += b"\x00\x00\x00\x00\x00"           # state_words, capture_slots, anchors, self_blocks, meets_abstract
    buf += b"\x00" + enc_varint(depth - 1)   # wrapper = BodyRecord[depth - 1]
    buf += b"\x00"                           # static_holds = []
    # Invalid scope tag so decode_registration fails immediately after decoding
    # the FusedKernel and drops ImageDecoder::objects in ordinal order 0..N-1.
    buf += b"\xff"

    heap_at = len(buf)
    objs: list[tuple[int, int]] = []
    kref = b"\x00" + enc_varint(depth)
    for k in range(depth):
        callees = b"\x00" if k == 0 else (b"\x01\x00" + enc_varint(k - 1))
        # DEF(1), tag::WRAPPER(2), label="", bytes=[0xc3], align=1, relocs=0, callees, kernel
        ob = b"\x01\x02\x00\x01\xc3\x01\x00" + callees + kref
        at = len(buf)
        buf += ob
        objs.append((at, len(ob)))

    # Ordinal depth: trivial KernelSig
    ksig = b"\x01\x00\x00" + b"\x00" + enc_varint(depth + 1) + b"\x00\x00\x00\x00"
    at = len(buf)
    buf += ksig
    objs.append((at, len(ksig)))

    # Ordinal depth+1: Type::Bottom
    tbot = b"\x01\x00"
    at = len(buf)
    buf += tbot
    objs.append((at, len(tbot)))

    # Ordinal depth+2: NOP Expr
    enop = b"\x01\x01"
    at = len(buf)
    buf += enop
    objs.append((at, len(enop)))

    table_at = len(buf)
    buf += enc_varint(0)  # n_instances = 0
    buf += enc_varint(len(objs))
    for at, ln in objs:
        buf += enc_varint(at)
        buf += enc_varint(ln)

    counts_at = len(buf)
    empty = enc_varint((1 << 64) - 1) + enc_varint(0)
    one_expr = enc_varint(0) + enc_varint(1)  # reserved ExprId 0
    buf += empty * 6 + one_expr + empty + empty * 2

    struct.pack_into(">QQQ", buf, offsets_at, heap_at, table_at, counts_at)
    crc = zlib.crc32(buf[9:]) & 0xFFFFFFFF
    struct.pack_into(">I", buf, 5, crc)
    return bytes(buf)


def main() -> int:
    tmp = tempfile.mkdtemp(prefix="gx-bodydrop-")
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

        r0 = subprocess.run(
            ["timeout", "-s", "KILL", "20", GRAPHIX, gx],
            env=env,
            capture_output=True,
            text=True,
        )
        if r0.returncode != 0:
            print(f"setup failed: rc={r0.returncode} err={r0.stderr}", file=sys.stderr)
            return 2

        reg_img = None
        for p in glob.glob(os.path.join(cache, "**", "*.img"), recursive=True):
            if open(p, "rb").read(4) == b"GXIM":
                reg_img = p
            else:
                os.remove(p)
        assert reg_img is not None

        orig = open(reg_img, "rb").read()
        pos = 9
        isa_len, pos = dec_varint(orig, pos)
        pos += isa_len + 8
        hdr_prefix = orig[:pos]

        # Control: small depth rejects cleanly and falls back to cold start.
        with open(reg_img, "wb") as f:
            f.write(build_image(hdr_prefix, 100))
        r_ctrl = subprocess.run(
            ["timeout", "-s", "KILL", "15", GRAPHIX, gx],
            env=env,
            capture_output=True,
            text=True,
        )
        print(f"control (depth=100): rc={r_ctrl.returncode} out={r_ctrl.stdout.strip()!r}")
        assert r_ctrl.returncode == 0 and r_ctrl.stdout.strip() == "1"

        # Repro: depth=150000 decodes via stack::ensure_sufficient then aborts in Drop.
        for p in glob.glob(os.path.join(cache, "**", "*.img"), recursive=True):
            if p != reg_img:
                os.remove(p)
        img = build_image(hdr_prefix, 150000)
        with open(reg_img, "wb") as f:
            f.write(img)
        r_bad = subprocess.run(
            ["timeout", "-s", "KILL", "15", GRAPHIX, gx],
            env=env,
            capture_output=True,
            text=True,
        )
        print(f"repro (depth=150000, {len(img)//1024} KB): rc={r_bad.returncode} err={r_bad.stderr.strip()!r}")

        if r_bad.returncode in (-6, 134) and "overflowed its stack" in r_bad.stderr:
            print("BUG REPRODUCED: recursive BodyRecord Drop aborted process with stack overflow")
            return 0
        print("UNEXPECTED: did not overflow stack (bug may be fixed)")
        return 1
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
