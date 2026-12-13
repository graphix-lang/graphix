#!/usr/bin/env python3
# Title: Derived StructurePattern::Pack has no depth cap or stack guard, causing SIGABRT stack overflow inside Expr::syntax_decode
# Command: python3 design/review-2026-12-12/repro/t-expr-core-pattern-decode-stack-overflow.py
# Expected: Crafted image with 60,000 nested StructurePattern::Or wrappers (120 KB) is rejected with InvalidFormat and compiles cold, printing 1 (rc=0)
# Observed: graphix aborts with "fatal runtime error: stack overflow, aborting" (rc=-6)

import glob
import os
import struct
import subprocess
import sys
import tempfile
import zlib

BIN = os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix")
DEPTH = 60_000


def decode_varint(buf, pos):
    v = 0
    shift = 0
    while True:
        b = buf[pos]
        pos += 1
        v |= (b & 0x7F) << shift
        if not (b & 0x80):
            return v, pos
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


with tempfile.TemporaryDirectory() as work:
    cache = os.path.join(work, "cache")
    os.makedirs(cache, mode=0o700)
    prog = os.path.join(work, "p.gx")
    with open(prog, "w") as f:
        f.write("let k = 1;\nlet r = select k { mypat => mypat };\nsys::exit(sys::time::after_idle(duration:50.ms, 0));\nr\n")

    env = os.environ.copy()
    env["XDG_CACHE_HOME"] = cache

    r1 = subprocess.run(["timeout", "-s", "KILL", "15", BIN, "--no-fusion", prog], env=env, capture_output=True, text=True)
    assert r1.returncode == 0, r1.stderr

    imgs = sorted(glob.glob(os.path.join(cache, "graphix/registration/*/*.img")))
    prog_img = [p for p in imgs if open(p, "rb").read().find(b"GXIM") > 0][0]
    data = bytearray(open(prog_img, "rb").read())
    gxim = data.find(b"GXIM")
    reg = bytearray(data[gxim:])

    pos = 9
    isa_len, pos = decode_varint(reg, pos)
    pos += isa_len + 8
    heap_at, table_at, counts_at = struct.unpack(">QQQ", reg[pos : pos + 24])

    tpos = table_at
    n_inst, tpos = decode_varint(reg, tpos)
    for _ in range(n_inst):
        _, tpos = decode_varint(reg, tpos)
        _, tpos = decode_varint(reg, tpos)
        rlen, tpos = decode_varint(reg, tpos)
        tpos += rlen
    offsets_start = tpos
    n_off, tpos = decode_varint(reg, tpos)
    offsets = []
    for _ in range(n_off):
        at, tpos = decode_varint(reg, tpos)
        ln, tpos = decode_varint(reg, tpos)
        offsets.append((at, ln))

    needle = b"\x02\x05mypat"
    matches = [(i, at, ln, reg[at : at + ln]) for i, (at, ln) in enumerate(offsets) if at < len(reg) and needle in reg[at : at + ln]]
    assert matches, "Select pattern expr not found"
    target_ord, at, ln, blob = matches[-1]
    pat_start = blob.index(needle)

    # StructurePattern::Or = variant 10 (0x0a), Arc slice len 1 (0x01)
    evil_def = bytes(blob[:pat_start]) + (b"\x0a\x01" * DEPTH) + bytes(blob[pat_start:])
    offsets[target_ord] = (table_at, len(evil_def))

    new_table = bytearray(reg[table_at:offsets_start])
    new_table += encode_varint(len(offsets))
    for o_at, o_ln in offsets:
        new_table += encode_varint(o_at) + encode_varint(o_ln)

    new_reg = bytearray(reg[:table_at]) + evil_def
    new_table_at = len(new_reg)
    new_reg += new_table
    new_counts_at = len(new_reg)
    new_reg += reg[counts_at:]
    new_reg[pos : pos + 24] = struct.pack(">QQQ", heap_at, new_table_at, new_counts_at)
    crc = zlib.crc32(new_reg[9:]) & 0xFFFFFFFF
    new_reg[5:9] = struct.pack(">I", crc)

    with open(prog_img, "wb") as f:
        f.write(data[:gxim] + new_reg)
    os.chmod(prog_img, 0o600)

    r2 = subprocess.run(["timeout", "-s", "KILL", "15", BIN, "--no-fusion", prog], env=env, capture_output=True, text=True)
    print(f"Run 2 rc={r2.returncode} stderr={r2.stderr.strip()}")
    if r2.returncode == -6 and "stack overflow" in r2.stderr:
        print("REPRODUCED: StructurePattern::decode overflowed the stack")
        sys.exit(0)
    print("NOT REPRODUCED")
    sys.exit(1)
