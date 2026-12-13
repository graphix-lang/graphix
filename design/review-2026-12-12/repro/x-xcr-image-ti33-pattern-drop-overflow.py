#!/usr/bin/env python3
# Title: ti-33: StructPatternNode::decode has no nesting depth cap, causing fatal Drop stack overflow (SIGABRT)
# Command: python3 design/review-2026-12-12/repro/x-xcr-image-ti33-pattern-drop-overflow.py
# Expected: Corrupt image with 400,000 nested StructPatternNode::Or layers (800 KB) is rejected with InvalidFormat and compiles cold, printing '"SENTINEL_PAT_XYZ"' (rc=0)
# Observed: StructPatternNode::decode decodes all 400,000 layers via ensure_sufficient; dropping the pattern overflows the runtime stack and aborts with "fatal runtime error: stack overflow, aborting" (rc=-6)

import glob
import os
import struct
import subprocess
import sys
import tempfile
import zlib

BIN = os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix")
DEPTH = 400_000


def varint(b, i):
    v = 0
    for k in range(10):
        byte = b[i + k]
        v |= (byte & 0x7F) << (7 * k)
        if byte <= 0x7F:
            return v, i + k + 1
    raise ValueError("bad varint")


def enc_varint(v):
    out = bytearray()
    while True:
        if v < 0x80:
            out.append(v)
            break
        out.append((v & 0x7F) | 0x80)
        v >>= 7
    return bytes(out)


def split_deps(data):
    assert data[:8] == b"GXDEPS\0\x01"
    ln = struct.unpack_from("<Q", data, 8)[0]
    start = ((16 + ln) + 63) // 64 * 64
    return data[:start], data[start:]


def parse_full(im):
    assert im[:4] == b"GXIM"
    n, i = varint(im, 9)
    i += n + 8
    heap_at, table_at, counts_at = struct.unpack_from(">QQQ", im, i)
    body_at = i + 24
    pos = table_at
    n_inst, pos = varint(im, pos)
    insts = []
    for _ in range(n_inst):
        id_w, pos = varint(im, pos)
        at, pos = varint(im, pos)
        rlen, pos = varint(im, pos)
        insts.append((id_w, at, im[pos : pos + rlen]))
        pos += rlen
    n_obj, pos = varint(im, pos)
    objs = []
    for _ in range(n_obj):
        at, pos = varint(im, pos)
        ln, pos = varint(im, pos)
        objs.append((at, ln))
    assert pos == counts_at
    return dict(body_at=body_at, heap_at=heap_at, table_at=table_at, counts_at=counts_at, insts=insts, objs=objs)


def splice(im, start, end, repl):
    h = parse_full(im)
    delta = len(repl) - (end - start)
    assert end <= h["table_at"]
    new_prefix = im[:start] + repl + im[end : h["table_at"]]
    new_heap_at = h["heap_at"] + (delta if start < h["heap_at"] else 0)
    new_insts = [(w, a + (delta if a >= end else 0), rb) for w, a, rb in h["insts"]]
    new_objs = [
        (a + (delta if a >= end else 0), l + (delta if a <= start and end <= a + l else 0))
        for a, l in h["objs"]
    ]
    new_table_at = len(new_prefix)
    table = bytearray()
    table += enc_varint(len(new_insts))
    for w, a, rb in new_insts:
        table += enc_varint(w) + enc_varint(a) + enc_varint(len(rb)) + rb
    table += enc_varint(len(new_objs))
    for a, l in new_objs:
        table += enc_varint(a) + enc_varint(l)
    out = bytearray(new_prefix) + table + im[h["counts_at"] :]
    struct.pack_into(">QQQ", out, h["body_at"] - 24, new_heap_at, new_table_at, new_table_at + len(table))
    struct.pack_into(">I", out, 5, zlib.crc32(bytes(out[9:])) & 0xFFFFFFFF)
    return bytes(out)


def main():
    with tempfile.TemporaryDirectory() as tmp:
        cache = os.path.join(tmp, "cache")
        os.makedirs(cache, mode=0o700)
        os.chmod(cache, 0o700)
        gx = os.path.join(tmp, "prog.gx")
        with open(gx, "w") as f:
            f.write(
                'let s = "SENTINEL_PAT_XYZ";\n'
                "sys::exit(sys::time::after_idle(duration:100.ms, 0));\n"
                "s\n"
            )
        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = cache
        env["RUST_LOG"] = "warn"
        r0 = subprocess.run(["timeout", "-s", "KILL", "30", BIN, gx], env=env, capture_output=True, text=True)
        assert r0.returncode == 0

        progs = [
            p for p in sorted(glob.glob(os.path.join(cache, "graphix/registration/*/*.img")))
            if open(p, "rb").read(8) == b"GXDEPS\0\x01"
        ]
        assert len(progs) == 1
        img_path = progs[0]
        head, im = split_deps(open(img_path, "rb").read())
        h = parse_full(im)

        idx = im.find(b"SENTINEL_PAT_XYZ", h["body_at"], h["heap_at"])
        assert idx != -1
        pat_start = idx - 10
        assert im[pat_start] == 2  # StructPatternNode::Bind

        # Corrupt the Constant UTF-8 payload right after the pattern so Bind::image_decode fails
        # and immediately drops the 400,000-deep StructPatternNode::Or chain.
        im_bad = bytearray(im)
        im_bad[idx] = 0xFF
        im_bad[idx + 1] = 0xFE
        im2 = splice(bytes(im_bad), pat_start, pat_start, b"\x09\x01" * DEPTH)
        with open(img_path, "wb") as f:
            f.write(head + im2)

        r1 = subprocess.run(["timeout", "-s", "KILL", "30", BIN, gx], env=env, capture_output=True, text=True)
        print(f"rc={r1.returncode} stdout={r1.stdout.strip()!r} stderr={r1.stderr.strip()!r}")
        if r1.returncode != 0:
            sys.exit(1)


if __name__ == "__main__":
    main()
