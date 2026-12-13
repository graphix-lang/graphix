#!/usr/bin/env python3
# Title: ti-34: decode_at has no depth cap on REF chains, causing fatal Drop stack overflow (SIGABRT)
# Command: python3 design/review-2026-12-12/repro/x-xcr-image-ti34-ref-chain-drop-overflow.py
# Expected: Corrupt image with a 300,000-deep BodyRecord REF chain is rejected cleanly with InvalidFormat and compiles cold, printing "1806" (rc=0)
# Observed: decode_at decodes the entire chain via stack::ensure_sufficient; rollback drops the reverse-ordered Arc<BodyRecord> chain recursively and aborts with "fatal runtime error: stack overflow, aborting" (rc=-6)

import glob
import os
import struct
import subprocess
import sys
import tempfile
import zlib

BIN = os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix")
DEPTH = 300_000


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


def rebuild(im, h, new_prefix, new_objs):
    new_table_at = len(new_prefix)
    table = bytearray()
    table += enc_varint(len(h["insts"]))
    for id_w, at, rbytes in h["insts"]:
        table += enc_varint(id_w) + enc_varint(at) + enc_varint(len(rbytes)) + rbytes
    table += enc_varint(len(new_objs))
    for at, ln in new_objs:
        table += enc_varint(at) + enc_varint(ln)
    new_counts_at = new_table_at + len(table)
    out = bytearray(new_prefix) + table + im[h["counts_at"] :]
    struct.pack_into(">QQQ", out, h["body_at"] - 24, h["heap_at"], new_table_at, new_counts_at)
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
                "let f = |x: i64| (x + 1) * (x + 2);\n"
                "let a = 41;\n"
                "let r = f(a);\n"
                "sys::exit(sys::time::after_idle(duration:100.ms, 0));\n"
                "r\n"
            )
        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = cache
        env["RUST_LOG"] = "warn"
        r0 = subprocess.run(["timeout", "-s", "KILL", "30", BIN, gx], env=env, capture_output=True, text=True)
        assert r0.returncode == 0 and r0.stdout.strip() == "1806"

        progs = [
            p for p in sorted(glob.glob(os.path.join(cache, "graphix/registration/*/*.img")))
            if open(p, "rb").read(8) == b"GXDEPS\0\x01"
        ]
        assert len(progs) == 1
        img_path = progs[0]
        head, im = split_deps(open(img_path, "rb").read())
        h = parse_full(im)

        wrapper_ord = kernel_ord = sig_ord = None
        for ord_idx in range(max(0, len(h["objs"]) - 50), len(h["objs"])):
            at, ln = h["objs"][ord_idx]
            blob = im[at : at + ln]
            if b"_wrap" in blob[:50]:
                wrapper_ord = ord_idx
            elif b"region_ExprId(" in blob[:45] and blob[1] == 0:
                kernel_ord = ord_idx
            elif b"region_ExprId(" in blob[:45]:
                sig_ord = ord_idx
        assert None not in (wrapper_ord, kernel_ord, sig_ord)

        w_at, w_ln = h["objs"][wrapper_ord]
        w_orig = im[w_at : w_at + w_ln]
        sig_ref = b"\x00" + enc_varint(sig_ord)
        kernel_ref = b"\x00" + enc_varint(kernel_ord)
        callees_end = len(w_orig) - len(sig_ref)
        assert w_orig[callees_end - len(kernel_ref) : callees_end] == kernel_ref
        callees_start = callees_end - len(kernel_ref) - 1

        # Build a reverse-ordered DEPTH-deep BodyRecord REF chain so ImageDecoder::drop
        # releases lower ordinals first, leaving refcount 1 on every link when the head drops.
        prefix = bytearray(im[: h["table_at"]])
        new_objs = list(h["objs"])
        base_ord = len(new_objs)
        rec_head = b"\x01\x01\x01t\x01\xc3\x01\x00"
        for i in range(DEPTH):
            at = len(prefix)
            callees = b"\x01\x00" + enc_varint(base_ord + i - 1) if i > 0 else b"\x00"
            blob = rec_head + callees + sig_ref
            prefix.extend(blob)
            new_objs.append((at, len(blob)))

        # Mark wrapper kind_tag=1 (THUNK) so WrappedKernel::image_decode rejects after decode,
        # forcing immediate rollback Drop of the 300,000-deep chain.
        new_w = b"\x01\x01" + w_orig[2:callees_start] + b"\x01\x00" + enc_varint(base_ord + DEPTH - 1) + sig_ref
        new_objs[wrapper_ord] = (len(prefix), len(new_w))
        prefix.extend(new_w)
        with open(img_path, "wb") as f:
            f.write(head + rebuild(im, h, bytes(prefix), new_objs))

        r1 = subprocess.run(["timeout", "-s", "KILL", "30", BIN, gx], env=env, capture_output=True, text=True)
        print(f"rc={r1.returncode} stdout={r1.stdout.strip()!r} stderr={r1.stderr.strip()!r}")
        if r1.returncode != 0:
            sys.exit(1)


if __name__ == "__main__":
    main()
