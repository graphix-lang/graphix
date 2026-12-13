#!/usr/bin/env python3
# Title: ti-14: BuiltIn::image_decode misses arity check in 6 graphix-package-sys decoders, panicking OOB on cycle 0
# Command: python3 design/review-2026-12-12/repro/x-xcr-image-ti14-sys-builtin-arity.py
# Expected: Corrupt CallSite with 0 arg_refs and 0-arg FnType for CreateWatcher / ReadOne / IoLines is rejected at decode (InvalidFormat) and compiles cold (rc=0)
# Observed: Decode succeeds and graphix-runtime panics on cycle 0 with "index out of bounds: the len is 0 but the index is 0" (rc=1)

import glob
import os
import struct
import subprocess
import sys
import tempfile
import zlib

BIN = os.path.join(os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin"), "graphix")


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


def find_builtin_fntype_ref(im, name_bytes):
    needle = enc_varint(len(name_bytes)) + name_bytes
    hits = []
    pos = 0
    while True:
        idx = im.find(needle, pos)
        if idx == -1:
            break
        for back in range(2, 7):
            s = idx - back
            if s >= 0 and im[s] == 0:
                try:
                    ord_val, end_pos = varint(im, s + 1)
                    if end_pos == idx:
                        hits.append((s, idx, ord_val))
                        break
                except Exception:
                    pass
        pos = idx + 1
    return hits


def run_case(label, src, target_name, expected_arity):
    with tempfile.TemporaryDirectory() as tmp:
        cache = os.path.join(tmp, "cache")
        os.makedirs(cache, mode=0o700)
        os.chmod(cache, 0o700)
        gx = os.path.join(tmp, "prog.gx")
        with open(gx, "w") as f:
            f.write(src)
        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = cache
        env["RUST_LOG"] = "warn"
        r0 = subprocess.run(["timeout", "-s", "KILL", "30", BIN, gx], env=env, capture_output=True, text=True)
        assert r0.returncode == 0, (label, r0.returncode, r0.stderr)

        progs = [
            p for p in sorted(glob.glob(os.path.join(cache, "graphix/registration/*/*.img")))
            if open(p, "rb").read(8) == b"GXDEPS\0\x01"
        ]
        assert len(progs) == 1
        img_path = progs[0]
        head, im = split_deps(open(img_path, "rb").read())
        h = parse_full(im)

        zero_hits = find_builtin_fntype_ref(im, b"sys_dirs_home_dir")
        zero_fntyp = b"\x00" + enc_varint(zero_hits[0][2])
        hits = [x for x in find_builtin_fntype_ref(im, target_name) if x[0] < h["heap_at"]]
        assert hits
        s, name_idx, _ = hits[0]
        pat = bytes([2]) + enc_varint(expected_arity)
        cand = im.rfind(pat, max(h["body_at"], s - 400), s)
        assert cand != -1

        im2 = splice(im, cand, name_idx, b"\x02\x00" + zero_fntyp)
        with open(img_path, "wb") as f:
            f.write(head + im2)
        r1 = subprocess.run(["timeout", "-s", "KILL", "30", BIN, gx], env=env, capture_output=True, text=True)
        print(f"[{label}] rc={r1.returncode} stderr={r1.stderr.strip()!r}")
        return "index out of bounds" in r1.stderr


def main():
    hit1 = run_case(
        "CreateWatcher",
        "let h = sys::dirs::home_dir();\nlet w = sys::fs::watch::create(null);\nsys::exit(sys::time::after_idle(duration:100.ms, 0));\n0\n",
        b"sys_watch_create",
        3,
    )
    hit2 = run_case(
        "ReadOne<JsonStream>",
        'let h = sys::dirs::home_dir();\nlet r: Result<i64, Any> = json::read("1");\nsys::exit(sys::time::after_idle(duration:100.ms, 0));\nr\n',
        b"json_read",
        4,
    )
    hit3 = run_case(
        "IoLines",
        'let h = sys::dirs::home_dir();\nlet c = sys::io::cursor("a");\nlet l = sys::io::Lines::lines(c);\nsys::exit(sys::time::after_idle(duration:100.ms, 0));\n0\n',
        b"sys_io_lines",
        1,
    )
    if hit1 or hit2 or hit3:
        sys.exit(1)


if __name__ == "__main__":
    main()
