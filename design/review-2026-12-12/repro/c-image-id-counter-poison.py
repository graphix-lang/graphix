#!/usr/bin/env python3
"""
Title: Corrupt image with IdSpan at MAX_EXTENT_OFFSET poisons global ID counters (incomplete ti-35 fix)

Command:
    python3 design/review-2026-12-12/repro/c-image-id-counter-poison.py

Expected:
    When a corrupted registration image fails to decode, `graphix` falls back
    to a cold compile and writes fresh, valid registration and program images
    that the next process loads cleanly without errors.

Observed:
    `IdSpans::valid` (`graphix-types/src/ids.rs`) accepts any span with
    `minted.extent <= MINT_BASE + MAX_EXTENT_OFFSET` (and `reserved.extent <=
    MAX_EXTENT_OFFSET`), and `ImageDecoder::new` runs `reserve_all` *before*
    decoding the image body. A 1-element span `[MINT_BASE + (1<<40) - 1,
    MINT_BASE + (1<<40))` passes `valid_for_image`, lifts global `BindId`'s
    `NEXT` counter to `MINT_BASE + (1<<40)` before body decode fails, and then
    the cold-compile fallback mints `BindId`s starting at `MINT_BASE + (1<<40)`
    (extent > `MINT_BASE + MAX_EXTENT_OFFSET`). Both the freshly written
    registration image and program image are permanently rejected with
    `PackError::InvalidFormat` on the next run (and every subsequent image
    written in the same process is unreadable). The symmetric case with
    `reserved = [(1<<40) - 1, (1<<40))` lifts global `RESERVED` past
    `MAX_EXTENT_OFFSET`, poisoning every program image written after a warm
    registration restore in the same process.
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
42
"""

MINT_BASE = 1 << 62
MAX_EXTENT_OFFSET = 1 << 40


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


def build_poison_reg(hdr_prefix: bytes, kind: str) -> bytes:
    buf = bytearray(hdr_prefix)
    offsets_at = len(buf)
    buf += b"\x00" * 24
    # Corrupt body -> fails right after ImageDecoder::new runs reserve_all.
    buf += b"\xff" * 16
    heap_at = len(buf)
    table_at = len(buf)
    buf += enc_varint(0)  # n_instances = 0
    buf += enc_varint(0)  # n_objects = 0
    counts_at = len(buf)

    empty = enc_varint((1 << 64) - 1) + enc_varint(0)
    if kind == "minted":
        poison = enc_varint(MINT_BASE + MAX_EXTENT_OFFSET - 1) + enc_varint(
            MINT_BASE + MAX_EXTENT_OFFSET
        )
        bind_spans = empty + poison
    else:
        poison = enc_varint(MAX_EXTENT_OFFSET - 1) + enc_varint(MAX_EXTENT_OFFSET)
        bind_spans = poison + empty

    buf += bind_spans + empty * 8
    struct.pack_into(">QQQ", buf, offsets_at, heap_at, table_at, counts_at)
    crc = zlib.crc32(buf[9:]) & 0xFFFFFFFF
    struct.pack_into(">I", buf, 5, crc)
    return bytes(buf)


def main() -> int:
    tmp = tempfile.mkdtemp(prefix="gx-id-poison-")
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

        # Setup: build initial registration image to get host ISA + fingerprint.
        r0 = subprocess.run(
            ["timeout", "-s", "KILL", "20", GRAPHIX, "--warm", gx],
            env=env,
            capture_output=True,
            text=True,
        )
        if r0.returncode != 0:
            print(f"setup failed: rc={r0.returncode} err={r0.stderr}", file=sys.stderr)
            return 2

        reg_img = None
        prog_img = None
        for p in glob.glob(os.path.join(cache, "**", "*.img"), recursive=True):
            if open(p, "rb").read(4) == b"GXIM":
                reg_img = p
            else:
                prog_img = p
        assert reg_img is not None and prog_img is not None

        orig_reg = open(reg_img, "rb").read()
        pos = 9
        isa_len, pos = dec_varint(orig_reg, pos)
        pos += isa_len + 8
        hdr_prefix = orig_reg[:pos]

        # --- Case 1: minted counter poisoning via corrupt registration image ---
        os.remove(prog_img)
        with open(reg_img, "wb") as f:
            f.write(build_poison_reg(hdr_prefix, "minted"))

        # Run 1: --warm fails to read corrupt reg_img, falls back to cold compile,
        # and writes brand-new registration + program images with poisoned minted IDs.
        r1 = subprocess.run(
            ["timeout", "-s", "KILL", "20", GRAPHIX, "--warm", gx],
            env=env,
            capture_output=True,
            text=True,
        )
        print(f"case 1 (minted) run 1 (--warm): rc={r1.returncode} err={r1.stderr.strip()!r}")
        assert r1.returncode == 0

        # Run 2 (fresh process): both freshly written images are rejected with InvalidFormat!
        r2 = subprocess.run(
            ["timeout", "-s", "KILL", "20", GRAPHIX, gx],
            env=env,
            capture_output=True,
            text=True,
        )
        print(f"case 1 (minted) run 2 (fresh):  rc={r2.returncode} out={r2.stdout.strip()!r}")
        for line in r2.stderr.strip().splitlines():
            print(f"  {line}")

        minted_poisoned = r2.stderr.count("reading the registration image: InvalidFormat") == 2

        # --- Case 2: reserved counter poisoning via corrupt program image ---
        # Restore clean registration image; plant corrupt GXDEP+GXIM program image
        # with bind.reserved = [MAX_EXTENT_OFFSET - 1, MAX_EXTENT_OFFSET).
        with open(reg_img, "wb") as f:
            f.write(orig_reg)
        # Re-warm cleanly so we have a valid GXDEP header for prog_img.
        if os.path.exists(prog_img):
            os.remove(prog_img)
        subprocess.run(
            ["timeout", "-s", "KILL", "20", GRAPHIX, "--warm", gx],
            env=env,
            check=True,
            capture_output=True,
        )
        orig_prog = open(prog_img, "rb").read()
        gxim_off = orig_prog.find(b"GXIM")
        assert gxim_off > 0
        poison_prog = orig_prog[:gxim_off] + build_poison_reg(hdr_prefix, "reserved")
        with open(prog_img, "wb") as f:
            f.write(poison_prog)

        # Run 1: corrupt prog_img fails decode after lifting BindId::RESERVED past
        # MAX_EXTENT_OFFSET; warm registration restore + program compile then writes
        # a brand-new program image whose reserved.extent > MAX_EXTENT_OFFSET!
        r3 = subprocess.run(
            ["timeout", "-s", "KILL", "20", GRAPHIX, "--warm", gx],
            env=env,
            capture_output=True,
            text=True,
        )
        print(f"case 2 (reserved) run 1 (--warm): rc={r3.returncode} err={r3.stderr.strip()!r}")
        assert r3.returncode == 0

        # Run 2 (fresh process): the freshly written program image is rejected!
        r4 = subprocess.run(
            ["timeout", "-s", "KILL", "20", GRAPHIX, gx],
            env=env,
            capture_output=True,
            text=True,
        )
        print(f"case 2 (reserved) run 2 (fresh):  rc={r4.returncode} out={r4.stdout.strip()!r}")
        for line in r4.stderr.strip().splitlines():
            print(f"  {line}")

        reserved_poisoned = "reading the registration image: InvalidFormat" in r4.stderr

        if minted_poisoned and reserved_poisoned:
            print("BUG REPRODUCED: both minted and reserved counter poisoning break freshly written images")
            return 0
        print(f"PARTIAL/UNEXPECTED: minted={minted_poisoned} reserved={reserved_poisoned}")
        return 1
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
