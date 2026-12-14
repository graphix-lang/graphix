//! Corrupt-image fuzz harness (`graphix-fuzz image-fuzz`).
//!
//! Collects real serialized registration and fused-JIT program images from a
//! seed set of programs, applies seeded structural and byte-level mutations
//! (truncations, header/offset corruptions, re-sealed body/heap bitflips,
//! `DEF`/`REF` tag flips, varint length bombs, trailer/instance-table
//! corruptions, crafted `IdCounts`, and direct `ImageDecoder` fuzzing), and
//! invokes `ExecCtx::read_registration` / `ImageDecoder::new` under
//! `catch_unwind` plus global `NEXT`/`RESERVED` ID counter invariance and
//! rollback checks.

use crate::{
    Mode, REGISTER, Route, RunOpts, SessionImage, mutate, registration_image, run_subject,
};
use bytes::{Buf, BufMut, Bytes, BytesMut};
use compact_str::CompactString;
use graphix_compiler::{
    BindId, LambdaId, LambdaInstanceId, MINT_BASE,
    env::Env,
    expr::{Expr, ExprId, Pattern, StructurePattern},
    image::{DEF, DecodeImage, IdCounts, ImageDecoder, REF, seal, sealed},
    rt::GXRt,
    typ::Type,
};
use netidx_core::pack::{Pack, PackError, encode_varint};
use std::{
    fmt,
    panic::{AssertUnwindSafe, catch_unwind},
    time::Duration,
};

const MAGIC: &[u8; 4] = b"GXIM";
const SEAL_AT: usize = 5;
const MINT_LIMIT: u64 = 1 << 63;
const MAX_EXTENT_OFFSET: u64 = 1 << 40;

/// Programs compiled in JIT mode to harvest real fused program images covering
/// kernels, loops, patterns, `seq`/`seqq`, closures, abstracts, traits, and
/// builtin callbacks.
pub const IMAGE_SEEDS: &[(&str, &str)] = &[
    (
        "fused-arith-fold",
        "{ let xs = [1, 2, 3, 4]; \
           let f = |n: i64| -> i64 array::fold(xs, n, |acc, x| acc + x * 2); \
           f(10) }",
    ),
    (
        "fused-select-patterns",
        "{ type V = [`A(i64, string), `B({x: i64, y: i64}), `C]; \
           let f = |v: V| -> i64 select v { \
             `A(n, s) if n > 0 => n + str::len(s), \
             `A(n, _) => n, \
             `B({x, y}) => x * y, \
             `C => 0 \
           }; \
           f(`A(3, \"hi\")) + f(`B({x: 2, y: 5})) }",
    ),
    (
        "fused-list-or-patterns",
        "{ let xs = [<1, 2, 3>]; \
           let rec sum = |l: List<i64>, acc: i64| -> i64 select l { \
             [<>] => acc, \
             [<h, t..>] => sum(t, acc + h) \
           }; \
           let v: [`X(i64), `Y(i64)] = `X(4); \
           let k = select v { `X(n) | `Y(n) => n }; \
           sum(xs, k) }",
    ),
    (
        "seq-state-machine",
        "{ let x = 0; \
           let r = seq x { \
             let a = x + 1; \
             let b = a * 2; \
             b + 3 \
           }; \
           r }",
    ),
    (
        "abstract-trait-dynamic",
        "{ type Boxed<'a> = Abstract<'a>; \
           impl Cast for Boxed<i64> {}; \
           trait Show { val show: fn(self) -> i64 }; \
           impl Show for Boxed<i64> { let show = |b| b.0 + 1 }; \
           let st = mod d dynamic { sig { use core; val k: i64 }; source \"let k = 7\" }; \
           Show::show(Boxed(41)) + cast<i64>(Boxed(2))$ }",
    ),
    (
        "builtin-callbacks",
        "{ let m = {\"a\" => 1, \"b\" => 2, \"c\" => 3}; \
           let total = map::fold_kv(m, 0, |acc, k, v| acc + str::len(k) + v); \
           let filtered = array::filter_map([1, 2, 3, 4], |x| \
             select x % 2 == 0 { true => `Keep(x * 10), false => null }); \
           total + array::len(filtered) }",
    ),
];

/// Parsed byte offsets of a valid `GXIM` registration/program image.
#[derive(Debug, Clone)]
pub struct ImageSections {
    pub offsets_at: usize,
    pub body_at: usize,
    pub heap_at: usize,
    pub table_at: usize,
    pub counts_at: usize,
    pub counts: IdCounts,
}

impl ImageSections {
    /// Parse section offsets and `IdCounts` from a valid `GXIM` image.
    pub fn parse(image: &[u8]) -> Result<Self, String> {
        if image.len() < SEAL_AT + 4 || &image[..MAGIC.len()] != MAGIC {
            return Err("missing GXIM magic".into());
        }
        if !sealed(image, SEAL_AT) {
            return Err("invalid checksum".into());
        }
        let mut rest = &image[SEAL_AT + 4..];
        let _isa = String::decode(&mut rest).map_err(|e| format!("isa: {e:?}"))?;
        let _fp = u64::decode(&mut rest).map_err(|e| format!("fp: {e:?}"))?;
        if rest.remaining() < 24 {
            return Err("short header offsets".into());
        }
        let offsets_at = image.len() - rest.remaining();
        let heap_at = rest.get_u64() as usize;
        let table_at = rest.get_u64() as usize;
        let counts_at = rest.get_u64() as usize;
        let body_at = offsets_at + 24;
        if body_at > heap_at
            || heap_at > table_at
            || table_at > counts_at
            || counts_at > image.len()
        {
            return Err("inconsistent section offsets".into());
        }
        let mut cbuf = &image[counts_at..];
        let counts = IdCounts::decode(&mut cbuf).map_err(|e| format!("counts: {e:?}"))?;
        Ok(ImageSections { offsets_at, body_at, heap_at, table_at, counts_at, counts })
    }

    fn max_reserved_len(&self) -> [u64; 4] {
        [
            self.counts.bind.len(),
            self.counts.lambda.len(),
            self.counts.instance.len(),
            self.counts.expr.len(),
        ]
    }
}

/// A collected valid seed image ready for mutation.
#[derive(Debug, Clone)]
pub struct SeedImage {
    pub name: CompactString,
    pub bytes: Bytes,
    pub sections: ImageSections,
}

/// Every mutation strategy the corrupt-image fuzzer applies.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MutationKind {
    Truncate,
    HeaderCorrupt,
    BodyBitFlip,
    HeapBitFlip,
    DefRefTagFlip,
    VarintBomb,
    TrailerCorrupt,
    CraftedIdCounts,
    KernelAndBuiltinCorrupt,
    DirectDecoder,
}

impl MutationKind {
    pub const ALL: [MutationKind; 10] = [
        MutationKind::Truncate,
        MutationKind::HeaderCorrupt,
        MutationKind::BodyBitFlip,
        MutationKind::HeapBitFlip,
        MutationKind::DefRefTagFlip,
        MutationKind::VarintBomb,
        MutationKind::TrailerCorrupt,
        MutationKind::CraftedIdCounts,
        MutationKind::KernelAndBuiltinCorrupt,
        MutationKind::DirectDecoder,
    ];
}

impl fmt::Display for MutationKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            MutationKind::Truncate => "truncate",
            MutationKind::HeaderCorrupt => "header-corrupt",
            MutationKind::BodyBitFlip => "body-bitflip",
            MutationKind::HeapBitFlip => "heap-bitflip",
            MutationKind::DefRefTagFlip => "def-ref-tag-flip",
            MutationKind::VarintBomb => "varint-bomb",
            MutationKind::TrailerCorrupt => "trailer-corrupt",
            MutationKind::CraftedIdCounts => "crafted-id-counts",
            MutationKind::KernelAndBuiltinCorrupt => "kernel-and-builtin-corrupt",
            MutationKind::DirectDecoder => "direct-decoder",
        })
    }
}

/// Snapshot of global minted (`NEXT`) and reserved (`RESERVED`) counters across
/// the 4 public relocated ID domains (`BindId`, `LambdaId`, `LambdaInstanceId`,
/// `ExprId`). Probing `RESERVED` uses a 1-ID `ImageDecoder::new` so `MINT_BASE`
/// exhaustion is immediately detected as `Err`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct IdSnapshot {
    pub next: [u64; 4],
    pub reserved: [u64; 4],
}

impl IdSnapshot {
    pub fn take() -> Result<Self, String> {
        let next = [
            BindId::new().inner(),
            LambdaId::new().inner(),
            LambdaInstanceId::new().inner(),
            ExprId::new().inner(),
        ];
        let mut raw = BytesMut::new();
        for _ in 0..5 {
            encode_varint(0, &mut raw);
            encode_varint(1, &mut raw);
            encode_varint(u64::MAX, &mut raw);
            encode_varint(0, &mut raw);
        }
        let counts = IdCounts::decode(&mut &raw[..])
            .map_err(|e| format!("RESERVED probe IdCounts decode failed: {e:?}"))?;
        let buf = Bytes::from_static(&[0u8, 0u8, 0u8, 0u8]);
        let mut dec =
            ImageDecoder::new(counts, buf.clone(), Vec::new()).map_err(|e| {
                format!("RESERVED probe failed (likely MINT_BASE DoS): {e:?}")
            })?;
        let reserved = DecodeImage::with(&mut dec, || -> Result<[u64; 4], PackError> {
            let mut b = &buf[..];
            Ok([
                BindId::decode(&mut b)?.inner(),
                LambdaId::decode(&mut b)?.inner(),
                LambdaInstanceId::decode(&mut b)?.inner(),
                ExprId::decode(&mut b)?.inner(),
            ])
        })
        .map_err(|e| format!("RESERVED decode probe failed: {e:?}"))?;
        Ok(IdSnapshot { next, reserved })
    }
}

/// A corrupt-image fuzz finding.
#[derive(Debug, Clone)]
pub struct ImageFinding {
    pub iter: usize,
    pub seed_name: CompactString,
    pub mutation: MutationKind,
    pub detail: String,
}

impl fmt::Display for ImageFinding {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "iter={} seed={} mutation={}: {}",
            self.iter, self.seed_name, self.mutation, self.detail
        )
    }
}

/// Summary of an `image-fuzz` run.
#[derive(Debug, Clone, Default)]
pub struct ImageFuzzStats {
    pub iterations: usize,
    pub errors: usize,
    pub accepted: usize,
    pub rollback_checks: usize,
    pub findings: Vec<ImageFinding>,
}

/// Collect the stdlib registration image plus fused JIT program images for
/// [`IMAGE_SEEDS`].
pub async fn collect_seeds(timeout: Duration) -> Result<Vec<SeedImage>, String> {
    let reg = registration_image()
        .await
        .ok_or_else(|| "could not build registration image".to_string())?;
    let sections = ImageSections::parse(&reg)?;
    let mut seeds = vec![SeedImage {
        name: CompactString::const_new("registration"),
        bytes: reg,
        sections,
    }];
    for (name, prog) in IMAGE_SEEDS {
        let run = run_subject(
            prog,
            Mode::Jit,
            Route::InLanguage,
            SessionImage::Write,
            timeout,
            RunOpts::default(),
        )
        .await;
        if let Ok(bytes) = run.image
            && let Ok(sections) = ImageSections::parse(&bytes)
        {
            seeds.push(SeedImage { name: CompactString::from(*name), bytes, sections });
        }
    }
    Ok(seeds)
}

/// Apply one seeded mutation of `kind` to `seed`, returning mutated image bytes
/// and whether `read_registration` MUST fail BEFORE mutating global ID spans
/// (`strict_id_check`).
pub fn mutate_image(
    seed: &SeedImage,
    kind: MutationKind,
    rng: &mut mutate::Rng,
) -> (Bytes, bool) {
    let s = &seed.sections;
    let mut buf = seed.bytes.to_vec();
    let reseal = |b: &mut Vec<u8>| {
        if b.len() >= SEAL_AT + 4 {
            seal(b, SEAL_AT);
        }
    };
    match kind {
        MutationKind::Truncate => {
            let cut = match rng.below(5) {
                0 => rng.below(SEAL_AT + 4),
                1 => s.body_at.saturating_sub(rng.below(16)),
                2 => s.body_at + rng.below((s.heap_at - s.body_at).max(1)),
                3 => s.table_at + rng.below((s.counts_at - s.table_at).max(1)),
                _ => s.counts_at + rng.below((buf.len() - s.counts_at).max(1)),
            };
            buf.truncate(cut.min(buf.len()));
            let do_seal = rng.below(2) == 0;
            if do_seal {
                reseal(&mut buf);
            }
            (Bytes::from(buf), !do_seal || cut < s.counts_at)
        }
        MutationKind::HeaderCorrupt => {
            let unsealed = match rng.below(6) {
                0 => {
                    // bad magic
                    let idx = rng.below(MAGIC.len());
                    buf[idx] ^= 0x5a;
                    true
                }
                1 => {
                    // bad version byte
                    buf[MAGIC.len()] = buf[MAGIC.len()].wrapping_add(1);
                    true
                }
                2 => {
                    // bad CRC32 (unsealed)
                    let idx = SEAL_AT + rng.below(4);
                    buf[idx] ^= 0xff;
                    true
                }
                3 => {
                    // corrupt ISA string or fingerprint
                    let span = (s.offsets_at - (SEAL_AT + 4)).max(1);
                    let idx = SEAL_AT + 4 + rng.below(span);
                    buf[idx] ^= 1u8 << rng.below(8);
                    reseal(&mut buf);
                    false
                }
                4 => {
                    // inverted or out-of-bounds section offsets (guaranteed to fail
                    // `heap_at > table_at || table_at > counts_at || counts_at > len`)
                    let (which, bad) = match rng.below(4) {
                        0 => (0, (s.table_at as u64).saturating_add(1)),
                        1 => (1, (s.counts_at as u64).saturating_add(1)),
                        2 => (2, (buf.len() as u64).saturating_add(100)),
                        _ => (rng.below(3), u64::MAX),
                    };
                    let at = s.offsets_at + which * 8;
                    buf[at..at + 8].copy_from_slice(&bad.to_be_bytes());
                    reseal(&mut buf);
                    false
                }
                _ => {
                    // swap heap_at and table_at (or corrupt counts_at if equal)
                    if s.heap_at < s.table_at {
                        let h = buf[s.offsets_at..s.offsets_at + 8].to_vec();
                        let t = buf[s.offsets_at + 8..s.offsets_at + 16].to_vec();
                        buf[s.offsets_at..s.offsets_at + 8].copy_from_slice(&t);
                        buf[s.offsets_at + 8..s.offsets_at + 16].copy_from_slice(&h);
                    } else {
                        buf[s.offsets_at + 16..s.offsets_at + 24]
                            .copy_from_slice(&u64::MAX.to_be_bytes());
                    }
                    reseal(&mut buf);
                    false
                }
            };
            let _ = unsealed;
            (Bytes::from(buf), true)
        }
        MutationKind::BodyBitFlip => {
            flip_range(&mut buf, s.body_at, s.heap_at, 1 + rng.below(6), rng);
            reseal(&mut buf);
            (Bytes::from(buf), false)
        }
        MutationKind::HeapBitFlip => {
            flip_range(&mut buf, s.heap_at, s.table_at, 1 + rng.below(6), rng);
            reseal(&mut buf);
            (Bytes::from(buf), false)
        }
        MutationKind::DefRefTagFlip => {
            // Find `REF` (0) or `DEF` (1) tag bytes in body+heap and mutate them
            let lo = s.body_at;
            let hi = s.table_at.min(buf.len());
            if lo < hi {
                let start = lo + rng.below(hi - lo);
                let flips = 1 + rng.below(4);
                for f in 0..flips {
                    let probe = lo + ((start - lo + f * 37) % (hi - lo));
                    if let Some(off) = (probe..hi)
                        .chain(lo..probe)
                        .find(|&p| buf[p] == REF || buf[p] == DEF)
                    {
                        buf[off] = match rng.below(3) {
                            0 => {
                                if buf[off] == REF {
                                    DEF
                                } else {
                                    REF
                                }
                            }
                            1 => 2,
                            _ => 0xff,
                        };
                    }
                }
            }
            reseal(&mut buf);
            (Bytes::from(buf), false)
        }
        MutationKind::VarintBomb => {
            const BOMBS: [&[u8]; 4] = [
                &[0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x01],
                &[0xff, 0xff, 0xff, 0xff, 0x0f],
                &[0x80, 0x80, 0x80, 0x80, 0x10],
                &[0xfe, 0xff, 0xff, 0xff, 0x07],
            ];
            let bomb = *rng.pick(&BOMBS);
            let at = match rng.below(4) {
                0 => s.body_at,
                1 => s.table_at,
                2 => s.body_at + rng.below((s.heap_at - s.body_at).max(1)),
                _ => s.heap_at + rng.below((s.counts_at - s.heap_at).max(1)),
            };
            let end = (at + bomb.len()).min(s.counts_at).min(buf.len());
            if at < end {
                buf[at..end].copy_from_slice(&bomb[..end - at]);
            }
            reseal(&mut buf);
            (Bytes::from(buf), false)
        }
        MutationKind::TrailerCorrupt => {
            let lo = s.table_at;
            let hi = s.counts_at.min(buf.len());
            if lo < hi {
                match rng.below(3) {
                    0 => {
                        // Corrupt n_instances or n_offsets varint at trailer start
                        buf[lo] = *rng.pick(&[0x7f, 0xff, 0x80]);
                        if lo + 1 < hi {
                            buf[lo + 1] = 0x7f;
                        }
                    }
                    1 => {
                        // Corrupt offset pairs near end of trailer
                        let mid = lo + (hi - lo) / 2;
                        flip_range(&mut buf, mid, hi, 1 + rng.below(6), rng);
                    }
                    _ => {
                        // Flip arbitrary bytes in trailer
                        flip_range(&mut buf, lo, hi, 1 + rng.below(6), rng);
                    }
                }
            }
            reseal(&mut buf);
            (Bytes::from(buf), false)
        }
        MutationKind::CraftedIdCounts => {
            let (crafted, _) = craft_bad_id_counts(rng);
            buf.truncate(s.counts_at);
            buf.extend_from_slice(&crafted);
            reseal(&mut buf);
            (Bytes::from(buf), true)
        }
        MutationKind::KernelAndBuiltinCorrupt => {
            // Target encoded builtin lambda names (`array_`, `map_`, `str_`) and
            // JIT wrapper/kernel records (`_wrap`), corrupting adjacent arity
            // varints, `KernelConst` tags, or record payload bytes, then re-seal.
            const NEEDLES: [&[u8]; 4] = [b"_wrap", b"array_", b"map_", b"str_"];
            let lo = s.body_at;
            let hi = s.table_at.min(buf.len());
            let mut hit = false;
            if lo < hi {
                let needle = *rng.pick(&NEEDLES);
                let hay = &buf[lo..hi];
                if let Some(pos) = hay.windows(needle.len()).position(|w| w == needle) {
                    let abs = lo + pos;
                    let delta = (rng.below(24) as isize) - 12;
                    let target = (abs as isize + delta)
                        .clamp(lo as isize, (hi - 1) as isize)
                        as usize;
                    buf[target] = *rng.pick(&[0x00, 0x05, 0x07, 0x0f, 0x7f, 0xfe, 0xff]);
                    if target + 1 < hi && rng.below(2) == 0 {
                        buf[target + 1] = *rng.pick(&[0x00, 0x40, 0x80, 0xff]);
                    }
                    hit = true;
                }
            }
            if !hit {
                flip_range(&mut buf, lo, hi, 2 + rng.below(4), rng);
            }
            reseal(&mut buf);
            (Bytes::from(buf), false)
        }
        MutationKind::DirectDecoder => {
            // Handled directly by `fuzz_direct_decoder`; still return resealed bytes.
            flip_range(&mut buf, s.body_at, s.table_at, 2, rng);
            reseal(&mut buf);
            (Bytes::from(buf), false)
        }
    }
}

fn flip_range(buf: &mut [u8], lo: usize, hi: usize, count: usize, rng: &mut mutate::Rng) {
    let hi = hi.min(buf.len());
    if lo >= hi {
        return;
    }
    let span = hi - lo;
    for _ in 0..count {
        let idx = lo + rng.below(span);
        match rng.below(3) {
            0 => buf[idx] ^= 1u8 << rng.below(8),
            1 => buf[idx] = *rng.pick(&[0x00, 0x01, 0x02, 0x7f, 0x80, 0xff]),
            _ => buf[idx] = (rng.next_u64() & 0xff) as u8,
        }
    }
}

/// Construct adversarial `IdCounts` payloads and whether `ImageDecoder::new`
/// itself must reject the decoded counts.
fn craft_bad_id_counts(rng: &mut mutate::Rng) -> (Vec<u8>, bool) {
    let mut b = BytesMut::new();
    let put_span = |b: &mut BytesMut, rf: u64, re: u64, mf: u64, me: u64| {
        encode_varint(rf, b);
        encode_varint(re, b);
        encode_varint(mf, b);
        encode_varint(me, b);
    };
    let put_empty = |b: &mut BytesMut| put_span(b, u64::MAX, 0, u64::MAX, 0);
    let must_reject_decoder = match rng.below(9) {
        // 0: minted.extent = MINT_LIMIT (would lift global NEXT on failed decode)
        0 => {
            put_span(&mut b, u64::MAX, 0, MINT_BASE, MINT_LIMIT);
            for _ in 0..4 {
                put_empty(&mut b);
            }
            true
        }
        // 1: reserved.extent = MINT_BASE - 1 (would exhaust global RESERVED)
        1 => {
            put_span(&mut b, MINT_BASE - 2, MINT_BASE - 1, u64::MAX, 0);
            for _ in 0..4 {
                put_empty(&mut b);
            }
            true
        }
        // 2: valid domain 0 followed by invalid/huge domain 3 (atomicity check)
        2 => {
            put_span(&mut b, 0, 4, MINT_BASE, MINT_BASE + 4);
            put_empty(&mut b);
            put_empty(&mut b);
            put_span(&mut b, 0, MINT_BASE - 1, MINT_BASE, MINT_LIMIT);
            put_empty(&mut b);
            true
        }
        // 3: inverted floor > extent
        3 => {
            put_span(&mut b, 100, 5, u64::MAX, 0);
            for _ in 0..4 {
                put_empty(&mut b);
            }
            true
        }
        // 4: huge raw varint extents exceeding MINT_LIMIT
        4 => {
            for _ in 0..5 {
                put_span(&mut b, MINT_BASE, u64::MAX - 1, MINT_BASE, u64::MAX - 1);
            }
            true
        }
        // 5: MAX_EXTENT_OFFSET boundary poison on reserved span (+1 past limit)
        5 => {
            put_span(&mut b, 0, MAX_EXTENT_OFFSET + 1, u64::MAX, 0);
            for _ in 0..4 {
                put_empty(&mut b);
            }
            true
        }
        // 6: MAX_EXTENT_OFFSET boundary poison on minted span (+1 past limit)
        6 => {
            put_span(&mut b, u64::MAX, 0, MINT_BASE, MINT_BASE + MAX_EXTENT_OFFSET + 1);
            for _ in 0..4 {
                put_empty(&mut b);
            }
            true
        }
        // 7: combined reserved + minted span exceeding max_span(image_len)
        7 => {
            put_span(&mut b, 0, 1 << 28, MINT_BASE, MINT_BASE + (1 << 28));
            for _ in 0..4 {
                put_empty(&mut b);
            }
            true
        }
        // 8: valid IdCounts + trailing garbage bytes (read_registration must reject)
        _ => {
            let _ = IdCounts::default().encode(&mut b);
            b.put_slice(&[0xde, 0xad, 0xbe, 0xef]);
            false
        }
    };
    (b.to_vec(), must_reject_decoder)
}

/// Result of testing one mutated image.
#[derive(Debug, Clone)]
pub struct MutationOutcome {
    pub accepted: bool,
    pub finding: Option<String>,
    /// True when global `RESERVED` reached `MINT_BASE`, preventing further
    /// snapshots in this process.
    pub snapshot_poisoned: bool,
}

/// Directly exercise `ImageDecoder::new` and `DecodeImage::with` on crafted
/// `IdCounts`, offsets, inline `DEF`s, and deep tag chains.
fn fuzz_direct_decoder(
    seed: &SeedImage,
    rng: &mut mutate::Rng,
    strict_exact: bool,
) -> Result<MutationOutcome, String> {
    let before = IdSnapshot::take()?;
    let res = catch_unwind(AssertUnwindSafe(|| {
        match rng.below(7) {
            // 0: crafted IdCounts through ImageDecoder::new directly
            0 => {
                let (raw, must_reject) = craft_bad_id_counts(rng);
                let mut slice = &raw[..];
                let Ok(counts) = IdCounts::decode(&mut slice) else {
                    return (false, false);
                };
                let payload = Bytes::from_static(&[0u8; 16]);
                let ok = ImageDecoder::new(counts, payload, Vec::new()).is_ok();
                (ok, must_reject)
            }
            // 1: deep nested DEF chain
            1 => {
                let depth = 128 + rng.below(512);
                let mut payload = BytesMut::new();
                for _ in 0..depth {
                    payload.put_u8(DEF);
                }
                payload.put_u8(0xff);
                let bytes = payload.freeze();
                let offsets: Vec<(u64, u64)> =
                    (0..4).map(|i| (i as u64, bytes.len() as u64)).collect();
                if let Ok(mut dec) =
                    ImageDecoder::new(IdCounts::default(), bytes.clone(), offsets)
                {
                    let _ = DecodeImage::with(&mut dec, || {
                        let mut b = &bytes[..];
                        let _ = Env::decode(&mut b);
                    });
                }
                (false, false)
            }
            // 2: out-of-bounds / huge offsets in ImageDecoder::new + Env::decode
            2 => {
                let bytes = seed.bytes.clone();
                let mut offsets = Vec::new();
                for _ in 0..(1 + rng.below(8)) {
                    let at = *rng.pick(&[0u64, bytes.len() as u64, u64::MAX / 2, 17]);
                    let len = *rng.pick(&[0u64, 1, bytes.len() as u64 + 10, u64::MAX]);
                    offsets.push((at, len));
                }
                if let Ok(mut dec) =
                    ImageDecoder::new(IdCounts::default(), bytes.clone(), offsets)
                {
                    let _ = DecodeImage::with(&mut dec, || {
                        let mut b = &bytes[seed.sections.body_at.min(bytes.len())..];
                        let _ = Env::decode(&mut b);
                    });
                }
                (false, false)
            }
            // 3: deep StructurePattern / Pattern nesting (tag 6 = Tuple, tag 3 = Slice, tag 10 = Or)
            3 => {
                let depth = 180 + rng.below(400);
                let mut payload = BytesMut::new();
                let mode = rng.below(3);
                for _ in 0..depth {
                    match mode {
                        // Tuple { all: None (0), binds: len 1 }
                        0 => {
                            payload.put_u8(6);
                            payload.put_u8(0);
                            encode_varint(1, &mut payload);
                        }
                        // Slice { list: false (0), all: None (0), binds: len 1 }
                        1 => {
                            payload.put_u8(3);
                            payload.put_u8(0);
                            payload.put_u8(0);
                            encode_varint(1, &mut payload);
                        }
                        // Or(alts: len 1)
                        _ => {
                            payload.put_u8(10);
                            encode_varint(1, &mut payload);
                        }
                    }
                }
                payload.put_u8(0); // Ignore leaf
                let bytes = payload.freeze();
                if let Ok(mut dec) =
                    ImageDecoder::new(IdCounts::default(), bytes.clone(), Vec::new())
                {
                    let _ = DecodeImage::with(&mut dec, || {
                        let mut b = &bytes[..];
                        let _ = StructurePattern::decode(&mut b);
                        let mut pb = BytesMut::new();
                        pb.put_u8(0); // type_predicate: None
                        pb.put_slice(&bytes);
                        let pbytes = pb.freeze();
                        let mut ps = &pbytes[..];
                        let _ = Pattern::decode(&mut ps);
                    });
                }
                (false, false)
            }
            // 4: deep Type / Expr decode chains (stack-overflow guard check)
            4 => {
                let depth = 180 + rng.below(400);
                let mut payload = BytesMut::new();
                for _ in 0..depth {
                    // Type::Array tag = 7 (or DEF + tag)
                    payload.put_u8(7);
                }
                payload.put_u8(0);
                let bytes = payload.freeze();
                if let Ok(mut dec) =
                    ImageDecoder::new(IdCounts::default(), bytes.clone(), Vec::new())
                {
                    let _ = DecodeImage::with(&mut dec, || {
                        let mut b = &bytes[..];
                        let _ = Type::decode(&mut b);
                        let mut eb = &bytes[..];
                        let _ = Expr::decode(&mut eb);
                    });
                }
                (false, false)
            }
            // 5: BodyRecord / KernelConst invalid tag injection inside heap/body slice
            5 => {
                let mut raw =
                    seed.bytes[seed.sections.body_at..seed.sections.table_at].to_vec();
                let len = raw.len();
                flip_range(&mut raw, 0, len, 8, rng);
                let bytes = Bytes::from(raw);
                if let Ok(mut dec) =
                    ImageDecoder::new(IdCounts::default(), bytes.clone(), vec![(0, 1)])
                {
                    let _ = DecodeImage::with(&mut dec, || {
                        let mut b = &bytes[..];
                        let _ = Expr::decode(&mut b);
                    });
                }
                (false, false)
            }
            // 6: random mutated bytes decoded as Env under empty IdCounts
            _ => {
                let mut raw =
                    seed.bytes[seed.sections.body_at..seed.sections.heap_at].to_vec();
                let len = raw.len();
                flip_range(&mut raw, 0, len, 4, rng);
                let bytes = Bytes::from(raw);
                if let Ok(mut dec) =
                    ImageDecoder::new(IdCounts::default(), bytes.clone(), vec![(0, 1)])
                {
                    let _ = DecodeImage::with(&mut dec, || {
                        let mut b = &bytes[..];
                        let _ = Env::decode(&mut b);
                    });
                }
                (false, false)
            }
        }
    }));
    let (accepted, must_reject) = match res {
        Ok(pair) => pair,
        Err(p) => {
            return Ok(MutationOutcome {
                accepted: false,
                finding: Some(format!("panic in ImageDecoder: {}", panic_msg(p))),
                snapshot_poisoned: false,
            });
        }
    };
    let after = match IdSnapshot::take() {
        Ok(s) => s,
        Err(e) => {
            return Ok(MutationOutcome {
                accepted,
                finding: Some(e),
                snapshot_poisoned: true,
            });
        }
    };
    if must_reject && accepted {
        return Ok(MutationOutcome {
            accepted: true,
            finding: Some("ImageDecoder::new accepted invalid crafted IdCounts".into()),
            snapshot_poisoned: false,
        });
    }
    if !accepted {
        let err = if strict_exact {
            check_strict_ids(&before, &after)
        } else {
            check_bounded_ids(&before, &after, seed, false)
        };
        if let Some(msg) = err {
            return Ok(MutationOutcome {
                accepted: false,
                finding: Some(msg),
                snapshot_poisoned: false,
            });
        }
    }
    Ok(MutationOutcome { accepted, finding: None, snapshot_poisoned: false })
}

fn check_strict_ids(before: &IdSnapshot, after: &IdSnapshot) -> Option<String> {
    const NAMES: [&str; 4] = ["BindId", "LambdaId", "LambdaInstanceId", "ExprId"];
    for d in 0..4 {
        if after.next[d] != before.next[d] + 1 {
            return Some(format!(
                "global {}::NEXT mutated on Err: before={}, after={}",
                NAMES[d], before.next[d], after.next[d]
            ));
        }
        if after.reserved[d] != before.reserved[d] {
            return Some(format!(
                "global {}::RESERVED mutated on Err: before={}, after={}",
                NAMES[d], before.reserved[d], after.reserved[d]
            ));
        }
    }
    None
}

fn check_bounded_ids(
    before: &IdSnapshot,
    after: &IdSnapshot,
    seed: &SeedImage,
    strict_exact: bool,
) -> Option<String> {
    const NAMES: [&str; 4] = ["BindId", "LambdaId", "LambdaInstanceId", "ExprId"];
    let max_res = seed.sections.max_reserved_len();
    for d in 0..4 {
        let next_delta = after.next[d].saturating_sub(before.next[d] + 1);
        let next_high = MINT_LIMIT - (1 << 20);
        if (before.next[d] < next_high && after.next[d] >= next_high)
            || next_delta > 1_000_000
        {
            return Some(format!(
                "global {}::NEXT jumped excessively on Err: before={}, after={}",
                NAMES[d], before.next[d], after.next[d]
            ));
        }
        let res_delta = after.reserved[d].saturating_sub(before.reserved[d]);
        let max_allowed = if strict_exact {
            max_res[d].saturating_add(1024)
        } else {
            max_res[d].saturating_add(10_000_000)
        };
        let res_high = MINT_BASE / 2;
        if (before.reserved[d] < res_high && after.reserved[d] >= res_high)
            || res_delta > max_allowed
        {
            return Some(format!(
                "global {}::RESERVED jumped excessively on Err: before={}, after={} (seed span {})",
                NAMES[d], before.reserved[d], after.reserved[d], max_res[d]
            ));
        }
    }
    None
}

fn panic_msg(p: Box<dyn std::any::Any + Send>) -> String {
    if let Some(s) = p.downcast_ref::<&str>() {
        (*s).to_string()
    } else if let Some(s) = p.downcast_ref::<String>() {
        s.clone()
    } else {
        "non-string panic payload".to_string()
    }
}

/// Build a fresh `ExecState` with all workspace packages registered (ready for
/// `read_registration`).
fn fresh_state() -> Result<graphix_compiler::ExecState, String> {
    let mut state = GXRt::new_state().map_err(|e| format!("new_state: {e:?}"))?;
    let _ = graphix_package::register_packages(&mut state, REGISTER.iter().copied())
        .map_err(|e| format!("register_packages: {e:?}"))?;
    Ok(state)
}

/// Run one corrupt-image iteration on `seed` with `kind`, verifying:
/// - zero panics during decode AND during `Node::delete` / drop,
/// - global `NEXT`/`RESERVED` ID counters stay clean on `Err`,
/// - when `verify_rollback` is true and decode returns `Err`, the same
///   `ExecState` cleanly restores `valid_reg` afterward.
pub fn test_one_mutation(
    seed: &SeedImage,
    valid_reg: &Bytes,
    kind: MutationKind,
    rng: &mut mutate::Rng,
    verify_rollback: bool,
    strict_exact: bool,
) -> Result<MutationOutcome, String> {
    if kind == MutationKind::DirectDecoder {
        return fuzz_direct_decoder(seed, rng, strict_exact);
    }
    let (mutated, strict_ids) = mutate_image(seed, kind, rng);
    let mut state = fresh_state()?;
    let before = IdSnapshot::take()?;
    let outcome = catch_unwind(AssertUnwindSafe(|| {
        let mut view = state.view();
        match view.read_registration(mutated) {
            Ok(reg) => {
                // Drop and delete decoded nodes inside catch_unwind to catch
                // Drop-time panics on corrupt kernel/node payloads.
                for (_, mut n) in reg.nodes {
                    n.delete(&mut view);
                }
                Ok(true)
            }
            Err(_) => Ok(false),
        }
    }));
    let accepted = match outcome {
        Ok(Ok(acc)) => acc,
        Ok(Err(e)) => {
            return Ok(MutationOutcome {
                accepted: false,
                finding: Some(e),
                snapshot_poisoned: false,
            });
        }
        Err(p) => {
            return Ok(MutationOutcome {
                accepted: false,
                finding: Some(format!(
                    "panic during read_registration/drop: {}",
                    panic_msg(p)
                )),
                snapshot_poisoned: false,
            });
        }
    };
    let after = match IdSnapshot::take() {
        Ok(s) => s,
        Err(e) => {
            return Ok(MutationOutcome {
                accepted,
                finding: Some(e),
                snapshot_poisoned: true,
            });
        }
    };
    if kind == MutationKind::CraftedIdCounts && accepted {
        return Ok(MutationOutcome {
            accepted: true,
            finding: Some("read_registration accepted crafted invalid IdCounts".into()),
            snapshot_poisoned: false,
        });
    }
    if !accepted {
        let id_err = if strict_ids && strict_exact {
            check_strict_ids(&before, &after)
        } else {
            check_bounded_ids(&before, &after, seed, strict_exact)
        };
        if let Some(msg) = id_err {
            return Ok(MutationOutcome {
                accepted: false,
                finding: Some(msg),
                snapshot_poisoned: false,
            });
        }
        if verify_rollback {
            let rb = catch_unwind(AssertUnwindSafe(|| {
                let mut view = state.view();
                match view.read_registration(valid_reg.clone()) {
                    Ok(reg) => {
                        for (_, mut n) in reg.nodes {
                            n.delete(&mut view);
                        }
                        Ok(())
                    }
                    Err(e) => Err(format!(
                        "rollback broken — subsequent valid restore failed: {e:?}"
                    )),
                }
            }));
            match rb {
                Ok(Ok(())) => (),
                Ok(Err(e)) => {
                    return Ok(MutationOutcome {
                        accepted: false,
                        finding: Some(e),
                        snapshot_poisoned: false,
                    });
                }
                Err(p) => {
                    return Ok(MutationOutcome {
                        accepted: false,
                        finding: Some(format!(
                            "panic during post-Err rollback restore: {}",
                            panic_msg(p)
                        )),
                        snapshot_poisoned: false,
                    });
                }
            }
        }
    }
    Ok(MutationOutcome { accepted, finding: None, snapshot_poisoned: false })
}

/// Run the full corrupt-image fuzz loop for `iterations` mutations starting
/// from `seed`.
pub async fn run_image_fuzz(
    iterations: usize,
    seed: u64,
    timeout: Duration,
) -> Result<ImageFuzzStats, String> {
    let seeds = collect_seeds(timeout).await?;
    let valid_reg = seeds[0].bytes.clone();
    let mut rng = mutate::Rng::new(seed);
    let mut stats = ImageFuzzStats::default();
    for iter in 0..iterations {
        let s = &seeds[rng.below(seeds.len())];
        let kind = MutationKind::ALL[iter % MutationKind::ALL.len()];
        let verify_rollback = iter % 16 == 0;
        let out =
            test_one_mutation(s, &valid_reg, kind, &mut rng, verify_rollback, true)?;
        stats.iterations += 1;
        if out.accepted {
            stats.accepted += 1;
        } else {
            stats.errors += 1;
            if verify_rollback && kind != MutationKind::DirectDecoder {
                stats.rollback_checks += 1;
            }
        }
        if let Some(detail) = out.finding {
            stats.findings.push(ImageFinding {
                iter,
                seed_name: s.name.clone(),
                mutation: kind,
                detail,
            });
        }
        if out.snapshot_poisoned {
            break;
        }
    }
    Ok(stats)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Deterministic smoke test covering seed harvesting, `ImageSections::parse`,
    /// mutator sealing, clean decode of valid seeds, and clean `Err` + bounded
    /// `NEXT`/`RESERVED` + rollback on header-corrupt images.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn image_fuzz_harness_and_mutators_smoke() {
        let seeds =
            collect_seeds(Duration::from_secs(30)).await.expect("collect image seeds");
        assert!(seeds.len() >= 2, "expected registration + fused program seeds");
        let valid_reg = seeds[0].bytes.clone();

        // Every valid seed decodes cleanly and deletes cleanly with rollback
        for s in &seeds {
            let mut state = fresh_state().unwrap();
            let mut view = state.view();
            let reg = view.read_registration(s.bytes.clone()).unwrap_or_else(|e| {
                panic!("valid seed {} failed to decode: {e:?}", s.name)
            });
            for (_, mut n) in reg.nodes {
                n.delete(&mut view);
            }
        }

        // Every mutator produces deterministic bytes and re-seals cleanly where expected
        let mut rng = mutate::Rng::new(42);
        for &kind in &MutationKind::ALL {
            let (mutated, _) = mutate_image(&seeds[0], kind, &mut rng);
            if matches!(
                kind,
                MutationKind::BodyBitFlip
                    | MutationKind::HeapBitFlip
                    | MutationKind::DefRefTagFlip
                    | MutationKind::VarintBomb
                    | MutationKind::TrailerCorrupt
                    | MutationKind::CraftedIdCounts
                    | MutationKind::KernelAndBuiltinCorrupt
            ) {
                assert!(
                    sealed(&mutated, SEAL_AT),
                    "{kind} must re-seal checksum so mutations penetrate past CRC32"
                );
            }
        }

        // Safe header-corrupt mutations must return Err, never exhaust or lift
        // global NEXT/RESERVED, and allow clean rollback on the same ExecState.
        // (`strict_exact = false` here because cargo test runs sibling tests concurrently.)
        let mut rng = mutate::Rng::new(7);
        for _ in 0..8 {
            let s = &seeds[rng.below(seeds.len())];
            let out = test_one_mutation(
                s,
                &valid_reg,
                MutationKind::HeaderCorrupt,
                &mut rng,
                true,
                false,
            )
            .unwrap();
            assert!(!out.accepted, "header-corrupt image must not decode Ok");
            assert!(out.finding.is_none(), "header-corrupt finding: {:?}", out.finding);
        }
    }
}
