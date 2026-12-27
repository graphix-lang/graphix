# The unified Value ABI: one (disc, payload) encoding at every seam

Status: built 2026-07
Pins: `graphix-fuzz/findings/value-shape-seam-jul2026/`, `graphix-fuzz/findings/abort-seam-jul2026/`, `stdlib/graphix-tests/src/lang/fusion.rs`

## The rule

At every kernel seam — region entry, region return, cross-kernel call
arguments and returns, fast-fn calls — a datum is a two-word
`(disc, payload)` pair where BOTH words are exactly the netidx `Value`
encoding:

- `disc` = the one-hot `Value` discriminant (bits 0–31) OR'd with the
  graphix tag bits (`MOVED` bit 60, `STALE` bit 61, `TAINT` bit 62;
  `tval.rs` reserves the top byte as `TAG_MASK`). `MOVED` marks a quiet
  production whose consumers must recompute and is never treated as a
  fire; kernels propagate it alongside `TAINT`. Disc 0 is never a real
  value — it is the pending sentinel, and `(0, 0)` is the uniform abort
  return.
- `payload` = the genuine `Value` payload word for that disc:
  - scalars: the value bits, widened per `pack_value_to_u64` (signed
    ints sign-extend, unsigned zero-extend, floats bit-cast;
    `scalar_to_payload_i64` is the CLIF twin);
  - arrays / tuples / structs: the `ValArray` bits — a
    `#[repr(transparent)]` one-word thin-Arc handle. There is no box:
    the word IS the handle, identical to `Value::Array`'s payload;
  - strings: the `ArcStr` bits (identical to `Value::String`'s
    payload);
  <!-- CR claude for claude: [doc-drift/low] The end of this item says arithmetic takes
  scalars only, so a varint or a union operand keeps its operator in the node-walk.
  Varint and decimal arithmetic compiles: `emit_arith_node` and
  `emit_checked_arith_node` send those operands to `emit_value_arith_node`, which calls
  the Value helpers, and `#[native]` accepts `+`, `*`, `/` and `+?` over them. A union
  operand never reaches fusion, because the check refuses arithmetic over two numeric
  types. Replace the sentence with that. probe:
  design/review-2026-12-26/repro/f-abi-value-arith-fuses.gx Also reported as
  (f-helpers-03) with f-helpers-value-arith-fuses.gx. (f-abi-03) -->
  - variant / nullable / bare-value shapes: the `Value` payload word.
    A bare value is anything without a register or composite form: a
    map, an error, an abstract, a list, a datetime/duration/bytes, a
    varint (`v32`/`z32`/`v64`/`z64`), a decimal, a union of several
    primitives (`[i64, f64]`, `Number`), whose arms merge by the same
    boxing a scalar gets at any value seam, and any other union of
    encoded members (`` [`A, `B, null] ``, `` [{x: i64}, `N] ``,
    `[List<i64>, Array<i64>]`), which the members' tags and kind
    markers tell apart. A member naming a union (`[L, `Y]` over
    `type L = [`A, `X]`) freezes as the members it expands to, merged
    as the written flat union's are (`kernel_abi::Freeze`). A select over a primitive union tests the
    value's tag against each primitive of an arm's predicate; over
    another union, a written type test is the value's own test
    (`graphix_value_is_a`). Arithmetic takes scalars only, so a varint or a union
    operand keeps its operator in the node-walk.

Every kernel returns two words. Because every seam
pair IS a tagged `Value`, the runtime decodes every kernel result
through one arm (`TagValue::from_raw`), a callee's TAINT/STALE/MOVED travels
in-band in the disc, and a producer whose static type disagrees with a
consumer's cannot manufacture a mis-encoded word: the encoding is the
same on both sides by construction.

## Why

Inference can widen an expression's static type at a consumer (for
example, a callee returning `string` into a union-typed caller), so
producer and consumer at a seam do not always share one static type.
Fixing a single encoding across every seam makes producer and consumer
agree by construction, leaving only scalar widening at memory seams and
debug assertions.

Using the one-word `ValArray` handle directly (rather than a boxed
pointer) also makes composite entry clones, cross-kernel composite args,
and borrowed→owned conversions bare refcount bumps with no allocation.

## Register classes are not encoding

Interior to a kernel, scalars live in native CLIF registers (F64 in FP
registers, I32 as I32). Cross-kernel CLIF calls keep native register
classes for scalar payload words — the BITS are the Value encoding
either way; only memory seams (the wrapper's flat `u64` slot buffer,
the runtime packer) see the widened form. The wrapper widens scalar
results on store and narrow-loads scalar params on entry, which is
sound because the packer stores the sign/zero-extended Value form.

## Ownership discipline

The one-word composite/string handle follows the discipline the box
had, minus the allocation:

- OWNED bits are produced by finalize / clone / consuming helpers, and
  dropped exactly once (`graphix_valarray_drop`, `graphix_arcstr_drop`)
  or transferred (a consuming helper, a return, a call-arg drop).
- BORROWED bits are a read of an existing local/param/slot — the same
  word, no refcount bump; the borrower must not drop. Tracked at emit
  time by `CompositeSource::{Owned, Borrowed}`;
  `ensure_owned_composite_src` converts by a bare refcount bump
  (`graphix_valarray_clone(bits) -> bits`).
- Helper extern signatures use `u64` for handle words: `ValArray`/
  `ArcStr` have NonNull niches, so a typed parameter holding the 0
  sentinel would be UB at the boundary — helpers assert non-zero and
  transmute internally.
- Placeholders (the taint channel's shape-safe stand-ins) are owned
  clones of a static EMPTY array / empty `ArcStr`; dropping one is a
  refcount decrement on a static that never reaches zero.
- Checked narrowing stays: `graphix_value_into_array(_borrowed)`
  (Value pair → array bits) panics on a non-Array to guard against a
  codegen bug; the emitter (`emit_qop_node` in `emit/flow.rs`) routes
  any tainted inner to the placeholder path before either helper is
  called.
