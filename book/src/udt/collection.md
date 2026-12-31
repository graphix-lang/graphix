# Implementing Collection

The built-in collections implement [`Collection`](./traits.md#constructor-traits-collection)
through compiler intrinsics, and those aren't going anywhere — they
are the fastest path for `Array` and `Map`. But the trait needs only
three methods, and all three are ordinary Graphix: any structure you
can fold, you can give the whole collection API. This chapter is the
reference for what those implementations look like written out, and
what they cost.

## The operations as loops

Over an array-backed structure, the operations are index tail
recursions, compiled to a native loop:

```graphix
{{#include ../examples/collection/native_array_ops.gx}}
```

`fold` is the primitive; the hand-written loop pays its own bounds
check, `$` and select per element, so it runs several times slower
than the intrinsic. `find` as a loop *stops at the match*, an early
exit the fold-derived default cannot express. That is what a
`Collection` implementation for your own type gains; against Array's
intrinsic, which is faster per element and forks across cores, the
loop wins only when the hit is near the front. `map` by construction
over the length runs close to the intrinsic.

## flat_map without the quadratic

The tempting derivation — fold with `array::concat` — copies the
accumulator on every step and is O(n²) by construction. Cons onto a
`List` instead and finish with one reverse walk:

```graphix
{{#include ../examples/collection/native_flat_map.gx}}
```

This is linear, and the nested fold fuses into one kernel with the
outer loop — about 3.5x the intrinsic, all of it the per-element
`Cons` construction.

## A full implementation for your own type

A program-defined linear (or tree) structure implements the three
required methods as natural recursions over its constructors and
inherits `map`, `filter`, `find`, `find_map`, `len`, and the remaining
defaults (`is_empty`, `contains`, `all`, `exists`, `count`, `sum`,
`product`, `min`, `max`, `to_array`):

```graphix
{{#include ../examples/collection/cons_list.gx}}
```

Under the JIT, the tail-recursive `fold_l` compiles to a native loop over
the conses, and the value-building recursions (`filter_map_l`,
`append_l`) compile to native recursive calls (a frame per element; only
the node-walk keeps a retained activation per element, for `fold_l` too)
— see [Recursion](../functions/recursion.md). This shape is not a toy: the
same spelling over the built-in `List` — written with list patterns,
`[<>]` and `[<x, rest..>]` — runs *faster* than the list fold
intrinsic at 100k elements (the intrinsic pays a
convert-to-array boundary; the recursion just walks the conses).

The measured comparisons behind the numbers above live in
`bench/collection/README.md` in the Graphix repository, one row per
operation and derivation, re-run as the compiler moves.
