# Compiler-owned collection intrinsics

Status: built 2026-07-13 (List/Map lowering 2026-07-14)
Pins: `stdlib/graphix-tests/src/lang/collection.rs`
(`nested_same_intrinsic`, `nested_map_in_map`, `user_hof_nested`,
`filter_map_total_callback`, `filter_map_keep_unwraps_fused`, the
`collection_bodies_*` fixtures), the
Array/List/Map package suites, `findings/fold-midchain-fired-aug2026/`
Supersedes: sync_subset, sync_control, value_returning_loops,
impure_hof_fusion, composite_hof_fusion, clone_rebind_testing

Collection HOFs are language operations implemented as ordinary
compiler Nodes (`node/collection/`). They are not expressible in
Graphix source and do not pretend to be ordinary Rust builtins.

## Why they are nodes

A reactive collection HOF is not a sequential loop that happens to call
a function. It owns a live subgraph per collection position.

For `array::map(a, f)`, the first value of `a` creates one callback slot
per element. A later array of the same length feeds the existing slots.
A shorter array deletes only the suffix; a longer array preserves the
prefix and appends slots. Callback state and subscriptions therefore
survive same-length updates, and individual callback outputs keep
updating without a new array value.

`fold` has the same identity requirement plus an accumulator chain:
slot `i` feeds its held output into slot `i + 1`. Shrink, growth,
taint, sleep and deletion all have collection-specific lifecycle rules,
and a sequential block cannot infer when those live slots cease to
exist. These are graph semantics, so the node graph is their correct
abstraction level.

## Source surface

The public APIs are ordinary Graphix functions in the Array, List and
Map interfaces, and the `Collection` trait's blessed impls in core
(`recursive_activations.md` §6). A collection calls its callback with
its own positional arguments alone: a callback that defaults labels of
its own fills them at that call, whether the intrinsic's signature is
written (`array::map`) or an impl's untyped method holds the callback's
own type (`Callback::of_args`). Their implementation lambdas use
reserved marker names (`'array_map`, `'list_fold`, `'map_filter_map`,
...). During lambda construction `CollectionIntrinsic::from_name`
intercepts each marker (before the registered `BuiltIn` table —
`register_builtin` rejects them) and `GXLambda::new_collection` builds
the corresponding Node as the lambda's body. An unknown marker name is
an ordinary builtin reference.

The compiler therefore owns callback instantiation and every typecheck
phase; source, callback and accumulator binding; slot identity, prefix
retention and deletion; firing, taint, sleep and interruption; and
result construction. The packages own only their non-HOF value
operations. The List representation (a cons cell is an array of the
list marker, its head and its tail; nil is the marker alone) lives in
`graphix-types/src/list.rs`, which with `rep.rs` alone knows the
layout.

Effect inference needs no HOF special case: the node's prototype
CallSite is a normal call site, so an async callback flips the
collection lambda Async through the ordinary fixpoint.

## Interpreted semantics

`MapQ` is the shared map-shaped Node for init, map, filter, filter_map,
flat_map, find and find_map, one `(MapOp, Flavor)` pair per intrinsic.
It keeps one prototype CallSite (for typecheck, analysis and emission)
plus one live CallSite and last production per ordinal; collection
adapters (`MapCollection`) supply iteration over Array, List, Map and
integer index ranges, and the flavor builds the result. An adapter says
what a slot's call takes of its collection (`slot_args`, `slot_types`):
one element, or a map's key and value, two arguments. No callback takes
a map's entry as a pair; one that rebuilds a map answers a pair
(`split_pair`). `FoldQ` keeps one CallSite
per ordinal plus the accumulator input and the slot's last production,
which also travels the accumulator chain, a bottom included; source
changes resize the chain without recreating its retained prefix; an
empty fold returns the current initializer.
`find`/`find_map` scan every slot (a bottom predicate after the match
bottoms the find), on a map as on an array or a list: the callback is
asked of every element, and the first in order that it accepts is the
answer. A map has every traversal but init, each over its entries: its
find answers the entry as a pair (`MapCollection::found`, `make_pair`)
and its flat_map the union of the maps its slots answer, a later slot's
entry replacing an earlier one's. A callback with labeled parameters
interprets; a callback with only labeled parameters is a type error.

**A slot is a position in an array or a list, and a key in a map.** What
a slot holds (its CallSite, so everything its callback keeps, and its
last production) stays with it. An array or a list that changes keeps
its prefix: an element that leaves the middle hands each later element
the slot before it. A map that changes keeps each key's slot
(`MapCollection::kept_slots`, the old slot of each key in the new
order, or none where the keys stand as they were): `take_source`
rebuilds the slots in key order in one pass, a kept key with what it
held, a new key born, a key that left deleted, and a key that comes back
starts anew. A fold's slots are a chain, so where a map's keys moved a
kept slot may follow another than it did: every accumulator is delivered
again that cycle, `MOVED`, which recomputes and fires nothing.

**Pure callbacks share one runner instead of N slots.** When a collection
stays in the node-walk (for example because its callback calls an
`Effect::Stateless(None)` builtin such as `re::is_match` or `str::parse`,
or under `--no-fusion`), `MapQ` and `FoldQ` first build a single candidate
instance and inspect it (`inspect_pure_call`). If the callback is sync,
stateless, non-recursive, and holds no per-slot state (no escaping
references or closures, no dynamic `Deref`, no nested collections, no
stateful kernels, no raises or effects), `FoldQ` evaluates every element
on that one `PureRunner` and `MapQ` evaluates across `min(chunks,
eval_workers)` disjoint `PureRunner`s when forked — resetting local
bindings and `Select` state between elements — instead of allocating a
node graph per element. Deleting the collection or emptying it to zero
elements deletes the runner so its external reads leave `refs()`, and a
dynamic callback change rebuilds the candidate (falling back to
per-element slots if the new callback is stateful).

**Per-slot memory cost.** When a collection runs per-element node-walked
slots (because its callback cannot fuse and does not qualify for
`PureRunner` — for example, stateful, async, or escaping callbacks),
each live `Slot` owns a `CallSite`, its instantiated callback subgraph,
argument/result store entries, and slot state, costing roughly ~3 KB of
heap per element. That ~3 KB/slot baseline is the accepted cost of the
reactive per-slot node-graph model; pure callbacks avoid per-element
allocation via fusion or `PureRunner` above.

## Fusion

Collection Nodes participate in the normal distributed JIT contract:
`GXLambda::emit_clif` inline-emits a collection-bodied callee as a
native loop at the call site (`emit/scaffold.rs`), or refuses and
leaves the per-slot Node intact — the same Node then runs its canonical
interpreted semantics. Async callbacks always take that path, keeping
their subscriptions and independent state. Left intact, the node still
fuses its prototype's instance of a statically resolved callback, and
each slot's instance, right after its run-time bind, takes the kernels
that fusion built for the regions it shares with the prototype
(`fusion/share.rs`, `tail_calls_are_calls.md`). The emitter binds callback
parameters by `BindId` (tuple-destructure leaves included) and emits
the body through the normal Node emitter; scalar, String, composite,
variant, nullable and Value-shaped elements are supported where the
operation has a sound ownership rule.

Firing is `SlotFlags`: per-slot discs fold into a slots word and a
prev-length word gives exact resize detection
(`kernel_instance_state.md`) — a loop fires iff a slot fired, or the
source fired and the loop resized or is empty, or, for `filter` and
`find`, whose result reads the source's elements, the source fired
(`MapOp::reads_elements`; the JIT agrees); for the others a same-length
refresh with a quiet body does not fire, and a resize under a quiet
source is a quiet result that moved (`bind_driven_bodies.md`). Born again at a
step's run (`View::Step`), either engine has forgotten the length, so the source
counts as resized (pin: `lang::seq_await`). In a fold each
body evaluation's firing folds into the slots word and the accumulator
carry is one more firing source (it alone covers the empty-source
chain); taint rides the carry only, so an acc-ignoring callback
recovers.

**List and Map run the SAME loops, read in place.** An array is read by
index; a list or a map is walked (`scaffold::Parts::Walked`), and
nothing is copied out of it. `graphix_walk` consumes the collection
Value and answers a `Walked` (`emit_helpers.rs`): its length (a list's
from one walk of its cells, a map's known) and split points every
`SPLIT` slots (a list's cells, recorded on that walk; a map's keys,
found when a chunk first starts past one). Each loop in a function opens
a `Cursor` at its first slot (`scaffold::open_cursor`): an inline loop at
0, an outlined chunk at its `lo`, from the split point at or before it (a
map's by `range`). A slot steps the cursor and reads its parts off it,
each in the kind its type has: a list's head, a map's key and value,
and a part the callback does not name is not read. The split spacing
only positions a cursor: how a loop's slots are chunked is the cost
model's (`fusion/par_loop.rs`), as for an array. A fold whose body keeps
no per-slot state walks a list's cells with no count at all
(`FoldSrc::Cells`). The `SlotFlags` rule over the length IS the
interpreted ordinal-slot rule, since MapQ/FoldQ are collection-generic,
for an array and a list. A map's source is `Parts::Keyed`: a loop over
it that keeps anything a slot (`BodyCx::keeps_slot_state`), and every
fold over it, gives each slot a row that follows its key, and a slot is
new where its key is (`design/kernel_instance_state.md`, a map's slots).
No map loop is refused fusion for it.
`graphix_valarray_into_{list,cmap}` rebuild the result, a map's from the
pairs its callback answered; a filter keeps the parts the cursor stands
on (`graphix_cursor_keep`), a map's flat_map gathers the entries of each
slot's map (`graphix_value_buf_extend_from_map`), and a map is rebuilt
from those keys and values (`graphix_valarray_into_cmap_entries`). A
find over a walked collection takes its slot off the cursor
(`graphix_cursor_taken`), a map's entry as the pair the node-walk
answers. The fused find_map takes a callback of any value type: one that
never answers null takes the first slot. Both engines build a map
result in `node::collection::entries_to_map`. The enabling
ABI rule: a recursive type freezes to an OPAQUE LEAF (`kernel_abi::freeze_for_abi`
returns the matched, cell-filled outer ref instead of refusing), so a
List crosses kernel boundaries as a two-word Value. Fold accumulators
may be Value-shaped too (`FoldAcc::Value`): an owned two-word loop slot
whose real disc is carried whole with TAINT|STALE riding the tag bits,
so nullable max-by and map group-by folds fuse.

A `filter_map` callback returns `` [`Keep('b), null] ``: `null` drops
its element and `` `Keep(v) `` keeps `v`, null included. There is no
bare `'b` member, so the unwrap (`node::collection::kept`, which the
kernel's push helpers share) strips exactly the one layer the type has,
and a `'b` that is itself a `` `Keep `` round trips. The fused loop
(`emit_filter_map_kind`) takes any callback whose frozen return is a
two-word Value or `null`: it skips a null result and pushes the kept
element of any other through those helpers, so a callback that always
keeps, always drops or keeps through a typedef of the marker fuses as
one that does both, and the trait's `map` and `filter` defaults
(`` |x| `Keep(f(x)) ``) fuse. Each kept element is still built as a
`` `Keep `` value and then unwrapped, a cost the `map` and `filter`
intrinsics do not pay.

## Rejected alternatives

- A `sync` language subset made reactive slot lifetime implicit and
  could not express prefix retention or asynchronous callback updates.
- General `loop`/`break` semantics described sequential evaluation, not
  live collection subgraphs.
- `clone_rebind` copied compiled graphs at runtime and had to
  reconstruct binding identity, wake roots, captures and state
  ownership. Fresh CallSites owned by the collection Node make those
  relationships explicit.
- Keeping MapQ/FoldQ behind the package `BuiltIn` interface put graph
  construction and typechecking on the wrong side of the compiler
  boundary.
- Retiring the intrinsics in favour of Graphix bodies: measured and
  declined per operation (`bench/collection/README.md`,
  `recursive_activations.md` §10) — the scaffold loops are the
  predictable fast path, and only Array `map`/`filter` and Map's impl
  have a Graphix derivation at parity today.

## The rules in brief

**Collection intrinsics** (`node/collection/`,
`design/collection_intrinsics.md`): the Array/List/Map traversal HOFs
are compiler nodes (`MapQ`/`FoldQ`) built when a lambda body is a
reserved marker name (`'array_map`, …); they own callback
instantiation, slot identity, per-slot firing/taint/sleep and result
construction.
