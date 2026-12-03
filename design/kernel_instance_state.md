# Per-kernel-instance state (the firing-exactness wire slots)

Status: built 2026-07-03 (per-slot chains 2026-07-15, per-call-site
blocks 2026-07-16, per-activation trees 2026-08, slot-root chains
2026-11); reduced to firing bookkeeping only by strict fusion 2026-09-01
Pins: `lang/functions.rs` `hof_const_body_prev_len`,
`lang/select.rs` `guard_fire_emits_unchanged_selection`,
`guard_fire_emits_in_loop`,
`lib_tests/lift.rs` `fused_recursion_sheds_unreached_blocks`,
`lib_tests/tree_recursion.rs` (slot-root chains),
`findings/firing-jul2026/`, `findings/select-slot-memory-jul2026/`,
`findings/recursive-activation-blocks-aug2026/`

## The problem

A fused kernel is a pure function of its inputs — deliberately. But one
node-walk FIRING rule is not a function of the current cycle's inputs;
it compares against the previous invocation:

**HOF resize detection.** `MapQ::update` emits iff a slot fired, or the
source fired and the collection resized or is EMPTY, and `resized`
compares the source length against the previous cycle's. A stateless
approximation — "source fired ∨ any slot body fired" — over-fires on a
same-length source event whose slot bodies are all quiet (a map with a
constant callback body re-emits per source fire where the node-walk
emits once). Suppressing the source-fired term without length memory
would UNDER-fire instead: a shrink with an unchanged prefix emits in the
node-walk purely because the fired source resized — wrong values, worse
than duplicate fires.

It needs one word of memory that survives across kernel invocations
and belongs to the kernel instance — never a selection.
Under strict fusion (`strict_fusion.md`), beside this firing-bookkeeping
word, a fused collection loop may also hold a semantically transparent
per-instance result cache (`SiteLeaf::loop_cache()`, keyed on the 62-bit
monotonic `run_gen` in slot 0 and invalidated on birth, wake, source or
capture fires/moves, `taint_mask` changes, skipped arms, aborts, or
under tail loops) so a standing collection loop runs in O(1) when an
unrelated sibling input fires. A select claims no word (a selection is
derived fresh from the present scrutinee every invocation, organic
firing), there is no replay cache, no DynCall site identity, no arm-lift
re-seed. A kernel with `state_words == 0` and no site layout is
bit-for-bit the pure function of its inputs.

## Zero means "no previous"

Every buffer described below is zero-initialized and every consumer
stores `value + 1`, so a fresh buffer reads as "no previous
observation" and init semantics fall out of the zeroing without
touching the init flag:

- *prev-length word*: stores `len + 1`; `resized := word != len + 1`
  (the first arrival counts as resized). The exact rule is `fires :=
  any_slot_fired ∨ (source_fired ∧ (resized ∨ empty))`, and for a loop
  that gives back the source's elements (a filter, a find) the source's
  fire alone; a resize under a quiet source is a quiet result that moved
  (`Tag::MOVED`). `SlotFlags` (`emit/scaffold.rs`) folds it into the
  loop's STALE and MOVED bits. A TAINTED source is never a resize and
  forgets the length (the word takes the `FORGOT` bit, so the source's
  return is one) but not the slots; the result is its bottom, moved
  where the source moved. A new slot is entered, not born: its iteration
  runs under the kernel's own born flag, so a constant in the loop body
  fires in a new slot only in a birth (`bind_driven_bodies.md`), and a
  fold's new slot takes its accumulator with its feeder's own tag
  (`init` for slot 0, the slot before it for the rest).

A cross-kernel call passes the callee the caller's context word
(`emit::call::emit_callee_context_word`): a call site's first use is an
entry, and no word records it.

## The three identity coordinates

The node-walk gives a HOF node an instance per region instance, per
collection slot (an inner MapQ per outer slot), and per call site
(every CallSite owns its own Apply). A prev-length word must have the
same multiplicity or it aliases: two slots with different lengths
sharing one word would thrash. The storage is one coordinate at a time,
and a new emission context only has to say which coordinates it adds.

### Region instance: wire slot 1

The kernel ABI's four leading cycle-context words (`CTX_WIRE_SLOTS = 4`,
`kernel_abi.rs`: slot 0 context word + 62-bit `run_gen`, slot 1
`state: *mut u64`, slot 2 call-site block pointer, slot 3
`region_inputs_ptr` pointing to the region's staged external inputs
followed by `capture_slots` parent-body `let` captures so callees read
region captures directly as `ValueVar::borrowed` with O(1) arity) carry
in slot 1 a pointer to a zeroed `Box<[u64]>` owned by the runtime
`FusedKernel` node (null when the kernel claimed none). A root-body emission site claims the next index
from a counter (`BodyCx::claim_word`) and emits loads/stores at
`state + 8*idx`; the final count is `KernelSig.state_words`. Claims are
ordinary emission code — a context slot, not an IR. Only the region
parent's ROOT body claims from this channel. A callee claims from its
site channel, which separates call sites. `claim_word` requires depth
zero: inside a scaffold loop, one static word cannot hold per-slot memory
and the caller must address the current slot's word.

### Loop ordinal: per-slot chains behind one word

A nested collection loop inside a scaffold loop is one HOF instance PER
OUTER SLOT in the node-walk, so its prev-length word needs one word per
ordinal, whatever its source (a source bound outside the loop is still
observed fresh by a new slot). No word in a loop is shared across its iterations. The table lives behind an ordinary claimed word: the enclosing
loop's PREHEADER (which runs at `loop_depth == 0`, where a static claim
is legal) claims one word per nested-loop site in its body and hands it
to `graphix_slot_state_table(word, len, valid, own_levels, leaf)`. The
word owns a boxed `Vec<u64>`, resized to the loop length with PREFIX
RETENTION — shrink truncates, regrow re-creates fresh zeroed slots —
the interpreted MapQ slot lifecycle. A tainted source skips the logical
resize and grows only as an in-bounds guard.

The trick RECURSES for arbitrary nesting: a directory table's entry is
itself an owning word for the next level. A site at depth D gets one
static anchor word (`claim_anchor`: a directory word
is per-instance, its per-slot content lives in the heap structure), and
each enclosing frame contributes one directory ensure sized by that
frame's `len`, gated by that frame's source taint, indexed by that
frame's current ordinal; the chain ends in a leaf table with one word
per slot. Truncation at any level frees the dropped subtrees
(`free_slot_chain`, shared with `FusedKernel::drop`); regrow re-creates
fresh — ragged inner lengths for free. The chain is emitted at the
nested preheader, once per enclosing iteration, so ensure calls follow
the loop structure's natural cost. `BodyCx::open_slot_tables` pushes a
`SlotTableFrame { depth, idx_var, tables }` (always, possibly empty);
`slot_word(site)` answers `table + i*8` when the site is emitted
at exactly the frame's depth; `close_slot_tables` pops after body
emission. The claimed anchors are recorded on
`WrappedKernel::slot_table_words` so `FusedKernel::drop` frees them;
`sleep` never touches them (a slot chain is per-position semantic
state, per-key in a map's loop, and survives pause).

### A map's slots: a row a key

A slot of a loop over a map is its key, in both engines
(`design/collection_intrinsics.md`), so what a fused loop keeps for a
slot must follow the key when other keys come and go. The loop's tables
are therefore indexed by ROW, not by position, and a key keeps its row
while it is in the map. `BodyCx::claim_keyed` claims three more words in
the loop's preheader, each reached through the enclosing loops as a
slot chain is:

- the map of the run before, held as a Value;
- the key rows (`SiteLeaf::keys`): a flag (`KEY_FREE`, `KEY_LIVE`,
  `KEY_SPENT`) and the key's two words a row;
- the rows the slots held, in key order.

`graphix_walk_keyed` gives each slot of this run its row
(`Walked::rows`, a word a slot, `ROW_NEW` set where the key was not held
the run before) and answers how many rows the tables need:

- A first run holds the map and gives slot `i` row `i`, new.
- The same map (the same words) keeps every row: no key is read.
- Another map is compared with the key rows pairwise, by words first.
  Where every key stands, the rows stand. Otherwise the two are merged
  in key order: a kept key keeps its row, a key that left spends its
  row, a new key takes a free row or a new one, and trailing free rows
  are dropped.

The key rows and the order are made by the first run to meet another
map, from the map it held: a loop that only ever sees one map copies no
key. A bottom source changes nothing: its slots pause.

The loop's frame carries the slot's row as its ordinal
(`SlotTableFrame::idx_var`, set each iteration by `scaffold::Rows`) and
the row count as its length, so everything below it (nested chains,
callee blocks, slot roots, a nested keyed loop's own three words) follows
the key with no code of its own. A spent row
keeps what the tables hold for it until the loop's exit, where
`emit_slot_truncates` clears each table's spent rows
(`graphix_slot_rows_reset`: a directory row frees its chain, a leaf row
its blocks) and then frees the rows (`graphix_keyed_commit`); an
outlined loop does both in the parent before its chunks run, and a chunk
reads the rows the parent made (`graphix_walk_rows`).

A map's fold is keyed whatever its body keeps: a fresh slot keeps its
feeder's accumulator tag, and where a kept key stands at another slot
than it did (`graphix_walk_reseated`), `scaffold::reseat_acc_disc` marks
a quiet carried accumulator `MOVED` so downstream readers recompute
without firing, as the node-walk delivers it. Any other loop
over a map is keyed only where its body keeps something a slot
(`BodyCx::keeps_slot_state`: a nested loop, a call whose callee takes a
block, a self-call). Arrays and lists stay positional.

What it costs a fold over 100,000 entries, an entry: under 1 ns on a
first run and over the same map (the row word), and one more walk of the
keys, about 2.7 ns, over another map.

### Call site: wire slot 2

One compiled callee body is shared across call sites where the
node-walk instantiates per site. Slot 2 carries the per-call-site block
pointer, uniform on every kernel signature:

- **The callee declares its layout.** A callee body claims from the
  site channel: prev-length words at its root level take words directly
  (`claim_word`), and its loop chains ANCHOR in the block
  (`claim_anchor`). The count, anchors and the words rooting
  per-activation trees are the kernel's `SiteLayout`, recorded at
  definition. A region's fresh callee bodies are emitted in a
  depth-first postorder over their static call edges (`jit::def_order`:
  callees first, the parent last) so callers read their callees'
  layouts. A still-missing layout marks a recursive back-edge: a self-call
  roots a per-activation block tree; a mutual edge de-fuses. Only a callee
  that claims no words receives a null block.
- **The caller supplies the storage** (`emit_site_block`). At a root
  call site: a contiguous run in the caller's own space — instance
  words in a parent (the callee's anchors translate into the parent's
  `slot_table_words`), site words in a callee (anchors translate into
  ITS layout — the composition recurses through callee-of-callee). At
  an in-loop call site: one block per slot coordinate, the leaf of an
  owning chain over all open frames with `words` stride per slot — a
  plain leaf when the callee has no anchors, else a `SiteLeaf`-described
  block leaf (`graphix_slot_state_blocks`) whose in-block anchors the
  resize helper and `free_slot_chain` walk recursively, so a callee with
  a nested loop called from inside a loop frees exactly.
- **Channel ownership determines whether a base can be null.** The wrapper
  packs 0 in a region parent's site slot, which the parent never claims.
  A callee claiming site words receives an allocated block, including
  self-call activations. Claiming a site word asserts that its base is
  non-null. Loop firing always uses the instance's previous length; no
  approximation without instance memory is valid.

A region parent has no kernel caller and claims only state words, so its
site block is always null.

### Activation: per-activation block trees

A self-call cannot use a statically carved block: activations at
different depths are distinct instances with distinct histories, and a
depth-indexed chain would alias them across cycles. Each self-call site
owns a root word in the CALLER's block; `graphix_site_child_block(word,
desc)` allocates the callee's block on first use (sized from the
callee's `KernelSig::site_block_words`, because a self-call's size is its own
body's, unknown while that body is still emitting) and retains it —
one `SelfBlock` per activation, self-similar since only self-calls take
this path (mutual recursion de-fuses at the static call edge). Callee
kernels define in topological order over the recorded call edges; a
callee defined after its caller would run below a recursion with no
interior memory.

**Shrink = delete**, the JIT twin of the interp's activation delete
(`recursive_activations.md` §2): each `FusedKernel` invocation bumps a
generation and every reached activation block is stamped with it; after
the run, if the reach count fell below the live tree size, the
`state`/`site` `SelfBlock` trees are walked and every subtree not
stamped current is freed, its source word nulled so `FusedKernel::drop`
never double-frees. A tree's `ActivationLayout` names everything a
block owns (its slot chains, other kernels' trees nested in it, its
child activations) and a per-slot block's `SiteLeaf` names its trees as
well as its chains, so every free, shed, truncated or dropped, walks the
whole of it. The walk is gated on the count (a stable or growing
recursion pays only the counter) and written in safe Rust rather than
emitted CLIF — the reclaim is transparent to the differential, so the
pointer walk lives where ASAN can see it. Both tree walks
(`free_self_block_tree` and the reclaim) are explicit worklists, per
the stack discipline: they recurse one frame per activation otherwise,
and depth is unbounded.

### Activation roots in a loop: slot-root chains

A collection callback the kernel runs inline in a recursive function's
body may call that function (`|a, x| a + k(x)` in a fold in `k`, a
tree's `array::map(children, |c| t(c))`): the call is the body's own
self-call (`analysis::mark_recursion` counts an edge from a callback a
loop runs inline, through any nesting of them, to the instance whose body
holds it as that instance's self edge), made from a loop slot. In the
node-walk each slot's callback instance holds its own activation, so the
JIT's root word must be the slot's, never one shared by the slots.

- **The leaf.** A self-call at loop depth `d` claims, in the body's
  site channel, the anchor of a slot chain of `d - 1` directory levels
  over a leaf of one word per slot (`BodyCx::claim_slot_roots`); each
  leaf word roots a child activation as a depth-0 self-call's word does
  (`graphix_site_child_block`). The activation layout names the anchor
  as a `SlotRoots { rel, own_levels }` beside `slots`: "the root words at
  this chain's leaf hold children of this same layout".
- **Who owns the words.** The activation block that holds the anchor
  owns the chain and every tree its leaf roots; a slot owns its root
  word, so its activation and everything under it. A layout cannot hold
  itself through `Arc`s, so inside the layout the chain carries no
  `SiteLeaf`: `free_self_block_tree` frees its tables and pushes each
  root onto its own worklist with the layout it is walking, and the
  reclaim visits each root of a kept block the same way, so both walks
  stay iterative whatever the depth.
- **A slot's deletion.** The chain's truncate record and every directory
  ensure pass the body's child-roots leaf (`SiteLeaf::child_roots`:
  stride 1, its word 0 rooting a tree of the body's layout), so a shrink
  frees the dropped slots' trees through `free_blocks` as it frees a
  callee's. The layout is final only when emission ends, so emission
  passes a stand-in leaf, shared with the body's chunks, and
  `compile_into_function` names the real one in every constant of the
  body and its chunks before the record is built (`resolve_child_roots`).
- **Outside the activation.** The body's `SiteLayout` lists each chain
  as an ordinary anchor whose leaf is that child-roots leaf, so a caller
  that carves the block (a root call, an in-loop call, a parent's state)
  frees, sheds and truncates it with the walks it already has.
- **Images.** The child-roots leaf is a `SiteLeaf` like any other, its
  code constant and the callers' anchors one image object; the layout
  writes its `slot_roots` beside `slots`.
- **Chunks.** A top-level map-family loop runs as chunks, each handed
  the body's locals its iteration reads (`scaffold::loop_body`): the
  bindings its nodes read and the captures of every kernel a call there
  makes, which the call forwards. A self-call's callee is no node of the
  iteration, so its captures are named from the kernel's own
  (`BodyCx::called_kernel`), as are those of the kernel a nested loop's
  slots call where its callback is a bare name.
- **A bare callback.** A collection whose callback is the recursion's
  own name (`array::map(children, t)` in `t`) has no callback instance:
  its prototype is the recursion's self-call, sharing the instance still
  checking where it resolved (`CallSite::shares_instance`). Its slots
  make that call over their elements, as `|c| t(c)`'s do. The analysis
  counts the collection's own instance as run inline in the holder of
  its call (`inline_holders`) and takes the self binding from the
  collection call's argument (`recursion_names`); discovery records the
  prototype under its id and that binding (`fusion::LambdaSites`), since
  every instance of a collection shares its prototype's id, where the
  recursion is a holder or the region's own; emission binds the element
  under the prototype's argument and
  emits the prototype call, which `BodyCx::own_call` reads as named by
  that argument while the loop is built (`LowerCtx::recursion_call`).
  The node-walk is untouched: its slots call the definition the
  prototype resolved to (`CallKind::slot`).
- **A shared bare callback.** A collection call nested in its own
  callback with the same callback (`array::map([n - 1], k)` in `k` under
  `array::map(xs, k)`) reaches the collection with the outer call's
  identity: it is the outer collection instance's self-call and has no
  loop of its own, while the outer instance's prototype holds the
  recursion's instance. Discovery keeps the region's collection
  instances (`fusion::Loops`), and the call runs the loop of the one it
  shares (`CallSite::shared_loop_callback`), its slots making the
  prototype's call of the recursion it names, as a bare callback's do;
  the analysis counts that instance as run inline in the call's holder,
  and the prototype's call, which holds its callee, is the kernel's own
  call while the loop is built (`BodyCx::loop_own_call`). Emission reads
  the instance from the region's loops by the call's static target
  (`BodyCx::shared_loop`), so a body fused where the outer collection is
  out of reach (an instance body of its own) does not fuse the call.

## What this is not

Not a mutable-state channel for user programs (`<-` is the only
cross-cycle mutation, and a connect node-walks), not a second
bottom/taint channel, and not selection memory. The words carry firing
bookkeeping (plus the semantically transparent `SiteLeaf::loop_cache()`
for standing fused loops), invisible to value semantics. Wire slot 3 now
carries `region_inputs_ptr` (the region's capture array, keeping
transitive callee arity O(1)); the former derivation-changed bit died
with the organic-firing ruling — firing needs no recursion machinery —
and the selection words, DynCall identity words and arm-lift re-seed died
with strict fusion.
