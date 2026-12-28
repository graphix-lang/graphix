# Dense delivery

Status: built 2026-08-13
Pins: `stdlib/graphix-tests/src/lang/dense_deltas.rs` (one fixture per ruled delta below); `stdlib/graphix-tests/src/lib_tests/bottom.rs`; `graphix-fuzz/findings/dyncall-tagblind-print-aug2026/`, `module-state-callee-reactivity-aug2026/`, `dyncall-stale-arg-fired-aug2026/`, `sleep-restart-gate-aug2026/`, `sleep-preserves-caches-jul2026/`
Supersedes: `replay_frames.md` (frames and `reset_replay` are gone: `tail_calls_are_calls.md`), `pure_dataflow_plan.md` part B (sparse delivery, withdrawn)

## The model

Every awake node delivers every cycle. There is no "no production".

### The four states

`Tag` is two orthogonal event/value bits — **fired** ("this is an event")
× **bottom** ("there is no usable value"). Each half of the event bit has
stronger and weaker forms (`tval.rs`). An event is genuine (`Tag::FIRED`)
or only caught up with (`Tag::CAUGHT_UP`: a catch-up delivery, an old
event, which `await` ignores; `design/seq_blocks.md`). A constant fires
where it is born (`Tag::BORN`, `Event::constant_tag`) and says nothing of
an event's age: a value made of constants alone is new, one made of
constants and an event is as old as the event, and one made of constants
and a value that stands is an old event. A quiet production
stands (`Tag::STALE`) or moved (`Tag::MOVED`: a resume or entry recomputed
its value, and consumers must recompute from it;
`design/bind_driven_bodies.md`, "5. How both engines compute it"):

| state | meaning |
|---|---|
| `Fired(v)` | an event carrying a value |
| `Stale(v)` | present, not an event — the value channel (with `MOVED` when consumers must recompute) |
| `FreshBottom` | the computation produced nothing THIS cycle (1/0 just happened) — an event with no value |
| `StaleBottom` | a standing bottom, nothing new; includes the phantom "never produced" (with `MOVED` when a quiet bottom changed) |

One join rule holds over consumed inputs, `Tag::join`: a bottom anywhere
bottoms, and the strongest firing wins, `FIRED` over `CAUGHT_UP` over
`MOVED` over `STALE`. `BORN` joins as `CAUGHT_UP` with every firing but
itself, so it means "made of constants alone". A production whose fire
does not count (a loop's source that kept its length) still takes the mark
off (`Tag::uncounted`). `MOVED` is an event to no reader (`Tag::triggers`
and kernel fire tests ignore it).

The five firings are stored so that the strongest of two is their AND:
each of `FIRED`, `CAUGHT_UP`, `MOVED` and `STALE` has the bits of the one
before it and one more, and `BORN` has a bit no other has. Bottom is an OR, so a
join is one OR and one AND, in a kernel as in the node-walk; it is on
every operator of every native loop, and nothing in it encodes or decodes.
A join starts from every bit (`Tag::IDENTITY`, `abi::FIRING`), which is no
production's tag.

| firing | not genuine (bit 59) | constant (bit 58) | stale (bit 61) | unmoved (bit 60) |
|---|---|---|---|---|
| `FIRED` | | | | |
| `CAUGHT_UP` | x | | | |
| `BORN` | x | x | | |
| `MOVED` | x | | x | |
| `STALE` | x | | x | x |

No other pattern is a tag (`Tag::from_bits`; `TagValue::tag` asserts it in
a debug build), so an emitter writes a whole firing (`abi::QUIET`,
`MOVED`, `CAUGHT_UP`) and never one of the bits. `TAINT` is bit 62. A
fresh bottom is fired+bottom, which is exactly the bare `TAINT` disc the
CLIF emitters mint at div0, `?`-errors and missing params; a standing
bottom is `TAINT|QUIET`.

Force points: an output becomes an event iff fired ∧ ¬bottom. The
runtime boundary (`do_cycle` in `graphix-compiler/src/rt/`) is the sole dense→event
filter. `?`/`$` and unchecked arithmetic log on FreshBottom consumption
only, at every depth (no depth-0 exemption: an n-iteration loop over a
fired error logs n times; standing bottoms never log).

### The signature

```rust
fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue
```

A borrowed production, no `Option` (the event is `ctx.event`). Every
computing node owns one
production slot — the RESIDENT is the return slot, initialised to the
bottom-tagged phantom (`TagValue::phantom()`; `never()`, never-produced
and pre-first-value async sources are all this one state). A quiet
cycle downgrades the slot's tag to Stale in place (`resident.ride()`);
triggered inputs recompute into it. `Bind::update` returns the phantom;
a `Block` without `let`s, catches, or forking forwards its last child's
borrow (a module block returns the phantom), while one with a `let`,
catch, or fork returns its own `resident` cloned from its last child's
production. `Apply::update` has the
same shape plus `from: &mut [Node]`. There is no clone cost over the sparse form:
clones occur only at genuine store points (store writes, composite
builds, the FFI staging copy).

### TagView — the one consumption API

```rust
pub enum TagView<'a> { Fired(&'a TagValue), Stale(&'a TagValue), FreshBottom, StaleBottom }
impl TagValue { pub fn view(&self) -> TagView<'_> }
```

Exhaustive matches are the rule, compiler and stdlib alike. The payload
refs are `&TagValue` because the tag rides the disc's upper byte — no
untagged `Value` exists at any address to lend; value access goes
through the masking APIs (`with_value`/`value_cloned`). Bottom variants
carry nothing. The raw bit accessors are the JIT boundary's
(`pub(crate)`, disc packing in `fusion/`).

### The persistent store

`GXRt`'s store (reached through `RtView::store_get`/`store_value`) maps
each `BindId` to `(TagValue, Stamp)`: the production
and cycle stamp of every bound variable's last delivery, maintained at
delivery so a primed read can never observe a value ahead of the
delivery stream. Producers write on genuine production only —
including bottom: the store keeps an at-rest bottom and does NOT retain
the pre-bottom value (`RtView::store_value` answers `None` for a bottomed
bind). A reader interprets `stamp == cycle()` as delivered this cycle
(the entry's tag), an older stamp as Stale (StaleBottom for a bottom
entry), absence as the phantom. `store_insert_standing` keeps the
stamp of the entry it replaces, or stamps it as an earlier cycle when
that entry is absent or this cycle's — value-channel maintenance that is
deliberately not a delivery (`ByRef`'s seed, a formal seeded standing).

A node's production to a binding is delivered through
`ExecCtx::deliver`: a let's publication, a reference cell's, a module's
trait-default method relayed to its impl's binding, a select's pattern binds, a call's
fired formals, a collection's elements and accumulators, the seq
machine's `pc`, a runtime write (`GX::deliver`). It puts the production
into the event; a fire is stored as the event holds it (a value Fired, a
bottom FreshBottom), stamped this cycle; a quiet production stands
(`store_insert_standing`) with the stamp of the binding's last fire,
since nothing fired (a `let` republished at its wake, a stale
scrutinee's binds, a trait default relayed quietly, a collection's
element or a fold's accumulator delivered stale). No reader is owed a
fire for one, a seq step's catch-up scope, which dates by write stamp,
included (`wake::owed`). A quiet production that moved (`Tag::MOVED`: a
resume or an entry recomputed it) is stored as a fire is, stamped this
cycle with its readers' boundaries marked, and is a fire to no reader:
each recomputes from it, quietly (`design/bind_driven_bodies.md`, the
moved mark; a seq step's catch-up scope dates it as a write). Its `Notify`
says whether a fire also
schedules the roots that read the binding (`Roots`: a let, a reference
cell, a module's val, `pc`, a runtime write) or only the walk's readers
(`Walk`: binds read inside their own root).

Three fires go into the event alone and are never stored: the wake
re-raise of a write to a seq machine's own name that the store already
holds (`Bind::reraise_writes_while_asleep`), the seq tracker's inject of
a standing value (`wake::inject`), and a priming of a reloaded module's
fresh body from the store. A fresh callee's quiet arguments and
defaults stand (`publish_production`'s `QuietAtRoot::Stand`), as
`ByRef`'s seed does. An error raised to a catch is stored as any write is
(`error::deliver_error`): delivered (`Walk`) the cycle it was raised
where the handler is in the raise's root and nothing was delivered to it
yet this cycle, else a runtime write, so a reader the handler builds
after the raise reads it. Nothing raises it again for a body that slept
through it: no fire is kept for a body that does not run.

Four writes go to the store alone and put nothing in the event: a
quiet formal's seed (`publish_production`'s `QuietAtRoot::Stand`), a
reference cell's quiet seed under an init view (`ByRef::publish`), a
fold's quiet accumulator when its slots do not read their accumulators
anew, each standing (`store_insert_standing`), and a reference cell's
bottom where its place has no element or its read fails
(`ByRef::bottom_mirror`), a FreshBottom stamped this cycle.

`event.variables` is the OVERLAY, not the store: same-cycle transient
deliveries (select arm binds, call-site formal publishes). Reads fall
through it to the store (`node::read_var`).

### The three laws

**R1 — recompute.** A node's resident equals its function over its
inputs' current values after every update; the tag plane is the join.
A node may skip the recompute and Stale-downgrade in place when no
consumed input triggered (Fired|FreshBottom), valid only where "Stale ⇒
payload unchanged since the last recompute" holds: an awake node. The
first update after a sleep recomputes (`design/sleep_and_wake.md`). The
uniform gate is `dense_gate!` (`node/mod.rs`): bottom in ⇒ bottom out
(FreshBottom iff a delivery triggered); otherwise ride unless `trig ∨
moved ∨ bottom-resident ∨ woke`. `node::gather` is the per-child join
accumulator every composite uses.

**R2 — read-side init.** There are no FIRED backfills. One rule at the
store read: a reader under a birth (`event.view`, `View::Birth`), the
cycle in which a program's values leave bottom (`organic_firing.md`),
interprets a standing entry as Fired; otherwise as Stale. A wake or a
step (`View::wake`: `Wake`, `Step`) is NOT a birth: standing entries
read Stale under it, though constants fire in a step (`View::born`). A
body's entry (an arm, a slot, an activation) reads as a wake does
(`ExecCtx::enter_body`).

**R3 — bottom propagates.** Consuming a bottom bottoms the production,
uniformly, including builtin argument seams: a bottomed argument makes
the wrapper produce bottom for the invocation without calling `eval`
(`CachedVals::any_bottom` → `TagValue::bottom_null(triggering)`).
Bottom never reaches builtin authors. There are no seam registers and
no consumer-side rides. The legitimate rides are DESIGNATED semantic
memory owned by the riding node — `Held` (`node/mod.rs`) at exactly
three sites: the select scrutinee (binds and re-matches read the held
value; a bottom scrutinee still bottoms the select — `design/
activation_state.md`), a pattern guard's truth (`is_match` takes
`&self` and cannot consume the guard's production), and `~`'s argument
(sample its current value: a trigger that finds the RHS bottom banks
one payment, even after an earlier value, and pays when the RHS returns;
`~!` produces bottom instead and banks nothing).
The fourth designated ride is the sample's output while its trigger
does not fire, including a bottom trigger: both `~` and `~!` retain the
last output. A banked payment may still fire when the argument arrives.
In dataflow terms these are the language's `pre`/`fby`, not ambient
cache behaviour.

### The north star

"Try to live with a clean dataflow semantics before we pollute it with
hacks to make it look more normal" (Eric, 2026-08-11). The value plane
is classic dataflow — every edge carries a value every cycle, a total
valuation, the spreadsheet law R1 — and the event-driven character is
reduced from an architecture to one annotation, the fired bit, which
survives because firing is observable in the language (effects,
`count`, `~`, select).

## A fire the walk passed

A cycle walks its roots in compile order and each block's statements in
text order, so a binding's fire (a `Roots` or a `Walk` delivery) reaches
in its cycle only the readers the walk has not passed. A reader can sit
before its producer only through a function value (`let r = h(1)` above
`let w` with `h <- |x| x + w`; the function may capture a formal or a
pattern bind as well as a `let`), a reference (`*r`, and the reference a
`*p <- v` writes through), an earlier REPL input or a reloaded module. Such
a reader takes the fire in the next cycle, as a write lands, and no
other reader does (Eric, 2026-11-03): a reader before its producer runs
a cycle behind, nothing runs twice in a cycle, and a forward reader is
unchanged.

- At the delivery (`ExecCtx::deliver`, `RtView::store_fire`, in the one
  pass over the readers that marks their boundaries) each reader in the
  root being updated that the walk has passed is recorded (`RtView::late_var` / `GXRt::late`): one
  whose boundary, or the nearest boundary around it the walk reached
  this cycle, does not hold the walk's own (`Reader::passed_by`, over the
  boundaries' `visited` stamps; a reader with no boundary the walk
  reached is ahead). The judgment keeps nothing between readers or fires:
  a walk reaches a boundary only inside its parent, so the boundaries a
  cycle visited are closed upward, and each boundary carries a skew-binary
  jump pointer (an ancestor, Myers' random-access lists), so both climbs,
  the reader's to the innermost visited boundary around it and the walk's
  to that boundary's depth, take steps logarithmic in the depth, whatever
  the number of fires or readers. A binding with a reader in another root is noted
  (`RtView::produced_var` / `GXRt::produced`), and after each root's update the runtime records the
  readers in earlier roots of what it fired and schedules the roots after
  it that read it, which a `Walk` delivery does not schedule itself
  (`GX::readers_in_other_roots`).
- As the next cycle starts, after the writes land, each recorded reader's
  root is scheduled and its boundary marked (`GX::deliver_late`) unless a
  write delivered the binding in that cycle, and `Event::late` holds the
  fire for those readers alone: `Ref` and `Deref` read it through
  `read_var_by`, and `ConnectDeref` its reference through `late_fire`,
  matching their root, the walk's boundary and their read stamp.
- A run of statements that fork must not race that choice: siblings are
  dependent when an earlier one reads what a later one publishes
  (`analysis::plan_runs`, `ids_verdict`; `design/parallel_eval.md`). An
  earlier read through a reference or an unresolved call reaches only a
  variable a reference names or a lambda captures, or a reference's cell
  (`analysis::escaping`), or a binding a call fires in a callee (a
  formal, a `let`, a pattern bind, a slot element) where a callee body
  it reaches makes a reference or a lambda or a call has no static
  target (`analysis::hands_out_callee_binds`): any other `let` is named
  by its scope alone.
- A late fire to a reader in a body that does not run in the next cycle
  (a deselected arm, a guard whose pattern does not admit the value or
  that sits below the arm taking the value, a
  call whose function is bottom, a collection whose source is bottom) is
  not kept: nothing is recorded for a body while it does not run, and at
  its next run the reader recomputes from what stands
  (`design/bind_driven_bodies.md`). A guard above or at the arm taking
  the value whose pattern admits the scrutinee runs and takes the late
  fire in the cycle it arrives. Only the seq machine's world keeps one: a step's
  select and a bound call a step issued whose function is bottom set
  their tracker's bit (`TrackedFires::observe_late`, matching the
  reader's root and a boundary the holder has around it). A seq step
  that waits its turn needs no bit for it: its entry samples what it
  reads and issues each call as a fresh frame, so a fire it missed
  changes nothing there. Pins:
  `lang::delivery::{a_late_fire_to_a_sleeping_arm_is_not_kept,
  a_late_fire_to_a_val_is_not_kept_for_a_sleeping_arm,
  a_late_fire_reaches_a_guard_below_the_claim,
  a_late_fire_to_a_call_over_a_bottom_function_is_not_kept,
  a_late_fire_to_a_collection_over_a_bottom_source_is_not_kept}`.
- Inside the walk's own boundary the boundaries cannot order a reader
  against the fire: a `Deref` keeps a read stamp (`prune::ReadStamp`,
  in its `Reader`), set as it reads, and one that read this cycle is
  passed (`Reader::passed_by`), so a `*r` before a nested block or a call
  of its own statement that makes `r`'s target fire reads that fire next
  cycle. The stamp tells apart Derefs that share a root and a boundary,
  so one after the producer, which read the fire in its cycle, takes no
  late copy. Pin:
  `lang::delivery::a_fire_reaches_a_passed_dereference_in_its_statement`.
- A backward reader that feeds its producer (`let r = h(1); let w = r +
  1; h <- |x| x + w`) runs a cycle at a time, never settling, as a
  `<-` self-loop does: it is what the program says (Eric, 2026-11-05).
  Pin: `lang::delivery::a_late_value_closing_a_loop_steps_a_cycle_at_a_time`.

Pins: `lang::delivery::{a_fire_reaches_a_passed_reader_next_cycle,
a_fire_reaches_an_earlier_input_next_cycle,
a_walk_fire_reaches_a_passed_reader_next_cycle,
a_walk_fire_reaches_a_later_input,
a_callee_fire_reaches_a_passed_reader_forked_or_not,
a_moved_reference_reaches_a_passed_write_next_cycle}`,
`lang::par_attrs::{parallel_names_an_earlier_reader,
parallel_names_an_earlier_reader_of_a_callee_binding,
parallel_beside_an_earlier_reader_of_nothing_it_publishes}`.

## Why dense, and why not remove the tag

The sparse currency — `Option<TagValue>` with consumer operand caches
riding on `None` — had three defects no patch could fix:

1. **Two bottoms.** `None` ("no production") and a tainted production
   are both ⊥ to a reader of the type but had different reactive
   consequences (ride vs poison), and builtin authors met
   `Option<TagValue>` without the context to tell them apart.
2. **A second caching channel.** Each node decided what to cache, and
   the STALE tag added a delivery-side refresh channel on top; the two
   agreed by discipline, not construction.
3. **Tag-blindness.** The tags were advisory: every raw-`Apply` builtin
   read `Some(_)` as "fired" — `once` burned its shot on a stale
   re-surfacing, `count` over-counted, `print` duplicated, `now`
   resampled, `rand` redrew — live bugs invisible to the value-trace
   oracle.

Removing the fired bit instead was tried three times and died each
time for one structural reason: the tail spine's becoming-selected path
must say "emitted, but not an event", which is a second bit by
definition, and deriving firing from dependence cannot replace it — a
parent asking "did anything I depend on fire" overrides a child that
has already decided to be quiet. The bit must exist and must travel
WITH the value, because productions flow through event maps, frames and
the tail-call stash, where a side channel separates from its value in
time. Delivering a non-fired argument as ABSENCE is unsound
independently of whether the call is made (the fire-gate witness):
absence encodes neither quiet nor bottom. So the tag goes everywhere,
honestly.

Sparse delivery was proposed again in 2026-09 (the pure-dataflow plan's
part B, a bool/current currency) and withdrawn: sparse delivery died on
the JIT and the engine did not get simpler.

## Builtin seams

- `CachedVals`/`CachedArgs`/`CachedArgsAsync` (package-core): the
  argument slots are a STAGING BUFFER — the kernel's marshal twin —
  overwritten from every delivery; the wrapper runs `eval` on the
  fired join, retags STALE without `eval` on a stale join, and bottoms
  the invocation without `eval` when any slot is bottom. A builtin
  whose `Effect` is `Stateless` re-runs `eval` from the refreshed slots
  on the first update after a sleep, result STALE.
- Raw `Apply` builtins with designated own state read productions
  through `seam_arg` (update the node, return `(value, fired)`; a
  bottom's value is `None` and never ticks), `seam_tick` (the event
  decision: fired only) and `seam_value` (the value-plane read: fired
  or stale). Every raw production read in stdlib flows through these
  or the staging buffer. Tag-blindness is unwritable under this
  contract.
- The restart builtins (`once`/`take`/`skip`/`uniq`/`hold`/`count`)
  keep their latches and counts across a sleep: a wake is a resume.
  They start afresh only where they are born again (`Apply::reborn`, a
  seq step's next run). They are `Sync`, never `Stateless`, so they
  never fuse and no kernel needs an interior arm-sleep initiator.
- An async call's result survives a sleep (the call in flight is
  aborted); an event source's output, its last event, does not
  (`design/async_sleep_outputs.md`).

## The kernel boundary

- **Input.** Feeder staging packs straight from each production's tag:
  value for a fired param, value+`QUIET` for a quiet ride, bare `TAINT`
  for a triggering bottom, `TAINT|QUIET` for a standing one — a
  standing bottom must not fire loop or select machinery. Wire slot 0 is
  a context word: bit 0 born, bit 1 wake, bit 2 caught-up birth, upper 61
  bits `run_gen`; wire
  slots 1–3 carry `state`, `site`, and `region_inputs_ptr`
  (`CTX_WIRE_SLOTS = 4`).
- **Output.** Every kernel returns its result's honest tag
  in-band on the disc; `FusedKernel::update` decodes it — Fired/Stale carry
  the value into the resident, bottoms produce the shared
  FreshBottom/StaleBottom. A quiet poll rides the resident (R1).
  Pending is reserved for genuine aborts (the interrupt, the stack
  budget).
- **`tval::value_words`** is the one sanctioned `Value` → `[u64; 2]`
  read, every byte defined: dataless variants → 0, narrow scalars
  widened by `pack_value_to_u64`'s conventions, pointer payloads read
  through `MaybeUninit`. A `transmute` of a `Value` whose payload lane
  is padding types undef as `u64`, which LLVM treats as poison; at
  opt-level 3 with fat LTO a partially-undef branch merge can fold a
  FreshBottom delivery into a clean-FIRED placeholder, invisible in
  debug builds.

## The ruled deltas

Observable consequences ruled intended in advance; the numbers are
what `dense_deltas.rs` cites.

1. Tag-blind builtin fixes: once/count/take/skip/queue/hold/iterq stop
   consuming stale ticks; print/dbg/log stop duplicating; now/rand stop
   resampling; exit stops exiting on stale.
2. HOF stale-laundering fixed: callback subgraphs of the opt HOFs,
   `core::filter`, `array::group`, `net::publish`/`publish_rpc`,
   `http::serve` and `queuefn` see honest tags instead of unconditional
   fired.
3. A non-fired argument is delivered stale, never as absence.
4. Retired: the kernel depth trip it observed is gone (depth is bounded
   by memory, `design/recursive_activations.md`).
5. `array::group`'s protection against a re-surfacing stale group lives
   in the builtin.
6. Log cadence: standing bottoms never log; each fired error logs once
   per consumption.
7. A bind's bottom persists in the store — fresh-reader resurrection of
   a pre-bottom value dies.
8. `~`'s trigger debt is Fired-only, uniform across depths.
9. once/take/skip/count/hold/uniq are `Sync` (exact per-arg firing
   restores the classification).
10. Retired: str `split`/`rsplit`/`splitn`/`rsplitn` are
    `Effect::Stateless` with fast calls (`#[builtin]` in
    `graphix-package-str`) and fuse.
11. Internal pacing changes are invisible at the GXEvent boundary; any
    trace-visible delta beyond this list indicates a mis-gated
    consumer.
12. Guard stale re-deliveries do not force re-matches.
13. Builtins bottom on any bottomed argument (`array::window` over an
    absent value, `max(fired, bottomed)`).
14. Error logging inside a recursion appears.

## The rules in brief

- **Bottom is dense** (`design/dense_delivery.md`,
  `design/representable_bottom.md`): `update` returns a `TagValue`
  every cycle — `Fired(v)`/`Stale(v)`/`FreshBottom`/`StaleBottom`, the
  orthogonal fired×bottom algebra, plus `MOVED` on quiet productions that
  recomputed. A standing bottom re-delivers
  `StaleBottom` and never re-fires consumers; bottomness ORs over
  consumed productions. In the JIT the tag rides each param's disc
  (bits 59 to 62).
