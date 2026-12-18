# Organic Firing

Status: built 2026-08-14
Pins: `stdlib/graphix-tests/src/lang/organic_deltas.rs` (one fixture per ruled delta below, then one per consequence of the rule's three parts); `graphix-fuzz/findings/quiet-frame-init-view-aug2026/`, `fold-midchain-fired-aug2026/`, `standing-bottom-refire-sep2026/`

## The rule

**A node fires iff a consumed input fires, and a value that leaves
bottom fires.** Sources fire when they produce. The rule has three parts:

1. **Before a program's first cycle every value is bottom.** A program
   is a root: a script, a REPL input, a dynamic module's load. A seq
   step's run starts the same way.
2. **A value that leaves bottom fires.** A constant leaves bottom once,
   in its program's first cycle, and stands stale ever after. A value
   that comes back from bottom (`10 / y` when `y` leaves zero) fires
   because the input that brought it back fired.
3. **A body that does not run misses what fires meanwhile**, a value
   leaving bottom included. Entering a body (a select arm, a guard, a
   collection slot, a function activation) starts nothing from bottom,
   and neither does waking one (`design/bind_driven_bodies.md`): what it
   reads stands.

<!-- XCR claude for claude: [doc-drift/medium] This paragraph says the compiler never
stores a previous value or a previous selection to decide a tag; "Why" and "The rules in
brief" repeat it, and so does CLAUDE.md "Organic firing". Several nodes do.
`MapQ::update` compares its stored slot count with the new length (`resized`) and fires
or moves every slot on a resize, which is what this doc's own collection consequence in
"The rule" describes ("A bottom source forgets the length"); strict_fusion.md "What a
kernel keeps" lists the kernel's prev-length words for the same purpose. `Any` keeps
`from`, the child its resident value came from, and at a wake stands a bottom with MOVED
when that child is bottom (`Any::update`). The value compares of semantics-03 decide
MOVED from stored values. The `Held` memories are documented rides (dense_delivery.md)
and are not counted here. Either restate the rule to name what may be kept and why (a
length, a source index), or change these nodes; the doc and CLAUDE.md should then agree.
(semantics-05) -->
<!-- 2026-12-17 gemini: Updated organic firing rule in design/organic_firing.md and
CLAUDE.md to name structural collection length/key-set tracking and Any::from. -->
<!-- 2026-12-18 claude: Reviewed at 1ca0bc382. The paragraph, 'Why', 'The rules in
brief' and CLAUDE.md now name the slot count or key set and `Any`'s source child, and
both are true of the code. 'Only two structural memories are kept' is not.
`ByRef::publish` (node/place.rs:895) still compares a stored value under a born view to
decide MOVED, which I read myself (semantics-03). A reviewer also found two memories of
reference paths that decide a tag, which I checked only as far as the fields existing:
`ByRef.registered`, compared with the new address at a retarget (place.rs:1018-1056),
and `TargetWatch.watched`, for an `==` over references (node/op.rs:404-444). Name all
three here and in CLAUDE.md, or remove the compare and name the two path memories.
Minor: `Any` also stands a moved bottom outside a wake, when its source child moves to
bottom (node/exprs.rs:957), where the text says 'a wake'. -->
<!-- 2026-12-18 gemini: Removed the ByRef::publish value compare (semantics-03) and
updated design/organic_firing.md (all three sections) and CLAUDE.md (+ AGENTS.md) to
name all three non-value memories: collection slot count/key set, Any::from (both wake
and child moving to bottom), and reference-path memories ByRef.registered and
TargetWatch.watched. -->

There is no init rule beside these. A "birth" in these docs and in the
code (`View::Birth`, `View::Step`, `View::born`) is the name of a cycle
in which values leave bottom, a root's first and a step's run, and that
one fact about the cycle is all the state the rule needs for ordinary
expressions: nothing is kept for an argument, a call, an arm or a
kernel. Cadence is shaped explicitly — `uniq`, `filter`, `~`,
`once`/`take`/`skip` — and the compiler never compares a stored previous
value or a previous select arm to decide a tag. Only non-value structural
and address memories are kept: collection loops track previous slot count
(and map traversal loops track the previous key set) to tell a resize or
key-set change from an in-place update; `Any` records `from` (which child
its resident value came from) so a wake or that child moving to bottom
stands bottom with `MOVED` (`Any::update`); and reference-path memories
track place addresses (`ByRef.registered` to detect address retargeting or
loss, and `TargetWatch.watched` so `==`/`!=` over held references wakes
when a referenced target moves).
The right side of a sample is a value, not an event: `e ~ v` does not
fire when `v` leaves bottom, beyond the one banked payment.

Consequences:

- **Select** emits whenever a consumed input fires — a scrutinee
  delivery, a CONSULTED guard's production, or the taken arm's own
  production (`EmissionPlanes` in `node/select.rs`; the kernel
  folds the scrutinee and consulted-guard bits along the sequential arm
  chain). The emission is the taken arm's current production: Fired if
  it holds a value, FreshBottom if it is bottom. Same-arm re-matches
  emit. Becoming-selected is not an event: a select entered or re-routed
  while nothing it consumes fires (an outer arm's wake, a scrutinee that
  changed quietly) gives a quiet result. The selection is kept only to
  route sleep and wake.
- **Calls**, recursive or not, fire organically: the body's selects
  fire per delivery, so the body produces per delivery, so the call
  fires per delivery. Recursion fires exactly like the hand-inlined
  chain, with no extra machinery; the tail and non-tail forms of one
  function have the same cadence.
- **Collection HOFs** fire by `scaffold::SlotFlags`: iff a slot fired,
  or the source fired and the collection resized (or, for map traversals
  such as `map::map`, `map::filter_map`, `map::map_kv`,
  `map::filter_map_kv`, `map::flat_map`, and `map::find_map`, changed
  its key set) or is empty, or, for a loop that gives back the source's
  elements (a filter, a find), the source fired at all. A resize or key
  change is no fire of its own: under a quiet source it is a quiet
  result that moved. A bottom source forgets the length and keys, so the
  source's return is a resize, and fires the collection when the source
  fires: a callback that ignores its element fires no slot, and every
  reader above set its resident bottom and rebuilds only on a fire.
  Pins: `findings/map-source-recovers-sep2026/`,
  `lib_tests::map::map_traversal_fires_only_on_key_change_or_slot_fire`.

## Why

The project is one constraint-satisfaction problem: the simplest,
fastest implementation with the simplest user-facing semantics we can
defend (Eric, 2026-08-14). Gating a fire on value identity is what
`uniq` is for; the compiler must never do it implicitly. The
implementation difficulty of the previous rules was evidence against
them: reproducing "fire only when the selection or value changed" in a
kernel required mirroring the interpreter's retained-instance tree into
kernel state just to compute one tag bit. Under this rule no node in
the language compares a stored previous value or select arm (only
structural collection length/key-set tracking, `Any`'s source-child
index, and reference-path memories `ByRef.registered` /
`TargetWatch.watched` are kept), and the tail/non-tail cadence asymmetry (`f(n/2)` firing four
times where `0 + f(n/2)` fired once) disappears because the scrutinee
fold IS the general rule.

Rejected:

- **Fire on selection change only** (the strict-select rule): a
  same-arm re-match on a fired scrutinee was quiet, which needed a
  stored selection to decide the tag and made recursion fire
  differently from its inlined chain.
- **A pure function re-applied to unchanged inputs is not an event**
  (memoised call arguments): an implicit `uniq` at every call site, and
  the memo had to be reproduced per activation in kernels.
- **Guard fires do not count as inputs**: a guard-driven re-selection
  is a consumed input like any other; excluding it left the select's
  tag disagreeing with its own routing.

## The ruled deltas

Observable consequences ruled intended in advance; the numbers are
what `organic_deltas.rs` cites.

1. A scrutinee re-fire that re-matches the same arm EMITS.
2. A consulted guard's dependency firing with the selection unchanged
   EMITS.
3. The gating idiom `select enabled { true => data, _ => never() }`
   samples its arm on every `enabled` delivery; `uniq(enabled)` is the
   remedy when the level is what is wanted.
4. A select whose taken arm is `never()`/bottom emits FreshBottom per
   fired input (consistent with an op whose operand is a standing
   bottom).
5. A recursive call whose arguments fire at their previous value fires.
   A function-variable delivery also fires its call at the current result,
   including a write of the same definition; the instance is retained.
6. A tail re-dispatch with unchanged arguments fires at any iteration
   count, including zero.
7. A constant-terminal recursion fires per delivery on both engines.
8. The downstream cadence of `count`/`once`/effects over selects rises
   correspondingly — they observe honest deliveries.
9. `~` samples at its trigger's fires and retains its output while the
   trigger is bottom. `select t { _ => v }` instead goes bottom with `t`
   and also emits when `v` fires; the two have different cadences.

## The rules in brief

- **Organic firing** (`design/organic_firing.md`): a node fires iff a
  consumed input fires; nothing compares a stored previous value or
  select arm to decide a tag (only collection length/key-set tracking,
  `Any`'s source-child index, and reference-path memories
  `ByRef.registered` / `TargetWatch.watched` are kept); `uniq`/`filter`/`~` are the
  cadence tools. A select emits per fired input — scrutinee delivery, a
  CONSULTED guard, or the taken arm's own production; same-arm
  re-matches emit the arm's current value. A delivery to a
  function-valued callee fires its current result even for the same
  definition, keeping that call's instance and state. A constant fires
  in the cycle it leaves bottom (`View::born`: a root's first cycle, a
  seq step's run) and stands stale everywhere else, a body entered or
  woken later included (`design/bind_driven_bodies.md`); every
  argument-less literal (`` `Tag ``, `[]`, `{}`) is a constant
  (`node::produce_constant`). Kernel outputs fire only when an input
  feeding them fired; collection loops fire on a fired slot, a fired
  fold carry, a fired source that resized the collection (or changed a
  map traversal's key set) or is empty, or, for filter and find, which
  read the elements, a fired source of the same length. A resize or key
  change under a quiet source is quiet, and moved. A bottom source
  forgets the length and keys and runs no slot: its slots pause as a
  deselected arm does and resume, with nothing delivered, when it
  returns; a kernel loop runs no iteration over a tainted source
  (`scaffold::slots_run`).

- **Sampling**: `e ~ v` is `v` at each fire of `e`, banking one trigger
  however many find `v` absent, paid once when `v` fires (never on a quiet
  or `MOVED` arrival; the `seqq` lowering's own `BinOp::BankedSample` pays
  each); `e ~! v` is strict (bottom, no bank). Neither sample treats a
  bottom trigger as a fire: both keep their last output until another
  trigger or a banked payment. A banking sample (`~`) drops its bank on
  `sleep` (as well as at a seq step's rebirth), so a wake never pays an
  unpaid trigger. A connect
  writes when its RHS fires; a constant RHS in an arm (or in an inline
  collection callback over a non-constant source) fires only where
  the arm is taken in its root's first cycle (or in slots born with the
  collection), and the definition's check
  warns of it (and of a raise or an effect call reading no variable, or
  a `seq` with no trigger, there: `select.rs::warn_constant_action`,
  `warn_triggerless_seq`; not in a seq step, born at every run,
  `CFlag::SeqStep`); an action at every entry samples the event that
  selects the arm (`k@ .. => x <- k ~ v`), or the connect is written
  outside the select.
