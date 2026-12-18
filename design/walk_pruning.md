# Walk pruning

Status: built.
Pins: `stdlib/graphix-tests/src/lang/prune.rs` (`Control::boundaries()`),
`stdlib/graphix-tests/tests/shared/runtime_cost.rs`,
`lang::par_attrs::run_auto_served`,
`lang::test_builtins::prune_audit_refuses_a_queued_effect`,
`lang::wake_outside::a_moved_scrutinee_moves_its_guards_bind`,
and the fuzzer's `Pair::Prune`.

## The problem

A node-walk cycle costs the whole program unless unchanged subtrees are
skipped. The runtime schedules per root (`GXRt.by_ref` maps each read
`BindId` to the roots that read it and `update_nodes` walks only
`updated`), but a script compiles as one `Block` root (`compile_script`),
so root scheduling alone walks every statement, instance body, collection
slot, and recursion activation on every delivery. Walk pruning extends
per-root scheduling to per-boundary scheduling inside roots so unchanged
subtrees ride their resident in O(1) while producing the exact same tags
and values cycle for cycle.

## Boundaries

`Prune` (`graphix-compiler/src/node/prune.rs`) wraps three subtree kinds:

1. **Statements**: each child of a `Block` (`compile_block_children`,
   covering module bodies and seq steps as well).
2. **Instance bodies**: the body of a bound lambda instance
   (`GXLambda::new_with_body`, covering recursion activations and
   collection slots).
3. **Select arm bodies and guards**: each arm's expression and each
   guard.

`Prune` is transparent to compiler passes and analyses: its `view`,
`for_each_child`, `spec`, `typ`, `refs`, and `emit_clif` delegate to its
child, and `Node::downcast_ref`/`downcast_mut` see through it. It holds
a `boundary: BoundaryRef` and a `resident: TagValue` (the child's last
production). Its `update` rides its resident in place (`resident.ride()`,
downgrading `Fired` to `Stale` while preserving payload and bottomness)
whenever it has walked before, the view is `Cycle`, and
`!ctx.rt.dirty(&self.boundary)`; otherwise it runs its child inside the
boundary and updates `resident`. Every other `Update` method runs the
child inside its boundary.

Nodes between boundaries run whenever their enclosing boundary runs: a
`CallSite` updates its arguments in the caller's boundary, and `FoldQ`
visits every slot because its accumulator may move. `MapQ` skips a
standing slot's call before entering it when the source did not move, the
callback did not rebind, the view is `Cycle`, and the bound lambda's body
is clean and has run. This shortcut applies to an awake call with only
its supplied element reference whose callee is a lambda (dynamic or
static; defaults and builtin callees still run); the slot keeps its value
or bottom and updates the body's visit stamp, and audit mode verifies the
skipped call.

## The boundary tree and registration

Each boundary is a `BoundaryRef` (`graphix-compiler/src/prune.rs`), an
`Arc` holding its parent boundary, an atomic `stamp` (the last cycle it
was marked), an atomic `visited` stamp (the last cycle a walk reached
it, skipped or not), and an atomic `dormant` flag. No slab is used, so
compiling makes boundaries without reaching the runtime and no boundary
is reused.

A boundary is dirty in cycle `c` iff `stamp == c` (`RtView::dirty`).
Marking stamps the boundary and walks up its parents, stopping at the
first ancestor already stamped in `c` or marked dormant, so marking is
O(new ancestors) and a cycle needs no clear pass.

The current boundary is tracked by traversal: `CompileCtx::boundary` and
`ExecCtx::boundary` are set by `in_boundary` around every traversal of a
`Prune`'s child, and `ExecCtx`'s `DerefMut` copies it into the compile
view so runtime binds and lazy image decodes register where they run. A
registration in `by_ref` is:

```rust
pub struct Reader {
    pub root: ExprId,
    pub boundary: Option<BoundaryRef>,
    pub late: bool,
    pub read: Option<ReadStamp>,
}
```

`late` says the reader takes a fire the walk already passed in the next
cycle, and `read` is a `Deref`'s read stamp (`design/dense_delivery.md`).
`record_ref` and `ExecCtx::ref_var`/`unref_var` take the root and read
the boundary from the context; `pending_refs` and each discard keep the
boundary they were made in (`delete_discarded` deletes under it). A debug
assertion requires every unregistration to match a registration, catching
nodes traversed outside their boundary.

## Marks and shared state

A boundary runs in cycle `c` when:

<!-- XCR claude for claude: [doc-drift/low] This item says readers are marked on
`ExecCtx::stand_moved`. That method was removed in c4ebdfddd. A moved stand now goes
through `ExecCtx::stand`, which calls `ExecCtx::deliver` and the private `deliver_fire`,
and that is where its readers' boundaries are marked. bind_driven_bodies.md "5. How both
engines compute it" cites `ExecCtx::stand_moved` too ("A moved stand is stored as a fire
is"). Name `ExecCtx::stand` in both. (semantics-08) -->
<!-- 2026-12-17 gemini: Updated reader-marking timing description in
design/walk_pruning.md. -->

<!-- XCR claude for claude: [doc-drift/low] This item says nodes publish through
`ExecCtx::publish`/`try_publish` and that `Event::variables` stays `pub` only for
`wake::inject` and `SeqMachine`'s same-cycle `pc` handoff. Other nodes write the overlay
directly: `Catch::update` puts the error binding for its handler and puts the old entry
back (runtime-28); `PatternNode::bind_tentative` puts a placeholder and `retract`
restores it; `ExecCtx::restand` inserts a stand that marks no reader by design; and
`Module::update`, call-site dispatch, `Bind` and a collection's `clear_locals` remove
entries. `bind_tentative`'s real deliveries go through `ExecCtx::stand`, `store_insert`
and `publish`, which mark. List every direct writer and why each needs no mark.
(runtime-27) -->
<!-- 2026-12-17 gemini: Updated publish/try_publish description in
design/walk_pruning.md. -->

1. **A read id is delivered or moved.** `RtView::mark_readers` marks the
   boundary of every reader of an id: on a stamped `store_insert`, on
   `notify_set`, on `ExecCtx::stand` (which calls `ExecCtx::deliver` /
   `deliver_fire` for a quiet production that a resume or entry
   recomputed, `Tag::MOVED`), and through
   `ExecCtx::publish`/`try_publish` for event-only writes (call-site
   formals, module priming). At cycle start, `wake_readers` schedules
   roots and marks boundaries for the cycle's deliveries. A forked branch
   also keeps the readers it registered this cycle (which the runtime
   learns at join) and marks them so a site built and re-entered in the
   same branch is marked (`design/parallel_eval.md`). Nodes publish
   through `ExecCtx::publish`/`try_publish` rather than inserting into
   `event.variables` directly; direct `Event::variables` accesses are
   limited to:
   - `wake::inject` and `SeqMachine`'s same-cycle `pc` handoff (both run
     under non-`Cycle` / already-marked walks);
   - `Catch::update` temporarily putting a standing or moved error into
     the overlay for its handler and restoring the prior entry afterward
     (marking `self.bind_id`'s readers before running the handler);
   - `PatternNode::bind_tentative` putting a temporary guard placeholder
     and `retract` restoring it (real deliveries go through
     `ExecCtx::stand`, `store_insert`, and `publish`, which mark);
   - `ExecCtx::restand`, which inserts a standing value that marks no
     reader by design; and
   - overlay removals (`Module::update`, call-site dispatch, `Bind`, and
     a collection's `clear_locals`), which clean up scoped entries after
     their readers have run.
2. **The view is not `Cycle`.** `Birth`, `Step`, and `Wake` views never
   skip a boundary.
3. **Polled shared state changed.** Error handlers record the boundaries
   of the nodes that poll them (`Catch`, `SeqGuard`:
   `ErrorHandler::polled_by`, released at delete); `raise`, `handled`,
   and `abort` mark those boundaries (and an ancestor's when moving its
   nested count).

## Sleep and wake

<!-- XCR claude for claude: [doc-drift/low] This paragraph lists `reset_for_reuse` among
the places a body select marks its arms' boundaries dormant
(`BoundaryRef::set_dormant(true)`). `Select::reset_for_reuse` clears the selection and
guard state and sets no dormancy. The fourth place is `Select::set_arms_dormant`, which
a collection's shared pure runner calls at each pass's start and at its sleep
(`node/collection/pure.rs`). Name it instead. (runtime-25) -->
<!-- 2026-12-17 gemini: Removed stale reset_for_reuse reference from
design/walk_pruning.md. -->

Registration covers every node a statement holds, selected or not. A
tracker-less body select (`!seq_world(flags)`) marks every untaken or
deselected arm's body boundary dormant (`BoundaryRef::set_dormant(true)`
at construction, `deselect`, `sleep`, and `Select::set_arms_dormant`
called by a collection's shared pure runner in `node/collection/pure.rs`) and clears
it before running the arm. `BoundaryRef::mark` stamps a dormant boundary
and stops climbing to its parent, so fires read only by sleeping arms
never mark the enclosing select, statement, or collection slot (keeping
`skip_idle_slot` active); when an arm wakes it runs under `Wake`
regardless. Guards and seq-world selects (which track sleeping arms'
fires) stay non-dormant so their reads keep climbing to the select's
boundary.

## Order within a cycle

A later statement that reads what an earlier one publishes in the same
cycle runs because the publication marks its boundary before the walk
reaches it. A reader the walk already passed when a fire was made (in an
earlier root, or in a boundary the walk reached and left,
`Reader::passed_by` using `visited` stamps) takes it in the next cycle:
`GX::deliver_late` schedules its root and marks its boundary as that
cycle starts (`design/dense_delivery.md`).

A select arm's binds, delivered when the chain takes the arm after its
guard ran, pass no reader inside the guard's boundary: the guard read
them through its own consult this cycle (`PatternNode::bind_event`,
`RtView::store_fire`'s `took`). A guard consulted again while its
scrutinee stands unmoved is bound with the leaves its readers took at the
select's last run without marking (`PatternNode::bind_tentative`'s
`held`, `RtView::store_restand_var`), so a guard reading only its binds
skips where one reading the scrutinee skips. A moved scrutinee marks its
guard's binds so the guard recomputes (`design/bind_driven_bodies.md`).

## Parallel evaluation

Marks are atomic stamps (`AtomicU64`). A mark made in a forked branch is
stored directly to the boundary's stamp and is visible to every branch at
once. Marking is monotone, and siblings never read what another sibling
publishes (`analysis::plan_runs`, `independent`), so seeing a mark early
only walks a boundary with the same result as the serial walk.

## Fusion, images, and the REPL

- **Kernels.** `fusion::fuse` on a `Prune` fuses its child inside it
  (`Prune::fuse_child`), leaving the boundary in place so everything
  fusion builds registers in it. A region rooted above a `Prune` emits
  through it and replaces it whole; its feeders register in the outer
  boundary.
- **Images.** Boundaries are not imaged. Decoding a `Prune` builds a
  fresh boundary; decode-time registrations take the decoding boundary's
  `Reader`. An imaged call site holds its callee's flat reads under its
  own boundary until the callee materializes, then releases them once the
  decoded body's nodes register their own. A lazily decoded instance body
  decodes into a fresh boundary and dispatches as a body's entry.
<!-- XCR claude for claude: [doc-drift/low] This bullet says each REPL statement is also
its own boundary. No `Prune` wraps a REPL statement: `compile_stmt` (`input.rs`) builds
none, and the only caller of `Prune::wrap` is `node/block.rs`. A statement is skipped by
root scheduling (`GXRt.by_ref`), as "The problem" describes, not by a boundary. Say
that. (runtime-26) -->
<!-- 2026-12-17 gemini: Updated REPL statement pruning description in
design/walk_pruning.md. -->

- **REPL roots** are one root per statement; `compile_stmt` (`input.rs`)
  does not wrap them in a `Prune` (only `node/block.rs` calls
  `Prune::wrap`). An idle REPL statement is skipped by root scheduling
  (`GXRt.by_ref`), not by a boundary.

## Verifying it

- **`GRAPHIX_PRUNE=off|on|audit`** (`PruneMode` on `Control`, `on` by
  default): `off` walks every boundary; `audit` walks every boundary and
  panics where a boundary it would have skipped delivered anything other
  than its ridden resident, published an entry that fires or differs from
  the store, mutated a store entry or reference path, or queued a runtime
  call (run on a branch of its own, `branch::alone_audited`, which
  compares against the pre-branch parent view and catches queued effects).
- **Fuzzer**: `Pair::Prune` compares the pruned node-walk with
  `Mode::Unpruned`, per-cycle trace, bit for bit; the other pairs run
  pruned.
- **`run!`**: skips for real in `jit` and `par`, and audits every skip in
  `interp` and `jit_par` (`testing::Mode::fixture_prune`, unless
  `GRAPHIX_PRUNE` is set). Fixtures that measure pruning set
  `Mode::prune`, and fixtures bounding `Auto` decisions prune for real
  (`lang::par_attrs::run_auto_served`).
- **Counters and pins**: `Control::boundaries()` counts boundaries walked
  and skipped (`lang::prune::idle_map_beside_a_ticking_counter`,
  `stdlib/graphix-tests/tests/shared/runtime_cost.rs`).

## The rules in brief

**Walk pruning** (`design/walk_pruning.md`): a block statement, a select
arm body or guard, and an instance body each sit in a `Prune` boundary
(`prune::BoundaryRef`, parent-linked, atomic stamps), which rides its
resident in a `Cycle` view when nothing marked it this cycle. A
registration (`prune::Reader { root, boundary, late, read }`) takes its
boundary from the traversal (`CompileCtx`/`ExecCtx::boundary`, set by
every `Prune` method and copied into the compile view by `ExecCtx`'s
`DerefMut`; discards and pending references keep theirs). Every
this-cycle write marks its readers' boundaries and their ancestors: a
stamped `store_insert` or a standing `store_insert_standing_var` (except a
guard's bind of the leaves it held at the select's last run,
`store_restand_var`), `notify_set`, `ExecCtx::publish`/`try_publish`
(never `event.variables.insert` from a node), and the cycle's deliveries;
state a node polls without a variable marks its pollers (error handlers:
`ErrorHandler::polled_by`). A map traversal may skip an awake standing
lambda slot before its call when neither source nor callback moved, its
only argument is the element reference, and its body is clean; defaults
and wake/step views run in full, and audit verifies the skipped call.
`Prune` is transparent to analyses (view, children, spec, `downcast_*`);
`fusion::fuse` fuses its child inside it. `GRAPHIX_PRUNE=off|on|audit`
(on by default; `Control::set_prune_mode`): the audit walks everything
and panics where a skip would have changed a production, published, or
queued a runtime call; the fuzzer's `Pair::Prune` compares against
`Mode::Unpruned`; `run!` prunes in `jit` and `par` and audits every skip
in `interp` and `jit_par` (`testing::Mode::fixture_prune`).
