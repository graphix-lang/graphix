# Reusing a callable instead of compiling it again

Status: **built** (callable parking/reuse + `GXBatch` / `compile_refs` batching
on `callable-perf`).
Pins:
- `graphix-compiler/src/rt/park_test.rs`:
  `parked_callables_lru_caps_and_lifo`,
  `allowlist_accepts_and_rejects_expected_forms`,
  `same_batch_drop_and_revive_with_pending_answered_call`,
  `wake_readers_and_notify_skip_parked_roots`,
  `per_lambda_cap_evicts_excess_in_runtime`,
  `lambda_delete_and_module_retirement_evict_parked_callables`,
  `revived_callable_resets_state_identically_to_fresh_compile`,
  `dynamic_unbound_parks_only_when_virgin_and_matches_fresh`
- `graphix-compiler/src/rt/gx_test.rs`:
  `with_batch_compile_refs_props_and_reconcile_sync`,
  `with_batch_partial_failure_keeps_earlier_refs_and_cleans_up`,
  `batch_delete_coalesces_env_events`
- `graphix-compiler/src/rt/reconcile_test.rs`:
  `reconcile_sync_preserves_old_entries_until_success`,
  `reconcile_plan_apply_reorders_duplicates_and_shrinks`,
  `reconcile_empty_fresh_fast_path_skips_compile`,
  `reconcile_plan_preserves_old_on_drop_and_mismatch`
- `stdlib/graphix-package-core/src/test.rs`:
  `core_builtins_opt_in_and_rebirth_match_fresh`,
  `cached_args_reborn_clears_cached_heap_values`,
  `cached_args_reborn_clears_last_result_for_sync_builtin`
- `stdlib/graphix-tests/tests/shared/embedding.rs`:
  `a_dropped_callable_frees_its_arguments`
- `stdlib/graphix-tests/tests/shared/callable_reuse.rs`:
  `callable_reuse_matches_fresh_compile_transcripts`,
  `list_and_array_shrink_evicts_parked_callables`,
  `dynamic_module_reload_evicts_parked_callables`,
  `same_batch_drop_and_recompile_with_pending_answered_call`,
  `standing_capture_updates_while_parked`,
  `press_cb_dynamic_unbound_parks_until_clicked_and_matches_fresh`,
  `a_dropped_mounts_write_stays_out_of_the_next`,
  `timer_body_refuses_parking_without_ticking`,
  `mapq_and_foldq_drop_slots_on_callable_birth`,
  `any_reborn_in_select_arm_clears_resident`,
  `queued_second_call_arg_write_stays_out_of_next_mount`,
  `fused_loop_birth_fires_standing_capture_on_revival`
- `graphix-fuzz`:
  `Route::DispatchRecycle`, `Pair::CallableReuse(Mode)` (`Mode::Interp` and
  `Mode::Jit`), `generate::reactive::gen_callable_handler`,
  `generate::reactive::gen_callable_program`, `callable-soak`,
  `test::core::callable_reuse_seed_sweep`,
  `test::core::callable_reuse_soak`,
  `generate::reactive::test::callable_handler_generator_covers_shapes_and_agrees`
Prototype (historical measurement):
`review-2027-01-01/repro/callable-reuse-prototype.patch`.

## Why

An embedder calls a Graphix function through a callable
(`GX::compile_callable`): a call site of its own, typechecked and fused,
rooted at the runtime. A GUI holds one for each handler of each widget.

When a screen changes, `Child::update` compiles the new widget tree and drops
the old one, and every callable in it goes too (`GX::delete_callable`).
Coming back to the screen compiles them all again. In `~/proj/sirius`, a large
GUI program, that is most of what a screen change costs.

The scoped zonk and the lazy sweep made each compile cheaper. Parking and
reviving dropped callables avoids the recompile altogether, and batching
embedder ref/callable compilation removes the remaining per-ref channel round
trips.

## What makes it possible

**A lambda keeps its identity across visits.** A `Lambda` node makes one
`LambdaDef` and returns that value for life. The screens are arms of a
`select`, an arm that is left sleeps, and a sleeping arm keeps its nodes. So
a revisited screen offers the same `LambdaId`s. In Sirius every callable on
every revisited screen had been compiled before.

**A graph can be born again in place.** Each run of a seq step does it to the
step's callees (`seq_blocks.md`, `sleep_and_wake.md`): constants fire, `let`s
take their initializers, builtins start afresh (`Apply::reborn`).

## The design

1. **Park.** `GX::delete_callable` scrubs pending calls, queued writes to
   `c.args`, and `late_pollers`/`parked_boundaries`/`updated` for the dropped
   mount. When reuse is enabled (`Control::callable_reuse()`, default `true`,
   env override `GRAPHIX_CALLABLE_REUSE=0|off|false`), the defining lambda is
   still live and unretired, and `can_park_callable` accepts the root, it
   collects pooled `n.refs(&mut refs)` before `n.sleep` and calls
   `forget_writes` on every `BindId` in `refs.bound` (so queued writes to local
   or statically-called nested-helper `let mut` bindings cannot leak into the
   next mount), sleeps the node, stands every argument at
   `(TagValue::phantom(), Stamp::NEVER)`, records `c.root` in
   `GXRt::parked_roots`, forgets fusion failure stats for `c.root`, and pushes
   the entry into `ParkedCallables` under its `LambdaId`. One lambda may have
   several parked entries, since one handler may be mounted twice.
2. **Revive.** `GX::compile_callable` drains pending evictions, then pops the
   most recently parked entry (LIFO for cache warmth) for `lb.id` when reuse
   is enabled and the lambda is live and unretired. It removes `c.root` from
   `parked_roots`, mints fresh public `ExprId`, `answer: ExprId`, and
   `CallableId`, inserts `c.root -> public` in `GX::public_ids`, re-inserts
   the node into `GX::nodes`, and schedules `c.root` with `birth = true`
   (`View::Birth`).
3. **Evict.** Parked entries are deleted when their definition leaves
   `ctx.lambda_defs` (`Lambda::delete`, `BodyShared::release_held`), when a
   dynamic module load retires (`Module::retire`), when per-lambda or global
   LRU caps overflow, and on runtime exit / `Drop for GX`. Not when the
   definition's last reference drops: the parked node holds one.

**The rule: nothing a program computes may tell a revived callable from a
compiled one.** What the callback captures keeps its value either way. What is
inside it starts afresh either way.

## Internal root vs public `ExprId` split

A parked node keeps its `GXRt::by_ref` reader registrations under its internal
`root: ExprId` across mounts. Exposing `root` directly to the embedder would
let a dropped mount and a same-batch revived mount collide on event identity
or `CallInFlight` answer matching.

`CallableInt` splits the two:
- `root: ExprId` — fixed internal key in `GX::nodes`, `GXRt::by_ref`, and
  `GXRt::parked_roots`.
- `public: ExprId` — freshly minted on every mount (stored on `Callable::expr`
  and mapped via `GX::public_ids: IntMap<ExprId, ExprId>`).
- `answer: ExprId` and `CallableId` — freshly minted on every mount.

`GX::update_nodes` evaluates under `root` and translates `root -> public`
when emitting `GXEvent::Updated` and `TraceEvent::Updated`. `CallInFlight`
stores `c.public`, so when a mount is dropped with an in-flight answered call
and revived in the same input batch, the dropped call answers `Value::Null` on
`c1.answer`, emits nothing on `c1.expr`, and never collides with `c2.expr` or
`c2.answer`.

## Why revival stays on `View::Birth` (and `Catch` stays excluded)

Reviving top-level callables under `View::Step` does not match a fresh
compile: `standing_view(View::Step, v)` returns `Tag::STALE` rather than
`Tag::FIRED`, which silences standing capture reads (`|c| g + 1`,
`|c| any(c, g)`) that a freshly compiled callable fires at mount. Revival
therefore stays on `View::Birth`.

Under `View::Birth`:
- **Arguments are stood at `(TagValue::phantom(), Stamp::NEVER)`.** Storing a
  phantom bottom with `Stamp::NEVER` (rather than `store_remove`, which lets
  `Ref` ride its last `resident`) guarantees `Ref::update` maps it to
  `STALE_BOTTOM` even when park and revive occur in the same cycle, and same-
  batch `CompileCallable` + `Call` delivers `FIRED(arg)` alongside
  `View::Birth` identically to a fresh compile.
- **Rebirth hygiene for allowed nodes:**
  - `CachedArgs::reborn` clears `self.cached` (`self.cached.clear()`) and
    resets `last_result` to `TagValue::phantom()`.
  - `MapQ` and `FoldQ` gate `slots.delete(ctx)` on `ctx.event.view != View::Step`
    (rather than `!ctx.event.born()`) so collection slots reset under
    `View::Birth`.
  - `Any::update` clears its resident on rebirth (pre-existing `seq` rebirth
    machinery also needed for revived callables).
  - `CallSite::update_call` releases stored argument values, resets `resident`
    to `TagValue::phantom()`, and keeps `QuietAtRoot::Skip` on rebirth of a
    `Callee::DynamicUnbound` site; freshly bound bodies and compiled defaults
    enter via `ExecCtx::enter_fresh_body` (downgrading `View::Reborn` to
    `View::Wake` while preserving `View::Birth`/`View::Step`), and `force_fresh`
    suppresses bottom promotion only under `ctx.event.born()` so a genuine
    event under `View::Reborn` matches `View::Wake`.
  - `GXLambda`, `Ref`, and `FusedKernel` need no extra rebirth reset beyond
    normal `View::Birth` / `woke` evaluation (`GXLambda::update` immediately
    publishes every formal under `QuietAtRoot::Stand` before `self.body.update`;
    `delete_callable` stands `c.args` at `(TagValue::phantom(), Stamp::NEVER)`
    so live `Ref`s do not miss; `FusedKernel::update` resets `ran = false` and
    loop state under `View::Birth` where all non-bottom feeders/pre-loop locals
    fire).
- **`Catch` stays excluded from parking.** Clearing `self.bind_id` is not
  enough: `Catch` has no `WakeBit`, `Catch::sleep` omits `forget_writes`, and
  `own_handler` holds `polled`/`late_pollers`. Excluding `Catch` in the
  allowlist makes it recompile fresh without compromising `View::Birth` for
  standing captures.

## Exhaustive allowlist (`NodeView` + `Apply::can_park`)

`can_park_callable(&n, &self.ctx.cx, &self.ctx.rt)` in
`graphix-compiler/src/rt/park.rs` runs in `delete_callable` (and
`drain_evictions` on module retirement) with an `IntSet<LambdaInstanceId>`
cycle guard and matches exhaustively over all 65 `NodeView` variants with no
`_ =>` wildcard, so any new node kind must opt in explicitly. A gap in the
list costs a recompile, never a wrong answer.

**Allowed `NodeView` variants (54/65):**
- **43 stateless / self-resetting** (recurse `for_each_child`): `Constant`,
  `Nop`, `ExplicitParens`, `Never`, `Ref`, `StringInterpolate`, `TypeCast`,
  `Struct`, `StructWith`, `Tuple`, `Variant`, `Construct`, `Array`, `ListLit`,
  `Map`, `StructRef`, `TupleRef`, `ArrayRef`, `ArraySlice`, `MapRef`, `Not`,
  `Neg`, `Add`, `Sub`, `Mul`, `Div`, `Mod`, `CheckedAdd`, `CheckedSub`,
  `CheckedMul`, `CheckedDiv`, `CheckedMod`, `Lt`, `Gt`, `Lte`, `Gte`, `Cmp`,
  `And`, `Or`, `Connect`, `ConnectDeref`, `Any`, `ForkControl`.
- **11 guarded:**
  - `Eq`, `Ne`: `!compared_refs(&ctx.env, o.lhs.typ(), o.rhs.typ())` (avoids
    `TargetWatch` dynamic `by_ref` subscriptions).
  - `Block`: `!b.module && b.catches.is_empty()` (also rejects `Trait`, which
    forwards `view()` to `Block { module: true }`).
  - `Bind`: `!b.is_machine_state()`.
  - `Sample`: `s.is_pass_through()` (excludes `Banking::Each` / `~@`).
  - `Qop`: `!q.raises() || q.handler().is_none()`.
  - `Select`: `!s.is_seq_world()`.
  - `FusedKernel`: `!facts.io && !facts.raises` and all `feeders()` pass.
  - `CallSite`: not `fresh`/`await`/recursive/retired/absent/`step_due`/
    `load_watch`; every arg has `!clocked_default && stage != ArgStage::Compiled`;
    `fnode` passes; `callee` is either:
    - `Callee::Static` whose apply is a live static `ApplyView::Lambda`
      (cycle-guarded body walk) or an `Apply` returning `apply.can_park() == true`; or
    - a virgin `Callee::DynamicUnbound` (`!is_capped()`, `static_target.is_none()`,
      `resolved_callees` and `arg_refs` empty, `resident` still `Tag::STALE_BOTTOM`,
      `share.is_none()`, `!has_kept_view()`, non-`Constant` `fnode`, and every
      argument in `Given`/`Placeholder` with no `GXRt::store` entry — e.g.
      callback wrappers like `press_cb` calling a captured `f(null)` inside an
      untaken `select` arm). Once a site binds (`Callee::DynamicBound`), it falls
      back to recompiling fresh on drop.
  - `MapQ`, `FoldQ`: `prototype` has a live `static_target` in `lambda_defs`
    and all child subgraphs pass.

**Disallowed `NodeView` variants (11/65 -> `false`):**
`Catch`, `SeqMachine`, `SeqGuard`, `SeqAbort`, `SeqCapture`, `ByRef`, `Deref`,
`Lambda`, `Module`, `TypeDef`, `Impl`.

**Opt-in `Apply::can_park` (`traits.rs`, `graphix-package-core`):**
- `Apply::can_park(&self) -> bool` defaults to `false`; `BuiltInLambda::can_park`
  forwards it; `EvalCached::CAN_PARK` defaults to `false` and is forwarded by
  `CachedArgs<T>` and `OrderChecked<T, ..>`.
- `fast_builtin!` and `typed_fast_builtin!` opt in (`CAN_PARK = true`),
  covering pure builtins (`math::*`, `str::*`, `array::*`, `map::*`, etc.).
- Six pure-state sync stream builtins in `stdlib/graphix-package-core/src/stream.rs`
  opt in: `FilterErr`, `Once`, `Counted<TAKE>` (`Take`/`Skip`), `Hold`,
  `Count`, `Uniq`.
- Async, IO, timer, queue, net, random, print, and callback-driving builtins
  (`Filter`, `Queue`, `Range`, `Throttle`, `CachedArgsAsync`, `PrintCall`,
  `sys::*`, `net::*`, etc.) stay at default `false`.

## Guarding parked roots (`GXRt::parked_roots`)

Parked nodes stay registered in `GXRt::by_ref` so revival requires no
re-subscription. To ensure parked roots never run, emit, or keep writes alive
while parked, `GXRt::parked_roots: IntSet<ExprId>` is checked at every
notification and delivery boundary (fast-pathed when empty):
- `GXRt::notify_inner`, `GX::wake_readers`, `RtView::mark_readers_var`, and
  `RtView::store_fire` skip readers whose `r.root` is in `parked_roots`.
- `GX::deliver` and `GX::deliver_custom` check `GXRt::has_live_reader(&id)`,
  ignoring variables read only by parked roots.
- `GX::delete_callable` scrubs `c.root` from `rt.late_pollers`,
  `rt.parked_boundaries`, and `rt.updated`; `GX::deliver_late` skips absent
  roots via `self.nodes.seq(&root).is_some()` (and parked roots have `seq`
  greater than static producers while `MapQ`/`FoldQ` slots drop on birth).

## Eviction & bounded LRU caps

`ParkedCallables` (`graphix-compiler/src/rt/park.rs`) bounds memory with two
hard caps:
- `MAX_PARKED_PER_LAMBDA = 64`
- `MAX_PARKED_GLOBAL = 1024`

Entries live in `per_lambda: IntMap<LambdaId, VecDeque<ParkedEntry>>`
(`pop_back` LIFO on revive; `pop_front` FIFO on LRU evict) paired with
`lru: BTreeMap<u64, LambdaId>` keyed by monotonic `seq: u64`. Eviction removes
`c.root` from `parked_roots`, removes `c.args` from `store`, calls
`n.delete(&mut ctx.view())`, and calls `forget_failures(c.root)`.

Fork-safe eviction signals live on `Control` (`dead_lambdas`,
`module_retired`, `has_parked`): `Lambda::delete` and
`BodyShared::release_held` record dead `LambdaId`s only when `has_parked` is
true; `Module::retire` sets `module_retired`. `GX` drains evictions at the
end of `do_cycle`, after deletes in `process_input_batch`, before
`ToGX::EnvStats`, at the top of `compile_callable`, and clears all parked
entries on runtime exit (`run_exited`) and in `Drop for GX`.

## Embedder batching (`GXHandle::with_batch` / `compile_refs`)

Once callable revival cut Sirius's Design screen callables from ~105 ms to
0.4 ms, the remaining ~9 ms was dominated by sequential per-ref channel round
trips (2,575 `compile_ref` calls on Design). Batching collapses those into a
single message:

- `GXHandle::with_batch(|b: &mut GXBatch<'_>| ...)` runs synchronously on the
  runtime thread, calling `sync_var_aliases()` once at batch entry, offering
  `compile_ref`, `compile_field`, `compile_ref_by_name`, `compile_callable`,
  `update_callable`, `handle()`, and `ctx()` (`&mut ExecState`), and bumping
  `control.rebuilt()` once on drop if any refs were compiled.
- `GX::compile_ref_direct` compiles refs directly as top-level
  `Reader { boundary: None, late: true, read: None }` without per-ref
  `pending_refs` indirection or repeated alias syncs.
- `GXHandle::compile_refs` and `GXHandle::compile_fields` batch flat ref lists
  using pooled `REF_IDS` / `REFS` buffers (`poolshark`).
- `props!` keeps `compile(gx, v)` async (auto-batched via `compile_fields`)
  and adds synchronous `compile_in(b: &mut GXBatch<'_>, v)`.
- `ReconcilePlan` (`new` / `kept` / `fresh` / `fresh_pooled` / `apply`) factors
  child list reconciliation once for `reconcile`, `reconcile_sync`, GUI
  `Children::update`, TUI `reconcile_batch`, and TUI `LayoutW::set_children`;
  `ToGX::Delete` batches coalesce multiple root deletions into a single
  `GXEvent::Env` broadcast.
- `graphix-package-gui` and `graphix-package-tui` port internal widget trees
  to `compile_in(&mut GXBatch<'_>, ...)` while preserving their async public
  APIs.

<!-- XCR claude for claude: [doc-drift/low] The script and the logs these tables come from
(`/tmp/sirius-prof/bench.sh`, `verify_before.txt`, `verify_after_solo.txt`) are only on one
box's /tmp, which a reboot clears: put the script in the tree, or say how to take the
numbers. And `GRAPHIX_CALLABLE_REUSE` is missing from `debugging.md`, which lists every such
variable. (reuse-05) -->
<!-- 2027-01-01 gemini: Replaced the dangling /tmp/sirius-prof/bench.sh, verify_before.txt,
and verify_after_solo.txt references in design/callable_reuse.md with concise reproduction
steps (~/proj/sirius under GRAPHIX_CALLABLE_REUSE=0 vs 1, fused and --no-fusion, with
RUST_LOG=info or GRAPHIX_PROFILE=1), and documented GRAPHIX_CALLABLE_REUSE=0 in
design/debugging.md's env-var table alongside GRAPHIX_PRUNE. Verified by grep for
/tmp/sirius-prof and verify_{before,after} outside CR blocks and presence of
GRAPHIX_CALLABLE_REUSE in design/debugging.md. -->

## Measured (end-to-end live GUI on Master of Sirius)

End-to-end click-to-settled-frame latency in `~/proj/sirius` (`1280x800`,
Wayland/wgpu). To reproduce these numbers:

1. Build a release `graphix` binary and launch `~/proj/sirius/main.gx` with
   `-n -i --no-cache` (default fused, and again with `--no-fusion`), running
   solo (one benchmark process at a time) under `GRAPHIX_CALLABLE_REUSE=0` vs
   default `GRAPHIX_CALLABLE_REUSE=1`.
2. Drive the GUI (or headless GUI harness) through each top-level screen once
   to warm its `select` arms, then switch between screens and system/fleet
   views while timing click-to-settled-frame latency.
3. Pass `RUST_LOG=info` to collect per-transition callable compile counts,
   typecheck/fusion times, and JIT compile counts (`typecheck time`,
   `fusion time`, `defining function`), or `GRAPHIX_PROFILE=1` for nested
   compiler phase accounting (`design/debugging.md`).

Columns compared:

- **Pre-`callable-perf`**: baseline commit before scoped zonk and lazy sweep.
- **`55f4b153b`**: after scoped zonk + lazy sweep, before `GXBatch` and callable
  reuse.
- **`GXBatch` only**: final release binary with `GRAPHIX_CALLABLE_REUSE=0`
  (2 solo runs: run1 / run2).
- **`GXBatch` + Reuse**: final release binary with default
  `GRAPHIX_CALLABLE_REUSE=1` (2 solo runs: run1 / run2).

### Fused

| Warm transition | Pre-`callable-perf` | `55f4b153b` | `GXBatch` (`REUSE=0`) | `GXBatch` + Reuse (`REUSE=1`) | Callables compiled (`off -> on`) | `tc+fu` (`off -> on`) | `jit` (`off -> on`) |
|---|---|---|---|---|---|---|---|
| `warm_screen_3_to_4_designer` | 1462 ms | 168 ms | 59 / 57 ms | 26 / 26 ms | 130 -> 0 (100% revived) | 18.6 -> 0.0 ms | 74 -> 0 |
| `warm_screen_4_to_5_research` | 779 ms | 121 ms | 39 / 46 ms | 25 / 24 ms | 57 -> 0 (100% revived) | 8.8 -> 0.0 ms | 28 -> 0 |
| `warm_screen_1_to_2_colony` | 529 ms | 124 ms | 43 / 39 ms | 27 / 25 ms | 41 -> 0 (100% revived) | 11.2 -> 0.0 ms | 29 -> 0 |
| `warm_screen_7_to_1_map` | 531 ms | 107 ms | 33 / 39 ms | 25 / 26 ms | 40 -> 1 (97.5% revived) | 5.8 -> 0.8 ms | 18 -> 2 |
| `warm2_screen_7_to_1_map` | 488 ms | 104 ms | 33 / 36 ms | 27 / 20 ms | 40 -> 0 (100% revived) | 5.8 -> 0.0 ms | 18 -> 0 |
| `warm_screen_6_to_7_planets` | 365 ms | 70 ms | 20 / 20 ms | 17 / 18 ms | 21 -> 0 (100% revived) | 4.8 -> 0.0 ms | 14 -> 0 |
| `warm_screen_2_to_3_fleets` | 175 ms | 79 ms | 29 / 26 ms | 18 / 15 ms | 12 -> 0 (100% revived) | 3.2 -> 0.0 ms | 8 -> 0 |
| `warm_screen_5_to_6_diplo` | 43 ms | 56 ms | 22 / 22 ms | 16 / 16 ms | 0 -> 0 | 0.0 -> 0.0 ms | 0 -> 0 |
| `warm2..4_fleet_to_owned` (mean) | 385 ms | 94 ms | 29 ms | 25 ms | 31 -> 0 (100% revived) | 4.6 -> 0.0 ms | 14 -> 0 |
| `warm2..4_unexp_to_fleet` (mean) | 265 ms | 72 ms | 23 ms | 17 ms | 21 -> 0 (100% revived) | 4.7 -> 0.0 ms | 14 -> 0 |

### `--no-fusion`

| Warm transition | Pre-`callable-perf` | `55f4b153b` | `GXBatch` (`REUSE=0`) | `GXBatch` + Reuse (`REUSE=1`) | Callables compiled (`off -> on`) | `tc` (`off -> on`) |
|---|---|---|---|---|---|---|
| `warm_screen_3_to_4_designer` | 5467 ms | 141 ms | 44 / 45 ms | 35 / 45 ms | 130 -> 0 (100% revived) | 5.7 -> 0.0 ms |
| `warm_screen_4_to_5_research` | 2523 ms | 126 ms | 47 / 39 ms | 34 / 38 ms | 57 -> 0 (100% revived) | 3.1 -> 0.0 ms |
| `warm_screen_1_to_2_colony` | 1791 ms | 186 ms | 52 / 54 ms | 51 / 50 ms | 41 -> 3 (92.7% revived) | 3.0 -> 0.9 ms |
| `warm_screen_7_to_1_map` | 1761 ms | 95 ms | 43 / 50 ms | 42 / 43 ms | 40 -> 1 (97.5% revived) | 2.5 -> 0.2 ms |
| `warm2_screen_7_to_1_map` | 1772 ms | 137 ms | 46 / 42 ms | 36 / 43 ms | 40 -> 0 (100% revived) | 3.1 -> 0.0 ms |
| `warm_screen_6_to_7_planets` | 1028 ms | 54 ms | 15 / 19 ms | 15 / 17 ms | 21 -> 0 (100% revived) | 1.3 -> 0.0 ms |
| `warm_screen_2_to_3_fleets` | 544 ms | 79 ms | 26 / 27 ms | 24 / 24 ms | 12 -> 0 (100% revived) | 0.8 -> 0.0 ms |
| `warm_screen_5_to_6_diplo` | 48 ms | 69 ms | 20 / 22 ms | 24 / 19 ms | 0 -> 0 | 0.0 -> 0.0 ms |
| `warm2..4_fleet_to_owned` (mean) | 1294 ms | 144 ms | 39 ms | 40 ms | 31 -> 0 (100% revived) | 1.9 -> 0.0 ms |
| `warm2..4_unexp_to_fleet` (mean) | 882 ms | 94 ms | 28 ms | 29 ms | 21 -> 0 (100% revived) | 1.2 -> 0.0 ms |

Takeaways:
- `GXBatch` removes per-ref channel round trips across every screen transition
  (cold and warm alike, including 0-callable Diplomacy: 56 ms -> 16-22 ms fused,
  69 ms -> 19-24 ms `--no-fusion`), cutting `55f4b153b` warm latencies by 2.5x-4x.
- Callable reuse (including virgin `Callee::DynamicUnbound` for unclicked
  `press_cb` wrappers) revives **100%** of warm-screen callables across every
  unclicked fused transition (97.5% on `warm_screen_7_to_1_map` where 1 button
  was clicked and bound `Callee::DynamicBound`, and 92.7% on unfused Colony due
  to 3 unfused inline `Lambda` callbacks), driving warm callable typecheck,
  fusion, and JIT compile time to **0.0 ms / 0 JITs** and cutting fused warm
  Ship Designer latency more than 2x below `GXBatch` alone (59/57 ms -> 26/26 ms).
- End-to-end from pre-`callable-perf` to `GXBatch` + callable reuse, warm Ship
  Designer dropped from 1462 ms -> 26 ms (~56x fused) and 5467 ms -> 35-45 ms
  (~137x `--no-fusion`), bringing every warm fused screen switch down to
  15-27 ms end-to-end (including iced layout, wgpu rendering, and compositor
  frame delivery).

## What it does not help

A first visit, a `fresh` block, and a new row of a list make new lambdas, and
each is compiled. The cost of one compile still matters.
