# Recursive activations and the Collection trait

Status: built 2026-08-25 (shrink = delete ruled and built 2026-08-29;
carried-kind tail loops 2026-08-30; the node-walk's one-activation tail
loop deleted 2026-09-26, `tail_calls_are_calls.md`)
Pins: `lang/functions.rs` (`tail_stateful_per_iteration`,
`fold_stateful_per_slot`, `tail_stateless_collapses`,
`tail_stateful_scalar`, `fn_invariant_tail_loop`,
`string_invariant_tail_loop`, `fn_formal_two_callbacks`,
`fn_formal_rebound`, `fn_formal_forwarded`, `cps_wrapper_recursion`,
`open_return_callee_in_callback`, `deep_nontail_recursion_completes`),
`graphix-fuzz/src/test/` (`jit_deep_nontail_probe`), `lang/attributes.rs`
`tail_recursive_stateful`, `lang/errors.rs` (`catch_per_activation`,
`catch_in_callee_stays_in_callee`, `catch_through_call`),
`lang/collection.rs`, `lang/select.rs`
(`shallow_ambiguous_same_tag_union`, `shallow_mixed_union_dispatch`),
`lib_tests/lift.rs` (`recursion_shrink_deletes_unreached_activations`,
`fused_recursion_sheds_unreached_blocks`),
`stdlib/graphix-tests/tests/activation_heap.rs`,
`graphix-shell/tests/recursion_memory.rs`,
`graphix-shell/tests/shell/check_leaves_assertions_to_the_build.rs`,
`bench/collection/README.md`
Supersedes: transient_recursion, interp_lazy_bind_cost

Amends `activation_state.md` Ruling 2 (the tail-loop clause) and
dissolves the "not planned: higher-kinded self" deferral in
`traits.md` §5. Nothing here changes the bottom-out rule, organic
firing, or atomic recursion.

## 0. The goal

A `map` that does the same thing whatever it is mapping over — an
array, a list, a map, or a structure the user invented — and that a
user can IMPLEMENT for their own structure in the language. Intrinsics
for the fundamental structures are fair game in a language like this
(`collection_intrinsics.md`); the ugliness was that ONLY the compiler
could implement `map`, because the per-slot reactive semantics (one
live callback instance per collection position, identity across
resizes, per-slot sleep/wake) existed only inside it.

Why it is more than beauty: per-slot reactivity is the one thing
Graphix has that Haskell and Rust don't. `fmap` over a tree of IO
actions gives a tree of unrun actions; `map(tree, |p| net::subscribe(p))`
gives a tree of LIVE subscriptions whose identities track the
structure's positions across updates. That claim is only true if a
user's structure gets it too.

The observation that makes it cheap: recursion already has activations
(`activation_state.md` Ruling 2 — an activation per level for non-tail
recursion, retained across cycles, materialized lazily), and an
activation is exactly what a collection slot is. The gap was one
clause: a tail loop collapsed to ONE activation, so a tail-recursive
`map` over a linear structure had one publish site instead of n.

## 1. The ruling

> **A tail call creates an activation like any other call.** The JIT
> runs a STATELESS tail recursion as one native loop, and may only
> because the loop answers what the activations answer.

The node-walk has no loop: every depth is an activation there
(`tail_calls_are_calls.md` — a one-activation interpreter loop was a
second evaluator for the same programs, and it answered differently).
A stateless body has no per-depth history the JIT loop could lose, so
constant space costs nothing where it fuses; a stateful body has O(n)
history, and O(n) space is exactly what a slot vector costs for the
same n live things.

**Stateless**, of a lambda body (`analysis::infer_effects` computes
`LambdaFacts { effect, stateless }` by a worklist fixpoint over each
body's calls; the gate is `LambdaFacts::is_pure` = Sync ∧ stateless):

- the body is Sync (a cross-cycle node such as `~` or any async
  builtin makes it Async, so those are already out);
- every builtin it reaches is `Effect::Stateless` (`effects.rs` — a
  builtin's ONE classification; `Effect::Sync` names cross-invocation
  state or partial-delivery dependence);
- it contains no `<-` whose target is one of the body's own bindings
  (the connect identity law gives a target per-activation identity; a
  `ConnectDeref` is conservatively stateful);
- every callee it reaches, transitively, is stateless.

Stateless means cross-invocation STATE only — effects do not
distinguish one activation from many, so `dbg`, `log`, `error`, `now`,
`exit`, `hbs::render` and the like are stateless, as are the pure
aggregates (`min`, `mean`, `array::window`); `count`, `uniq`,
`once`, `take`, `skip`, `hold`, the rand family and the http clients
are not.
`#[tail_recursive]` asserts the gate and the loop (`GXLambda::tail_loop`
for every instance, which also needs positional formals the loop can
rebind): a stateful or async body, or a labeled or variadic formal,
fails the assertion. The gate is analysis's; the loop is the JIT's: a
passed assertion holds once every instance of the definition the program
runs is inside a fused kernel, where its tail recursion is the kernel's
loop (`has_tail_loop`). After fusion, `analysis::check_tail_loops` walks
what is left of the node-walk (the callee bodies it binds, a kernel's
feeders) and refuses the first call it finds to an instance of the
definition, naming it (a call a collection makes of its callback by the
collection's own call; a call a builtin builds, by none), except a call
dispatching an instance whose body is one kernel running the loop
(`loops_in_its_kernel`): an instance over a callback that does not fuse
fails even where another instance fused. The assertion stays pending as
`DefAssertionKind::TailLoop` once its definition's check passed: that
check is not run again (a node-walked activation's analysis, its body
lazy, would misjudge it), but every instance a later analysis reaches
owes its loop, and one whose recursion it finds is none
(`GXLambda::tail_loop`) is refused too. So a later compile (a REPL
input) checks its own instances, and a run-time bind it covers is fused
(`fusion::fuse_instance`, as for a `#[native]` it holds) and checked
(`check_bound_tail_loops`) until the definition's failure is reported
(`TailLoops::checking`): the bound instance
itself is a dynamic call, dispatched in the node-walk, so a function
value that is the loop fails unless its body fused into one kernel that
leaves no call of it. A self-recursive instance's body is tried as a
region whose self-calls call the instance's own kernel
(`fusion::fuse_instance_body`), so the loop called through a function
value, or handed to a collection, is one kernel as a call naming it is;
the
program already runs, so the failure is reported as an unhandled error
is, once a definition (`DefAssertion::said`), and the assertion stays for
the compiles after it. Where fusion does not run (`--no-fusion`, a
dynamic module) only the gate is checked, as `#[native]` is not. Every
run-time bind fuses, so a function value costs what a call naming its
definition does: a collection slot's instance takes its prototype's
kernels; any other takes the kernels an earlier bind of a definition of
its lambda expression built, else its body is fused at this bind
(`fusion::fuse_instance`). A lambda in a body is a definition of its own
in each instance of that body (a slot, a level of a node-walked
recursion, a function bound again), and those definitions share one
cache (`BodyShared::bound`, held by what every compile of the enclosing
body shares), so the cache lives while the enclosing definition does: an
instance's bind takes the kernels an earlier instance's built, after
that instance is deleted too. It is keyed by what decides the kernels
(`fusion::BoundKey`): the instance's type, the signatures of the
instances around its definition (a type the body writes names their
variables, and a function it calls captures what they decide), its
captures' types and its body's fingerprint named by source, a callee by its
lambda expression and a handler by the raise the walk first meets it
at, so a raise to another instance's handler is redirected as a slot's
is (`fusion/share.rs`). An instance whose walk fused nothing is cached
as such and not walked again, so a node-walked recursion that binds an
instance per level tries its body once however deep it goes, unless an
assertion reaches the bind, whose check reads the walk. A bind of an
instance already cached still walks its body, for the fingerprint and to
splice the kernels, as a slot's does: a call whose function changes
every cycle pays that at each bind. A bind's walk adds
a failure to `FusionStats::failed` only where no bind recorded it before
for the same expression and reason (`FusionCtx::keep_new_failures`, a
slot's bind included), so the record does not grow with the binds. It
fuses as its runtime does, not as its call
site's flags say: a site the package root compiled (a stdlib function's body) has
fusion off, and one a collection or a builtin builds has no flags of its
own; a runtime whose flags disable fusion disables its context's
(`FusionCtx::disable`), so no run-time bind fuses there.

What follows for the three kinds of body:

| body | node-walk | JIT |
|---|---|---|
| stateless (arith, pattern, stateless builtins) | one per level | one, the native loop |
| stateful Sync (`count`, `uniq`, `<-` ...) | one per level | one per level, native recursion |
| Async | one per level, memory-bounded | does not fuse |

The two facts that forced the boundary, measured on both engines:
async recursion ALREADY allocated an activation per iteration (the
tail-loop gate required Sync, so an async body nested — `go(rest, acc +
(timer ~ x))` over 100 elements gave 4950, every level owning its
timer), and "a sync loop cannot observe the difference" was false:
`go([10, 20, 30], 0)` with `acc + count(x)` in the tail call returned
**6** under one activation and **3** under an activation per
iteration — which is what `array::fold([10, 20, 30], 0, |acc, x| acc +
count(x))` gives, because each FoldQ slot owns its `count`. The
per-iteration answer is the consistent one.

## 2. Mechanism — the interpreter needs no new driver

The non-tail dispatch path (`node/lambda/`, the body update under
`ensure_sufficient`) IS the per-iteration driver:

- **Activation = a retained instance per level.** Slot identity is
  depth, which is ordinal position in traversal order — the same rule
  MapQ applies to Map keys (a middle insert shifts later slots).
- **Re-feed** on the next cycle is the inner call site delivering the
  new tail to its already-bound instance.
- **Concurrency is right**: in `cons(f(v), map(tail, f))` the recursive
  argument does not depend on `f(v)`, so every level dispatches in the
  first cycle, as MapQ instantiates every slot at once. An accumulator
  threaded THROUGH an async value serializes, and FoldQ serializes
  identically (slot i's acc is slot i−1's output).
- **Stack** is heap-segmented under `ensure_sufficient`.

**A fresh activation is a run-time bind.** A depth reached at run
time is a lazy bind: `CallSite::bind` builds the new instance in a
compile task of its own at `Level::TOP` (`CallSite::build_bound` under
`node::as_runtime_bind`). Leak witnesses, a recursion that shrinks and
regrows every tick: `regrown-recursion`, `regrown-tail-recursion`;
`leakcheck` also bounds the node-walk's own slope.

**Shrink = delete.** A depth not reached this cycle is deleted
immediately; re-reaching it is a fresh activation. This is MapQ's rule
for excess slots, adopted because a recursion activation IS a
collection slot: retaining an unreached depth asleep and RESUMING it on
re-descent would make a per-depth `count(e)` depend on the loop's depth
history — unpredictable, and inconsistent with MapQ, whose regrown
slots are fresh. Built as a scoped `node::deselecting_arm` flag, set only
while `Select::update` sleeps an arm it actively DESELECTS (a genuine
shrink, not a whole-recursion pause), under which a recursive
`CallSite::sleep` deletes its callee (cascading) instead of retaining
it; cleared on crossing a callee body (`GXLambda::sleep`) so a
whole-recursion pause and external calls in the deselected arm retain.
A call site is recognized as recursive both statically (`is_recursive_edge`
on SCCs in `analysis::tail_loops`) and dynamically at run time
(`is_runtime_recursive`, marked via `ExecCtx::with_active_call` when a
dynamic call enters a function already active above it).

A function entered again under itself is a recursion, whose depths are
deleted, or a nested use of a higher-order function (`panel(a, || panel(b,
..))`, `array::map` in its own callback), whose arms pause. What tells them
apart is where the function that makes the call came from
(`ctx/reentry.rs`): the call is a **nested use** iff it is written in a
function the outer activation was handed, or in one such a function made or
named; else the outer activation's own text led back to itself. The calls
between the two activations are traced from the outer one down, each callee
expression followed through the names it reads: a `let`, a pattern's binding
and a written variable to what they read (`CompileCtx::bind_reads`), a formal
to the argument of its call, any other name to the text it stands in. So
another name for a function (`let h = b; h(..)`), a field, a reference or a
helper that hands it back changes nothing, and neither does a function an
argument also happens to hold. Only a callee that may be either (`select c {
true => body, false => leaf }`) is decided by the values: the one a name of
its own text holds is not handed. The activations around a call site and
their text never change, so a site asks once (`NotRecursion`): found to be no
recursion, it asks again only when it calls another function or a value it was
decided by is delivered again. A value that holds a reference to what may hold
a function (or to a place, which can move) is the exception, asked at every
call. A dynamic call that repeats an edge
(`(caller source, callee)`) marks its cycle's first call too; one that only
re-enters marks the calls since.
Sleep is still pause for arms that PERSIST — an arm is a fixed position
(pause/resume), a recursion depth is a transient invocation
(delete/fresh). The JIT twin is `FusedKernel::update`'s reclaim of
per-activation `SelfBlock` subtrees not stamped with the current reach
generation (`kernel_instance_state.md`).

A regrown depth is a new activation, entered and not born: its state is
fresh, its formals fire when their arguments do, and what it captures
stands stale (`bind_driven_bodies.md`). No callee is kept across a
shrink, pure or not. Pins:
`lang::functions::rec_shrink_deletes_unreached_depths`,
`rec_variable_shrink_deletes_unreached_depths`,
`rec_mutual_static_shrink_deletes_unreached_depths`,
`rec_mutual_dynamic_shrink_deletes_unreached_depths`,
`rec_closure_arg_shrink_deletes_unreached_depths`,
`rec_collection_callback_shrink_deletes_unreached_depths`,
`rec_mutual_dynamic_by_another_name_deletes_unreached_depth`,
`static_nested_hof_pauses_not_deletes`,
`nested_hof_over_a_function_variable_pauses_not_deletes`,
`rec_under_its_own_callback_leaves_the_caller_paused`,
`rec_or_handed_is_judged_again_when_a_value_changes`,
`ctx::reentry::test::an_event_does_not_search_the_arguments_again`,
`rec_pure_depth_swing_answers_each_cycle`,
`rec_regrown_depth_reads_its_capture_as_it_stands`.

Rejected: retaining shrunk activations (the initial call; revisited
for the semantics reason above). Rejected: an iterative slot-vector
driver (FoldQ generalized to successive tail-call arguments) — nesting
under stacker costs a few KB of segment per level against the tens of
KB of the retained instance, so a driver would save nothing that
matters; if per-activation footprint is the problem, the fix is
instance size.

## 3. Mechanism — the JIT

**A stateful tail loop is native recursion.** `emit_body_tail` jumps
only when `LowerCtx::tail.loop_head` exists; otherwise a tail-position
self-call is the ordinary native recursive call whose activation owns
its site blocks, so `f(n - 1, acc + max(n))` fuses and answers the same
on both engines (`tail_stateful_scalar`). A body that is stateless
loops by rebind-and-jump over one set of slots.

**Which lambdas loop in the JIT is decided by one predicate**
(`tail_loop_blocker`, `fusion/lowering.rs`, read by `analysis/tail_loops.rs`
to set `GXLambda::tail_loop` and by `fusion/lowering.rs` to set
`sig.has_tail_loop`; the node-walk dispatches every call as an activation,
`tail_calls_are_calls.md`). Besides the stateless/Sync gate in
`analysis/tail_loops.rs` (`LambdaFacts::is_pure`), `tail_loop_blocker`
checks five structural conditions:
1. the body references its own binding (`self_bind`);
2. the function has no variadic formal (`vargs.is_none()`);
3. every loop-carried formal has a kernel-encodable kind (scalars in
   registers, composite pointers, and two-word Values and Strings via
   the clone/drop protocol — every kernel `ParamKind`; `NoLoop::Formals`);
4. the body contains a self-call in tail position (`body_has_self_tail_call`);
5. the body holds no per-site memory (`site_memory`: a collection loop's
   words, a non-tail self-call's block root, a cycle through another
   function, or a callee holding any of those; `NoLoop::Memory`) that a
   native loop's passes would share where activations each hold their own.

An INVARIANT formal — passed unchanged by every self-call
(`invariant_formals`) — is never rebound, so even an fn-typed one
loops: it drops out of the kernel signature (`KernelSig::skipped_args`,
the fn-capture precedent — its body uses are statically resolved calls)
and `emit_self_tail_call` rebinds by explicit slot index, skipping
invariant slots. Collapse is unobservable for a stateless body, so the
node-walk and the JIT loop answer the same. Two prerequisites fell out
of the skip: the kernel cache key carries a RESOLUTION FINGERPRINT
(`FnResolutions` — per static lambda call site the callee's LambdaId
plus each forwarded fn-typed arg's resolution), because a kernel bakes
its instance's callback resolutions as CLIF calls and two sites agreeing
on every type can still resolve different callbacks; and the premat
wiring's synthetic Refs resolve by BindId alone in the emitter
(`JitEnv::lookup_id`). A collection-bodied lambda refuses
`build_lambda_kernel` explicitly — its sites inline the scaffold.

## 4. Depth is bounded by memory, not a counter

There is no call-depth limit on either engine — no delivered bottom,
no trip poison, no whole-derivation rule. Eric's preference: limit
depth to available memory. The interpreter was already there once the
counter went; the kernel's non-tail self-calls run on the machine
stack, so it needed the JIT twin of `ensure_sufficient`:

- `graphix_stack_check` (0 interrupted / 1 call / 2 grow) at every
  self-call site, and at a call into another kernel where the caller's
  and the callee's heights (the longest chain of distinct kernels each
  calls, itself included) fall in different blocks of
  `jit::CHECK_EVERY` (8): a chain descends in height, so it checks at
  least once every 8 frames, and a shallow call pays nothing — the same
  helper-returned-flag branch shape the counter had, so the fast path
  costs what the counter cost. On 2 the site spills its CLIF args to a
  stack slot at an 8-byte stride and calls
  `graphix_grow_stack(thunk, args, out)`, which runs the callee's SPILL
  THUNK on a fresh 32MB segment (`stacker::grow`); the thunk (one per
  lambda kernel, declared with the kernel's body so a caller can import
  it, emitted after the body by `jit::emit_trampoline`, and named by a
  caller's record as `RelocTarget::CalleeThunk`) loads the params as
  the signature declares, calls the kernel, stores the two result words.
  Cross-kernel edges are acyclic (mutual recursion de-fuses), but a
  chain of distinct functions is as deep as the program is long, hence
  the height blocks. Measured: 2,000,000 deep in 1.4s and 507MB, ~250
  bytes of stack per level.
- The block-tree walks (`FusedKernel::drop`'s free, the reclaim) are
  explicit worklists — they recursed one Rust frame per activation,
  invisible under a 256 cap and a tokio-worker overflow at 20k.
- **The stack budget**: per runtime, on its `Control`
  (`Control::set_stack_budget`), starting from `GRAPHIX_STACK_BUDGET`
  (bytes, or with a `K`/`M`/`G` suffix; a malformed value is reported
  and ignored) or `graphix_compiler::set_stack_budget`, unlimited by
  default; a thread-local counts live grown segments, and a grow that
  would exceed the running runtime's budget aborts it through
  `stack::budget_abort` —
  the ONE exit for both engines, setting `CtlFlag::StackBudget` beside
  `Abort` on the runtime's `Control` (`Control::stop`, read
  back by `Control::stopped_by`) (the node-walk still gets that one
  segment so it unwinds at its next poll). `GXHandle::budget_aborted()`
  reads it and the fuzz runner maps a budget-aborted runtime to
  `Outcome::Timeout`: one outcome for a runaway whichever limit stops
  it, attributed to the subject's own runtime. Which containment fires
  first on an unbounded descent is a race between the engines' descent
  speeds (the JIT reaches 1GB in under a second, the node-walk in
  ~17s), not a property of the program. Fuzz children run under 1GB
  because a runaway kernel recursion otherwise grows stack at
  ~350MB/s until the subject deadline; `GRAPHIX_FUZZ_MEM_LIMIT` caps
  their address space.

Rejected: keeping the counter on the kernel while the interp lost it
(the engines would disagree above 256 on any deep sync non-tail
recursion). Rejected: the entry-only interim (`ensure_sufficient`
around `FusedKernel::update`, a fresh segment per invocation) — it bounds
depth at ~segment/frame, a large fixed number rather than memory, and
fails silently (a segfault) past it. Containment otherwise is
`atomic_recursion.md`'s: the interrupt (`Ctrl-\`), the budget.

## 5. The cost of an activation

Every call is a retained activation, so the node-walk's memory is linear
in the whole call tree, not the depth: linear recursion costs O(depth)
and naive `fib(n)` costs O(calls). Per §2 the lever is instance size.
What was
superlinear was the DYNAMIC SCOPE: `Scope { lexical, dynamic }` were
both path strings, `Scope::append` extended both, and an activation's
body compiled under its call site's dynamic path — one retained string
of ~11 bytes × depth per level, Σ ≈ 2.2GB at 20k deep, 78% of cycles
in `is_canonical`. Its only consumer was the catch registry.

Eric's question settled the design: why extend the dynamic scope per
iteration at all? A handler install is the only event that must move
it.

- **`Scope::append` is lexical-only.** Blocks, select arms, handler
  bodies, lambda defs, impls and modules extend the lexical path and
  inherit the dynamic scope unchanged; a recursion whose body installs
  no handler shares its caller's dynamic scope across every activation.
- **`DynScope` is a parent-linked chain, one node per handler install**
  (`lib.rs`). `Catch::compile` covers the rest of its block with
  `scope.with_catch(..)`; `?` (compile) and a throwing call site
  (`typecheck0`) read `scope.dynamic.catch()` — the node IS the
  registry, so there is no `Env.catch` map and no longest-prefix walk.
  The lambda def gate compiles the body under a faux-catch CHILD of the
  def scope (collecting the body's `throws`) instead of overriding a
  registry key. A recursion whose body DOES install a handler adds one
  node per activation — the chain's legitimate length, O(1) per level
  ("catch in the body is something I could see being useful, so we have
  to handle it").
- Equivalence with the string registry: both lookups run at
  compile/typecheck time after every covering catch is installed, and a
  catch covers only scopes created after it, so reading the covering
  node sees exactly what the longest-prefix walk saw. `DynNode`'s drop
  is a loop down the parent chain (stack discipline).

| `--no-fusion`, release | 10k | 20k |
|---|---|---|
| deep `n + f(n-1)` | 1.19s / 568MB → 0.28s / 134MB | 4.10s / 2050MB → 0.52s / 236MB |
| async tail | 1.25s / 584MB → 0.35s / 151MB | 4.44s / 2083MB → 0.69s / 271MB |
| flat async map | unchanged (0.41s / 197MB) | unchanged (0.83s / 359MB) |

Nested cases are linear. `activation_heap.rs` counts the live heap bytes
of 1, 5k and 20k node-walked activations and slots in-process (and 20k,
80k and 160k fused activations) and caps their slope a few percent over
the measured cost (5,290 bytes per node-walked activation, 3,164 bytes
per slot, 192 bytes per fused activation, the same on every host);
`recursion_memory.rs` holds the peak RSS slope of the same node-walked
programs, stacks included, to 9,850 bytes per activation (measuring
~8.8–9.4 KB) and 4 KB per slot (measuring ~3.2 KB).

## 6. The Collection trait

```graphix
trait Collection {
    val fold: fn(self<'a>, init: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e) -> 'b throws 'e;
    val filter_map: fn(self<'a>, f: fn(x: 'a) -> [`Keep('b), null] throws 'e) -> self<'b> throws 'e;
    val flat_map: fn(self<'a>, f: fn(x: 'a) -> self<'b> throws 'e) -> self<'b> throws 'e;
    val map: ..    = |c, f| filter_map(c, |x| `Keep(f(x)));
    val filter: .. = |c, f| filter_map(c, |x| select f(x) { true => `Keep(x), false => null });
    val find: ..   = fold over an Option<'a> accumulator;
    val find_map: .. = fold over an Option<'b> accumulator;
    val len: fn(self<'a>) -> i64 = |c| fold(c, 0, |n, _| n + 1);
}
```

- **Required**: `fold` (traversal), `filter_map` (construction with
  selection) and `flat_map` (construction by concatenation — deriving
  it needs an identity element, which no self argument can witness).
  `map`/`filter` derive from `filter_map`; `find`/`find_map`/`len` from
  `fold`. Derived methods inherit the required method's slots, so a
  user type gets per-slot semantics from three hand-written recursions.
- **The blessed implementations are the intrinsics** (core's `mod.gx`:
  `impl Collection for Array<'_>`, `impl<'k> Collection for Map<'k,
  '_>`, `impl Collection for List<'_>`, marker bodies — `'array_fold`
  etc. — `collection_intrinsics.md`). They override every default,
  `len` included (O(1); `core_array_len`/`core_map_len` are core
  builtins the array and map packages bind to). The scaffold loops stay
  THE fast path: a list-accumulator body fused as a tail loop is a cons
  per element plus a reverse plus a copy, and the predictable-
  performance rule says that cannot be the default. What the general
  mechanism replaces is the intrinsics being the ONLY way.
- **A user's linear structure** writes `filter_map` as a tail chain
  over a list accumulator, front to back, finished by
  `list::to_array_rev` (one Rust walk) or its own constructor.
  Front-to-back matters: the suffix pattern `[init.., x]` would avoid
  the reverse but makes depth d element n−1−d, so every append shifts
  every slot. In-place `push` on a uniquely owned array does not work
  here: under per-iteration activations iteration i's accumulator is
  retained by i and passed to i+1, never unique.
- **Map is a functor over VALUES** under the last-parameter hole
  (`self<'a>` ≡ `Map<'k, 'a>`), so `Collection::map` on a Map maps
  values and `Collection::fold` folds values; `map::map_kv`/`map::fold_kv`
  are PAIR operations and stay as they are. Haskell draws the line in
  the same place (`Functor (Map k)`, `foldrWithKey` beside it).
- **Naming**: `Map` is the builtin type, so the trait is `Collection`
  (Eric's call).

Deletable at parity today (`bench/collection/README.md`): Array `map`
via `init`, and Map's whole impl (already Graphix, at parity through
`fold_pairs`). Array `map` and `filter` derived from `filter_map` fuse
but build and unwrap a `` `Keep `` per element, which the intrinsics do
not. Not yet: `fold` (the loop itself),
`find`/`find_map` (an Option-carrying fold can't early-exit, 2.4x),
`flat_map` (fold+concat is O(n²) by construction and doesn't fuse), and
List (per-element call overhead in a hand-written loop — `len`/`a[i]$`
calls plus the cross-kernel `f` call, ~50x — the cost any user impl
pays). Every intrinsic stays; the measurement decides per operation,
not principle.

## 7. Higher-kinded self: the hole

`self<'a>` is not a trait parameter; it is `self` as a type
CONSTRUCTOR. The design keeps traits v1's clean property — TYPING never
needs resolution; impl selection is a typecheck1 codegen decision:

- **A constructor is a type with a HOLE in its last parameter.** Two
  `Type` forms: `App(ctor, arg)` (`self<'a>`, `'c<i64>`) and `Hole`,
  spelled `'_` (Eric: it reads as the elided parameter, is explicit in
  a head, and round-trips when a bound constructor prints). `Type::app`
  fills when the constructor is concrete; a cell bound to an
  application whose constructor has since bound is READ as the filled
  type (`Type::app_filled`, applied by `with_deref`), so `is_a`,
  `cast`, select coverage, the typed printer and `kernel_abi` see
  `Array<'b>`, never an `App`. Only an OPEN constructor stays an
  application, treated like an open cell.
- **Decomposition is syntactic, on the receiver's outermost form only**
  (Haskell's rule; no kinds in unification): `decompose` splits
  `Array<e>` → `Array<'_>`, `e`; `Map<k, v>` → `Map<k, '_>`, `v`; a
  reference BY NAME with its last parameter; an abstract likewise;
  anything else (struct, tuple, union, primitive) is "not a type
  constructor". `fill_hole` is its inverse. In `contains`: `(App, Ref)`
  precedes the reference-expansion arm (a name is decomposed, never
  expanded); the general `(App, _)`/`(_, App)` arms sit at the END of
  the dispatch so ⊥, `Any` and an open cell keep theirs. The
  constructor variable binds BY NAME (`bind_ctor`) — through the
  general walk it met the expansion arm and bound to a list's union
  body. One recovery: a cell bound through `contains` holds a typedef's
  EXPANSION, which decomposes to nothing, so `app_split_for` unifies
  each registered head of the variable's trait bounds (filled with a
  fresh element) against the receiver, and the head that contains it is
  the constructor. `Hole` is a leaf equal only to itself and never
  bound; codegen match sites refuse it through their catch-alls, so an
  application that ever reached them would de-fuse, never miscompile.
- **Constructor traits**: `TraitDef.hole` — a trait applies `self` in
  every signature or in none (mixed is an error at `deftrait`). An impl
  head has exactly one hole, as the last parameter of its outermost
  form; outside the trait's own package only `Abstract<..>` targets are
  allowed (in the type's package or the trait's), while builtin and
  structural constructors belong to the trait's package alone.
  `find_impl` matches constructors (`Array<'_>` structurally,
  references by name); `resolve_trait_call` decomposes the resolved
  self type instead of expanding it; a receiver that does not decompose
  (a union of arrays) is refused. `'_` anywhere but an impl head is
  refused.
- **Generic code**: `'c: Collection` makes `'c` a constructor variable
  and the receiver is written `'c<i64>`; the sugar `|c: Collection|` is
  `'c: Collection, c: 'c<'e>` (`Type::trait_param`, one minting path).
  Per-callsite elaboration means the def-time body carries `App('c,
  'b)` as a form that normalizes when `'c` binds at each instance.
- **Rust-backed abstracts with parameters** decompose like any
  reference; a newtype delegates (`type AltMap<'k, 'v> = Abstract<Map<'k,
  'v>>`, `let map = |m, f| AltMap(map::map_kv(m.0, |k, v| (k, f(v))))`).

### Rejected: v2 trait parameters

`trait WithErr<'e>` / `impl WithErr<`FsErr> for File` — parameters as
OUTPUTS of impl selection. Deferred because the client is thin: the one
named case is a custom error type, and union error types plus `?`
already cover most of what Rust needs `From` for (the residual is
encapsulation of a hidden error API). The hole cannot substitute — it
reads its bindings from the receiver's STRUCTURE, which is exactly why
it is resolution-free; an error type is a fact about the IMPL, which is
what "parameters as outputs of selection" means and why v2 pays the
resolution-order cost. Smuggling one into the receiver is a phantom
parameter, the pattern the io migration removed. Build it against the
first real module that wants it.

## 8. Typechecker rules the trait forced

All pre-existing, all pinned through the trait's defaults
(`lang/collection.rs`):

1. **A call site pre-unifies PARAMETER positions only**
   (`Type::pre_unify_arg` / `FnType::pre_unify_params`). Pushing
   declared parameter types into an unannotated callback is right; also
   pre-unifying the callback's still-open RETURN cell bound it to the
   whole declared return on first contact (`Option<'b2>` ⊇ open cell),
   and a generic `filter_map` wrapper was uncompilable. The return is
   judged after the body types.
2. **Wildcard narrowing skips union scrutinees** (`Select::typecheck0`):
   the walk that teaches `select n { 0 => .. }` its scrutinee is `i64`
   bound an open union member to an arm's type test (`select acc { null
   as _ => .., found => .. }` over `[e, null]` bound `e := null` and
   reported the second arm dead). A free union member stays free.
3. **The TVar×TVar fast path compares CELL identity** (`TVar::same_cell`),
   not tvar identity: two vars already aliased into one cell are
   unified, and falling through to the cycle guard poisoned both.

Open, deliberately: a named type variable in a lambda BODY annotation
(`let init: Option<'a> = null`) is a fresh cell, not the enclosing
signature's `'a`. Rust's rule (a body name means the definition's
variable) is the candidate and needs the instance-time name→type map.

## 9. Runtime type tests over recursive values

A select arm's inferred type predicate runs through `is_a`, and the
Variant arm recurses into payloads, so on a recursive ADT one consult
walked the entire remaining chain on native stack: a Graphix fold over
a 1000-element list aborted the process. Two rules:

- `Type::is_a_int` runs under `ensure_sufficient` (a runtime type test
  recurses through VALUE structure, so its depth is program-driven).
- **Shallow discriminators** (`Type::shallow_discriminant`, sealed
  lazily on the `PatternNode` at the select's first consult,
  `GXDBG_SHALLOW=1`): each arm's inferred predicate is sealed against
  the settled scrutinee type — members flattened, refs resolved
  seen-guarded, bound tvars deref'd — and a payload-carrying shape is
  replaced by its outermost form (payloads → `Any`) iff exactly ONE
  member overlaps its runtime footprint. Same tag+arity twins,
  tuple-vs-array, any-length arrays beside other array members, and
  explicit `T as x` predicates that narrow a member (e.g. `Array<i64>
  as a` over `Array<[i64, string]>`) keep the deep walk; an explicit
  `T as x` predicate that holds the whole of every member it could meet
  (`holds_what_it_meets` / `covers_what_it_meets`) uses its shallow
  discriminator in both engines. A payload position keeps the predicate's part where the
  member holds `Any` there (outside function types and references) and
  the part does not hold the member's: a pattern that takes an `Any`
  apart is typed by its arm, and only this test checks it (`((a, b), n)`
  over `(Any, i64)` seals `((i64, i64), Any)`; pins
  `lang::select::destructure_under_an_any_part_*`). A part kept is sealed
  the same way against the member's part, through cells and never
  through a named type, so a nested pattern over a recursive type whose
  elements are `Any` is tested at the pattern's depth, never the value's
  (`` `Cons(_, `Cons(_, t)) `` over ``L = [`Cons(Any, L), `Nil]`` seals
  `` `Cons(Any, `Cons(Any, Any)) ``; pin
  `typ::cast::tests::shallow_discriminant_shallows_a_kept_part_in_turn`).
  Consults drop from O(remaining) to O(arity); the list
  recursion curve went linear (release 49.4s → 0.41s at 8k). The kernel
  already tested tag+arity in O(1); this removes the engine asymmetry.

## 10. One compile channel

`compile_stmt` (the per-statement entry `--check` drives) carries the
`analysis::analyze` call itself, and `compile()` is a thin wrapper over
it — so `--check` rejects a false `#[tail_recursive]` with analysis's
own message and `GXDBG_EFFECT=1 --check` prints the effect facts. The
analyze call used to sit only at `compile()`'s tail, past where the
check path stopped (`check_leaves_assertions_to_the_build.rs`).

## 11. The pressure tests

Three shapes, one per part of the mechanism; the first two are
fixtures in `lang/collection.rs`:

1. **Newtype delegation** (`collection_newtype_defaults`) — an abstract
   over an array, its three required methods over the intrinsics.
   Stresses only the trait: the hole, `use core::Collection::*`, the
   impl head form; the slots are the intrinsics'.
2. **A linear structure** (`collection_user_cons_list`) — a user cons
   list as a union typedef whose required methods are annotated
   module-level recursions. Stresses the amendment: this is the shape
   that used to hit the depth cap, and where the interpreter's
   per-activation footprint is measured.
3. **A tree** — the admin package's browser, a netidx path tree with a
   subscription per node: `type Tree<'a> = [`Node('a, Array<Tree<'a>>)]`,
   `map` is `` `Node(f(v), array::map(children, |c| map(c, f))) `` —
   recursion THROUGH a callback. Slot identity is tree position, the
   right identity for a browser (collapse a subtree: it sleeps; expand:
   it wakes). A rec callee inside a collection callback fuses
   (`fold_callback_name_collision`, `lang/functions.rs`).
