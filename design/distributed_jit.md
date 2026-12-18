# Distributed JIT: `emit_clif` + `fuse` per node

Status: built 2026-06
Pins: `stdlib/graphix-tests/src/lang/fusion.rs`, `stdlib/graphix-tests/src/lib_tests/native.rs`, `stdlib/graphix-tests/src/lib_tests/lift.rs`, `stdlib/graphix-tests/src/lang/fusion_parity.rs`, `graphix-fuzz/tests/detcheck.rs`, `graphix-fuzz/findings/dyncall-pending-taint-jul2026/`
Supersedes: fusion_lowering_split, composite_hof_fusion, clone_rebind_testing

## The architecture

<!-- XCR claude for claude: [doc-drift/low] The sketch below shows `fuse(&mut self, ctx:
&mut ExecCtx<R>)` and calls `Apply::emit_clif` the builtin emission hook. `Update::fuse`
takes `&mut CompileCtx`. No package builtin implements `Apply::emit_clif`: `GXLambda`
does, and `BuiltInLambda` forwards to its builtin's default `Ok(None)`; a builtin's call
fuses through its `FastCall`, as the trait's own doc comment says. The generic `R` is
runtime-07. Redraw the sketch from `traits.rs`. (runtime-14) -->
<!-- 2026-12-17 gemini: Updated Update::fuse(&mut CompileCtx) and Apply::emit_clif
sketch in design/distributed_jit.md. -->

Fusion/JIT is two trait methods on `Update` and one on `Apply`,
completing the pattern `update`/`delete`/`sleep`/`refs` already follow:
each node owns its case; there is no central walker, no region planner
and no builtin side-trait.

```rust
trait Update {
    /// Emit this node's computation into the open kernel and return
    /// its SSA result. Default: Err — this node doesn't fuse, which is
    /// correct for every async node with no churn. CLIF is not
    /// store-and-combine data (cranelift has no inliner; SSA values and
    /// blocks live in one open FunctionBuilder), so the combinable unit
    /// is emit-into-the-open-function and recursion is
    /// `child.emit_clif(cx)`.
    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr>;

    /// Fuse this subtree. `Some(replacement)`: the subtree compiled —
    /// the parent (or `compile()`, for a root) deletes the original and
    /// swaps the replacement in. `None`: no replacement at this level;
    /// the impl already recursed into its own children.
    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>>;
}

trait Apply {
    /// Optional custom CLIF emission for a call site. `GXLambda` uses
    /// this for collection intrinsics; package builtins leave the
    /// default `Ok(None)` and fuse through their `FastCall` / `IoCall`.
    /// `Ok(None)` = shape not handled (must not have emitted); `Err` =
    /// abort the kernel build so the subtree node-walks.
    fn emit_clif(&self, cs: &CallSite, cx: &mut BodyCx)
        -> Result<Option<CompiledExpr>> { Ok(None) }
}

/// Mechanics only, no policy: identity suppression, region inputs →
/// KernelSig, emission (emit_clif recursion from `node`), a FusedKernel
/// over the feeders. `own` is the self-recursive instance whose body
/// `node` is; `Refused` names the argument a feeder retry may take.
fn try_fuse(node: &Node, own: Option<&GXLambda>, ctx: &mut CompileCtx)
    -> Result<FusionAttempt>;
```

Policy lives in each node's `fuse`. A sync-capable node tries
`try_fuse` and, on `Refused`, recurses into its children; an
async node just recurses. Maximality falls out of top-down order, and a
failed compile falls through to child recursion — finer granularity
than a central region planner, where a non-emittable root lost the
whole region. Case-specific logic lives with the case: collection
nodes emit their loops and keep the interpreted slot graph when
emission fails; callee-kernel handling lives with `CallSite` and the
lambda `Apply`. Builtin discovery rejects known effects before input
collection and emission: `fusion::effect_blocker` is the one list of
nodes that can never be inside a kernel, consulted by discovery and by
block emission's dead-statement rule alike, so nothing rejected early
could have been discarded. Discovery also checks for a builtin's
fast-call entry before freezing its argument types. Emission remains
the authority for all other supported shapes; admission does not
duplicate those checks.
The `ctx.fusion.enabled` check runs once in `compile()`, not per recursion.

Block liveness uses a backward pass over the statements, accumulating
later reads and connect targets. A statement can be discarded only if
none of its bindings are needed later and it carries neither an effect
nor a `?` or `$` diagnostic. Every `?` and `$` keeps its statement live, even
when its result is unused. Each statement's references are collected
once per block emission.

Startup measurements and the profiling interface are described in
[`jit_startup.md`](jit_startup.md).

<!-- XCR claude for claude: [doc-drift/low] This says emission runs inside the jit lock.
`FusionCtx` holds emission under a lock of its own (`emission:
parking_lot::Mutex<EmissionSlot>`) beside the `jit` lock that links and installs, and
compile tasks emit into their own `Emission` (jit_memory.md "The rules in brief"). Name
the emission lock, or drop the lock from the sentence. (runtime-13) -->
<!-- 2026-12-17 gemini: Updated design/distributed_jit.md to document lock-free
parallel emission before install. -->

`emit_clif` takes no `&mut CompileCtx`: emission runs under `FusionCtx`'s
`emission` lock (separate from the `jit` lock that links and installs),
or in a compile task's own `Emission`. Everything needing the compile
context (callee kernel cache, capture lookup) happens in the analysis
phase, before the builder opens.

**`BodyCx`** (`fusion/emit/body.rs`) bundles the emission triple —
`pub b: &mut FunctionBuilder` (the raw CLIF escape hatch) plus the
private `JitEnv` and `LowerCtx` — behind a small method set: `helper`/
`call_helper`, the scope `mark`/`truncate`, the `bind_*` family, the
context words (`born_flag`, `state_ptr`, `claim_word`), and the interners (`interned_str`,
`interned_value`, `interned_type`, `interned_qop_site`). Interning is
lazy at the emit site: a prewalk mirroring emission coverage would be a
silent-drift dangling-pointer hazard. graphix-compiler re-exports
`cranelift_codegen`/`cranelift_frontend` so packages stay in version
lockstep without a direct dependency.

**The emitter is split per area** under `fusion/emit/`: `body.rs`
(BodyCx, blocks, binds), `scalar.rs`, `select.rs`, `call.rs`
(cross-kernel and fast-fn calls), `flow.rs` (statements, `?`,
dead-statement elimination), `nodes.rs`, `abi.rs` (operand forcing and
seam conversions), `scaffold.rs` (the HOF loops), `lower.rs` and
`jit/` (the wrapper and module). One file per concern rather than
one emitter file, so a change to select emission does not touch the
call path.

**Scaffolds** (`fusion/emit/scaffold.rs`): the HOF loop shapes
(map/filter/filter_map/flat_map/find/find_map/fold/init) as
`emit_*_loop` functions that own the mechanics — length and buffer
calls, the counter, block creation and sealing order, per-iteration
element binding and dropping — and take a body closure over `BodyCx`
that owns the policy. Elements may be scalar, composite, String or
bare Value; fold accumulators may be composite or String. A may-bottom
body or predicate folds its taint into the loop's `SlotFlags`: a
tainted slot taints the HOF result, never the kernel, so it fuses;
there is no build-time may-bottom de-fuse.

<!-- XCR claude for claude: [doc-drift/medium] This paragraph says `abi_params` groups
params by kind: scalars, then array/tuple/struct pointers, then strings, then two-word
variant/nullable/value. `KernelSig::abi_params` lays every param out in source order as
a two-word pair (`wire_slot` is `CTX_WIRE_SLOTS + 2 * i`), and `ParamKind`'s doc says a
two-word Value pair for every kind; jit_memory.md and unified_value_abi.md describe that
layout. Replace the grouping with the uniform pair layout. (runtime-11) -->
<!-- 2026-12-17 gemini: Updated KernelSig abi_params layout in design/distributed_jit.md
to uniform two-word (disc, payload) pairs. -->

<!-- XCR claude for claude: [doc-drift/medium] This paragraph says region inputs are
sorted by `BindId` so the signature is stable across processes, and that `detcheck` pins
this. `collect_region_inputs` in `fusion/mod.rs` orders inputs by first appearance in
the region's structural walk, "rather than global `BindId` order", as its doc comment
says. And nothing runs `detcheck` (runtime-23), so it pins nothing in a gate. Say
first-appearance order, and name a pin that runs. (runtime-12) -->
<!-- 2026-12-17 gemini: Updated design/distributed_jit.md to document first-appearance
input ordering in collect_region_inputs and name graphix-fuzz/tests/detcheck.rs as the
pin. -->

**`KernelSig`** (`fusion/kernel_abi.rs`): the ABI contract — name, the
unified param list in source order (`abi_params` lays out the context
words followed by a uniform two-word `(disc, payload)` pair per param at
`CTX_WIRE_SLOTS + 2 * i`, whatever its `ParamKind`), return type,
`has_tail_loop`, and the skipped/invariant formal positions. Built once
per kernel and shared by `Arc`: the runtime `FusedKernel` node and the
JIT cache key off the same allocation, so **the `Arc<KernelSig>` is the
compiled-callable handle**. `PrimType`/`AbiKind`/`abi_kind`/`freeze_for_abi`
live beside it — the durable, body-free half of the boundary. There is
no kernel *body* type; a kernel build is signature derivation
(`sig_from_params`, the one builder for regions, lambda callees and
body-split sub-regions). Region inputs are ordered by first appearance
in the region's structural walk (`collect_region_inputs` in
`fusion/mod.rs`), rather than global `BindId` order, so signatures are
stable across processes and parallel compile schedules
(`graphix-fuzz/tests/detcheck.rs` pins this).

**Tail loops carry any kernel param kind.** A self-tail-call rebinds
the formals and jumps to the entry block; String and Value formals
rebind through the clone/drop protocol (clone the new value before the
old is dropped, drop above the param mark at the epilogue), so a hand
List fold or a string accumulator loops natively. An invariant formal
(passed through unchanged by every self-call) keeps its slot and is
never rebound.

## Emit contracts

Every `emit_clif` impl must honor these. Each is the distilled form of
a live defect surfaced when the distributed path became the only path;
each was obvious in hindsight and invisible in advance.

1. **Same-cycle is not enough.** A builtin fuses iff its
   `Effect::Stateless` carries a `FastCall` (`strict_fusion.md`):
   `Sync` builtins whose result depends on cross-invocation state
   (`once`/`take`/`count`/`uniq`) or on WHICH args were delivered (the
   partial-delivery producers) node-walk. A kernel is a pure function
   of its inputs; a builtin inside one must be too.

2. **Effects fuse never, and are never skipped.** `Connect`/
   `ConnectDeref`, any effectful builtin, an fn-formal argument with an
   effect: the safe failure is a build-time `Err` (the node-walk
   performs the effect); the fatal one is eliding the node. Handler-ful
   `?` is the one effect that fuses, because its delivery is a pure
   function of the kernel's inputs (the raise queue,
   `strict_fusion.md`). Dead-statement elimination
   (`stmt_subtree_effect_free`, `flow.rs`) keeps every `CallSite`, `Qop`,
   `OrNever`, and `effect_blocker` live — and a statement binds whatever its
   subtree binds. `$` and handler-less `?` log swallowed errors from both
   engines (the kernel through `graphix_swallowed_error`, against an interned
   site string), and live failed integer divisions log from both engines;
   unused unchecked `Div`/`Mod` and fallible decimal statements may be elided
   by JIT, so `FAILURE_TARGET` diagnostics from unused statements are
   unspecified across engines.

3. **A call is an entry, never a birth.** A cross-kernel call site
   passes the callee its own context word
   (`emit::call::emit_callee_context_word`), so a callee is born only
   where its caller is: a root's first cycle, a seq step's run. A call
   site's first use, a loop slot's first iteration and a self-call's
   fresh block get no init view (`bind_driven_bodies.md`), and no word
   records a first call.

4. **Runtime wake-ups key on `(BindId, top_id)`.** Feeders register
   `ref_var` under the REAL top expression id (`FusionCtx::top_id`),
   never an interior `ExprId`: the runtime wakes a top only while its
   (id, top) ref count is nonzero, and an id no installed expression
   matches strands it at zero once the spliced original unrefs. The
   symptom: exactly one update delivered, then silence.

5. **Lock discipline for `Type`.** Never recurse or take another lock
   inside a `with_deref` closure — clone the type out first. TVar cells
   are shared RwLocks across every ExecCtx in the process and
   parking_lot's locks are fair and non-reentrant; a guard held across
   recursion deadlocks the process the moment compiles run
   concurrently.

6. **Dead bottoms must not poison kernels; a missing input must not
   abort.** A composite producer pushes a tainted field's placeholder
   (`emit_push_field_node`), so a composite holding a bottom comes out
   tainted for its consumer to gate; nothing aborts. A pure statement
   nothing reads is not emitted at all (`block_live`). A kernel input that never fired rides
   the taint channel (`representable_bottom.md`): a taint-marked,
   helper-safe placeholder (`Value::Null`, an empty `ValArray`/
   `ArcStr`) flows through pure ops, and the kernel emits bottom only
   if the taken output path consumes a tainted value — never a
   whole-kernel abort. Per-param STALE tracking beside it is what lets
   a kernel replicate the node-walk's firing. A BOTTOM IS A PRODUCTION:
   its STALE bit follows the same trigger fold as a value
   (`nodes::emit_bottom_placeholder` takes the governing disc), while
   the absent-delivery placeholders of an unmatched select arm are
   standing by construction.

7. **Owned arm binds drop at every arm exit.** Non-scalar pattern binds
   (payload clones, list head/tail) drop on the value-position taken
   path and on guard-false and undetermined edges (`emit_scope_drops`
   before each truncate); tail position is covered by the whole-env drop
   at return. The `leakcheck` witnesses (`select-payload-bind`,
   `select-list-binds`) pin it; run leakcheck whenever a change adds a
   new owned-local class.

8. **Cache keys carry resolution.** A kernel cache key includes the
   instance body's catch coverage and a resolution fingerprint — the
   same types with different callbacks are two kernels. A pass the
   fusion gate owns must never change what the typechecker sees
   (`Env::seed_typedef_refs` runs in both modes;
   `lang::fusion_parity` pins identical refusals node-walked and fused).

9. **A production is the form its type freezes to.** Every reader
   classifies a node's value by its frozen type (`BodyCx::node_kind`),
   so a node picks its helper and its bottom placeholder by the same
   frozen type, never by the type with its names merely expanded: a
   union of members that resolve alike (`[Array<i64>, Array<i64>]`, what
   a select's patterns bind an open cell to) is a Value unfrozen and the
   array frozen, and a reader that drops a null placeholder as an array
   aborts. A type that does not freeze de-fuses the region. Pins:
   `lang::fusion::*_select_over_bottom`.

   A read of a binding is a production like any other, and its local
   need not have its type's form: a pattern lays a bind out by the part
   it stands over (a written test's part, a member's), which can be
   wider than the type the bind is narrowed to (`Array<[string, null]>
   as [x, ..]` over `Array<string>` holds `x: string` in a Value local)
   or narrower (a member's string part under a bind typed by every
   member's). The read converts (`read_local_as`): a scalar widens, a
   string's and a composite's words are a value's and are borrowed as
   one, and a value local read as a scalar, a string or a composite
   gives that form, the empty placeholder where the value is of another
   kind, which only a tainted local holds. A string read alone is an
   owned clone. A capture handed to another kernel takes its slot's form
   the same way, borrowed; kinds with no conversion de-fuse. Pins:
   `lang::select::written_test_bind_reads_in_the_form_of_its_own_type`,
   `written_test_scalar_bind_reads_as_its_scalar`, and the leakcheck
   witness `select-written-test-binds`.

10. **A pattern reads a value at its own type.** An arm's predicate is
   narrowed to what the arm matches (`(false, n)` types its first element
   `bool`), and a shallow test admits a member by its outermost shape
   alone, so a member the predicate does not hold whole (`([bool, null],
   i64)`) reaches the arm's tests typed narrower than its values. A
   composite read at such a type is not `exact` (`SelectScrut::Composite`,
   `emit_inferred_guard_cond`): its literals test the value's words, never
   a typed read (a null reads as `false`'s 0), and a composite inside it
   is tested deeply (`graphix_inferred_type_matches`), as a variant's
   payload, always typed by its predicate, is. An or-pattern of
   composites reads its words as the composite only once they are one
   (`value_array`): by their disc where its type is exact, else deeply,
   since the words may be none (an element past the length, a payload of
   no variant) or of another member. Pins: the `fusion_review::select_*_at_*`
   fixtures (`select_false_at_a_nullable_element`,
   `select_composite_or_pattern_at_a_slice_element` and their kin).

## What was ruled out

- **A central region planner** (the classic path): it lost the whole
  region when the root did not emit, and duplicated the per-node
  knowledge the nodes already held. Top-down `fuse` with fall-through
  gives strictly finer granularity at no extra vocabulary.
- **Per-op emit tags** as a shape oracle: they would have resurrected
  the second vocabulary the GIR deletion removed — every new op taught
  twice. The shape oracle is the differential value check plus
  `#[native]`, which asserts zero node-walk residue at a source
  location (a no-op under `--no-fusion`, so it works in `run!`
  fixtures and bench programs); the decision is recorded in
  `node_shape.rs`.
- **Emitting under `&mut ExecCtx`:** emission holds the jit lock, and
  interleaving context mutation with an open builder is how a
  half-built function leaks state; the two-phase split keeps a
  discarded function free of consequences.

## The rules in brief

- **Emit contracts** (`design/distributed_jit.md`): effects de-fuse,
  never silently skip; owned select-arm binds drop at every arm exit
  (run `leakcheck` when adding an owned-local class); an owned local's
  words are defined only through `ValueVar::define`, which also writes
  the stack slot its drops read (`abi.rs`); a bottom is a
  production whose STALE bit follows the same trigger fold as a value
  (`nodes::emit_bottom_placeholder` takes the governing disc); a node
  produces, placeholder included, the form its type FREEZES to, which is
  how its readers take it (`BodyCx::node_kind`); a pattern reads a
  value at its arm's predicate's type only where the value is known to
  be of it (`SelectScrut::Composite`'s `exact`), else it tests the
  value's words; kernel
  cache keys carry catch coverage and a resolution fingerprint; a pass
  the fusion gate owns must never change what the typechecker sees.
