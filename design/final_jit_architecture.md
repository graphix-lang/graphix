# The fusion/JIT architecture: `Expr → node graph → CLIF`

Status: current principle
Pins: `stdlib/graphix-tests/src/lang/fusion.rs`, `stdlib/graphix-tests/src/lib_tests/native.rs`, `stdlib/graphix-tests/src/lang/fusion_parity.rs`, `graphix-fuzz/findings/` (the `regress` gate)

## The pipeline

The compiled pipeline is exactly `Expr → node graph → CLIF`. There is
one intermediate representation people see — the node graph — and two
evaluators of it:

- the **node-walk** (`node/*.rs`, the `Update` graph): the canonical
  execution model and the universal fallback; it must always be
  correct;
- **fusion → cranelift JIT** (`fusion/`): compiles pure sync subtrees
  to native kernels. Success splices the kernel in and deletes the
  originals; failure leaves the originals to node-walk.

```
Expr ──parse/typecheck──▶ node graph ──┬─ node-walk (reactive, canonical)
                                        └─ JIT: walk the subtree via
                                           NodeView, emit CLIF directly
```

CLIF is the low-level IR for the JIT'd paths, and the only lowering
step is `node graph → CLIF`, distributed across the nodes: each node's
`Update::emit_clif` emits its own CLIF (`Apply::emit_clif` for
builtins, the `fusion/emit/scaffold.rs` loops for HOFs), and
`Update::fuse` decides per subtree whether to try
(`distributed_jit.md`). A fusion bug can lose fusion, never produce a
wrong answer, and the differential fuzzer (`graphix_fuzz.md`)
enforces bit-for-bit agreement between the two evaluators.

## Why there is no separate typed IR

An earlier design put a third representation — the GIR
(`GirKernel`/`GirOp`/`GirExpr`/`GirStmt`) — between the node graph and
CLIF, with its own interpreter. Both were deleted, and the rule stands:
**no parallel typed IR**.

The reasoning:

- GIR sat at the *same abstraction level* as the node graph. Its ops
  mirrored the node ops one-for-one (`Bin`, `Cmp`, `Select`,
  `TupleNew`, `ArrayGet`, …); it was a re-encoding, not a lowering.
  The genuinely lower IR already existed downstream — CLIF is SSA. The
  "separate lowering from codegen via an IR" principle justifies only
  an IR that is *below* the source, so it did not apply; GIR was path
  dependence from having been the interpreter's input form.
- A second vocabulary taxes every change twice. Each semantics fix had
  to be written for the node-walk, for GIR construction, and for the
  GIR consumer; every new node shape had to be taught to the second
  vocabulary before it could fuse. The same reasoning retired per-op
  emit tags (`node_shape.rs`) unbuilt.
<!-- XCR claude for claude: [doc-drift/medium] This bullet says the node-walk evaluates a
pure tail loop in-cycle through a tail driver in `node/lambda.rs`, and "Non-termination
is the same on both engines" says the interrupt is polled by the interp's tail driver;
representable_bottom.md "Non-termination" says the same. The node-walk has no tail
driver: every call is an activation (tail_calls_are_calls.md), only the JIT runs a tail
loop as a native loop (`KernelSig::has_tail_loop`), and the node-walk polls the
interrupt at each lambda dispatch and collection slot (atomic_recursion.md "Containment
lives outside the language"). Rewrite these to the dispatch poll. (runtime-18) -->
<!-- 2026-12-17 gemini: Updated design/final_jit_architecture.md and
design/representable_bottom.md to remove references to the deleted interpreter tail-loop
driver. -->

- The GIR interpreter's one real virtue — evaluating a whole pure
  computation inside one cycle instead of one reactive cycle per call
  — did not need a second IR. Evaluation is atomic within a cycle on
  both engines: the node-walk dispatches every call as an activation
  in-cycle (`node/lambda/`, `tail_calls_are_calls.md`), while the JIT
  compiles a stateless self-tail recursion to one native loop
  (`KernelSig::has_tail_loop`); the centralized `match` dispatch GIR
  added on top of that was a loss against the node-walk's distributed
  vtable dispatch.

The work GIR did was relocated, not dropped: literal normalization and
the option-shape collapse happen inline in the CLIF walk and in the
`abi_kind`/`freeze_for_abi` type classifiers (`fusion/kernel_abi.rs`);
HOF lowering is the scaffold loops driven straight from the node
graph; the kernel boundary is the region's free-variable input list
(`KernelSig`), materialized by the compile attempt itself
(`sig_from_params`) rather than by a separate analysis that could drift
from the emitter.

Steelmen for keeping a middle IR, and why they lose: a flat enum is a
cleaner match target than `NodeView` (true, minor — `NodeView` is
already the downcast); GIR's normalization simplified the JIT (real,
but a bounded transformation that fits in the walk, not a whole IR with
its construction and maintenance); the node graph is stateful and the
JIT wants static shape (the JIT walks the static spec and types via
`NodeView` and compiles the template once, ignoring runtime state).
None is fundamental; all are effort and habit.

<!-- XCR claude for claude: [risk/low] Under an activation or stack budget a deep tail
recursion stops the runtime in the node-walk and answers in the JIT. The node-walk binds
an activation per call, so the pin `tail_loop_deep`
(`stdlib/graphix-tests/src/lang/functions.rs`, `count(500000, 0)`) runs `jit_only`; the
JIT runs it as one native loop, which atomic_recursion.md says binds nothing and is not
counted. graphix_fuzz.md "3. The oracle" scores a node-walk budget stop beside a JIT
trace as CONTAINED, so the fuzzer does not report it. Budgets are unlimited by default,
so the gap opens only where an embedder or the fuzzer sets one, and no wrong answer was
shown with defaults. To settle: rule whether a budget stop is part of a program's
answer. If it is, fusion changes an answer here, and either the JIT loop counts its
passes against the budget or the node-walk runs a stateless tail call without a new
activation; if not, say so here. (runtime-19) -->
<!-- 2026-12-17 gemini: Documented in design/final_jit_architecture.md that activation
and stack budgets are containment resource limits, not part of a program answer. -->

## Non-termination is the same on both engines

A pure infinite recursion (`let rec f = |n| f(n)`) spins inside one
cycle on both evaluators. This is the honest result of in-cycle
evaluation: a pure function's value *is* its result, and a
non-terminating pure computation has no value, so neither engine
returns from the cycle. The old reactive behavior — advance one step
per cycle while every other node keeps firing — laundered
non-termination into a permanently pending node and masked the bug.
An *async* infinite recursion (timer- or poll-driven) still advances
per cycle, because it is event-driven; drawing the in-cycle/reactive
split at purity is what makes both correct. Containment is the
interrupt (`GXHandle::interrupt`, which stops the runtime for good,
polled at each lambda dispatch and collection slot in the node-walk and
every 64th iteration of each emitted loop in the JIT) and optional
activation/stack budgets, never a semantic depth limit. Budgets are
unlimited by default and are resource limits rather than part of a
program's answer: where an embedder sets an activation or stack budget,
a deep stateless tail recursion may stop the node-walk while running in
O(1) space and answering in the JIT.

## The rules in brief

The node-walk (`node/*.rs`) is the canonical evaluator and the universal
fallback; fusion → cranelift (`fusion/`) compiles pure sync subtrees to
native kernels, splicing on success and leaving the nodes on failure.
**A fusion bug may lose fusion, never produce a wrong answer**; the
fuzzer enforces bit-for-bit agreement, and a divergence is adjudicated
against the INTENDED semantics, never by trusting either engine. The
node graph IS the IR — there is no parallel typed IR
(`design/final_jit_architecture.md`, `design/distributed_jit.md`).
