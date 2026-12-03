# Design documents

<!-- CR claude for claude: [doc-drift/low] This contract ('records of past arcs are in git
log, not here') is false of design/REVIEW-*.md and design/review-*/: 2,642 tracked files
of closed review rounds, with each round adding more. They swamp greps for rules as
built with superseded findings. Decide: move them under the top-level review/ beside the
kit, delete closed rounds (git keeps them), or name the exception here. Found by
reading; not run. (x-doc-drift-13) -->
<!-- 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q24.3a): delete closed review rounds
older than `review-2026-11-16` from `design/` now (git keeps them), and delete
`review-2026-11-16` once this round is CR-clean. -->
<!-- 2026-12-02 claude: Phase 1 done: deleted closed review rounds older than
`review-2026-11-16` (`design/review-2026-10-{05,12,19,26}/` and
`design/REVIEW-2026-10-*.md`); keeping `design/review-2026-11-16/` and
`design/REVIEW-2026-11-16.md` intact until all remaining CRs land, then removing them
and closing this CR in Phase 2. -->
Design as built. Every document here describes a rule the tree
implements today and why; when a design changes, its document is
rewritten in place. Proposals that were withdrawn and records of past
arcs are in `git log`, not here. Each document opens with `Status:`
(built date or current principle), `Pins:` (the tests and findings that
hold it) and, where it absorbed an older document, `Supersedes:`.

## Firing and delivery

| doc | rule |
|---|---|
| `representable_bottom.md` | bottom is a value with a taint channel; the bottom-scrutinee and consulted-guard rules |
| `dense_delivery.md` | `TagValue` every cycle; the fired×bottom algebra; store and overlay |
| `organic_firing.md` | a node fires iff a consumed input fires; the numbered deltas |
| `bind_driven_bodies.md` | entering a body (an arm, a guard, a slot, an activation) is not an event, and neither is waking one: nothing fires in it but its binds and live captures; constants fire only in a birth |
| `sleep_and_wake.md` | sleep is pause and a wake a resume: what state survives, the views, how a recomputed value reaches the store |
| `activation_state.md` | held state never decides bottomness; state multiplicity = activation multiplicity |
| `async_sleep_outputs.md` | across a sleep a call is aborted and its result survives; an event source pauses and its last event does not survive; state is kept |

## Recursion and collections

| doc | rule |
|---|---|
| `atomic_recursion.md` | evaluation is atomic within a cycle; containment (the interrupt, the budgets) stops the runtime for good |
| `recursive_activations.md` | activations are collection slots; shrink = delete; no depth limit; `trait Collection` |
| `tail_calls_are_calls.md` | the node-walk has no frames: every call is an activation; the JIT's native loop must answer the same; what keeps a loop in the node-walk |
| `kernel_instance_state.md` | per-instance / per-call-site / per-activation kernel words for firing exactness |
| `collection_intrinsics.md` | MapQ/FoldQ as compiler nodes; inline CLIF loops |
| `queue_fn.md` | `queuefn` |

## Fusion and the JIT

| doc | rule |
|---|---|
| `final_jit_architecture.md` | `Expr → node graph → CLIF`; one IR, two evaluators |
| `distributed_jit.md` | `emit_clif`/`fuse` per node; the emit contracts |
| `jit_startup.md` | full compiler startup profiles, early rejection, and block liveness costs |
| `jit_memory.md` | what a runtime's JIT holds and when it lets go: eviction of deleted code at each link; kernels relocated out of mostly-dead generations at cycle start |
| `strict_fusion.md` | fusion is pure computation + fast fns only; what a kernel does not hold |
| `unified_value_abi.md` | the (disc, payload) Value ABI across the JIT boundary |
| `helper_abi_portability.md` | no two-word value crosses the helper seam by value: a pair goes in by pointer and comes back through an out-pointer, so fusion runs on every Cranelift host |

## Types

| doc | rule |
|---|---|
| `tvar_constraints.md` | the type check by bounds: the model, and the rules each with a case line |
| `env_independent_typerefs.md` | `TypeRef` resolution cells; name-compressed instance signatures |
| `type_operation_scaling.md` | memoized DAG walks for every core type operation |
| `type_copy_discipline.md` | principle: justify every deep type copy |
| `nominal_abstract_types.md` | `type T = Abstract<rep>`; nominal identity |
| `abstract_cast.md` | an abstract type crosses data only through its core `Cast` impl; the `Data` and `Concrete` bounds |
| `distinct_composite_forms.md` | tuples, structs, variants and list cells are arrays marked by a kind marker in element 0; what still shares a runtime form |
| `traits.md` | traits v1, the core `Eq`/`Ord`/`Display`, the io traits |
| `list_native.md` | native List: `Type::List`, literals, patterns, the fused ladder |
| `or_patterns.md` | `p1 \| p2` in select arms and element positions |

## Language

| doc | rule |
|---|---|
| `module_system.md` | Rust-2018-style `use`; `self`/`super`/`package` roots |
| `catch.md` | `catch(e) expr` installs a handler; not control flow |
| `place_references.md` | `&a[i]`, `&s.f`, `&t.0`, `&m{k}` as root + path |
| `seq_blocks.md` | `seq`/`seqq`: the pc machine, `until`, `try … with`, the completion rule, the error guards |
| `on_blocks.md` | `on e { .. }`: a block clocked to one event, lowered to strict samples with no machine |
| `fresh_blocks.md` | `fresh e { .. }`: a block that starts over at each fire of an event and runs live between, a call whose instance is built again and born; the warning for an event consumer an arm's entry does not fire |
| `dependency_summaries.md` | per-node read/write summaries after resolution; the seq machine node: every statement a step, a passed step asleep, boundaries per instance; `seqq` captures from summaries |
| `select_coverage.md` | what reaches each arm, exhaustiveness, undecided types at a select, patterns inside a declared variable, `name@` captures |

## Infrastructure

| doc | rule |
|---|---|
| `gui_updates.md` | GUI updates walk the widget trees; accepted scaling and delivery pin |
| `netidx_extraction.md` | the core is network-free; `sys::net` owns netidx |
| `graphix_fuzz.md` | the differential fuzzer: trace oracle, schedules, routes, twins, HDD, typemorph |
| `must_reject.md` | Must-reject mutation from the base's types (rigid consumers, ten families, verdicts); labeled/optional argument generation for every lane |
| `parallel_compile.md` | the compile context and its forks; compile tasks own the cells they create and the check decides every cell; parallel code generation, module checks and statement elaboration; instances by substitution |
| `parallel_eval.md` | forked independent subtrees of a cycle on the evaluation pool, serial-equivalent by branch views merged in order; fork decisions measured per site (`Auto`, the default); `#[parallel]`/`#[serial]`; kernel loops as chunks |
| `walk_pruning.md` | per-boundary scheduling (statements, instance bodies, select arms) by read registrations and cycle stamps; what marks a boundary dirty; atomic vs layered marks under parallel eval; the prune audit and `Pair::Prune` |
| `program_image.md` | the registration and program images as built: cached compilation, block-relocated IDs, the lexical edit log, first-dispatch materialization |
| `architecture.md` | the pipeline, key types, nodes, compile/runtime split, the runtime, the typecheck knot, stack discipline |
| `builtins.md` | how a builtin is written and classified; what an async call site does with its calls |
| `formatter.md` | `graphix fmt`, canonical printing, comments, layout |
| `language_server.md` | roots, lazy checks, the last successful check, queries by target |
| `testing.md` | how `run!` fixtures run; what a landing owes |
| `debugging.md` | what a running program reports and where; scoped tracing and every debug environment variable |
| `debugger.md` | a REPL attached to the running program over a socket, with debugger commands; phase 1 built (`print`, `list`, `watch`, `set`, `why`, the fused box), pause and node-level reasons designed |
| `stdlib_notes.md` | notes on single packages |

