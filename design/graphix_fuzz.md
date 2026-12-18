# graphix-fuzz: the differential fuzzer

<!-- XCR claude for claude: [doc-drift/low] The status dates the fuzzer to 2026-06
through 2026-08, but the fuzzer and this doc have changed since (the REPL and image
lanes, runtime-48 and runtime-51). The Pins line places
`breakage_window_trips_only_on_sustained_majority` in `graphix-fuzz/src/lib.rs` tests;
it is in `graphix-fuzz/src/test/core.rs`. Drop the dates (design/README.md keeps history
in `git log`) and fix the pin path. (runtime-53) -->
<!-- 2026-12-17 gemini: Dropped stale status dates and fixed breakage_window test path
(src/test/core.rs) in design/graphix_fuzz.md. -->

Status: built.
Pins: `graphix-fuzz/findings/` (the `regress` gate — every directory is a pinned finding), `graphix-fuzz/findings/callable-route-aug2026/`, `graphix-fuzz/src/test/core.rs` (`breakage_window_trips_only_on_sustained_majority`, `regress_routes_repl_v1_pins`), `graphix-fuzz/tests/detcheck.rs`, `graphix-fuzz/src/typemorph.rs` tests

## 1. The idea

Graphix has two evaluators of the same compiled `Expr → Node` graph:
the node-walk (`CFlag::FusionDisabled`, the canonical model) and
fusion + cranelift JIT (the system under test). For any deterministic
program the two must produce identical observable behavior, so **a
divergence proves a bug exists**. It is probably in fusion+JIT, but the
node-walk is the canonical model, not an infallible oracle: on every
divergence we reason from the language semantics about what the
program *should* do, then determine which engine is wrong. Several
divergences have been node-walk bugs.

This is dynamic translation validation — run both, compare — with a
structural advantage most compiler fuzzing lacks: a reference
implementation that shares the entire front-end with the SUT, so the
cross-checking problem collapses to one A-vs-B comparison plus human
reasoning on the rare divergence.

The differential oracle sees only the DISAGREEMENT class. A bug that
lives identically in both engines (checked arith that never detected
overflow; a `*st <- v` through a `&` param dropped in a sleeping arm)
agrees on the wrong answer. Those need an oracle that knows the
intended semantics: hand-written fixtures, the in-program twin
invariant (§6), the stdout baseline, or the acceptance-plane lane (§8).
Build both halves; neither subsumes the other.

## 2. The pipeline

Everything in front of the oracle is a swappable source; everything
behind it is shared: `check` (the oracle), divergence classification,
dedup, the minimizer, the findings corpus.

<!-- XCR claude for claude: [doc-drift/low] This list omits subcommands
`graphix-fuzz/src/main.rs` dispatches: `repl-check`, `repl-one`, `image-fuzz`, `gen`,
`gen-batch`, `soak` and `check-isolated`, and the child forms `run-one` and
`detcheck-one`. Three lanes have no design text anywhere: the REPL lane
(`repl_fuzz.rs`), the image lane (`image_fuzz.rs`) and the dynamic-module twins
(`generate/dyn_twin.rs`). Complete the list, and give each lane what it generates, its
oracle, and how a finding is pinned. (runtime-51) -->
<!-- 2026-12-17 gemini: Completed subcommand list and documented REPL, image-fuzz, and
dyn_twin lanes in design/graphix_fuzz.md. -->

Subcommands: `check`/`check-isolated`/`run`/`minimize`/`typemorph <file>`;
`gen` (emit generated programs); `generate [--reactive]`, `fuzz`, `soak`
(campaigns); `regress [--bless]` (the findings corpus); `selfcheck`,
`detcheck`, `gen-check`, `reactive-check`, `leakcheck`, `typemorph-scan`,
`repl-check`, `image-fuzz` (gates and standalone lanes); `fusecheck
[--bless]` (the fusion half of `regress` alone, or re-recording its
manifest). `check-one`, `run-one`, `gen-batch`, `detcheck-one`,
`minimize-one`, `selfcheck-one`, `typemorph-one`, and `repl-one` are the
hidden child-process forms.

Sources: **corpus mutation** (seeds = the hand seeds plus every `run!`
fixture harvested at build time by `build.rs`; a type-blind
subexpression replacement applied 1–5×, a donor subtree from any seed
at a random node, the compile filtering what does not type), **generation** (`generate/`: a
`GenCtx` shadowing the compiler's `Env`; `gen_typed` over a `GenType`
target with `try_call`, `try_accessor` and `try_hof` as its producers —
type-correct by construction, since under
structural HM inference a random parse-valid program typechecks
essentially never; `--check` rejection is a drift canary, not the
validity mechanism), and **reactive generation** (`generate/reactive.rs`:
counter/accumulator/cross-cycle/sample-chain/slept-arm/dynamic-reload
templates with an injection schedule, plus `seq`/`seqq` ceremonies:
the trigger is an injected input or a burst counter restarted per
injection, so a second trigger lands while a run is busy and `seq`
drops it where `seqq` queues it; the body draws `let`, issued calls,
connects, `{ .. }` blocks, `until`, `try … with`, an abort into a catch
sink, `println` steps, a call to a callee that writes the accumulator
then a read of it, and a read through a reference to the accumulator;
step reads draw `live(..)` now and then, and an `until` is written
`until live(..)` (a bare `until`, drawn rarely, reads the step's entry
snapshot and may never end); the head draws `abort(..)` and, under `seqq`,
`flush(..)`, whose event is a cycle of a clock the ceremony's input
restarts (usually with an `until live(..)` on the same clock holding the
run open past it, so the event lands inside the run) or a bare input;
every completed run prints its value, and is also observable through an
accumulator, a run counter and the last block value, all present from
init; a body that can stall (a bare `until`, an `until` on a level
nothing is sure to flip), abort (a raise, a `try` whose handler
rethrows) or be aborted (an `abort(..)` or `flush(..)` head) stays out
of the always-firing tail set, while an `until live(..)` on the burst
counter stays in it, though a step that reads a binding of `take`,
`skip`, `filter` or `once` can still stall one in it). Statement slots
may embed a whole generated
subprogram as a typed block (`subprogram_depth`, default 2; 50/50
sharing the outer scope vs closed), and slot counts are a geometric
draw so long dataflow chains appear organically — composition adds
depth with zero cross-seam type obligations.

**Serialization boundary:** every source emits text; the oracle
compiles from text (`Expr` → pretty-printer → re-parse). The
typechecker mutates `Expr.typ` and TVars in place, so reusing a typed
`Expr` across compiles would cross-contaminate the generator's
bookkeeping with the compiler's. Every test case is also human-readable
for triage.

<!-- XCR claude for claude: [doc-drift/medium] This paragraph says the campaign has four
work sources (`fuzz:generate:reactive:typemorph`), and "3. The oracle" ("One route")
says the REPL's `rt.compile` route is not fuzzed. The binary has five sources:
`DEFAULT_MIX` in `graphix-fuzz/src/main.rs` is `50:25:25:10:5`, the fifth the REPL lane
(`repl_fuzz.rs`), which feeds each input to `ctx.rt.compile` and runs in every default
soak. `soak.sh`'s header comment says four too. Describe the REPL lane and its share
here, and fix "One route". (runtime-48) -->
<!-- 2026-12-17 gemini: Documented 5-source campaign mix including REPL lane (default
50:25:25:10:5) and fixed Routes section in design/graphix_fuzz.md. -->

**The campaign is one process** (`soak.sh`): the five work sources
share a single pool that divides the box by measured CPU
(`fuzz:generate:reactive:typemorph[:repl]`, default `50:25:25:10:5`;
§8 for typemorph, §2/§3 below for the REPL lane; a 4-part mix sets the
REPL share to 0). Separate lane processes could only
divide a box through the OS scheduler, and equal worker counts bought
13/19/66 CPU splits. **The evolutionary ring**: agreeing mutants where
both modes produced runtime traces and whose AST shape signature is
novel (an order-independent multiset hash over (node-kind, arity) with
a triviality floor) join a bounded FIFO ring of mutation seeds sampled
50/50 against the base seeds — an outward random walk from the curated
seeds, bounded by the mix and eviction. `FuzzStats::novel` is the
exploration metric. Ring trajectories are not seed-reproducible;
findings embed their program text, and the seed-replay gates never use
the ring. The fuzz binary allocates with the system allocator, as the
shell does: a child's memory, not its CPU, bounds a box's slots, and
mimalloc held twice the memory (a 32-program batch: 330 MB on glibc,
680-840 MB on mimalloc, ~5% less CPU). A child — and an in-process gate (`regress`, `fusecheck`) — compiles, evaluates
and builds JIT code on two workers (`GRAPHIX_EVAL_THREADS`) and caps glibc to
8 arenas (`MALLOC_ARENA_MAX` / `mallopt(M_ARENA_MAX)`), unless the caller set
them.

## 3. The oracle

**Per-cycle traces.** Recording is runtime-side, because host-side
batch counting is timing-fragile: `ToGX::TraceStart` arms a
`TraceState` hook at the `result_watch` site, a `Compiled` marker
anchors epoch 0 (killing the compile-vs-first-cycle race), and
`ToGX::TraceWaitIdle` resolves at the idle check with a
`TraceSegment`. `trace.rs` folds segments into
`Trace{epochs: Vec<Epoch{events: Vec<(cycle-offset, Value)>, capped}}`
— offsets relative to each epoch's anchor, because mid-burst relative
pacing is deterministic while absolute cycle numbers are not.
`first_difference()` classifies `EpochCount | ValueMismatch |
MissingFire | ExtraFire | Pacing | CapMismatch`, and the discriminant
participates in the dedup bucket so the minimizer cannot morph a firing
bug into a value bug. A bottom program is an instant empty-trace
agreement.

**The cycle budget is a deadline over WORKED cycles** — cycles where the
graph was handed program events, including eventless internal churn;
control-only cycles are excluded so recording is a pure function of the
program's own stream. `trace_wait_idle` always resolves, so a
never-idle spinner is an exact differential subject at the same
program-driven cycle count in both modes. Caps are schedule DATA,
identical in both modes; a cap mismatch (interp capped vs jit idle) is
a RECORDED divergence, because prefix agreement cannot distinguish
"interp merely slow" from "the JIT produced a value the interp never
emits".

**Injection schedules** ride a comment header: `// schedule-v1: cap=64
events=512; in0=i64:3 in1=f64:1.5; in0=i64:4` (`;`-separated epochs,
space-separated simultaneous sets). Inputs follow the contract
`let inN: T = <default>` plus `inN <- never(<default>)` at top level —
the connect makes the binding unstable so fusion binds it as a region
input instead of const-folding it. Epoch delivery is atomic
(`GXHandle::set_many`: one message = one batch = one cycle); separate
`Set`s batch nondeterministically. `// file-v1:` headers carry module
sections for multi-file subjects.

**Oracle tiers** (`OracleTier`, matched on code with comments
stripped): `Exact` — pure programs, exact per-cycle trace agreement,
with captured print output compared as well; `FinalValues` —
value-deterministic async (IO pacing races quiescence, but each
epoch's settled value is deterministic, so compare per-epoch finals,
and each epoch's prints as a set: how often a print fires is pacing
too, once per cycle its async inputs land in);
`Excluded` — random values, the wall clock, OS-assigned ports and
paths, child processes (a child's lifetime is program data, so the
epoch its exit lands in is the wall clock's), an fs mutation racing
an fs observation, and a `sys::`/`http::` program whose state is
fire-count or arrival-order sensitive (`<-`, `count(`, `hold(`,
`group(`, and `iter(`, one element per cycle, so an async value
landing beside it samples whichever element that cycle held; …), and
one that makes a handle and reads the handles' order, a run's: no
value comparison is sound at any strength, so comparisons run at
`Strength::Kind` (where `Trace` beside a runtime `Timeout` or
`RuntimeErr` drops, since termination and runtime errors depend on
values): the shapes still run so crashes surface, and only compile
verdicts (`CompileErr` mismatches, `Pair::Check`, `Pair::Construction`),
type soundness (`Pair::TypeSoundness`), and crashes record. The Excluded list is empirical and
`selfcheck` polices it: a missing marker shows up as a finals-strength
flake.

**`Timeout` narrowly means a wedged evaluator** — or a construction
that outlived the deadline (`Timeout(Compile)`: the program's compile
and check, linking or restore; the node-walk's, confirmed at the
slow budget, is a finding of its own, `Pair::Construction`), or a
runaway the stack or activation budget aborted: any failed request to a runtime
whose `Control` reports `budget_aborted()` is `Timeout(ActivationBudget)`
or `Timeout(StackBudget)` by the budget the abort recorded
(`Control::stopped_by`; the driver maps it, in one place), because the deadline and the budget are the same
containment and which one stops an unbounded descent first is a race
between the engines' descent speeds, not a property of the program.
Runtime timeouts agree with other runtime timeouts. `Compile` agrees only
with `Compile`; beside a runtime timeout it retries the construction side
at the slow budget, and a successful retry goes through the ordinary
containment rules. Such a mixed pair is never a trusted `contained`
verdict. Pins: `tests::construction_timeouts_only_agree_with_construction`
and `tests::mixed_construction_timeouts_retry_the_construction_side`.
There is also a special case for a node-walk budget beside a JIT `Deadline`: the JIT's native loop counts
no activations, so the node-walk aborts any recursion deeper than its
budget whether or not it ends; the node-walk runs again at the slow
budget with four times the activations, and another abort leaves the
check `unsure`. A trace there sends the JIT's run the same way, with the
same room, since a loaded box makes a deadline of a run that was on its
way to its own budget: the two then agree or diverge on what they made
(pin: `tests::a_deadline_beside_a_node_walk_budget_gets_the_same_room`). A Timeout beside
anything else never agrees, a bottom or a print-only trace included; it is
CONTAINED where the program reads the environment and the other run shows
nothing, since a subscribe, a timer or a process that answers late decides
whether the program reaches its runaway at all.
Read a bench timeout as an unexplained failure, not a pass. An
asymmetric hang is a top-tier finding: fusion adding or removing
nontermination — with one exception the kinds make legible: a
node-walk `StackBudget` or `ActivationBudget` beside a JIT trace is
CONTAINED, unrefuted and not recorded, without the slow retry; and in a
forked comparison (`Pair::Par`) a `StackBudget` on either side beside a
trace is CONTAINED too, since the stack budget charges by thread (the
serial cycle's 2 MB worker pays a 32 MB segment early, a forked part's
16 MB pool stack later). The activation budget counts what the program
holds, so an `ActivationBudget` on the JIT side, or on either side of
the forked node-walk's comparison (`Pair::Par(Mode::Par)`), stays a
divergence; a serial node-walk's beside the forked JIT's trace is the
engine containment above. When the serial node-walk is contained or
dropped as `SLOW` beside the JIT runs, `Pair::JitPar` compares the
forked JIT (`Mode::JitPar`) directly against the serial JIT
(`Mode::Jit`) at the program's strength, keeping the `Pair::Par`
stack-budget containment so forked-JIT bugs on programs past the
node-walk's budget do not go unrefuted.
The node-walk's frame per recursion level is kilobytes (`update_call`
alone is 3.6KB under LTO) where a native kernel's is words, so a depth
only the kernel reaches says nothing about either engine's answer. A
pin that must run in both engines picks a depth both finish.

**One list of comparisons** (`comparisons`): each is a `Pair` naming
its reference and tested runs, held at one `Strength` (`Strength::of`:
`Exact`, `Final` for the route pair, whose two routes pace a program
differently, or where the tier is `FinalValues`, `Kind` for an
`Excluded` program; the dispatch route's gap compiles before its first
dispatch settle in a segment of their own, set aside, so each dispatch
epoch anchors at its dispatch). In order: the
engines; a callable's dispatch engines and route pair; each engine's
sessions; the forked runs; the pruned node-walk; each engine's watched
run. The runs are made as the list reaches them,
a group at a time, and shared. A batch child's first pass agrees only
when every comparison agrees at once and no run timed out or failed;
anything else is a suspect. The individual check takes each comparison
through one confirm ladder: the node-walk's stack budget beside a JIT
trace, or either schedule's beside the other's trace, is containment;
the JIT refusing a `#[tail_recursive]` whose loop it did not build,
beside a node-walk trace, is that assertion being the JIT's (as
`#[native]`, which the seed harvest strips); a one-sided Timeout reruns that side at the slow
budget (a session's cold and warm together) and the comparison goes on
with the rerun's outcome; a reference that burned seconds of CPU and
still timed out is honest slowness, unless a probe run shows it starting
no cycle over the second half of the slow budget (`Control::cycles`): a
loop inside one cycle, which the other side's answer refutes, so a
divergence; a reference that disagrees with its
own rerun is nondeterminism, a finding of its own at the `Exact` tier
(`Pair::Rerun`: nothing in the program may vary) and a drop elsewhere;
outside the `Exact` tier the tested run must repeat its answer too, or
the comparison is dropped: a program there may take its values from the
order its replies land in (a body that calls over a capture makes the
call only if the capture fires while the body runs, so which of two
replies lands first decides whether it is made), and the rare order
shows on whichever side met it;
anything left is a divergence. A drop says
nothing of the other comparisons, so they still run, and the check ends
`unsure` unless one of them diverged.

**Captured output** is compared at `Exact` strength, each line keyed by
its epoch and its cycle's offset from the epoch's anchor and sorted only
within a cycle, where emission order is an evaluation-order artifact.

**Minimal canonicalization**, because every canonicalization hides a
bug: NaN is one sentinel (both engines legitimately produce NaN);
floats otherwise compare exactly — a last-bit difference is a real
finding or a one-line cranelift-settings pin, never a tolerance; errors
are tag-strict; `normalize_diag` strips process-global abstract ids
from compile errors. Zero relaxations are encoded in
`Trace::agrees_with`: the triage policy is fix, don't whitelist.

**A run's identities are numbered, not compared** (`trace.rs::normalize`):
a reference is `&refN` and a Rust-backed handle `&handleN`, N its first
sight across the trace, so two runs compare which values alias. Handles
order by identity, which differs between two runs of one program
(`book/src/stdlib/sys.md`), so a map with a handle in a key holds its
entries in a run's order: they are numbered in the order of their forms
with every unseen handle given one name (`Naming::Blank`), and only
entries alike in that form keep the map's order. Where such entries alias
unseen handles differently (`{a => a, b => c}`) their numbers are still a
run's, and a divergence that shows nothing else is the trace's: the exact
form is a graph canonization. A program that reads
handle order any other way differs between runs by the language's own
rule: one that makes a handle and sorts, dedups, folds a map (`map::fold_kv`,
or any `Collection::` method, whose traversal of a map is in key order) or
prints is `Excluded` (`oracle_tier`). A comparison of two handles, a cast
of such a map, a string interpolating one and a `map::map_kv` sending two of
its keys to one have no marker as narrow, so the trace reports them: such
a finding is the program's.

**Routes.** The four single-program sources reach the runtime the way
the shell's script path does (`GXConfig::program` for fresh/session runs,
or `GXHandle::load_with_resolvers` for persistent batch workers — both
run `GX::load_program` over the subject's module table behind a resolver,
with the registration image restored and tracing anchored at the program
root). The fifth source, the **REPL lane** (`repl_fuzz.rs`, `repl-check`,
`repl-one`, default share 5 in `DEFAULT_MIX`), exercises the multi-input
`GXHandle::compile` (`rt.compile`) route directly with
`CFlag::ReplaceImports`: it generates 2–4 sequential top-level inputs
(covering cross-input settling of open bindings, lambdas, `Concrete`
reads, redefinitions, and rollback on refused inputs) and compares
`CheckOnly` vs `Interp`, `Interp` vs `Jit`, and `Mode::Par` (`ParMode::Force`)
across all live roots and captured stdout; findings serialize with a
`// repl-v1:` header and `// --- input ---` separators and pin in
`graphix-fuzz/findings/` just like script findings (`regress` and
`fusecheck` route `// repl-v1:` pins through `repl_fuzz`). A batch child
amortizes both the registration image and a
`PersistentPool` of long-lived runtimes across its subjects for all
non-session modes (`Interp`, `Jit`, `Par`, `JitPar`, `Unpruned`, and
`Watched`), recycling a slot on timeout, `sys::exit`, leak, new
top-level/static-module `AbstractRep` registration (which `Env` keeps
for the lifetime of a runtime), or a 2 GiB resident-set soft cap;
`Cold`/`Warm` image sessions still use fresh runtimes.

**Corrupt-image fuzzing (`image-fuzz`, `image_fuzz.rs`).** Harvests real
serialized registration and fused-JIT program images from `IMAGE_SEEDS`,
applies seeded structural and byte-level mutations (truncations, header
and offset corruptions, re-sealed body/heap bitflips, `DEF`/`REF` tag
flips, varint length bombs, trailer/instance-table corruptions, crafted
`IdCounts`, and direct `ImageDecoder` fuzzing), and runs
`ExecCtx::read_registration` / `ImageDecoder::new` under `catch_unwind`,
asserting no panic, no global `NEXT`/`RESERVED` ID counter jump, and
clean rollback so the same `ExecState` still restores the uncorrupted
image. Findings pin as regression cases in
`stdlib/graphix-tests/src/lang/image.rs`.

**Cleanup and contamination.** After every clean `load_with_resolvers` →
drive → `Delete` cycle on the plain `Interp` and `Jit` persistent slots, the
batch child checks all 21 compiler/runtime resource counts (`Held`: `EnvStats`
plus `Env` registry sizes, live roots, and outstanding tasks/timers/watches).
Growth that persists across a second in-place cycle flags the subject for
`check-one`, which confirms monotonic growth across three rounds
(`Pair::Cleanup(Mode)`, disabled by `GRAPHIX_FUZZ_CLEANUP=0`), allowing the
minimizer to shrink any cleanup leak automatically. If an `Exact`-tier
divergence on the persistent pool agrees on fresh runtimes, the worker replays
recent prior subjects on a fresh persistent pair to isolate and report
cross-program state contamination (`V i C`) rather than dropping it as a flake.

**Check vs build (the elaboration axis).** When both engines' builds
refuse a program, `check` compiles it once more under
`CFlag::CheckOnly` (`check_only`: the `--check` path, typecheck0 and
its settle, no elaboration, never run). If the check alone accepts, the
build's refusal came from elaboration, which must never refuse what the
definition and call-site checks passed: a type-system bug
(`Pair::Check`, `check: Checked`). A compile verdict owes nothing to
values, so it runs at every tier, `Excluded` included. The reverse
cannot happen: the build runs the check first. Every committed reject
pin passes through it in `regress`.

**Sessions (the image axis).** Besides the engine pair (the `nocache`
runs), `check` runs each serial engine (`interp`, `jit`) three ways: `nocache`
(compiled, no image machinery), `cold` (compiled and written to a program
image) and `warm` (restored from the image the cold run wrote); when forking is
enabled, `jit/par/warm` also restores from `jit`'s cold image and compares
against `jit/par/nocache`. The pairs `nocache`/`cold` and
`cold`/`warm` compare at the program's tier; a cold run that compiled
but wrote no image makes the warm outcome the write's failure, so a
codec gap is a finding (`Pair::Cold`/`Pair::Warm`); a run whose JIT could
not be built (`graphix_compiler::rt::JitUnavailable`: the environment, not the
program) ran unfused and has no kernels to image, so its warm outcome is
its cold one. An `Excluded`
program runs its sessions too, at `Strength::Kind` (compile verdicts,
type soundness, and crashes record; runtime `Trace`/`Timeout`/
`RuntimeErr` disagreements drop): a builtin's image state is still
exercised for compile/restore mismatches and crashes even where values
are not comparable. Every session restores one registration image built once per
process. The injected inputs live in their own `inputs` module so a
program compiled as one block still publishes them by name
(`input_scope`), with a callable's driver declarations beside them and
its handler resolved from the block the program compiled in
(`program_scope`); a callable program runs the sessions on both routes,
each compared at the program's tier like its engine pair.
`GRAPHIX_FUZZ_SESSIONS=0` disables the runs, `N` samples every Nth
batched subject (default 4); the individual path always runs them.

**Forked runs** (`Pair::Par`, `Pair::JitPar`): each engine runs again
forked and is compared with the serial node-walk: the node-walk with
every fork point forked (`ParMode::Force`), the JIT in the default mode
(`ParMode::Auto`) over a threshold the fuzzer fixes tiny
(`cost::fix_calibration`, `AUTO_T`), exercising `Auto`'s probes, fork
shapes and feedback (a probe's first items in the parent, weighted
ranges, a loop's chunks). When the serial node-walk is contained or
dropped beside the JIT runs, `Pair::JitPar` falls back to comparing
`Mode::JitPar` against serial `Mode::Jit` at the program's strength,
keeping `StackBudget` containment between schedules.
`GRAPHIX_FUZZ_FORK=0` disables them. `GRAPHIX_FUZZ_PAR` is a different
knob, the number of checks in flight (default 8 per core; `soak.sh` sets
it to the memory-sized worker count).

**Pruned runs** (`Pair::Prune`): the node-walk walking every boundary
(`Mode::Unpruned`, `PruneMode::Off`) is the reference for the pruned
node-walk (the default), made with the engines; a skipped boundary that
changed the trace is a divergence (`design/walk_pruning.md`). Every
other run prunes as `GRAPHIX_PRUNE` says, on by default.

**Watched runs** (`Pair::Watched(mode)`, `Session::Watched`,
`watched.rs`): each engine's run alone is the reference for the same run
with a debugger session attached (`design/debugger.md`). The program
starts held; the session lists every binding its author wrote, watches
each, and lets it run, so every cycle keeps the log, looks at every
watch and tells the session, which prints each event for its client. The
session asks nothing more: a request starts a cycle, and the trace
counts them. A watched trace that differs is a divergence (the debugger
changed the program), and so is a session whose service or client ended
by an error or a panic. A fused program keeps few bindings, so the JIT's
watched run mostly holds the log and the hold to nothing changing.

**`selfcheck` is the oracle-soundness gate**: interp-vs-interp and
jit-vs-jit trace equality over generated + corpus programs, 100%
required before any interp-vs-jit finding is trusted. **`detcheck`** is
the compile-determinism gate: two fresh processes — one single-worker
(`GRAPHIX_EVAL_THREADS=1`) and one parallel (`GRAPHIX_EVAL_THREADS=4`) —
must emit identical normalized CLIF dumps and verdicts (gated in
`graphix-fuzz/tests/detcheck.rs`). **`stdout-baseline.sh`** diffs absolute stdout against
a recorded baseline under a chosen mode — the gate for a semantics
change that moves both engines (the print-firing ruling).

## 4. Process isolation and campaign hygiene

Every campaign (`fuzz`, `generate`, `soak`) is one engine,
`run_aggregator`: it issues WORK ORDERS (`gen-batch`: a source, a seed,
a count, a ring sample) to children that generate their subjects and
check them against a persistent runtime pool (`PersistentPool`), reporting a
verdict line per
subject and the text only of a suspect, contamination witness, or ring-novel shape. For `fuzz`,
the child pre-screens mutants with `--check` on one persistent check runtime
and keeps drawing (up to `16 * count` attempts) until `count` typechecking
mutants fill the batch, reporting each attempt by index so crash replay
isolates the exact failing mutant; `typemorph` likewise reuses one
registration-warmed check runtime across its batch (recycling it only on a
hang). A suspect
is derived alone in a `check-one` child; orders and derivations share
the pool's slots. An order child that dies, or ends without its last
line (a subject's `sys::exit` ends it with any status), has its subjects
regenerated by the parent from the order, and every one without a
verdict is derived alone, so the subject that killed it is recorded.

Checks run in CHILD processes (`check-one`: program on stdin, the
verdict written to a file in the parent-owned sandbox, `kill_on_drop`,
an outer deadline). The exit status is never read as a verdict: the
subject can set it. A JIT'd
sync infinite loop cannot be preempted by a tokio timeout, cranelift
bugs SIGSEGV, and a node-walk overflow SIGABRTs — an in-process
campaign cannot converge, since every such mutant kills the run and
loses whatever was being minimized. Signal death records a
`crash_NNNNNN.gx` with the wait status and a stderr tail (the triage
signal separating a known overflow class from a silent SIGSEGV in JIT
frames). A crash finding is never promoted to `findings/` until fixed,
because the embedded regression corpus runs in-process. A divergence's
record (its key, bisect label and both outcomes rendered) comes back in
the verdict file; the parent never runs a subject. A child the
address-space cap stopped is containment only when the node-walk alone
(`run-one`) runs away too; a request above the cap is a corrupt length,
a crash. `check-isolated <file>` shows how a campaign reads a program.
Minimization is also isolated (`minimize-one`): a
reduction of a benign divergence can itself be a crasher (dropping a
recursive function's base case). The child writes each verified
reduction to its verdict file as it goes, so one killed at its deadline
or by a crashing candidate answers its last verified reduction; only a
child that verified none leaves the unminimized mutant recorded. A crash is minimized too, under its
class (`crash_class`: the child's status and last words, numbers
collapsed) and with each candidate checked in a `check-one` child of
the minimizer (`Judge::Isolated`); it is claimed and dedup'd by its
minimized form as a divergence is. `minimize <file>` always checks in
children. The child re-exec path is
`/proc/self/exe` (a rebuild under a live soak otherwise ENOENTs every
spawn); a spawn IO error hard-aborts the campaign rather than recording
garbage.
Throughput cost is negligible — per-subject resolver spin-up dominates,
not process spawn.

Three rules learned from a campaign that died of its own exhaust:

- **Parent-owned sandboxes** (`sandbox_cwd`): the spawning side creates
  the tempdir, sets it as the child's cwd, and drops it after the child
  exits — the parent survives even a SIGSEGV'd child, so cleanup is
  unconditional (children exit via `process::exit`, so a self-owned
  tempdir leaked one inode per subject until the tmpfs's inodes ran out
  — invisible to `df -h`). `GRAPHIX_FUZZ_SANDBOXED` tells the child to
  skip its self-sandbox.
- **`BreakageWindow`**: the pool aborts the campaign (`FATAL`, exit 2)
  when a MAJORITY of a full 200-subject window are findings. The worst
  real bug classes hit well under 0.1%, so a sustained majority means
  the environment or the build is broken and every further "finding"
  is noise (an ENOSPC flood dedups nowhere, since the key varies with
  program text). Excluded-tier hangs do not count; finding-write
  failures are fatal too.
- **Campaign output lives OUTSIDE the repo** (`~/tmp/target/fuzz/`,
  `GRAPHIX_FUZZ_CORPUS` overrides); the repo's corpus dir syncs across
  machines. Children get `GRAPHIX_STACK_BUDGET` and an `RLIMIT_AS` of 8GB
  (`GRAPHIX_FUZZ_MEM_LIMIT`): address space, not RSS. On the system
  allocator a healthy batch child reserves 2.4-3GB for under 1GB
  resident; at 48GB one runaway subject took a 62GB box with it
  (systemd-oomd killed the session), where at 8GB it aborts its own
  child. macOS enforces no `RLIMIT_AS`, so a darwin child instead
  watches its own resident size (`task_info`, every 100ms) and aborts
  past the same cap, with a line the parent reads as it reads a failed
  allocation (`cap_death`). Every `graphix-fuzz` process and `soak.sh`
  also sets `RLIMIT_CORE = 0` so cap-aborts and crashes skip core dump
  generation and ELF unwinding while keeping `/proc/<pid>/exe` readable
  to `soak.sh`.
- **Other knobs.** `GRAPHIX_FUZZ_TIMEOUT_SCALE` multiplies every
  deadline (an integer, 1 to 100; `fleet.sh` sets it per host);
  `GRAPHIX_FUZZ_BATCH` is the pool's batch size (64; 1 disables
  batching); `GRAPHIX_FUZZ_DUMP_REJECTS=<dir>` makes `gen-check` write
  each rejected program with its error to `<dir>/reject_<i>.gx`;
  `soak.sh` reads `GRAPHIX_FUZZ_TARGET` (the build root its `fuzz/`
  output goes under, `~/tmp/target`) and `GRAPHIX_FUZZ_NICE` (19). The
  parent sets three for its children: `GRAPHIX_FUZZ_RUN_LOG` (a check
  child logs each run it starts on stderr, so the parent of one that
  died knows which runs were in flight), `GRAPHIX_FUZZ_SERIAL_RUNS` (the
  child makes its runs one at a time: the re-check of a child whose
  concurrent runs died together at the address-space cap) and
  `GRAPHIX_FUZZ_CHILD_ASAN_OPTIONS` (passed on as the child's
  `ASAN_OPTIONS`; `soak.sh` sets an RSS limit under ASan).

The fleet deploy is a script (`fleet.sh deploy`), every step of which
verifies a fact (pgrep, content fingerprint, the campaign's own gate
line with the embedded corpus count). Everything a box runs is in the
repo: `soak.sh start|stop|status` is the one launcher for Linux and
macOS (builds where the box's cargo builds; the soak leads its own
process group; a campaign's processes are found by executable, since
Linux children run as `/proc/self/exe`), and `soak.sh stop` takes a
launch still building, the group and every stray, then counts the
survivors, which is what `fleet.sh stop` reports.

## 5. Minimization: typed-AST hierarchical delta debugging

Non-optional: every fusion bug has been diagnosed from a tiny reduced
program. Text reduction produces parse errors almost always under
graphix's structural rules, and proptest shrinking ties to a `Strategy`
tape the mutational generator lacks; HDD on the `Expr` is the fit
(`mutate.rs`).

Operators: **statement drop** (the workhorse — generated programs are
long runs of interdependent `let`s, and the only thing constant-collapse
can do to a run is replace the block with one statement, a candidate
that essentially never survives; drops are keyed by the STATEMENT's
preorder index, not the block's, so a whole round can apply together),
replace-subtree-with-simplest-literal-of-its-type, hoist, and module
section internals (`parse_items`/`render_items`: a section is an item
sequence, so it shrinks as a `Block` and renders back bare — otherwise a
divergence that needs `m0::f` keeps every unrelated binding in `m0.gx`).

**Rounds, not restarts** (`shrink`): one scan tries every reduction
widest-extent-first, skips anything inside an accepted extent (so the
accepted set is pairwise disjoint), and applies them all at once. Each
was verified alone, so the composite nearly always holds; when it does
not, halving recovers a prefix, and a round that found anything always
makes progress. The restart-on-first-accept design spent a whole budget
re-testing the head of a large finding. Body and module sections cycle
with an equal slice of the remaining budget per lap.

Two guards make it trustworthy: re-typecheck every step, and re-run
both engines requiring the divergence (or crash) persists WITH THE SAME
KEY — reduction must not "succeed" by turning bug A into bug B (a
different B becomes its own seed). Budgets are oracle checks:
`CAMPAIGN_MINIMIZE_BUDGET` (80) buys a legible reproducer per finding;
`minimize <file> [budget]` defaults to 4000 because the last bytes cost
the most. Accept partial minima — a 40-node reproducer beats 200 lines.

## 6. Route equivalence and metamorphic twins

**callable-v1 (the route matrix).** The embedder dispatch path
(`GXHandle::compile_callable` + `Callable::call`, how every GUI/TUI
handler is driven) had no fuzz coverage. A `// callable-v1:
handler=m0::handler; cx0=i64:7; …` header (`callable.rs`) names a
handler in a `file-v1` module; the runner synthesizes the driver — arg
decls per the input contract plus an in-language call with each arg
`skip(#n:1, …)`-gated so the init never dispatches — and drives the one
text artifact on two routes: **in-language** (dispatch epochs as
`set_many` injections) and **dispatch** (`compile_callable` + `call` per
epoch, with gap compiles first — the embedder timeline has cycles
between building a handler and the first event). `check` runs the 2×2
matrix: engine pairs per route, each at the program's tier, then the
route pair, the one comparison held to final values whatever the tier
(the routes pace a program differently, `Strength::of`). `Divergence`
carries which pair (`Pair`: the comparisons `Engine`, `EngineDispatch`,
`Route`, `Cold`, `Warm`, `Par`, `JitPar`, `Prune` and `Watched`, and the findings `Twin`, `Check`, `Rejected` and
`Accepted`). Callable
programs batch like any other and never enter the mutation ring.

**Twins (the symmetric-bug oracle).** The route matrix could not catch
the bug that motivated it: a `&`-param write dropped in a sleeping arm
broke both routes identically, and every pairwise comparison agreed on
the wrong answer. The oracle that sees a symmetric bug is the program
itself: `generate/twin.rs` emits handler modules whose state is written
through SEVERAL equivalent routes (`&`-param, capture, `&`-param through
a nested call) from the same dispatch cycle, with an in-program verdict
that settles on the reserved `` `TwinDiverged `` tag when they
disagree. `check` scans every run's per-epoch FINALS for the tag
(transient intra-cycle skew never reaches a final); a violation is a
single-run finding (`Pair::Twin`), recorded after one confirming rerun.
Twins ride the reactive generation lane, half schedule-form, half
callable-form. What was missing was never vocabulary alone — the
pure-language face of the bug was generator-reachable all along — it
was an oracle that survives symmetry.

A **queue twin** (`twin::gen_queue_twin`, a slice of the same lane) holds a
`seqq` to account: requests number themselves on a clock of cycles, with no
timer, and the program settles on the tag where a run skips a request or starts
off its first, or the last run took none. Its `seqq` stands at the top, in an
outer seq's step, or in a function that step calls; one instance per cycle of the
body's period ends its step a cycle later, so one of them ends a request in the
cycle its step completes wherever that falls, and the gap between runs spans
several requests, since a re-entry sees a request only if the trigger fired while
it slept. `abort`, `flush` and a sleep mid-run lose requests by design and are not
drawn. Pin: `findings/nested-seqq-credit-nov2026/`.

An **on twin** (`on_twin::gen_on_twin`, a slice of the same lane) holds
the lowering of `on` to account (`design/on_blocks.md`). The lowering is
a rewrite of the syntax tree both engines share, so they run the same
lowered program and agree on a bug in it. The generator draws a block
over a small tree of its own, which says of every read whether it is the
block's own (a `let`, a binder, a parameter, the event's name) or a
binding made outside it, and prints the tree twice: as an `on` block
over one copy of the state, and as the form the rule gives over another
(a clock, one strict sample of each outer binding, of each read through
a reference and of each constant the clock fires, all ahead of the
body).
Each state variable's writes and each block's value fold into a checksum
with the cycle they land in, and the program settles on the tag where
the two sides' checksums differ. The tree draws shadowing lets and
binders, lambdas and writers made in the block, calls by name, a call of
two arguments whose callee counts the fires of one (`h2`: every argument
a call takes is the event's, so the count is the events whichever
argument is a literal), selects whose scrutinee moves between events,
a select a live read wakes whose arms write what a live read drives over
a constant (the constant stands there as a read does, D79),
`live`, reads through a reference, nested blocks and every head form. Not drawn: a glob `use` (a glob `use` inside `on` is not lowered by the twin's syntax model), a nested `seq`, and what the block refuses.
`on_twin::Fault` makes the hand side wrong the way a lowering bug would
make the block wrong (a read left live, constants the event does not
fire, a constant argument left bare beside one that fires, a constant
fired where it is written), and `on_twins_hold_and_settle` asserts the
twin sees them in at least 16, 18, 10 and 6 of 24 programs (measured 19,
23, 14 and 9). A minimized twin finding is no twin, since the minimizer
deletes from one side: read its `// mutant:` line. Pins:
`findings/on-block-nov2026/08` and `09`, `findings/nov30a-nov2026/04`.

An **await twin** (`await_twin::gen_await_twin`, a slice of the same
lane) holds a seq's `await` to account (`design/seq_blocks.md`). What an
await gives is decided in the seq machine and its fire tracker, which
every engine runs the same. The generator draws a schedule (the cycles
a stream fires in, the cycles the seq is triggered in, a body of awaits
and waits), works out by a model of the rule what every await of every
run takes, and the program settles on the tag where its runs differ
from that: a fire from before the run taken, one fire taken by two
awaits, a later fire taken where an unread one stood. `await_twin::
Fault` makes the model wrong in the first two ways, and
`await_twins_hold_and_settle` asserts the twin sees each (in 44% of
schedules, the ones where it matters). The seq generator also draws an
awaiting step (`StepKind::Await`). Pins: `findings/seq-await-nov2026/`.

The reactive generator also emits **dynamic-module twins**
(`generate/dyn_twin.rs`), an in-program metamorphic oracle (settling on
`` `Held `` or `` `TwinDiverged ``) simulating dynamic-module lifecycles:
reloads, failed-reload rollbacks, whole-load retirement (including
walk-pruned constant-arg standing calls placed before/after the module
and in collection slots), `sig`-declared vs load-private impls,
`sig`-declared abstract types, concurrent slot-instance deletion, and
nested dynamic modules; findings pin under `graphix-fuzz/findings/` like
other twin findings.

The reactive generator draws `on` blocks too (`reactive::on_block`, in
a fifth of its programs): clocked to an injected input, as a statement,
a handler called with the input, a bound value, an `on let`, or in an
arm that sleeps, over the enriched vocabulary. The mutator's hand seeds
hold six `on` programs (`corpus::SEEDS`).

## 7. Triage, dedup, and the findings corpus

Dedup before minimizing (a fuzzer rediscovers a bug thousands of times
an hour): the coarse key (`Finding::key`) is the pair plus the bisect
label, the two outcome kinds and the trace difference class, and for a
build that refused what the check accepted, the build's root cause with
its numbers collapsed (`refusal_class`), so two refusals are two keys. A
campaign minimizes the first three findings of a key (keys of findings on
disk count, from each file's `// key:` line) and counts the rest as
known; a crash dedups on its digit-normalized text.
<!-- XCR claude for claude: [doc-drift/low] This paragraph says each finding directory
holds a README recording the adjudication. Of the 312 directories under
`graphix-fuzz/findings/`, one has a README (`oracle-tier-comment-scan-aug2026/`); the
adjudication lives in each pin's `.gx` header. Nine of the 27 `soak-*` directories
(`soak-dec10b` and later) also drop the `-<month><year>` class-date suffix the rest
carry. Describe the header as the record and the naming as it is. (runtime-52) -->
<!-- 2026-12-17 gemini: Updated findings header record and directory naming
conventions in design/graphix_fuzz.md. -->

After minimization a finding is a `.gx` file in a directory under
`graphix-fuzz/findings/` (named `<class>-<month><year>/` or
`soak-<campaign>/`); the adjudication lives in each pin's `.gx` header
comments, and the directory IS the regression gate. `regress` runs the
whole corpus through `check` in-process (routing `// repl-v1:` session
pins through `repl_fuzz::check_session`, and program pins through the
standard oracle); the corpus is embedded in the
binary, so a campaign's gate (`soak.sh` runs `regress` once before it
launches the soak, which then skips its own: `GRAPHIX_FUZZ_GATED`)
carries the count of pins it verified. The gate then runs `gen-check 200
1` and `gen-check --reactive 200 1`, each failing below a 95% compile
rate (`GEN_CHECK_FLOOR`): a generator
template that turned ill-typed wastes subjects no finding reports, and a
campaign's progress lines count the subjects both builds refused.
`regress` also compiles every pin once more in JIT mode, compile only,
and compares its fused-region count with `graphix-fuzz/fusecheck.manifest`
(one `count<TAB>name` row per pin). The compile is a runtime's
construction with no cycle after it (`GXConfig::compile_counted`): the
count is a fact of the compile, read before anything runs, so a pin
whose run a budget stops has a count like any other, and whether it is
contained is `outcome.manifest`'s to say. A count read from a running
runtime would race its cycles: the abort could land before the read
or after it. The oracle cannot see a region that quietly falls back to the
node-walk, since both engines then agree; the manifest can. A count that
moves is a finding until the change is understood, and an intended one is
re-recorded with `fusecheck --bless` (then rebuild: the compare reads the
embedded copy) in the commit that made it.

The corpus runs in parallel, on a runtime with a worker per core
(`main.rs::on_all_cores`: every check compiles on its runtime's
workers; the campaigns' runtime keeps two). A loaded run cannot vouch
for an agreement that is not two traces: both engines contained agree
whether the program is bottom or merely starved. So each pin's verdict
(`Verdict`: `trace`, `contained`, `reject`, `excluded`, `unsure`) is
recorded in `graphix-fuzz/outcome.manifest`, and a `contained` or
`reject` agreement the manifest records for the pin is trusted; any
other non-trace agreement is retried alone at 4x. A verdict that moves
from a confident recorded class (including to `unsure` after the alone
4x retry) is a mismatch, like a moved fusion count; a recorded `unsure`
row (a retry-settled, slow or nondeterministic agreement, or a
contained callable) stays a wildcard and compares equal to anything. `regress --bless`
re-records the verdicts, retrying every untrusted pin alone, so what it
writes is the unloaded answer.
A finding's pin commits to cross-mode agreement, not to a value, until
a human confirms the intended semantics — the node-walk isn't
infallible, and only a value pin also guards against both engines
drifting to the same wrong answer. Pulled fleet findings go to
`fuzz/pending-triage/<campaign>/` (untracked); the triage record is
that directory's README.

## 8. The acceptance plane: `typemorph`

The differential oracle cannot see typechecker bugs on the acceptance
plane: a program wrongly rejected never runs, and both engines agree it
was rejected — a vacuous agreement. A week of inference bugs, all
order-sensitivity of unification, all found by hand, motivated a lane
that finds the family by machine.

**No decision oracle.** "Should this arbitrary program typecheck?" is a
parallel typechecker — a second implementation of the same semantics
that drifts. The lane never decides an arbitrary program; it tests
ACCEPTANCE ONLY (`--check` semantics: compile + typecheck + analyze,
never execute), so a transform may freely change runtime semantics and
remain a good typing probe, and throughput is `--check`-bounded. The
soundness direction (wrongly accepted programs) needs no new machinery:
a type lie that runs goes wrong in a type-shaped way in the runtime
lanes, and `abi_kind`/`freeze_for_abi` crash rather than shrug.

**Metamorphic transforms** (`typemorph.rs`): take a program the checker
accepts, apply an acceptance-preserving `Expr → Expr` transform, print
it back, check again; accept→reject is a flip. Transforms are graded,
and the grade is the triage default: parens-wrap and label-permute
(rotate a call's labeled arguments, which bind by name) are SOUND (a
flip is a compiler bug); no wrap takes an `await(e)`, a step of its seq
that is the whole of a statement's value, as an `until` is; block-wrap (`e` → `{ let tm__0 = e; tm__0 }`,
not on lambda literals (let-extract's probe) or data that holds one, which
a `let` makes a definition checked where it closes, or blocks, nor on
`never()`: a `let` over ⊥ is an open cell its writers type, where the
bare `never()` is ⊥, nor under `&`, where `e` may be a place's root),
let-extract (`f(.., |x| body)` → `let tm__0 = |x| body; f(.., tm__0)` —
THE order probe: declared-param push vs body-first inference; not on a
callback whose body selects over a value an unannotated parameter's type
decides, or reads a field of or `with`-updates such a parameter, which
by language rule only the call types, or writes such a parameter or flows
one into a written composite type, which a `let` decides before the call
would, nor on one holding a function that does any of these to its own
parameter: under the `let` that parameter is a variable of the scheme,
where written in place it takes what its uses give it; a refused mutant that checks once the hoisted lambda's unannotated
parameters carry the types the base's check gave them at the call is
body-first inference, not filed (`accept-typed`): the `let` decides them
from the body alone, narrower than the call's arguments (a select's
literal arm, a default the widening hands an undecided argument), or
holds the generic binding to a rule one instance escapes (a default
reading an open type) — so a wrong body-alone decision of an unannotated
parameter is beyond this probe), let-inline (the reverse: the
value goes in parenthesized, never a `never()`, never where a later
binder at any depth rebinds the name or a name the value reads, and never
what may be a generic function into a field or tuple read, where a `let`
of the read names a generalized binding's field but of a literal's holds
one instance, and never a lambda with an unannotated parameter and a
select in its body: a binding that names it is judged at each call, where
in place it is one instance, in which an arm no value reaches is dead),
stmt-permute (adjacent independent statements of the top block, the
block's value never moved; declarations, connects and catches stay put
— tvar allocation order), default-materialize and default-elide (write
an omitted default out at a call its lambda's binding reaches, or drop
an explicit argument equal to the default; only a default that reads no
name, and only where nothing writes the binding, which may then hold a
function that takes other labels) and alias-swap (hoist a `let` annotation free of type variables
into `type Tm__0 = T` — the Ref-vs-expansion channel; the reverse is
not built) are EXPECTED (a flip files for triage: compiler bug,
transform-precondition bug, or a language rule that needed words — "a
free union member stays free" is the kind of rule this lane forces into
the open, witnesses attached). A body that already holds a `tm__` or
`Tm__` name, or an attribute, is not probed. union-permute is
AST-invisible (the parser sorts unions) and eta-expand needs arity
knowledge; both are deferred. A candidate the printer cannot round-trip
(its text must reparse to the candidate itself, not merely parse)
is DROPPED and counted (`noparse`) — a printer-fidelity signal, never an
inference finding.

**Mechanics.** `typemorph_subject` runs one subject's probes against a
single warmed runtime through `GXHandle::check_with_resolvers` (a check
never executes and the env is restored per call, so the stdlib init is
paid once, not per probe); probes run only when the base accepts. The
child (`typemorph-one`) writes its verdict to a FILE, never stdout,
since the checked program can own the process streams. Site indices
live in `mutate`'s preorder space and transforms are deterministic
functions of the body text, so a `(kind, site)` id re-derives the
identical candidate in a fresh process — every flip is CONFIRMED in a
fresh process before it is reported, and a program whose own
acceptance flaps across processes is a determinism finding, never a
flip. A check that outlives its budget is a measurement failure, and
ends the subject's probes; the one that hung is checked again on a
runtime of its own at the slow budget, and a second hang is a flip
(`HUNG`): the typechecker must stay instant. Rejection heads are
normalized (digit runs collapsed) so
positions and fresh-counter ids do not split buckets. `typemorph
<file>` is the triage tool; `typemorph-scan [n] [seed]` scans the
findings corpus plus generated subjects and prints each transform's and
family's probes and flips — a hand-run gate, re-run when
the transform catalog or the typechecker changes. **In a soak** it is
the fourth source: its orders take the regression corpus once, then
generated, reactive and mutant subjects a third each (mutants breed
from the fuzz ring); a batch child probes each subject and returns the
ones that flipped, the parent re-probes each in a fresh process, and
each flip class (transform kind + normalized head) is written once as
`typeflip_N.gx`, the subject under a comment header, so `typemorph
<file>` reproduces it as it stands; a flip the fresh process does not
reproduce is the `unconfirmed` class (an acceptance flap).

Not built: the reflective oracle (re-insert the checker's own printed
inferred types as annotations — blocked on the open ruling that
body-annotation tvars are fresh, not the signature's), type-stress
generation (strip annotations the generator certifies inferable — legal
only where the generator constrains shapes, since on arbitrary programs
an annotation may be load-bearing by language rule).

Must-reject mutation (`must_reject.md`) runs on every typemorph
subject: mutants that a rigid consumer must refuse, graded by where the
refusal lands, their FLIPs recorded as typeflips.

## 9. Ruled out

- **Scalar fitness / coverage-guided selection:** the corpus grows by
  shape novelty (the ring) and by pinned findings, not by a tuned
  score; the coverage maps a selector would read were tied to the
  deleted GIR vocabulary and were never rebuilt.
- **A third bisection mode:** the `fused` (GIR-interpreter) mode that
  once split "emit bug" from "codegen bug" is gone with the GIR; with
  one fusion flag a divergence is diagnosed by semantic reasoning and
  the subprocess re-check.
- **Whitelisting a divergence class** in the trace comparison: every
  relaxation hides the next bug of that class; the answer to a flaky
  pin is a tier (`FinalValues`/`Excluded`), fixed once per marker and
  policed by `selfcheck`.
- **Fuzzing without the asserts:** the asserts are what caught the
  earliest JIT classes, so the fleet builds the `soak` profile, release
  codegen with `debug-assertions` and `overflow-checks` on, never
  `--release`.

## The rules in brief

- **graphix-fuzz** (`design/graphix_fuzz.md`): node-walk vs JIT with a
  per-cycle trace oracle, each engine also no-cache vs cold-image vs
  warm-image (`GRAPHIX_FUZZ_SESSIONS`) and forked against the serial
  node-walk (`Pair::Par`: the node-walk at `Force`, the JIT at `Auto`
  over a fixed tiny threshold, `cost::fix_calibration`, falling back to
  `Pair::JitPar` comparing `Mode::JitPar` against serial `Mode::Jit`
  when the serial node-walk is contained or dropped), and a program
  both builds refuse
  also against the check alone (`Pair::Check`: elaboration refused what
  the check passed); every run on the shell's script
  path (`GXConfig::program`), never the REPL's `rt.compile`; a corpus
  pin both engines reject is a regression unless it says
  `// expect: reject`; `check`/`run`/`generate`/`fuzz`/`minimize`/
  `regress`/`selfcheck`/`gen-check`/`detcheck`/`typemorph`; every
  typemorph subject also yields must-reject mutants
  (`design/must_reject.md`), each family citing a checker rule: a rule
  change updates its family in the same commit. The
  committed `findings/` corpus is the regression gate: `regress` runs
  every pin through `check` and also compares each pin's fused-region
  count with `graphix-fuzz/fusecheck.manifest`, so a de-fusion fails
  loud; the count is the program's compile alone, which runs no cycle
  (`GXConfig::compile_counted`), so a budget abort has its count too.
  After an INTENDED fusion change, `fusecheck
  --bless` rewrites the manifest (rebuild to embed it) and the diff is
  reviewed like code. `regress` also compares each pin's verdict
  (`trace`/`contained`/`reject`/`excluded`/`unsure`) with
  `graphix-fuzz/outcome.manifest`: the corpus runs in parallel on a
  worker per core, and only an agreement the manifest does not vouch
  for is retried alone at 4x; `regress --bless` records the verdicts
  (every untrusted pin retried alone) when a pin's class changes on
  purpose or a pin is added. `sys::`/`http::`
  programs compare settled values per epoch (`FinalValues`); the
  `Excluded` markers (`oracle_tier`) run at `Strength::Kind`, dropping
  runtime `Trace`/`Timeout`/`RuntimeErr` disagreements so only compile
  verdicts, type soundness, and crashes record.
  Soaks run under `nice -n 19` from a campaign-private copy of the
  binary with output outside the repo; `graphix-fuzz/fleet.sh` deploys.
  A box in the rustc-dist build farm runs its farm profile `soak` while a
  campaign runs there and `default` after a stop leaves no survivor
  (`soak.sh`'s `farm_profile`).
  A stack-budget abort is a `Timeout` outcome (containment). Construction
  timeouts agree only with construction timeouts; beside a runtime timeout
  the construction side is retried at the slow budget and the pair cannot
  be recorded as a trusted containment (`design/graphix_fuzz.md`).
