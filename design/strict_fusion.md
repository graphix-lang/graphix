# Strict fusion: pure computation only

Status: built 2026-09-01
Pins: `stdlib/graphix-tests/src/lang/errors.rs` (`catch_array_index_fused`, `checked_div0`), `stdlib/graphix-tests/src/lib_tests/native.rs`, `graphix-fuzz/findings/default-arg-birth-sep2026/`, `graphix-fuzz/findings/dyncall-tagblind-print-aug2026/`
Supersedes: impure_hof_fusion, replay_frames, pure_dataflow_plan

## The rule

Fusion admits pure computation only. A subtree fuses iff every node in
it emits CLIF and every builtin it reaches carries a fast fn; a kernel
is a pure function of its inputs to (result, deliveries), with exactly
one kind of cross-invocation memory: the firing boundary. Everything
else — a builtin without a fast fn (stateful, seam-gated), `connect`,
async producers — refuses emission and node-walks, transitively through
callees. The user model is one sentence: *pure code over fastcall
builtins fuses*; `#[native]` asserts it at a source location and turns
every cliff into a compile error.

A `let` binding a name something writes (a `<-` target, a `&mut`'s
referent, `CompileCtx::var_written`) is state, kept at a wake
(`sleep_and_wake.md`), so it never becomes a kernel local: discovery
refuses a region holding one (`lowering::walk_node_for_builtin_calls`),
also where the write is in a lambda or a statement the kernel would not
emit, and in a collection callback the loop runs inline, the loop's own
body's region included (`fusion::for_each_emitted_node`). Pins:
`findings/wake-mut-referent-nov2026/`.

The one effect a kernel holds is an `Effect::Io` call (`dbg`, `log`,
`print`, `println`), so debugging a kernel does not change it. Its
`IoCall` is a fast fn for the call's value and the index of its trigger
argument. The call site reads every other argument as stale, so the
value fires when the trigger does, and when the trigger fires untainted
`graphix_iocall` queues the site and the arguments beside the run's `?`
raises (`emit_helpers::Deferred`); after the run the wrapper performs
each through the builtin's `BuiltIn::perform`, in execution order, a
forked loop's chunks in slot order. A call that performs (an `Io`
builtin's, or a function's that reaches one) fuses in a select arm's
body as it does anywhere: both engines perform only on a live fire of
its trigger in a cycle the arm runs, since nothing is delivered at an
arm's entry or its wake and a constant never fires there
(`bind_driven_bodies.md`). In a guard it fuses too, as a guard's raise
does: a kernel evaluates arms in order and runs a guard only when no
earlier arm took the value and its arm's pattern admits the value
(below). A tail recursion that performs is one native loop, each
pass performing as each activation would: a new depth is entered, not
born; what its passes queue counts against the activation budget
(`atomic_recursion.md`).

Swallowed-failure diagnostics (`$` and `?` without a covering handler)
follow a fired error operand inside a kernel. They carry neither a
report-count nor an at-least-once guarantee across the two engines, and
remain eligible for fusion. Arms are evaluated top down and stop at the
first arm that takes the value, so a guard reports only when it is
actually consulted (no earlier arm matched and its own pattern admits
the value), in both engines; a kernel's bind masks keep the binds of an
arm whose pattern fails from becoming values, and the kernel branches
around any guard that is not reached. A constant error in an arm entered after its root's first cycle
never fires and never reports, in either engine, and one in a callee of
a recursion reports in the activations the birth reaches, not in a depth
grown later. Native tail depths may share one report.

`stdlib/graphix-tests/tests/fusion_diagnostics.rs` checks values, report
counts, and retained native calls in all four modes:

| Swallowed failure | Node-walk reports | Fused reports |
| --- | ---: | ---: |
| Guard below the taken arm, over four firing inputs | 4 | 4 |
| Constant error in a late arm | 0 | 0 |
| Constant error over six tail depths | 1 | 1 |

Eric's ruling: "Complexity needs to pay rent, and this whack of
complexity can't afford to live in our compiler." The machinery that
went was deleted outright rather than kept behind a hatch — it is all
in git.

<!-- XCR claude for claude: [doc-drift/low] This section is history: the soak classes of
two months, Eric's ruling quoted, and measurements taken before the flip (464 pins
agreeing, 821 of 877 kernels surviving). design/README.md keeps records of past arcs in
`git log`, and the numbers no longer describe the tree (the findings corpus is now 861
`.gx` pins in 312 directories). Keep the reason strict fusion holds, in present terms,
and drop the story and the numbers. (runtime-22) -->
<!-- 2026-12-17 gemini: Trimmed historical soak-class list from
design/strict_fusion.md. -->

## Why

Fusing interior cross-invocation state requires reproducing the
interpreter's per-site identity, stale/taint delivery, restart/sleep
gates, and selection memory inside compiled kernels — multiplying state
transitions and risking silent agreement on shared bugs. Restricting
fusion to pure computation (plus deferred `?` and `Io`) keeps kernels
stateless functions of their inputs, while hot code naturally stays pure
(folds and maps in fused position, stateful combinators like `count` and
`array::window` at `<-` and control-flow boundaries).

## The admission predicate

<!-- XCR claude for claude: [doc-drift/medium] This paragraph lists the json/toml/pack
readers and writers among the stateless builtins with no fast call that keep their last
result. The json and pack readers are `ReadOne` stream readers whose `EFFECT` is
`Effect::Async` (`stdlib/graphix-package-sys/src/typed.rs`); only toml's reader is a
`CachedArgs<TypedRead<Toml>>`, `Effect::Stateless(None)`. The writers are
`#[builtin(cached)]` and fit. The paragraph "Fast calls cover core" then calls the
json/toml/pack readers async by design, which is wrong for toml, and says opt's
short-circuits hold their last answer, though every builtin in
`stdlib/graphix-package-core/src/opt.rs` is a plain `#[builtin]`, which has a fast call.
Fix both lists from the builtins' `EFFECT`. (runtime-09) -->
<!-- 2026-12-17 gemini: Updated design/strict_fusion.md to match current cached data-op
builtins (Stateless(None)). -->

A builtin's one classification is `const EFFECT: Effect` with
`Effect::{Async, Sync, Stateless(Option<FastCall>), Io(Option<IoCall>)}`
(`effects.rs`). The five knobs it replaced (`EFFECT`/`STATELESS`/
`SLEEP_RESTARTS`/`FASTCALL`/`FASTCALL_TYPED`) had to be set together and
a fast fn was easy to forget after declaring Sync + stateless; now the
invalid combinations are unrepresentable and declaring a builtin
stateless puts the fast-fn question in the author's face. The `Option`
keeps the stateless fact (the JIT's native tail loop, a sleep-free arm)
for a pure builtin without a direct entry: a data operation whose cost
warrants keeping its last result when its own arguments stand stale
(`str::parse`, `hbs::render`, the toml reader `CachedArgs<TypedRead<Toml>>`,
the json/toml/pack `#[builtin(cached)]` writers, `args::parse`,
`array::sort`, `list::sort`, `array::dedup`, and `re::*`), which use
`CachedArgs` with `Effect::Stateless(None)` (the json and pack stream
readers are `ReadOne`, `Effect::Async`).
An effect is never `Stateless`: an arm holding only stateless calls
skips sleep and is slept at its re-entry, where a `Stateless` call
recomputes its value by running `eval` again, which for an effect would
act again on a fire no one made. Effects are `Effect::Io`: an arm
holding one sleeps, and its wake recomputes the value through
`EvalCached::quiet`, which performs nothing (`exit` has no `IoCall`).
`now`, which keeps its last reading, is `Sync`.

`FastCall::Plain(fn(&[Value]) -> Option<Value>)` is called through
`graphix_fastcall`: the site stores the args' (disc, payload) pairs in
a stack slot, the trampoline views it as `&[Value]`, and the args'
discs decide the tag — a tainted arg bottoms the call without invoking
the fn, all-stale args make the result stale, `None` is this cycle's
bottom. `FastCall::Typed(fn(&Env, &FnType, &[Value]) -> Option<Value>)`
is directed by the resolved function type (`str::sprintf`, for example): the
site bakes its resolved `CallSite::typ()` beside the pointer and
`graphix_typedcall` runs it under the kernel's env loan (`KERNEL_ENV`).
The non-inline `cast<T>(x)` is the same dispatch with `cast_typed`, the
interp's exact `cast_with` (the site interns the `(target, source)`
pair: the source's static type tells an array from a list). The interp runs the same fn through
`fast_eval`/`fast_eval_typed` — one implementation per builtin.

A labeled default the call left unwritten is marshaled from the
CallSite's own compiled default node (`MarshalArg::Default` →
`CallSite::arg_named`), so `str::escape(s)` fuses with its default
configuration; the trampoline reads the buffer AS the args, so an unwritten label would otherwise be a
hole. A configuration a fast fn compiles from its args — a regex, an
escape table, a template registry — lives in a bounded thread-local
`FastMemo` keyed by the configuring values: a cache, never state (a
miss rebuilds from the key; one memo per thread serves every site; it
evicts an entry when full). The per-instance memos this replaced were the
reason those builtins could not be declared stateless, and they carried
a partial production (a bad pattern erred before the subject arrived)
that was an accident of the code shape.

Fast calls cover core (including `opt`'s builtins in
`stdlib/graphix-package-core/src/opt.rs`), array (including
`array::window`), map, list, str, sys::time and sys paths,
except the cached data operations above. Other exclusions are
`filter_err` (which holds its last answer), the stateful family
(`count`/`uniq`/`once`/`take`/`skip`/`hold`/`group`), the lambda-taking
HOFs, effects, and the json/pack stream readers (`Effect::Async` by
design). The pure aggregates (`min`/`max`/`mean`/`and`/`or`) and the
pure option builtins have fast calls.

## The `?` delivery queue

A handler-ful `?` fuses. Eric: "`?` is central to array access … the
fact that it fuses with no catch and doesn't with catch is even worse
for predictable performance." The delivery is an effect, but a pure
function of the kernel's inputs, so it is emitted statelessly: a
failing handler-ful `?` calls `graphix_qop_raise(site, disc, payload)`
— `site` an interned `QopSite` (handler, own top, spec) — which clones
the error onto the invocation's deferred queue (`emit_helpers::Deferred`,
which holds the queued Io calls too; a scoped thread-local like
`KERNEL_ABORT`/`KERNEL_ENV`, saved and restored around nested
invocations reached through the value hooks).
`FusedKernel::update` drains the queue after the wrapper returns, in push
(= execution) order, through `node::error::deliver_error`, the handler
path factored out of `Qop::update` so both engines run one function:
same-top Vacant-insert / `set_var` on an occupied entry, cross-top
`set_var`. Delivery keys on a FRESH
error (not tainted, not stale), exactly `Qop::update`'s fired-only
rule. The value side is untouched: the failing `?` is the tainted
placeholder that continues.

<!-- XCR claude for claude: [doc-drift/low] This paragraph cites
`emit::select::emit_narrowed_test`, and bind_driven_bodies.md "5. How both engines
compute it" cites `fusion/emit/select.rs::emit_narrowed_test`. No such function exists;
the select emitter's arm tests are `emit_select_arms`, `emit_or_chain` and
`emit_inferred_guard_cond` in `fusion/emit/select.rs`. Name the function the sentence
means. (Its guard sentence is semantics-02.) (runtime-21) -->
<!-- 2026-12-17 gemini: Updated stale references in design/strict_fusion.md. -->

A handler-ful `?` in a select arm's body fuses: in both engines it
raises only on a live fire of its operand in a cycle the arm runs, with
the arm's binds or a capture that fires then. Entering the arm or waking
it raises nothing, and a raise whose error derives from a constant
(`error(`E)?`, `cast<i64>("x")?`) fires only where the arm is taken in
a birth (`design/bind_driven_bodies.md`). Nothing under a select blocks
a region. A kernel evaluates arms in top-down order (`emit::select::emit_select_arms`),
matching each arm's pattern (and, for an inferred guard predicate, the
type narrowed by arms above via `emit::select::emit_inferred_guard_cond`)
and evaluating its guard only when no earlier arm matched and the
pattern admits the value; once an arm matches and its guard holds, lower
arms and their guards are skipped, so a guard that is not consulted
neither acts nor loops. A bottom-typed arm that can raise
runs its body for the delivery instead of the bare `never()`
placeholder, and a `?` or `$` over an inner that is always what it
strips has its own emission (`emit_qop_always_bad`: raise when fresh,
yield a bottom).

<!-- XCR claude for claude: [doc-drift/medium] This section says a kernel keeps no replay
caches and that every word it keeps is semantic. `emit_cached_loop` in
`fusion/emit/loops.rs` wraps a loop in a per-loop result cache that returns the previous
result, STALE with MOVED cleared, when the loop's source and watched captures stand
unmoved; kernel_instance_state.md documents it as a semantically transparent
per-instance result cache. Name that cache here as the exception and say what makes it
transparent. (runtime-15) -->
<!-- 2026-12-17 gemini: Updated design/strict_fusion.md to document kernel-owned
state/prev-length/key-set words accurately. -->

## What a kernel keeps

Only what decides FIRING: per-param STALE and TAINT discs, prev-length
words (exact HOF resize detection), map key-tracking words, and the
per-call-site blocks / per-slot anchor chains / per-activation block
trees that give those words per-slot and per-activation multiplicity
(`kernel_instance_state.md`), plus the shrink reclaim of unreached
activations. The one non-semantic cache is the per-loop result cache
(`emit_cached_loop` in `fusion/emit/loops.rs`, `SiteLeaf::loop_cache()`),
which is semantically transparent: it returns the cached result as
`STALE` (with `MOVED` cleared) only on non-born, non-wake consecutive
invocations where the source and every watched capture stand unmoved and
untainted (`kernel_instance_state.md`). There is no selection memory and
no inner `Apply`s or `Node`s beyond its input feeders. The runtime loans an
invocation exactly these through scoped thread-locals:
`KERNEL_ABORT` (the interrupt / stack-budget / bottom-abort channel),
`KERNEL_PANIC`, `KERNEL_ENV`, the deferred queue, the self-block counters
(`SELF_BLOCK_GEN` and its kin), the core-trait value hooks and the fork
mode (`par_loop::PAR_LOAN`, the invoking context's `ParLoan`). Wire slot 0
is the context word, a kernel's one source of birth: bit 0 is born (a
Birth or a Step: constants fire), bit 1 the wake view (a Wake, a Step,
or the kernel's own `slept` bit), under which standing args read STALE
and a stateless re-eval's result is STALE (`sleep_and_wake.md`), and the
upper 62 bits carry the monotonic `run_gen` used by `SiteLeaf::loop_cache()`.
Wire slots 1–3 carry `state`, `site`, and `region_inputs_ptr` (the
region's staged external inputs plus parent-body `let` `capture_slots`). A
callee's word is its caller's: a call site's first use, a loop slot's
first iteration and a self-call's fresh block are entries, not births
(`emit::call::emit_callee_context_word`).

## What a kernel does not hold

A kernel holds no inner `Apply`, no selection memory and no replay
words: each was a stateful interior, and strict fusion admits none. A
fused select claims nothing; its firing is organic
(`organic_firing.md`). A connect is an effect, so `Connect::emit_clif`
refuses it. A mid-kernel `?` delivers through the queue above. The
machinery that held those, and the permissive hatch beside it, are in
`git log`.

What survives regardless is the interp semantics built alongside
(sleep as pause, the sys::net level effects) — language semantics,
engine-independent.

## Alternatives ruled out

- **Keeping stateful kernels behind a stricter gate** (fuse stateful
  interiors only when no arm sleeps, or only outside frames): every
  such gate was tried in some form and each produced its own soak
  class; the gates were the complexity, not the cure.
- **Removing the JIT entirely** (the pure-dataflow arc): built and
  gated on a branch, but the node-walk alone cannot make hot pure
  loops fast, and predictable performance is a core value. Fusion
  stays, narrowed to the regime where its rent is paid. The shell fuses
  every program, UIs included, unless `--no-fusion` is given
  (`CFlag::FusionDisabled`).
- **Admitting stateful builtins as fast fns with per-site memory:** a
  fast fn that remembers is a DynCall slot by another name — the same
  multiplicity questions return.

## The rules in brief

- **Strict fusion** (`design/strict_fusion.md`): fusion admits pure
  computation only, and the `Effect::Io` calls gated on their trigger's
  fire. A builtin fuses iff its `Effect::Stateless` carries a `FastCall`
  or its `Effect::Io` an `IoCall`; one that performs in a select arm's
  body fuses there (both engines perform only on a live fire of its
  trigger), and a tail recursion that performs or raises to a handler is
  one native loop like any other (a new depth is entered, not born, so a
  pass performs and raises as an activation does); `?` fuses with or without a covering catch (a handler-ful
  raise is queued and delivered after the run through the same path
  `Qop` uses), in a select arm's body and in a guard as anywhere: a
  kernel evaluates arms top down and runs a guard only when no earlier
  arm took the value and its pattern admits the scrutinee, as the
  node-walk does; only a `never(..)` arm is a
  standing bottom (its args are still emitted and consumed), any other
  bottom-typed arm body runs; everything else — stateful/effectful builtins, `connect`,
  `~`, `Any`, `Catch` — node-walks, transitively. A kernel's only
  cross-invocation memory is the firing boundary (prev-length and
  key-tracking words, per-site/per-activation blocks; in a loop each is
  the slot's, never shared by its iterations), its loops' cost sites,
  which decide nothing a program sees, and the semantically transparent
  per-loop result cache (`emit_cached_loop`, `SiteLeaf::loop_cache()`);
  no selection memory. The runtime loans a kernel exactly `KERNEL_ABORT`,
  `KERNEL_PANIC`, `KERNEL_ENV`, the deferred raises and Io calls
  (`emit_helpers::Deferred`), the self-block counters (`SELF_BLOCK_GEN`
  and its kin), the core-trait value hooks and the fork
  mode (`par_loop::ParLoan`): a map-family loop at a kernel's top level
  runs as chunks of its slots, in order or forked
  (`design/parallel_eval.md` §10).
  `#[native]` asserts zero node-walk residue at a source location and is
  THE advertised performance model (an argument a fused call is fed by
  the node-walk is residue; bound outside the annotation it is an
  input). A registry attribute inside a definition body stays pending until
  an instance is built, including a dynamic call or a later REPL input;
  the definition alone does not require fusion to dispatch it.
  `#[sync]`/`#[async]`/`#[pure]` assert analysis facts
  (`#[pure]`: nothing that makes an arm sleep, no captured written
  binding (`LambdaFacts::reads_written`), and no world effects except
  `dbg`, which warns), and
  `#[tail_recursive]` analysis's gate plus, for every instance a compile
  or a run-time bind builds (a later REPL input's included), the loop
  fusion built: no call to it left in the node-walk, a dynamic call's
  included, but one dispatching an instance whose body is the loop's
  kernel (`analysis::check_tail_loops`; a bind it covers is fused until
  its failure is reported, once; unchecked where fusion does not run).
  Every run-time bind fuses, so a function value costs what a named call
  does: a collection slot's instance takes its prototype's kernels, and
  any other instance takes the kernels an earlier bind of a definition of
  its lambda expression built, else is fused at its first bind
  (`fusion::fuse_instance`, cached where every definition of the
  expression shares it, by type, the enclosing instances' signatures,
  captures and body, an instance that
  fused nothing included, walked again only where an assertion reaches
  the bind; a lambda in a body is a definition of its own in each
  instance of the body, and the instances' binds of it share the cache,
  `recursive_activations.md`); it does so as its
  runtime does, whatever its site's flags (the package root's have fusion
  off, a site a collection or a builtin builds has none): a runtime whose
  flags disable fusion disables its context's (`FusionCtx::disable`).
  Loaded dynamic module top-level statements likewise fuse under
  `fusion::in_runtime_emission`, enforcing `#[native]` and
  `#[tail_recursive]` at load time.
  A kernel so shared outlives the instance it was built for, and a type's
  cells go with the compile epoch that made them, so every type a kernel's
  constants hold (a cast's, a `?` site's raise, an io site's trigger) is a
  copy no epoch owns (`emit::KernelType`, `Type::detached`). Pin:
  `lang::fresh_blocks::a_later_start_raises_from_the_kernel_an_earlier_one_built`.

Coverage today: scalar arithmetic/comparison/logic/casts, producers and
accessors, string interpolation of every part kind, `?`/`$`, a bare `null`
wherever a value stands, the eight array HOFs as native loops (nesting
included; filter_map's unwraps a `` `Keep `` result and skips a null),
structural select destructuring with scalar and variant
payload binds, owned binds of a nullable's payload, of a slice's rest,
head or whole (`[x, tail..]`, `all@ [_, ..]`) and of non-scalar elements,
tag tests and binds over a primitive union, every pattern at an
element, a payload or a list head as at the top (a binding or-pattern
included), a tuple, struct or slice pattern over a union holding one
member it may pass, scalar literals over an option, a result
or a union, `never()` arms as bottom
productions of the merge shape, or-patterns, list patterns, type tests
that hold the scrutinee's type, a written tuple, struct or array test
over a composite whose type it does not hold, one holding `Any` (its own
variable left at ⊥, `Array<Opt<'b>>`, `Array<['b, i64]>`) read as the one composite
member of the scrutinee its type may pass and holds whole, any union of
encoded members as one
value (`` [`A, `B, null] ``, a list beside an array) with its written
type tests, a union naming union typedefs as the flat union they name, tail loops
over any kernel param
kind, every fast-fn builtin and non-inline cast, cross-kernel lambda
calls, trait default bodies, a self-recursive instance's body, its
self-calls calling its own kernel, wherever an instance's body fuses
(`fusion::fuse_instance_body`: a compiled instance whose call does not
fuse as a region, and the loop a collection's callback, or a function
value an assertion covers, binds at run time), a collection callback's
call of the function whose body runs it inline being that function's
self-call, each loop slot rooting its own activation, and so a callback
that is that function's bare name (`array::map(xs, t)` in `t`), whose
slots make the call, the collection's own instance's included where the
function is its callback (slot-root chains, `design/kernel_instance_state.md`). A subtree that does not fuse whole
descends: every part that calls a function (a lambda call, a collection
operation) is tried as a region of its own, any other part only
descends (`fusion::fuse_parts`); a lambda call whose argument does not
fuse takes that argument as a node-walked feeder of its kernel
(`fusion::try_fuse_feeding_args`); a `let` bound to a lambda literal
emits nothing in a kernel, which calls it statically; a collection that
does not fuse whole fuses its prototype's callback instance, and each
slot's instance takes those kernels at its bind (`fusion/share.rs`:
by attempt ordinal, where root, inputs, return, callees and raises
agree). An attribute on a
node absorbed into a larger kernel still has its target checked
(`Attribute::check_target`). `FusionStats.failed` is a blocker profile,
not a gap count.
