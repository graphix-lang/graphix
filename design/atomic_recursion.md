# Atomic recursion

Status: current principle (ruled 2026-08-15; the interrupt final,
2026-10-29)
Pins: `stdlib/graphix-tests/src/lib_tests/interrupt.rs`,
`graphix-shell/tests/shell/interrupt_wedge.rs`,
`graphix-shell/tests/shell/repl_interrupt.rs`

## The rule

**Function evaluation is ATOMIC within a cycle.** A derivation runs to
completion; nothing pauses it partway and resumes it on a later cycle.
Cycles are the reactive layer (`<-`, `~`, event propagation), not a
scheduling quantum for evaluation.

Therefore a program may spin forever inside one cycle, and the engine
does not bound it. A tail call is an activation like any other call
(`tail_calls_are_calls.md`), so an infinite recursion, tail or not,
grows stack and memory with its depth; only a stateless tail recursion
the JIT runs as one native loop is constant-stack, and bounded-memory
where its passes queue nothing.
What contains the rest is the activation budget, the stack budget
(`GRAPHIX_STACK_BUDGET`) and the interrupt (`recursive_activations.md`
§4).

## Why

Recursion fires like the hand-inlined chain of distinct functions
(`organic_firing.md`). A hand-inlined chain is just a big expression,
and nobody proposes evaluating half an expression this cycle and the
rest next cycle; once recursion is semantically indistinguishable from
inlining, atomic evaluation is forced. The wedge then follows from
Turing-completeness: the infinite case cannot be detected, so it
cannot be special-cased.

Performance is the bonus, not the justification: a fused kernel
walking a list or grinding a mandelbrot pixel would be crippled by
advancing one step per cycle.

A consequence worth naming: a `<-` target inside a recursive call's
ARGUMENT is not reseeded per call (seed-applies-once,
`findings/arm-local-bind-aug2026`), so `f({let s = 0; s <- 6; s})`
advances `s` once and then tail-calls `f(6)` forever. That program is
well-typed, fully determined, legally non-terminating, and both engines
spin on it; the oracle scores the pair of timeouts as agreement.

## Rejected: one step per cycle

The earlier model evaluated one step of a recursive function per
cycle, which made wedges impossible. It cost two things: recursion was
OBSERVABLE (the inlined twin completed in one cycle while the recursive
one took N — the implementation strategy of calls leaked into program
meaning, the same objection organic firing settled on the firing
plane), and JIT loops were capped at one step per cycle, which is not
a viable execution model for the loops the JIT exists to make fast.

## Rejected: iteration credits

Giving each derivation a budget and settling to bottom when it runs
out is the worst of both worlds (Eric):

- **Unpredictable semantics.** Whether a call finishes in one cycle or
  spreads over many would depend on its input size, with observable
  consequences either way — a program that works on a 100-element list
  behaves differently on a 10,000-element one, for reasons the source
  does not show.
- **A differential hazard.** The credit accounting would have to be
  replicated bit-identically in the node-walk and in emitted CLIF, or
  every long loop becomes a trace divergence; the constant becomes
  load-bearing for correctness rather than scheduling.

The retention ruling ("let the user run out of memory; you can't fix
stupid") already established that the engine does not semantically
bound resources. Infinite time is the same decision as infinite space.

## Containment lives outside the language

The interrupt is the right shape precisely because it is NOT
semantics:

- `GXHandle::interrupt()` stops the runtime for good, busy or idle
  (`Control::stop`: `CtlFlag::Interrupt` beside `Abort` on the runtime's
  `Control`): in-flight loops abort, the run loop ends and every call on
  its handle fails, naming the interrupt. `abort()` is the same stop
  with no cause, the embedder's own shutdown.
<!-- XCR claude for claude: [doc-drift/low] Many docs cite as single files modules that
are now directories: `node/lambda.rs` (now `node/lambda/`), `node/collection.rs`,
`node/callsite.rs`, `node/module.rs`, `src/analysis.rs`, `fusion/emit/jit.rs` and
`graphix-fuzz/src/mustreject.rs`; and `typ/tvar.rs` (now `typ/tvar/`, with `written` in
`task.rs`). Where: this bullet (`node/lambda.rs`, `node/collection.rs`); builtins.md,
top; collection_intrinsics.md, top and "The rules in brief"; dependency_summaries.md,
top; distributed_jit.md "The architecture" (`jit.rs`); env_independent_typerefs.md "Same
definition"; final_jit_architecture.md "Why there is no separate typed IR";
fresh_blocks.md "How it is built"; helper_abi_portability.md "Where it is enforced";
jit_memory.md "The entry" and "The rules in brief"; jit_startup.md "Full compiler
profiling"; language_server.md, top; must_reject.md, top and "Families" (three);
parallel_compile.md, top and "Code generation (BUILT)"; parallel_eval.md "2", "3.1 Fork
points" and "8. Compiling at run time"; recursive_activations.md "2. Mechanism";
traits.md "7. v1 as built"; type_copy_discipline.md, two sections. Two symbols cited
beside these paths were renamed: `CallSite::fresh` (now `SiteKind::Fresh`,
fresh_blocks.md) and `Module::task` (now `Module::static_task`, parallel_compile.md
"Module checks (BUILT)"). Point each at the module directory or the file in it.
(runtime-08) -->
<!-- 2026-12-17 gemini: Updated pre-split single-file module paths to current module
directories across all cited design docs. -->

- The node-walk polls it at each lambda dispatch (`node/lambda/`: an
  interrupted dispatch rides its last result, it is not a bottom) and
  before each collection slot (`node/collection/`); a kernel polls it
  every 64th iteration of each emitted loop (`emit_interrupt_check_every`:
  the tail rebind-and-jump head and every HOF scaffold loop) and takes
  its abort path.
- No program can observe it, because nothing arms it except a human or
  an embedder. Credits change what CORRECT programs observe; an
  interrupt only changes what BROKEN programs experience, loudly. It is
  the browser's slow-script dialog, not a scheduler.
- Nothing resumes: stopping a calculation at an arbitrary point and
  resuming it later would need every builtin, timer and reply a cut
  cycle left half-delivered to be made whole again, so the stopped
  runtime is dropped and a new one minted.

A program's own end is not a stop. `sys::exit` cuts nothing: it marks
its runtime (`Control::exit`), the cycle that asked runs whole and
delivers its batch, and the run loop runs no cycle after it
(`GX::run_exited`), so no later cycle is in flight when the embedder,
told through its `ExitRequest`, shuts the runtime down. Until then the
runtime answers its embedder as an idle one (the shell fetches the
program's output expression after a first cycle that exits; the fuzzer
reads the trace), and what the embedder compiles or writes then never
runs. The request arrives while that cycle may still be running, and
the runtime is idle once the cycle's batch is sent: the shell shows
batches until `wait_idle` answers (`Output::process_exited`). A
`wait_idle` that fails says the runtime was stopped inside that cycle:
the cycle did not run whole, so the stop decides how the shell ends
(the interrupt's status, a budget's error), not the code the program
asked for, and a termination signal ends the shell while it waits. An
async call the last cycle started is not waited for: the shutdown
aborts it as a sleep would, so a program exits on the call's result.
An embedder that seeded no `ExitRequest` gets the process's exit with
the code (`Control::exit_process`) after the cycle that asked has run
whole and sent its batch: the run loop ends the process. Pins:
`lib_tests::sys::exit_is_the_programs_last_cycle`,
`lib_tests::sys::exit_without_a_request_ends_the_process_after_its_cycle`,
`graphix-shell/tests/shell/script_exit.rs`, the exit-cycle wedges of
`graphix-shell/tests/shell/interrupt_wedge.rs`.

The shell arms its keys before the first cycle (a top-level infinite
loop wedges inside `load_env`, before the input loop exists). The
interrupt is `Ctrl-\` (SIGQUIT; Ctrl-Break on Windows): a script ends at it
or at Ctrl-C, after the bounded teardown, with status 130; the REPL's
interrupt, idle or busy, replaces the runtime with a fresh empty one and
says so, an interrupt during that start starting again. The REPL's Ctrl-C
stops nothing: it leaves the value display (or the line) and keeps the
session, and while an input waits on a busy runtime it names the
interrupt. The shell reads no key while a display shows or an input runs:
the terminal sends both keys as signals then, and at its prompt the line
editor, as a TUI display does, reads them as keys. Ctrl-D exits. The shell `abort()`s on the way out,
and a tokio runtime's shutdown stops a runtime still running under it,
wedged in a pass or not (a compile in progress runs to its end first),
and waits for its thread (`graphix-compiler/src/rt/`'s
`RuntimeThread`). An embedder watchdog is buildable today (arm `interrupt()`
on a wall-clock timer, then start a new runtime); it is deliberately not
built into the engine, because a default timeout would be a credit
system wearing a hat.

The memory twin is the stack budget (`GRAPHIX_STACK_BUDGET` /
`set_stack_budget`, unlimited by default): a recursion that would
exceed it stops the runtime through the same `Control`
(`Control::stop`: `CtlFlag::StackBudget` beside `Abort`, read back by
`Control::stopped_by`), on both engines, and the fuzz harness reads that
stop as a timeout — containment, like the deadline, not a program
outcome.

The activation budget counts what a runaway recursion actually grows:
live activations, each a call's instance, a collection slot's or a
kernel's per-activation block, charged where a cycle binds one and
released at its delete, against the runtime's `Control`
(`Control::set_activation_budget`, `set_activation_budget`,
`GRAPHIX_ACTIVATION_BUDGET`; unlimited by default, so an embedder
chooses). Each node-walked activation retains several KB of heap
(`recursive_activations.md` §5), so memory
runs out long before stack, and a count follows the program where stack
bytes follow the thread and the fork schedule; past the budget the
runtime stops the same way (`CtlFlag::ActivationBudget` beside
`Abort`). The fuzzer's children
run at 50,000, below where their 1 GiB stack budget would trip. A JIT
tail loop binds nothing and is not counted; the interrupt stops it. What
a kernel's run queues for after it, a raise to a handler or an `Io` call,
is counted beside the live activations (`stack::effects_queued`): a loop
that queues one a pass grows its queue as a recursion grows activations.
Pin: `lang::functions::activation_budget_stops_a_fused_runaway_loop_that_raises`.
