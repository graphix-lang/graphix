# `seq` blocks: sequencing across cycles

Status: built 2026-09-07 (straight-line, `until`, `try … with`, `seqq`;
`if`/loops inside a seq are not built); arms by read-after-write and the
`{ … }` block built 2026-09-11 (the `do` keyword is gone); `abort(..)`,
`flush(..)` and the reset on sleep built 2026-09-19; the machine node,
steps decided by dependency summaries, built 2026-09-24
(`dependency_summaries.md`).
Pins: `stdlib/graphix-tests/src/lang/{seq,seq_calls,seq_try,seq_errors,seqq,seq_shadow,seq_abort,seq_let,seq_steps,seq_lowering,seq_snapshot}.rs`,
`graphix-fuzz/src/generate/reactive.rs` (`ceremony`, the differential lane's seq/seqq programs),
`lib_tests/bottom.rs` (`strict_sample`, `strict_bottom`),
`graphix-types/src/expr/parser/test.rs` (`seq_parses`, `try_with_parses`),
`graphix-types/src/expr/seq/` unit tests (`a_long_seq_lowers_flat`).
Supersedes: pure_select, pure_dataflow_plan, levels_and_events,
seq_review_2026-09-04, seq_review_2026-09-06.

**A `seq` block is a `select` the compiler writes.** Every multi-step
ceremony in a reactive program is a hand-written state machine over a
step variable: `select` over it, `<-` advancing it, `~` gating each
step, `never<T>()` seeds carrying values between steps, a catch per
block routing failures. `seq` lowers a statement list to exactly that
machine with the sampling discipline applied mechanically, so the
source reads in execution order. It adds no evaluation model: every
step is an ordinary reactive expression and the cycle boundary is the
yield point.

## 1. The problem

The port of the netidx-admin TUI (5,434 lines) had a dozen ceremonies
of the form "issue an async operation, wait for its result, branch,
write some UI state, issue the next". Each came out as a chain of
gated connects the reader has to re-sequence in their head, wrong in
the same four ways: the ORDER is enforced only by a per-argument `~`
(a missing one runs the child before the terminal is released);
later-bound locals are `never<T>()` seeds carrying a value to a step
in another block (thirteen in `local.gx` alone); the SAMPLING is by
hand, per argument (262 `~` across 4,162 lines, densest in the
ceremonies); and the error routing is a catch per block, each
resetting the block's state, duplicated per block.

## 2. What it looks like

```graphix
let privileged = |req: PrivReq| {
  catch(e) {
    select (e.0).error {
      `TerminalError(m) | `ProcessError(m) =>
        toast <- { title: "The privileged step could not run", lines: [m], error: true },
      a => fail("The privileged step could not start", a)
    };
    suspended <- false
  };
  seq req {
    let cmd = escalate_command(req.argv, req)?;
    suspended <- true;
    until released;
    println("\nAdministrator privileges are needed to [req.what].");
    let child = sys::process::spawn(sys::process::options(#args: cmd.args, cmd.program))?;
    let status = sys::process::wait(child.proc)?;
    suspended <- false;
    let code = select status.code { null as _ => -1, c => c };
    select req.then {
      `VerifyService({ name, for_user }) => verify_req <- { name, for_user, code },
      `UninstallAgain(remove_ca) => run <- `UninstallWith(remove_ca),
      `Nothing => select code {
        0 => refresh <- code,
        c => toast <- { title: "The privileged step failed", lines: ["It exited with status [c]."], error: true }
      }
    };
    code
  }
};
let priv_exit = privileged(priv_req);
```

`suspended` and `released` stay outside: `tui::suspend(suspended)` is
a LEVEL, and a level lives at module scope driven by a variable the
steps write (§6). A seq block is an ordered issuer of effects that
waits between them, not primarily a value producer.

## 3. Not the sync subset

An earlier design (`sync { let mut ..; for v in a { .. } }`, removed
2026-07) proposed sequential semantics WITHIN a cycle: mutation, loops
that run to completion inside one evaluation, an elaboration ladder
deciding per call site whether the block became one kernel or
per-element slots. It converged on being a second language, and a
second language inside Graphix converges on Rust, which the project
already has as its computation leaf. Eric: "we actually wrote a sync
language subset at one point and concluded it was a total disaster and
the sync language subset was Rust." The collection intrinsics replaced
it.

`seq` is the other axis. Nothing inside a seq block runs sequentially
within a cycle: each step is a live reactive expression and "next"
means "the cycle after this one produced". There is no mutation
(cross-step values ride variables), no within-cycle loop, and nothing
a kernel needs to know (a seq block is `Async` by construction; a
step's sync interior fuses exactly as it would anywhere). It is the
Rust `async fn` move: no second evaluation model, the function lowers
to the state machine you would write by hand, and the win is that the
source reads in execution order while the semantics stay the machine's.

## 4. Syntax

```
seq  [trigger] [; abort(expr)] { stmt* [expr] }
seqq [trigger] [; abort(expr)] [; flush(expr)] { stmt* [expr] }   // queued form, §8
trigger := expr
         | let pat [: T] = expr          // the fire's value, named for the body

stmt := let pat = expr ;
      | { stmt* [expr] } ;               // a block: statements issued together
      | expr ;                           // an effect, a watch, a derivation
      | until expr ;                     // wait for a bool to be true
      | try { stmt* [expr] } with(e[: T]) { stmt* [expr] } ;   // §7

live(expr)                               // in a step: expr's variables read live, §5
```

`trigger` is any expression that does not begin with `{`, and its
postfix chain admits no map access `{k}`: `seq t { f(t) }` is a trigger
and a body, never `t{f(t)}`. Parenthesize a trigger that needs either.
`seq let pat = e { .. }` names the run's snapshot of the trigger: the
start event writes the value, destructured when `pat` is not one name,
into a cell per name, so naming it costs no step, a busy-dropped trigger
leaves the names alone, and they are the body's own (a write goes to the
cell, as for a `let`). `seqq let pat = e { .. }` lowers to `{ let #seqbind =
e; seqq #seqbind { let pat = #seqbind; .. } }`, its abort and flush events
destructuring the same way, and the request's captures are the snapshot.
The request is a generated name even when `pat` is one name, so a body
write to that name updates the run's value and enqueues nothing. `rec` is refused there.
The head is a `;`-separated list like a block's statements, so a clause
that comes first takes no `;`: `seq abort(e) { .. }`.
`abort` is a reserved word; `flush` is not (it is an io method), so a
trigger that calls a function named `flush` is parenthesized. The
clauses come in that order, and `flush` on a `seq` is refused: it has no
queue. `seq { .. }` without a trigger runs once, in the birth that reaches
it: a root's first cycle, or an enclosing step's run. Written in a body
entered later (a select arm, a callback's slot, a callee activated
there) it never runs, and neither does one whose trigger is a constant
(`design/bind_driven_bodies.md`, §4). `let rec` is not a
step. `catch` is refused anywhere in a seq body — as a statement,
inside a block, or nested in a step's expression; a lambda literal's
body and its defaults are exempt, because a function is its own dynamic
scope and its own firing world ("as soon as you introduce a lambda
you're basically back in graphix"). `seq`, `seqq`, `until`, `try`,
`with`, `live` and `await` are reserved words; `live(e)` and `await(e)`
are refused outside a seq body, where they would mean nothing; the old
integer-sequence builtin `seq(i, j)` is `range(i, j)`.

`if`, loops, `break`/`continue` and a `select` whose arms are step
lists are not built; a `select` inside a seq is an ordinary expression
step.

## 5. Semantics

**Run.** A run starts when the trigger fires while no run is in
progress; a trigger during a run is dropped (`seqq` queues instead,
§8). A bare-variable trigger is snapshotted: the body's reads of that
name see the value the run started with; a write or a `&` of it reaches
the variable.

**Steps evaluate in order, once per entry.** A step's leaves —
constants and reads of variables outside the step — are taken as they
stand when the step is reached, and its effects are issued exactly
once per reaching. A passed step is asleep and nothing in it
re-fires. This is `f(trigger ~ x)` applied mechanically, the rule the
hand-written ceremonies get wrong.

Every later step samples its reads of completed seq-local lets at its
own entry, just as it samples external variables. The planner's decision
to put steps in one cycle or successive cycles does not consume a local
let's fire for later steps. `Redirect::Local` records those bindings for
the entry snapshot; lambda literals retain function redirects.

**A step sees the world as it stood at its entry.** Every variable the
seq's own text reads, a lambda written in the seq and an untaken select
arm included, is sampled together: at the step's entry under `seq`,
when the request is queued under `seqq` (§8), or once all named inputs
are present. An absent input delays reading the present ones too, as a
call waits for its whole argument tuple (§6.3). It does not change
while the step runs: `select x > 2 { true => x, false => never() }`
stalls when `x` was 2 at entry, and so does `select big(x) { .. }`,
which is handed the same `x`. The rule is lexical: a function the step
calls by name is never snapshotted (the call reads the binding,
whatever its type before the check), and it runs on its own terms, its
state and its own captures live, as an async builtin's subscription or
socket is. A name a `use` in the text imports from outside is read
as the path it names; a function it imports stays where the call
resolves it. A step waits for the world
to change only through `live(e)`, whose variables are read live:
`until live(ready)`. An `until` whose condition has no `live` part and
calls nothing cannot change after its entry, and the check warns of it.
A run sees its own effects: a later step is entered after the writes
before it landed (below), so it reads them, a callee's included; under
`seqq` the variables the run writes are read live for the same reason
(§8).

**A statement starts in the first cycle its predecessor's effect can
be seen.** A let's effect is its binding and a call's is its value;
dataflow carries both, so the next statement is issued in the cycle
the one before it produced in. A connect's effect is its write, which
lands the next cycle, so a statement that reads a variable an earlier
statement wrote, or writes it again, starts the next cycle and sees the
write: `a <- x; b <- y; let s = a + b` writes `a` and `b` in one cycle
and binds `s` the next; `n <- n + 1; n <- n + 1` is two cycles and
`n + 2`. What a statement reads and writes is its dependency summary
(`dependency_summaries.md`), taken after resolution and through the
functions it calls, per instance: `put(5); let s = b` sees the `b` a
closure wrote, and `a <- f(x); b <- g(y)` issues `g` in the cycle `f`
produced when `g` does not read `a`. A write or read through a
reference counts as every variable, and so does a call with no static
target. `until` and `try` follow the same rule. A block is the
override.

**A passed step is asleep.** Nothing in it re-fires, so a `let` keeps
the value its step produced while a later step waits; entering a step
starts it under `View::Step` with catch-up (§6.4). A run whose last write targets its own
trigger ends before the write lands, so the write starts the next run:
a seq that must not re-trigger itself outlasts its write.

**A block `{ … }` issues its statements together.** Every statement
of a block is issued at the block's entry: `{ a <- f(x); b <- g(y) }`
has both calls in flight at once. A let is local to the block and a
later statement reads it by dataflow, so a call over a block let waits
for it. Each connect and call is clocked to the entry. The block
completes when every statement has produced, with the value of the
last. Inside, it is ordinary Graphix: a statement that reads a variable
a sibling wrote reads the old value, and an error in one statement does
not retract what its siblings issued that cycle. `until` and `try` are
refused inside a block.

**Completion is a FIRED production after the step's entry.** A value
standing at entry is the previous run's answer — a `~`'s held
resident, a lambda instance's own cell, both re-presented at wake
because sleep is pause — and the completion guard holds bottom until
the step fires. A call is re-issued at entry and its own fire is the
answer. A level is fired at entry as it stands and waited for if
absent, and is not followed after (`live(e)` is); `until` is the same
shape over a bool. A
connect completes at issue; its write lands next cycle. An async call
completes when the operation completes, not when its arguments arrive;
`print`/`println`/`log` emit `null` after each message, repeats
included, which is what makes them waitable. Bottom means no
completion, so `never()` in a step stalls the run and needs no special
treatment; a third-party effect with no completion event cannot be
waited on without adapting its API.

**A call a step issues is a fresh frame at every run** (§6.3). Its
callee's body is born again at each issue, reading what stands, its
formals and captures included, as delivered: a lambda that returns a
standing level it does not derive from its argument (`|v| k`, `||
read_all(path)`) answers at every run, where outside a seq it fires
nothing when re-called. State inside the callee starts afresh, so a
callee whose answer starts from a constant completes the step on that
constant: `let counter = |t| { let mut n = 0; n <- t ~ n + 1; n }` makes
`let a = counter(t)` 0 at every run, its count landing a cycle later,
unseen. A `let mut` whose initializer is bottom (such as `never()` or
a nested `seq`'s result cell) resets to bottom at step birth; a `catch`'s
binder, which has no initializer, keeps its last value. What the callee captures keeps
its value across runs: a count that must outlive the run lives outside
the callee. A captured event stands like any value, so `|u| ev` answers
`ev`'s last event at each run; it does not wait for the next one. The
birth covers what the callee runs at the issue. A body inside the callee
entered afterwards (a select arm taken when a reply arrives) is a body
like any other: nothing fires in it but its binds, and its constants
stand (`design/bind_driven_bodies.md`).

**A `let` binds the step's production for the rest of the run.**
Later steps read the binding itself; shadowing is sequential as in a
block, and a try or with body's lets are that body's.

**A `?` aborts the run, unless a `try` takes it.** The machine
installs ONE handler outermost: it resets the step variable to idle
and rethrows to the enclosing handler. An error raised inside a `try`
body takes the with branch instead (§7). A wrapper `catch` around the
seq is ordinary Graphix and sees an aborted run's error once.

**`abort(e)` ends the run when `e` fires** (§9): silently, past any
`try`, and the machine is idle for the next trigger.

**The value** is the last expression's, fired once per completed run,
stale between runs, bottom before the first completion. A `seq` inside
a lambda is a callable ceremony; a call to one from a step is itself an
async step.

**A nested seq is a step that produces later.** A seq written inside a
step runs as its own machine. Without a trigger it starts every time
its statement is entered (its constant trigger fires at the step's
entry, a `View::Step`, where constants fire; under a `View::Wake` they
stand); with one it waits for that trigger, in every run: a run after
the first is owed a fire no step read (§6.4) and nothing else. The
enclosing step counts
it as a call, not a level: its result cell stands from the previous
run, and the step completes only on the production of this run. It
costs two cycles over the same statements written inline, one for the
inner start and one for its result. An error in the inner seq resets
the inner machine and rethrows: outside a `try` it aborts the outer
run too; inside one it takes the with branch, and the next run's inner
seq starts afresh. An outer run that ends while the inner one is
mid-run puts the inner machine to sleep, and a sleeping machine is
reset (§6.5).

**Levels live outside.** A level effect (`tui::suspend`,
`sys::net::publish`, a subscription the ceremony watches) must not be a
step: a passed step sleeps and a slept level is torn down. Steps write
the variable that drives the level and `until` waits for its response.
The compiler cannot tell a level effect from a one-shot; the book has
to say it.

**Seq blocks are `Async`.** The machine node-walks; each step's sync
interior fuses as it would anywhere. `#[sync]` on a seq is a compile
error.

**A step's function is a definition.** A `let` of one name to a lambda
literal, a step's or a `{ .. }` statement's, binds the name to the
lambda itself and the step's value is the name fired at entry, so a
call through it resolves statically as it would outside a seq: its
`#[sync]`/`#[native]` assertions are checked by the build. A `let` of
a data literal of lambdas is no definition: it is a step as any other
`let` is, and its value, which passes the holder's scheme on (below),
leaves its names as generic as a holder's outside a seq; a later step
reads them through its entry snapshot, as it reads any step's `let`,
so a lambda a later step binds reads the holder as it stood at that
step's entry, whatever a step after it writes. A step's read of an
outer generalized binding goes through its entry snapshot, and a holder
a step binds through the step's value: the lowering's bindings that pass a read on whole,
the snapshot (`.. ~! #seqsin`), the projection of it a read takes, a
step's or a `{ .. }` item's value (`any(pc ~! v, v)`) and a `{ .. }`
statement's value (its last item's), are written by nothing, so each
carries the read binding's scheme as a `let` of it does
(Eric 11-05): the reads
in such a value share one copy of a function as of a holder
(`bind::Naming::Passed`), the entry fire's two reads of it are that copy, and a `let` of a step's or a block's value
(`let g = f`, `let v = { let n = 1; f }`) is generic as
it is outside a seq. Only those forms pass a scheme on: what the program wrote inside
them is judged as the same `let` outside a seq, so `let j = s.g`, `let j = (1, s.g).1`,
`k ~! s.g` or `any(s.g, s.g)` in a step is one instance; what the
snapshot reads is still read at the step's entry, a holder's part that
tracks a variable included. A step's `let mut` is monomorphic at its
binding, as a `let mut` is anywhere (an immutable `let` cannot be written
by a later step). A holder with a call part stays generic in
its step just as outside (`SeqGuard` passes through
`bind::defines_among`, `outside_among`, and `expr_value`). A `seqq` request's capture
(`#seqqcap`, the dequeued request's snapshot of a variable, or the
variable itself where a step writes it) is written by nothing either, so
a capture of a generalized binding carries its scheme too: it is typed
by its live read, a copy of the scheme (`SeqCapture::scheme`,
`bind::Passing::Capture`, Eric 11-05), never by the queue's one instance
of what it carries, and its value is still the request's snapshot
unless the capture is live (a step makes a call with no static target,
which counts as every variable). The queue samples the captured reads
directly into its request tuple (`BinOp::BankedSample`), so the queue
decides nothing of a holder's copy. A variable
a step writes, a callee's write included, is written, so its capture is
one instance, read live.

## 6. The lowering

A desugar (`expr/seq/`) to ordinary Graphix around one compiler
node, the machine (`ExprKind::SeqMachine`, `node/seq_machine.rs`), so
both engines run one implementation. Positions carry from each
statement to the nodes it lowers to, so a type error names the step.
`graphix --expand file.gx` checks the file and prints each seq's
lowered machine, source position first, then each instance's step
boundaries once the analysis has decided them (`S0 -> S1 same, S1 ->
S2 next`); `GXDBG_SEQPLAN=1` adds every step's summary. The completion
guards are compiler-only nodes and print as their operand.
Printing is canonical: a cell the lowering sends a written name to (the
trigger's snapshot and a `seq let`'s names `#seqt<id>_<name>`, a step's
entry snapshot `#seqs<id>_<n>_<i>_<name>`, a `seqq` capture
`#seqqcap<id>_<n>_<name>`, a `with`'s error `#seqe<id>_<name>`; a path's
`/` is `~` there) prints as that name, so a function a seq's body makes
prints the same in every compile (`seq::written_name`); only `--expand`
(`PrintFlag::Lowered`) prints the cells.

A seq inside a definition lowers once per definition: the lowering mints
expression ids, and every compile of the body (the check and each
instance) must have the check's ids to take its types from the
definition's table. The lowerings live with the definition
(`BodyShared::lowerings` in `LambdaDef::shared`, held for the body's compile in `CompileCtx::body`, a
`node::lambda::BodyCompile`), and a lambda literal in the body shares
one cache across every definition its compiles make; they go when the
definition does. A seq outside every definition compiles once and is
lowered where it stands.

### 6.1 The skeleton

```graphix
{
  let mut pc: i64 = -1;
  let idle = select pc { -1 => true, _ => false };
  let mut r = never();                      // the block's value
  let mut t_c = never();                    // the trigger snapshot, each try's `e` and join cell
  catch(#seqcatch) { pc <- -1; #seqcatch? }; // the machine's handler + abort action
  <abort event>;                            // §9, when the seq has one
  let go = filter(<trigger>, |#seqarg| #seqarg ~ idle); // busy-drop
  pc <- go ~ 0;
  machine pc {
    `S0 => { let v0 = <value>; <writes> } -> `S1,
    `S1 => { let v1 = <value>; <writes> } -> end,
  };
  r
}
```

One step per statement, labelled `S<index>` in the expansion; `pc` holds
the step index as an `i64`, or `-1` while idle. A step's items compile as
one statement list: a try-body
step's jump handlers (§7.3), the `let` of its value, then what its
completion writes (a `let`'s pattern, a connect's target, a try's join
cell, the block's result `r`). The cells need no annotations: an
unannotated `let x = never()` takes its type from its writers, and a
`let` annotation in the source passes to a try's join cell (that is how
a union-typed `try` value is spelled). The busy gate is
`core::filter`, not `t ~ select pc { .. }`: `~` holds a trigger's debt
until its RHS first materializes and then pays it, which is a queue of
one, not a drop. The predicate must consume the trigger
(`|x| x ~ idle`, not `|_| idle` — an unused parameter does not fire
the lambda).

### 6.2 The entry event

Inside a step, the step variable read as a FREE variable — `pc`
itself — fires at every entry: from the start event or a jump, which
write it, and from a same-cycle boundary, where the machine publishes
the new label within the cycle. It is the one event every atom below
samples on, and it is a free read because a nested watch (the issue
atom's select) relies on the machine's fire tracker (§6.4) re-raising it
when its arm is taken later. The lowering never writes a constant RHS: a
constant connect in a step's select fires once, at its arm's first
selection in a run, and not on a same-arm re-match, so every generated
write is sampled on the entry event or runs with the step's completion.

### 6.3 The issue atom

A call with explicit arguments `x1..xn` lowers to one snapshot per
entry:

```graphix
{
  let args = (pc, x1, .., xn);
  select (any(pc, core::once(args)) ~! args) {
    issued => f(issued.1, .., issued.n)
  }
}
```

The strict tuple includes the entry clock, so present standing inputs
produce a fresh tuple on entry; `~!` is the strict sample so an entry
that finds an input bottom clears the previous snapshot without
banking a trigger, and `once` supplies the readiness event when the
missing inputs arrive (`Once::sleep` keeps its admission; `Once::reborn`
clears it at the step's entry for a run). All
arguments, constants and labeled arguments included, come from one
snapshot. Inline lambda arguments stay at the call site, sampled with
`pc ~!` on the same cycle: moving them into the tuple would deprive
their bodies of the call's contextual parameter types. A nullary
call's tuple is the entry clock alone.

The completion guard sits on the CALL inside the snapshot select, not
outside it: the select fires at entry carrying the call's resident,
and only the call's own fired production is this invocation's answer.
The guard's first update in a run is the issue (within one run of a
step, an arm of a step's select taken twice issues a call that already
answered only once, while a call aborted by sleep before answering is
issued again as a fresh call), and the call is a
fresh frame (`SeqGuard`, `wake::FreshFrame`): for that update every
input of the call that stands (its arguments, a function value and a
`live` read included, its callee's captures, nested callees' included)
is delivered fired, and so is every input of a callee it binds as it
runs and of the omitted defaults that bind compiles (a catch-up scope
that owes everything standing). The view stays
the step's (`View::Step`), so the callee's body, slept since the last
run, is born again: constants fire, its builtins are reborn, an async
one holding no answer (`CachedArgsAsync::reborn`, `RpcCall::reborn`,
`RpcCallQ::reborn`), so a previous run's answer is never this issue's;
its `let`s take their initializers again (a `let mut` whose
initializer is bottom resets to bottom at step birth), its selects forget their
entry history and mark every arm and guard as owing a state-only rebirth
(`View::Reborn`) so an arm or guard first reached after the issue starts
its state afresh without firing its constants, and what is bound inside it (a `catch` binder, a nested
seq's `pc`) reads stale, never re-raising a previous run's event. A fused call is its kernel run
born, its interior memory cleared, over the same delivered inputs. What
the callee captures from outside keeps its value. A bound callee whose
function value is bottom at the issue sleeps until the function returns,
and that dispatch is the birth it missed (`node/callsite/feeds.rs::Unborn`): under
the view it was due and, inside an issued call, a fresh frame of its own
over its callee's inputs and its arguments; a call in the callee meeting
a bottom function at its birth is born the same way. If a dynamic call's
function value is replaced (by a `<-` write or dynamic module reload)
while the step's call is still pending before an answer lands, the old
instance is retired and the pending step is re-issued on the replacement
instance under `View::Birth` and a fresh frame (`CallSite::step_due`). A call outside a
seq is never born again: a wake resumes it.
The select watches the snapshot, not live inputs: once issued, a
pending callee keeps running if an input later bottoms, and later
input events cannot reissue it. Calls nested in expressions and in
blocks lower the same way; lambda bodies and defaults, `until`
conditions and reference contents keep their own reactive clocks.

A call-free step and an `until` condition read their variables through
the step's snapshot: the entry clock samples their whole strict tuple,
held until the next entry. If one input is absent, the tuple waits and
reads every input when the last arrives, as the issue atom waits for
its arguments. So the
step fires at entry with the standing value and is not followed after;
the variables under a `live(e)` are read directly, which keeps
`any(pc ~! e, e)`'s tracking for them alone. A reference a step writes
through (`*r <- v`, a try body's or a join's write included) is read
the same way, at the writing step's entry.
A compound `e` is bound once so its nodes are not duplicated (a `?`
inside it must raise once). A call-free `?` is therefore sampled on
the entry event too, so a carried error raises at every entry rather
than only when a catch-up fire happens to deliver it.

### 6.4 Steps, blocks, `until`

The machine keeps one step awake. A step enters when `pc` fires its
label (the start event, a `try` jump, a next-cycle boundary), and is
updated under `View::Step`, a birth for the run (constants fire, the
builtins in it are reborn, each call it issues is a fresh frame:
§6.3), with the machine's fire tracker (`node/wake.rs::TrackedFires`:
one fire bit per step-body input per machine, consumed by whichever step
reads it, so a fire while a step waits its turn is re-raised at its
entry). A function written in the step is one of the constants that
fire, and that fire writes the call holding it nothing: a call born
again takes its body's own tag unless it binds a new function
(`CallSite::update_call`), so a builtin's callback fires as the same
function named outside the step does, and a function the step reads
from a variable answers what its body computes in this run, never the
call's last value. A nested seq's trigger gate,
`filter(t, |x| x ~ idle)`, therefore passes nothing until `t` fires
(pins: `lang::seq_steps::{a_nested_seq_waits_for_its_trigger_in_every_run,
a_callback_born_with_its_step_fires_nothing,
a_call_born_with_its_step_answers_this_run}`). It completes when its
value's `let` publishes a FIRED production (a fired `true` for an
`until`); only then do its writes run. The completed step sleeps, as a
select deselects an arm, and the next enters: in the same cycle when
the analysis decided so (`Step::same_cycle`, from the summaries: the
next step reads and writes nothing the writes since the last
next-cycle boundary carry), with `pc`'s new label published within the
cycle as a `let` publishes; otherwise `pc` is written and the step
enters the next cycle. A machine not yet planned, or planned
conservatively, uses the next cycle everywhere. The last step writes
`pc` idle. A block (`lower_block`) hoists each statement into a `let`
under the step, connects `once(value)` (an answer on every run, a level
as it stands at entry; the step's entry for a run is a birth
(`View::Step`), which rebirths its `once`), and takes
the last of the tuple of the statements' values (`(v0, .., vn).n`),
present once every statement has produced. `until` is refused where its value would be used: the
last statement of a seq, or of a try or with body whose value is used,
must be an expression.

**What the catch-up reaches.** A step reads its inputs through its
entry snapshot, which fires at every entry, and each call it issues is a
fresh frame owed everything that stands, so a missed fire changes
nothing there. It reaches what reads an input raw: the interior of a
`live(e)` (`until live(ready); live(count(ev))` counts a fire `ev` made
while the `until` waited) and a nested seq's trigger (it runs at its
step's entry); and, through the catch-up scope open at the entry, what
the step learns as it runs: a reference's target, a callee bound at its
dispatch (`wake::owed`). A fire stays owed to the next step that reads
its input until one does, so one made before the run, or in the last
run after its readers passed, is caught up too. The step awake when an
input fires
spends the fire while it still reads the input. What its own text names
it reads once, as its snapshot is taken, and so does a call it issues
its arguments (`*r` among them); a `live(e)`, and a function it calls,
read as long as the step runs. So in `let a = slow(ev); let b =
await(ev)` an event that comes as `slow` works is the `await`'s. A step
spends a fire also where it reads the input only through a reference
whose target it learned as it ran, or through a callee it bound. The
tracker is told of both in the cycle they happen: a call that binds a
callee and a `Deref` that takes a target mark the cycle's event
(`Event::learned`), and the step evaluated around them collects what it
reads now (`TrackedFires::evaluated`). An input it learns it reads live
from that cycle on: a fire of it while the step is awake is spent,
whatever function the step binds after, so a later step that names the
input waits for the next one. A fire from before that cycle stays owed,
as one from before the step woke does: a callee bound in an ordinary
cycle is a body, delivered nothing, and read the input only as it
stood; a reference that took the input as its target fired its read at
the standing value, which is the reference's fire and not the input's.
The step is told what it reads no more the same way: a reader dropped
as it ran (a slot's callee deleted, a reference that left its target, a
callee replaced by one that drops the input) marks the event too
(`ExecCtx::unref_reader`), and the input leaves the step's inputs in
that cycle, whether the step learned it in this run or an earlier one
left it there. A fire of it from then on is nobody's, and a later step
that names the input is owed it.
An input a snapshot alone reads leaves the step's inputs the same way.
The `let` of the tuple the snapshot samples (`expr::seq::is_sampled_input`,
`Bind::sampled`) leaves its reads out of a tracker's walk once the sample
is taken, from the next cycle on, a fire in the sample's own cycle being
one it read. A seq inside the step, in its text or in a function it
calls, does so for its steps: an awake `SeqMachine::refs` names only what
the awake step reads (plus steps passed in the current cycle), and nothing
while idle, before its first step, or once the run is over or aborted
(walking every step only while asleep or before its tracker exists, via
`SeqMachine::asleep`; `update_serial` updates `told` and sets
`Event::learned` on wake, step transitions, handoffs, and aborts). Any step it
did not name — a later step of the run, a `try`'s `with` step, or one of
another run made in the same outer step — reads what stands as it is
entered, so an event that came meanwhile was its own: after evaluating an
entered step, the machine tells the tracker around it what the step
actively reads (`TrackedFires::tell_entry`, `Event::entry_reads`), and
the outer step spends those fires. So does the seq of a function the step
bound as it ran, though the function's own reads take no fire from
before. An `await` it enters reports only the fire it was owed on entry.
When a machine's run starts, it drops each pending fire whose input an
enclosing tracker read in or after the fire's cycle by another step or an
earlier entry of this step (or, for an enclosing step select, in an
earlier run or an earlier entry of this arm; `TrackedFires::drop_read`,
visible even during ordinary-cycle updates of enclosing trackers through
`CatchUpKind::History`), so a nested `seq` or one inside a helper function
keeps its own trigger and events named by its step while never
re-delivering an event an earlier step or run already took. A collection's walk names what its slots read,
and its prototype, which never runs, only while it has none.
Until it sleeps the step is not said to read what it let go
(`TrackedFires::passed`, which leaves `per_arm` and `pending` intact until
`deselect` so a pending fire stays owed to later steps and references),
and where the machine or the select sleeps with
it, its refs are collected again (`recollect`). Pins:
`lang::seq_await::{an_event_after_a_step_read_its_name_is_the_awaits,
an_event_is_the_awaits_in_the_run_after_a_stopped_one,
an_event_a_seq_run_again_in_a_step_read_is_not_the_awaits,
an_event_an_untaken_with_names_is_the_awaits,
an_event_a_step_reads_live_is_not_the_awaits,
an_event_after_a_step_read_its_name_reaches_live,
rev1228g_23_select_untaken_arm_and_same_cycle_read,
rev1228g_24_nested_seq_unreached_step_and_abort,
rev1229_20_nested_seq_drops_outer_read_events,
rev1229_21_nested_seq_asleep_and_abort_by_raise,
rev1229_22_nested_and_called_await_take_two_events,
rev1229_24_reference_beside_untaken_arm}`.
What the step learned joins its inputs when it is deselected
(`TrackedFires::deselect`), so a fire of it between two runs is owed to
the step's next entry.
An arm of a step's select does the same; it did not run in the cycle it
is deselected, so the select observes that cycle's fires again. Unlike
steps of a machine (which share a single pending set so an event read by
one step is spent for later steps), the arms and guards of a step's
select (`CFlag::SeqStep`) each keep their own pending set for `live`
inputs as well as for step-entry inputs: another arm reading a `live`
change does not spend it for a sleeping arm or guard that wakes later in
the run. That holds for one run. A new run of the step owes its arms and
guards what a step would be owed: the fires none of them read, less those
whose input an arm or a step around the select has read since, that fire
or a newer one (`TrackedFires::reborn`). So of an event an arm took in one
run nothing is left for another arm in the next, however deep the arms
are nested, and an event nobody read stays owed, also where the whole seq
slept through a newer one. An awake `CFlag::SeqStep` select whose arms or guards read live external
inputs (`Select::live_arms`, skipping statically resolved call targets —
static lambdas, their static callback arguments, and `Stateless`/`Io`
builtins — so pure-call selects and pure trait dispatches stay fused,
while keeping trait dispatches whose impls capture live variables, dynamic
calls, stateful builtins, reactive function bindings, and unmaterialized
`Callee::Imaged` calls in the node-walk) reports under
`external_refs()` only its scrutinee, consulted guards, and selected arm
(walking every arm while asleep so sleeping trackers still observe fires),
and sets `Event::learned` whenever its selected arm, consulted guards, or
sleep state changes; `TrackedFires::evaluate` defers spending pending
fires until after `evaluated` refreshes active reads. A `select` inside a
called function is an ordinary body select (no `CFlag::SeqStep`), so the
call counts as reading all of the function's captures while the step runs. So an untaken arm
does not spend an enclosing step's or arm's fire under `live` (or through
a call it would make): such an event stays owed to another arm or step,
and once taken there (in or after the fire's cycle, `CatchUp::read_after`)
the sleeping select drops it on rebirth and waits for the next, while a
plain name in an untaken arm is still taken in the step's entry snapshot. A passed step is asleep from the
cycle it is passed, whatever its machine does after; a step selected when its machine falls asleep
saw every write until then, walked or not (`all_fell_asleep`). A step's
own `let` fire
is carried to the first step entered in a later cycle that reads it,
though a step of its own cycle read it live (`TrackedFires::enter`).
Pins: `lang::seq_steps::{a_fire_while_a_step_waits_reaches_live,
a_trigger_fired_while_its_step_waited_starts_a_nested_seq,
a_target_written_while_a_step_waited_is_caught_up,
a_callee_bound_at_a_step_entry_is_caught_up,
a_fire_no_step_read_is_owed_to_the_next_run,
a_fire_an_awake_step_read_is_not_owed_again,
a_fire_read_through_a_reference_is_spent,
a_callee_bound_in_an_earlier_run_is_caught_up,
a_step_asleep_with_its_machine_saw_what_came_before,
a_fire_read_through_a_bound_callee_is_spent,
a_fire_before_a_steps_entry_is_not_its_callees,
a_fire_before_a_callee_was_bound_is_not_its_own,
a_fire_before_a_reference_took_its_target_is_not_its_own,
a_fire_before_an_arms_callee_was_bound_is_not_its_own,
a_fire_a_replaced_callee_read_is_spent,
a_fire_after_a_slots_callee_went_is_owed,
a_fire_after_a_reference_left_its_target_is_owed,
a_fire_after_an_arms_reference_left_its_target_is_owed,
a_fire_after_a_later_runs_callee_was_replaced_is_owed,
a_fire_an_arms_bound_callee_read_is_spent,
a_fire_as_an_arm_falls_asleep_stays_owed,
a_passed_step_is_asleep_before_its_machine_sleeps,
a_fire_as_a_step_is_aborted_stays_owed,
a_step_entered_in_the_cycle_of_a_fire_reads_it_live,
let_fire_reaches_a_later_cycle}`.

#### `await(e)`: the next event of a stream

A step that reads a variable completes at once on the value it holds.
That is right for state and wrong for a stream of events, where the
value it holds is the event before: after a request is written, `let r =
answers`, `live(answers)` and `once(live(answers))` all complete on the
last reply, and three requests read the first reply, the first again and
the second (pin: `lang::seq_await`). The check warns of a step that is
a bare `live(v)` (`expr::seq::idle_lives`): it waits for nothing.

`await(e)` is the step that waits:

```graphix,ignore
seq c {
    write(c, "ADD 1 2\n")$;
    let r1 = await(answers);
    write(c, "ADD 10 20\n")$;
    let r2 = await(answers);
    [r1, r2]
}
```

**It completes on the first fire of `e` since its run was started that
no earlier step of the run read.**

- A fire while an earlier step of the run was under way is taken when
  the `await` is entered: a reply that arrives before its `await` is not
  lost.
- A fire from before the run was started, or between two runs, is not
  the run's, and the `await` waits past it. The cycle the run's trigger
  fired in, or its request was dequeued in, counts as the run.
- A value made of constants alone is new where it is born: where a step,
  its call or a `fresh` block's start makes it (a default, a literal,
  `sys::args()`), `await` takes it in every run. Made of constants and an
  event or a value that stands, it is as old as that: `await` of
  `"to [rep]"` waits past the reply that stands (pins:
  `await_takes_a_value_made_of_constants`,
  `a_constant_beside_an_event_is_as_old_as_the_event`,
  `an_arm_in_a_step_awaits_its_constants`).
- The mark of an old event lasts its cycle. What a builtin gives in the
  cycle an input fires in answers that input and carries its tag
  (`Invocation::Fired`, `seam_arg`, `seam_tick`), so an `await` of
  `rand::pick([rep])` waits past the reply that stands. What lands in a
  later cycle is an event of its own, whatever it was made of: a write
  (`t <- rep` in the callee delivers the reply that stood as a new event,
  and `await(t)` takes it), and what a builtin sends itself or is sent
  (an element of `iter` or `range`, a value out of a `queue`, an async
  answer, a timer's tick, an update of a subscription). So a callee can
  walk a standing array with `array::iter` and await its elements (pins:
  `an_answer_is_as_old_as_the_input_it_answers`,
  `an_answer_to_a_constant_is_this_runs`,
  `what_lands_in_a_later_cycle_is_a_new_event`).
- One fire completes one `await`: two in a row take two events, the
  second no sooner than the cycle after the first.
- It is a mailbox of one. Two fires between two reads leave the later
  value; where every event matters, queue them (a `seqq` over the
  stream).

It is a step of its own, a statement or the whole value of a `let`,
also in a `try` or `with` body. Anywhere else it is refused: nested in a
call, the call's issue would hand it whatever stands.

`expr::seq::lower_awaits` makes it `live(core::once(e))`, marked
`ExprKind::SeqAwait`, so the step completes on what `once` gives and the
tracker below delivers it the fire it is owed at its entry. Two things
make the meaning above out of that. The machine drops, when a run
starts, the pending fires of what its steps await that are older than
the cycle before (`TrackedFires::forget_before`, `SeqMachine::running`):
`live(once(e))` written by hand keeps the tracker's rule and takes a
fire from before the run. And a step that holds an `await` is never
entered in the cycle its predecessor completes (`Step::awaits`, in the
same-cycle analysis): the fire that completed an `await` there is spent,
and a second one entered beside it would read it live. Pins:
`lang::seq_await`. The machine is the same in every engine, so the
fuzzer checks this with a program that carries its own answers
(`graphix-fuzz/src/generate/await_twin.rs`).

#### The fire tracker (`node/wake.rs`)

`TrackedFires` serves the seq machine's world alone. Three nodes hold
one: the machine, a consumer per step; a select of that world
(`select.rs::seq_world`: one compiled in a step's own text,
`CFlag::SeqStep`, which a lambda drops, and a run event's,
`CFlag::RunEvent`), a consumer per arm body and, where any arm has a
guard, one per guard; and a bound call a step issued whose function went
bottom (`callsite::Absent`), one consumer over what the instance
captures. A body's select holds no tracker, and a body's evaluation owes
what it reads nothing (`wake::in_body`, `design/bind_driven_bodies.md`).

- `per_arm`: each consumer's free refs, what it references minus what is
  bound within it (including this select's own pattern binds for its arms
  and guards; pattern binds of an enclosing select are tracked as ordinary
  inputs). Collected when the tracker is
  built (a machine's and a select's on their first update) and again at
  each deselect (`deselect`): compile-time refs cannot see through a
  lambda literal into an instantiated body, deselect-time refs can. After a consumer's
  first evaluation its own nodes add what they name only once they ran
  (a `Deref`'s target, `evaluated`). An input that joins either way is
  one the consumer read: `evaluated` clears its bit, `deselect` clears
  it where the input was written since the consumer woke, unless the
  consumer learned it as it ran (`learned`). An input a consumer stops
  reading while awake enters `passed` (leaving `per_arm` and `pending`
  intact until `deselect`, when inputs truly gone from the consumer's
  refs are dropped via `unread`).
- `learned`: per consumer, the inputs it reads that `per_arm` does not
  name yet: what a callee it bound captures, a reference's new target.
  `CallSite::update_call` and `Deref::address` set `Event::learned` at
  a bind and `ExecCtx::unref_reader` where a reader is dropped, `ran`
  says whether the consumer's evaluation set it, and `evaluated` then
  collects the consumer's refs again, callees included: what is not
  among them leaves `learned` and `per_arm`. The consumer reads a
  learned input live: `observe_except`
  counts it seen, `deliver` spends its bit where it fires this cycle and
  injects nothing for it, and a bit from before it was learned stays.
  `deselect` moves the set into `per_arm`; a sleep that is no deselect
  (a machine's) keeps it, unless the consumer has let an input go.
- `passed`: per consumer, the inputs it has stopped reading since it woke.
  `observe_except` and `observe` do not count them seen, and `deselect`,
  which names them again, does not spend them.
- `step_select` (`StepSelectFires`): for a `CFlag::SeqStep` select, both
  step-entry inputs (`#seqpc` and `#seqs...`) and `live` inputs are
  tracked per consumer (arms and guards alike) rather than in shared
  `pending`. Each consumer spends its own step-entry bit on its first
  evaluation in the run (reset on rebirth, `reborn`), and keeps
  its own `live_pending` set so one arm reading a `live` change does not
  spend it for another arm or guard that wakes later in the run. The
  fires no consumer has read are in `pending` as well, and a rebirth
  makes that every consumer's `live_pending` (`reborn`), less those a
  tracker around the select read a fire of in or after `fired_at` by
  another step/run or an earlier entry (`ReadHistory`): each tracker keeps
  its read history (`last_read` per `(cycle, token)` for machines;
  `prev_run_read` plus per-consumer `consumer_reads` for step selects),
  its scope shows it to the selects and nested machines inside, and
  non-entry fires spent by a consumer propagate to enclosing trackers via
  `Event::entry_reads`. A guard is evaluated as an arm is
  (`evaluate`), with its own consumer slot. The select's second `observe`
  of a cycle, after a deselect, leaves out the consumers that ran in it.
  Pins: `lang::seq::{an_event_a_selects_arm_took_is_not_the_next_runs,
  a_guard_sees_a_fire_once_as_the_arm_changes,
  an_event_taken_as_a_select_slept_is_not_its_next_runs,
  a_nested_selects_unread_event_is_owed_until_taken,
  rev1227_34_live_level_after_other_arm}`.
- `pending`: the fires no evaluation has consumed, one bit per input, so N fires
  conflate to one catch-up at the standing value (for `awaited` inputs,
  the last genuinely-fired `Value` is saved alongside the bit so an
  event on a stream that went bottom before `await` entry is still
  delivered; catch-up deliveries carry `Tag::CAUGHT_UP`, propagated
  through joins and derived bindings in that cycle, so `await` ignores
  both injected variables and values computed from them and constants. A
  constant fires as `Tag::BORN`, which only a join with another constant's
  keeps, so a value made of constants alone is taken). A
  select's `observe` records a cycle's fires of the tracked inputs before
  any routing, and again after a deselect; the machine records them once
  its steps ran, but for those an evaluated step reads (`observe_except`);
  `observe_late` records a late fire (`Event::late`) to a reader inside
  a consumer that does not run this cycle. `deliver` injects, for the
  step, arm, or guard about to run, each pending input it reads as a
  caught-up FIRED entry (`Tag::CAUGHT_UP`) at the standing value (or the
  saved value for an `await` step), scoped to that evaluation
  (`restore`), and clears the consumer's bits; a non-awaited input that
  is bottom spends its bit and injects nothing. The bits survive sleep.
- `carried`: the fires of a step's own `let`s, which belong to the entry
  of the first later step that reads them (`enter`).
- `clock` (`ArmClock`): per consumer, the first cycle whose writes it
  did not see: the cycle after its last run while it is awake, the cycle
  it fell asleep in otherwise, the tracker's build cycle if it never
  ran; and, while it is awake, the cycle it woke in. A body with nothing to pause is slept late and fell asleep in the
  cycle it stopped running (`wake::asleep_since`, `wake::stopped`).

**Inputs learned as a consumer runs.** The bits cover the inputs a
consumer names before it runs. A callee bound at its dispatch and a
reference's new target go by stamps instead. A write stamps its variable
with the cycle it landed in; a quiet delivery is no write and keeps the
stamp it had (`branch::standing_stamp`). A consumer evaluated under any
view but an ordinary cycle's opens a catch-up scope (`wake::CatchUp`,
`TrackedFires::open`): the consumer's clock, no later than the enclosing
scope's, the tracker's inputs and bits, and the scopes around it. Inside
it `wake::owed` answers whether a learned input is owed a fire: it was
written from that cycle on, is not delivered live this cycle and is not
bottom, and the innermost enclosing tracker that tracks it still holds
its bit, which the evaluation consumes when it ends (`TrackedFires::ran`).
An input no tracker tracks is owed. A call a step issues is a fresh
frame (`wake::FreshFrame`): a scope that owes everything that stands,
but for an input a select inside it tracks, opened around the issue with
each owed input of the call delivered FIRED (`wake::deliver_owed`). A body
entered off a birth opens a scope that owes nothing (`wake::in_body`), so
a callee bound inside an arm in a step's callee entered after the step's
birth is delivered nothing; one entered in the update of the step's birth
(`ctx.event.born()`) stays in the enclosing fresh frame.

### 6.5 What sleep does for free

A passed step sleeps, and sleep is pause: a timer step's pending timer
is cancelled (`Timer::sleep` unrefs it), a `sys::net` level effect
inside it tears down, a process spawn is not cancelled (`kill_on_drop`
is on drop). That is all the cancellation `abort` (§9) needs: every
async builtin aborts its in-flight call when it sleeps
(`async_sleep_outputs.md`), so an abandoned step cannot deliver into a
later run; the step's next entry is a birth (`View::Step`), whose
`Apply::reborn` drops what a paused timer or wait kept. A retrigger does not stop an in-flight step — busy-drop is
the default — and a step that never completes stalls the run until it
is aborted.

**A machine that sleeps is reset.** A seq inside a select arm, a
lambda instance or an outer seq's step sleeps with its arm, and its
interior cannot resume: the step it was waiting on has dropped its
work, and on wake the machine would be busy, so it would drop the
trigger that woke it (a `seqq` would lose its one credit for good).
The machine's handler writes `pc` idle in its `sleep()` (the run is an
operation in flight, which a sleep aborts); the write lands before the
arm can wake. The steps' `let`s keep their values and are rebound by
the next run. A `seqq`'s queue is kept (`queue` is pause, like every
builtin's state), and the run the sleep aborted had taken its credit:
the handler, given the queue's clock (`CatchRole::Machine::clock`),
owes it and writes the clock at its first update after the wake, so the
next request runs.

## 7. Errors

### 7.1 Why a branch, not a `catch`

A `catch` is an install: it can observe an error, but it cannot
produce the value the next step waits for, and it cannot say "the
rest of the block does not run". Inside a sequence it can therefore
only rethrow or stall. Both spellings were built and withdrawn: a
seq-toplevel `catch` as cleanup delivered its rethrown error twice,
and an ordinary `catch` inside a grouped step wedged the machine on a swallow
(the failed statement never produces, so the completion guard keyed
on the user's handler never released). Eric: "we're trying to adapt
an event monitor (`catch`) to something that should be control flow."
A sequence has a program counter, so its error handling is a branch.

### 7.2 `try … with`

```graphix
seq req {
  let cmd = escalate_command(req.argv, req)?;
  let code = try {
    let child = sys::process::spawn(options(cmd))?;
    let status = sys::process::wait(child.proc)?;
    status.code
  } with(e) {
    toast <- failed(e);
    -1
  };
  report(code)
}
```

An error raised anywhere in the try body — a `?` in a step, a callee's
throw, a fused `?` — transfers control to the with body's first step
with `e` bound to the FIRST error of the failure; the with body's last
step continues to the statement after the `try`. An error in the with
body goes to the enclosing `try`, else to the machine (abort, reset,
rethrow). Cleanup-then-abort is `with(e) { cleanup; e? }`; there is no
double delivery because the try consumed the original. No `finally`:
success cleanup is the next statement, failure cleanup is the with
body. `with(_)` is accepted.

The statement's value is the try body's last value or the with
body's, through a join cell whose type is the try body's (an
unannotated `let` over `never()` takes its first writer's type): a with
body must produce that type, or end in `e?`, whose uninhabited residual
types Bottom. A union is spelled by annotating a single-name `let`
(`let v: [i64, string] = try ..`), whose type passes to the join cell
(§6.1). `e` is typed as a `catch` bind is
— the union of the try body's throws, as `Error<ErrChain<..>>` — and
`with(e: T)` follows `catch(e: T)`'s rule: `T` must cover that union.
A `let` inside either body is scoped to that body; `e` to the with
body. Seq level only: `try` inside a block is refused, like `until`.

**Why a handler underneath, not a syntactic match on `?`.** Errors
reach a region through the DYNAMIC scope, not the text. A callee's `?`
resolves at its call site's handler, so `try { f(x) } with(e) { .. }`
where `f` throws internally has no `?` in the try body at all, and a
fused `?` raises through the same `ErrorHandler` as the interpreter's.
The try body must install a real `Catch` node whose dynamic scope
covers exactly its arms. The same fact is why the machine installs its
own handler unconditionally: syntactic inspection cannot establish
whether a call throws.

### 7.3 The lowering of `try`

A try is a branch whose edge is an error instead of a value. Try-body
steps and with-body steps are ordinary steps of the one machine, each
body in a lexical scope of its own. When the try's value is used, both
bodies end by writing a join cell, and a join step after them reads it
and writes the statement's own target; the join reads what both
bodies' last steps wrote, so it enters the next cycle. A try whose
value only writes variables has each body's last step write them, at
their own types, unless a body binds a target's name where that step
sees it (a `let` of either body or of a try nested in one, or the with
body's `e`): then the join cell, written in the try statement's scope. Each try-body
step carries a generated `Catch` whose handler body is `never()` and
whose role is `CatchRole::Try`: its `action` is a JUMP (`pc <- w`, where `w` is the index of
the with body's first step instead of the machine's `pc <- -1`) and
its `capture` names the `e` cell. At runtime the capture writes the first delivery of each failure
to the cell; at typecheck it unions its bind's inferred throws into the
cell's type after its siblings, so the union is exact and a step that
cannot throw contributes ⊥. (A handler-side write `e_c <- once(e)` was
tried first and failed: the connect aliased the cell to the first
arm's frozen bind cell, so a second arm's different error type was
refused, and `once`'s return cell is unresolved when the with body
typechecks.)

Nesting composes by step ownership: a step carries the jump handler of
every `try` whose BODY contains its statement, innermost last; a
with-body step carries the enclosing try's handler if any and none
otherwise. The handler is per step but it is only a capture and a jump
— one phantom `Catch` node per try-body step is the cost of a try body
that never fails. After the jump the failed step sleeps and gets
sleep's cleanup.

### 7.4 Completion guards and the handler ledger

`seq` requires two facts before accepting a step: its value fired after
entry, and no error has escaped to the step's nearest handler. An
ordinary reactive expression can raise an error and still produce a
value; that value must not advance a failed sequence.

Each installed handler owns an error-generation counter
(`ErrorHandler::generation`) and a count of errors pending in
descendant handlers (`has_nested_errors`). A raise advances the
generation and increments the pending count along the dynamic parent
chain BEFORE delivery — the interpreter marks it before
`deliver_error`, a compiled `?` before appending to the kernel's
delivery queue — so frame outboxes and cross-top scheduling can delay
the error value reaching the catch but never the guard observing the
raise. Processing a catch delivery decrements the pending count; a
rethrow raises its new delivery before acknowledging the original, so
the sequence never sees a false gap while errors move outward. A
nested ordinary catch inside a step can consume its own error without
aborting the sequence.

The lowering wraps each step expression, let initializer, connect RHS
and `until` condition in a compiler-only `SeqGuard` (`node/error.rs`),
and each issued call inside its snapshot select in another. The guard
records its handler's generation on activation, holds bottom until the
first FIRED production after activation, then passes every production
(an arm's nested continuation must keep routing on stale cycles). A
generation change produces bottom and latches failure until sleep; the
failed child keeps updating only while nested catches still have
pending errors to drain, its output suppressed. While a nested catch
drains, a running guard holds its output too, and a fire in that time
passes, as fired, once the drain ends with the generations unchanged. A
catch that sleeps or is deleted gives up the raises it has not received,
so no enclosing guard waits on them. So a failed step cannot
schedule the next pc, run its completion writes, issue a generated
connect or publish the block result, and the handler's reset never
competes with a queued advance. In a try-body step the nearest handler
is the jump handler, whose generation advances at the raise, and
unlike a user `catch` it always LEAVES the region, so the latch is
never a wedge. The guard is a fusion boundary; its child fuses
normally, and there is no rollback of effects the child already
performed.

The machine's handler body is a compiler-only `Rethrow` over the
existing `?` node: it forwards the catch bind's inferred error type
without adding another `ErrChain`, and a sequence that throws nothing
leaves that input bottom — it neither acquires a throws type nor
raises an unhandled-error warning.

**Multiple errors from one step** (two `?` in one block both raise in
the same cycle): the rethrow runs for every error that reaches the
machine's handler, and the abort action runs ONCE, after the failed
step's errors have all been delivered — the catch counts fresh
deliveries (standing values and activation replay are not deliveries),
marks an abort pending on the first, and fires the role's `action` under a
forced init view when the received count matches the handler's
generation and no nested errors are outstanding. The counters span the
handler's lifetime, so sleeping does not turn old deliveries into a
fresh abort. For `try`, `e` is the first error and the rest are
consumed. This is the one place the construct differs from an
exception system, and it is the reactive fact underneath: both `?`
evaluated.

## 8. `seqq`: the queued form

`seqq [trigger] { steps }` is the ordinary machine behind one FIFO
queue; there is no separate evaluator. Requests are dropped by `seq`
while a run is busy; `seqq` queues them, each with a snapshot of the
body's captured inputs taken at enqueue time rather than at step entry.

The preamble (`desugar_queued`) identifies the body's free reads by a
scoped rewrite over the current environment — nested binds, patterns
and lambda parameters respected, qualified names included, trait
method dispatchers, function-typed bindings and every name a call's
function position spells left as static call targets, since a call
through a projection of the request tuple would resolve dynamically and
never fuse — and projects them
out: every trigger samples ONE tuple of external captures and is paired
with it, never separate queues of independently updating captures. The
captures are read directly into the request tuple with no `hold`
wrapper: whenever any capture is absent (not yet produced or currently
bottom), the request sampler (`BinOp::BankedSample`) banks each trigger
value in a pooled FIFO until every capture is present, matching `seq`.
Waiting requests share the next complete external snapshot, retain their
own trigger values and run in arrival order; exact arrival-time external
snapshots require present inputs. Mailed payments retain their request and
captures until received, including across a sleep; a new seq birth
clears the debt. The body reads its captures as tuple
projections of the dequeued request, an `until` condition's included
(§5). The variables under a `live(e)`, address-taking and variables the
body writes stay LIVE (read-modify-write
state must see its own writes across requests): a direct write target
is never redirected into a snapshot, and a capture the body writes
through a function it calls is a `SeqCapture` the analysis sets live
from the steps' summaries (`dependency_summaries.md` §4), which a step
still reads through its entry snapshot, as `seq` reads a variable. A
variable the body's own text lends by `&mut` counts among those writes
(`SeqMachineExpr::lent`). A dereferenced write otherwise uses the queued
reference handle and makes no capture live: a reference's target is a
value no analysis knows in general, so a body that writes `*r`, `r` made
outside it, and reads the target by name reads its snapshot; reading
through the reference (`*r <- *r + 1`) is live (Eric 2026-10-22).
Pins: `seqq_ref_write_reads_live_only_through_the_ref`,
`seqq_lent_variable_makes_derived_capture_live`.

The queue is `core::queue` clocked by a credit variable: one initial
credit starts the first request; each block output returns one; an
abort returns one after all the run's errors have reached the handler
and been rethrown (multiple errors cannot release extra requests, and
the captures stay pinned throughout delivery). Neither a standing
output nor an intermediate step releases a request. The credit
variable is separate from the activation latch, so sleep and wake
cannot suppress the initial credit by preserving a connect target's
old value. A taken `with` branch is not an abort: the run continues
and returns its credit at completion; an abort from the with body is
the machine's abort.

A new birth pays one credit, the activation's. The credit a previous run
wrote as its step completed lands while the step sleeps and never reaches
it (`design/sleep_and_wake.md`, Seq machines: a `let` entered under a
born view does not raise such a write again): a second credit
would hand the next request to a busy machine, which drops it.

A nested `seq` inside `seqq` drops queued external-value redirects when
its body is rewritten, so its steps snapshot external variables at their
own entry. Trigger-value redirects and local cells stay tied to the
enclosing request. `Redirect::Capture` distinguishes queued external
values from `Redirect::Snapshot`, which preserves the request trigger.

## 9. `abort` and `flush`

```graphix
seq go; abort(cancel) { .. }
seq let c = go; abort(sys::time::after_idle(duration:10.s, c)) { .. }
seqq request; abort(skip); flush(cancel) { .. }
```

**The abort event is an initial step.** The expression is asleep while the
machine is idle and is born again when a run starts, as a step is at
each run's entry (its select carries `CFlag::RunEvent`, which the
lowering asks for with an attribute no source can spell), so a timer
in it times every run: `abort(sys::time::timer(duration:10.s, false))`
is a ten second budget per run. Only its fires AFTER the entry cycle count. A
value standing at entry, and a fire that happened between runs (which
the fire tracker re-raises at entry), belong to no run and are dropped;
there is nothing to bank. The expression reads everything live except
the trigger's name, which is this run's trigger: the snapshot cell
under `seq` (so a busy-dropped trigger does not restart an
`after_idle` over it), the dequeued request under `seqq`. A nested seq's
clauses are its own machine's: a call in them is not issued with the
enclosing step, whose issue covers only the nested trigger.

**An abort is silent.** The run stops where it is, the block's value
does not fire, nothing is raised to an enclosing handler, and a `try`
around the current step is not taken: a with body that produced a
fallback would continue an aborted run. Whatever must be undone is
written outside the seq on the same event (`busy <- cancel ~ false`);
the levels a ceremony drives already live there (§5). The steps'
`let`s keep their values until the next run rebinds them, so a `Proc`
bound by a `let` stays alive: a child that must die with the run is
written to a variable outside.

**`seqq`.** `abort` ends the current run and returns its credit, so the
next queued request starts. `flush` is an abort that also empties the
queue; a request arriving with or after the flush is kept. The flush
source is evaluated outside the run gate and remains active between
runs, so the queue clears even during handoffs between short runs:
`Queue` cancels any in-flight release below the flushed floor and
returns its credit, and the flush's abort gates on `!#seqidle`
(`#seqrunning`) rather than `armed`, so a flush firing in a run's entry
cycle aborts the entering run too (unlike `abort`, which still skips
the entry cycle). No pre-flush request survives a `flush`. A timer in
`flush` runs between requests instead of being reborn for each request.
A flush
that reads the run's request reaches the queue a cycle late through a
variable, so it carries the number of requests that arrived before its
cycle (`#flush_before`), cancels any same-cycle `#seqqinput` handoff
(`#seqgook` / `#seqflcancel`) returning its credit, and the queue
numbers its arrivals and drops only those below it.

**The lowering.**

```graphix
let edge = uniq(idle);
let mut armed = false;
armed <- !edge;                             // true from the cycle after entry
let ab = filter(select edge { true => never(), false => <expr> }, |x| x ~ armed);
catch(e) ..;
ab;                                         // SeqAbort: fails the run
```

`uniq` keeps a same-arm re-match from re-emitting the expression's
standing value at each `pc` transition. The machine's `Catch` takes the
event as its action's `manual` event (`node/error.rs::CatchAction`): a fire marks the abort action pending without an
error delivery, so the action (`pc <- -1`, the `seqq` credit) still
runs ONCE when an error and an abort meet, under the same
received-equals-raised rule as §7.4.

The abort must win the cycle it fires in: a step completing in that
cycle would queue its `pc` advance behind the reset and resume a dead
run. A block updates its catches after the children they cover, which
is too late, so the compiler-only `SeqAbort` node
(`node/error.rs::SeqAbort`) sits before the machine's select and
advances the MACHINE handler's generation when the event fires. Every
`SeqGuard` holds its machine's handler beside its nearest one (a
try-body arm's nearest handler is its jump; `DynNode::machine` marks
the machine's, found once at compile time), and fails on a change in
either. A guard that activates in the abort cycle itself is born
failed (`ErrorHandler::aborted_in`). For `flush` the event is also
read ungated by `core::queue` as `#flush`, or carried through
`#flush_before` when it depends on the dequeued request. Clearing needs
no running body and no returning credit; the queue clears before it
pushes and before it releases.

## 10. Costs

One cycle per async completion and per read of an earlier statement's
write; a cycle is well under
a millisecond in release (a text key is 0.17ms end to end at 5.4k
lines), so a six-step ceremony adds about a millisecond to work that
takes seconds. An abort clause costs a `uniq`, a `filter` and one
compiler node per machine, and nothing per step. A taken with branch costs the failed step's drain (one
cycle per extra error that step raised) plus the jump. The machine is
longer than the `~` chain it replaces — it does not save typing; the
keyword earns its keep as the surface in §2.

## The rules in brief

- **`seq` / `seqq`** (`design/seq_blocks.md`): `seq [trigger | let pat = trigger] { stmt* }`
  desugars to a machine node (`node/seq_machine.rs`: busy-drop, calls
  issued once per entry over an argument snapshot); every statement is
  a step and a passed step sleeps, so a `let` keeps its step's value;
  each later step snapshots the local lets it reads at its own entry;
  a `let` of one name to a lambda literal binds the lambda itself, so
  calls through it resolve statically (its assertions are the build's).
  A step's entry snapshot, the projection of it a read takes, a
  step's value and a `seqq` request's capture are written by nothing, so
  a read of a generalized binding through them carries its scheme
  (those forms only, what the program
  wrote inside them judged as outside a seq; a capture is typed by its
  live read, `SeqCapture::scheme`), read at the step's entry or the
  request's enqueue as ever; a step's `let mut` is monomorphic at its
  binding; a holder with a call part stays generic in its step just as outside.
  A statement starts in the first cycle its predecessor's effect can
  be seen: the next step enters in the cycle its predecessor completes
  unless it reads or writes a variable a pending write targets, by the
  post-resolution dependency summaries (`design/dependency_summaries.md`,
  `analysis::plan_machines`, per instance): a callee's writes count, an
  interface pair is one variable, a
  read or write through a reference or a call with no static target
  counts as every variable; `until` and `try` follow the same rule.
  Entering a step is its birth for the run (`View::Step`: constants fire,
  the builtins in it are reborn) with the machine's fire tracker
  (`node/wake.rs`, which serves the seq machine's world alone: a body
  outside it is bind-driven, `design/bind_driven_bodies.md`). A call a
  step issues is a fresh frame at each run
  (`SeqGuard`, `wake::FreshFrame`): at its issue everything it reads that
  stands, its callee's captures and a callee it binds included, is
  delivered fired, and its callee's body, slept since the last run, is
  born again with the step (builtins reborn, an async one holding no
  answer; lets take their initializers, with a `let mut` binding whose
  initializer is bottom resetting to bottom at step birth, while a
  catch's binder, which has none, keeps its last value;
  selects forget their entry history); what the callee captures keeps its
  value, an event's last fire included. A bound callee whose function value is bottom then is
  born so when the function returns (`node/callsite/feeds.rs::Unborn`), as is a
  call in the callee meeting a bottom function at its birth; replacing a
  dynamic call's function value while the step is still pending retires
  the old instance and re-issues the step on the replacement under
  `View::Birth` and a fresh frame (`CallSite::step_due`). A call
  outside a seq is never born again.
  A `{ .. }` statement issues its statements together with local lets. `until`,
  `try { .. } with(e[: T]) { .. }` (the error branch; `catch` is refused
  in a seq body outside lambda literals). A step completes on a FIRED
  production after its entry, never on a standing value. A step sees the
  world as it stood at its entry: every variable the seq's own text
  reads (lambdas written in it included, a nested seq excepted, which
  takes its own) is sampled together, at the step's entry (`seq`) or at
  enqueue (`seqq`). The whole snapshot waits for every named variable,
  including untaken arms and uncalled lambdas: an absent variable delays
  reading the present ones until it arrives, as an issued call's
  arguments do; a callee's state and captures stay live (the rule is
  lexical), a read through a reference (`*r`) reads its target live,
  and `live(e)` reads `e`'s variables live (a call whose argument reads
  live, a pattern bind of a live scrutinee included, is issued again at
  each fire of that argument; a nullary call is issued on the entry clock
  as any call is): those are the ways a step waits for the world to change (`until live(ready)`; an `until` with
  no `live` part, no dereference and no call warns). `seqq` queues triggers
  with captured values. Each request retains its own trigger while
  waiting for absent captures; waiting requests share the first complete
  external snapshot and keep their arrival order. A capture a step writes, a callee's write
  included, is live (`SeqCapture`). `seq t; abort(e) { .. }` ends the run when
  `e` fires: silent, past any `try`, and it wins the cycle it fires in
  (the compiler-only `SeqAbort` node fails the machine's guards before
  the machine updates); `e` is an initial step, asleep between runs and
  born at each run's entry (`CFlag::RunEvent`), and only its fires after
  the entry cycle count. `flush(e)` (`seqq` only)
  also empties the queue: requests still waiting for a capture
  included, numbered by arrival (`queue`'s `flush_before`); its source stays active between runs and the
  queue sees its ungated fires; only its abort of the current run is gated.
  A machine resets to idle in its handler's
  `sleep()`: a run does not survive its arm's sleep, and a `seqq`'s
  handler owes its queue the aborted run's credit, paid at the wake
  (`CatchRole::Machine::clock`). `--expand` prints the
  machine and each instance's step boundaries. Every name a lowering
  binds starts with `#`, which no source can write (`is_lowered`,
  `Expr::is_lowered`): an error's chain records no frame for an
  expression a lowering built and prints no snippet naming one, and a
  write a lowering built gets no declaration hint. `range(i, j)` is
  the integer builtin (`` `RangeError ``).
