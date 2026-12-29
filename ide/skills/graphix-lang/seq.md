# `seq` and `seqq`

Beyond the syntax and the rules in `SKILL.md`.

The trigger is any expression. `seqq sys::time::after_idle(duration:250.ms,
key) { .. }` runs once per burst of presses, not once per press.
`seq let c = e { .. }` names the trigger's value for the body (and
`seq let mut c = e { .. }` / `seqq let mut c = e { .. }` makes the
trigger binding mutable) and nothing after it; `seq let {x, y} = pt { .. }`
destructures. Under `seqq` it is
the value that queued the run, including requests waiting for absent
(uninitialized or bottom) captures: a `seqq` request waits on a bottom
capture just as `seq` does. Each request retains its trigger; waiting
requests share the next complete external snapshot and run in arrival
order.
`seq let c = (*r)$ { .. c.f .. }`
is how a nullable reference is consumed; `(*r).f` is refused.

```graphix,cases
no "does not contain null" let v = {f: 1}; let r: [&{f: i64}, null] = &v; (*r).f
```

`seq go; abort(cancel) { .. }` ends the run in progress when `cancel`
fires: silently (no value, no error, a `try` is not taken), and the next
trigger starts fresh. The event is the run's first step, asleep between
runs: `abort(sys::time::timer(duration:10.s, false))` is a budget per
run, and a fire while idle aborts nothing. It reads the trigger's name as
this run's trigger (`seq let c = go; abort(sys::time::after_idle(d, c))`).
Nothing is undone: clean up outside on the same event (`busy <- cancel ~
false`), and write a child that must die with the run to an outer
variable, not a `let`. Under `seqq`, `abort` starts the next queued
request and `flush(e)` (after `abort`, `seqq` only) also empties the
queue. Its source stays active between runs, cancels any in-flight queue
handoff, and aborts an entering run even in its entry cycle (unlike
`abort`, which skips the entry cycle), so no pending pre-flush request
survives a `flush`. A timer in `flush` therefore keeps running between
requests. A seq whose select
arm sleeps mid-run is idle when it wakes.
A sample (`~`) drops its banked trigger on sleep as well as when a step
is born for a new run; an unpaid trigger from a slept arm or aborted run
cannot fire on wake or complete the next run.
A select in that step also starts fresh entry history: its arms are born
on their first selection in each run, even after an asynchronous wait.

A nested `seq` inside `seqq` takes its own entry snapshots of external
variables. It retains the enclosing request's trigger and local bindings.

A busy flag set on a trigger, a call sampled on that trigger, and the
flag cleared on the result is a seq written by hand, three statements
apart:

```graphix,fragment
busy <- go ~ true;  let r = f(go ~ x);  busy <- r ~ false;     // never this
let r = seqq go { busy <- true; let r = f(x); busy <- false; r }   // this
```

`seqq` when the result must track the latest input (a dropped trigger
would leave `r` aligned with a stale `x`); `seq` when a re-trigger during
a run is noise. Debounce the trigger when a burst should cost one run.

An effect that follows a change takes the change as its trigger. A
state write and a separate "go" pulse are two statements someone must
keep paired, and the effect reads the state later, not the value that
caused it:

```graphix,fragment
book <- upsert(book, x); save <- ev;      // never this, at every writer
let mut edit = never();  book <- edit;    // this: writers do `edit <- upsert(book, x)`
seqq let b = edit { write(path, b)? }
```

To gate a seq on a nullable, put it in the trigger, sampled by the
event: `seqq let (dir, b) = edit ~ (d$, edit) { .. }` runs once per
edit, and an edit made while `d` is null is banked and paid when `d`
arrives. The bare tuple `(d$, edit)` also runs at every change of `d`,
re-saving the last edit (a tuple fires when either part does). A `d$`
in a step stalls the run instead, and a stalled `seqq` queues every
later trigger forever.

A statement starts in the first cycle its predecessor's effect can be
seen: `let a = f(); let b = g(a)` issues `g` the cycle `f` produced;
`n <- n + 1; publish(n)` publishes the NEW `n` (a cycle later);
`a <- x; b <- y; let s = a + b` lands both writes in one cycle. The
compiler follows calls into the functions they reach: a call waits for
an earlier write only when its function reads it, and `put(5); let s =
b`, where `let put = |v| { b <- v; v }` writes the `b` it captured,
reads the new `b`. A read
or write through a reference (`*r`), or a call through a function value
the compiler cannot resolve, counts as touching everything and costs a
cycle; a block is the override. `until` and `try` follow the same rule.
A passed step is asleep: a `let` keeps the value its step produced. A
step completes when it produces a NEW value after its entry, never on a
value standing from an earlier run; a step that reads a level takes it
as it stands at entry (under `seq`; `seqq` captured it with the
request) and waits for it if absent. Each later step snapshots the
seq-local `let` values it reads, so `v ~ x` can fire at each step's
entry regardless of whether the planner placed it in a later cycle. A run whose last write targets its own trigger ends
before the write lands, so the write starts the next run.
A step whose value never fires stalls the run: `never()`, a select
whose arms are connects (`select err { `Admin(m) => note <- m }`), a
call to a function whose body ends in a connect (`|v| b <- v`). Put the
connect outside, `note <- select err { `Admin(m) => m }`, or end the
function with a value, `|v| { b <- v; v }`. The two
branches of a `try .. with` must have one type; end both with `null`
when they are only effects. A seq inside a step is a step: with
no trigger it runs at every entry of its statement and the outer step
waits for it (two cycles over inline). With a trigger, it runs at its
step's entry if the trigger fired since a step of the seq last read it,
before this run included: a step is owed the fires it missed, once (a
select arm is owed nothing). Otherwise it waits for the trigger's next
fire, in every run: one triggered on a level that stands (`seq let c =
cfg { .. }`) runs in the first run and stalls every later one. Read a
level as a step, `let c = cfg`.
**Waiting for the next event of a stream is `await(e)`**, a step of its
own: `let r = await(lines);` (or a bare `await(e);`). A step that reads
a variable completes at once on the value it holds, which for a stream
is the event before: after a request is written, `let r = lines`,
`live(lines)` and `once(live(lines))` all read the last reply. `await`
completes on the first fire of `e` since the run started that no earlier
step of the run read: one that arrived while an earlier step worked is
taken at once, one from before the run or between runs is waited past,
and two awaits in a row take two events. A value the function a step
calls makes of constants alone (a default, a literal) is new in every run
and taken; one that reads what stands is as old as what it reads, a
builtin's answer included (`json::read(rep)$`, `rand::pick([rep])`).
**A write is a new event**, however old the value: in the function a step
calls, `let mut t = never(); t <- rep` writes the reply that stood as the
call starts, and `await(t)` takes it. Await `rep`, or `let t = rep`, not
a written copy. The same goes for what a builtin gives in a later cycle
than its input fired in: an element of `array::iter` or `range`, a value
out of a `queue`, an async answer, a timer's tick. It
holds one event: where every
event matters, make the stream a `seqq`'s trigger. Nested in a larger
expression it is refused; a step that is a bare `live(v)` is warned of,
since it waits for nothing.

```graphix,cases
ok let t = 1; let ev = 1; seq t { let r = await(ev); r }
ok let t = 1; let ev = 1; seq t { await(ev); let r = try { let a = await(ev); a } with(e) { 0 }; r }
no "write it as a statement of the seq" let t = 1; let ev = 1; seq t { let n = await(ev) + 1; n }
no "as a step of a seq block" let ev = 1; await(ev)
no "keyword" let await = 1; await
```

A builtin under `live` is owed missed fires too: `until live(ready);
live(count(ev))` counts an `ev` that fired while the `until` waited.
A step reads what it names plainly once, at its entry, so `let a =
slow(ev); let b = await(ev)` takes an `ev` that fired while `slow` worked,
and `live(count(ev))` there counts it. A fire the step awake at the time
read, under `live` or in a function it called, is not a missed one: after `until live(wait(0))`, with `ev` read
inside `wait`, `live(count(ev))` is owed none of the fires `wait` saw.
An untaken arm of a `select` written in a step (or an unreached step or
untaken arm of a nested `seq`) does not spend an event read under `live`
(or a capture of a function it would call): the event stays owed to
another arm or a later `await`/`live`, and once taken there the sleeping
arm or nested `seq` does not receive it again on the next run. A plain
name in an untaken arm is still taken at step entry as part of the step's
snapshot.
A called function reads all of its captures as a whole while the step
runs, including any named only in an untaken arm of a `select` inside the
function.
Between the arms and guards of one select in a step: within a run each is
owed the fires made while it was not taken, also one another arm read, so
a level that changed meanwhile reaches the arm taken again. The next run
owes them only what none of them read: `select go % 2 { 1 =>
live(once(ev)), _ => live(once(ev)) }` takes a new `ev` in every run.
It counts the fire that ended the `until` only where it starts in that
same cycle and reads the fire live, as it would reading `ev` by name.
`graphix --expand` shows the machine.
`range(i, j)` is the integer sequence builtin (throws `` `RangeError ``).
