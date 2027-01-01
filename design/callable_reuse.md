# Reusing a callable instead of compiling it again

Status: **planned, not built.** Prototyped and measured 2027-01-01, on
`callable-perf` at `3f1f4123c`.
Pins: none yet; "Tests" below says what it owes.
Prototype: `review-2027-01-01/repro/callable-reuse-prototype.patch`, the
runtime change with its counters and a 29-case test. It is for reading and
measuring, not for merging.

## Why

An embedder calls a Graphix function through a callable
(`GX::compile_callable`): a call site of its own, typechecked and fused,
rooted at the runtime. A GUI holds one for each handler of each widget.

When a screen changes, `Child::update` compiles the new widget tree and drops
the old one, and every callable in it goes too (`GX::delete_callable`).
Coming back to the screen compiles them all again. In `~/proj/sirius`, a large
GUI program, that is most of what a screen change costs.

The scoped zonk and the lazy sweep made each compile cheaper. This would do
without the compile.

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

1. **Park.** `delete_callable` puts the node to sleep and files it under its
   `LambdaId`. One lambda may have several parked, since one handler may be
   mounted twice.
2. **Revive.** `compile_callable` takes a parked node for the lambda, if there
   is one, and schedules it to be born again. It gets a new `CallableId` and a
   new answer id, so a late call through the old handle is refused, as now.
3. **Evict.** A parked node is deleted when its definition leaves
   `ctx.lambda_defs` (`Lambda::delete`, `BodyShared::release_held`) and when
   its dynamic module load retires. Not when the definition's last reference
   drops: the parked node holds one.

The embedder's side does not change: the GUI and the TUI go on compiling and
dropping.

**The rule: nothing a program computes may tell a revived callable from a
compiled one.** What the callback captures keeps its value either way. What is
inside it starts afresh either way.

## Traps

Both were found by running the prototype.

- **The arguments must be stood at bottom.** `delete_callable` removes the
  arguments' stored values. A reference whose variable is gone keeps its last
  value, so a revived node fired the last press again at each mount: in
  Sirius, a button that adds one laser added another on each return to the
  screen. The prototype stores a stale bottom for each argument when it parks.
- **A `catch` must not fire again.** Its binder has no initializer and keeps
  its last error, and a plain birth (`View::Birth`, which the prototype uses)
  fires every read, so the handler ran again at the mount. Not fixed. A seq
  step's rebirth runs under `View::Step` and leaves such a binder stale: try
  reviving that way first.

## Which bodies may be parked

A rebirth is right only if every node resets itself. `fresh_blocks.md` chose
to build again for that reason: no node of the last life is left to reset. So
start with a list of node and builtin kinds whose rebirth is pinned equal to a
rebuild, and compile any other body again. A gap in the list then costs time,
never an answer.

The `stateless` fact (`analysis/effects.rs`) is not that list. A sample counts
as async and a write through a reference as state, so it admits 7 of Sirius's
handlers.

## Measured

Time to build the widgets on a return visit, in Sirius, headless; the same
binary with parking off and on:

| Screen | Callables | Compiled | Revived |
|---|---|---|---|
| Design | 130 | 105 ms | 9 ms |
| Colony | 41 | 71 ms | 6 ms |
| Tech | 57 | 60 ms | 8 ms |
| Map | 40 | 53 ms | 6 ms |

The compiled times move with the machine's load: Design took 30 to 108 ms over
the runs. The time from a click to its frame was not measured.

- Reviving all 130 callables of Design took 0.4 ms. What is left is the widget
  tree, mostly its 2,575 `compile_ref` round trips. Asking for a widget's
  references in one message is a separate step, worth trying after this one.
- About 300 callables were parked at the end of a tour of every screen. None
  was scheduled while parked.
- Of the 27 callbacks in the test that compile, 26 answered the same revived
  as compiled, fused and not. `catch` was the one that did not.
- The GUI and TUI suites pass with parking on.

## What it does not help

A first visit, a `fresh` block and a new row of a list make new lambdas, and
each is compiled. The cost of one compile still matters.

## Tests

- The prototype's test, as a fixture: each callback mounted, called, dropped
  and mounted again while its captures change, compiled and revived, fused and
  not.
- A lane in `graphix-fuzz/src/callable.rs` that drops a callable and compiles
  it again between calls, with reuse on and off. They must agree.
- Parked callables go when a list shrinks and when a module reloads.
- Then a soak.
