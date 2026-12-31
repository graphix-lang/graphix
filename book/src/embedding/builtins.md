# Writing Built in Functions

As mentioned in the introduction you can extend Graphix by writing
built in functions in Rust. This chapter will deep dive into the full
API. If you just want to write a pure function see the
[Overview](./overview.md), or better yet the
[Creating Packages](../packages/creating.md) guide.

Most users should create a [package](../packages/overview.md) rather
than using these traits directly. The `defpackage!` macro handles
registration and module setup automatically. This chapter is for
understanding the internals.

In order to implement a built-in Graphix function you must implement
two traits,
[`graphix_compiler::BuiltIn`](https://docs.rs/graphix-compiler/latest/graphix_compiler/trait.BuiltIn.html)
and
[`graphix_compiler::Apply`](https://docs.rs/graphix-compiler/latest/graphix_compiler/trait.Apply.html).
See the rustdoc for details. These two traits give you more control
than `#[builtin]` in the overview or `EvalCached`/`CachedArgs` in
[Creating Packages](../packages/creating.md#keeping-state-evalcached).
Let's look at the simplest possible example.

## Understanding The Once Function

The `once` function evaluates its argument every cycle and passes
through one and only one update. The `update` method is the most
important method of `Apply`. It is called every cycle the node is
awake, and it returns a `TagValue` every time: the value the node
holds and whether it is new this cycle. A node `Fired` this cycle, or
holds a `Stale` value from before, or has no value at all
(`FreshBottom`, `StaleBottom`). `once` passes its argument's first
`Fired` through and is `Stale` from then on. Consider the example
program,

```graphix
let clock = sys::time::timer(duration:1.s, true);
println(once(clock))
```

We expect this example to print the datetime exactly one time. The
clock created by `sys::time::timer` ticks once per second forever: the
built-in asks the
[`GXRt`](https://docs.rs/graphix-compiler/latest/graphix_compiler/rt/struct.GXRt.html)
for a timer (`ctx.ref_var` records that the toplevel node
`let clock = ...` depends on the timer's event, and `ctx.rt.set_timer`
schedules a cycle a second from now).
When the timer fires, the approximate sequence of events is,

- `let clock = ..`: the toplevel `Bind` updates its right side
    - `sys::time::timer(duration:1.s, true)` finds its event and returns `Fired(DateTime(..))`
    - the bind delivers `clock`'s new value to the event, and the
      runtime schedules what reads `clock`
- `println(once(clock))`: the toplevel `CallSite` updates its argument
    - `once` updates `clock`, which returns `Fired(DateTime(..))`
    - it is `once`'s first `Fired`, so `once` returns it `Fired`
    - `println` prints the datetime

At the next tick `clock` fires again, `once` returns its value `Stale`,
and `println` does not print.

## Implementing Once

```rust
use anyhow::Result;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, Effect, ExecCtx, Node, Scope, TagValue,
    expr::ExprId, image::ImageBuf, typ::FnType,
};
use graphix_package_core::{bottom_of, seam_tick};
use netidx_core::pack::{Pack, PackError};

#[derive(Debug, Default)]
struct Once {
    // whether the one update has passed
    done: bool,
    // the result slot `update` lends to the caller
    out: TagValue,
}

impl BuiltIn for Once {
    const NAME: &str = crate::sig::core_once::NAME;
    // it keeps state across invocations
    const EFFECT: Effect = Effect::Sync;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved_typ: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Once::default()))
    }

    // restore what `image_encode` wrote; the result slot is never imaged
    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        _from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        Ok(Box::new(Once { done: bool::decode(buf)?, out: TagValue::phantom() }))
    }
}

impl Apply for Once {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.done.encode(buf)
    }

    fn update(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        from: &mut [Node],
    ) -> &TagValue {
        let crate::sig::core_once::Args { v } = crate::sig::core_once::args_mut(from);
        let x = v.update(ctx);
        if self.done {
            return self.out.ride();
        }
        if let Some(bottom) = bottom_of([x.tag()]) {
            return bottom;
        }
        match seam_tick(x) {
            Some(tv) => {
                self.done = true;
                self.out.set(tv.clone())
            }
            None => self.out.ride(),
        }
    }

    // sleep is a pause: the latch is kept across it
    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    // a seq step entered for its next run is a birth: forget the update
    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.done = false;
        self.out = TagValue::phantom()
    }
}
```

The `BuiltIn` trait is for construction. It declares the built-in's
name, and `update` reads the argument nodes by name: `crate::sig` is the
module the package's build generates from its Graphix source, with an
entry for each built-in holding its `NAME`, an `Args` struct with a
field a parameter (`args_mut(from)` destructures the node slice) and
each parameter's `index` (`from[a::v]` after `use
crate::sig::core_once::index as a;`). No built-in writes a literal
argument index. The function's type is declared once, in the interface of the
module that binds it, and the binding names the built-in:

```graphix,sig
val once: fn(v: 'a) -> 'a;
```

```graphix,fragment
let once = 'core_once
```

A binding no interface declares writes the type on its lambda instead,
every argument and the return annotated: `let once = |v: 'a| -> 'a
'core_once`.

A builtin is bound only in the source of a package: the signature
written for it is trusted, so a program that binds one in its own text
is refused, and calls it by the name its package gives it. An embedder
that registers builtins without a package compiles its programs under
`CFlag::BindBuiltins`.

The `init` method is called when the built-in is instantiated at a
call site. It receives the compile context, the concrete function
type, the lexical scope, the argument nodes, and the top-level
expression id. In this case we don't care about any of that
information, but it will be useful later. `EFFECT` says what the
output depends on (`Sync`: the same cycle, with state kept across
invocations), and `image_encode`/`image_decode` write and restore the
state `init` built when the session is cached as an image.

The most important method of `Apply` is `update`. `once` reads its
argument through the seam helpers of `graphix_package_core`, the raw
`Apply` author's API. `bottom_of` takes the tags of the values the builtin consumes and,
when any is bottom before the latch, gives the bottom to return in place
of a ride; once `once` has latched (`self.done`), it rides its latched
value even if the input later goes bottom. (A builtin whose output *can*
be eclipsed by bottom after holding a value should wrap its output slot
in `graphix_package_core::Resident` so recovery emits `Tag::MOVED`.)
`seam_tick` is `Some` only for a `Fired` delivery, the event
that advances a builtin's state; `seam_value` is `Some` for any
delivery holding a value, fired or stale, for an argument read as
configuration; `seam_arg` updates an argument node and returns its
value and how it fired, a `Tag`. Every argument is updated every cycle,
before any early return.

A `Fired` value may be an old event: a step of a `seq` that calls a
function delivers what stands outside it `Fired`, marked as caught up,
and `await` waits past what is so marked. `once` hands on the
`TagValue` it was given, mark and all. A built-in that computes a new
value from an argument keeps the argument's tag,
`TagValue::tagged(result, tv.tag())`, or the `join` of the tags when it
has several. `TagValue::fired` makes a new event, and is for one that is
the built-in's own: a timer's tick, a reply from the network.

`sleep` is called when the node's select arm is unselected, and sleep
is a pause: values and other semantic state are kept, so the node
resumes from them when the arm wakes, and a wake starts nothing an
argument did not ask for. A wake is not an event, and neither is the
first update of a node in a select arm, a callback or a function entered
after the program starts: the arguments' standing values arrive `Stale`,
constants included, so `seam_value` has them and `seam_tick` is `None`
until one fires. A builtin that advances on events does nothing there
until an argument fires. A `Stateless` builtin computes from its
arguments at every update, whether they fired or stand, and gives the
result `Fired` when one fired and `Stale` otherwise: a standing
argument's value may have changed with no event while the builtin's arm
slept. A builtin aborts an operation in flight that
it cannot pause and keeps its last result: the wake does not issue the
call again (a call that is not cancel-safe, a stream read for one,
finishes instead, and nothing answers it: a reply made after a sleep is
dropped, or handed to `EvalCachedAsync::reclaim`, which gives a read's
bytes back to the stream). Only an event source clears
its output to `TagValue::phantom()`, since its output is its last
event. `reborn` is called before an update that follows a sleep and is
a birth, a seq step entered for its next run or a call it issues: that
is where `once` clears its flag and an async builtin drops its last
answer, as a new one would hold nothing.

## Higher Order Functions

Now for a built-in that takes another Graphix function as an argument.
The simplest example in the standard library is `array::group`, `Group`
in `stdlib/graphix-package-array/src/lib.rs`; read it beside this
section.

This implements `array::group`, which given an argument, stores that
argument's updates internally, and creates an array out of them when
the predicate returns true. Its type is

```fn(v: 'a, f: fn(len: i64, x: 'a) -> bool throws 'e) -> Array<'a> throws 'e```

For example,

```graphix
let n = range(0, 100)$;
array::group(n, |_, n| (n == 50) || (n == 99))
```

`range(0, 100)` updates 100 times from 0 to 99. The `array::group` will
create two arrays, one containing `[0, .. 50]` and the other
containing `[51, .. 99]`.

The implementation needs a call of the predicate in the graph: a call
site node, which handles late binding, optional arguments, default
arguments and the rest. `genn::Callback` builds one and owns it. Its
`init` makes it from the predicate's resolved function type and a name
for each argument:

```rust,ignore
let pred = genn::Callback::new(ctx, &scope, &mftyp, &["n", "x"], top_id)?;
```

`Callback::new` binds a private variable for each argument and one for
the function, and builds the call over them. (`Callback::through` calls
the function a binding the builtin already holds, and
`Callback::of_value` a function value known when it is built.) From
then on the builtin drives it:

- `feed_fn(ctx, tv)` hands it the function, every time the function
  argument (`from[a::f]`) produces: functions are late bound, so the
  function a call reaches may change, and the call site follows it;
- `feed_arg(ctx, i, tv)` delivers argument `i` for this cycle;
- `update(ctx)` updates the call and returns its production, which
  fires when the predicate answers: maybe this cycle, maybe later, maybe
  never;
- `typecheck0`, `refs`, `sleep` and `delete` are forwarded from the
  builtin's own.

### Typecheck

An `Apply` has two typecheck hooks, both with defaults that do nothing.
`typecheck0(ctx, from)` runs once the argument nodes have typechecked;
a builtin that generated nodes (the predicate call site above)
typechecks them here. `typecheck1(ctx, from, resolved)` runs after
static resolution with the call site's resolved signature, and it is
where a builtin learns the types it acts on: a callback's signature, an
element type, a cast target.

#### Type-directed builtins

A builtin whose behaviour depends on a type the program chooses, such as
`str::parse` or `json::read` choosing what to decode, declares that type
`Concrete` in its `.gxi` `val` signature (written once; the `.gx` binding
just names the builtin):

```graphix,ignore
// mod.gxi
val parse: fn<'b: Concrete>(s: string) -> Result<'b, `ParseError(string)>;
// mod.gx
let parse = 'str_parse
```

The type checker then refuses every program in which `'b` is not fully
known where it settles, at the call or inside a function that is never
called, and a generic wrapper (`let p = |s| str::parse(s)`) carries the
requirement to its own callers. The builtin's `typecheck1` only extracts
the type with `data_target(&ctx.env, Some(resolved))`. It never refuses: a
program that type checked has a known type there.

#### Builtins that wrap a function

A builtin that takes any function and reads its signature, such as
`queuefn`, declares that parameter's type `Function` in its `.gxi` `val`:

```graphix,ignore
// mod.gxi
val queuefn: fn<'a: Function>(?#count: [&mut i64, null], #clock: Any, f: 'a) -> 'a;
// mod.gx
let queuefn = |#count = null, #clock, f| 'core_queuefn;
```

The type checker refuses every program that passes something else
there: a value that is not a function, a function with a variadic
argument or a defaulted label (the wrapper's generated call passes every
formal and no more), or one whose type stays unknown. The builtin's
`typecheck1` reads the signature from the resolved
argument (through type references) without refusing.

### BindIds and Refs

`BindId` names a variable. The
[`Event`](https://docs.rs/graphix-compiler/latest/graphix_compiler/struct.Event.html)
holds this cycle's deliveries in `variables`, indexed by it: a variable
that updated this cycle has its `TagValue` there. A `Callback`'s
arguments and function are variables of its own, and its call site's
argument nodes are references to them, so feeding an argument is
delivering to its variable (`args()` lists their ids, for a builtin that
writes one for a later cycle with `ctx.rt.set_var`).

### The store, refs, delete

When a call site is initialized for the first time, or a select arm
wakes from sleep, it needs the current value of every variable it
depends on, so the runtime keeps the current value of every variable
in its store. A value read from the store is `Stale`, a value and no
event, except in the program's first cycle, where it reads `Fired`. A
builtin that sets a variable itself never writes
`ctx.event.variables` directly: `ExecCtx::deliver(id, tv, notify)`
delivers this cycle and updates the store (a bottom stands there as a
stale one), where `Notify::Walk` schedules only the current walk's
readers (for a binding read within its own root, such as a callback
argument) and `Notify::Roots` also schedules other roots that read the
binding to update this cycle. `ExecCtx::publish(id, tv)` delivers to
this cycle's overlay alone. Both mark the variable's readers so the walk
visits them (`Callback::feed_arg` and `feed_fn` deliver).

`refs` reports every variable a node depends on, so the runtime can
hand them their values when the node wakes from sleep or a call site
stands up for the first time; a builtin that owns a `Callback` forwards
it.

`delete` removes the node's part of the graph, which changes at run
time: a `Callback`'s `delete` drops its call and releases every
variable it owns. Graphix does this by hand rather than in `Drop`,
which would need every `Node` to hold a reference to the `ExecCtx`.
