# `on e { .. }`: a block clocked to one event

Status: built 2026-11-27 (Eric's rulings of that day, D58 in the CR
discussion file; CR `a-language-04`).
Pins: `stdlib/graphix-tests/src/lang/on_blocks.rs`, the unit tests of
`graphix-types/src/expr/seq/on.rs`, `expr::parser::test::on_parses`.

## The rule

```graphix,ignore
on k { n <- n + 1; menu_sel <- 0; `Stop }
on let (x, y) = click { pos <- (x, y) }
```

Everything latches as it arrives, and the block releases the values on
the clock's pulse. `on x { y <- z }` is `y <- x ~! z`.

1. **A read is its value at the event.** Every binding made outside the
   block that the block's text reads is taken as it stands when the event
   fires, each alone. A read with no value yet stops what reads it and
   nothing else, and is never paid later (`~!`, not `~`). A read through
   a reference (`*r`) follows its target, so it is taken at the event
   too, as one sample of the block like a variable's: an arm that wakes
   between two events and a lambda the block writes read the value the
   last event took.
2. **A constant acts once an event, and stands until the next.** A
   connect's right side, a `let`'s value, a select's scrutinee and a
   block's value that read no variable are fired by the event, and so is
   every argument of a call that reads none: each argument a call takes
   is the event's, so a callee driven by one of its parameters runs at
   every event whichever argument its caller wrote as a literal (`on c {
   bump(name, 1) }` as `on c { bump("hits", 1) }`). Each is a cell ahead
   of the block's body (`let #onc = e ~! 1`), as a read's sample is, so a
   constant is exactly a binding that holds it, read at the event: an arm
   that wakes between two events finds it standing, whether or not an
   event ever found that arm running (Eric, D79). It also keeps the
   sample out of the text of a call that takes it: a sample among the
   arguments would still feed a fused callee, but `#[native]` judges the
   expression as written and would be refused for a sample the author
   never wrote. What names a binding of the block (a call of a function
   the block defines) cannot stand ahead of the definition and is a
   sample where it is written; so is everything that reads a name in a
   block with a declaration (`use`, a type, a module) below its top
   level. A function an argument is stands as written; it is fired, in
   place, only where the call has nothing else to be issued by.
3. **What the block makes is left alone.** A `let` in the block, a
   pattern bind and the result of an async call the block starts derive
   from 1 and 2, or arrive later, off the clock.

It follows that:

- a binding the block reads and writes is read as it stood before the
  event, since a write lands in the next cycle: `on k { n <- n + 1 }`
  counts the events and does not feed itself;

- the block answers in the event's cycle, which a seq cannot (its value
  comes at least two cycles after its trigger): a key handler is
  `|k| on k { .. ; `Stop }`;
- a call with several inputs is issued once, on the event, with all of
  them: the whole-input rule holds by construction;
- state inside the block is in the clock's domain: `on k { count(x) }`
  counts the events, where `k ~ count(x)` counts every `x`. An
  accumulation that should run between events is written outside the
  block and read in it.

`on` decides when reads are taken; whether state survives the event is
`fresh`'s (`fresh_blocks.md`), and the two nest: `fresh opened { on key
{ .. } }` keeps its state for one opening.

## What converting real code showed

The admin port, the stdlib's Graphix and the book's examples were
rewritten with `on` when it was built (540 hand-written samples, about
170 left). What bit, each a consequence of the rule:

- **A hand sample inside the block does not bank.** `on k { b <- k ~
  late }` lowers to `b <- k ~ (k ~! late)`: the read is the event's
  value like any other, so a value absent at the event is not paid when
  it arrives. `live(late)` keeps the hand sample's meaning. Wrapping a
  handler that leaves one `k ~ v` in place changes that sample silently.
- **A constant is fired by the event, not by a value the block
  computes.** `{ let r = (k ~ sel)$; open <- r ~ true }` opens only when
  a row is selected; `on k { let r = sel$; open <- true }` opens at every
  key. Gate the constant on the value (`open <- r ~ true`), or put it in
  an arm of a select over it, which a bottom scrutinee never takes.
- **A handler with a guard answers once an event.** A guard written by
  hand reads live state, so the handler answered again when its own
  write landed; in the block the guard reads the event's value. The
  states are the same and the answers are fewer (one example went from
  135 answers to 70 for 70 keys).
- **Where the old code banked without meaning to**, a key that arrives
  before the sampled value has ever existed is dropped, where it was
  paid when the value arrived (the browser's cursor before its first
  listing).
- **A call through a field is no call by name.** `pan.handle(e)` reads
  `pan`, so the struct is sampled and the call is made once an event,
  where the hand-written dispatcher was re-issued when the struct fired.
- **A bare constant arm is not fired by the event** and needs nothing: a
  select fires with its scrutinee and gives the arm's standing value.
- **`on` as a word** was a variable in four places in the port and about
  150 lines of test fixtures (a flag that is on or off), all renamed.

## What is and is not the block's text

The seq rule (`design/seq_blocks.md` §5) decides it, and the lowering
shares the seq's rewrite:

- a lambda written in the block reads the event's values too, so nothing
  in the block moves between two events; when that lambda is called
  within the dynamic scope of the `on` block that defined it (directly,
  through a collection intrinsic or trait method, through an annotated or
  unannotated helper, via a labelled argument or a struct field), derefs
  of its own or an enclosing lambda's parameters (`array::map(fields, |f| *f)`,
  `Collection::map(fields, |f| *f)`, `let get = |r| *r; get(&x)`, nested
  closures) are clocked to the event of the innermost block around the
  call and to the lambda's call events (and any enclosing `on`-latched
  lambda's call events) — answering at every event, whether or not the
  reference or an argument of the call fired at it (a place whose path
  stands, a reference a helper makes, a `live` argument), and when late
  rows or arms arrive, riding their last value when the target changes
  in between, and keeping that cached value if a sleeping arm wakes
  between events (re-reading only if a clock fired while asleep) — while
  parameter-independent local-alias derefs (`let q = &v; *q`,
  `let q = r; *q`) are clocked to the defining `on` block's event pulse
  (plus any local rebinding of the reference itself). When the
  lambda leaves the block (returned, written via `<-`, stored in data or a
  widget) and is called outside it, the same derefs stay live;
- a deref in a select arm or a guard of such a lambda is read where the
  lambda binds the reference, so an arm that was not running at the event
  finds the event's value when it wakes, as rule 1 says. It goes no
  further out than the lambda that makes it, so a closure that escapes
  reads as it is called, and an operand that can fail (`*(refs[i]$)`)
  stays in its arm. A place that dangles is then reported in an untaken
  arm too, as it is for a `*r` in the block's own text;
- no event read through what was not running at it: a call over rows that
  arrive later or in an arm of the block that was asleep, and in a lambda
  a reference that an arm which was asleep binds itself, by its pattern
  or a `let`. Such a read takes the target as it stands when the call is
  made or the arm wakes, not as it stood at the event;
- a function called by name is never sampled: the call resolves it where
  it stands, and what the callee reads is its own business;
- a name a `use` in the text imports from outside is read as the path it
  names (`use self::n; n` as `self::n`), in a seq's text too. A function
  it imports stays where the call resolves it;
- a write's target, a `&x` and a `&mut x` reach the variable itself;
- `live(e)` reads `e` where it stands;
- a nested `on` or `seq` block is its own: the outer block samples
  nothing in it, its event and trigger included, and a lambda of the
  outer block called in it reads its parameters at the nested block's
  event, or at the call alone in a seq's step, which an event during the
  run does not run again; a triggerless or
  constant-triggered `seq`/`seqq` inside an `on` block warns, pointing
  to `seq <ev> { .. }`;
- the event itself is held at the event like every other captured
  variable, so it stands until the next event and does not go bottom or
  change between events (or across an arm sleep): in `on k { .. }` reads
  of `k` are sampled on `#onk`, and `on let pat = e { .. }` binds `pat`
  to `#onk ~! #onk`.

## What is refused

- `catch` in the block: its handler runs when an error is raised, not at
  the event. It is written around the block, where a `?` in the block
  raises to it.
- A dynamic module in the block, as in a seq.
- `until`, `try .. with` and the `abort` and `flush` clauses: they are a
  seq's.
- `on` is a reserved word.

A call with no argument has nothing for the event to fire, so it is not
issued by it: it runs once, as anywhere. Give it the event.

## The two reports built with it

Item 2 of the review asked for two cheap reports beside the block, and
both judge no intent:

- **A function that writes or performs an effect and reads none of its
  parameters is warned of** (`node::select::warn_undriven_writes`,
  `warn_undriven_effect`, CR `a-language-02`): the call drives nothing
  in it, so what it does follows its own inputs. `|_|` says the call is
  not what it acts on. The write is read off the function's own text at
  its compile; the effect is a call its checked body makes that acts
  (a builtin that is async or Io, a function that prints, raises or
  writes a binding it does not own), judged at the definition's check.
  An effect inside a callback the function hands on is not seen. A
  census of both repos with the warning made an error found none in
  the stdlib, the book, the skill or the admin port; the fixtures it
  finds ignore a parameter on purpose (a collection callback that
  ignores its element, a function a seq step calls with a unit). Pins:
  `lang::select::undriven_write_warning`, `undriven_effect_warning`.
- **A program that spins is reported once** (`GX::spinning`): the
  runtime counts consecutive cycles that nothing but queued variable
  writes started, and at 2^20 in a row logs under `FAILURE_TARGET` the
  variables that cycle's writes land in. Any cycle carrying another
  event (a timer, task, reply, or I/O) resets the counter: this is
  intentional. Continuous `n <- n + 1` loops are legal and can drive
  real logic alongside timers or I/O, so once external events are
  interleaved the runtime cannot distinguish an accidental self-loop
  from intended work without judging intent. A loop that ends sooner
  says nothing. Pin: `swallowed_error_logs.rs`,
  `a_connect_that_feeds_itself_is_reported_once`.

## How the fuzzer reaches it

The lowering rewrites the syntax tree before either engine sees it, so
both engines run the same lowered program and no comparison of them sees
a bug in the rewrite. The **on twin** (`graphix-fuzz/src/generate/
on_twin.rs`, a slice of the reactive lane) states the rule a second time:
it draws a block over a small tree of its own that says which reads are
the block's and which are taken at the event, prints it as an `on` block
over one copy of the state and as the hand-written `~!` form over
another, and the program settles on `` `TwinDiverged `` where the two
differ in what they write, what they answer or when. Its first run found
that a read through a reference was sampled where it stood, so an arm
that woke between two events and a lambda read it late or live; its
first soak after a call's constant argument became a cell (nov30a) found
that every other constant was still a sample in its arm, and had no
value in one a live read woke (D79). The
reactive generator also draws `on` blocks clocked to an injected input
(`reactive::on_block`), and the mutator has `on` seeds.

## Lowering

`on` is a kind of the seq syntax node (`SeqKind::On`), so every walk of
the tree, the formatter and the fuzzer's transforms take it as they take
a seq. `expr::seq::on::desugar` lowers it to nodes that exist; there is
no machine and no new runtime:

```graphix,ignore
on k { sel <- max(0, sel - 1); menu_sel <- 0; `Stop }
// lowers to
{
    let #onk = k;
    let #ons_sel = #onk ~! sel;
    let #onc_0 = #onk ~! 0;
    let #onc_1 = #onk ~! 0;
    let #onc_2 = #onk ~! `Stop;
    sel <- max(#onc_0, #ons_sel - 1);
    menu_sel <- #onc_1;
    #onc_2
}
```

One sample is made for each outer binding the block reads, shared by its
reads; a name every read of which the block shadows takes none. Each
constant the event fires is a cell of its own beside them
(`Clock::fired`), so the body holds no sample but those rule 2 leaves in
place. A read
through a sampled reference is a second sample, `let #ond_r = #onk ~!
*#ons_r`, shared the same way; a read through a reference the block
makes is sampled where it stands.

For lambdas written in the block, `on::desugar` marks the lowered block with
an internal `#on-block` attribute and marks lambda derefs where they stand:
parameter-dependent derefs receive `#on-deref`, and parameter-independent
local-alias derefs receive `#on-event-deref`. One with a select arm between
it and the binding it reads through is a cell right after that binding or at
the head of its own lambda, whichever is further in (`let #onp_p = *p`,
`LambdaDerefs::ahead_of_arms`). An arm's guard and its body each have a
head of their own under what the pattern binds. A block that makes a call,
which may run such a lambda, has one latched event pulse, `let #onh = #onk ~!
null` marked `#on-clock`. At compile time, `#on-block` pushes an `OnScope`
onto `Scope::dynamic` (carrying `#onh`'s binding when present); the block's
event, marked `#on-trigger`, is compiled outside it, and a nested seq's
machine pushes one with no pulse. Each lambda instance whose definition's
`OnScope` is active at its call site receives a per-instance call-clock
binding (`on_call`, stamped in the store and forwarded from any enclosing
`on`-latched lambda's `on_call` across nested lambdas and non-`on` helpers)
for `#on-deref` nodes, which take the pulse of the innermost `OnScope` at the
call as well, and its defining `OnScope`'s pulse (`on_event`) for
`#on-event-deref` nodes, while instances called outside that `OnScope`
compile as ordinary live `Deref` nodes. Clocked `Deref` nodes record their
last sample cycle so waking a sleeping arm re-reads only when a clock fired
while it slept or it holds another reference (a place whose key moved is the
same one), and a wake is no call: a closure called with no argument acts at
the events. `graphix --expand` prints the lowered block (hiding internal
`#`-prefixed attributes).

## Why each read alone

A seq step samples what it reads together and waits for an absent input.
An on block cannot wait (rule 1: nothing is paid later), so one sample of
every read would cancel every statement while any one read anywhere in
the block had no value, and a handler would still answer its event: the
key is swallowed. Each read alone gives the same values, since all are
taken in the event's cycle, and an absent read stops only what reads it.
Probe: `~/ptmp/on-block/run.sh` (the admin port's key handler in
miniature, as written and lowered both ways).
