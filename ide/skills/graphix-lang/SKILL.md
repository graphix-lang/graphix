---
name: graphix-lang
description: Writing, reading or fixing Graphix code — any .gx or .gxi file, Graphix inside Rust test fixtures (run!/eval strings), stdlib .gx signatures, examples in book/src/examples, the netidx-admin TUI port. Graphix is NOT in the training set; load this before touching it.
---

# Writing Graphix

Graphix is a reactive dataflow language. Every expression is a node in a
graph; a node fires when a consumed input fires; nothing runs "again"
unless an input does. Every value is bottom before the program starts, and
a value that leaves bottom fires: a constant fires once, in the program's
first cycle, and an expression that was bottom (`10 / y` while `y` is 0)
fires when it has a value again. Read the book (`book/src/`) and the examples
(`book/src/examples/`) when this reference is not enough.

## More of this skill, read when you need it

These sit beside this file. Reading one costs little and a wrong program
costs more: when in doubt, read it.

| before you | read |
|---|---|
| write a `seq` or `seqq`, or debug one that stalls | `seq.md` |
| write a generic function, or hold lambdas in data; or the check refuses a type variable, a bound, a quantifier or a "generic binding" | `generics.md` |
| select over a declared type variable, an unannotated parameter or a value still undecided; or the check says "missing match cases", "will never match", "cannot name a declared type variable" or "same runtime form" | `select.md` |
| write a `.gxi`, a module or a trait | `modules.md` |
| read or write JSON, TOML, pack or unmarked netidx data (Rust `IntoValue`/`FromValue`), cast, parse, or print a number | `data.md` |
| write a TUI or GUI | `ui.md` |
| write a builtin in Rust, or a package of them | `builtins.md` |
| call a package beyond core, `sys::net`'s rpc, or a line reader | `stdlib.md`, and the package's `.gxi` |

A ```` ```graphix,cases ```` fence holds one program a line, as `--check`
judges it: `ok`, or `no "text"`, refused with that text in its message. The
gate checks every line (`examples_compile.rs`), so these are the claims you
can trust as written. A claim about what the check does goes in one.

## Running and checking

```sh
graphix --check prog.gx                   # parse + typecheck only (no elaboration/fusion; use --expand for build-only refusals)
graphix prog.gx                           # run
graphix --package [NAME=]DIR prog.gx      # mount a pure-Graphix package or override a compiled package's .gx
graphix --expand prog.gx                  # build (elaborate + fuse + #[native]/#[parallel]/def attrs) and print every seq's lowered machine
graphix --no-fusion prog.gx               # node-walk only
graphix fmt prog.gx                       # format in place (--check, --stdout)
graphix debug --run prog.gx -c 'why x'    # run it, ask why x has no value, stop it
```

**When a program does nothing**, read its stderr first (a failed operator
and an error a `$` dropped are named there), then ask it. Run it with
`--debug` in the background and ask one thing at a time; each command is
its own short `graphix debug`, and each builds on the last (a pause, a
break, a watch and a `let` stay with the program):

```sh
graphix --debug prog.gx &                 # or --no-fusion --debug: see inside fused code
graphix debug -c 'why NAME'               # walk from a missing value to where it starts
graphix debug -c 'print OTHER' -c 'list'
graphix debug -c 'break x == 3'           # hold the program when x becomes 3
graphix debug -c wait                     # ..until it does (gives up after --timeout, 30 s)
graphix debug -c 'why y' -c 'cycles 5'
graphix debug -c continue
graphix debug --run prog.gx -c 'why NAME' # shorthand for one question: run, ask, stop
```

`why` says what each construct on the way knows: the arm a select holds,
the step a seq is at, the error a `$` dropped. A target is a name, a
place (`prog.gx:12`) or an id an answer showed (`#88`). Other commands:
`watch`, `set NAME = EXPR`, `pause`, `step`, `info` (held? which breaks?);
any other line is evaluated as Graphix in the running program
(`-c 'x + 1'`). `--json` gives one JSON object a line; the exit status is
1 if a command was refused; `--follow` keeps printing events
(`graphix debug -c 'watch x' --follow | head -5`). `graphix --debug-wait`
holds the program before its first cycle, for `step`. With several
programs up, `graphix debug` asks the one running in the current
directory; else name it by its file, directory or process id
(`graphix debug ./main.gx -c ..`). Kill the background program when done;
a held program stays held until `continue`.

`#[native]` on an expression asserts it fuses whole into native code: a
build refuses it where anything stays in the node-walk. Inside a function
body the attribute waits for an instance: an uncalled definition is valid,
and a dynamic call or a later REPL call checks the attribute when it builds
that instance.

`str::parse`, `hbs::render`, the json/toml/pack readers and writers, `array::sort`,
`array::sort_by`, `list::sort`, `array::dedup` and every `re::*` builtin run
in the node-walk.
They keep their last result while their own arguments are stale; a fused
fast call can run again whenever any input of its kernel fires. Bind these
operations outside a `#[native]` expression and pass their results in.

A program under test must exit or the harness learns nothing:
`sys::exit(sys::time::after_idle(duration:100.ms, 0))` at the end (a
constant argument to `exit` runs at init — always gate it). The cycle
in which `exit` fires is the program's last: everything else in that
cycle still runs, and nothing after it does, so a `<-` written in it
never lands, a reply still on its way is lost, and an async call it
started (`sys::fs::write_all`, a send) may be cut short. Exit on the
event that says the work is done (`sys::exit(written ~ 0)`).

## The rules that bite (read these first)

- **Bindings are immutable by default — declare `let mut` to write with
  `<-` or take `&mut`**: `let mut n = 0; n <- n + 1`, `let mut (a, b) =
  (0, 1)` (makes every leaf mutable), `seq let mut x = trig { .. }` (and
  `on let mut`, `fresh let mut`). Function parameters, `select` pattern
  bindings, `catch`/`with` bindings, `let rec` bindings, and trait `impl`
  methods are always immutable; copy into a `let mut` local if needed. A
  `let mut` binding is never generalized and never statically resolved as
  a callee.
- **Clock a handler with `on`**: `#on_press: |c| on c { n <- n + 1 }`.
  Every read in the block is its value when `c` fires, and a constant in
  it acts once an event (see "A block on one clock" below). By hand it is
  one sample a statement, `n <- c ~ n + 1`. With neither, the body does
  not depend on the call: `|c| n <- n + 1` reads and writes `n`, so it
  is the self-loop below, counting at 100% CPU from the moment the widget
  is built, with no click at all. The check warns of a function that
  writes or performs an effect (`|c| println("x")`, `|c| save(doc)`)
  and reads none of its parameters (`|_|` silences it), and a program
  that spins logs once, naming the variable, after about a million
  cycles that only writes started.
- **An arm that connects to a binding it also reads unsampled is a
  self-loop**: `` `Enter => known <- upsert(known, x) `` re-fires itself
  every cycle (the accidental counter, 100% CPU). Write
  `known <- ev ~ upsert(known, x)`, or clock the work: `on ev { known <-
  upsert(known, x) }`. The legitimate counter is `x <- clock ~ x + 1`.
- **A select's own result fires at every fire of its scrutinee (or a
  consulted guard), carrying the taken arm's current value.** That
  includes a constant arm entered after the first cycle and a re-match
  of the same arm: `select n { 3 => "entered", _ => "start" }` yields
  `"entered"` when `n` becomes 3, and writing the connect outside
  (`screen <- select ev { `Esc => `Menu, _ => never() }`) writes at
  every `` `Esc ``. By the same rule, `select enabled { true => data,
  _ => never() }` re-delivers `data` at every fire of `enabled`; wrap
  the scrutinee in `uniq` (`select uniq(enabled) { .. }`) when only
  changes should count.
- **Entering a select arm is not an event, and neither is waking one.**
  Nothing fires in an arm but its pattern binds, when the scrutinee fires,
  and the captures that fire while the arm runs. Its constants never fire,
  unless the arm is taken in the program's first cycle (which an arm over
  an async value never is): `` `Esc => screen <- `Menu `` never writes, a
  constant-only effect call never acts, a `seq` with no trigger never
  runs, a timer over constants never starts (the check warns of each).
  Nothing that fired while the arm was not running is delivered when it
  is entered: what it captured reads stale. Sample on the bind:
  `` k@ `Esc => screen <- k ~ `Menu `` (a literal arm too: `t@ 2 => x <-
  t ~ v`), `k ~ target` for a capture's value at entry, `any(target, k ~
  target)` for entry and every live change.
  Or start the arm's body over at each entry, `` k@ `Edit => fresh k { ..
  } ``, where it should begin again and not resume (see "A block that
  starts over" below).
  The same holds for a collection callback's slot (its bind is the
  element) and for a function called there (its binds are its arguments).
- **A component or an event source built in an arm takes the event that
  opens it.** A function called from an arm with arguments that stand
  starts nothing: its timers, subscriptions and constant effects wait for
  an argument to fire. Pass the bind: `browser(k ~ path)`,
  `sys::time::timer(once(k) ~ duration:100.ms, true)`. An app that waits
  for an async value is called at the top level, `app(cfg$)`, where it is
  born with the program, not `select cfg { c => app(c) }`.
- **An effect with several inputs samples the WHOLE input on the
  trigger**: `spawn(go ~ options(#args: a, prog))`, never
  `spawn(options(#args: a, go ~ prog))` — a call fires when ANY argument
  fires, so the second re-issues the spawn when `a` moves on its own.
  `on go { spawn(options(#args: a, prog)) }` samples the whole input by
  construction.
- **`<-` lands next cycle.** You do not see the new value this cycle.
- **A value made later in the cycle reaches an earlier reader next
  cycle.** A cycle runs statements in text order and REPL inputs in input
  order; a reader that sits before what it reads (through a function value
  or a reference to a later binding, an earlier REPL input) gets each new
  value a cycle late, as a write. A backward reader that feeds what it
  reads runs a cycle at a time, as `x <- x + 1` does. A `*r` before a
  nested block or a call in its own statement that makes its target reads
  each value a cycle late too.
- **A function returning a level it does not derive from its argument
  fires nothing when re-called** (`|v| k`); write `|v| v ~ k`. This is
  what makes `f(trigger)` a sequencing tool only when `f` uses its arg.
  A seq step is the exception: a call a step makes is a fresh call at
  every run, its body born again reading its arguments and captures as
  they stand, so `let load = || sys::fs::read_all(path)` reads the file
  at each run. State inside the callee starts afresh each run (a `let`
  takes its initializer again, and a written `let` whose initializer is
  bottom — such as `never()` or a nested `seq` — resets to bottom at step
  birth, whereas at a wake it keeps its last value; a `catch`'s binder,
  which has no initializer, keeps its last value); what it
  captures from outside keeps its value. A captured event is read as it
  stands too: a step's call to `|u| ev` answers `ev`'s last event at
  once, never waiting for the next. That holds for what the callee runs
  when the step calls it. A select arm inside the callee that is taken
  later (when a reply arrives) is an arm like any other: its constants
  do not fire, so it writes `toast <- r ~ "fetched"`, not
  `toast <- "fetched"`.
- **A `never()` arm adds nothing to a select's type**: `let r = select b
  { true => never(), false => error(`E) }` makes `r` the error type alone,
  and a downstream `select r { error as e => .., v => .. }` is refused for
  a dead arm. Annotate the let with the union the reader will match:
  `let r: [i64, Error<`E>] = select ..`.
- **`~` banks, `~!` does not**: `e ~ v` is `v` at each fire of `e`, and a
  fire that finds `v` absent is paid when `v` next fires (never on a quiet
  wake; sleeping an arm drops the bank), once however
  many fired meanwhile, including when `v` has gone bottom after an earlier
  value; `e ~! v` is bottom then. Use `~!` when a late payment would be a
  phantom event. Both samples keep their last output while the trigger is
  bottom; bottom is not a trigger fire.
- **`seqq` reads the world once per run, `seq` once per step**: `seqq`
  captures every outer variable the body only reads along with the
  queued request, so two steps see the same `known`. Under `seq` a later
  step reads it as it stands then: `array::zip(known, states)` after a
  slow `let states = array::map(known, ..)` is misaligned under `seq`.
  Steps that must agree use `seqq`, take the value from the trigger
  (`seq let snap = trig { .. }`), or snapshot it as a step and read only
  the snapshot: `let snap = known; let states = array::map(snap, ..);
  array::zip(snap, states)` (a passed step sleeps, so its `let` keeps its
  value; a `let` outside the seq tracks).
- **A step sees the world as it stood at its entry**: every outer variable
  the seq's own text reads is sampled together when the step starts, or
  when all named inputs are present. Untaken arms count too, and an
  absent input delays reading the present ones. The snapshot does not
  change while the step runs. `select x
  > 2 { true => x, false => never() }` in a step stalls if `x` was 2 at
  entry. A step waits for a change only through `live(e)`: `until
  live(ready)`, `select live(x) > 2 { .. }`; a bare `until ready` warns.
  The rule is lexical: a function the step calls reads its own captures
  live, as they stand when the call is made, so pass what must agree as
  an argument. `live` outside a seq is
  refused.
- **A seq's value is bottom until its first run completes**, and so is
  every tuple, select or call over it: `select (polling, array::len(rows))`
  shows nothing during the first run, the one the "loading…" arm was
  written for. A level the view needs from the first frame is state with
  an initial value, written in the body: `let mut rows = []; seqq t { busy <-
  true; rows <- fetch(..); busy <- false }`.
- **A seq triggered on a state variable runs at init over the initial
  value.** "Save whenever `book` changes" writes the empty book over the
  file while the load is still reading it. Trigger on the event that
  means "this was changed", never on the state.
- **An async call inside a select arm loses its reply when the arm
  sleeps.** `select run { `Remove(n) => remove(n, n ~ target), _ =>
  never() }`: a second `run` of another variant while `remove` is in
  flight puts the arm to sleep and the call is aborted: the op may or may
  not have happened, and the toast and the reload never come (a call whose
  work cannot be dropped, a db op or a handshake, finishes instead, and
  is not answered either; a stream read's bytes go back to the stream). Select the EVENT, call outside the arm:
  `{ let n = select run { `Remove(n) => n, _ => never() }; remove(n, n ~
  target) }`. A call that is a seq step is safe (a step does not sleep
  mid-run).
- **A level selected out of an event dies with the arm.** `let role =
  select run { `Install(r, _) => r, _ => never() }` is bottom again once
  `run` is another variant, and a seq step that reads it then stalls
  forever. To keep the last one: `let mut role = never(); role <- select run
  { .. }`. Better, carry it: `seqq let a = select run { `X(a) => a, _ =>
  never() } { let r = call(a)?; toast <- "[a.name] done" }`, and never
  re-read `run` after the call to learn what was asked.
  Everything computed from it is bottom with it, a `count` included:
  `count(ev)` shows nothing while `ev`'s select stands on its `never()`
  arm. Count in a variable: `let mut n = 0; n <- ev ~ n + 1`.
- **A select fires when its scrutinee fires, with what its arm holds.**
  An arm whose value comes from an async call gives the call's LAST
  answer at once and the new one when it arrives: `select go { n =>
  read(n ~ s) }` yields each answer twice, the old one first. Start the
  arm over at each event, `n => fresh n { read(n ~ s) }`, or select the
  event and make the call outside the arm.
- **State never holds a value that re-fires.** A `let` keeps tracking its
  initialiser, and a struct fires when any field does, so `let mut order =
  [`Local(loc), `Remote(rem)]` written by a key snaps back to the initial
  order whenever anything inside `loc` or `rem` changes. Store a tag
  (`let mut front: [`Local, `Remote] = `Local`) and select the struct by it.
- **Comments** stand on their own line above an expression, a select
  arm, an impl or trait method, a struct-literal field, a lambda formal,
  a use-tree item or an interface item; end a list item's line after its `;` or `,` (a statement, an arm,
  a field, an element, an argument: `x: 1, // across`); or stand below a
  list's last item or at the end of a file. A type definition's struct
  fields and union members take them the same way (in a union only a
  variant or a named type); a comment anywhere else in a type is a parse
  error. A blank line between two lines of one comment block stays (one
  for a run of them). One between an operator and its operand, or after an opening
  bracket on its line, is a parse error. `///` doc comments only in
  `.gxi`.

- **Formatting:** a lone bracketed argument hugs its parent's brackets
  when its opening fits, in patterns as in expressions and types:
  `` `Tag({ `` through `})`.

## Basics

Expression-oriented; the last expression of a file or block is its value;
`;` separates statements inside blocks; blocks need two or more
elements (`{x + 1}` is a syntax error; `(x)` is grouping, not a 1-tuple).

```graphix,cases
no "at least 2 expressions" {x + 1}
```

```graphix,fragment
let x = 42;
let x: i64 = 42;
let (a, b) = (1, 2);
let {x, y} = point;
let rec f = |n| select n { 0 => 0, _ => f(n - 1) }; // recursive binding (monomorphic; self-calls must sit under select, a nested lambda, or a seq step)
let result = { let tmp = compute(); tmp + 1 }
```

Bind a name in the smallest block that uses it. A `let` at the top of a
function tells the reader the rest of the function uses it, and they
carry it to the end; one that only a single block or seq reads is noise
everywhere else. So a helper value goes inside its user (`let known = seq
{ let blank = ..; .. }`, not `let blank` above it), and an intermediate
that feeds one result lives in the block that computes the result:
`book` is a step of the seq whose value is `known`, and below that seq
there is no `book` to think about. Between two correct shapes, prefer
the one that leaves fewer names live in the function's scope.

## Types

Structural: same shape, same type.

```graphix,ignore
bool string bytes null  i8 i16 i32 i64 u8 u16 u32 u64 f32 f64 decimal
datetime duration  v32 v64 z32 z64
Array<i64>  Map<string, i64>  List<i64>   // List: [<1, 2>] literals, O(1) tail
(i64, string)                  // tuple, 2+ elements
{x: f64, y: f64}               // struct
`Tag | `Tag(i64, string)       // variants (tags must start uppercase)
[i64, string]                  // union; [T, null] is the option type
Error<`MyErr>  &i64  &mut i64  // error; read-only, writable reference
Result<T, `E>                  // [T, Error<`E>]; T may hold no error (NoError bound)
fn(x: i64) -> string throws `E // positional params in fn TYPES may be named or unnamed (fn(i64) -> string)
type Point = {x: f64, y: f64}; type Maybe<'a> = ['a, null]
type List2<'a> = [`Cons('a, List2<'a>), `Nil]   // recursive
'a: Number  'a: Int  'a: Float   // constraints; sets Number Int Sint Uint Float Real
```

Type names and variant tags must start with an uppercase ASCII letter
(`type Foo`, `` `Star ``, never `type foo` or `` `star ``). Model closed
sets and tagged data with unions of variants (`` [`Star, `Planet, ..] ``,
`` [`Line({x1: f64, ..}), `Circle({r: f64, ..})] ``) rather than strings
or integer codes: `select` enforces exhaustiveness with no `_ =>`
fallback, and casts over `sys::net` or data refuse unknown tags instead
of falling through silently.

```graphix,cases
no "Unexpected" `star
no "Unexpected" type foo = i64; 0
```

Abstract (nominal) types: `type Counter = Abstract<i64>` as a whole
typedef body; `Counter(x)` constructs, `c.0` reads the payload, pattern
`Counter(p)` destructures — only where the definition is visible (the
defining module, or a public `Abstract<..>` in the gxi). A local definition
is visible in every instance of its defining body and nested scopes, but
not in a sibling block or sibling lambda. `T as t` is a
nominal tag test anywhere, including over a union of abstracts. One
allocation per construction: handles and newtypes, not hot data. It
crosses data (json/toml/pack reads and writers, casts in and out,
`sys::net`) only through `impl Cast for T {};` in its defining module (a
method the impl leaves out uses the representation; `cast<T>(w)` out of
an abstract value goes through `to_value` unless the target already
admits `w`'s type directly, e.g. `Any`, `W`, or `[W, i64]`); without
`impl Cast`, a value holding it is refused statically as a written value,
a read target, or a cast target or source the target cannot hold.

## Literals

```graphix,ignore
42  3.14  true  false  null   u8:100  f32:3.14   // non-i64/f64 numbers are typ:value
"hello [name]!"                 // interpolation; escape \[ \] in literals
"""bare " [ ] ok, splice \[x]"""  // template: brackets are content, \[expr] interpolates
r"verbatim"  r#"has "quotes""#
[1, 2, 3]  [<1, 2>]  {"a" => 1}  (1, "two")  {x: 10, y: 20}  {x, y}
`Foo  `Bar(42)
datetime:"2020-01-01T00:00:00Z"  duration:1.0s  duration:500.ms   // units: ns us ms s m h d M y
{s with field: v}               // functional update
```

```graphix,cases
ok [duration:1.0s, duration:500.ms]
ok let x = 1; """bare " [ ] ok, splice \[x]"""
ok [r"verbatim", r#"has "quotes""#]
ok {"a" => 1}
```

## Operators (highest first)

```
* *? / /? % %?     + +? - -?     < > <= >=     == !=     &&     ||     ~ ~!
```

Unchecked `+ - *` wrap; integer `/` by zero and `MIN / -1` bottom, and
`x % -1` is 0 (both engines report the failure on stderr, once); checked
(`+?` …) returns `[T, Error<`ArithError(string)>]`. `$` and a
handler-less `?` report fired error operands. A guard runs and reports
only when the arm chain reaches it (no earlier arm claimed the value)
and its arm's pattern admits the value; a constant error in
an arm entered after the program's first cycle never reports.
`&&`/`||` are strict
(`false && ⊥ = ⊥`). A comparison takes two operands where one's type
holds the other's: `x == 3` over `x: [i64, null]` and `` v == `Red ``
over `` [`Green, `Red] `` check, and so do two values of one union type,
of which values of different types are never equal (`[i64, f64]`:
`i64:3 == f64:3.0` is false). Two types that hold neither are refused
(`1 == "b"`, an `i64` against an `f64`: cast one side). The orderings
(`<` `<=` `>` `>=`) take the same operands and any two numbers besides
(`1 < 2.5`): every two values have an order, numbers by value, with
equal-value numbers of different types breaking ties by their type to
keep the order total (`i64:100 < f64:100.0` is `true` and `100 >= 100.0`
is `false`, so cast one side before mixed-type boundary comparisons). Sorts, `min`/`max` and map keys refuse only functions and
references. A generic function that compares is judged at each call.
Arithmetic is `fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a`: a type
holding two numeric types (`[i64, f64]`, `Number`) is refused even
against itself, and a generic function called with one is refused at
the call (`x$ + 1`, not `x + 1`, on a nullable; `|a: Number, b: Number|
a + b` is refused, write `'a: Number + Singleton |a: 'a, b: 'a|`). A type
variable you write has exactly the bound you write for it, `Any` if none:
a signature declares every bound its body needs, in a lambda as in a
`.gxi`, and the refusal names what to write. Leave a parameter untyped
and the check infers it (`|a, b| a + b`). `'a: [Number, null] +
OneNumber` is a nullable number of one numeric type. Unary `-x`, `!x`, `&x`, `*x`. Postfix `x?` (raise to the
nearest catch), `x$` (or never). Both take the errors off `x`, or, when
`x` has none, the null (an `x` with neither is refused; an `Any` holds
errors); they chain (`x?$`) and sit anywhere in a postfix
chain (`(k ~ sel)$.name`). Their operand's type must be known: over an
untyped parameter every call is refused, so annotate it, a nullable
(`|t, scope: [Scope, null]| .. (t ~ scope)$`) and a Result
(`|r: Result<T, `E>| r?`) alike. A binding the program decides
elsewhere, before or after, is known, and so is a call's result by the
callee's signature (`|a, b| opt::or(a, b)$`).
`datetime - datetime` is refused: use `sys::time::diff(later, earlier)
-> duration`, `add`/`sub` for datetime ± duration. A duration prints in
its largest whole-ish unit (`duration:1800.s` prints `30.m`).

Access: `s.f`, `t.0`, `mod::name`. `a[i]`, `a[-1]`, `a[1..3]` and
`m{"k"}` are Results (`[T, Error<`ArrayIndexError(string)>]` and the
like), so `a[1] + 1` is refused: unwrap, `a[i]$` or `a[i]?`.

```graphix,cases
ok let x: [i64, null] = 3; x == 3
ok let v: [`Green, `Red] = `Red; v == `Red
no "cannot compare i64 with string" 1 == "b"
no "cannot compare i64 with f64" i64:3 == f64:3.0
ok let a: [i64, f64] = i64:3; let b: [i64, f64] = f64:3.0; a == b
ok let a: [i64, f64] = i64:3; let b: [i64, f64] = f64:3.0; a < b
ok 1 < 2.5
no "must be Ordered here" let f = |x: i64| x; f < f
no "cannot compute with Number" |a: Number, b: Number| a + b
ok let f = 'a: Number + Singleton |a: 'a, b: 'a| a + b; f(1, 2)
no "write 'a: Number + Singleton" let f = 'a: Number |a: 'a, b: 'a| a + b; f(1, 2)
no "write 'a: Number + Singleton" let f = |a: 'a, b: 'a| a + b; f(1, 2)
ok let f = |a, b| a + b; (f(1, 2), f(1.5, 2.5))
no "`$` takes the null or the error off an operand" let x: [i64, null] = 3; x + 1
ok let x: [i64, null] = 3; x$ + 1
no "`$` takes the null or the error off an operand" let a = [1, 2]; a[1] + 1
ok let a = [1, 2]; a[1]$ + 1
no "cast one operand to the other's type" i64:1 + f64:2.0
ok cast<f64>(i64:1)$ + f64:2.0
no "to join strings, interpolate" let s = "a"; s + 1
no "it has no error and no null" let x = 1; x$
no "Number does not contain datetime" let d = datetime:"2020-01-01T00:00:00Z"; d - d
ok let d = datetime:"2020-01-01T00:00:00Z"; sys::time::diff(d, d)
no "not known here" let f = |r| r?; f(1)
ok |r: Result<i64, `E>| r?
ok let f = |a, b| opt::or(a, b)$; f(null, 1)
no "not known here" let f = |x, k| (select k { true => x, false => null })$; f(1, true)
ok let x = never(); let y = never(); let u = select true { true => x, false => y }; u$
ok let x: null = never(); let y: i64 = never(); let u = select true { true => x, false => y }; u$
no "declare 'a: NoError" let f = |x: ['a, Error<`A>]| x?; f
ok let f = 'a: NoError |x: ['a, Error<`A>]| x?; f
```

## Functions

```graphix,fragment
let f = |x| x + 1;
let h = |x: i64, y: i64| -> i64 x + y;
let add = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y;
let greet = |#greeting = "hello", name| "[greeting], [name]!";   // labeled args
greet(#greeting: "hi", "world");   // labeled always by name, before positionals
let f = |@args: i64| args         // variadic (builtins only)
```

A function stays generic only where a binding names it directly: a `let`
or `let rec` of a lambda (`let f = |..| ..`, `let f = c ~ |..| ..`), a
`let` alias of a generic name (`let g = f`, `let g = c ~ f`), a `val`, or
a trait method. Anything else is one monomorphic instance: a lambda inside
a struct or tuple literal, a block, a function a call returns, an element,
a reference, or a `let mut` binding. Unnamed lambdas cannot declare
type variables (`'a`) or trait bounds; bind them with `let`. A monomorphic
instance's variables are what all its uses pass between them, so a second
use at another type widens them, and is refused only where the body takes
one type (arithmetic). A signature's variables and bounds have rules the
check enforces and names: `generics.md`. A variadic builtin is called as
one wherever its own type is at hand (its name, a field or an element
holding it); it does not stand where a function type lists its arguments
(`fn(x: i64) -> i64`). Defaulted labels (`?#`) work on direct calls only
(passing a defaulted function where a function type requires the label is
allowed; omitting or keeping it optional is refused, and trait methods do
not allow defaulted labels).

```graphix,cases
ok let f = |x| x; let g = f; (g(1), g("s"))
ok let c = 1; let f = c ~ |x| x; (f(1), f("s"))
no "cannot compute with [i64, f64]" let s = {f: |x| x + x}; (s.f(1), s.f(1.5))
ok let mk = |z| |x| x; let h = mk(0); (h(1), h("s"))
no "cannot compute with [i64, f64]" let mk = |z| |x| x + x; let h = mk(0); (h(1), h(1.5))
ok let mk = |z| |x| x + x; let a = mk(0); let b = mk(0); (a(1), b(1.5))
no "u64 does not contain string" let f = { let mut tm = |x| x; let r = &mut tm; *r <- |x: u64| x + u64:1; tm }; f("s")
ok let s = {f: all}; s.f(2, 2)
no "a variadic function where one of 1 arguments is wanted" let f: fn(x: i64) -> i64 = all; f(1)
```

Calls resolve statically where the compiler can trace the function. A
function-variable write fires its call's current result even when it
writes the same function; the call keeps its instance and state. A HOF
nested under its own callback is a fresh instance, not recursion.

A closure keeps its captured bindings alive after their collection slot or
activation is deleted, including captures used by nested closures and labeled
defaults. The retained values remain readable and writable; the deleted
initializer does not keep running.

A dynamic module's body sees only what its `sig` imports with `use`, not
even `core`: a body that calls `dbg` or `array::len` without the import
fails to load, which the check never shows (`modules.md`).

A dynamic module load retires whole when a successful reload replaces it
or the module is deleted; a failed reload leaves the last good load
running. Calls through the module (`d::get(x)`) follow reloads
automatically. A function value saved out of a dynamic module (`saved <-
d::get`, or a closure created in that load) is invalidated when its load
retires: standing calls tear down immediately, and calling a retired
function produces bottom and logs once. Undeclared non-core `impl`s in a
dynamic body are private to its load; public `impl`s that outside code
should dispatch to are declared in `sig` (`impl Show for T;`). A private
abstract type declared only in the body belongs to that load alone and
its representation and core-trait impls (`Eq`, `Ord`, `Display`, `Cast`)
are unregistered immediately on retirement; a type declared in `sig` is
one type across reloads (its first load fixes its representation) and
uses the current load's `sig`-declared core impls.

A closure or reference that left a select arm, held where the arm's sleep
does not reach (`let h = once(g)`, a `<-` to an outer variable), reads the
arm's bindings as they stood when the arm fell asleep. When the arm wakes
it recomputes them, and the holder reads the new values with no event:
`h(1)` has the new value, a `count` over it does not tick, a `<-` from it
does not write, a select over it re-routes quietly. A wake fires nothing
for anyone. State an arm shares outside is hoisted out of the arm, or the
arm samples its capture on its bind so the change is an event
(`let y = any(c, t ~ c) + 1`); a sample at the reader alone can read the
value the arm last stood. A reader placed above the binding in the
program's text gets the new value a cycle late. A `let mut` binding
(written or not) is state: at a wake it keeps the value it holds,
whatever its initializer would now compute.

A labeled default may read an enclosing function's parameter, annotated
or not: `|z| { let g = |#d = z, x| (d, x); g }` checks, and the default
is the type the factory was passed. A variable the factory declares
names that type: `|z: 'a| { let g = |#d: 'a = z, y: i64| d; g(1) }`, and
a type written inside the default (`= |q: i64| -> 'a z`) names it too.

A function is more than a computation: each call is a live piece of
graph that stays. It can hold state (`let mut x = ..; x <- ..`), run seqs
and own effects, its arguments are streams and so is its result. What
another language builds as an object with fields and methods is here one
function from its input events to its current state: `let known =
saved_domains(#notice: &notice, dir, edit)` is the load-once seq, the
edit that replaces the value and the save to disk, and none of their
names reach the caller. The convention: the caller owns status (a
notice, a busy flag, a toast) and lends it by `&`; events come in as
arguments (`edit`, `recheck`, a key); the function returns the data. One
that produces a change returns it for the caller to connect (`edit <-
discovered(#toast: &toast, known, at)`), so the state's writers are all
visible in one place. A function that must return something else (a
modal returns its layers) answers through a callback the caller turns
into its own event: `ca_question(#on_answer: |b| { run <- `UninstallWith(b);
null }, ask)`. An event argument opens it (`up <- ask ~ true; sel <- ask ~
0` inside), so the caller writes one event where it wrote an open flag, a
cursor reset and a payload. When a function's body has grown sections,
each section with its own lets is a candidate.

No currying: a call supplies every required argument, and `add(1)` on a
two-argument `add` is refused (`missing required argument`), not a
partial application. A combinator takes everything it needs and returns
the value, `on_press(e, f) -> [`Stop, `Continue]`, never a function to
be applied later: `|e: Event| on_press(e, f)` at the use site is the
partial application, written out.

```graphix,cases
no "missing required argument" let add = |a: i64, b: i64| a + b; add(1)
```

## Annotations

Do not write a type annotation unless the checker asks for one. An
unannotated binding is the union of what the program writes to it: `let
notice = null` with a writer of a string is a `[null, string]`, and
`array::fold(xs, null, |acc, x| ..)` makes `acc` what the init and the
callback's results are between them. An annotated binding is exactly
its type, and a wider write is refused, naming the union to declare. The
check asks for an annotation in three places. A parameter whose type no
call fixes and whose value a type-directed operation or a `?`/`$`
reads: a handler handed to a widget (`|e: Event|`). A value such an
operation makes (`str::parse`, `json::read`, a cast) where nothing asks
a type of it: annotate where its result goes. And a `select` with an
arm for a member nothing in the program writes, which is a dead arm:
declare the binding at the union its arms cover (`let go: [i64, null] =
never()`), or `let go: Any = never()` for a trigger whose value nobody
reads. A `let` over a call, a select or a seq needs nothing. A lambda's
return type is needed only where a caller must see a wider one than its
body's; a `.gxi`'s `val` may itself declare the wider type (`val f:
fn(x: i64) -> [i64, null]` over `let f = |x| x + 1` checks). An
inferred return crosses modules, and a caller reads a field of a generic
function's result (`h(1).v` over `|x: 'a| {v: x}`) with no `-> T`. To
find the set: strip, `--check`, restore what it names.

```graphix,cases
ok let mut notice = null; notice <- "s"; notice
no "declare n: [null, string]" let mut n: null = null; n <- "s"; n
ok array::fold([1], null, |acc, x| x)
ok let h = |x: 'a| {v: x}; h(1).v
no "will never match" let mut x = never(); let y = select x { null as _ => 0, i64 as i => i }; x <- 1; y
ok let mut x: [i64, null] = never(); let y = select x { null as _ => 0, i64 as i => i }; x <- 1; y
```

A value a type-directed operation makes takes its type from what is
asked of it: the parameter it is passed to, an annotation, an operator.
It takes nothing from the values beside it, so passed for a bare
variable it is refused, "annotate where its result goes": annotate the
read. `generics.md` has the rest.

```graphix,cases
ok let s = "1"; opt::or_default(str::parse(s)$, 0)
no "must be known here" let f = |x: 'a, y: 'a| -> 'a y; f(str::parse("1"), 1)
ok let f = |x: 'a, y: 'a| -> 'a y; let p: [i64, Error<`ParseError(string)>] = str::parse("1"); f(p, 1)
```

## Select

The only branching construct. Arms are consulted top down, structure
first, guard second; must be exhaustive with no dead arms; a bottom
scrutinee yields a bottom select (put `hold` on the scrutinee to persist
across a bottom cycle).

- An unselected arm with state, an effect or a raise sleeps. Sleep is a
  pause and a wake a resume: `count`, `once`, `take`, `skip`, `uniq`,
  `hold` and queues keep their state; an async call in flight is
  aborted, and may or may not have happened, unless its work cannot be
  dropped (a stream read or write, a db op, a tls handshake, a file
  seek), which finishes unanswered (a read's bytes return to the stream);
  nothing answers a call after its arm's sleep; none is made again
  unless an argument fires (its last result stays); a timer's run
  resumes; a net subscription or publication is torn down and
  re-attached at the wake; a seq's run is aborted (a `seqq`'s queued
  requests stay and run). Nothing that fired while the arm slept is
  delivered at the wake: to see an event with the state it should see,
  join them in the scrutinee, `select (ev, ev ~ state) { (e, s) => .. }`
  (a plain `(ev, state)` fires its binds when `state` moves too).
- Guards run top-down, only while the chain reaches their arm and their
  pattern matches the value: in `-1 => 0, n if check(n)? => n`, `-1` stops
  at arm 0 so `check(-1)` does not run. When an earlier arm claims the
  value or the pattern does not match, the guard sleeps as an arm does.
  Keep raises, effects and stateful builtins out of guards: `uniq(enabled)`
  in a guard is bottom until `enabled` fires, and a bottom guard makes the
  selection undecidable, so every value is dropped. Hoist it:
  `let en = uniq(enabled); select key { k if en => .. }`.
- A stateful builtin (`count`, `uniq`, `once`, `filter`, `hold`, `take`,
  a timer, a read) in an arm entered after the program starts gives
  nothing until an input of it fires; feed it the bind: `count(k ~ 7)`,
  `uniq(k ~ arg)`. An operator, a structure, a pure call or a `let` over
  values that stand has its value, stale.
- A written type test narrows its binds to the values reaching it:
  `Number as n` over `[i64, string]` gives `n: i64`; `Array<Number> as ns`
  over `Array<[i64, string]>` gives `ns: Array<i64>`.
- A bind beside a tag or a shape the pattern tests holds only the
  members that test admits, in a slice element and under a written test
  too: `` [(`A, h), ..] `` over `` Array<[(`A, i64), (`B, string)]> ``
  gives `h: i64`; two members it admits give their union. A literal
  narrows a bind the same way, under a written test and in an
  or-alternative too: `P as (0, h)` over `[(i64, i64), (f64, string)]`
  gives `h: i64`, and an arm over the string part is dead.
- A select over a value not decided where it stands is judged against
  what the value turns out to be, and over an unannotated parameter its
  arms say what a call may pass (`|x| select x { `J => 1, `M => 2 }`
  makes `x` a `` [`J, `M] ``). A written test cannot name a declared
  type variable, and no arm may tell apart two types that share a
  runtime form (two references, two function types). The check names the
  fix; the rules are in `select.md`.
- References and functions cannot be ordered, sorted or used as map
  keys; `_` in a type is bottom, not "infer" (`Error<_>` is `Error<⊥>`).

```graphix,fragment
select x {
  i64 as n => n + 1,              // type test
  (f64, f64) as (n, a) => n / a,  // the WHOLE type comes before the structure pattern;
                                  // `(f64 as n, f64 as a)` is a parse error
  `Apple | `Pear => "fruit",      // or-pattern; captures type as the union
                                  // an or-arm narrows what follows as separate arms
                                  // would: after `A(m) | `B(m) => .., a catch-all
                                  // `x => f(x)` has neither A nor B in x's type.
  `Other(name) if name != "" => name,   // a test on a capture is a GUARD, never a
                                         // nested `select cond { true => .., false => .. }`
  error as e => recover(e),  v => v,     // splits a Result; v is the bare success type
  (0, y) => y,
  {x: 0, y} => y,  {x, ..} => x,  // partial struct: every member with the field; one: `S as {x, ..}`
  [] => 0,  [a, b] => a + b,  [h, rest..] => h,  // length ladders count as coverage
  [<>] => 0,  [<h, t..>] => h,   // list patterns; suffix form refused
  v@ `Some(inner) => use_both(v, inner),
  k@ 2 => on_two(k),             // a capture over a literal: its value, and the arm's event
  _ => default
}
```

```graphix,cases
ok let x: [i64, string] = 1; select x { Number as n => n + 1, s => 0 }
ok let x: [i64, null] = 3; select x { t@ 3 => t + 1, _ => 0 }
ok let n = 0; let mut hits = 0; select n { t@ 2 => hits <- t ~ hits + 1, _ => never() }
no "takes a pattern that tests the value" let x = 1; select x { t@ _ => t }
no "a `,` separates" let x = (1.0, 2.0); select x { (f64 as n, f64 as a) => 1 }
ok let v: [`A(i64), `B(i64), `C] = `C; select v { `A(m) | `B(m) => m, _ => 0 }
ok |x: [`A(Array<i64>), `B(Array<string>)]| select x { `A([h, ..]) | `B([h, ..]) => "[h]", _ => "" }
no "i64 does not contain [i64, string]" |x: [`A(Array<i64>), `B(Array<string>)]| select x { `A([h, ..]) | `B([h, ..]) => h + 1, _ => 0 }
no "pattern v will never match" let b = true; let r = select b { true => never(), false => error(`E) }; select r { error as e => 1, v => 2 }
ok let b = true; let r: [i64, Error<`E>] = select b { true => never(), false => error(`E) }; select r { error as e => 1, v => 2 }
ok |x| select x { null as _ => 0, v => v }
ok |x: Array<i64>| select (x, 0) { ([], _) => 0, ([a, ..], _) => a }
ok let f = |x| select x { `A([h, ..]) => h, `A([]) => 0 }; f(`A([1, 2]))
no "missing match cases" |x: [`A([Array<i64>, null])]| select x { `A([h, ..]) => 1, `A([]) => 0 }
ok |x: [`A([Array<i64>, null])]| select x { `A([h, ..]) => 1, `A([]) => 0, `A(null) => 2 }
no "will never match" |x: [`A([Array<i64>, null])]| select x { `A([h, ..]) => 1, `A([]) => 0, `A([a, b]) => 3, `A(null) => 2 }
ok |x: [`A([Array<i64>, null])]| select x { `A([h, ..]) => 1, `A([]) => 0, `A(_) => 2 }
ok |x: (bool, Array<i64>)| select x { (true, [a, ..]) => 0, (false, _) => 1, (true, []) => 2 }
no "missing match cases" |x: (bool, Array<i64>)| select x { (true, [a, b, ..]) => 0, (false, _) => 1, (true, []) => 2 }
no "missing match cases" |x: (bool, Array<[(i64, i64), i64]>)| select x { (true, [(a, b), ..]) => 0, (false, _) => 1, (true, []) => 2 }
ok |x: [`A(Array<i64>), `A(null)]| select x { `A([h, ..]) => 1, `A([]) => 0, `A(null) => 2 }
no "missing match cases" |x: Array<[(i64, i64), i64]>| select x { [(a, b), ..] => a, [] => 0 }
ok |x: Array<[(i64, i64), (string, string)]>| select x { [(a, _), ..] => 1, [] => 0 }
no "will never match" |x: Array<i64>| select (x, 0) { ([a, ..], _) => a, ([a, b, ..], _) => a + b, _ => 0 }
no "pattern _ will never match" |x: [`A([i64, string])]| select x { `A(i64) as `A(n) => n, `A(string) as `A(s) => 0, _ => 3 }
no "pattern _ will never match" |x: ([i64, null], i64)| select x { (null, _) => 0, (i64, i64) as (n, _) => n, _ => 3 }
ok |x: Array<[(`A, i64), (`B, string)]>| select x { [(`A, h), ..] => h + 1, _ => 0 }
no "will never match" |x: Array<(i64, string)>| select x { [(0, 1), ..] => 1, _ => 0 }
no "will never match" |x: Array<u8>| select x { [1, ..] => 1, _ => 0 }
no "i64 does not contain [i64, string]" |x: Array<[(`A, i64), (`A, string)]>| select x { [(`A, h), ..] => h + 1, _ => 0 }
ok |x: [(`A, i64), (`B, string), null]| select x { [(`A, i64), (`B, string)] as (`A, h) => h + 1, _ => 0 }
ok |x: [(i64, i64), (f64, string)]| select x { (0, h) => h + 1, _ => 0 }
ok |x: [(i64, i64), (f64, string), null]| select x { [(i64, i64), (f64, string)] as (0, h) => h + 1, _ => 0 }
no "will never match" |x: [(i64, i64), (f64, string), null]| select x { [(i64, i64), (f64, string)] as (0, h) => select h { string as _ => 1, i64 as n => n }, _ => 0 }
```

## Connect

`x <- e` is the only way to make a cycle; the write lands next cycle.
It is an expression form, not an operator: `x <- clock ~ x + 1` needs no
parens. Connect is accepted in statement and sink positions (blocks,
select arm bodies, lambda bodies, catch handlers/actions, `never(...)`
arguments) and refused in value positions (guards, operands, call
arguments, collections, `let` initializers, scrutinees) — write `< -1`
with a space for less-than a negative number. A `<-` writes when its right side fires. A pure arm has nothing
to pause; an arm with a `<-` sleeps when unselected.

## A block on one clock: `on`

`on e { .. }` clocks a block to the event `e`. Everything outside latches
as it arrives; the block releases the values when `e` fires and runs once
on them. `on x { y <- z }` is `y <- x ~! z`.

```graphix,fragment
let keys = |k| on k {
    select k.code {
        `Left => { sel <- max(0, sel - 1); menu_sel <- 0; `Stop },
        `Enter => { chosen <- item$.act; `Stop },
        _ => `Continue
    }
};
on let (x, y) = click { cursor <- (x, y) }
```

- Every binding outside the block that its text reads is its value at
  the event, each alone: one with no value yet stops only what reads it,
  and is never paid later (use `~` by hand where a late payment is
  wanted). `*r` is read when the read runs, whatever the reference is
  called: at the event, at each call of a lambda it is in, and when an
  arm it is in wakes. For the target's value at the event, read the
  variable itself or write `let v = *r` at the head of the block.
- A constant acts once an event: `menu_sel <- 0`, the answer `` `Stop ``,
  a call whose arguments are all constants. Between two events it stands,
  as a read of a binding that held it does, in an arm a `live` read wakes
  too.
- A write lands next cycle, so a binding the block reads and writes is
  read as it stood before the event: `on k { n <- n + 1 }` counts.
- It answers in the event's cycle and never waits or orders its
  statements. Steps one after another are a `seq`; an async call started
  in the block answers later, off the clock.
- Every argument of a call in the block is the event's, a constant
  included: `on c { sys::net::write(path, 1)$ }` and `on c { bump(name,
  1) }` act at every event (outside a block, `f(c ~ p, 1)` delivers only
  `p`: sample the argument the callee is driven by, `f(p, c ~ 1)`).
- State in the block advances once an event: `on k { count(x) }` counts
  the events, `k ~ count(x)` counts every `x`. Accumulate outside the
  block and read the result inside.
- The body is the block's own text, as in a seq: a function called by
  name reads its own captures live, a lambda written in the block reads
  the event's values, `live(e)` reads live, a nested `on` or `seq` has
  its own clock.
- A `catch` goes around the block (a `?` inside raises to it); `until`
  and `try .. with` are a seq's. A zero-argument call is clocked to the
  event (a local `|| ..` whose answer comes of the block's values fires
  with them; one that answers a constant, or an outside `g()`, is sampled
  at the event). `on` is a reserved word.
- Converting a handler by hand, two things change meaning silently. A
  sample left inside the block no longer banks (`b <- k ~ late` reads
  `late` at the event; write `k ~ live(late)` to bank). And a constant is
  fired by the event, not by a value the block computes: `on k { let r =
  sel$; open <- true }` opens at every key, selected row or not; gate it
  (`open <- r ~ true`) or write it in an arm of a select over `sel`.
- An on block may hold one statement (`on c { n <- n + 1 }`), where a
  plain block needs two.

```graphix,cases
ok let mut n = 0; let h = |c| on c { n <- n + 1; null }; h(1)
ok let mut n = 0; let ev = (1, 2); on let (a, b) = ev { n <- a + b }
ok let mut v = 1; let r = &mut v; let k = 1; on k { *r <- *r + 1 }
no "catch is not allowed inside an on block" let k = 1; let mut x = 0; on k { catch(e) x <- 0; x <- 1 }
no "only legal in a seq block" let k = 1; let mut x = 0; on k { until x > 0; x <- 1 }
no "an on block names the event" let x = 0; on { x <- 1 }
no "keyword" let on = 1; on
```

## A block that starts over: `fresh`

`fresh e { .. }` is nothing until `e` first fires, starts over at each
fire, and runs live between. Use it where an arm, a dialog or a component
should begin again and not resume.

```graphix,fragment
let view = select uniq(tab) {
    t@ `Edit => fresh t { editor(record) },
    `List => list_view
};
fresh let rec_ = selected { form(rec_) }
```

- A start is a birth, as the program's first cycle is: the block's state
  is new (a stateful builtin holds nothing, a `let` takes its
  initializer, a call in flight is dropped), its constants fire, and what
  it reads fires with the value that stands. `fresh k { count(k) }` is
  always 1; `on k { count(k) }` counts.
- Between fires it is ordinary live code. Nothing is sampled, so a write
  that reads its own target is a self-loop: `fresh k { on k { n <- n + 1
  } }`, not `fresh k { n <- n + 1 }`.
- **In a fresh block a capture is a level.** A start fires every value
  the block reads, so an event held as a value (the last key) is
  delivered again at each start, to an `on` block clocked by it too. An
  event comes in as the parameter of a function the block makes and
  something outside calls (`let keys = |e| on e { .. }`), or as a value
  that is bottom between its fires.
- In an arm the event is the arm's bind. An arm entered with no event
  (an outer arm waking) starts nothing over. `uniq` on the scrutinee
  keeps a re-selection of the same arm from starting it over.
- `on` and `fresh` are independent: `on` is when reads are taken,
  `fresh` is whether state survives the event. The useful nesting is two
  events, `fresh opened { on key { .. } }`. A fresh block inside an `on`
  block or a seq step is its own: nothing in it is sampled.
- A start builds the block again: about the cost of a function's first
  call. Fine for what a person causes; keep one that starts many times a
  second small.
- `until`, `try .. with` and `live` are a seq's; `fresh` is a reserved
  word.
- The check warns of an event-consuming builtin in an arm that entering
  the arm does not fire (`uniq(data)` in a tab's arm): feed it the bind
  (`any(data, k ~ data)`), move it out of the arm, or start the arm over.

```graphix,cases
ok let k = 1; let mut n = 0; fresh k { on k { n <- n + 1 } }
ok let k = 1; let v = fresh let x = k { x + 1 }; v
ok let tab: [`A, `B] = `A; let d = 1; select uniq(tab) { t@ `A => fresh t { uniq(d) }, `B => 0 }
no "it means nothing outside a seq block" let k = 1; let x = 0; fresh k { live(x) }
no "only legal in a seq block" let k = 1; let x = 0; fresh k { until x > 0; x }
no "a fresh block names the event" let x = 0; fresh { x }
no "keyword" let fresh = 1; fresh
```

## Sequencing: `seq` and `seqq`

For multi-step ceremonies (a request, then a reply, then a write).
Straight-line only; no `if`/loops inside.

```graphix,fragment
// seqq queues triggers; seq drops while busy
let r = seqq request {
  let cfg = load(request);         // a call is issued once per entry over a snapshot of its args
  until live(ready);               // wait for a bool to be true; live: steps see their entry snapshot (never the last statement where its value is used)
  { a <- fetch(cfg); b <- probe(cfg) };  // a block: statements issued together, lets local
  let v = try { risky(cfg)? } with(e) { println("fallback"); 0 };   // the error branch; `catch` is refused in a seq
  write(v)                          // the block's value; each output releases the next queued request
}
```

A step snapshots all variables its text names together, including untaken
select arms and uncalled lambdas. If any is absent, the whole step waits:
present variables are read only when the last absent input arrives.

A step whose value never fires stalls the run, and so does a `d$` in a step
over a null; a stalled `seqq` queues every later trigger forever. Read
`seq.md` before writing one: triggers, `abort`, `flush`, what a step waits for.

```graphix,cases
no "means nothing outside a seq" let x = 1; live(x)
no "catch is not allowed inside a seq" let t = 1; seq t { catch(e) 1; 2 }
```

## Errors

```graphix,fragment
error(`NotFound("missing"))?;    // raise to the nearest catch
{ catch(e) msg <- "[e.0.error]"; risky()?; more()? }   // catch INSTALLS a handler for the rest of its block
```

The binder of `catch(e)` and `with(e)` is `Error<ErrChain<E>>`, not the
raised `E`: the raised value is `e.0.error` (`e.0` also holds the site,
`pos` and `ori`, and the `cause`). Match on that, `` select e.0.error {
`NotFound(s) => .. } ``; `` select e { `NotFound(s) => .. } `` is refused
as never matching.

```graphix,cases
no "will never match" { catch(e) select e { `NotFound(s) => 1, _ => 2 }; error(`NotFound("m"))? }
ok { catch(e) select e.0.error { `NotFound(s) => 1 }; error(`NotFound("m"))? }
```

`catch` is not control flow: the handler is a reactive expression.
A function's `?` raises to the nearest `catch` along the call chain —
the catches around where it is called, never those around where it is
defined (and a callback's raises go to the catches around the code that
calls it); a handler written around a lambda's definition hears nothing
from calls outside it.
Read its binder to drive it on errors: `catch(e) failed <- e ~ true`.
A handler that never reads its binder acts only when the program starts,
before any error, and the checker warns. Connect the handler to state you read. A second
catch shadows the first below it; a handler's own `?` rethrows outward.
Inside `seq`, use `try … with`.

Errors raised to one catch in one cycle arrive one a cycle. A `catch`
inside a select arm that sleeps before they have all arrived never hears
the rest: nothing sampled on its binder runs for them, though a plain
read of the binder (`"[e]"`) shows the last one. A `catch` outside the
arm hears every one.

`x$` is "or never": the success value, or bottom on an error. It is the
one-token spelling of `select x { error as _ => never(), v => v }` and
of `{ catch(e) never(); x? }` — never write either of those. A dropped
error is reported on stderr with its site, once (`ignored error in ..`;
in the log file under `--log-dir`; `RUST_LOG=off,graphix::dropped=off`
silences it). When a program
does nothing, read those lines first. Use `$` when the failure is an expected
non-event (a missing optional file); use `catch` when something must
be told.

Both operators also take an option. `x$` on a `[T, null]` is `T` or
bottom, and says nothing, since a null is not a failure: it replaces the
`select x { null as _ => never(), v => v }` ladder. `x?` raises
`` `NullError(string) `` naming the operand, and only such a `?` adds that
tag to its catch. Errors come off first: on `[T, null, Error<E>]` one
`?` leaves `[T, null]` (so `commit(txn)?`, a `Result<null, E>`, does not
raise on success) and `get(t, k)?$` takes both. `opt::ok_or(x, `E)?`
when the catch should hear more than `NullError`.

`$` gates only while `x` is null or an error: a call or struct taking
`x$` does not fire then, but it fires when `x` returns, since a call
fires when any argument fires. `f(k ~ t, sel$)` re-delivers its last
key sample at every arrival of `sel`. Unwrapping and then sampling
banks: `k ~ sel$` (or `let v = sel$; k ~ v`, the let is only a name)
pays a key pressed before the first selection when the selection
arrives (a phantom confirm dialog when the rows load). A nullable that
an event samples is sampled first and unwrapped after, `(k ~ sel)$`,
which samples the null and drops it; a call takes that value, not the
key and `sel$` apart.

An annotated `catch(e: T)` checks each raised type against `T` where it
joins the catch, including callback throws. A declared error parameter stays
rigid: a function taking `Result<i64, 'e>` and catching only
``Error<ErrChain<`A>>`` must declare ``'e: `A``.

## Field access

A union of structs allows `.field` when every member has that name, even at
different sorted positions; a union of tuples allows `.N` when every member
has that position, even at different arities. A read unions the member field
types. A functional struct update gives each replaced field its
replacement's own type, in every member, as a literal's field does: `{s with
b: null}` has `b: null`, and a select testing it for `i64` is a dead arm.
Annotate the let to keep the wider field (`let t: S = {s with b: null}`).

```graphix,cases
ok let s = {a: 1, b: "x"}; let t = {s with b: 2}; t.b + 1
no "pattern i64 will never match" let s: {b: [i64, null]} = {b: 3}; let t = {s with b: null}; select t.b { null as _ => 0, i64 as i => i }
ok let s: {b: [i64, null]} = {b: 3}; let t: {b: [i64, null]} = {s with b: null}; select t.b { null as _ => 0, i64 as i => i }
```

## References and places

Read-only reference arguments `&'a` infer the widest referent across arguments,
in either order; writable `&mut 'a` arguments require exactly the same referent.

`&v`, `*r`; writing is `*r <- new` and needs `r: &mut T`, made with
`&mut v`. `&T` is read-only and covariant (`&[i64, null]` takes `&x`
with `x: i64`, and takes a `&mut`); `&mut T` is invariant. An optional
writable argument is `[&mut T, null]`, never `&mut [T, null]`. Widgets
take `&` parameters so updates propagate without rebuilding the tree. `&a[i]`, `&s.f`, `&t.0`, `&m{k}`
are places: reading follows the path, writing patches the root at
delivery; a dynamic key (`&vals[focus]`) is a moving reference. Reading a union of references returns the union of the referent
types: `*r` over `[&mut i64, &mut f64]` is `[i64, f64]`. Writing through
one must fit every referent and requires every member to be writable.

Reference equality follows the named place even under `Any`, including nested
collections and abstract payloads; an abstract's own `Eq` keeps control.
Ordering references hidden under `Any` logs a failure and bottoms, including
singleton sorts, dedup, min/max and map-key operations. A map cast returns an
error for such a key. An abstract's own `Ord` controls its ordering.

## Modules, interfaces, traits

Rust-2018-style imports: `use array::map;` `use str::join as sjoin;`
`use super::{f, T};` `use package::a::b;` `mod name;`, and groups nest.
Package names are path roots: `array::map(xs, f)` works bare. A
submodule sees nothing of its parent implicitly. Declarations are
statement-position only.

One `use` per root, nested, and name what you use. No globs: `*` pulls
in names the reader cannot see arriving, and `{self, *}` on a widget
module is a habit, not a need (`block::block` imports the function; add
`self` only when the file writes `overlay::X`).

Interfaces, traits and how a `.gxi` splices into its body: `modules.md`.

## Standard library, briefly

Core (always in scope): `print println dbg log cast<T>(x) error is_err
filter filter_err count once uniq min max mean and or all
queue queuefn hold take skip throttle range`. `filter` and `filter_err` gate a
stream; `is_err` tests (`false` on every non-error value); to branch on a
Result, select on it. `never()` / `never<T>()` is SYNTAX: typed bottom,
args stay live; an unannotated `let` over `never()` takes its type from
its first use, a reader or a writer, and a later writer must fit it.

`opt` (over `['a, null]`): `is_some is_none or_default or and map
flat_map filter ok_or zip`. Unwrapping is the `$` operator, above. The
ladder it replaces also hides in two steps: `let p = select d { null as
_ => null, v => f(v) }; let q = p$` is `let q = f(d$)`. A null carried
forward only to be dropped is unwrapped at the source, once: `let dir =
d$`, and every reader (a later seq step included) takes `dir` (unless
an event samples it: see the banking under `$` gates).

The packages, `queuefn`, RPC calls and line readers: `stdlib.md`.

```graphix,cases
ok range(0, 3)
no "sync variadic" str::concat()
```

## Idioms

```graphix,fragment
let clock = sys::time::timer(duration:1.s, true);
let mut count = 0;
count <- clock ~ count + 1;                       // driven counter
data <- array::window(#n: 60, v ~ data, cast<f64>(v)?);  // sliding window
select x { n if n < limit => x <- x + 1, _ => never() };  // state that stops
// first element passing a test: filter_map, then an emptiness select —
// never map to options and find the non-null one
select array::filter_map(xs, |x| select probe(x) { error as _ => null, v if ok(v) => `Keep(x), _ => null }) {
  [] => `Absent,
  [a, ..] => `Present(a)
};
let result = seqq go { let r = fetch(go); publish(path, r); r }   // ceremony
```

State loaded once is a triggerless `seq` whose value is the state, and
the state's absence is the sequencing: every reader (an edit's
`upsert(known, ..)` in a seq step) waits for the load, with no flag. It
runs where it is born with the program (the top level, a function called
there); inside a select arm or a callback entered later a triggerless seq
never runs, and takes the bind as its trigger.

```graphix,ignore
let mut known: Book = seq {
  let blank: Book = { domains: [] };
  let book = select sys::fs::is_file(path) {
    error as _ => blank,
    file => seq { try { let b: Book = json::read(sys::fs::read_all(file)?)?; b } with(e) { notice <- ..; blank } }
  };
  seed(book, local_domain(true))
};
known <- edit
```

A guard cannot bind (`_ if !is_err(is_file(p)) => .. file ..` has no
`file`): select on the Result. Reads, casts and printing: `data.md`.

Derive, do not add a second writer. Two unordered writers to one
variable race when one replaces it wholesale (a file load landing after
a seed erases the seed). State holds only what is written; the merged
view is a pure select over its sources:

```graphix,fragment
let known = select local_domain(true) { null as _ => book, own => upsert(book, own) }
```

A mapped array zipped back against its source means the callback threw
away the element it had in hand. Build the final row there:
`array::filter_map(xs, |x| select probe(x) { [] => null, [a, ..] => `Keep({x, a}) })`.

## Gotchas

- Union types use `[]`: `[i64, null]` is "i64 or null", not an array.
- Primitive type names are legal binding and field names; control
  keywords and literal words are not (`{type: v}` written explicitly);
  `bytes` is field-only.
- Reserved non-literal words (`any`, `self`, `bytes`, …) in a name
  position are reported by the parser ("`any` is a reserved word");
  `null`, `true`, and `false` in a binding position read as refutable
  literal patterns instead. Parse errors point at the furthest point
  reached.
- `use` imports a NAME, never a module's contents: `use sys::net` gives
  `net::subscribe`, not `subscribe`.
- Slice patterns bind `[init.., x]` (all but last, last); List patterns
  have no suffix form.
- A type test over an untyped parameter binds it: `|x| select x { null
  as _ => 0, v => v }` makes `x` null and the second arm dead. Annotate
  the parameter, `|x: [i64, null]|`. Arms of different types are not the
  problem: `select b { true => x, false => 1 }` is `['a, i64]`, and `[]`
  against `[1]` is `Array<i64>`.
- Labeled arguments are never positional, even without a default.
- What a collection callback holds from one cycle to the next (a
  `count`, a binding it writes, a timer, a subscription) belongs to its
  slot. An array's or a list's slot is a position: remove an element
  from the middle and each later element goes on with what the one
  before it held, and nothing warns. A map's slot is its key: what it
  holds stays with the key while the key is in the map, and a key that
  comes back starts anew. Keep a set of things that each hold something
  in a `Map`, and traverse it with `map::map_kv` and its kin.
- An array is copied when it grows: `array::fold(xs, [], |acc, x|
  array::push(acc, x))` is O(N^2), seconds at tens of thousands of
  elements, and nothing warns. `array::map`, `filter_map`, `flat_map`
  and `init` build in one pass; where none fits, cons onto a list and
  convert once: `list::to_array_rev(array::fold(xs, [<>], |acc, x|
  list::cons(x, acc)))`.
- A `type` and a `use` are in force throughout their block, module or
  script, above their statement as below it, as in Rust; only `let` is
  ordered. So a block's `type` is never an outer type of the name above
  its declaration: in `type L = i64; { let f = |x: i64| { let b: L = 3; b
  }; type L = string; f(1) }` the `L` in `f` is the string (the check
  warns), and so is an abstract `W(v)` or pattern `W(p)` there. A name is
  declared once in a list: two `use`s of it, or a `use` beside a `type`,
  a `trait` or (for a module) a `mod` of it, are refused (`modules.md`).
- Each REPL statement, a script and a dynamic module's load is checked
  alone, and what it leaves undecided is `_` from its end: after `let mut e
  = []`, a later `e <- [1]` is refused (write `let mut e: Array<i64> = []`),
  and a later function writing `e` takes only `_`. Lambdas that meet in
  one array or select settle the same way (`let fs = [|x| x, |y| y]`
  takes no later `fs[0]$(1)`: annotate `fs`). A generic function bound
  directly with `let` or copied into an alias (`let id = |x| x`, `let k =
  id`) stays generic: each later use copies it, `k(1)` and `app(k)` alike
  (a function in a struct field settles with its statement; annotate the
  struct's binding).
- `--check` a witness before arguing about a semantics question.

```graphix,cases
ok {type: 1}
ok { let a = W(1); type W = Abstract<i64>; a.0 }
ok let f = |a: M| a; type M = i64; f(1)
ok type M = i64; let f = |a: M| a; f(1)
ok let x: M = 1; type M = i64; x
ok let mut e = []; e <- [1]; e
ok let f = |x: i64| #[native] x + 1; 1
```
