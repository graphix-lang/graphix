# Select

Select lets us create a graph node with multiple possible output paths that
will choose one path for each value based on a set of conditions. Kind of like,

```text
                     ┌─────────────────────> if foo > 0 => ...
                     │
                     │
ref(foo) ──> select ─┼─────────────────────> if foo < 0 => ...
                     │
                     │
                     └─────────────────────> otherwise => ...
```

is written as

```graphix,ignore
select foo {
  n if n > 0 => ...,
  n if n < 0 => ...,
  n => ...
}
```

select takes an expression as an argument and then evaluates one or more "arms".
Each arm consists of an optional type predicate, a destructuring pattern, and an
optional guard clause. If the type predicate matches, the pattern matches, and
the guard evaluates to true then the arm is "selected". Only one arm may be
selected at a time, the arms are evaluated in lexical order, and first arm to be
selected is chosen as the one and only selected arm.

The code on the right side of the selected arm is the only code that is
evaluated by select, all other code is "asleep", it will not be evaluated
until it is selected (and if it has netidx subscriptions or published values
they will be unsubscribed and unpublished until it is selected again).
Sleep is a pause: when the arm is selected again it resumes where it
stood. Its counters, `once`s and queues keep their state, and a call it
made is not made again. An arm that should begin again at each visit,
with new state and the world as it now stands, is written as a
[`fresh` block](./fresh.md).

Entering an arm is not an event, and neither is waking one. Two things
fire in an arm: its pattern binds, when the argument fires, and the
variables it reads from outside, when they fire while the arm is
selected. Nothing that fired while the arm was not selected is delivered
when it is entered: what it reads from outside has its current value,
with no event. So an expression that computes from values (an operator,
a structure, a string, a pure call, a `let` over those) has its value at
once, while one that waits for an event (a `~`, a `<-`, a `count`, a
`uniq`, a `once`, a timer, an effect such as `println`) does nothing
until one of its inputs fires. A constant in an arm never fires, unless
the arm is taken in the program's first cycle, which an arm over an
asynchronous value never is.

The select itself stands outside its arms: it produces the selected
arm's value each time its argument or a guard it consults fires, whether
or not anything in the arm fired. So ``screen <- select key { `Esc => `Menu, _ => never() }``
writes at every Esc, while `` `Esc => screen <- `Menu `` inside the arm
never writes. The ways to act when an arm is entered:

| To get | Write |
|---|---|
| Everything an arm does, at every entry | clock it with an [`on` block](./on.md): ``k@ `Esc => on k { screen <- `Menu; sel <- 0 }``, or the whole select: `on key { select key { .. } }` |
| An arm that begins again at every entry and does not resume | start it over with a [`fresh` block](./fresh.md): ``t@ `Edit => fresh t { editor(record) }`` |
| A write or an effect at every entry | sample the bind: ``k@ `Esc => screen <- k ~ `Menu`` |
| A constant written when an arm is taken | connect outside: ``screen <- select key { `Esc => `Menu, _ => never() }`` |
| A write or an effect once per arm | `once(k) ~ v` |
| An outside variable's value at entry | `k ~ target` |
| Its value at entry and at every later change | `any(target, k ~ target)` |
| An event together with the state it should see | `select (ev, ev ~ state) { (e, s) => .. }` |
| A `count` or `uniq` over a value that stands | feed it the bind: `count(k ~ 7)`, `uniq(k ~ arg)` |
| A timer or other event source over constants | start it on the bind: `sys::time::timer(once(k) ~ duration:1.s, true)` |
| A function called from the arm that must act | fire its argument: `open(k ~ path)` |

The same holds wherever code is entered after the program starts: the
callback of a collection function such as `array::map`, whose bind is
its element, and a function called from an arm or a callback, whose
binds are its arguments. A function called with arguments that stand
starts nothing: its timers, subscriptions and constant effects wait for
an argument to fire.

A select written in a `seq` step is the exception: each of its arms is
born at its first selection in each run, so its constants fire then
(see [Sleeping](seq.md#sleeping)).

A wake fires nothing outside the arm either. A closure or a reference
that left the arm reads the arm's variables as they stood when it fell
asleep; when the arm wakes it recomputes them, and the holder reads the
new values with no event. A `let mut` variable (written or not) is
state: at a wake it keeps the value it holds, whatever its initializer
would now compute.

An event source in the arm (a timer, a subscription, a line reader) keeps
its place across the sleep, but not its last event. So what the arm
builds on the event shows nothing at the wake until the event fires
again: `count(sys::time::timer(once(k) ~ duration:1.s, true))` blanks for
up to a second at each re-entry, then shows its kept count plus one. To
keep showing the last value through a re-entry, hold it outside the arm.

A call still running when its arm falls asleep is never answered. It is
cancelled where it can be; one that cannot be stopped part way (a
database operation, a file open, a process spawn, a connect) still
happens, but its result is not delivered, at the wake or later. A
stream read's bytes are not lost: they go back to the stream, and the
next read gets them. When the outcome matters, make the call outside the
arm, selecting only the event that asks for it, or make it a `seq` step.

Like every other expression, a select updates whenever any of its inputs
update: a new value of the argument, a new value read by a guard it
consults, or a new value produced by the selected arm's body all cause the
select to produce its current value — even if the same arm stays selected and the value is
unchanged. The select consults the guards of the arms it tries, top down,
up to the one it takes; a new value read by a guard below the taken arm
changes nothing. If you want updates only when the
value actually changes, wrap the argument (or the whole select) in `uniq`.

Guards run top-down, only when the chain reaches their arm and the arm's
pattern matches the argument: in `-1 => 0, n if check(n)? => n`, `-1`
matches arm 0 and `check(-1)` is not called. When an earlier arm takes
the value or the pattern does not match, the guard sleeps as an arm does,
and like an arm it is entered with no event. So keep raises, effects and
stateful builtins out of guards: a `uniq(enabled)` in a guard has no
value until `enabled` fires, and a guard with no value leaves the select
with none. Bind it outside instead: `let en = uniq(enabled); select key
{ k if en => .. }`.

## Matching Types

A type test binds only the part of the argument's type that reaches the arm
and passes the test. For an argument of type `[i64, string]`, `Number as n`
binds `n` as `i64`, so `n + 1` is valid. The same narrowing applies inside
collections and structures: testing `Array<[i64, string]>` as
`Array<Number>` binds an `Array<i64>`.

Consider we want to select from a value of type `[Array<i64>, i64, null]`,

```graphix
let mut x: [Array<i64>, i64, null] = null;
x <- sys::time::timer(duration:1.s, false) ~ [1, 2, 3, 4, 5];
x <- sys::time::timer(duration:2.s, false) ~ 7;
select x {
  Array<i64> as a => array::fold(a, 0, |s, x| s + x),
  i64 as n => n,
  null as _ => 42
}
```

This program will print 42, 15, 7 and then wait. The compiler will check that
you have handled all the possible cases. If we remove the null case from this
select we will get a compile error.

```text
$ graphix test.gx
Error: in file test.gx

Caused by:
    0: at: line: 4, column: 1 in file test.gx, in: select x { Array<i64> as a => array::f..
    1: missing match cases: nothing matches null (4:8)
```

The compiler subtracts what each arm matches from the argument's type, and
names what is left when the arms run out: here `null`, which no arm matches
(`4:8` is where the select's argument is, line and column).
This goes both ways, a match case that could never match is also an error.

```graphix,refused
let mut x: [Array<i64>, i64, null] = null;
x <- sys::time::timer(duration:1.s, false) ~ [1, 2, 3, 4, 5];
x <- sys::time::timer(duration:2.s, false) ~ 7;
select x {
  Array<i64> as a => array::fold(a, 0, |s, x| s + x),
  i64 as n => n,
  f64 as n => cast<i64>(n)?,
  null as _ => 42
}
```

Here we've added an `f64` match case, but the argument type can never contain an
`f64` so we will get a compile error.

```text
$ graphix test.gx
Error: in file test.gx

Caused by:
    0: at: line: 7, column: 3 in file test.gx
    1: pattern f64 will never match: nothing reaches it (4:8; the value is [i64, null, Array<i64>])
```

The message names the arm, at line 7, and what the select's argument can
be: an `i64`, a `null` or an `Array<i64>`. The arms above the `f64` one take
the arrays and the `i64`s, the `null` that is left is no `f64`, so nothing
reaches the arm and it can never match.

Guarded patterns can always not match because of the guard, so they do not
subtract from the argument type set. You are required to match without a guard
at some point. No analysis is done to determine if your guard covers the entire
range of a type.

```graphix,refused
let mut x: [Array<i64>, i64, null] = null;
x <- sys::time::timer(duration:1.s, false) ~ [1, 2, 3, 4, 5];
x <- sys::time::timer(duration:2.s, false) ~ 7;
select x {
  Array<i64> as a => array::fold(a, 0, |s, x| s + x),
  i64 as n if n > 10 => n,
  null as _ => 42
}
```

This will fail with a missing match case because the `i64` pattern is guarded
and no unguarded pattern exists that matches `i64`.

```text
$ graphix test.gx
Error: in file test.gx

Caused by:
    0: at: line: 4, column: 1 in file test.gx, in: select x { Array<i64> as a => array::f..
    1: missing match cases: nothing matches i64 (4:8)
```

This is the same error you would get if you omitted the `i64` match case
entirely.

## Matching Structure

The type predicate is optional in a pattern, and the more commonly used pattern
is structural. Graphix supports several kinds of structural matching,

- array slices
- tuples
- structs
- variants
- literals, ignore
- or alternatives

NB: In most contexts you can match the entire value as well as parts of its
structure by adding a `v@` pattern before the pattern. You will see this in many
of the examples.

The captured `v` has the type of what the arm matched in the value being
selected, not the type the pattern happens to spell out. A partial struct
pattern leaves the other fields readable, and a `_` slot keeps its real type:

```graphix
type Pair = { left: i64, right: i64 };
let p: Pair = { left: 1, right: 2 };
select p { whole@ { left, .. } => left + whole.right }
```

Over a union, `v` is the member the arm matched; in an or-pattern, where every
alternative captures the same name, it is the union of what they match.

A capture stands over a literal too. The name is the literal's value, of
the literal's type, and it fires each time the arm takes a value, which
makes it the event a literal arm acts on:

```graphix
let n = array::iter([1, 2, 3, 2]);
let mut twos = 0;
select n {
  t@ 2 => twos <- t ~ twos + 1,
  _ => never()
}
```

Over `_` or a bare name a capture would only be a second name, so it is
refused: write the name alone.

### Slice Patterns

Suppose we want to classify arrays that have at least two elements vs arrays
that don't, and we want to return a variant with a triple of the first two
elements and the rest of the array or `Short with the whole array.

```graphix
let mut a = [1, 2, 3, 4];
a <- [1];
a <- [5, 6];
select a {
  [x, y, tl..] => `Ok((x, y, tl)),
  a => `Short(a)
}
```

This program will print,

```text
$ graphix test.gx
`Ok((1, 2, [3, 4]))
`Short([1])
`Ok((5, 6, []))
```

The following kinds of slice patterns are supported,

- whole slice, with binds, or literals, e.g. `[1, x, 2, y]` matches a 4 element
  array and binds its 2nd and 4th element to `x` and `y` respectively.

- head pattern, like the above program, e.g. `[(x, y), ..]` matches the first
  pair in an array of pairs and ignores the rest of the array, binding the pair
  elements to `x` and `y`. You can also name the remainder, as we saw, e.g.
  `[(x, y), tl..]` does the same thing, but binds the rest of the array to `tl`

- tail pattern, just like the head pattern, but for the end of the array. e.g.
  `[hd.., {foo, bar}]` matches the last element of an array of structs with
  fields `foo` and `bar`, binding `hd` to the array minus the last element, and
  `foo` to field foo and `bar` to field bar.

Structure patterns (all of the different types) can be nested to any depth.

Slice patterns count toward exhaustiveness by LENGTH: a set of
unguarded slice arms whose element patterns are all binds or `_`
covers the array when their lengths cover every possible length —
which needs a head or tail (rest) pattern for the unbounded lengths,
plus an exact-length arm for each length below the rest pattern's
minimum. So this select is exhaustive with no wildcard arm:

```graphix,fragment
select a {
  [] => `Empty,
  [x, tl..] => `Cons(x, tl)
}
```

An arm carrying a guard only matches SOME arrays of its length, so it
claims no coverage. A slice arm claims its length(s) only when every
element pattern in it is irrefutable over the element type (a name, `_`,
or a tuple/struct of irrefutable patterns matching every member of the
element type). Any refutable element pattern — a literal (including
`true`/`false`), a variant tag, a type test, or a nested slice — claims
no length, so write a catch-all arm (`_ => ...` or `[_, ..] => ...`)
after refutable slice arms. A tuple or struct
of names is refutable over an element type with a member of another
shape: over `Array<[(i64, i64), i64]>`, `[(a, b), ..]` claims no
length, while over `Array<[(i64, i64), (string, string)]>` it claims
them all. Note also that a slice arm covers only arrays
of its own inferred (or written) element type: if the scrutinee is a
union of differently-typed arrays, each array member needs the whole
length ladder to check out against every slice arm's type.

Dead-arm checking is length-precise in the same way: an arm whose
every matchable length is already matched by earlier covering slice
arms can never run and is refused — `[init.., y]` after `[x, tl..]`
is dead (both match every non-empty array), and a `_` behind a
complete ladder like the one above is dead exactly as it would be
behind a full variant set. Order exact-length arms above the rest
arm that subsumes them. An arm that one earlier unguarded arm takes
whole is refused even where the scrutinee's type is not known, as over
an unannotated parameter.

A slice inside a tuple, struct or variant counts the same way, at
its own position, when its arm tests nothing else: `([], _)` and
`([x, ..], _)` cover `(Array<i64>, i64)`, and `([x, y, ..], _)` after
`([x, ..], _)` is dead. An arm that also tests another position, as
`([x, ..], 0)` does, claims no lengths. A position of several array
types counts as one array, so `` `A([]) `` and `` `A([x, ..]) `` cover
`` `A([Array<i64>, Array<string>]) ``. One that also holds a value no
slice matches (`` `A([Array<i64>, null]) ``) counts the lengths of its
arrays alone: `` `A([]) `` and `` `A([x, ..]) `` cover
`` `A(Array<i64>) ``, and an arm of its own covers the rest
(`` `A(null) ``). The slice's elements count only where they take any
value of the element type: `` `A([(a, b), ..]) `` claims no length of
`` `A(Array<[(i64, i64), i64]>) ``.

### List Patterns

Lists (see [Fundamental Types](./fundamental_types.md#list)) have
their own slice-like patterns, written with the list literal's
delimiters. `[<>]` matches the empty list, `[<a, b>]` matches a list
of exactly two elements, and `[<h, rest..>]` matches any non-empty
list, binding `h` to the first element and `rest` to everything after
it. Binding the rest is O(1) and copies nothing — the bound tail *is*
the matched list's tail, memory shared — which is what makes a
recursive walk over a list linear:

```graphix
let rec sum = |l: List<i64>, acc: i64| -> i64 select l {
  [<>] => acc,
  [<x, rest..>] => sum(rest, acc + x)
};
sum([<1, 2, 3, 4>], 0)
```

```text
$ graphix test.gx
10
```

There is no suffix form: `[<init.., x>]` is refused. Reaching the
last element of a singly linked list means walking the whole spine,
so the pattern that would hide an O(n) walk does not exist — convert
to an array if you need to work from the back. (Arrays keep both
forms because their slices are zero-copy views, so `[x, rest..]` and
`[init.., x]` are both O(1) there.)

Exhaustiveness and dead-arm checking work by length exactly as for
slice patterns: `[<>]` plus `[<h, rest..>]` covers every list, an
exact-length arm above a rest arm claims its length, a guard claims no
coverage, and an arm with a refutable element pattern claims no length.

### Tuple Patterns

Tuple patterns allow you to match tuples. Compared to slice patterns they are
fairly simple. You must specify every field of the tuple, you can choose to bind
it, or ignore it with `_`. e.g.

```("I", "am", "a", "happy", "tuple", w, _, "patterns")```

### Struct Patterns

Struct patterns, like tuple patterns, are pretty simple.

- `{ x, y }` if you like the field names then there is no need to change them
- `{ x: x_coord, y: y_coord }` but if you need to use a different name you can
- `{ x, .. }` you don't have to write every field

Consider

```graphix
let mut a = {x: 54, y: 23};
a <- {x: 21, y: 88};
a <- {x: 5, y: 42};
a <- {x: 23, y: 32};
select a {
  {x, y: _} if (x < 10) || (x > 50) => `VWall,
  {y, x: _} if (y < 10) || (y > 40)  => `HWall,
  {x, y} => `Ok(x, y)
}
```

does some 2d bounds checking, and will output

```text
$ graphix test.gx
`VWall
`HWall
`VWall
`Ok(23, 32)
```

You can replace `y: _` with `..` — a partial pattern names only the
fields it needs, and the type checker completes the rest from the
scrutinee's type:

```graphix
let mut a = {x: 54, y: 23};
a <- {x: 21, y: 88};
a <- {x: 5, y: 42};
a <- {x: 23, y: 32};
select a {
  {x, ..} if (x < 10) || (x > 50) => `VWall,
  {y, ..} if (y < 10) || (y > 40)  => `HWall,
  {x, y} => `Ok(x, y)
}
```

```text
$ graphix test.gx
`VWall
`HWall
`VWall
`Ok(23, 32)
```

This works at any nesting depth — a partial pattern inside a variant
payload (`` `Event({id, ..}) ``) completes against that payload's type.
Where several struct members that reach the arm carry all the named
fields, the pattern takes each of them, and a name is the type of its
field in every one: over `[{x: i64, y: i64}, {x: string, z: i64}]`,
`{x, ..}` binds `x` as `[i64, string]`. To take one member alone, test
for it first:

```graphix,ignore
S as {x, ..} if (x < 10) || (x > 50) => `VWall
```

Any type in scope (or an inline structural type,
`{x: i64, y: i64} as {x, ..}`) works as the test.

A type the program has not decided yet where a select stands, such as a
`never()` binding written after it or a function's unannotated
parameter, is decided by what flows into it, wherever in the program
that is. The select waits for it, and its arms are judged against what
the value turns out to be. Here `v` is one of two structs, the second
written after the select, and the partial pattern takes `a` from each:

```graphix
let b = true;
let mut z = never();
let v = select b { true => {a: [1], c: 1}, false => z };
let r = select v { {a, ..} => "[a]" };
// z is decided here, after the select
z <- {a: ["s"], c: "w"};
r
```

A name an arm binds is the type of every part that reaches it, so `a`
is an `[Array<i64>, Array<string>]` here, and the arm's body must take
both.

A function's unannotated parameter is decided by its calls, and a select
over it says what a call may pass. With no arm that takes everything,
the parameter is what the arms take between them:

```graphix
let f = |x| select (x, 0) { (`J, _) => 1, (`M, _) => 2 };
f(`M)
```

Here `x` is a `` [`J, `M] ``, and a call that passes anything else is
refused:

```graphix,refused
let f = |x| select (x, 0) { (`J, _) => 1, (`M, _) => 2 };
f(`K)
```

```text
$ graphix test.gx
Error: in file test.gx

Caused by:
    0: at line: 2, column: 1 in file test.gx
    1: missing match cases: nothing matches (`K, i64) (1:20)
```

The refusal stands at the call, and `1:20` is the select's argument, line
and column. With a last arm that
takes everything, `_ => 3`, the parameter takes any value. A pattern
that takes a value apart asks that shape of it: `|x| select (x, 0) {
((a, b), _) => a + b }` makes `x` a pair of numbers, and `|x| select x {
{a, ..} => a }` takes any struct with a field `a`.

Arms that bind the same part of a value bind one type there. No literal
or guard beside a bind narrows it, so in `` |s| select s { `A(1, a) => a
+ 1, `A(2, a) => str::len(a), _ => 0 } `` both `a` are the payload's one
type, and a call is refused for passing an `i64` where the second arm
uses a `string`. Annotate `s` with the union the payload may be, and
test the bind inside the arm.

A write made after the select is held to how the arms use what they
bind. After `let mut v = never(); let z = select v { [`J(n), ..] => n + 1, _
=> 3 }`, ``v <- [`J(1), `K]`` checks, and ``v <- [`J("s"), `K]`` is
refused, since `n + 1` takes no string. The same holds through a
tuple or a struct: over `` [(`A, z), (`B, "s")] ``, `(_, x) =>
str::len(x)` reads `z` as a string, so a later `z <- 5` is refused.

### Variant Patterns

Variant patterns match variants. Consider,

```graphix
let mut v: [`Bare, `Arg(i64), `MoreArg(string, i64)] = `Bare;
v <- `Arg(42);
v <- `MoreArg("hello world", 42);
select v {
  `Bare => "it's bare, no argument",
  `Arg(i) => "it has an arg [i]",
  x@ `MoreArg(s, n) => "it's big [x] with args \"[s]\" and [n]"
}
```

produces

```text
$ graphix test.gx
"it's bare, no argument"
"it has an arg 42"
"it's big `MoreArg(\"hello world\", 42) with args \"hello world\" and 42"
```

Variant patterns enforce the same kinds of match case checking as all the other pattern types

```graphix,refused
let mut v: [`Bare, `Arg(i64), `MoreArg(string, i64)] = `Bare;
v <- `Arg(42);
v <- `MoreArg("hello world", 42);
select v {
  `Bare => "it's bare, no argument",
  `Arg(i) => "it has an arg [i]",
  x@ `MoreArg(s, n) => "it's big [x] with args \"[s]\" and [n]",
  `Wrong => "this won't compile"
}
```

yields

```text
$ graphix test.gx
Error: in file test.gx

Caused by:
    0: at: line: 8, column: 3 in file test.gx
    1: pattern `Wrong will never match: nothing reaches it (4:8; the value is [`Arg(i64), `Bare, `MoreArg(string, i64)])
```

### Literals, Ignore

You can match literals as well as bind variables, as you may have noticed, and
the special pattern `_` means match anything and don't bind it to a variable.

### Or Patterns

An arm can match several alternative patterns, separated by `|`. Alternatives
are tried left to right, and the first one that matches structurally selects
the arm and delivers its bindings.

```graphix
select (0, 5) {
    (0, y) | (y, 0) => y,
    _ => -1
}
```

```text
$ graphix or.gx
5
```

The rules are the orthodox ones:

- **Same binds.** Every alternative must bind exactly the same names, and a
  name's type is the union of its types in the alternatives:
  `` `A(n) | `B(n) `` over `` [`A(i64), `B(string)] `` binds `n: [i64, string]`.
  Functions bound under one name are one function type where their
  signatures agree, so the name can be called. A function still open
  (`|x| x`) beside two that are not one type is refused: write its
  parameter's type.
  `(0, y) | (y, 0)` is fine over `(i64, i64)`; `1 | x` is refused (the second
  alternative binds `x`, the first binds nothing).
- **One guard per arm.** A guard written after the alternation covers the
  whole arm: `(0, y) | (y, 0) if y > 3 => y`.
<!-- XCR claude for claude: [doc-drift/low] The check does not do this. It refuses only a
repeated alternative and one after a bare name or `_`; any other alternative that cannot
match is accepted and never taken: `(1, _) | (1, 2)`, `[x, r..] | [x, _, r..]`, and ``
`A | `Z `` over `` [`A, `B] ``, where the value has no tag `` `Z ``. That is the rule as
ruled and pinned (`or_covered_alt_allowed`), so this bullet should say it, and should
warn that a misspelt tag in an or-pattern is not reported. The bullet "A shadowed
alternative is a dead-arm error" in design/or_patterns.md is wrong the same way, and
that file explains it through functions that no longer exist (`Reach::arm`,
`PatternNode::atoms`, `join_alternatives`). probe:
design/review-2026-12-26/repro/c-pattern-dead-alternative.gx (c-pattern-04) -->
<!-- 2026-12-31 gemini: Updated book/src/core/select.md and design/or_patterns.md to
state that only duplicate and post-wildcard alternatives are refused in or-patterns and
warn that unmatched/misspelled tags are not reported. -->
- **Duplicate and post-wildcard alternatives are refused.** Repeating an
  alternative (`` `A | `A ``) or placing one after a wildcard or bare name
  (`_ | p`) is an error. Other alternatives that cannot match — such as a
  more specific pattern after a broader one (`(1, _) | (1, 2)` or
  `[x, r..] | [x, _, r..]`) or an unmatched variant tag (`` `A | `Z `` over
  `` [`A, `B] ``) — are accepted and simply never taken, so a misspelled tag
  inside an or-pattern is not reported.

Alternatives nest anywhere a sub-pattern can appear: `` `A(1 | 2) `` matches
`` `A `` carrying 1 or 2. Coverage counts each alternative separately, so an
arm's alternatives can complete a set of variants or a slice length ladder —
`[] | [_, ..]` covers every array length with no wildcard.

Top-level or-patterns belong to select arms only: `let` bindings and lambda
parameters refuse them (a lambda's argument list is itself delimited by `|`,
and those positions are irrefutable anyway — an or-pattern there could never
be useful).

There is no `x@ (p1 | p2)` — patterns have no grouping parentheses. A capture
is per-alternative, and the same-binds rule keeps it symmetric:
`t@ `D(_) | t@ `E(_) => f(t)`.

## Arms That Never Fire

`never()` is a value that never arrives. It is the natural body of an
arm that has nothing to say: the arm is selected, the select produces
nothing, and nothing downstream updates until the scrutinee moves on.
It takes any number of arguments, all of which stay live and are
consumed, so `never(x)` keeps `x` running without producing it.

The type of a bare `never()` is bottom, which every type absorbs: a
select whose other arms are all `string` is itself a `string`, however
deeply the `never()` arms nest.

```graphix,fragment
let admins = select load {
  `Roster => list_admins(target),
  _ => never()
};
```

A `let mut` whose initializer is a bare `never()` takes its type from
whatever writes it, so `let mut res = never(); res <- s` types `res` as
`s` does. Where nothing fixes the type — a field, an argument, a
binding nothing writes — spell it: `never<T>()` types as `T`.

```graphix
let pick = never<[`Servers, `Clusters]>();
```

A struct literal with a `never<i64>()` field is a struct that never
materializes, since a struct fires once every field has arrived; that
is the right behaviour for a placeholder something else must write.

## Select and Connect

Using select and connect together is one way to iterate in Graphix. Consider,

```graphix
let mut a = [1, 2, 3, 4, 5];
let mut len = 0;
select a {
  [x, tl..] => {
    len <- len + 1;
    a <- tl
  },
  _ => len
}
```

produces

```text
$ graphix test.gx
5
```

This is not normally how we would get the length of an array in Graphix, or even
how we would do something with every element of an array (see `array::map` and
`array::fold`), however it illustrates the power of select and connect together.

### Writing From an Arm

A connect inside an arm is an ordinary node of that arm: it fires
when its right-hand side fires. Sample the event when the write
should run on every delivery into the arm. A constant right-hand side
never fires, unless the arm is taken in the program's first cycle, so
the check warns of it; the same goes for a call with an effect whose
arguments are all constants, and a `seq` with no trigger.

```graphix,fragment
select k.code {
  kk@ `Up => sel <- kk ~ (sel - 1),
  kk@ `Down => sel <- kk ~ (sel + 1),
  kk@ `Enter => screen <- kk ~ `Pick,
  _ => never()
}
```

An [`on` block](./on.md) around the select says it once for every arm:
each read is the value at the event, and a constant acts once an event.

```graphix,fragment
on k {
  select k.code {
    `Up => sel <- sel - 1,
    `Down => sel <- sel + 1,
    `Enter => screen <- `Pick,
    _ => never()
  }
}
```

`e ~! v` is the strict sample: `v` at each fire of `e`, and bottom
with no bank when `v` is bottom. `~` still banks: the fires that find
`v` absent are paid once when `v` fires (never on a quiet wake, and
sleeping an arm drops any unpaid bank), however many there were.
This also applies after `v` has produced a value and then gone bottom: the
next fired value pays the banked trigger; the old value does not pay it.

Both samples retain their last output while `e` is bottom: bottom is not a
trigger fire. This lets an event written as `select .. { .., _ => never() }`
leave its last sample available between events. A banked `~` can still pay
when its argument arrives. A select over that event instead goes bottom
between events.
