# Traits

A trait names a set of operations a type can support. It is declared
once, implemented per type, and used as a bound on type variables —
Graphix's traits are Rust's, spelled in Graphix.

## Declaring a Trait

```graphix
trait Show {
    // required: every implementor supplies it
    val show: fn(self) -> string;

    // overridable: the body is the default
    val twice: fn(self) -> string = |s| "[show(s)] [show(s)]"
};
```

Each item is a `val` with a function type. The type `self` is the
receiver — the type implementing the trait — and a method takes it as
a positional `self` parameter, written bare: `fn(self, n: u64) -> bytes`
is `self` followed by an ordinary named parameter. A method may use
`self` anywhere in its signature (`fn(self) -> self`), but every method
of a program's trait must take a `self` argument so calls can dispatch
on it: declaring a method that names `self` only in its result
(`fn(x: i64) -> self`) is refused at the trait declaration. Only a core
trait's runtime method (such as `Cast::from_value`, which the runtime
calls and a program never calls) may return `self` alone.

```graphix,cases
no "takes no `self` argument" trait Make { val mk: fn(x: i64) -> self }; 0
no "called by casts and writers, never by a program" Cast::from_value(1)
```

A method with a `= default` body is inherited by implementors that
do not override it. Inside a default body the trait's other methods
are visible bare (`show(s)` above), as are the items of the declaring
module.

A trait can require something of every body of a method by writing
`#[pure]` or `#[sync]` above its `val`. Each implementation's body, and
the default, then carries that assertion, and a body that breaks it is
refused by the check even when no call reaches the method. A dynamic module
with an invalid implementation fails to load. A function parameter's effects remain
the caller's to supply, as for an assertion on an ordinary function definition:

```graphix
trait Score {
    #[pure]
    val score: fn(self) -> i64
};
impl Score for i64 { let score = |x| x * 2 };
Score::score(21)
```

`#[pure]` holds a body to a pure function of its arguments: no state
(`count`, a `let mut` binding of its own), no captured `let mut` binding
(written or not), nothing that acts on the world (`println`), no raise to a
handler, nothing async, and no callee that does any of these. `dbg` is allowed, for debugging, with a warning: a
pure function may run more often than the program reads its result,
so the lines it prints say how often it ran, not how often it was
needed. `#[sync]` holds a body to the same cycle only.

The check must be able to tell what a body calls. A function held in a
structure (the value the method is called on included) or returned by a call
counts as one that may do anything, so call functions by name, or pass them as
arguments. A labeled argument's default counts only where a call leaves the
label out. A trait's method called on a
type variable (`Show::show(x)` where `x: 'a`) may be any implementation's, so
that trait must require `#[pure]` of the method too.

Trait declarations are legal in `.gx` files and in `.gxi` interface
files; an interface's declaration applies to the implementation file
automatically, like a `type`, and must not be repeated there.

## Implementing a Trait

```graphix,fragment
type Counter = Abstract<i64>;

impl Show for Counter {
    let show = |c| "Counter([c.0])"
};

impl Show for i64 {
    let show = |x| "int [x]";
    // overriding the default
    let twice = |x| "int [x], again"
};
```

An `impl` block holds one `let` per method. Each binding is checked
against the trait's signature with `self` replaced by the target
(`fn(self: Counter) -> string` above), so the lambdas need no
annotations. A required method left out is a compile error; a method
the trait does not declare is too. The trait's methods are visible
bare inside the block, so one method may call another: a bare name there
is the trait's method, dispatched on its argument as anywhere else, in
whichever order the block writes the two. A method only the runtime
calls (`Cast`'s two, `Eq::hash`) is not called by a sibling either; put
what they share in a function outside the `impl`. In a default body, and
in a generic impl where the argument's type holds a type parameter
(`Array<'a>`), such a call is not settled until the method is used, so a
method required `#[pure]` or `#[sync]` calls there only trait methods whose
`val` requires it too.

Inside an `impl`, the type `self` is the target wherever the block
writes a type: a method's own annotations, its `let`'s, and any lambda,
cast or type test inside it. In `impl Show for i64`, `|x: self| "int
[x + 1]"` reads `x: i64`.

A method's type variables are each call's to pick, so a method must be
as general as its declaration, a default included. Under `val put:
fn(self, x: 'a) -> 'a`, a method that keeps its argument in a binding
outside it, `let mut y = never(); impl Put for C { let put = |s, x| { y <-
x; x } }`, would have one type for every call, and is refused: give `y`
a type that holds every `'a` (`let mut y: Any = never()`). A method whose
value is a lambda or reads a generic binding (`let put = id`) is as generic as
that binding, as an immutable `let` of it is. Any other value (a struct field
`s.g`, a tuple element `(f, 1).0`, a call's result, a `let mut` binding) is one
monomorphic instance, whose types all uses share: under a polymorphic method
signature it is refused, and the way out is to write the method as a lambda.

`impl Trait for Target;` (no body) implements a trait whose methods
all have defaults, and is the form an interface file uses to declare
that the implementation provides the impl (see below).

### Parameterized targets

```graphix,fragment
impl<'a: Show> Show for Array<'a> {
    let show = |xs| "\[[str::join(#sep: ", ", array::map(xs, Show::show))]\]"
}
```

The head's type variables are declared in `impl<..>` with their
bounds; every one must occur in the target. `Array<i64>` then
implements `Show` exactly when `i64` does.

### Where an impl may be written

Implementations are global facts: once the module holding one loads,
the impl applies everywhere the trait is used, with one exception
between sibling modules: an impl that a module with an interface adds
in its body applies in its siblings only when the interface declares
it (`impl Show for i64;`); the code after the modules sees it either
way ([Sub-module Visibility](../modules/interfaces.md#sub-module-visibility)).
To keep that coherent,
an `impl` is restricted to where its author answers for it:

- an **abstract type** (`Abstract<..>` or Rust-backed) may be
  implemented in the type's package or the trait's package;
- **any other type** — a primitive, `Array<..>`, a struct, a tuple, a
  variant, an alias — only inside the **trait's own package**, except
  under a **constructor trait** (one over `self<'a>`, such as
  `Collection`): there a named type (`L<'_>`, even a union alias) may be
  implemented in the package that defines the name or the trait's
  package, which is how a script implements `Collection` for its own
  `L` ([Collection](./collection.md)).

A structural type is its shape, so `impl Show for {x: i64, y: i64}`
would apply to every `{x: i64, y: i64}` in the program; only the
trait's author may decide that. A type that should carry behaviour
gets a name: `type Point = Abstract<{x: i64, y: i64}>`. Unions are
never targets (each member is implemented separately) outside a
constructor trait's named head, and one implementation per (trait, type)
is enforced.

## Calling Trait Methods

A trait's methods live under the trait's name, like a module's items:

```graphix,fragment
Show::show(Counter(42));

// or `use Show::*`
use Show::{show, twice};
show(7);
twice(Counter(1))
```

A call resolves to the implementation selected by the type of the
`self` argument — statically, when the program is compiled. That is
what makes a trait call as cheap as any other static call (and lets it
fuse into the JIT). If the self type is not known at the call, the
call is a compile error: annotate the argument.

### Dispatch over a union

When the self type is a union of implementors, the call picks the
member's method by the value it is given, as the `select` you would
otherwise write does, one arm per member:

```graphix,fragment
let v: [i64, Counter] = select flag { true => 1, false => Counter(2) };
// picks as: select v { i64 as x => show(x), Counter as x => show(x) }
show(v)
```

It is still a call, and fires as one: when the method it picks does. A
receiver that fires at the call is the method's argument and nothing
more, so `read(go ~ sock, n)` over `[TcpStream, TlsStream]` answers once
for each read, as it does over one of them. (The `select` written by
hand fires when `v` does, with what its arm holds.)

Every member needs an implementation. Two spellings of one type are one
member. Where one member holds another (`Array<i64>` beside
`Array<[i64, string]>`) the narrower is tested first. The call narrows
only the `self` argument, so a trait with a method that takes `self`
anywhere else (as another parameter's type, or in the bound of a type
variable) cannot be called on a union: write the `select` yourself there.
(`Eq::eq` and `Ord::cmp` are the exception: they are the operators, and
test no member.)

A call is refused where two members may share a value and neither holds
the other: `[1]` is a value of both `Array<[i64, string]>` and
`Array<[i64, null]>`, and the empty array is a value of every array type
(the empty list and the empty map likewise), so nothing says which
implementation such a value would take. Give the value one member's
type. Where it must stay a union, write the `select`: a value of both
takes the arm you wrote first, and that arm names its member's type
again, since its bind holds only the values that reach it:

```graphix,fragment
select v {
  Array<[i64, null]> as a => { let a: Array<[i64, null]> = a; show(a) },
  Array<[i64, string]> as a => show(a)
}
```

A union call is also refused if a member is a function or holds one (including
in a parameterized abstract type's arguments, such as `Bx<fn(q: i64) -> i64>`),
because a runtime type test cannot match a function type. When only one member
holds a function, write a `select` that matches the other members and binds the
function-holding member as the catch-all arm. A parameterless abstract wrapper
(`type Wrap = Abstract<fn(q: i64) -> i64>`) carries its own runtime tag and
dispatches over a union normally. When a union member holds a declared type
variable (`['a, null]`, `[Array<'a>, null]`), bound the variable with `NoFun`
(or a stronger bound such as `Data`, `Concrete`, `PackData`, `JsonData` or
`TomlData`) so no call can instantiate it to a function; `NoFun` accepts
non-`Cast` abstract types as well.

## Traits as Bounds

A trait names no value's type; it constrains a type variable:

```graphix,fragment
let describe = 'a: Show |x: 'a| "<[show(x)]>";
describe(3);
describe(Counter(4))
```

Inside `describe`, `show(x)` resolves per use: each call site of
`describe` elaborates the body with its own argument type, so `3`
dispatches to `i64`'s `show` and `Counter(4)` to `Counter`'s.

Writing the trait as a parameter's type is shorthand for a fresh
bounded variable per parameter:

```graphix,fragment
// the same as 'a: Show, 'b: Show |a: 'a, b: 'b| ...
let both = |a: Show, b: Show| "[show(a)] [show(b)]"
```

Bounds combine with `+`: `'a: Show + Ord`, `fn<'s: Read + Write>(s: 's)`.
A trait anywhere else in a type — a return type, a field, an array
element — is an error, since no value has a trait as its type.

A function whose signature was written before an implementation
existed still accepts the new type: bounds are checked at each use,
against the implementations known then.

## Supertraits

A trait can name others after its name. A type that implements it
implements each of them too:

```graphix,fragment
trait Shape { val area: fn(self) -> f64 };
trait Solid: Shape { val height: fn(self) -> f64 };

let volume = |s: Solid| Shape::area(s) * Solid::height(s)
```

`volume` asks only for a `Solid`, and calls `Shape::area` on it: what
is bounded by a trait can be used wherever one of its supertraits is
asked for. A method is still called through the trait that declares it
(`Shape::area`, never `Solid::area`). Several supertraits are joined
with `+`, and each must be declared before the trait that names it.

An implementation needs the supertraits' implementations for the same
type. `impl Solid for Box` without an `impl Shape for Box` is refused,
and the message names the impl to write. The two can be written in
either order.

A trait may have no methods at all. Such a marker says something about
the types that implement it, and with a supertrait it stands for that
trait's methods under a narrower name.

## Sealed Traits

`#[sealed]` above a trait leaves it to its own package to implement:

```graphix,fragment
#[sealed]
trait Native: Shape {}
```

Any module of the package can write `impl Native for ..`. Another
package cannot, whatever the type. The set of types that hold a sealed
trait is then closed by its author, which a function can rely on.

## Traits in Interface Files

```graphix,sig
// m.gxi
trait Show { val show: fn(self) -> string };
type Counter;
impl Show for Counter;
val make: fn(x: i64) -> Counter
```

```graphix,fragment
// m.gx
type Counter = Abstract<i64>;
impl Show for Counter { let show = |c| "Counter([c.0])" };
let make = |x| Counter(x)
```

The interface declares the trait (with its defaults, if any) and
`impl Show for Counter;` promises the implementation; a consumer
compiles against the interface and calls `m::Show::show(m::make(9))`.
A trait declared only in the `.gx` file is private to that module.

## The Core Traits: Eq, Ord and Display

Three traits are built into core and consulted by the language
itself:

```graphix
trait Eq {
    #[pure] val eq: fn(self, other: self) -> bool;
    #[pure] val hash: fn(self) -> Any
};
type Ordering = [`Less, `Equal, `Greater];
trait Ord { #[pure] val cmp: fn(self, other: self) -> Ordering };
trait Display { #[pure] val fmt: fn(self) -> string };
```

`==` and `!=` consult `Eq`; `<`, `>`, `<=` and `>=` consult `Ord`;
string interpolation, `print`, `println`, `dbg` and `log` consult
`Display`. The implementation is attached to the VALUE: wherever an
abstract value with an implementation is compared or printed —
directly, nested inside an array or a struct, as a map key, in
`array::sort`, `min`/`max` or `uniq` — the implementation is called;
everything else takes the structural case (compare values, or print
them as Graphix syntax). Every type has the structural default, so
the core traits hold as bounds for every type, and the dispatchers
work on every value: `Eq::eq(1, 1)` is `1 == 1`. `Eq::eq` and `Ord::cmp`
take any union the operators take, though both of their parameters are
`self`: with `u` and `v` of type `[i64, string]`, `Ord::cmp(u, v)` orders
them as `u < v` does.

Each comparison uses only its own trait implementation. An `Eq` implementation
allows equality on its abstract type without examining the representation,
but ordering still requires that representation to be ordered unless `Ord`
is also implemented. Likewise, `Ord` does not supply equality or excuse an
ambiguous representation from the `Discernible` check.

A case-insensitive key, equal however it is capitalized:

```graphix
type Key = Abstract<string>;
impl Eq for Key { let eq = |a, b| str::to_lower(a.0) == str::to_lower(b.0) };

// true: the implementation
Key("Foo") == Key("FOO");
// true: called per element
[Key("a")] == [Key("A")];
// false: the i64s differ
(Key("x"), 1) == (Key("X"), 2)
```

`array::dedup` hashes the values it keeps. An `Eq` implementation can
add `hash`, the part of the value its `eq` reads, which is what gets
hashed; two values `eq` calls equal must give equal parts. Without
`hash`, every value of the type hashes alike: the result is the same,
but a dedup of many distinct values compares each with every other.

```graphix,fragment
impl Eq for Key {
    let eq = |a, b| str::to_lower(a.0) == str::to_lower(b.0);
    let hash = |k| str::to_lower(k.0)
};
```

A color that prints as its hex triplet, wherever it appears:

```graphix
type Color = Abstract<{r: i64, g: i64, b: i64}>;
impl Display for Color { let fmt = |c| "#[c.0.r][c.0.g][c.0.b]" };

let red = Color({r: 255, g: 0, b: 0});
// #25500
println("[red]");
// [#25500, #25500]
println([red, red]);
// {fg: #25500, n: 3}
println({fg: red, n: 3})
```

Outside core only an abstract type may implement a core trait (the
rule of the previous section). For a parametric abstract type
`T<'a, ..>`, an `Eq` or `Ord` implementation must be uniform across all
instantiations of `T`: it takes `T`'s own distinct parameters with no
concrete specialization (`impl Eq for Opt<i64>` is refused), adds no
bounds beyond what `T` itself declares, and every parameter bound must
be union-closed (`Any`, `Ordered`, `Discernible`, `Data`, `NoError`, `NoFun`,
`Concrete`, `Number`, `Real`, `Int`, `Primitive`, and concrete types or
unions — not `Singleton`, `OneNumber`, `Function`, `JsonData`,
`TomlData`, `PackData`, or any trait, including `Eq`/`Ord`/`Display`).
Its methods compare the payload with the operators or with `Eq::eq` and
`Ord::cmp`, and print it with `"[...]"`: `Display::fmt` does not take every
union two instantiations can make, so it needs `Display` in the parameter's
bound (as in any function), or a bound such as `Number` or `[i64, string]`
whose types it can always tell apart. That guarantees mixed
instantiations of `T` (for example under `Any` or a union `[T<i64>,
T<string>]`) compare through that single implementation rather than
falling back to structural comparison. `Display` and `Cast` remain free
to specialize or add bounds.

A core trait's method runs inside the comparison or the print, as many
times as the comparison needs, a sort or a map lookup included, so core
declares it `#[pure]`: a body that counts, prints, waits on a timer, or
captures a `let mut` binding (written or not) is a compile error. Any
`let` captured by an `Eq`, `Ord`, `Display`, or `Cast` implementation
must stand above the first use of the type: a statement that mentions it,
itself or through a function it names, and does more than build values.
Literals, constructors, functions, tuples, structs, arrays and reads of
other `let`s only build values, so constants of the type may stand in any
order:

```graphix
type Level = Abstract<string>;
let low = Level("low");
let high = Level("high");
impl Ord for Level {
    let cmp = |a, b| Ord::cmp(a.0 == high.0, b.0 == high.0)
};
"[low < high]"
```

A map literal compares its keys, so it is a use, and so is a call or an
operator that mentions the type. An `impl` or a `trait` runs nothing where
it stands: what its methods use counts at the first statement that can run
them, wherever the `impl` is written. In

```graphix,ignore
let n = Show::show(1);
let k = 10;
impl Ord for Level { /* reads k */ };
impl Show for i64 { let show = |x| map::len({Level("low") => x}) };
```

the call `Show::show(1)` compares `Level`s before `k` has a value, so it is
refused: `let k` goes above it. The compiler does not ask which `impl` of
`Show` a call takes. A type that holds `Level` in its representation
counts as `Level` here. The `let` itself is held to this too: `let n =
map::len({Level("low") => 1})` cannot be read by `Level`'s `Ord`, which
would run before `n` has a value. Direct self-dispatch inside an `Eq`, `Ord`, or `Display`
implementation (`a == b`, `a < b`, `"[w]"`) is also refused at compile
time — compare or format the payload (`a.0`) instead (structural
recursion on pattern-bound sub-values in `select` arms stays allowed),
and an `Eq::hash` returning `self` hashes its payload.

Because the implementation rides the value, a MAP is keyed by the
user's `Ord`:

```graphix
type T = Abstract<i64>;
impl Ord for T {
    // reversed
    let cmp = |x, y| select (x.0, y.0) {
        (a, b) if a < b => `Greater,
        (a, b) if a > b => `Less,
        _ => `Equal
    }
};
let m = {T(0) => 0, T(1) => 1, T(2) => 2};
// {T(2) => 2, T(1) => 1, T(0) => 0}
"[m]"
```

and an `Ord` that calls two payloads equal unifies them as keys —
inserting `Key("A")` replaces `Key("a")` under a case-insensitive
order. A map consults `Ord` only (like a B-tree); keeping an `Eq`
implementation consistent with the order is the implementor's duty,
as it is in Rust. Likewise the implementation must be a consistent
total order — one that answers differently across cycles corrupts
the maps keyed by it. Because maps store keys in the order active
when they were built, any map already keyed by a type before a late
`impl Ord` arrives (for instance in a later REPL input) or before a
dynamic module reload changes a `sig`-declared `Ord` keeps its
previous order and must be rebuilt (for example with
`map::from_array(map::to_array(m))`) for lookups to use the new order;
the compiler warns when a late `impl Ord` is registered or when a
dynamic module reload changes the `Ord` method's text.

If an implementation produces no value for some pair (an error
dropped with `$`, say), the comparison still needs an answer that
preserves the total order — for the comparison operators (`==`, `!=`,
`<`, `<=`, `>`, `>=`) as well as maps and sorts. The rule is per key,
like NaN's: a key the implementation bottoms on sorts below every real
key and equals its fellow bottom keys. A `fmt` that produces nothing
prints the structural form and logs a warning.

Values compared where no Graphix code can run — on the wire, in the
REPL's echo of a bare expression — compare and print structurally.

## Abstract Types in Data: Cast

An abstract type hides its representation, so data can't make one by
shape: a cast, a typed read (`json::read`, `pack::read`,
`sys::net::subscribe`, a `db` tree) and a writer (`json::write_str`,
`pack::write_bytes`, `sys::net::publish`, a `db` insert) reach an
abstract type only through its implementation of the core trait `Cast`:

```graphix,ignore
trait Cast {
    #[pure]
    val to_value: fn(self) -> Any;
    #[pure]
    val from_value: fn(v: Any) -> Result<self, `InvalidCast(string)>
};
```

A writer (or a `cast<T>(v)` out of the abstract type into another type)
converts through `to_value`, and a read or cast into it makes the value
with `from_value`, which may refuse the data:

```graphix,ignore
type Sorted = Abstract<Array<i64>>;
impl Cast for Sorted {
    let to_value = |s: Sorted| s.0;
    let from_value = |v| select cast<Array<i64>>(v) {
        error as e => e,
        a => select array::sort(a) == a {
            true => Sorted(a),
            false => error(`InvalidCast("not sorted"))
        }
    }
};
let s: Result<Sorted, json::ReadError> =
    json::read("{\"Sorted\": \[2, 1\]}")
```

`s` is the error `can't cast [2, 1] to Sorted: not sorted`. JSON and TOML
write an abstract value inside an object its type's name keys
(`{"Sorted":[1,2]}`), so a union of abstract types and variants reads
back, and `Transparent<T>` writes one bare ([json](../stdlib/json.md)).

Only the module that defines the type implements `Cast`, where the
representation is visible, and a method it leaves out is the
representation itself: `impl Cast for Point {}` reads and writes
`Point` as its representation, checked by nothing but the cast to it.
A representation that holds a function or a reference crosses no
data, so its implementation writes both methods. A type with no
implementation is refused by the compiler wherever data would carry
it: as a cast's target, as a cast's source when the target cannot hold
it directly, as a read's target, or as a written value. A program
never calls `to_value` or `from_value` itself.

A writer's value has the bound `'a: Data`: no function, no reference,
and no abstract type without `Cast`.

## Constructor Traits: `Collection`

A trait's receiver can be a type *constructor* rather than a type.
Writing `self<'a>` in a method signature — `self` applied to an
element type — makes the trait a constructor trait: a receiver's type
is decomposed on its outermost form, its last type parameter becomes
`'a`, and what remains (`Array<'_>`, `Map<string, '_>`, `List<'_>`, a
program's own `Tree<'_>`) selects the implementation. Core's
`Collection` is the one in the standard library:

```graphix
trait Collection {
    val fold: fn(self<'a>, init: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e) -> 'b throws 'e;
    // null drops an element, `Keep(v) keeps v, null included
    val filter_map: fn(self<'a>, f: fn(x: 'a) -> [`Keep('b), null] throws 'e) -> self<'b> throws 'e;
    val flat_map: fn(self<'a>, f: fn(x: 'a) -> self<'b> throws 'e) -> self<'b> throws 'e;
    // a default, as are filter, find, find_map and len
    val map: fn(self<'a>, f: fn(x: 'a) -> 'b throws 'e) -> self<'b> throws 'e
        = |c, f| filter_map(c, |x| `Keep(f(x)))
};
```

`fold`, `filter_map` and `flat_map` are required. The rest derive from
them — `map`, `filter`, `find`, `find_map`, `len`, `is_empty`,
`contains`, `all`, `exists`, `count`, `sum`, `product`, `min`, `max` and
`to_array` — and an implementation overrides any it can do better. Core
implements it for `Array`, `Map` (a map is a collection of its *values*:
`map(m, f)` keeps the keys) and `List`, all three through their
intrinsics. Call the methods through an alias, and `C::map(c, f)` means
the same thing whatever `c` is:

```graphix
use Collection as C;
// [2, 4, 6]
C::map([1, 2, 3], |x| x * 2);
// 6
C::fold(list::from_array([1, 2, 3]), 0, |a, x| a + x);
// 1
C::len(C::filter({"a" => 1, "b" => 20}, |v| v > 5));
// 21
C::sum({"a" => 1, "b" => 20})
```

`use Collection::*` brings the methods in bare, and with them takes
core's own `filter`, `count`, `all`, `min` and `max` away for the rest
of the block: those are functions of a value over time, not of a
collection. The alias keeps both.

An implementation's head names the constructor with the hole `'_` as
its last parameter:

```graphix
type Bag<'a> = Abstract<Array<'a>>;
impl Collection for Bag<'_> {
    let fold = |b, init, f| array::fold(b.0, init, f);
    let filter_map = |b, f| Bag(array::filter_map(b.0, f));
    let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
};
use Collection as C;
// 2, through the defaults
C::len(C::filter(Bag([1, 2, 3, 4]), |x| x > 2))
```

`'_` is legal only there. A program's own linear or tree structure
implements the three methods as recursions — an activation per
element, see [Recursion](../functions/recursion.md) — and gets the
rest.

A parameter typed by a constructor trait is a constructor variable
applied to a fresh element, and each call site resolves it for its
own receiver:

```graphix,fragment
let total = |c: Collection| C::fold(c, 0, |a, x| a + x);
// 10
total([1, 2]) + total(list::from_array([3, 4]))
```

`|c: Collection|` hides the constructor, which is enough when the
result is not the same shape (`total` returns a scalar). To *preserve*
the container — return the same kind of collection with a new element
— name the constructor and apply it:

```graphix,fragment
let sqr = 'c: Collection, 'a: Number + Singleton |c: 'c<'a>| -> 'c<'a> C::map(c, |n| n * n);
// Array<i64> [1, 4, 9]
sqr([1, 2, 3]);
// Map<string, i64>
sqr({"a" => 2, "b" => 3})
```

`'c: Collection` binds the constructor; `'c<'a>` applies it to the
element, so `-> 'c<'a>` returns the *same* container: an `Array` in
yields an `Array` out, a `Map` a `Map` — checked, not widened to "some
collection." The bound stays on `'c`, the constructor; the `<'a>` only
marks where it is applied. `'a: Number + Singleton` constrains the element
to one numeric type, which `n * n` needs. (There
is no `'c<'a>: Collection` quantifier form: the bound belongs on the
constructor `'c`, not on the application.)

The receiver must have a last type parameter: a union of collections,
a struct or a bare primitive is not a constructor, and an impl head
whose last parameter is filled (`impl Collection for Bag<i64>`) is
refused. Outside the trait's own package, a constructor trait's target
must be an `Abstract<..>` type (`type Bag<'a> = Abstract<..>`), just as
for ordinary traits. A trait spells its receiver one way throughout —
`self<'a>` in every signature, or `self` in every signature.

A parameter typed by a constructor trait can say what the elements
are: `|c: Collection<string>|` takes any collection of strings, and
`|c: Collection<'a>, x: 'a|` ties the element to another parameter.
With no argument (`|c: Collection|`) the element is whatever the
collection holds.

### `CoreCollection`

`Array`, `List` and `Map` are the collections the runtime provides, and
`CoreCollection` is the sealed trait the three implement, with
`Collection` as its supertrait. A standard-library function that
accepts any of them says so in its signature:

```graphix,fragment
let size = |c: CoreCollection<string>| C::len(c);
size(["a", "b"]);
size([<"a">]);
size({1 => "a"})
```

A collection a program defines is a `Collection` and not a
`CoreCollection`, since the trait is sealed.

## Current limits

- Traits take no type parameters and declare no associated types. The
  one argument a constructor trait's name takes, in a parameter's type,
  is the element.
- A constructor trait decomposes its receiver on the outermost form
  only, and a union of collections has no implementation (dispatch
  over a union receiver is for plain traits).
- Hashing is `Eq::hash`, not a trait of its own (`Map` is ordered by `Ord`).
- A `==` or `<` whose implementation sits inside a composite (an
  `Array<Key>`) runs on the node-walk; one on the whole type is a
  static call and fuses like any call.
