# Interface Files

Interface files (`.gxi` files) define the public API of a module. They serve a
similar purpose to `.mli` files in OCaml or header files in C: they declare what
a module exports without revealing the implementation details.

## Why Use Interface Files?

Interface files provide several benefits:

- **API Documentation**: They serve as clear documentation of a module's public API
- **Encapsulation**: Implementation details not in the interface are hidden from users
- **Type Checking**: The compiler verifies that implementations match their interfaces
- **Stability**: Changing internals won't break dependent code as long as the interface is preserved

## File Naming Convention

For a module named `foo`:
- Implementation file: `foo.gx`
- Interface file: `foo.gxi`

For hierarchical modules using a directory:
- Implementation file: `foo/mod.gx`
- Interface file: `foo/mod.gxi`

The interface file must be in the same directory as the implementation file.

## Interface Syntax

Interface files contain declarations of what the module exports: values,
types, sub-modules, traits and trait implementations, and the imports those
declarations need.

### Value Declarations (val)

Declare exported values and their types using `val`:

```graphix,sig
val add: fn(a: i64, b: i64) -> i64;
val greeting: string;
val config: Array<i64>;
```

The implementation must provide bindings with matching names and types.
A `val` declaration also acts as the type annotation on its implementing
top-level `let` in the `.gx` file — you do not need to repeat parameter
types, return types, `throws`, constraints, or monomorphic value types in
the implementation. For example, `val x: [i64, null]` over `let x = 3`
types `x` directly at `[i64, null]`, and `val f: fn(x: [i64, null]) -> i64`
over `let f = |x| x$` gives `x` the type `[i64, null]` inside the body.
If you write an explicit annotation on the `let` or lambda in the `.gx`
file, your written annotation is kept and checked against the `val` at the
interface boundary.

### Type Definitions (type)

Export type definitions that users of the module can reference:

```graphix
type Color = [`Red, `Green, `Blue];
type Point = { x: f64, y: f64 };
type Result<'a, 'e> = ['a, Error<'e>];
// abstract: defined in the implementation
type Handle;
// a public newtype
type Meters = Abstract<f64>;
```

Types can be polymorphic and recursive, just like in regular Graphix code.

### Module Declarations (mod)

Declare sub-modules that the module exports:

```graphix,fragment
mod utils;
mod parser;
```

Each declared sub-module should have its own implementation file (e.g.,
`utils.gx`) and optionally its own interface file (`utils.gxi`).

### Use Statements (use)

Import names the interface's own declarations need:

```graphix,fragment
use super::{Client, Response};
use sys::io::Read;
```

A `use` in the interface applies to the implementation automatically —
don't repeat it in the `.gx` file. It is a private import, not a
re-export: it does not make the imported names part of the module's
public API. The reverse is not true: an interface sees only what it
imports or declares itself, so a type it names must be imported here
even when the implementation imports it too.

### Trait Definitions (trait)

A trait the module exports is defined in the interface, written as it would
be in a `.gx` file (see [Traits](../udt/traits.md)):

```graphix
trait Show {
    val show: fn(self) -> string
};
```

The implementation does not define it again.

### Impl Declarations (impl)

`impl Trait for Type;` declares that the implementation provides that trait
implementation:

```graphix,fragment
impl Show for Point;
impl<'a: Show> Show for Array<'a>;
```

The body of the impl is in the `.gx` file. An impl the interface does not
declare is hidden from the module's siblings (see [Impls Between
Siblings](#impls-between-siblings)).

## A Complete Example

Let's create a simple math utilities module with an interface.

**math.gxi** (interface):
```graphix,sig
/// Add two numbers
val add: fn(a: i64, b: i64) -> i64;

/// Subtract the second number from the first
val sub: fn(a: i64, b: i64) -> i64;

/// Common mathematical constants
type Constants = {
    pi: f64,
    e: f64
};

val constants: Constants;
```

**math.gx** (implementation):
```graphix
let add = |a, b| a + b;
let sub = |a, b| a - b;

let constants = { pi: 3.14159265359, e: 2.71828182845 };

let internal_helper = |x| x * 2
```

Note that the `Constants` type is defined in the interface and automatically
available in the implementation - defining it again there is an error. Also,
`internal_helper` is not in the interface, so it is not accessible to users of
the module.

**main.gx** (usage):
```graphix,fragment
mod math;

let result = math::add(1, 2);
let pi = math::constants.pi
```

Calling `math::internal_helper(5)` here would be an error: it is not exported.

## Interface and Implementation Relationship

When a module has an interface file:

1. **Type definitions, traits, `mod` statements, and `use` statements**
   declared in the interface automatically apply to the implementation. A
   type or trait the interface defines must not be defined again in the `.gx`
   file. The one exception is a type the interface hides (`type T;`): the
   implementation defines it, as `type T = Abstract<..>`. A `mod` or
   `use` only the interface declares takes effect in the implementation
   after everything the interface lists before it, in whatever order the
   implementation declares those: a submodule the interface lists after
   `val y` can read `super::y`.

2. **Value declarations (`val`)** specify what bindings must exist in the
   implementation and annotate their implementing top-level `let` bindings
   when those bindings leave their types unwritten (so types are written
   once in the interface rather than repeated in the `.gx`). Any explicit
   annotation written in the `.gx` is preserved and checked against the
   `val`.

3. **Extra items allowed**: The implementation may contain additional items not
   in the interface; these are simply not accessible to users of the module.

If the implementation doesn't match the interface, you'll get a compile-time error.

## Documentation Comments

Interface files support documentation comments using `///`. These comments
document the exported items and are the primary place to document your module's
public API:

```graphix,sig
/// Filter an array, keeping only elements where the predicate returns true.
/// 
/// The predicate function is called for each element. Elements for which
/// the predicate returns true are included in the result.
val filter: fn(a: Array<'a>, f: fn(x: 'a) -> bool throws 'e) -> Array<'a> throws 'e;
```

## Polymorphic Functions

Interface files fully support polymorphic type signatures:

```graphix,sig
/// Transform each element of an array using function f
val map: fn(a: Array<'a>, f: fn(x: 'a) -> 'b throws 'e) -> Array<'b> throws 'e;

/// Fold an array into a single value
val fold: fn(a: Array<'a>, init: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e) -> 'b throws 'e;
```

Type variables (like `'a`, `'b`, `'e`) work the same as in regular type
annotations: each use of `map` picks its own `'a` and `'b`. A variable
stands only inside a function type, where each use can pick it. One
outside every function type, as in `val v: Array<'a>`, would be one type
that every use shares, so it is refused: declare the val at one type,
`val v: Array<i64>`.

The implementation must be as general as its `val`. Under `val f: fn(x:
'a) -> 'a`, an implementation that keeps its argument in a binding
outside it, `let y = never(); let f = |x| { y <- x; x }`, has one type
for every call, and is refused: give `y` a type that holds every `'a`
(`let y: Any = never()`), or declare `f` at one type. So is one that
calls a function a call returned, `let k = mk(); let f = |x| k(x)`: the
call's result is one instance, so write a lambda in its place, `let k =
|x| ..`. So is one that something writes, `let f = |x| x; f <- |x| x`,
whose writers share one type: declare `f` at one type.

A `val` whose type holds a variable is generic wherever its function
types stand: in a struct (`val c: {f: fn(x: 'a) -> 'a}`), an array or a
type alias, and with its own quantifiers written (`val f: fn<'a:
Any>(..)`) or not; each use takes it at its own types. A function type
with quantifiers of its own stands only as the val's whole type: inside
its data, `val c: {f: fn<'b: Any>(x: 'b) -> 'b}`, it is refused. A name
that copies a generic `val` and is written locally, `let g = m::c; g <-
..`, is one instance of it: what is written decides its type for every
use of `g`.

Direct writes (`<-`) and writable references (`&mut`) are restricted to
bindings declared in the same module. A `val` exported by another module
is read-only from outside; to allow callers to write to module state,
export a writable reference (`val v: &mut T`, written via `*m::v <- ..`)
or a setter function.

## Module Hierarchies

For module hierarchies, each level can have its own interface. Here's an example
structure:

```
mylib/
  mod.gx      # Root implementation
  mod.gxi     # Root interface
  utils.gx    # Sub-module implementation
  utils.gxi   # Sub-module interface
  parser/
    mod.gx    # Nested module implementation
    mod.gxi   # Nested module interface
```

The root interface (`mod.gxi`) declares the sub-modules:

```graphix,sig
// mod.gxi
type Config = { name: string, version: i64 };
val config: Config;

mod utils;
mod parser;
```

## Sub-module Visibility

<!-- CR claude for claude: [doc-drift/low] "Module and type names are visible whatever
their order, but values are not" is only half true. It holds for a type the parent
declares: a child reads a `type T` declared below its `mod child;`. It fails for a
module: a sibling declared below `mod child;` can be imported (`use super::other;`
checks), but nothing in it can be named, its types included ("undefined type other::Q in
p::child", "other::w not defined"). Say that a child sees its parent's types whatever
their order, and a sibling module's contents only when that sibling's `mod` stands above
the child's. probe:
design/review-2026-11-16/repro/book-modules-udt-later-module-invisible.sh
(book-modules-udt-06) -->
A sub-module sees nothing of its parent implicitly — it imports what it
needs with `use super::...`. Module and type names are visible whatever
their order, but values are not: a module's body runs where its `mod`
statement stands, so a value it imports from its parent must be bound
above that `mod`. Place `mod` after the values the child imports, as the
example below does. A `mod` declared only in the `.gxi` stands in the
body after the body's declarations of everything the interface lists
before it, so a body statement above the last of those cannot read the
child's values.

Privacy follows Rust's rule: a private item is visible to its defining
module and that module's descendants. So a sub-module may
`use super::private_setup` even when `private_setup` is not exported in
the parent's interface — privacy hides items from *users* of the
module, not from the module's own subtree.

Whether the sub-module itself is exported is controlled by the
interface: a `mod child;` in the `.gxi` exports it, a `mod child;` only
in the `.gx` keeps it private to the parent's subtree.

Example:

```graphix,sig
// parent.gxi
val public_helper: fn(x: i64) -> i64;
mod child;
```

```graphix,ignore
// parent.gx
let private_setup = ...;
let public_helper = |x| x + 1;

mod child;
```

```graphix,fragment
// parent/child.gx
// both visible here
use super::{private_setup, public_helper};
```

### Impls Between Siblings

<!-- CR claude for claude: [doc-drift/medium] The rules in this section and the next
hold only for a module that has its own .gxi, which is a unit of the check
(design/parallel_compile.md, Module checks). The two rules are: an undeclared impl is
hidden from siblings, and a module may not decide a type the code around it left open. A
sibling without an interface sees the hidden impl, so b's `Show::show(1)` is accepted
unless b has a b.gxi. The p.gx / p/c.gx example below shows no p/c.gxi, so as written
the check accepts it, contrary to "The check refuses it". Say that both rules are about
modules with interfaces, add `p/c.gxi` to the example, and drop the `use super::Show;`
that a.gx repeats, which "Use Statements" above says not to repeat. probe:
design/review-2026-11-16/repro/book-modules-udt-interface-rules-need-gxi.sh
(book-modules-udt-03) -->
Siblings reach each other only through their interfaces, trait
implementations included. An `impl` that a module with an interface
adds in its body without declaring it in its `.gxi` is hidden while
the module's siblings are checked; the code after the modules sees it.
Declare it in the interface to make it visible to the siblings:

```graphix,sig
// a.gxi
use super::Show;
val x: i64;
impl Show for i64;
```

```graphix,fragment
// a.gx
use super::Show;
impl Show for i64 { let show = |x| "int [x]" };
let x = 1
```

Without the declaration, a sibling's `Show::show(1)` is refused: "i64
does not implement Show here: the impl in module /a is not in its
interface (declare `impl Show for i64;` there)".

### A Module Decides Only Its Own Types

A module with an interface is checked on its own, beside its
siblings, so its check may not decide a type the code around it left
open. Here the parent leaves the type of `cell` open and the child,
which has an interface, would decide it by writing to it:

```graphix,fragment
// p.gx
let cell = never();
let v = 1;
mod c;
```

```graphix,fragment
// p/c.gx
use super::cell;
let w = 2;
cell <- w
```

The check refuses it: "the check decides a type the code around the
module left open: annotate `cell`". Annotate the binding where it is
declared, `let cell: i64 = never();`, and the child's write is checked
against that type.

## Interfaces with Netidx Modules

Interface files also work with modules stored in netidx. The naming convention
is the same as for files: if your module implementation is at
`/libs/graphix/mymodule.gx`, the interface would be at
`/libs/graphix/mymodule.gxi`.

## Interfaces and Dynamic Modules

Interface files work with static (file-based and netidx) modules. For dynamic
modules loaded at runtime, use the inline `sig { ... }` syntax described in the
[Dynamic Modules](./dynamic.md) chapter. The signature syntax in dynamic modules
uses the same declaration forms as interface files (`val`, `type`, `trait`,
`impl` and `use`), except `mod`: a dynamic module has no sub-modules.

## Abstract Types

An abstract type hides the representation of a type from users of your
module — the encapsulation that lets you change the internals without
affecting code that uses the module. Graphix's abstract types are
**nominal**: a value of the type is a box carrying the type's identity,
minted only by the type's constructor, so two abstract types with the
same representation are different types at compile time *and* at
runtime.

### Declaring Abstract Types

In an interface file, declare an abstract type by omitting the body:

```graphix
type Handle;
type Container<'a>;
type NumericBox<'a: Number>;
```

The implementation defines it with an `Abstract<..>` body around the
representation:

```graphix
type Handle = Abstract<{ id: i64, name: string }>;
type Container<'a> = Abstract<Array<'a>>;
type NumericBox<'a: Number> = Abstract<{ value: 'a }>;
```

`Abstract<..>` is legal only as the whole body of a `type` definition —
the name is what gives the type its identity. A type hidden by an
interface must be defined this way (or be a Rust-backed type, declared
`type T;` in the interface alone); hiding a transparent alias is an error.

### The Three Faces

Inside the module — wherever the definition is visible — the type's
name is its constructor, `.0` reads the payload, and `T(pattern)`
destructures it:

```graphix
type Counter = Abstract<i64>;

// construct
let make = |x: i64| -> Counter Counter(x);
// payload
let get = |c: Counter| -> i64 c.0;
// destructure
let bump = |c: Counter| -> Counter {
    let Counter(x) = c;
    Counter(x + 1)
};
let sign = |c: Counter| -> i64 select c {
    Counter(x) if x > 0 => 1,
    Counter(0) => 0,
    Counter(_) => -1
}
```

The payload keeps its shape: for `Abstract<{ a: i64, b: string }>`,
`x.0.a` reads a field and `T({ (x.0) with a: 1 })` updates one.

Outside the module all three are compile errors — users can only call
the functions the interface exports. The type *test* `T as t` works
everywhere, since it compares the tag:

```graphix,ignore
let v: [a::A, b::B] = ...;
select v {
    a::A as _ => "an A",
    b::B as _ => "a B"
}
```

### Example: Encapsulated Counter

**counter.gxi**:
```graphix,sig
/// An opaque counter type
type Counter;

/// Create a new counter starting at the given value
val make: fn(x: i64) -> Counter;

/// Get the current value
val get: fn(c: Counter) -> i64;

/// Increment the counter every time trig updates
val increment: fn(#trig: Any, c: &mut Counter) -> null;
```

**counter.gx**:
```graphix
// We could change the representation later without breaking users
type Counter = Abstract<i64>;

let make = |x: i64| -> Counter Counter(x);
let get = |c: Counter| -> i64 c.0;
let increment = |#trig: Any, c: &mut Counter| -> null {
    *c <- Counter((trig ~ *c).0 + 1);
    null
}
```

**main.gx**:
```graphix,fragment
mod counter;

let c = counter::make(0);
counter::increment(#trig:null, &mut c);
// 1
let value = counter::get(c)
```

### Public Newtypes

Nominal and hidden are independent. Put the `Abstract<..>` body in the
interface and the type is nominal but constructible by anyone — a
newtype whose representation is public:

```graphix,sig
// interface
type Meters = Abstract<f64>;
val add: fn(a: Meters, b: Meters) -> Meters;
```

A module with no interface file exports its definitions too, so its
`Abstract<..>` types are public newtypes as well.

### Parameterized Abstract Types

Abstract types can have type parameters, allowing generic containers:

```graphix,sig
// interface
type Box<'a>;
val wrap: fn(x: 'a) -> Box<'a>;
val unwrap: fn(b: Box<'a>) -> 'a;
```

```graphix
// implementation
type Box<'a> = Abstract<{ value: 'a }>;
let wrap = |x: 'a| -> Box<'a> Box({ value: x });
let unwrap = |b: Box<'a>| -> 'a b.0.value
```

### Constrained Type Parameters

Type parameters on abstract types can have constraints. The interface and
implementation must have matching constraints, and a `val` declares every
bound its implementation needs. `double` adds a value to itself, and
arithmetic takes operands of exactly one numeric type, so it needs
`Singleton` as well as `Number`:

```graphix,sig
// interface - constraint required
type NumericWrapper<'a: Number>;
val wrap: fn(x: 'a) -> NumericWrapper<'a>;
val double: fn<'a: Number + Singleton>(w: NumericWrapper<'a>) -> 'a;
```

```graphix
// implementation - same constraint required
type NumericWrapper<'a: Number> = Abstract<'a>;
let wrap = |x: 'a| -> NumericWrapper<'a> NumericWrapper(x);
let double = 'a: Number + Singleton |w: NumericWrapper<'a>| -> 'a w.0 + w.0
```

### Abstract Types in Compound Types

Abstract types can be used within other type definitions in the interface:

```graphix
type Element;
type Chain = [`Link(Element, Chain), `End];
type Pair = (Element, Element);
type Container = { items: Array<Element> };
```

This allows you to export complex data structures while keeping the element type
opaque.

### Equality and Printing

Two abstract values are equal when they carry the same tag and equal
payloads; a value prints as its constructor applied to its payload
(`Counter(5)`). The box costs one allocation per construction, so use
abstract types for handles and newtypes rather than for hot data
structures.

### Abstract Types vs Type Aliases

| Declaration | Meaning |
|-------------|---------|
| `type T;` | Abstract type — nominal, representation hidden |
| `type T = Abstract<i64>;` | Nominal newtype — representation public |
| `type T = i64;` | Type alias — `T` *is* `i64`, structurally |

Use abstract types when you want encapsulation or a distinct identity.
Use type aliases when you want to give a convenient name to a type that
users can still see and use directly.

## Best Practices

1. **Document in interfaces**: Put documentation comments in the `.gxi` file since that's what users see
2. **Minimal interfaces**: Only export what users need; keep implementation details private
3. **Stable interfaces**: Think carefully before changing an interface, as it may break dependent code
4. **Type aliases**: Export type aliases in the interface to give users convenient names for complex types
5. **Use abstract types for encapsulation**: When you want to hide implementation details and reserve the right to change them, use abstract types instead of exposing concrete types
