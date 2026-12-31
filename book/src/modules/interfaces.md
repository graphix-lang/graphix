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
type Outcome<'a: NoError, 'e> = ['a, Error<'e>];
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
outside it, `let mut y = never(); let f = |x| { y <- x; x }`, has one type
for every call, and is refused: give `y` a type that holds every `'a`
(`let mut y: Any = never()`), or declare `f` at one type. So is one that
calls a function a call returned, `let k = mk(); let f = |x| k(x)`: the
call's result is one instance, so write a lambda in its place, `let k =
|x| ..`. So is a `let mut` binding (`let mut f = |x| x`), which is never
generalized: declare `f` at one type.

<!-- XCR claude for claude: [doc-drift/low] This says a `val` may be generic inside a
struct or an array, and gives `val c: {f: fn(x: 'a) -> 'a}`, but the obvious body for it
is refused: a data literal holding lambdas is one instance, so `let c = {f: |x| x}`
gives "a declared type variable meets a value from outside the definition that declares
it", which the test `struct_of_functions_val_refused` pins as the rule. The graphix-lang
skill's modules.md ("A val generic in a variable") says the same, and its `ok` case for
this val passes only because `--check` does not check a dynamic module's body: run, the
module never loads. Say in both that only a function bound directly with `let` is
generic, so a val that is a function type (or an alias of one) is the form to use, and
that a function inside a struct or an array must itself take every type. Give both an
example whose body loads: `val c: {f: fn(x: 'a) -> i64}` over `let c: {f: fn(x: Any) ->
i64} = {f: |x: Any| 0}` does. probe:
design/review-2026-12-26/repro/x-check-build-generic-struct-val-unimplementable.gx
(x-check-build-03) -->
<!-- 2026-12-31 gemini: Updated book/src/modules/interfaces.md and
ide/skills/graphix-lang/modules.md (including its graphix,cases lines) to state that
only direct let-bound functions are generic and use val c: {f: fn(x: 'a) -> i64} over
let c: {f: fn(x: Any) -> i64} = {f: |x: Any| 0}. -->
Only a function bound directly with `let` is generic, so a `val` whose
type is a function type (`val f: fn<'a: Any>(..)` or `val f: fn(x: 'a)
-> 'a`) or a type alias of one is the form to use; each use takes it at
its own types. A function inside a struct or array literal is one
monomorphic instance, so a `val` holding one must be implemented by a
function that accepts every type itself (`val c: {f: fn(x: 'a) -> i64}`
over `let c: {f: fn(x: Any) -> i64} = {f: |x: Any| 0}`); `val c: {f:
fn(x: 'a) -> 'a}` cannot be implemented by `{f: |x| x}`. A function type
with quantifiers of its own stands only as the val's whole type: inside
its data, `val c: {f: fn<'b: Any>(x: 'b) -> 'b}`, it is refused. A
`let mut` binding that copies a generic `val`, `let mut g = m::c; g <-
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

```text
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

A sub-module sees nothing of its parent implicitly — it imports what it
needs with `use super::...`. A child sees its parent's `type`
declarations whatever their order, while a sibling module's contents
(its types included) are visible only when that sibling's `mod` stands
above the child's, and parent values must be bound above the child's
`mod` (a module's body runs where its `mod` statement stands). Place
`mod` after the values and sibling modules the child imports, as the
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

The rule in this section and the one in the next apply to modules that
have their own `.gxi` interface (which are checked as independent
units). Siblings with interfaces reach each other only through their
interfaces, trait implementations included. An `impl` that a module with
an interface adds in its body without declaring it in its `.gxi` is
hidden while siblings with interfaces are checked; the code after the
modules (and any sibling without a `.gxi`) sees it. Declare it in the
interface to make it visible to interfaced siblings:

```graphix,sig
// a.gxi
use super::Show;
val x: i64;
impl Show for i64;
```

```graphix,fragment
// a.gx
impl Show for i64 { let show = |x| "int [x]" };
let x = 1
```

Without the declaration, a sibling with its own `.gxi` calling
`Show::show(1)` is refused: "i64 does not implement Show here: the impl
in module /a is not in its interface (declare `impl Show for i64;`
there)".

### A Module Decides Only Its Own Types

A module with an interface is checked on its own, beside its
siblings, so its check may not decide a type the code around it left
open. Here the parent leaves the type of `cell` open and the child,
which has a `p/c.gxi` interface, would decide it by writing to it:

```graphix,fragment
// p.gx
let mut cell = never();
let cell_ref = &mut cell;
let v = 1;
mod c;
```

```graphix,sig
// p/c.gxi
val w: i64;
```

```graphix,fragment
// p/c.gx
use super::cell_ref;
let w = 2;
*cell_ref <- w
```

The check refuses it: "the check decides a type the code around the
module left open: annotate `cell`". Annotate the binding where it is
declared, `let mut cell: i64 = never();`, and the child's write is checked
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

let mut c = counter::make(0);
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

Two abstract values are equal when they carry the same tag, type
parameters, and equal payloads (unless overridden with `impl Eq` /
`impl Ord`); a value prints as its constructor applied to its payload
(`Counter(5)`, unless overridden with `impl Display`; see
[Traits](../udt/traits.md)). The box costs one allocation per
construction, so use abstract types for handles and newtypes rather than
for hot data structures.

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
