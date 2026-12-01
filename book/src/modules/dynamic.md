# Dynamic Modules

Graphix programs can dynamically load modules at runtime. The loaded code will
be compiled, type checked, and the loader will return an error indicating any
failure in that process. Because Graphix is a statically typed language we must
know ahead of time what interface the dynamically loaded module will have. We do
this by defining a module signature. The signature also decides what the
dynamically loaded module may reference: it sees what the signature imports and
nothing else, so it cannot just call any function it likes. Lets dive right in
with an example,

```graphix
// the module source, which we will publish in netidx
let path = "/local/foo";
let source = "
    let add = |x| x + 1;
    let sub = |x| x - 1;
    let cfg = \[1, 2, 3, 4, 5\];
    let hidden = 42
";
sys::net::publish(path, source)$;

// now load the module
let status = mod foo dynamic {
    sig {
        val add: fn(x: i64) -> i64;
        val sub: fn(x: i64) -> i64;
        val cfg: Array<i64>
    };
    source sys::net::subscribe(path)$
};
select status {
    error as e => never(dbg(e)),
    null as _ => foo::add(foo::cfg[0]$)
}
```

running this we get,

```
$ graphix test.gx
2
```

In the first part of this program we just publish a string containing the source
code of the module we want to ultimately load. The second part is where it gets
interesting, lets break it down.

`mod foo dynamic` declares a dynamically loaded module named `foo`. In the rest
of our code we can refer (statically) to `foo` as if it was a normal module that
we loaded at compile time. There are two sections required to define a dynamic
module, they are required to be defined in order, sig and source,

- a `sig` statement is the type signature of the module, written as an
  [interface](./interfaces.md) is. Its statements are,
  - a val statement defines a value and it's type, `val add: fn(x: i64) -> i64` is
    an example of a val statement, it need not be a function it can be any type
  - a type statement defines a type in the loaded module, e.g. `type T = { foo:
    string, bar: string }` val statements that come after a type statement may
    use the defined type. The type statement is identical to the normal type
    statement in Graphix (so it can be polymorphic, recursive, etc).
  - an abstract type statement declares a type without defining it, e.g. `type T;`
    The loaded module must provide a concrete definition, but that definition is
    hidden from the loading code. This provides encapsulation - see the
    [Abstract Types](./interfaces.md#abstract-types) section for details.
  - a trait statement defines a trait, and an impl statement, `impl Show for
    T;`, declares an implementation the loaded module must provide.
  - a use statement imports names, e.g. `use sys::io::Read;`. What the
    signature imports is also everything the loaded module can see, as
    described below.

  Like an interface, the signature sees only what it imports or declares
  itself. A type of the loading program is imported, `use super::Config;`,
  and declared above the module; a signature naming a type it does not
  import is refused when the loading program is checked.

  A dynamic module has no sub-modules: its source is one piece of text, so
  it cannot declare a `mod`, and a `mod` in its sig is refused.
- a `source` statement defines where the source code for the dynamic module will
  come from. It's type must be a string. The source expression is part of the
  loading program, so it resolves in the enclosing scope — referencing `path`
  above works even though it appears inside the `mod foo dynamic` block.

The `mod foo dynamic ...` expression returns a value of type,

```[null, Error<`DynamicLoadError(string)>]```

<!-- CR claude for claude: [doc-drift/low] This paragraph says the previous module is
deleted whatever the outcome. A load that fails leaves the last good body running
(`Module::put_back`); only a load that succeeds retires the one before it, and the code
is the side that is right. Further up, the page says a `type T;` in the sig must be
defined by the loaded module: a source that never defines T loads. probe:
design/review-2026-11-16/repro/x-dyn-modules-failed-reload-keeps-body.gx
(x-dyn-modules-12) -->
<!-- 2026-12-01 claude: The failed-reload paragraph below is now fixed; only the
missing `type T;` definition check remains. -->
The runtime tries to load the module every time the source updates. If
compilation succeeds, the module updates with `null`, replaces and retires the
previous load whole, and initializes the new load (updating any exported values
and functions). If compilation fails, the module updates with a
`DynamicLoadError` and leaves the last good load running.

Calls through the module (`foo::add(x)`) follow reloads automatically. A
function value taken out of a load and kept elsewhere (`saved <- foo::add`, or
a closure created inside that load) belongs to that load: when a successful
reload replaces the load, or the dynamic module is deleted, the load retires
whole — its nodes are torn down, any standing call running a retired function
tears down immediately, and calling a retired function produces bottom and logs
once under `graphix::failure`.

Non-core `impl` blocks written in a dynamic module without a matching `impl T
for X;` declaration in `sig` are private to that load. To expose an `impl` to
outside code across reloads, declare it in `sig`.

An abstract type declared only in the module's body belongs to that load alone.
The next load may declare a type of the same name with another representation;
when a load retires, its private abstract types' representations and core-trait
implementations (`Eq`, `Ord`, `Display`, `Cast`) are unregistered immediately
so code from a retired load never runs. Do not hold private abstract values in
host data structures across reloads expecting custom `Eq`, `Ord`, `Display`, or
`Cast` behavior to persist. A type declared in `sig` (`type T;`) is one type
across reloads: the first load that defines it fixes its representation, and
its values compare, sort, print, and cast through the `sig`-declared core
implementations of the current load.

## What a Loaded Module Can See

A loaded module starts with nothing: no package, not even `core`, and none of
the loading program's bindings, types or modules. The module in the example
above uses only operators and literals, which need no import, so its signature
imports nothing. Everything else comes from a `use` in the signature:

```graphix
let limit = 10;
let status = mod foo dynamic {
    sig {
        use core;
        use array::{len, map};
        use super::limit;
        val small: fn(xs: Array<i64>) -> bool
    };
    source "let small = |xs| { dbg(len(xs)); len(xs) < limit }"
};
status
```

- `use core;` or any other package brings the whole package: the module can
  call `dbg`, `filter` and the rest of `core` by their bare names, as any
  program does. The type names `core` declares, such as `Result`, come with
  it too; without it only the built-in types (`i64`, `Array`, `Map` and the
  like) are there.
- `use array::{len, map};` brings those two functions and nothing else of
  `array`: `array::fold` is not defined inside the module.
- `use super::limit;` brings one binding of the loading program. It must be
  declared above the module.
- A glob, `use super::*;`, brings every name the enclosing scope declares, but
  never a package.

A signature import that names nothing is refused when the loading program is
checked. Nothing a signature imports is added to the module's interface:
`foo::limit` is not defined. Signature imports grant reads only: direct writes
(`<-`) and `&mut` are restricted to bindings declared in the same module, so a
loaded body cannot write to host bindings or imported package functions. To let
a dynamic module update host state, pass a writable reference (`let r = &mut
limit;` with `use super::r;`, written via `*r <- ..`) or a setter function.
Likewise, a dynamic module is its own trait coherence boundary: it may only
implement a trait it declares, for a type it declares, or an `impl` explicitly
declared in its `sig`, so it cannot attach global `Eq`, `Ord`, or `Display`
implementations to imported host types without permission.

### Scope of Isolation

A dynamic module's signature confines **names and capabilities**, not CPU time
or memory. A loaded module executes in the same Graphix runtime as the host: an
infinite loop or runaway allocation inside a dynamic module can hang or exhaust
the host process. Process-wide recursion limits (`GRAPHIX_ACTIVATION_BUDGET` or
`Control::set_activation_budget`) guard the whole runtime rather than an
individual load. Use signatures to define clean plugin boundaries and prevent
accidental coupling; if you need to run genuinely untrusted Graphix code, put
the entire Graphix runtime inside an OS-level sandbox such as a separate
process with resource limits, a container, or a micro-VM.

## Signature Checking

Obviously the loaded module must match the type signature defined in the dynamic
mod statement. As with static `.gxi` files, each `val` in `sig` annotates its
implementing top-level `let` in the loaded source when that binding leaves its
type unwritten, so the loaded source does not need to repeat parameter types,
return types, or monomorphic value types already stated in `sig`. Signature
checking only cares that every item mentioned in the signature is present in the
dynamic module and that the types match. If extra items are present in the
dynamic module they will simply be ignored, and will be inaccessible to the
loading program.

A load is checked after the program that loads it, so the program's types are
decided by then: what the program left undecided is `_`, and a load that would
decide it otherwise is refused, naming the binding to annotate, and leaves the
program's types as they were. A loaded body that writes through a granted `&mut`
is held to its target's type. With `let y = never(); let r = &mut y;` in the
program and `use super::r;` in the `sig`, the body `let h = |x| { *super::r <-
x; x }` takes only `_`, so `val h: fn(x: 'a) -> 'a` is refused; declare `let y:
i64 = never()` and `val h: fn(x: i64) -> i64`.
