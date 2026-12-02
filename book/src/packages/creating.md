# Creating Packages

## Scaffolding a New Package

Create a new package with:

```
graphix package create mylib
```

Or specify a directory:

```
graphix package create mylib --dir ~/projects
```

This creates a `graphix-package-mylib` directory with the following structure:

```
graphix-package-mylib/
  Cargo.toml
  README.md
  build.rs
  src/
    lib.rs
    graphix/
      mod.gx
      mod.gxi
```

## Package Structure

### `src/lib.rs` -- The Rust Entry Point

The heart of a package is `src/lib.rs`: its builtins, written in Rust, and
the `defpackage!` macro that declares the package:

```rust
use graphix_derive::{builtin, defpackage};
use netidx_value::Value;

/// true if any argument is true
#[builtin]
fn mylib_any_true(args: &[Value]) -> bool {
    args.iter().any(|v| matches!(v, Value::Bool(true)))
}

defpackage! {
    builtins => [
        mylib_any_true,
    ]
}
```

The `defpackage!` macro generates:

- A `pub struct P` that implements the `Package` trait
- Registration code for all listed builtins
- Automatic inclusion of all `.gx` and `.gxi` files from `src/graphix/`
- The `sig` module, what your Rust reads of each builtin's Graphix
  signature (see [Writing Built-in Functions](#writing-built-in-functions))
- Test infrastructure (`TEST_REGISTER`) for the test harness

### `build.rs` -- Packing the Graphix Source

Every package has the build script the scaffold writes. At build time it
packs the package's Graphix source into a pre-parsed blob, and writes
the `sig` module from the same source:

```rust
fn main() {
    graphix_ast_pack::emit().expect("packing graphix AST blob");
}
```

with `graphix-ast-pack` as its build-dependency in `Cargo.toml`:

```toml
[build-dependencies]
graphix-ast-pack = "0.9.0"
```

`defpackage!` includes both (`$OUT_DIR/graphix_ast.pack` and
`$OUT_DIR/graphix_sig.rs`), so it refuses a package that lacks the build
script or the build-dependency, with an error that says to add them.

### `src/graphix/` -- Graphix Source Modules

Graphix source files in `src/graphix/` are automatically included in the
package. These files provide the Graphix-level API for your package. The
directory structure maps to the module hierarchy: `src/graphix/foo.gx` becomes
the module `mylib::foo` (note you still need `mod foo` in mod.gx).

### `src/graphix/mod.gxi` -- Interface File

The interface file declares the public API of your package, and it is
where a builtin's signature is written, once:

```graphix,sig
/// true if any argument is true
val any_true: fn(@args: bool) -> bool;

/// s repeated n times, sep between the copies
val repeat: fn(?#sep: string, s: string, n: i64) -> string;
```

See [Interface Files](../modules/interfaces.md) for the full interface syntax.

### `src/graphix/mod.gx` -- Binding the Builtins

The top-level module file is `src/graphix/mod.gx`. It binds each builtin
to the name the interface declares, by the builtin's name alone: the
binding takes the `val`'s parameters, their types and its result.

```graphix,fragment
let any_true = 'mylib_any_true;
```

A label a call may leave out (`?#sep`) has a default, which is a value,
so that binding writes a lambda for it and still leaves the types to the
`val`:

```graphix,fragment
let repeat = |#sep = "", s, n| 'mylib_repeat;
```

A binding the interface does not declare (a helper private to the
module) has no `val` to take its types from, and annotates every
argument and its result itself: `let helper = |x: i64| -> i64
'mylib_helper;`.

A method of a trait implementation may be a builtin too, and takes the
method's types from the trait:

```graphix,fragment
impl Shape for Circle { let area = |s| 'mylib_circle_area };
```

A builtin's Rust side is compiled against the types its package's
bindings give it, and every binding of it is held to them: one that
gives it another type for a parameter or for its result is refused,
naming both, when the binding is compiled.

## Writing Built-in Functions

A builtin is Rust code a Graphix name is bound to. Most are one of two
kinds, and for both you write an ordinary Rust function and put
`#[builtin]` on it: a pure function of its arguments, or an `async`
function that answers later. A builtin that keeps state between calls
or drives other nodes implements the traits underneath, covered below.

### Naming Convention

All builtin names **must** start with your package name. For a package named
`mylib`, builtins must be named `mylib_something` (or `mylib` itself). The `register` function
`defpackage!` generates refuses any other name when the package loads.

### A Pure Function: `#[builtin]`

The Rust function is named as the builtin is, and its parameters are the
Graphix signature's, **by name**:

```graphix,sig
/// s repeated n times, sep between the copies
val repeat: fn(?#sep: string, s: string, n: i64) -> string;
```

```rust
use arcstr::ArcStr;
use graphix_derive::builtin;

#[builtin]
fn mylib_repeat(sep: &str, s: &str, n: i64) -> ArcStr {
    let n = usize::try_from(n).unwrap_or(0);
    vec![s; n].join(sep).into()
}
```

List `mylib_repeat` in `defpackage!`'s `builtins` and bind it in
`mod.gx` (`let repeat = |#sep = "", s, n| 'mylib_repeat;`). The order
of the Rust parameters does not matter, and nothing in the Rust says
which argument comes first: the build reads that from the Graphix
source.

**The compiler holds the two sides together.** Your package's build
script writes a module `crate::sig` from the `.gx` and `.gxi`, with an
entry for each builtin they bind, and `#[builtin]` reads the arguments
through it. So each of these is a Rust compile error, at the function:

- a parameter the Graphix signature does not have (a misspelled or
  renamed one);
- a parameter of the signature the function leaves out;
- a parameter type that cannot read its Graphix type (`n: &str` for an
  `i64`), reported at that parameter as "the method `read` exists ...
  but its trait bounds were not satisfied";
- a return type that is not the declared result's;
- a function name the package's Graphix source binds nowhere.

A parameter's Rust type follows its Graphix type:

| Graphix type | Rust parameter |
|---|---|
| `null` | `()` |
| `string` | `&str`, `&ArcStr` |
| `bool`, `i64`, `u8`, `f64`, ... | the scalar by value (`v32`/`z32` are `u32`/`i32`, `v64`/`z64` are `u64`/`i64`) |
| `duration`, `datetime`, `decimal` | `std::time::Duration`, `chrono::DateTime<Utc>`, `rust_decimal::Decimal` |
| `bytes` | `&[u8]`, `&PBytes` |
| `Array<T>` | `&[Value]`, `&ValArray` |
| `Map<K, V>` | `&netidx_value::Map` |
| `[T, null]`, `Option<T>` | `Option<..>` of `T`'s |
| anything else | `&Value` |

`&Value` reads every parameter, so it is always allowed: use it for a
type variable or a union, and wherever the function wants the value
whole. The variadic arguments (`@args`) are a parameter `args:
&[Value]`.

The types in the table are read in place, at no cost, and checked
against the Graphix type when your package compiles. A parameter that is
a string, bytes, an array, a map, or anything with parts (a struct, a
tuple, a variant, a named type) may instead be **any Rust type that
implements `FromValue`**: a `Vec<i64>`, a `String`, or a struct or enum
of your own that derives it.

```graphix,sig
type Mode = [`Read, `Write, `Append];

/// open the file at path
val open: fn(path: string, mode: Mode) -> Result<File, `IOError(string)>;
```

```rust
use netidx_derive::FromValue;

#[derive(Debug, Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Mode {
    Read,
    Write,
    Append,
}

#[builtin]
async fn mylib_open(path: ArcStr, mode: Mode) -> Value {
    ..
}
```

Such an argument is cloned and converted at each call, which a pure
function called in a tight loop will notice and an async one will not.
The derive must name `GraphixShape`, the layout Graphix gives structs,
tuples and variants; without it the type reads netidx's own layout and
no Graphix value converts. The Graphix type is checked and the Rust type
is your reading of it, so there is nothing sensible to do with a value
that does not convert: the call **panics**, naming the builtin, the
parameter and the value. A scalar (`i64`, `bool`, `f64`, ...) is never
converted this way: it is its exact Rust type, or a compile error.

The function answers a `Value`; or `Option<Value>`, where `None` is no
value this cycle; or, where the declared result is one of the table's
types, that type (`()`, `bool`, `i64`, `ArcStr`, `ValArray`, ...; or
`Option<T>` for `[T, null]` / `Option<T>` in an `async fn` or inside
`Result`, where `None` is `Value::Null`); or, where the result is a
string, bytes, an array, a map or has parts, any type that is
`Into<Value>` (a `Vec<T>`, a struct deriving `IntoValue` with the same
`shape`). Where the declared result is `Result<T, E>` (or
`[T, Error<E>]`), the function may return `std::result::Result<T, E>`,
in a pure `fn` or an `async fn`: `T` is checked against the declared
`Ok` type, `?` works as usual, and `Err(e)` accepts any `Into<Value>` —
a derived `GraphixShape` `IntoValue` error enum is wrapped in
`Value::Error` automatically, while an error from `err!` / `errf!`
passes through unchanged.

For example, the smallest of its arguments:

```graphix,sig
val min: fn<'a: Ordered>(a: 'a, @args: 'a) -> 'a;
```

```rust
#[builtin(ordered(a..=args))]
fn mylib_min(a: &Value, args: &[Value]) -> Value {
    args.iter().fold(a, |least, v| if v < least { v } else { least }).clone()
}
```

`'a: Ordered` holds the arguments to a type whose values order (no
references or functions), the bound core's own `min` declares. A bound
is checked where the type is known, and a value typed `Any` may still
hold a reference: `ordered(a..=args)` names the arguments the function
orders, so that a call the check could not judge logs the failure and
answers nothing instead of ordering what has no order. `ordered(p)`
names one parameter.

`#[builtin]` takes these options:

- `cached`: the node-walk keeps the last answer while the arguments are
  stale and native code never calls the function. For a function too
  costly to run again whenever something near it fires (a sort, a
  parse).
- `ordered(p)`, `ordered(p..=q)`: above.
- `check = path`: a function `fn(&Env, &[Type]) -> Result<()>` that
  refuses a call by its argument types at compile time.
- `typed`: the function's first two parameters are the `&Env` and the
  call site's resolved `&FnType`, ahead of the Graphix parameters, for a
  builtin directed by its types (`str::parse` casting to its target).

The contract of a pure builtin: the function only ever sees present
values (a missing or bottom argument bottoms the call before it is
invoked), and the compiler decides whether the result fired from the
arguments. It is the builtin's **fast call**: native code calls it
directly on the argument values in place, with no dispatch and no
marshal, a few nanoseconds a call where a node-walked call costs about
140 ns, and the node-walk runs the same function. There is no result
cache, so it runs on every kernel invocation in which any input to the
enclosing region fired: keep it cheap, or mark it `cached`.

### An Async Function: `#[builtin]` on `async fn`

A builtin that waits (a file, a socket, a child process) is an `async`
function. Its arguments are taken by value when every one has arrived,
the function runs as a task, and its result is the call's value on the
cycle it completes:

```graphix,sig
/// the size of the file at path, in bytes
val size: fn(path: string) -> Result<u64, `IOError(string)>;
```

```rust
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_derive::IntoValue;

#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum SizeErr {
    IOError(ArcStr),
}

#[builtin]
async fn mylib_size(path: ArcStr) -> Result<u64, SizeErr> {
    let m = tokio::fs::metadata(&*path)
        .await
        .map_err(|e| SizeErr::IOError(format_compact!("{path}: {e}").as_str().into()))?;
    Ok(m.len())
}
```

The same checks hold. Parameters are owned, since the task keeps them:
`ArcStr`, the scalars, `ValArray`, `Map`, `PBytes`, `Option<..>` of
those, and `Value` (a clone) for anything else. Its options:

- `cancel_safe = false`: when the arm holding the call sleeps, a call
  in flight is normally dropped; one that must not stop half way (a
  write, a handshake) finishes instead, unanswered.
- `calls = path`: how calls made while one is in flight run:
  `Calls::Fifo` (the default, one at a time in order), `Calls::Latest`
  (a new call aborts the one in flight) or `Calls::Concurrent`.
- `data_args(p, ..)` and `data_result`, for a store: the named
  arguments leave as data and the answer is read back as the call's
  result type, each abstract value through its `Cast` implementation
  (the `db` package's keys and values).

### A Type of Your Own: Handles

A package that hands out something to hold on to (a connection, an
open file, a running server) declares an abstract type in its
interface, with no definition. Graphix code can pass a value of it
around and cannot look inside:

```graphix,sig
/// A connection to a server.
type Conn;

val connect: fn(addr: string) -> Result<Conn, `ConnError(string)>;
val send: fn(conn: Conn, data: bytes) -> Result<null, `ConnError(string)>;
val peer: fn(conn: Conn) -> string;
```

On the Rust side the type is a struct that holds an `Arc`, declared a
handle by `impl_abstract_arc!` with the type's full Graphix path:

```rust
use graphix_package_core::impl_abstract_arc;
use std::sync::Arc;

#[derive(Debug, Clone)]
struct ConnValue {
    inner: Arc<Client>,
}

impl_abstract_arc!(ConnValue, static CONN = "mylib::Conn");
```

The struct is then a parameter type and a result of its package's
builtins. An `async fn` takes it by value (a clone of the `Arc`), a
pure `fn` by reference, and `.into()` makes a value of one:

```rust
#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum ConnErr {
    ConnError(ArcStr),
}

#[builtin]
async fn mylib_connect(addr: ArcStr) -> Result<ConnValue, ConnErr> {
    let client = Client::connect(&addr)
        .await
        .map_err(|e| ConnErr::ConnError(format_compact!("{addr}: {e}").as_str().into()))?;
    Ok(ConnValue { inner: Arc::new(client) })
}

#[builtin(cancel_safe = false)]
async fn mylib_send(conn: ConnValue, data: PBytes) -> Result<(), ConnErr> {
    conn.inner
        .send(&data)
        .await
        .map_err(|e| ConnErr::ConnError(format_compact!("{e}").as_str().into()))
}

#[builtin]
fn mylib_peer(conn: &ConnValue) -> ArcStr {
    conn.inner.peer().into()
}
```

- The path is the type's own: `package::module::Type`, as Graphix code
  names it from outside. It is what a type test (`Conn as c`) compares,
  so a misspelled path makes values that match no test.
- A handle is equal only to itself: `impl_abstract_arc!` compares, orders
  and hashes it by the address of its `inner` (`@identity T.field` names
  another field).
- `[Conn, null]` is read as `Option<ConnValue>`.
- A value of another type reaching a handle parameter panics, naming the
  builtin and the parameter: the parameter's Graphix type is then not
  the one the struct is declared as.

A parameter that needs something else of its argument is a type of
your own implementing `netidx_value::FromValue`. The conversion runs
when the call is made, on the runtime's thread, so it may take from the
value what the task should hold (`graphix_package_sys::AnyStream` reads
the stream behind a value of any stream type).

### Keeping State: `EvalCached`

A builtin that keeps something from one call to the next (a tally, a
memo, a connection) is a struct implementing
`graphix_package_core::EvalCached` (or `EvalCachedAsync`), wrapped by
`CachedArgs` (`CachedArgsAsync`), which gives it every argument's
latest value. It reads them by name through the same `sig` module,
whose `index` holds each parameter's position:

```graphix,sig
/// the largest value v has had, never less than floor
val peak: fn(#floor: i64, v: i64) -> i64;
```

```rust
use graphix_compiler::{Effect, ExecCtx, Rt};
use graphix_package_core::{CachedArgs, CachedVals, EvalCached, pack_image_state};
use netidx_derive::Pack;

#[derive(Debug, Default, Pack)]
struct PeakEv {
    peak: Option<i64>,
}

pack_image_state!(PeakEv);

impl<R: Rt> EvalCached<R> for PeakEv {
    const NAME: &str = crate::sig::mylib_peak::NAME;
    const EFFECT: Effect = Effect::Sync;

    fn eval(&mut self, _: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        use crate::sig::mylib_peak::index as a;
        let (floor, v) = (from.get::<i64>(a::floor)?, from.get::<i64>(a::v)?);
        let peak = self.peak.map_or(v, |p| p.max(v)).max(floor);
        self.peak = Some(peak);
        Some(Value::I64(peak))
    }
}

type Peak = CachedArgs<PeakEv>;
```

`a::floor` and `a::v` are the positions of the parameters `floor` and
`v`, read from the Graphix source at build time: a name the signature
lacks does not compile, and reordering the parameters in the interface
moves the constants with them. `crate::sig::mylib_peak` also holds
`NAME`, an `Args` struct with a field a parameter (`args(&slice)`,
`args_mut(&mut slice)`, for destructuring a raw argument slice), and
the `kind` of each parameter's type. `Peak` is what `defpackage!` lists.
A builtin's state is part of a saved session image, so the struct
implements `ImageState`: `pack_image_state!` where its fields are
`Pack`, `unit_image_state!` where it has none. `#[derive(Pack)]` is
`netidx-derive`'s, and its expansion names `netidx-core` and `bytes`:
add the three to your `Cargo.toml`.

### `EFFECT`

`#[builtin]` sets it for you: `Stateless` with the fast call for a pure
function, `Async` for an async one. A builtin written by hand declares
it.

`EFFECT` is the builtin's whole classification, three questions
answered in one place:

- `Effect::Async` — the result may arrive on a later cycle than its
  trigger, autonomously, or never (a timer, a network read). The
  conservative default.
- `Effect::Sync` — every output appears on the cycle of its trigger,
  but the instance keeps state across invocations (a tally, a memo of
  earlier calls), or its result depends on which arguments have been
  delivered.
- `Effect::Stateless(fast)` — same-cycle, and the result depends only
  on the arguments; never an effect. `fast` is the fast call described
  next, or `None` only for a raw `Apply` that answers before all its
  arguments have arrived. A wrong `Stateless` is a semantics bug: an
  arm holding the builtin skips sleep, and a wake recomputes it.
- `Effect::Io(io)` — same-cycle and stateless, but it acts on the world
  each time its trigger argument fires (printing, a log line, `exit`).
  An arm holding one sleeps, and a wake computes its value without the
  effect: `EvalCached::quiet` (its default is `eval`, so an `Io` builtin
  overrides it to skip the effect). `io` is an `IoCall`, how a fused
  kernel calls it: `result` computes the call's value, and each time
  argument `trigger` fires the kernel queues the call, which
  `BuiltIn::perform` performs after the kernel returns; `None` keeps the
  builtin out of native code.

Stateless matters twice: a tail recursion compiles to a native loop
only when every builtin it reaches is stateless, and fusion into native
code needs the fast call.

`EFFECT` also decides what a call does in a select arm, a callback or a
function entered after the program starts, where the arguments stand and
nothing has fired: a `Stateless` builtin, and an `Io` builtin's result,
compute from the values that stand; a `Sync` or `Async` builtin, and an
`Io` builtin's effect, wait for an argument to fire.


### The Full-Control Path: `BuiltIn` + `Apply`

For builtins that need to interact with the execution context, manage internal
state across cycles, or work with higher-order functions, implement the
`BuiltIn` and `Apply` traits directly. See
[Writing Built in Functions](../embedding/builtins.md) for a deep dive.

[Implementing Once](../embedding/builtins.md#implementing-once) walks
through a minimal one, `once`, which passes through exactly one update;
in a package its name starts with the package's (`mylib_once`).

### Generic Builtins

If your builtin's type is parameterized over the runtime type `R`, use
the `as` syntax in the builtins list:

```rust
defpackage! {
    builtins => [
        MyGeneric as MyGeneric<GXRt<X>>,
    ]
}
```

## Custom Displays

Packages can provide custom display implementations. Custom displays allow you
to do something special with a value returned to the shell by a script or in the
REPL. For example the TUI package uses a custom display to take control of the
terminal and render a terminal UI from the returned value.

### The `CustomDisplay` Trait

A custom display implements `CustomDisplay<X>`:

```rust
#[async_trait]
pub trait CustomDisplay<X: GXExt>: Any {
    /// Called when the shell wants to return to normal display mode,
    /// or when the custom display signals stop. Free any resources here.
    async fn clear(&mut self);

    /// Called on every update from the Graphix runtime.
    /// This includes all updates, not just ones related to the custom
    /// display. The future returned must resolve promptly or the shell
    /// will hang.
    async fn process_update(&mut self, env: &Env, id: ExprId, v: Value);

    /// The updates of one runtime cycle have all been processed: a
    /// display that redraws shows the cycle whole here.
    async fn batch_done(&mut self);

    /// The runtime went idle after the display asked
    /// (`GXHandle::notify_idle`), every update before it processed.
    async fn idle(&mut self);
}
```

Every method is required. `idle` answers a display that called
`GXHandle::notify_idle`: it comes after every update before it, so a
display waiting to learn whether something it sent was answered (the
GUI's controls do) finds out here. A display that never asks gives it
an empty body.

### Registering a Custom Display

To hook a custom display into the shell, provide `is_custom` and `init_custom`
closures in `defpackage!`:

- **`is_custom`** receives each compiled expression and returns `true` if your
  package should handle its display. The shell calls this to decide whether to
  use the default display or delegate to your package.
- **`init_custom`** constructs your `CustomDisplay`. It receives a `stop`
  channel (`graphix_package::Stop`), which the display keeps for as long as it
  lives. It carries `Result<graphix_package::Ended>`: send
  `Ok(Ended::Requested)` when the program is done (the user closed the
  window, the script called your exit builtin), `Ok(Ended::Left)` when the
  user left it (Ctrl-C, read as a key by a display that holds the terminal
  raw), `Ok(Ended::Interrupted)` when the user interrupted the runtime
  (`Ctrl-\`), and `Err(e)` when the display cannot go on (the terminal went
  away). Dropping it unsent means the display died. A display that leaves
  the terminal in its usual mode sends neither key: the terminal sends them
  to the shell as signals. The shell calls `clear()` before dropping the
  display, and the runtime may already be stopped then, so `clear()` must
  not wait on it; a script then exits, with the error if there was one, or
  with status 130 at either key, and the REPL returns to its prompt, the
  session kept when left and fresh when interrupted.
  It also receives `run_on_main`, for a display that needs the main thread.

Here is a minimal example that prints every update to stderr:

```rust
use async_trait::async_trait;
use graphix_compiler::{env::Env, expr::ExprId};
use graphix_package::{CustomDisplay, Stop};
use graphix_rt::{CompExp, GXExt};
use netidx_value::Value;

struct DebugDisplay<X: GXExt> {
    // held so the shell knows the display is alive
    _stop: Stop,
    // held so the expression it displays stays in the runtime
    _expr: CompExp<X>,
}

#[async_trait]
impl<X: GXExt> CustomDisplay<X> for DebugDisplay<X> {
    async fn clear(&mut self) {
        eprintln!("[debug display] cleared");
    }

    async fn process_update(&mut self, _env: &Env, id: ExprId, v: Value) {
        eprintln!("[debug display] {id:?} = {v}");
    }

    async fn batch_done(&mut self) {}

    async fn idle(&mut self) {}
}

defpackage! {
    builtins => [...],
    is_custom => |_gx, _env, e| {
        // claim all expressions whose result type is an array
        e.typ.with_deref(|t| {
            matches!(t, Some(graphix_compiler::typ::Type::Array(_)))
        })
    },
    init_custom => |_gx, _env, stop, e, _run_on_main| {
        Ok(Box::new(DebugDisplay { _stop: stop, _expr: e }))
    }
}
```

The `e` parameter is a `CompExp` which has a `typ` field (the inferred result
type) and an `id` field (the expression ID). Typically `is_custom` checks
whether the result type matches something your display knows how to render, as
the TUI package does with its widget types. `init_custom` takes the CompExp
by value, and the display keeps it for as long as it shows the expression:
when it is dropped the expression is removed from the runtime, as any other
dropped CompExp is.

## Dependencies Between Packages

Packages can depend on other packages via Cargo. Add the dependency to your
`Cargo.toml`:

```toml
[dependencies]
graphix-package-core = "0.9"
graphix-package-sys = "0.9"
```

Your package's `register()` function (generated by `defpackage!`) automatically
calls `register()` on all its `graphix-package-*` dependencies before
registering itself. This ensures transitive dependencies are always available.

## Developing Without Rebuilding (`--package`)

Rebuilding the `graphix` binary is only needed when Rust builtins change.
To iterate on Graphix code directly from disk, pass `--package [NAME=]DIR`
(repeatable, in dependency order):

```bash
# Pure-Graphix package (DIR contains mod.gx, optional mod.gxi, and submodules)
graphix --package mylib=./mylib ./app.gx
graphix --package ./mylib ./app.gx          # infers `mylib` from the directory name

# Override a compiled-in package's Graphix source without rebuilding the shell
graphix --package ./graphix-package-mylib ./app.gx
graphix --package mylib=./graphix-package-mylib/src/graphix ./app.gx
```

If `DIR` contains `src/graphix/mod.gx`, the shell mounts `DIR/src/graphix`
and infers the package name from `Cargo.toml` (`graphix-package-<name>`) or
the directory name when `NAME=` is omitted.

- **Pure-Graphix packages** (`NAME` not compiled into the binary) mount as a
  real package root: callers use `mylib::...` without `mod mylib;`,
  `package::` inside submodules resolves to `mylib`, and the shell's stdlib
  cache stays warm. Pure-Graphix mounts cannot bind `'builtin` markers.
- **Compiled-package overrides** (`NAME` already compiled into the binary)
  replace that package's embedded `.gx` and `.gxi` files in place while
  keeping its compiled Rust builtins. Once you have built a shell with your
  builtins, you can edit and test the package's Graphix modules immediately
  with `--package`; `#[builtin]` signatures are still checked against the
  compiled Rust on load.
- `--package` works with running scripts, `--check` (including checking the
  package's own `mod.gx` directly), the REPL, `graphix lsp --package ...`,
  and `graphix --package ... debug --run`. Edits to any file in `DIR`
  invalidate the cached program image automatically.

## Testing

The `defpackage!` macro generates a `TEST_REGISTER` constant that includes
register functions for all package dependencies. Use the test macros from
`graphix-package-core`:

```rust
#[cfg(test)]
mod test {
    use graphix_package_core::{run, testing::FuseExpect};
    use netidx_value::Value;

    run!(repeats, r#"mylib::repeat(#sep: "-", "ab", 3)"#, |r| {
        matches!(r, Ok(Value::String(s)) if &**s == "ab-ab-ab")
    });

    // an async builtin's call does not fuse
    run!(sizes, r#"mylib::size("/no/such/file")"#, |r| {
        matches!(r, Ok(Value::Error(_)))
    }; FuseExpect::None);
}
```

The `run!` macro sets up a full Graphix runtime with your package registered,
compiles `let result = <the expression>`, and checks the first value it
produces against your predicate, which receives a `Result<&Value>`: the
value, or the compile error. Each `run!` is four tests, one per
`testing::Mode`: `interp` (the node-walk), `jit` (fusion on), and each again
with every parallel fork point forked (`par`, `jit_par`). The predicate must
hold in every mode. `interp` also checks the program alone and fails unless
the check refuses exactly when the build does; `; build_only` after the
fusion expectation exempts a refusal only a build makes (a `#[native]`
assertion).

The fusion expectation is checked in `jit` mode: `FuseExpect::Jit` asserts
the program builds a fused kernel, `FuseExpect::None` that it builds none.
Leaving it out means `FuseExpect::Jit`, which fails for a builtin with no
fast call (`Effect::Stateless(None)`, or any `Sync` or `Async` builtin),
since a call to it does not fuse.

## Publishing

Packages are published to crates.io like any other Rust crate:

```
cd graphix-package-mylib
cargo publish
```

Once published, anyone can install it with `graphix package add mylib`.
