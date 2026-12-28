# Writing builtins in Rust

A builtin is Rust code a Graphix name is bound to. It lives in a package
(`graphix package create mylib` scaffolds one): the Rust in `src/lib.rs`,
each signature ONCE in `src/graphix/mod.gxi`, a one-line binding in
`src/graphix/mod.gx`, and the `build.rs` the scaffold writes. The book's
`packages/creating.md` is the long form; `embedding/builtins.md` covers
the raw `BuiltIn` + `Apply` traits.

## The three files

The interface declares the signature and documents it:

```graphix,sig
/// s repeated n times, sep between the copies
val repeat: fn(?#sep: string, s: string, n: i64) -> string;

/// true if any argument is true
val any_true: fn(@args: bool) -> bool;

/// the size of the file at path, in bytes
val size: fn(path: string) -> Result<u64, `IOError(string)>;
```

The module binds each builtin by its name alone; the types are the
`val`'s. A label a call may leave out (`?#sep`) has a default, a value,
so its binding writes a lambda for it, still without types:

```graphix,fragment
let repeat = |#sep = "", s, n| 'mylib_repeat;
let any_true = 'mylib_any_true;
let size = 'mylib_size;
```

The Rust is an ordinary function named as the builtin is, whose
parameters are the Graphix parameters BY NAME, in any order:

```rust
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_derive::{builtin, defpackage};
use netidx_derive::IntoValue;
use netidx_value::Value;

#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum SizeErr {
    IOError(ArcStr),
}

#[builtin]
fn mylib_repeat(sep: &str, s: &str, n: i64) -> ArcStr {
    vec![s; usize::try_from(n).unwrap_or(0)].join(sep).into()
}

#[builtin]
fn mylib_any_true(args: &[Value]) -> bool {
    args.iter().any(|v| matches!(v, Value::Bool(true)))
}

#[builtin]
async fn mylib_size(path: ArcStr) -> Result<u64, SizeErr> {
    let m = tokio::fs::metadata(&*path)
        .await
        .map_err(|e| SizeErr::IOError(format_compact!("{path}: {e}").as_str().into()))?;
    Ok(m.len())
}

defpackage! {
    builtins => [mylib_repeat, mylib_any_true, mylib_size]
}
```

## Rules

- **A builtin's name starts with its package's** (`mylib_..`); the
  package refuses any other when it loads. The Rust function, the
  `'name` in the `.gx` and the `defpackage!` entry are that one name.
- **Never write an argument index.** Parameters are read by name; the
  package's build script generates `crate::sig::<builtin>` from the
  `.gx` and `.gxi`, and `#[builtin]` reads through it. Renaming or
  reordering parameters in the interface cannot silently misread.
- **The signature is written once**, in the `.gxi`. Do not annotate the
  binding's lambda. Only a binding with no `val` (a helper private to
  its module) writes `|x: T| -> U 'mylib_helper`.
- **`#[builtin] fn` is PURE**: its result depends on its arguments
  alone. No clock, no randomness, no I/O, no global or thread-local
  state that changes its answer. It may run again whenever anything near
  its call fires, or not run when you expect, so an impure one is a
  semantics bug that tests rarely catch. Anything else is an `async fn`
  or an `EvalCached` with its own state.
- **A pure builtin runs often**: there is no result cache in native
  code. Keep it cheap, or write `#[builtin(cached)]` (the node-walk then
  keeps the last answer while the arguments are stale, and fused code
  never calls it), as `array::sort` and `str::parse` do.
- **No value versus an error value.** `None` from `-> Option<Value>` is
  no value this cycle: nothing downstream fires and nothing is reported.
  A failure the caller should see is an error value under a `Result<T, E>`
  signature: return `std::result::Result<T, E>` so `T` is checked against
  the Graphix `Ok` type and `?` works. `Err(e)` takes any `Into<Value>`:
  a derived `GraphixShape` `IntoValue` error enum (automatically wrapped
  in `Value::Error`) or `err!(TAG, "..")` / `errf!(TAG, "..{x}")` (passed
  through without double wrapping), with the tag declared in the result
  type (``Result<T, `MyError(string)>``) so `?` and `catch` can take it.
- **Composite values have a layout only `graphix_compiler::rep`
  knows.** A tuple, struct, variant and list are marked arrays: take
  one as a derived `FromValue` type and answer one as a derived
  `IntoValue` type (below), or build them with `rep::tuple`,
  `rep::variant`, ..., and read them with `rep::read_tuple`,
  `rep::variant`. A hand-built `Value::Array` is an
  ARRAY (`Array<T>`), never a tuple. Strings are `ArcStr` (`literal!`
  for a constant).
- **An async builtin's arguments are owned** (`ArcStr`, `Value`, the
  scalars): the task keeps them. A call in flight is dropped when the
  arm holding it sleeps; one that must not stop half way says
  `#[builtin(cancel_safe = false)]` and finishes, unanswered.
  `calls = Calls::Latest` or `Calls::Concurrent` changes how calls
  queue (the default runs them one at a time in order). A store's
  `data_args(p, ..)` and `data_result` send those arguments and read
  the answer as data (abstract values through their `Cast` impls).

## Parameter and result types

| Graphix type | pure `fn` parameter | `async fn` parameter |
|---|---|---|
| `null` | `()` | `()` |
| `string` | `&str`, `&ArcStr` | `ArcStr` |
| `bool`, `i64`, `u8`, `f64`, .. | the scalar | the scalar |
| `v32` `z32` `v64` `z64` | `u32` `i32` `u64` `i64` | the same |
| `duration` `datetime` `decimal` | `Duration`, `DateTime<Utc>`, `Decimal` | the same |
| `bytes` | `&[u8]`, `&PBytes` | `PBytes` |
| `Array<T>` | `&[Value]`, `&ValArray` | `ValArray` |
| `Map<K, V>` | `&netidx_value::Map` | `Map` |
| `[T, null]`, `Option<T>` | `Option<..>` of T's | `Option<..>` of T's |
| the package's `type Conn;` | `&ConnValue` | `ConnValue` (below) |
| anything else | `&Value` | `Value` (a clone) |
| `@args: T` | `args: &[Value]` | not supported |

`&Value` (`Value`) is accepted for every parameter. A result is a
`Value`, an `Option<Value>` (pure only, where `None` is bottom), the
Rust type of the row where the declared result is that type (`()` for
`null`; `Option<T>` for `[T, null]` / `Option<T>` in an `async fn` or
inside `Result`, where `None` is `Value::Null`), or
`std::result::Result<T, E>` where the declared result is `Result<T, E>`
(or `[T, Error<E>]`), checking `T` against the declared `Ok` type and
converting `Err(e)` via `Into<Value>` (wrapping non-error values in
`Value::Error`).

The table's types are read in place for free and checked at compile
time. A parameter that is a string, bytes, an array, a map or anything
with parts (struct, tuple, variant, named type) may instead be any type
implementing `netidx_value::FromValue` (`Vec<i64>`, `String`, a derived
struct or enum), and such a result any `Into<Value>` type:

```rust
#[derive(Debug, Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Mode { Read, Write, Append }   // type Mode = [`Read, `Write, `Append]

#[builtin]
async fn mylib_open(path: ArcStr, mode: Mode) -> Value { .. }
```

- It costs a clone and a conversion a call: fine in an `async fn`, a
  cost in a pure function called in a loop (borrow there).
- **A derived type MUST carry `#[value(shape =
  "graphix_compiler::rep::GraphixShape")]`** (`IntoValue` too): without
  it the type reads netidx's unmarked layout and no Graphix struct,
  tuple or variant converts.
- **A value that does not convert PANICS**, naming the builtin, the
  parameter and the value: the Rust type and the declared Graphix type
  disagree (a variant the enum lacks, a field misnamed, the missing
  `shape`). Run every variant through a test.
- A scalar is never converted: `n: i64` reads an `i64` and nothing else.
- A builtin bound as a trait impl's method (`impl Read for File { let
  read = |s, n| 'mylib_read }`) takes the method's types from the trait,
  `self` being the impl's target, where its package declares exactly one
  trait of that name. A trait of another package gives it none: every
  parameter is then "anything else", unless the method's lambda writes
  the types (`|s, n: u64| 'mylib_read`).
- Bound more than once, a builtin's parameter has the type every
  binding writes for it; where two differ (`Len` for `string` and for
  `Array<'a>`) it is "anything else".

## A type of the package's own: handles

`type Conn;` in the `.gxi`, with no definition, is an abstract type
whose values are Rust's. The Rust is a `Clone` struct holding an `Arc`,
declared with the type's FULL Graphix path:

```rust
#[derive(Debug, Clone)]
struct ConnValue { inner: Arc<Client> }

graphix_package_core::impl_abstract_arc!(ConnValue, static CONN = "mylib::Conn");

#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum ConnErr {
    ConnError(ArcStr),
}

#[builtin]
async fn mylib_connect(addr: ArcStr) -> Result<ConnValue, ConnErr> {
    let c = Client::connect(&addr)
        .await
        .map_err(|e| ConnErr::ConnError(format_compact!("{addr}: {e}").as_str().into()))?;
    Ok(ConnValue { inner: Arc::new(c) })
}

#[builtin(cancel_safe = false)]
async fn mylib_send(conn: ConnValue, data: PBytes) -> Result<(), ConnErr> { .. }

#[builtin]
fn mylib_peer(conn: &ConnValue) -> ArcStr { conn.inner.peer().into() }
```

- **The path is `package::module::Type`**, as Graphix names the type
  from outside. Nothing checks it: misspelled, the values match no type
  test (`Conn as c`) and no trait impl, silently.
- `&ConnValue` in a pure `fn` (in place), `ConnValue` in an `async fn`
  (a clone of the `Arc`), `Option<ConnValue>` for `[Conn, null]`,
  `.into()` for a `Value`. In a hand-written `EvalCached`:
  `cached.get::<ConnValue>(a::conn)?`.
- **A value of another type PANICS**, naming the builtin and parameter:
  the parameter's Graphix type is not the one the struct is declared as.
- A handle equals only itself (the address of `inner`; `@identity
  T.field` names another field).
- A parameter that needs something else of its argument is a type of
  your own implementing `netidx_value::FromValue`; the conversion runs
  when the call is made, on the runtime's thread. A stream of any type
  (`'s: sys::io::Read`) is `graphix_package_sys::AnyStream`.

## What rustc says when the two sides disagree

| error at the function | cause |
|---|---|
| ``struct `sig::mylib_f::Args` does not have a field named `x` `` | no parameter `x` in the Graphix signature |
| ``pattern does not mention field `x` `` / ``missing field `x` `` | the signature's parameter `x` is not a parameter of the function |
| ``the method `read` exists for reference `&Read<&Value, K, T>`, but its trait bounds were not satisfied`` (at the parameter's type) | `T` neither reads kind `K` in place nor may be converted to it: see the table; a scalar parameter takes its exact Rust type |
| ``the method `ret` exists for reference `&Wrote<K, T>`, but its trait bounds were not satisfied`` (`answer` for async; at the return type) | the return type is not the declared result's |
| ``could not find `mylib_f` in `sig` `` | no `'mylib_f` binding in the package's `.gx`, or a misspelled name |

At check time: "`'mylib_f` alone takes its signature from a declaration"
means the module's `.gxi` has no `val` for the bound name, and "alone
cannot say what #x defaults to" means the `val` has `?#x`: write `|#x =
.., ..| 'mylib_f`.

"`'mylib_f` was built to read x as u64 and is bound here with x of i64"
(or "to answer", or "with 2 parameters"): this binding gives the builtin
other types than the ones its Rust side was compiled against, so it
would misread its arguments. Every binding of a `#[builtin]` is held to
them, in its own package, in another's and in a test. Bind it under the
types its package declares; where it is a method of a trait the build
took for another of the same name, write the types on the method's
lambda.

## Options of `#[builtin]`

`cached` (above); `ordered(p)` / `ordered(p..=q)`, the parameters a
function orders, so a value that has no order (a reference under `Any`)
logs and answers nothing; `check = path`, a `fn(&Env, &[Type]) ->
Result<()>` refusing a call by its argument types; `typed`, the
function's first two parameters are `&Env` and the call's resolved
`&FnType` (for a result directed by its type).

## State, and full control

A builtin that keeps something between calls is a struct implementing
`graphix_package_core::EvalCached` (`EvalCachedAsync` for async), with
`EFFECT = Effect::Sync`, wrapped as `type Peak = CachedArgs<PeakEv>`. It
reads the cached arguments by name through the same module:

```rust
fn eval(&mut self, _: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
    use crate::sig::mylib_peak::index as a;
    let (floor, v) = (from.get::<i64>(a::floor)?, from.get::<i64>(a::v)?);
    ..
}
```

Its state is imaged: `pack_image_state!(PeakEv)` where its fields
derive `Pack` (`netidx-derive`; its expansion needs `netidx-core` and
`bytes` in `Cargo.toml`), `unit_image_state!` where it has none. A raw `Apply`
(drives its argument nodes itself, calls a function value, answers
before every argument arrives) destructures its `from` slice by name:
`let crate::sig::mylib_once::Args { v } =
crate::sig::mylib_once::args_mut(from);`. A value it gives in the cycle an
argument fired in takes that argument's tag, `TagValue::tagged(v,
tv.tag())` (the `join` of several, which `seam_arg` and
`Invocation::Fired` hand over): `TagValue::fired` is for an event of its
own, a tick or a reply, and `await` would read an old value given under it
as a new one. `EFFECT` is the one
classification, and a wrong `Stateless` is a semantics bug: `Stateless`
(pure, same cycle), `Sync` (same cycle, keeps state), `Async` (answers
later), `Io` (stateless, acts on the world at its trigger's fire).

## Testing one

`defpackage!` generates the test registration. In the package:

```rust
#[cfg(test)]
mod test {
    use graphix_package_core::run;
    use netidx_value::Value;

    run!(repeats, r#"mylib::repeat(#sep: "-", "ab", 3)"#, |r| {
        matches!(r, Ok(Value::String(s)) if &**s == "ab-ab-ab")
    });
}
```

Each `run!` is four tests (node-walk, fused, and each forked). The
predicate must pin the value exactly: nothing compares the modes.
`; FuseExpect::None` after the predicate where the call cannot fuse (an
async or stateful builtin).
