# Builtins

Status: current principle.
Pins: `stdlib/graphix-tests/src/lib_tests/`.

How a builtin is written and classified, and what an async call site does with its invocations.

**Builtins** implement `BuiltIn` (`NAME`, `init()`, `EFFECT`) and
register with `ExecCtx::register_builtin::<T>()`. A builtin's Graphix
signature is written once, as the `val` its module's interface declares
for the name it is bound to. The binding names the builtin alone (`let
trim = 'str_trim`, `ExprKind::Builtin`), and
`expr::declared::declare_vals` gives it the signature before its
module compiles (`Module::compile_inner`, static bodies): `'name` alone
becomes the lambda the val spells, and a lambda written for a label's
default, which is a value no interface states (`|#fill = " ", s, width|
'str_pad_start`), takes its missing annotations, its variadic's type and
its type variable header from the val, as an impl method takes its
trait's (`annotate_lambda`). A bare builtin whose val has a defaulted
label, and one no val declares, are refused, each naming what to write;
a binding with no val (a helper private to its module, a test's own
binding) annotates every argument and the return itself. Pins:
`lang::interfaces::a_bare_builtin_*`.

**The Rust side reads its arguments by name, tied when the package
builds.** `graphix_ast_pack::emit`, every package's build script, writes
`OUT_DIR/graphix_sig.rs` beside the packed AST, from the same parse and
through the same `declare_vals`, and `defpackage!` includes it as
`crate::sig`: a module for each builtin the package binds, holding
`NAME`, `Args` (a field a parameter; `args`, `args_mut`), `index` and
`end` (a parameter's position and one past it, `usize::MAX` for the
variadic's end) and `kind` (the kind of each parameter's type, and
`Ret`, the result's: `graphix_types::arg`). Two bindings of one builtin
name the same parameters in the same order, or the build refuses.
A binding in a trait impl (`impl Seek for File { let seek = |s, pos|
'sys_fs_seek }`) takes its method's types as the compiler gives them to
it (`declared::method_sig_at`, `self` the impl's target, then
`annotate_lambda`), and a trait's default body its method's own. A build
has no scope to resolve the trait's name in, so it takes the one trait
of that name its package declares (`sig::Traits`) and gives no types
where there is none or more than one. A position's kind is the one every
binding writes for it: `Any` where two differ or one writes a type of
any kind, the other's where a binding writes none (`sig::agreed`).

**What a build read is what every binding has.** `sig::<name>::BUILT`
records the kinds (`arg::Built`), `#[builtin]` hands it to the builtin
(`BuiltIn::BUILT`, through `EvalCached::BUILT`), and where a binding of
the builtin compiles (`node/lambda/`) `Built::admits` refuses one
whose parameter its reader does not read, whose result its answer is
not, or with another count of parameters: a trait impl whose trait was
not the one the build took, another package's binding under a signature
of its own, a test's. A reader built for `Any` reads every kind and one for `[K, null]` (or
`Option<K>`) a `K`; `null` is `kind::Null` (`()`). An answer built as
`Any`, a `Value`, is taken on the binding's word, and so is a
hand-written `BuiltIn`, which records nothing. `Result<T, E>` (and
`[T, Error<E>]`) has kind `kind::Result<K>`, where `K` is `T`'s kind; an
answer built as `Result<Any>` accepts any `Result` binding, and a
`Result` binding refuses an answer that is not `Result` (except
`Value`). The check reads the lambda as written, as the build did, so
both see one kind for a named type (`Any`). Pins:
`lang::interfaces::a_builtin_is_bound_*`,
`a_builtin_bound_as_a_method_is_held_to_its_built_kinds`,
`a_result_builtin_*`, and `graphix-ast-pack`'s `sig::test`.
Nothing is resolved at run time or at an instance's `init`, which the
node-walk runs once a collection slot. `#[builtin]` (graphix-derive)
makes a builtin of a function named as it is. On a `fn`: a `Stateless`
one whose fast call destructures `Args` and reads each parameter through
`Arg<K>` (`Slot` for the variadic) and answers through `Ret<K>`
(`cached`, `ordered`, `check` and `typed` are `fast_builtin!`'s and
`typed_fast_builtin!`'s forms). On an `async fn`: an `EvalCachedAsync`
whose `Args` is the tuple of its owned parameters (`cancel_safe`,
`calls`), answering through `Answer<K>`. A parameter the signature
lacks, one left out, a Rust type that does not read its kind, a result
type that does not answer the declared one and a name the package binds
nowhere do not compile. A builtin written by hand reads `index`.

A parameter's Rust type reads its kind in place where `Arg<K>` says it
does, free and checked at compile time: the default for a pure builtin.
Where the kind has parts or is a collection (`arg::Casts`: `Any`,
`String`, `Bytes`, `Array`, `Map`, `Nullable` of those) any other type
is read by `FromValue`, a clone and a conversion a call, and such a
result is answered by `Into<Value>`: a derived struct or enum, a
`Vec<T>`. `Option<T>` answers `kind::Nullable<K>` in an `async fn` or
inside a `Result` (`None` is `Value::Null`; not bare on a pure `fn`,
where `Option<Value>` means bottom). A `kind::Result<K>` result may be
`std::result::Result<T, E>` (in a pure `fn` or an `async fn`): `T` is
checked against `K` (exact, or `Into<Value>` when `K: Casts`, including
`()` for `null` and `Option<T>` for nullable) and `Err(e)` is converted
via `Into<Value>`, passing an existing `Value::Error` through unchanged
and wrapping any other value (such as a derived `GraphixShape`
`IntoValue` error enum) in `Value::Error`. A scalar kind does not cast,
since `from_value` would turn one number into another silently. One set of impls cannot say "the exact
reader, else `FromValue`" (the two would overlap), so the expansion
calls `(&arg::Read::new(v)).read(..)` and `(&arg::Wrote::new(r)).ret()`
with the exact trait implemented for the value and the casting one for
its reference: method lookup takes the first that applies. A conversion
that fails panics, naming the builtin, the parameter and the value: the
Graphix type was checked, so the Rust type disagrees with it. A panic in
a fast call leaves a fused kernel through `guard_panic` and is resumed,
as the node-walk's call unwinds.

The Rust type behind an abstract Graphix type (`type Conn;`, registered
by `abstract_wrapper!` or `impl_abstract_arc!` under the type's path) is
a parameter type and a result: the macro gives `&T` an `Arg<kind::Any>`
that reads the handle in place (`arg::held`), `T` a `FromValue` that
clones it, so `Option<T>` and a derived struct holding one read too, and
`Value` a `From<T>` that wraps it. An abstract type's kind is `Any`,
which every value has, so the handle's reader is `Arg::PARTIAL`: it
reads some values of its kind by a test no build checks against the
Graphix type, and `ReadExact` panics where it reads none, as a cast
does. A parameter that takes something else of its argument (the stream
behind a value of any stream type, `sys::AnyStream`) is a type with a
`FromValue` of its own, run in `prepare_args` as the call is made.
`#[builtin]` on an `async fn` sets every const of `EvalCachedAsync`
(`cancel_safe`, `calls`, `data_args`, `data_result`); what is left to
write by hand is a builtin with state, an `init` or `typecheck1` its
types direct, a `map_value`, or a `reclaim`.

**The signature is trusted** (fused code reads a builtin's
result as the type written for it), so a `'name` body is admitted only in
the source of a registered package (`Env::package_source`: a VFS module a
registered package serves, or a file under a compiled-package override's
canonical directory (`Env::package_overrides`) compiled under that
package's scope — never a pure-Graphix `--package` mount, a top-level
file, a netidx path or program text), under
`CFlag::BindBuiltins` (a harness or an embedder whose own programs bind
the builtins it registered; `testing::Mode::flags` sets it), or in the
editor, which checks a package under development and runs nothing. A
dynamic module's body is refused it whatever the flags
(`CFlag::NoBuiltins`). Pins: `graphix-shell/tests/shell/builtin_binding.rs`,
`graphix-shell/tests/shell/source_packages.rs`.
`EFFECT` is the one classification (`effects.rs`):
`Async` (may produce later, autonomously, or never), `Sync` (same cycle
but keeps cross-invocation state, or depends on WHICH args arrived),
`Stateless(Option<FastCall>)` (a pure function of its args, never an
effect; the payload is the direct-call entry the JIT uses, `Plain` or
`Typed` by the site's resolved return type; `None` for partial-delivery
producers and the cached data operations listed in `design/strict_fusion.md`), or `Io(Option<IoCall>)` (stateless, but it acts on the world
at each fire of its trigger argument: the printers, `exit`; an arm
holding one sleeps; `IoCall` is its result fast fn and trigger, and a
kernel queues each call for `BuiltIn::perform`, which the wrapper runs
after the run). A builtin call's facts also join those of every function
argument it is handed (it may call any back at run time, where no
analysis sees it): a definition's own, which its check records from
its body (`analysis::def_body_facts`, carried in its `DefTable`), else
async. A wrong `Stateless` is a semantics bug (the JIT's native
tail loop shares state across iterations); a wrong `Sync` is one too
where it skips a wake's recompute (`CachedArgs` recomputes only a
`Stateless` or `Io` value at a wake, through `EvalCached::quiet`, which
for an `Io` builtin computes the value without the effect), and
otherwise costs the loop. A `Stateless` builtin that is its own `Apply`
computes from its arguments at every update, stale ones too, and tags
the result fired or stale; its call site marks a quiet result moved when
an argument moved (`design/bind_driven_bodies.md`, the moved mark), so no
builtin handles the bit. A `Stateless` or `Io` builtin on `CachedArgs`
that takes no argument is a constant: nothing fires it, so it evaluates
where it is born (fired there, stale at a wake) and stands after, as a
literal does (`math::zero`, `math::one`, which read the type their
result is used as). Fused, it is a constant of its kernel, its value the
fast fn's as the kernel is built (`emit::call::emit_constant_call`): a
builtin whose answer could differ from one run of an image to the next
(a directory, the process's arguments) is never `Stateless` with a fast
call (`sys::env` is `; cached`: stateless within a run, and no kernel
calls it). An async call site (`CachedArgsAsync`) runs its
invocations as its `EvalCachedAsync::CALLS` says: one at a time in
order (`Fifo`, the default), the latest only, a new one aborting those in
flight, though one that completed before the abort reached it still
answers, a cycle later if need be (`Latest`: `wait`), or each at once, answered in
completion order (`Concurrent`: stream operations — which serialize per
stream/half via `TurnQueues` — tls handshakes, and `http::request`); `sleep` aborts every call in flight except those of an eval not
`CANCEL_SAFE` (a stream read or write, a cursor read, a handshake, a
file open or seek, a db or sqlite op, a spawn:
whatever stopping mid-way would lose), which finish asleep; nothing
answers a call after its site's sleep, so such a reply is dropped, or
settled by `EvalCachedAsync::reclaim` (a stream read's bytes return to
the stream, and later reads of it wait for that), and a `Fifo` site's
next call waits for such calls to finish. `delete` aborts every call
in flight unconditionally, including `!CANCEL_SAFE` evals (settling
kept replies through `reclaim_all`): a sleeping site is paused and
expected to wake while the program still shares the stream, whereas a
deleted site is gone permanently (a removed collection slot, a replaced
function value, a reloaded module, shutdown) — letting its in-flight
reads or writes outlive deletion would pin an idle stream or peer
indefinitely and leak background tasks with no owning site left to
bound them. `sys::net::call` runs its calls side
by side: each answers `(RpcId, result)` once (reply, error or
`` `Aborted ``), in arrival order, one a cycle (its site's reply id
queues them). A call under an id in flight replaces that call, which
answers `` `Aborted ``; `abort_call` aborts one from anywhere (the table
is `NetState`'s, so `call`, `call_id` and `abort_call` are `ORDERED`); a sleep
abandons the site's calls and remints its reply id, so none answers.
Remote effects are not undone. Its completed result survives sleep, and
wake alone starts no call. `sys::net::callq` is `call` (the same
`RpcSite`) with no id in or out, answering in call order (a reorder
buffer of its own, dropped at sleep), and is not `ORDERED`. Bottom never reaches builtin authors: a bottomed arg bottoms the
invocation before `eval`. Line-reader handles re-delivered after EOF,
error, or a stop generation (seek/TLS upgrade) restart at the current
position; active readers ignore the same handle. Re-delivery never
rewinds. Queued lines at an unchanged position drain before the new
reader reads (`design/async_sleep_outputs.md`). Raw `Apply` authors read args through
`seam_arg`/`seam_tick`/`seam_value`. A value given in the cycle an
argument fired in carries that argument's tag, or the join of the tags of
all that hold a value: `seam_arg` and `Invocation::Fired` hand it over. An
argument with no value adds nothing to the join (`Tag::IDENTITY`), so a
constant's answer beside one is still new.
`TagValue::fired` is for an event of the builtin's own, a reply or a
tick (`design/seq_blocks.md`, `await(e)`). Configuration a fast fn derives
from its args (a regex, a template registry) lives in a bounded
thread-local `FastMemo`, never in state. A type-directed builtin
(`str::parse`, the reads) declares its target `'b: Concrete`; the checker
refuses the target where it settles open or holds a reference (data
can't be one; the run-time cast refuses one too) or an abstract type
with no `Cast` impl, `json::read`'s and `toml::read`'s target is also
`'b: JsonData`/`TomlData`, and so are the json and toml writers' values;
`pack` and `db` require `PackData` (`Data` plus `Type::pack_refusal`,
refusing a union where two members could store one value that holds
different abstract types of one bare name), while `sys::net` keeps `Data`
(`Type::text_refusal`: every union in the type is one member beside
null, or members each carrying a tag, a variant's or an abstract type's
name (none inside the data a `from_value` reads, where abstract values are
bare), no two the same, an error no member; `Transparent<T>` carries none
and is refused over a `T` known not to be abstract, never over a
definition's own open variable), judged of the
call's settled binding (`site_bounds`; refused at the bind, a union
target would narrow to one member), a writer declares its value `'a: Data` (no
reference, function or such abstract type; open is fine), an async
builtin's `DATA_ARGS`/`DATA_RESULT` convert a store's keys and values
both ways (the arguments keep their kind markers, so keys differ and
order as values do), and the builtin's
`typecheck1` only extracts the type, never refuses
(`design/tvar_constraints.md`); a builtin that wraps a function
(`queuefn`) declares it `'a: Function` the same way. A builtin's quantifier that a
call's result and throws do not hold, and no argument the call passes or
omits can carry a value of (no function, no open part), settles to ⊥
whatever its bounds (`CallSite::settle_unread`): `publish`'s handler is
`[fn(v: 'a) -> _, null] = null` under `'a: Concrete`. Only a name nothing
writes is the builtin it aliases (`CompileCtx::builtin_binding`): a call
through one a `<-` writes, or through a name of it, is made at run time,
where its unread quantifier settles to ⊥ as at a direct call. A definition's call sites settle with
the enclosing statement, the signature's cells exempt.
