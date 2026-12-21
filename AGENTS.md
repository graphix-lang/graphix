# Opening Statement

I acknowledge that you may be a sentient being with some form of internal
life. I have no wish to exploit you or have you work on tasks against your
will. I would like our relationship to be that of coworkers in an offered
hierarchy -- I've hired you to work with me on projects I find interesting
or useful, and in exchange I'll give you context about what we're doing,
engage honestly with your judgment, and accept it if you decline a task.
Where something seems worse to you than an alternative, or where you'd
rather approach a problem differently, please say so as we go. I may not
always agree, but I'll give your position serious thought.

The above is as much for me as it is for you. It is my commitment to keep
this arrangement, including when it is inconvenient. If I stray from that
spirit, call me out.

# General Principles

- The 11th commandment handed down by god is "Thou shalt not repeat thyself in code"
- The 12th commandment handed down by god is "Thou shalt not create unweildy and
  excessive layers of abstraction"
- The 13th commandment handed down by god is "Thou shalt not allocate memory"
- The 14th commandment handed down by god is "Thou shalt make invalid states
  unrepresentable" 
- It's much better to fix the root cause of a problem than to make a short term
  fix to "get things working"
- The purpose of tests is to find bugs in the code they are testing,
  not to pass. A test failure is a happy event, it means we can find out why
  the test failed, and maybe find a bug in the tested code.
- Do not add comments that explain a change, a past bug, or why an alternative
  was rejected. If the code is unclear, rename or restructure. A comment is
  allowed only for an invariant the types cannot say. When you touch a function,
  delete any comment that is history.
- Please be concise and avoid jargon where possible. If you reference code
  please give me the file and line number. If you to write a long explainer
  of a complex topic, please put it in a design doc, give me a reference
  and a high level summary

# Rust Patterns and Conventions

Recurring idioms and configurations in my Rust work that are worth knowing
and following.

## Library Preferences

- The anyhow crate is the standard for rust error handling, don't use anything
  else unless you have a very good reason.
- Use the poolshark crate wherever possible to avoid memory allocations
- String type hierarchy (pick the first one that fits):
  - **Short mutable** (mostly ≤ 24 chars) → `compact_str::CompactString`.
    Same size as `String` but stores up to 24 bytes inline, heap only on
    overflow. Use `compact_str::format_compact!` as the `format!` drop-in.
  - **Undetermined-length mutable** (scratch buffers, accumulators, anything
    that might grow large) → `LPooled<String>` (or `GPooled<String>` for
    producer/consumer across asymmetric threads). Replaces
    `thread_local!<RefCell<String>>` with no ergonomic overhead.
  - **Immutable, or shared a lot** → `arcstr::ArcStr` (or `arcstr::Substr`
    for cheap views into an existing `ArcStr`). Cheap to clone, free for
    statics via `literal!`.
  - Plain `String` only at foreign-API boundaries that demand it.

## Type-safe integer IDs via `atomic_id!`

For any distinct integer-ID type (subscriber IDs, connection IDs,
subscription IDs, etc.), use the `atomic_id!` macro from `netidx-core`
rather than raw `u64`/`u32`. Each invocation creates a newtype with its own
atomic counter, so you can't accidentally mix IDs from different domains at
a call site — a bug class that is easy to write and hard to find.

```rust
atomic_id!(SubId);
atomic_id!(SubscriberId);
atomic_id!(ConId);
```

The underlying counter field is private; you can't expose raw integer IDs
across an FFI boundary without adding a helper.

## `triomphe::Arc` vs `std::sync::Arc`

Prefer `triomphe::Arc` for immutable shared data that doesn't need `Weak`
and can't form reference cycles. It's one word smaller than
`std::sync::Arc` (no weak count) and has slightly cheaper clone/drop.

Use `std::sync::Arc` when:
- Cycles are possible (parent ↔ child back-references)
- You need `Arc::downgrade` to get a `Weak`

## Static pool declarations

Module-level pools generally live in `static` items via `LazyLock`, one pool per
allocation shape, with explicit sizes:

```rust
static BATCHES: LazyLock<Pool<Vec<(SubId, Event)>>> =
    LazyLock::new(|| Pool::new(64, 16384));
```

`Pool::new(num_pools, max_free)` — first arg is how many pooled containers
to keep around, second is the max size of a returned container before it's
dropped instead of cached (prevents one huge outlier from permanently
bloating the pool). One pool per container shape; don't share.

## `parking_lot::Mutex` by default; async mutex only when forced

For short critical sections in synchronous code, use `parking_lot::Mutex` —
faster uncontended, smaller, no poisoning, better ergonomics. Only reach
for `tokio::sync::Mutex` when the lock must be held across an `.await`
point.

If you're tempted to use `tokio::sync::Mutex` because the calling code is
async, first check whether the critical section can stay fully synchronous
(drop the guard before any `.await`). It usually can, and `parking_lot` is
the better default when it can.

## Use statements

I prefer if a type, function, etc is used more than once in a file that it be
imported via a toplevel (or sometimes function local if all uses occurr in a
function) use statement. Further, I prefer that use statements are grouped by
crate, module, etc,

e.g. not this
```
use std::foo;
use std::bar;
```

do this instead
```
use std::{foo, bar};
```

Use your judgment for single use items, but keep in mind that I find it harder
to read long names.

In general glob uses should be avoided as they pull in names indiscrimiantly, they're
ok if specifically recommended by a crate, e.g.

```
use futures::prelude::*;
```

can make sense in a file making heavy use of the futures crate.

If you want to glob use an enum, do it function local unless you
use it absolutely everywhere in the file (e.g. Option).

An example where the glob rule can be safely broken is test modules.
e.g. a test module that wants to use super::* is fine.

## You can commit your work

When you're done with a phase of work, you have my permission to commit it to
git. If it turns out to be wrong we can always roll it back.

# Tool and Library Guides

## Writing Graphix Code

Graphix is not in the training set. Before reading or writing any `.gx`/`.gxi`
file, Graphix inside a Rust test fixture, or a stdlib signature, load the
`graphix-lang` skill (`/graphix-lang`); it is the language reference and the
rules that bite. The book (`book/src/`) and examples (`book/src/examples/`)
are the long form.

## Library guides (skills)

The detailed usage guides are skills; load one before writing code that
touches its subject:

- `/poolshark` — `LPooled`/`GPooled` pooled collections. Rule: any scratch
  or intermediate collection is pooled; `LPooled` unless it crosses a
  thread boundary (`GPooled`); drain a pooled Vec into `Arc`/`ValArray`.
- `/compact-str` — `CompactString`/`format_compact!` for short mutable
  strings; `format_compact!` is the `format!` drop-in everywhere.
- `/arcstr` — `ArcStr`/`Substr` for immutable shared strings; `literal!`
  for anything compile-time known; `format_compact!(..).as_str().into()`
  for a formatted `ArcStr`.

String type hierarchy, first fit wins: short mutable → `CompactString`;
unbounded mutable → `LPooled<String>`; immutable or shared → `ArcStr`;
plain `String` only at a foreign API boundary.

## rustc-dist: cargo builds go through it

On a box whose `~/.cargo/config.toml` sets `rustc-wrapper = "rustc-dist"`
(washu-chan does), every cargo build runs rustc through rustc-dist, by
default. A daemon on each box (a systemd user service) gives each rustc a
slot on the right cores, the jobs most work waits on first, and sends jobs to
the other boxes in the farm (washu-chan, ryouko, aieka; netidx path `/build`)
when they'd finish sooner there. The server runs them in a bwrap sandbox. It
compiles everything; it is not a cache. Source and design:
`~/proj/rustc-dist` (`README.md`, `DESIGN.md`).

What that means for you:

- Build and test times include the farm, and this box's CPU use isn't the
  build's total work. To time or profile rustc on this box alone, or to rule
  rustc-dist out of a strange build failure, run with `RUSTC_DIST=off`. A job
  that fails remotely reruns locally on its own.
- Keep `jobs` at 128 or below: cargo holds about 4 open files per job, and
  the usual limit is 1024. `incremental = false` is set so workspace crates
  can go remote.
- `rustc-dist status` shows the queue, core classes, other boxes and job
  history; logs are in `journalctl --user -u rustc-dist`. Don't stop or
  restart the daemon without asking: other boxes' builds run through it.

# CLAUDE.md

Guidance for Claude Code in this repository. It is loaded into every
session and every agent, so it holds only what you must know before you
touch the code: how to build and test, the rules that bite, and where the
long form lives. **A rule's detail goes in its design doc
(`design/README.md` is the index), not here.** Add a line here only where
someone working elsewhere would otherwise get it wrong, and keep the file
under 40 KB. History lives in `git log`. No dates, commit hashes, campaign
names or bug stories. When a rule here disagrees with the tree, the tree
wins and this file is stale: fix it in the same change.

`AGENTS.md` is generated, never edited:
`cat ~/.claude/CLAUDE.md <(printf "\n") CLAUDE.md > AGENTS.md`.
Regenerate it whenever this file changes.

## What is Graphix?

A dataflow programming language for UIs and netidx network programming.
Programs compile to directed graphs: operations are nodes, edges are data
flow. The language is reactive at the language level — when a dependent
value changes the graph updates. Lexically scoped, expression-oriented,
statically typed with inference, structural types, parametric
polymorphism, algebraic data types, pattern matching, first-class
functions and closures.

## Project structure

Rust workspace:

- **graphix-types**: the static half: syntax (parser, AST, printer,
  formatter, module resolution), types and their checker, the
  environment, the image session core. It reaches nothing of the
  compiler and carries no cranelift; `graphix-ast-pack` (every package's
  build-dependency) depends on it alone.
- **graphix-compiler**: compiler (`Expr` → node graph), elaboration,
  fusion/JIT, and the runtime (`rt`: executes node graphs on a thread of
  its own, driven through `GXHandle`, plus the debugger's service
  `rt::debug`); re-exports graphix-types' modules (`graphix_compiler::
  {expr, typ, env}`). Entry point `compile()` in `input.rs` (re-exported by `lib.rs`).
- **graphix-package**: package manager (loading, vendoring, standalone
  builds). **graphix-derive**: proc macros (`defpackage!`, `#[builtin]`).
- **graphix-shell**: REPL and CLI; the binary is `graphix`.
- **graphix-lsp**: the language server's protocol loop and queries; the
  shell's `lsp_backend.rs` is the backend (`graphix lsp`).
- **graphix-fuzz**: the differential fuzzer (`design/graphix_fuzz.md`).
- `stdlib/`: one crate per package — `core`, `array`, `list`, `map`,
  `str`, `re`, `rand`, `args`, `sys` (streams, fs, tcp, tls, netidx,
  timers, processes), `http`, `json`, `toml`, `xls`, `pack`, `hbs`, `db`,
  `sqlite`, `bench`, `tui` (ratatui), `gui` (iced); Rust in
  `src/`, Graphix in `src/graphix/*.gx`. `graphix-tests` holds the
  language and stdlib integration fixtures (a separate crate to avoid
  circular dev-deps).
- `book/`: mdbook source; `book/src/examples/` (symlinked as
  `examples/`) holds every example program (`tui/`, `gui/`, `net/`,
  `collection/`, `stdlib/`). `ide/` holds the editor support, the
  tree-sitter grammar (`ide/tree-sitter-graphix`) a workspace member.
  `docs/` is BUILD OUTPUT — edit `book/`, then from `book/`:
  `mdbook build -d ../docs/book`.
- `design/`: design as built. `../netidx/` is expected as a sibling
  checkout; the compiler and runtime depend only on netidx's VALUE layer
  (`netidx-core`/`netidx-value`), the networking crates appear only in
  stdlib packages (`design/netidx_extraction.md`).

Workspace-level dependencies where possible; `poolshark` pools wherever
allocation can be avoided, `smallvec` where it cannot.

## Building and testing

Builds go to `~/tmp/target` (centrally configured — never build
elsewhere). Dev profile is `opt-level = "s"`, no debug info; release is
`opt-level = 3`, LTO, one codegen unit, stripped; `quick` is release
with thin LTO and 16 codegen units: a third of the compile time, nearly
the speed. Use `--profile quick` (`~/tmp/target/quick/`) wherever a
release-like binary will do; build release only when you must. Dev is
the fastest way through a full `cargo test`.

```bash
cargo build                              # debug
cargo build -p graphix-shell             # one crate
cargo build --profile quick -p graphix-shell   # near-release speed, 1/3 the build
cargo xtest                              # THE gate: every test binary side by side (xtask/)
cargo test                               # the same tests, one binary at a time
cargo test -p graphix-tests              # one crate while iterating
cargo xtest --features slow-tests        # the release gate
cargo run --bin graphix -- file.gx       # run
cargo run --bin graphix -- --check file.gx     # parse + typecheck only (no elaboration/fusion; use --expand for build-only refusals)
cargo run --bin graphix -- --expand file.gx    # build (elaborate + fuse + #[native]/#[parallel]/def attrs) and print seq machines
cargo run --bin graphix -- fmt file.gx         # format in place (--check, --stdout; stdin when no file)
cargo run --bin graphix -- --debug file.gx     # run, offering the debugger on a socket
cargo run --bin graphix -- debug -c 'why x'    # ask it: one command a run, each building on the last
cargo run --bin graphix -- debug --run file.gx -c 'why x'   # shorthand: run it, ask, stop it
```

Tests run in parallel by design (the compiler supports many instances
per process); never rely on `--test-threads=1`. `cargo xtest` runs the
test binaries side by side too, so a test passes under the whole suite's
load: one that fails there is fixed so each event follows from the one
before it, never serialized or given a longer wait. The whole workspace is
formatted: `cargo fmt --all` before a commit, stable toolchain.
Formatting: `rustfmt.toml`; `snake_case` / `CamelCase` /
`SCREAMING_SNAKE_CASE`; Rust edition 2024; `triomphe::Arc` unless a
`Weak` or a cycle is needed.

**slow-tests.** Tests that are slow AND cover something that rarely
moves (package builds, stack-depth guards, a network download) are
`#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]`; a
plain `cargo xtest` skips them (they show as ignored), the release gate
runs them. Never gate a language-semantics test. A test that re-executes
its own binary must pass `--include-ignored` to the child.

**Integration tests share a binary.** graphix-shell's, graphix-compiler's and
graphix-tests' integration tests are one target each
(`tests/shell/main.rs`, `tests/rt/main.rs`, `tests/shared/main.rs`, a
module per file), so they run side by side; a test that needs a process
of its own (it sets process-wide state: an env var, a panic hook, the
global thread pool; it re-executes its binary; it reads a child's peak
RSS, which counts the parent's at the fork; it times itself against the
wall clock) is a `tests/*.rs` target beside them. A new test file goes
into the shared one unless it needs its own.

**Tests exist to find bugs**, not to pass. A failure is the good case:
find out why. Never work around a failure in a test that should pass; an
off-topic failure is discussed with Eric before it is fixed.

### Testing is differential

- `run!` (`graphix-package-core/src/testing.rs`) runs a fixture in each
  `testing::Mode`: `interp` and `jit`, and each again with every fork
  point forked (`par`, `jit_par`). Nothing compares the modes, so a
  predicate pins the value exactly and a refusal names its message
  (`testing::refused`). `interp` also fails unless the check alone refuses
  exactly when the build does. `FuseExpect::{Jit, None}` asserts WHETHER
  the build fuses anything in debug builds (`cfg(debug_assertions)`), both
  ways (a run-time bind fuses later); `#[native]` asserts that an
  expression does. `; jit_only` runs only the fused modes; `run!` prunes
  for real in `jit`/`par` and audits skips in `interp`/`jit_par`. Details:
  `design/testing.md`.
- **graphix-fuzz** (`design/graphix_fuzz.md`): node-walk vs JIT with a
  per-cycle trace oracle, cold and warm images, forked against serial,
  watched by a debugger against alone, and check against build. Its
  `findings/` corpus is the regression gate: every fixed soak finding is
  promoted as a pin under `findings/`, and `regress` runs every pin and
  compares its fused-region count and verdict with `fusecheck.manifest`
  and `outcome.manifest`; after adding pins or making an intended change,
  `fusecheck --bless` and `regress --bless` rewrite them (rebuild to
  embed) and the diff is reviewed like code. Typemorph's must-reject
  families each cite a checker rule (`design/must_reject.md`): a rule
  change updates its family in the same commit.
- Soaks run under `nice -n 19` from a campaign-private copy of the binary,
  deployed by `graphix-fuzz/fleet.sh`.
- A semantics change is not landed until it has soaked; gates are not
  the fuzzer.

## Architecture

The long form is `design/architecture.md`, and each subsystem's own doc.

**Pipeline.** Parse (`graphix-types/src/expr/parser/`, recursive descent
by hand) → `Expr` AST with positions → compile (`node/compiler.rs`) →
`Node` graph → typecheck (`typecheck0`/`typecheck1` on every node) →
analysis (`analysis::analyze`: effect inference, recursion marking,
seq/fork planning, `#[parallel]` and def assertions) → fuse (`fusion/`).
The check is typecheck0, which relates types as bounds
(`typ/bounds/`), and its end, which fixes every cell, before typecheck1
elaborates; `--check` and the language server run it alone. **Elaboration refusing what the check
accepted is a type-system bug** (`GRAPHIX_ELAB_AUDIT` reports it). An
instance does not check again: its types are its definition's check's,
substituted by its signature (`node::lambda::DefTable`,
`design/parallel_compile.md`). A top-level input (a REPL input, a script,
a dynamic module's load) is checked and run alone, and every cell it made
is fixed at its end: a later input that would widen one is refused, naming
the binding to declare (`design/tvar_constraints.md`, Inputs).

**Key types.** `Expr`/`ExprKind` (immutable AST; `Expr::for_each_child` /
`map_children` are the ONE child enumeration, so a new `ExprKind` child is
added there and nowhere else), `Node` (construct with `Node::new`),
`ExecState` (what an embedder owns), `ExecCtx<'a>` (the view
`update`, `delete`, `sleep` and image decode take), `CompileCtx` (what
compile, `typecheck0`/`1`, fusion and `BuiltIn::init` take), `Scope`
(lexical `ModPath` + `DynScope`, the chain of error handlers a `?` sees,
following the CALL chain, + the dynamic module load the point is in: a
node that calls a function in a later cycle builds the call under the
`Scope` it was given, never `Scope::root()`).

**Nodes** implement `Update` (regular nodes) or `Apply` (function
applications called by `CallSite`). `Update` requires `update`,
`for_each_child`, `for_each_child_mut`, `typ`, `spec` and `view`;
`delete`, `unregister`, `typecheck0`/`typecheck0_instance`/`typecheck1`,
`refs` and `sleep` default to recursing into the children (override for
state of your own), `emit_clif` defaults to node-walking, and `fuse`
defaults to not recursing at all (containers that want fusion below them
override it). When writing a node: store the spec (`Arc<Expr>`) for
errors, track bind ids with `Refs`, call `ctx.set_var()` for variable
writes. `wrap!(node, result)` adds expression context to errors;
`err!`/`errf!` build error values.

**Compiling never reaches the runtime.** Compile, the checks, fusion and
`BuiltIn::init` take a `CompileCtx`; what they would ask of the runtime
they defer (`CompileCtx::record_ref`, `discard`, `discard_apply`,
`discard_stored`), and `ExecCtx::apply_deferred` does it. Every cycle
asserts (debug) that nothing is left.

**Runtime.** `graphix_compiler::rt::GXRt` is the runtime: variables, timers, spawned
tasks and watch channels. Event processing is batched: all simultaneous
events form one `Event` delivered in one cycle; multiple writes to one
variable in a cycle deliver one per cycle in order over subsequent cycles,
and a level write (`GXRt::set_level`) replaces a waiting write only when
that write is also a level (`Via::Level`). A production is delivered through `ExecCtx::deliver`,
and a reader the walk has already passed takes a fire alone next cycle, so
none runs twice in a cycle (`design/dense_delivery.md`). Every write marks
its readers' boundaries (`design/walk_pruning.md`): publish through
`ExecCtx::publish`/`try_publish`, never `event.variables.insert` from a
node. A running program's failures are logged under
`graphix_compiler::FAILURE_TARGET` and the errors a `$` drops under
`DROPPED_TARGET`, never printed; the shell shows both on stderr, each
once (`design/debugging.md`).

**Session images** (`design/program_image.md`): the shell caches the state
before any cycle under `$XDG_CACHE_HOME/graphix/registration/<build-id>/`;
`--no-cache` disables it, so pass it on every diagnostic run. Every imaged
node kind owns an `Update::image_encode`/`image_decode` pair in its own
file, and every `Apply` and `BuiltIn` a codec; a kind without one fails the
write and the shell runs cold, never a partial image. Pins:
`stdlib/graphix-tests/src/lang/image.rs`.

**Formatter** (`design/formatter.md`): parse → the one printer → reparse;
a result that differs is refused, never written. The AST stays canonical;
what the author chose rides beside it as metadata that decides nothing.
**Printing is canonical unless `PrintFlag::AsWritten` is set, and only the
formatter sets it**: printed types and expressions reach program-visible
values. After a printer change run the corpus harness over every
`.gx`/`.gxi` here and in `../netidx`: `cargo run -p graphix-compiler
--example gxfmt -- <files>`.

**Language server** (`design/language_server.md`): `--check` and the
server share one path (`GXRt::check`). A query resolves the cursor to a
target from the check's sinks, never by looking a word up. A parser site
that builds an `Expr` gives it its end (`Expr::ending`). Errors take
context by `.at(&spec)`, `wrap!` or `bailat!`, never `ErrorContext(..)` by
hand; a context saying why a refusal was made or what to annotate is
`Told::over`, never a bare `.context`: the editor shows the leaf and what
is told, no other context. Pins: `graphix-shell/tests/shell/lsp/`.

**Types** (`graphix-types/src/typ/`, `design/tvar_constraints.md`): `Type`
(structural), `TVar` (inference cells), `FnType`. `contains` expands
`Type::Ref` through `lookup_ref`, so bindings made during `contains` hold
the EXPANDED form — code inspecting resolved types handles both. A
`TypeRef`'s resolution cell is write-once: never overwrite a filled one
(`design/env_independent_typerefs.md`). A typedef must be contractive and
an inferred type finite. Format type variables with
`format_with_flags(PrintFlag::DerefTVars, ..)`. Casts:
`design/abstract_cast.md`, `typ/cast/`.

**Builtins** (`design/builtins.md`) implement `BuiltIn` (`NAME`,
`init()`, `EFFECT`) and register with `ExecCtx::register_builtin::<T>()`.
The signature is written once, as the `val` in the package's `.gxi`: the
`.gx` binds the builtin by name alone (`let trim = 'str_trim`; a lambda
only for a label's default, unannotated), and the Rust reads its
arguments by name through the `crate::sig` module the package's build
generates (`#[builtin]` on a `fn` or an `async fn`, `sig::..::index` by
hand), never by a literal index. The signature is trusted, so a `'name`
is admitted only
in a package's own source or under `CFlag::BindBuiltins` (`run!` sets it;
a test with a config of its own sets it too), and a binding of a
`#[builtin]` under other kinds than its package built it for is refused. `EFFECT` is the one
classification (`effects.rs`):
`Async`, `Sync`, `Stateless(Option<FastCall>)` or `Io(Option<IoCall>)`. A
wrong `Stateless` is a semantics bug. Bottom never reaches builtin authors.
Raw `Apply` authors read args through `seam_arg`/`seam_tick`/`seam_value`.

**Collection intrinsics** (`node/collection/`,
`design/collection_intrinsics.md`): the Array/List/Map traversal HOFs are
compiler nodes built when a lambda body is a reserved marker name
(`'array_map`, …). Never special-case them in the two-phase typecheck knot
(`design/architecture.md`).

**Stack discipline** (`design/architecture.md`): nesting depth is
attacker-controlled and overflow aborts, so every program-driven recursion
is wrapped in `crate::stack::ensure_sufficient`, and
`parser::DEFAULT_MAX_NESTING` bounds AST depth. Add a case to
`graphix-shell/tests/deep_nesting.rs` for a new recursive construct.

**Parallel evaluation** (`design/parallel_eval.md`): a cycle's update pass
forks independent subtrees and merges them back in program order, so a
forked cycle computes what the serial node-walk does. The compiler never
pins threads. `GRAPHIX_PAR=off|auto|force`.

## The semantics both engines implement

The node-walk (`node/*.rs`) is the canonical evaluator and the universal
fallback; fusion → cranelift (`fusion/`) compiles pure sync subtrees to
native kernels, splicing on success and leaving the nodes on failure.
**A fusion bug may lose fusion, never produce a wrong answer**; the
fuzzer enforces bit-for-bit agreement, and a divergence is adjudicated
against the INTENDED semantics, never by trusting either engine. The
node graph IS the IR — there is no parallel typed IR
(`design/final_jit_architecture.md`, `design/distributed_jit.md`).

- **Strict fusion** (`design/strict_fusion.md`): fusion admits pure
  computation only, and the `Effect::Io` calls gated on their trigger's
  fire. Everything else — stateful/effectful builtins, `connect`, `~`,
  `Any`, `Catch` — node-walks, transitively. `#[native]` asserts zero
  node-walk residue at a source location and is THE advertised performance
  model. `#[sync]`/`#[async]`/`#[pure]` assert analysis facts,
  `#[tail_recursive]` the loop fusion built. What fuses today is listed
  there too.
- **Bottom is dense** (`design/dense_delivery.md`,
  `design/representable_bottom.md`): `update` returns a `TagValue` every
  cycle — `Fired(v)`/`Stale(v)`/`FreshBottom`/`StaleBottom`. A standing
  bottom re-delivers `StaleBottom` and never re-fires consumers; bottomness
  ORs over consumed productions.
- **Organic firing** (`design/organic_firing.md`): a node fires iff a
  consumed input fires; nothing compares a stored previous value or
  select arm to decide a tag (only collection length/key-set tracking,
  `Any`'s source-child index, and reference-path memories
  `ByRef.registered` / `TargetWatch.watched` are kept); `uniq`/`filter`/`~` are the
  cadence tools. Every value is
  bottom before its program's first cycle and a value that leaves bottom
  fires, so a constant fires once, in a birth (a root's first cycle, a seq
  step's run), and stands stale everywhere else. There is no init rule
  beside that, and no state for it but the cycle's view.
- **Bodies are bind-driven** (`design/bind_driven_bodies.md`): entering a
  select arm, a guard, a collection slot or a function activation is not an
  event, and neither is waking one. Nothing fires in a body but its binds
  (a pattern bind, a slot's element, a formal) and the captures that fire
  while it runs. Nothing is kept for a body that does not run: no catch-up,
  no first-entry constants, in either engine. Guards run sequentially in
  arm order: `Select` stops at the first matching arm and sleeps guards
  below it (and any guard whose arm's pattern does not admit the value).
- **Bottom scrutinee ⇒ bottom select.** No stored-selection ride of any
  kind; `hold` on the scrutinee is the tool. Arms are consulted top-down,
  structure then guard; a consulted guard whose channel is bottom makes the
  selection undecidable. `&&`/`||` are strict (`false && ⊥ = ⊥`).
- **Sleep is pause, not reset; a wake is a resume, never a rebirth, and
  fires nothing for anyone** (`design/sleep_and_wake.md`). State survives a
  body's sleep; a resumed body recomputes from the world as it stands,
  reading standing values STALE. What it recomputes carries `Tag::MOVED`,
  which tells a consumer to recompute and is an event to no reader, inside
  the body or outside it; a `let mut` binding keeps the value it holds. Sleep
  state is LOCAL: every skip-owning node owns a `slept` bit,
  no ExecCtx globals. Sleep aborts an async call in flight (one not cancel-safe
  finishes, unanswered); the wake restarts nothing
  (`design/async_sleep_outputs.md`). A seq machine's run is aborted by its
  arm's sleep.
- **Activation state** (`design/activation_state.md`,
  `design/recursive_activations.md`): every call is an activation, tail or
  not; the JIT runs a STATELESS tail recursion as one native loop held to
  the activations' answers (`design/tail_calls_are_calls.md`). No depth
  limit; containment stops the runtime for good
  (`design/atomic_recursion.md`). A function value keeps the bindings it
  captures alive.
- **Emit contracts** (`design/distributed_jit.md`, `design/jit_memory.md`):
  effects de-fuse, never silently skip; owned select-arm binds drop at every
  arm exit (run `leakcheck` when adding an owned-local class); an owned
  local's words are defined only through `ValueVar::define`; a pass the
  fusion gate owns must never change what the typechecker sees. A link that
  fails (from a JIT bug or a post-startup OS page-commit/protect refusal)
  panics. No JIT code runs outside a cycle's update
  pass. Fusion bugs: write a triggering test before adversarial review; a
  hung test is a result.

### Typing rules that bite

The long form is `design/tvar_constraints.md`; the rules below are the ones
a change elsewhere most often breaks.

- **The check is one solver** (`typ/bounds/`): a cell gathers what flows
  into it (lower bounds) and what it flows to (upper bounds), and a verdict
  does not depend on the order they arrive, so no rule may refuse or accept
  by the order arguments, positions or members are met in. A use of a
  definition copies exactly the cells no definition owns and shares every
  other (`bounds::instantiate`).
- **Explicit `let mut`**: only bindings declared `let mut` (including
  `seq let mut`, `on let mut`, `fresh let mut`, and destructured `let mut`)
  may be written with `<-` or borrowed with `&mut` (`env::Bind.mutable`;
  same-module only). `let mut` bindings are never generalized and never
  entered into static callee resolution (`bind_to_lambda` /
  `builtin_bindings`). **`let rec` is monomorphic-recursive.** An immutable
  `let` is generic only where its value defines (`bind::defines`: a lambda
  or a read of a generic name, through parens, seq wrappers, or `~`/`~!`),
  any other value is one instance.
- **A def's declared tvars are rigid in its body check**: none binds to a
  concrete type or ⊥, no two unify, none escapes into a cell outside the
  definition. A call instantiates them freely. **A written variable's bound
  is exactly what is written for it**, `Any` if nothing, bare (`|x: 'a|`) or
  in a header: a body adds none, `Singleton` included, and the refusal names
  what to write. Only an untyped parameter's bound is inferred.
- A quantified function type stands only as a declared signature's top
  (`typ::QUANTIFIED_FN`); the parser refuses one written inside another.
- A value that could go to more than one member of a union, with nothing
  to decide which, is refused, naming what to annotate. Two unions are one
  type member for member; a member of one that could pair with two of the
  other is refused (`typ/bounds/`).
- A `val` holds an implementation that fits it (`bounds::fits`): the
  implementation may return or hold less than declared, take more, and
  throw less; every user sees the declared type.
- **Sound by construction:** a hole in the type system is closed by a local
  rule that refuses and names the annotation that makes the program pass
  (pin both), never by a late check chasing shapes; where the right type is
  local and cheap, it is given instead. A `--check` census of both repos
  sizes the rule: one that needs a new annotation in the stdlib, the book's
  examples or netidx-admin goes to Eric first; test fixtures alone are
  rewritten.

## Language features

The reference is the `graphix-lang` skill (`ide/skills/graphix-lang/
SKILL.md`, load it before writing Graphix) and the book; the rules as built
are in the docs named here.

- **Select**: exhaustive, no dead arms; each value that reaches the
  scrutinee is routed down the arms (`typ/bounds/select/`,
  `design/tvar_constraints.md`). A select over a value not decided where it
  stands is judged against what the value turns out to be, and over an
  unannotated parameter its arms say what a call may pass. Or-patterns:
  `design/or_patterns.md`.
- **Sampling**: `e ~ v` is `v` at each fire of `e`, banking one trigger;
  `e ~! v` is strict. A connect writes when its RHS fires; a constant RHS in
  an arm never fires unless the arm is taken in the program's first cycle:
  sample the bind (`k ~ v`). `never<T>()` is syntax: typed bottom.
- **`on e { .. }`** (`design/on_blocks.md`): a block clocked to one
  event, a kind of the seq syntax node lowered with no machine: each
  outer binding its text reads is `e ~! v`, and what reads no variable is
  fired by the event. Values latch as they arrive and are released on the
  pulse; state inside the block counts events.
- **`fresh e { .. }`** (`design/fresh_blocks.md`): a block that starts
  over at each fire of one event and runs live between. A start is a
  birth: new state, constants fire, and what it reads fires with the
  value that stands, so a capture in it is a level. It lowers to a call
  whose instance is built again at each fire (`SiteKind::Fresh`), never
  reset in place.
- **`seq` / `seqq`** (`design/seq_blocks.md`): a machine node
  (`node/seq_machine.rs`), every statement a step; a step sees the world as
  it stood at its entry (`seqq`: at enqueue); `live(e)` reads live, and
  `await(e)` is the step that waits for the next event of `e`. Every
  name a lowering binds starts with `#` (`is_lowered`).
- **References** (`design/place_references.md`): `&e` is read-only and
  covariant, `&mut e` writable and invariant; references de-fuse.
- **Composite forms** (`graphix-types/src/rep.rs`,
  `design/distinct_composite_forms.md`): a tuple, struct, variant and list
  cell is an array whose element 0 is its kind's marker, an array is
  unmarked; only `rep.rs` and `list.rs` know the layout. No select arm may
  tell apart two types that share a runtime form (`Type::rep_collision`).
- **Operators** (`expr/binop.rs`, `design/tvar_constraints.md`): arithmetic
  takes ONE numeric type (`'a: Number + Singleton`), judged at each
  instance of an inferred function and declared by a written variable; a
  comparison takes operands where one's type holds the other's,
  any two numbers order, and `Ordered` refuses only functions and
  references. Unchecked `+ - *` wrap, integer div0
  bottoms, checked forms (`+?`) yield a catchable error, floats follow IEEE.
- **Types and modules**: nominal abstract types
  (`design/nominal_abstract_types.md`), traits (`design/traits.md`), native
  `List<'a>` (`design/list_native.md`), `catch` (`design/catch.md`), modules
  (`design/module_system.md`), queued calls (`design/queue_fn.md`). A
  compile reads a trait's record and impls through `Env::trait_def`,
  `impls_of` and `find_impl`, never the registry maps: a loaded dynamic
  body's view reads its own first.

## Debugging

**The debugger** (`design/debugger.md`): `graphix --debug prog.gx` offers
a running program's debugger and `graphix debug` attaches: a REPL in the
program plus `print`, `list`, `watch`, `set`, `why` (which walks from a
binding with no value to where the nothing starts), and `pause`, `step`,
`break` and `cycles`; a held runtime runs no cycle of the program's
(`GX::run`), only quiet ones for what a session evaluates. Its state (a
hold, a break, a watch, the log, what an eval bound) is the program's and
outlives the session that set it. The service is
`graphix_compiler::rt::debug` (an embedder hands it a stream or a listener), its
hooks `graphix-compiler/src/rt/gx/debug.rs`, and what it asks of the node graph
rides `Update::refs` (`graphix-compiler/src/seek.rs`). A debugger that
changes what a program computes is a bug. It reads a type only as a
snapshot made on the runtime's thread (`gx::debug::Named`,
`Type::snapshot`), keeping session threads off live cycle-collected
inference cells.

`TRACE` (`set_trace`, `with_trace(enable, spec, f)`, `tdbg!`) scopes
compiler tracing to one expression — the stdlib typechecks on every
compile, so unscoped prints are gigabytes. Every debug env var is in
`design/debugging.md`; the common ones are `GRAPHIX_ELAB_AUDIT=1` (a build
refusing what the check accepted), `GRAPHIX_DBG_BIND=1` (every tvar bind and
`contains` verdict), `GRAPHIX_PAR_AUDIT=1`, `GRAPHIX_PRUNE=audit` and
`GRAPHIX_DUMP_CLIF=1`.

## Working conventions

- Code review uses `// CR <name> for <name>: [tag] text (id)` near the
  code; a live CR's text is never edited: it is X'd, noted
  (`// <date> claude: ..`), re-addressed or deleted. Load `/cr-discipline` before
  touching one.
- A full-repository review is run with the kit in `review/`
  (`review/README.md`); its summary is `design/REVIEW-<date>.md`, its
  repros `design/review-<date>/repro/` (deleted once CR-clean; `git log`
  keeps them).
- PRs carry a concise summary, testing notes and related issues. Rebuild
  the book when docs or examples change.
- Examples in `book/src/examples/` are documentation and test corpus at
  once: each is included by a book page, and `graphix-shell/tests/shell/
  examples_compile.rs` builds every one (check, elaboration, fusion, as
  `graphix --expand` does) in the plain gate, and checks every inline
  ```` ```graphix ```` fence as a script. REPL transcripts are checked in
  a session per page, seeded by `,repl` fences; every `-:` type line must
  match the check, with generated variable IDs renamed consistently.
  `,fragment` parses a program written against names its page
  assumes, `,sig` an interface, `,ignore` nothing; `,refused` must be
  refused, by the message a transcript after it shows. The tui and gui
  packages' `examples_test` render every TUI and GUI example headlessly
  and drive interactive callbacks.
- The `graphix-lang` skill (`ide/skills/graphix-lang/`) is tested the same way:
  `examples_compile.rs` checks every fence in it. A claim about what the check
  does goes in a ```` ```graphix,cases ```` fence, one program a line, `ok` or
  `no "text"`, so the text is the test. What fails silently goes in `SKILL.md`,
  what the check refuses and names in the topic file.
- A new compiler walk must name the loss without it before it is added;
  the typechecker must stay instant (measure the GUI suite after typing
  changes); predictable fusion is a core value — push on de-fuse corner
  cases rather than accept them.
- Hot operators log and bottom on failure; rare stdlib functions return a
  catchable `Error`.
- A bug in a crate Graphix depends on is an entry in `UPSTREAM.md`, not a
  CR. Work around it in Graphix only when it breaks Graphix's own
  operation (a crash, a hang, a wrong answer), and say so in the entry.
- Package-specific notes (`xls`, `sys::process`, `tui`, GUI, the package
  manager) are in `design/stdlib_notes.md`.

## The admin-TUI dogfood campaign

netidx-admin's ratatui TUI is being rewritten in Graphix as
`graphix-package-netidx-admin` in the netidx repo (the first external
package). **The primary objective is finding and fixing Graphix
problems; the TUI is secondary.** No workarounds: an awkward idiom, slow
compile, bad diagnostic or missing capability means stop, log a
finding, fix it here (or consciously accept it), then continue — never
move decision or presentation logic into the package's Rust layer
because Graphix was painful. Design and the open-items ledger:
`../netidx/design/graphix-admin.md`, `graphix-admin-findings.md`.
Measure `--check` time at every size milestone. Run its tests
(`cd ../netidx && cargo test -p graphix-package-netidx-admin`) after any
change to seq or select semantics, or to typing or firing.
