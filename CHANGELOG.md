# 1.0.0

Graphix 1.0 is a ground-up milestone — over 6,500 commits since 0.9.0 across a
rebuilt type checker, a native Cranelift JIT, parallel compilation and
evaluation, structured reactivity, traits, nominal types, a live debugger, and a
reorganized standard library, hardened by ~38,800 tests, 896 regression pins,
and continuous multi-host differential fuzzing.

## Language and type system

- **Traits and nominal abstract types** — `trait` / `impl` declarations
  (including default methods and higher-kinded traits), core `Eq`, `Ord`,
  `Display`, `Cast`, and `Collection` traits, and nominal
  `type T = Abstract<rep>` with module-scoped visibility
- **Structured reactivity** — `seq` / `seqq` sequential step blocks (`await`,
  `until`, `live`, `try ... with`), `on e { ... }` event-clocked blocks, and
  `fresh e { ... }` resettable live blocks
- **Explicit mutability and references** — bindings are immutable by default
  (`let mut` required for `<-` and `&mut`); references split into read-only
  `&T` and writable `&mut T` with place references (`&s.f`, `&a[i]`, `&t.0`,
  `&m{k}`)
- **Bounds-based type checker** — rebuilt constraint solver with DAG-scaled type
  operations, `NoError` / `NoFun` / `Data` / `PackData` / `Concrete` /
  `Ordered` / `Discernible` / `Singleton` bounds, exact `select` exhaustiveness
  and narrowing, native `List` literals/patterns (`[<...>]`), or-patterns
  (`p1 | p2`), and `name@` captures
- **Modules, errors, and attributes** — Rust-2018-style `use` (`self`, `super`,
  `package`), dynamic modules with clean reload retirement, `catch(e) expr`
  error handlers, and `#[parallel]`, `#[serial]`, `#[native]`, and `#[pure]`
  attributes

## Compiler, JIT, and runtime

- **Cranelift JIT fusion** — compiles pure expression graphs, native lists, and
  inline collection and tail-recursive loops to native code across Linux, macOS,
  and Windows, with automatic kernel eviction and live memory relocation
- **Parallel compilation and evaluation** — parallel module checking and code
  generation, plus automatic serial-equivalent parallel subtree and loop
  evaluation
- **Session image caching** — caches compiled startup images on disk (`--no-cache`
  to bypass) with validated decoders for fast cold starts
- **Formalized runtime semantics** — exact fired/bottom delivery algebra,
  boundary walk pruning, pause/resume sleep-wake semantics, unbounded recursion
  with activation and stack containment budgets, and a network-free core runtime
  (`netidx` isolated to `sys::net`)
- **Distinct composite forms** — tuples, structs, variants, lists, and marked
  abstracts carry distinct kind markers at runtime and compact 1-byte framing in
  `pack` / `db`, preserving exact union discrimination and round-trips without
  changing the netidx wire protocol

## Tooling and documentation

- **Live debugger** — `graphix --debug FILE` and `graphix debug` attach to
  running programs for `print`, `list`, `watch`, `set`, `why`, `pause`, `step`,
  breakpoints, and live Graphix evaluation
- **Formatter, CLI, and LSP** — `graphix fmt` canonical formatter (`--check`,
  `--stdout`), `--check` and `--expand` modes, and unified checker/LSP query
  resolution in `graphix lsp`
- **Book and verification** — updated Graphix Book with every example and code
  fence tested in CI, plus `graphix-fuzz` differential verification across
  interpreter, JIT, parallel, pruned, and warm-image execution

## Standard library

- **`sys::process` and `sys` helpers** — subprocess spawning, stdio redirection,
  `wait`, `pid`, and `kill`, plus `sys::cwd`, `sys::env`, and `sys::exit`
- **Trait-based `sys::io`** — `Read`, `BufRead`, `Lines`, `Write`, and `Close`
  traits across files, TCP, TLS, stdio, processes, and in-memory `Cursor`,
  `CursorMut`, and `Buffered` types with structured `IOErrorKind`
- **`tui` and `gui` updates** — new `tui::overlay`, `tui::line_edit`, and
  `tui::form` modules, `tui::suspend` / `tui::exit`, and hardened `gui` /
  `data_table` widgets tested headlessly across all examples
- **`core` and package polish** — `Collection` for arrays and lists,
  `core::range`, `#flush` / `#flush_before` options on `queue`, and uniform
  stdlib conventions (subject-first arguments, `*Error` tags, `.gxi`-derived
  builtin signatures)

## Breaking changes

- **Explicit `let mut` and `&mut`** — bindings written with `<-` or borrowed
  with `&mut` must be declared `let mut`; writable props (`gui::window(#size)`,
  `tui::mouse`, `queuefn(#count)`, etc.) require `&mut`
- **Syntax and `core` changes** — `core::seq` renamed to `core::range` (`seq` is
  now a keyword); `catch` changed to `catch(e) expr`; `queuefn` `#trigger`
  renamed to `#clock`; `print` / `println` / `log` return `null`;
  `Result<'r: NoError, 'e>` constrains its ok branch; unnamed lambdas cannot
  declare type variables and generic arithmetic/bitwise functions require
  `Singleton`
- **Standard library APIs** — `sys::io` replaces `Stream<...>` with concrete
  types implementing the I/O traits; `xls` operates on `bytes` returning `Cell`
  / `XlsError`; error tags standardized to `*Error`
- **Rust embedder crates** — `graphix-rt` merged into `graphix-compiler`
  (`GXExt` / `NoExt` removed), static syntax/types extracted into
  `graphix-types`, and builtins read arguments by name from `.gxi` signatures

# 0.9.0

- Replaced `fxhash` with `ahash` and `nohash` across the workspace
- Upgraded `reedline` and workspace dependencies
- Fixed a sorting bug in `gui::data_table` with large tables and updated
  `data_table` examples
- Fixed `tree-sitter-graphix` package dependencies, Emacs `graphix-mode.el`,
  dev dependencies, and the package skeleton template

# 0.8.0

## Editor tooling

- Built-in LSP server — `graphix lsp` runs a Language Server Protocol
  implementation over stdio with diagnostics, completion, hover, go-to-definition,
  find-references, and document/workspace symbols
- Tree-sitter grammar — `ide/tree-sitter-graphix/` provides syntax highlighting,
  indents, and locals queries
- Editor configurations for VS Code, Zed, Helix, Neovim, Vim, and Emacs under
  `ide/editors/`
- New "Editor Setup" chapter in the book

## New widgets and packages

- `gui::data_table` — a high-performance virtual data table widget with
  resizable columns, sortable/filterable rows, calculated columns, sparkline
  cells, editable cells, netidx subscription columns, and per-row defaults
- `core::math` — full f64 math module: trig, hyperbolic, exp/log/pow, rounding,
  sign/abs, NaN/inf checks, degrees/radians, and constants (pi, e, tau, sqrt_2,
  ln_2, ln_10, infinity, nan)
- `core::opt` — option helpers: `is_some`, `is_none`, `contains`, `or_never`,
  `or_default`, `or`, `and`, `xor`, `ok_or`/`ok_or_else`, `or_else`,
  `zip`/`unzip`, `map`, `flat_map`, `filter`, `is_some_and`, `is_none_or`

## Standard library additions

- `core::queuefn(#trigger, #count, f)` — wrap a function so its invocations
  queue and release on an external trigger; optional writable `#count` ref reports
  queue depth
- `array::dedup` — return a copy with duplicates removed, preserving
  first-occurrence order (hash-based, no sort required)
- `map::change` — update the value at a key by applying a function, with a
  default for missing keys
- `map::get_or` — return the value at a key, or a fallback if missing
- `str::row_col` — split a path's last two components into `(row, col)` in a
  single builtin call

## Language and compiler

- **Function-type parameters now require names** — `fn(x: i64, y: i64) ->
  i64` instead of `fn(i64, i64) -> i64`. Names are documentation only (used for
  hover/completion popups); calls remain positional. The unnamed form is no longer
  accepted.
- The shell's `-: <type>` printout no longer dereferences type variables, so
  polymorphic types display with their original `'a`/`'b` names instead of `_<n>`
- Type inference picks the narrowest binding that unifies when merging sets
  containing unbound type variables
- Structured error positions — compile and parse failures attach `ErrorContext`
  with `Origin` and `SourcePosition` to the returned error, so IDE tooling can
  locate failures via `downcast_ref` instead of scraping message strings
- `core::filter` is now fire-and-forget: a new input arriving while the
  predicate is still working replaces the pending value rather than enqueuing it
  (use `core::queue` for strict pairing)

## Runtime

- `GXHandle::check` now returns a `CheckResult` carrying the post-compile env
  plus reference sites, module references, scope map, and (in LSP mode) sig→impl
  links and per-module env snapshots — buffers are pooled so per-keystroke
  recompiles are allocation-free in steady state
- `GXHandle::check` accepts optional per-call resolver overrides and an
  `initial_scope` for compiling package crate sources under their own module path
- `GXHandle::subscriber` exposes the runtime's netidx subscriber

## Bug fixes

- Fix function arg spec propagation
- Fix sorting stability
- Fix bug in `is_a`
- Fix type-directed printing of abstract types
- Fix many cases where ratatui panicked on invalid input
- Make chart types public

# 0.7.0

## Standard library reorganization

The separate `fs`, `net`, and `time` packages are now submodules of a
unified `sys` package with a shared `Stream` type for all I/O.

- `sys` — new umbrella package with `args()`, `join_path`, and submodules:
  - `sys::io` — unified stream abstraction (`Stream<'a>`) across files, TCP, TLS, and stdio
  - `sys::fs` — filesystem operations (was `fs`)
  - `sys::tcp` — TCP client and server sockets (new)
  - `sys::tls` — TLS streams over TCP connections (new)
  - `sys::net` — netidx publish/subscribe (was `net`)
  - `sys::time` — timers and current time (was `time`)
  - `sys::dirs` — platform-aware standard directory paths (new)
- `http` — HTTP client and server (new)
  - `http::rest` — JSON-aware REST helpers with bearer auth

## New standard library packages

- `json` — JSON serialization/deserialization with type-directed deserialization
- `toml` — TOML serialization/deserialization with type-directed deserialization
- `pack` — native binary serialization via netidx Pack format with type-directed deserialization
- `xls` — read xlsx, xls, ods, and xlsb spreadsheets (via calamine)
- `sqlite` — SQLite database access with type-directed query deserialization
- `db` — embedded key-value database (sled) with ACID transactions, typed trees, cursors, and reactive subscriptions
- `list` — immutable singly-linked lists with structural sharing
- `args` — command-line argument parsing with subcommands, options, and flags
- `hbs` — handlebars template rendering with partials and strict mode

## Language and compiler

- Type-directed deserialization — `json::read`, `toml::read`, `pack::read`, `sqlite::query`, and `str::parse` infer the target type from annotations
- Bitwise operations — `bit_and`, `bit_or`, `bit_xor`, `bit_not`, `shl`, `shr` for all integer types
- Binary encode/decode — `core::buffer` module for flexible binary serialization with endianness control and varint/zigzag encoding
- `stdin`, `stdout`, `stderr` — stdio streams via the unified IO framework
- Resolved types for built-ins — `BuiltIn::init` now receives the resolved `FnType`, enabling type-dependent behavior
- Remove `deftype!` macro — types are now defined directly in `.gxi` files
- `str::parse` returns `Result<'b, \`ParseError(string)>` instead of `Result<PrimNoErr, Any>`

## Bug fixes

- Fix type checker bug with HOF builtins not propagating concrete types through deferred checks
- Fix `Type::diff` producing incorrect results for certain type combinations
- Fix callsite bug with type resolution
- Fix second typecheck pass not running deferred checks
- Fix `contains` when testing identical sets
- Fix standalone builds
- Fix watch tests on macOS
- Fix json typecheck not rejecting missing concrete return types
- Fix uuid collision in node IDs

# 0.6.0

- Add checked arithmetic operators (`+?`, `-?`, `*?`, `/?`, `%?`) that return `Result` instead of logging errors on overflow/div-by-zero
- Unchecked operators (`+`, `-`, `*`, `/`, `%`) now log errors and return bottom on failure instead of propagating checked exceptions
- Add `array::init(n, f)` — create an array of n elements where element i is `f(i)`
- Fix `browser` widget type signature (no longer throws `ArithError`)
- Simplify `Error` type — `ArithError` is now `Error<\`ArithError(string)>` instead of `Error<ErrChain<\`ArithError(string)>>`
- Add mandelbrot example (GUI canvas)

# 0.5.1

- Fix graphix-package templates
- Fix gui tests

# 0.5.0

- Fix type checker bug with multiple parameterized type refs in a set
- Add universally quantified type variables to type aliases
- Add graphix-package-gui using iced
- Gate gui behind a feature so it can be disabled in tui only projects
- Changes to graphix-package to allow packages to run a closure on the main thread (Thanks Apple)

# 0.4.0

- Add packages
- Refactor the standard library as multiple packages

# 0.3.3

- Fix the operator precedence of ~

# 0.3.2

- Fix confusing printing of lambdas
- Fix suprious error message when printing lambdas
- Clean up abstract type registration

# 0.3.1

- Add abstract types to interfaces

# 0.3.0

- Implement interfaces (see the book for details)
- Upgrade to ratatui 0.30

# 0.2.2

- fix windows build

# 0.2.1

- support netidx local only resolver with zero configuration
- fix a bug that prevented tracking checked exceptions from call sites
- fix a bug that caused dbg to potentially use the wrong type when printing

# 0.2.0

- Add i8, u8, i16, and u16 to the language
- Initial file and filesystem api in the standard library `fs` module
- Refactor the graphix-shell interface a bit

# 0.1.13

- fix a bunch of type checker and runtime bugs found while writing docs

# 0.1.12

- delay call site function type resolution until after type checking for more
  accurate type inference

# 0.1.11

- add map built-in type, O(log(N)) lookup, insert, remove. Based on a memory
  pooled immutable-chunkmap

- introduce try catch. ? will now send errors to the nearest catch in dynamic
  scope.

- introduce or never operator $, which will return the non error value or never

- a lot of type checker and compiler bugs fixed
