# CLAUDE.md

Guidance for every coding agent in this repository. `AGENTS.md` is a symlink
to this file: edit this one, and never write to `AGENTS.md`.

It is loaded into every session, so it holds only what someone working
anywhere in the tree would otherwise get wrong. The detail of a rule goes in
its design doc. Keep this file under 12 KB, with no dates, commit hashes,
campaign names or bug stories. Where it disagrees with the tree, the tree
wins: fix this file in the same change.

**Before you change a subsystem, find its doc in `design/README.md` and read
it.** Each doc is the design as built, and names the tests that pin it. A doc
named below without a path is in `design/`.

## What is Graphix?

A reactive dataflow language for UIs and netidx network programs. A program
compiles to a directed graph whose nodes are operations and whose edges are
data flow; when a value changes, what depends on it updates. Lexically
scoped, expression-oriented, statically typed with inference and structural
types.

**It is not in any model's training set.** Before you read or write a
`.gx`/`.gxi` file, or Graphix inside a Rust test, load the `graphix-lang`
skill (`ide/skills/graphix-lang/SKILL.md`). The book (`book/src/`) is the
long form.

## Where things are

- `graphix-types`: the static half: parser, AST, printer and formatter
  (`src/expr/`), types and their checker (`src/typ/`), the environment. It
  depends on nothing of the compiler.
- `graphix-compiler`: `Expr` → node graph (`src/node/`), analysis, fusion and
  the JIT (`src/fusion/`), and the runtime and debugger service (`src/rt/`).
  The entry point is `compile()` in `src/input.rs`.
- `graphix-shell`: the REPL and CLI; its binary is `graphix`. `graphix-lsp`:
  the language server. `graphix-package`, `graphix-derive`,
  `graphix-ast-pack`: packages, their macros and their build step.
- `graphix-fuzz`: the differential fuzzer. `graphix-bounds-spike`: the
  checker's prototype, not the checker.
- `stdlib/`: a crate per package, Rust in `src/`, Graphix in `src/graphix/`.
  `stdlib/graphix-tests` holds the language and stdlib fixtures.
- `book/`: the book; `book/src/examples/` (symlinked as `examples/`) holds
  every example. `docs/` is build output: edit `book/`, then run
  `mdbook build -d ../docs/book` there. `ide/`: editors, the tree-sitter
  grammar and the skill.
- `../netidx/` is expected as a sibling checkout. The compiler and runtime
  use only its value layer (`netidx-core`, `netidx-value`).

## Building and testing

Builds go to `~/tmp/target` (configured centrally; never build elsewhere).

```bash
cargo xtest                                 # THE gate: every test binary side by side
cargo xtest --features slow-tests           # the release gate
cargo test -p graphix-tests                 # one crate, while iterating
cargo build --profile quick -p graphix-shell   # near-release speed, a third of the build
cargo fmt --all                             # before every commit
cargo run --bin graphix -- file.gx          # run a program
cargo run --bin graphix -- --check file.gx  # parse and typecheck only
cargo run --bin graphix -- --expand file.gx # build too: #[native] and other build-only refusals
```

- **Tests exist to find bugs, not to pass.** Find out why one failed; never
  work around it. Discuss an unrelated failure with Eric before fixing it. A
  hung test is a result.
- Tests run in parallel, under the whole suite's load. One that fails there
  is fixed so that each event follows from the one before it, never
  serialized or given a longer wait.
- `run!` runs a fixture in four modes and nothing compares them, so a
  predicate pins the exact value and a refusal names its message. How to
  write a test and where it goes: `design/testing.md`.
- The fuzzer's `findings/` corpus is the regression gate. A fixed finding
  becomes a pin there; then run `fusecheck --bless` and `regress --bless`
  (rebuild first: the corpus is embedded) and review the diff like code. A
  changed checker rule updates its must-reject family in the same commit
  (`design/graphix_fuzz.md`, `design/must_reject.md`).
- Gates are not the fuzzer: a semantics change is not landed until it has
  soaked.
- For a fusion bug, write a test that triggers it before reasoning about it.

## What the language guarantees

- **The node-walk (`node/*.rs`) is the canonical evaluator**; fusion compiles
  pure sync subtrees to native code. A fusion bug may lose fusion, never give
  a wrong answer. When the two disagree, judge both against the intended
  semantics (`strict_fusion.md`, `distributed_jit.md`). The one stated
  exception is `audio::effect::custom`, whose callback runs directly on the
  real-time audio thread (where the node-walk cannot run) and therefore
  requires the JIT, returning `` `AudioError `` under `--no-fusion` or when no
  JIT is available.
- Forked evaluation, walk pruning, a warm image start and an attached
  debugger never change what a program computes (`parallel_eval.md`,
  `walk_pruning.md`, `program_image.md`, `debugger.md`).
- **A node fires if and only if an input it consumes fires.** Nothing
  compares a stored previous value to decide (`organic_firing.md`).
- **Bottom is delivered every cycle, not skipped**: `update` always returns a
  `TagValue`. A bottom scrutinee gives a bottom select, with no memory of the
  last arm; `hold` is the tool for that (`dense_delivery.md`,
  `representable_bottom.md`).
- **Entering a body (a select arm, a slot, a call) is not an event, and
  neither is waking one.** Sleep is a pause and a wake a resume: state
  survives, nothing fires, nothing missed is delivered
  (`bind_driven_bodies.md`, `sleep_and_wake.md`).
- Writes land next cycle, one a variable a cycle, in order. No node runs
  twice in a cycle.
- Every call is an activation with state of its own, and recursion has no
  depth limit (`activation_state.md`, `recursive_activations.md`).

## Typing

The long form is `design/tvar_constraints.md`.

- The check is one solver (`typ/bounds/`). No rule may accept or refuse by
  the order arguments, positions or union members are met in.
- **A build that refuses what `--check` accepted is a type-system bug**
  (`GRAPHIX_ELAB_AUDIT=1` reports it).
- Only a `let mut` binding may be written with `<-` or borrowed with `&mut`.
  It is never generalized and never resolved statically as a callee.
- A written type variable has exactly the bound written for it, `Any` if
  none. Only an untyped parameter's bound is inferred.
- **Sound by construction:** close a hole with a local rule that refuses and
  names the annotation that makes the program pass (pin both), never with a
  late check that chases shapes. First count what it refuses in this repo and
  `../netidx`: if the stdlib, the book's examples or netidx-admin would need a
  new annotation, ask Eric.
- The check must stay instant: measure the GUI suite after a typing change.

## What bites in the code

- A new `ExprKind` child is added in `Expr::for_each_child` and
  `map_children`, and nowhere else.
- Nesting depth is the attacker's to choose, and a stack overflow aborts. Wrap
  every recursion a program drives in `stack::ensure_sufficient`, and add a
  case to `graphix-shell/tests/deep_nesting.rs`.
- Compiling never reaches the runtime. Compile, the checks, fusion and
  `BuiltIn::init` take a `CompileCtx` and defer what they would ask of it
  (`record_ref`, `discard`; `architecture.md`).
- A node publishes through `ExecCtx::publish`/`try_publish`, never by
  inserting into `event.variables`: a direct insert marks no reader.
- A node that calls a function in a later cycle builds the call under the
  `Scope` it was given, never `Scope::root()`, or its errors miss their
  `catch`.
- Every node kind, `Apply` and builtin needs an image codec. One without
  makes every start of the programs that use it a cold one.
- A builtin's signature is written once, in its package's `.gxi`, and is
  trusted. Its Rust reads arguments by name (`crate::sig`), never by a literal
  index. A wrong `EFFECT` of `Stateless` is a semantics bug (`builtins.md`).
- A resolved type may hold a `Type::Ref` or its expansion: handle both. Print
  type variables with `PrintFlag::DerefTVars`. Never overwrite a filled
  `TypeRef` cell.
- Printed types and expressions reach program-visible values, so printing is
  canonical. Only the formatter sets `PrintFlag::AsWritten`.
- Only `rep.rs` and `list.rs` know how tuples, structs, variants and lists are
  laid out. Read a trait and its impls through `Env::trait_def`, `impls_of`
  and `find_impl`.
- Give an error its place with `.at(&spec)`, `wrap!` or `bailat!`, and a
  remedy with `Told::over`; the editor shows no other context
  (`language_server.md`).
- A running program's failures are logged under `FAILURE_TARGET`, never
  printed. A hot operator logs and bottoms; a rare stdlib function returns a
  catchable `Error`.
- A new compiler walk must name what is lost without it. Predictable fusion is
  a core value: push on a de-fuse corner case, don't accept it.

## Debugging

```bash
graphix --debug prog.gx &         # run it, offering the debugger
graphix debug -c 'why x'          # why x has no value; also print, watch, break, step
```

Pass `--no-cache` on every diagnostic run: a warm start compiles nothing, so
dumps come out empty. Scope compiler traces with `with_trace` and `tdbg!`,
since the stdlib typechecks on every compile. Every debug variable is in
`design/debugging.md`; the usual ones are `GRAPHIX_DBG_BIND=1`,
`GRAPHIX_DUMP_CLIF=1` and `GRAPHIX_PRUNE=audit`.

## Conventions

- Review comments live in the code as `CR <name> for <name>: [tag/sev] text
  (id)`. Never edit a live one's text; load the `cr-discipline` skill
  (`~/.claude/skills/cr-discipline/SKILL.md`) before touching one. A full
  review uses the kit in `review/`.
- Examples and the skill's and book's `graphix` fences are tested in the gate
  (`book/src/examples/README.md`). Rebuild the book when the docs or examples
  change.
- A bug in a dependency goes in `UPSTREAM.md`, not a CR. Work around it only
  when it breaks Graphix itself, and say so there.
- **netidx-admin** (`../netidx`, `graphix-package-netidx-admin`; its design is
  `../netidx/design/graphix-admin.md`) is the first external package, and
  exists to find Graphix's problems. No workarounds there: log an awkward
  idiom, slow compile or bad diagnostic in
  `../netidx/design/graphix-admin-findings.md` and fix it here. Run its tests
  after a change to typing, firing, `seq` or `select`:
  `cd ../netidx && cargo test -p graphix-package-netidx-admin`.
