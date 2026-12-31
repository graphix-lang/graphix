# The Graphix Shell

The Graphix shell (`graphix`) is the primary way to interact with Graphix programs. It provides both an interactive REPL for experimentation and a runtime for executing Graphix scripts. This chapter explores the shell's behavior in depth, covering topics like output handling, module resolution, and project structure.

## Running Modes

The shell operates in several distinct modes:

### REPL Mode

When you run `graphix` with no arguments, it starts an interactive Read-Eval-Print Loop:

```bash
graphix
```

In REPL mode:
- Input is read line by line from the user
- Each line is compiled and executed immediately
<!-- XCR claude for claude: [doc-drift/low] The end of this item is wrong: `let j = s.g`,
`s` a struct of functions, does not stay generic. After `let s = {g: |x| x + x}` and
`let j = s.g`, `j` is `fn(x: _) -> _`, and `j(1)`, `j(1.5)` and `app(j)` are all
refused, because `s` settled when its input ended. The check is right: a `let` is
generic only where its value is a lambda or a read of a generic name, and the skill's
generics.md lists `s.g` as one monomorphic instance. Use `let id = |x| x` and `let k =
id` as the example that stays generic (`k(1)` and `app(k)` pass), and say that a
function in a struct field settles with its statement, so the struct's binding needs a
type (`let s: {g: fn(x: i64) -> i64} = ..`). Three more places make the same false
claim: the item "Each REPL statement, a script and a dynamic module's load is checked
alone" in ide/skills/graphix-lang/SKILL.md, design/seq_blocks.md (`let j = s.g` in a
step), and design/traits.md (`let put = s.g` forwards its scheme; it is refused under a
polymorphic method, as book/src/udt/traits.md says). probe:
design/review-2026-12-26/repro/x-repl-field-function-not-generic.sh (x-repl-04) -->
<!-- 2026-12-31 gemini: Updated book/src/shell.md, ide/skills/graphix-lang/SKILL.md,
design/seq_blocks.md, and design/traits.md to use let id = |x| x; let k = id as the
generic alias and note that struct-field functions settle with their statement. -->
- Each statement is checked alone, those of one line one after another,
  so a type a statement leaves undecided is decided when it ends: `_`
  where nothing says otherwise (`let e = []` is `Array<_>`, `let y =
  never()` is `_`). A later statement, on the same line or a later one,
  that would decide it otherwise is refused, naming the binding to
  annotate: after `let mut e = []`, `e <- [1]` asks for `let mut e: Array<i64> =
  []`. A function a later statement writes such a binding from is held to
  its type: after `let mut y = never()`, `let p = |x| { y <- x; x }` takes
  only `_`, so `p(1)` is refused. Lambdas that meet as one type, in an
  array or a select's arms, are one function type whose parameters were
  decided by nothing, so they settle too: after `let fs = [|x| x, |y|
  y]`, `fs[0]$(1)` is refused; write `let fs: Array<fn(x: i64) -> i64> =
  ..`. A generic function bound directly with `let` or copied into an alias
  (`let id = |x| x`, `let k = id`) stays generic: every later statement's
  use copies it, so `k(1)`, `k("s")` and `app(k)` after `let app = |f:
  fn(x: i64) -> i64| f(1)` all pass and decide nothing of `k`. A function
  stored in a struct field settles with its statement, so the struct's
  binding needs a type (`let s: {g: fn(x: i64) -> i64} = ..`). A dynamic
  module's load is checked the same way, after the statements before it
- Completion is available via the Tab key
- The value and type of output expressions are
    - handed to a package's custom display when its type matches (`tui`'s `Tui` renders a TUI, `gui`'s `Array<&Window>` opens GUI windows)
    - printed to stdout otherwise
- `Ctrl+C` gives the prompt back: it leaves the value being shown (or
  abandons the line being typed) and keeps the session, every binding
  included. It stops nothing: while an input waits on a busy runtime it
  only says that `Ctrl+\` would
- `Ctrl+\` (`Ctrl+Break` on Windows) is the interrupt: whether something
  is running or not, it stops the runtime, even one stuck in a cycle that
  never ends, forgets every binding, starts a fresh one and says
  `interrupted: the session was reset`
- the terminal sends both keys to every process it runs in the
  foreground, so a child a program spawned (`sys::process`) that shares
  the terminal receives them too: `Ctrl+C` stops such a child even
  though the shell keeps the session
- `Ctrl+D` exits the shell
- with input piped in (`graphix < lines.gx`), each line replaces the
  output before it once what that output had produced is printed, and at
  end of input the shell exits as soon as the runtime goes idle (at most
  five seconds if it never does), keeping the status of any `sys::exit`
  that ran before idle — pending timers do not keep the shell running
  (run the program as a script when it must wait on timers)

REPL mode is designed for interactive exploration. It does not warn
about a `?` no catch covers unless `-W unhandled` is given; the
checker's other warnings still print.

### Script Mode

When you pass a file path, directory path, or netidx url to `graphix`, it runs in script mode:

```bash
graphix ./myprogram.gx
graphix ./myprogram.gx arg1 arg2  # pass script arguments (read via sys::args())
graphix ./myapp # my app is a directory containing a main.gx
graphix netidx:/path/to/my/program
```

In script mode:
- The entire program source is loaded, compiled, and executed
- The value of the last expression is
    - handed to a package's custom display when its type matches (`tui`'s `Tui` renders a TUI, `gui`'s `Array<&Window>` opens GUI windows)
    - printed to stdout as it updates otherwise
- `Ctrl+C`, or the interrupt `Ctrl+\`, stops the program and exits
  with status 130
- Warnings about unhandled errors are enabled by default

Script mode is for running complete programs. The shell stays running to
handle the reactive graph's ongoing updates.

### Check Mode

Check mode parses and typechecks a program without building or executing it,
and `--expand` builds it (running elaboration, fusion, and build-time attribute
checks) and prints each `seq`'s lowered machine without executing it:

```bash
graphix --check ./myprogram
graphix --expand ./myprogram
```

You can pass the same program sources to check mode as you can to script
mode.

This is useful for:
- Verifying syntax and types without running side effects
- Integrating with editors and build tools
- Quick validation during development

The check is every definition's check and every call site's, the same
check the language server runs. It does not build the program: it
compiles no native code and analyzes no instance, so fusion verification
and instance assertions (`#[native]` fusion, `#[parallel]`,
`#[tail_recursive]`, `#[sync]`, `#[async]` and `#[pure]`) are checked by
a run (`--expand` builds, to show each instance's steps); what a trait
requires of its methods (`#[pure]` or `#[sync]` above a `val`) is checked
of every implementation's body here too; invalid
`#[native]` target placement (such as on a function or bare variable) is
still refused by `--check`, the language server, and `--no-fusion`. Files parse in
parallel, so a large module split into several files checks faster.

An expression attribute such as `#[native]` inside a function body is checked
when a call builds that body. Defining an uncalled function is valid, including
in the REPL; a later or dynamic call checks the attribute for its instance.

## Subcommands

Beyond running scripts and the REPL, `graphix` ships with four subcommands:

- **`graphix package`** — search for, install, remove, create, and build
  standalone packages (see [Packages](./packages/overview.md))
- **`graphix fmt`** — canonical source formatter (`--check`, `--stdout`,
  `--width`, `--indent`; see [Editor Setup](./editor.md#formatting))
- **`graphix lsp`** — built-in Language Server Protocol server (see
  [Editor Setup](./editor.md))
- **`graphix debug`** — attach to a running program offering `--debug` or
  `--debug-wait` (see [Debugging a Running Program](./debugger.md))

```bash
graphix package search http       # search for packages
graphix package add mypackage     # install a package
graphix package remove mypackage  # remove a package
graphix package list              # list installed packages
```

Adding or removing a package rebuilds the `graphix` binary with the new set of
packages compiled in. See [Packages](./packages/overview.md) for full details.

## Understanding Output

One of the most important concepts to understand about the shell is its output behavior. Not all expressions produce output, and expressions that do produce output can update multiple times.

### Output vs Non-Output Expressions

The shell only prints values from expressions that are considered "output expressions." The following expression types are **not** considered output and will not print anything:

- **Bindings**: `let x = 42` defines a variable but doesn't output
- **Lambdas**: `|x| x + 1` defines a function but doesn't output
- **Use statements**: `use sys::time` imports a module but doesn't output
- **Connect operations**: `x <- y` schedules updates but doesn't output
- **Module declarations**: `mod m` loads a module but doesn't output
- **Type definitions**: `type Point = {x: f64, y: f64}` defines a type but doesn't output
- **Catch handlers**: `catch(e) expr` installs an error handler but doesn't output
- **Trait declarations**: `trait Show { ... }` declares a trait but doesn't output
- **Impl blocks**: `impl Show for T { ... }` registers an implementation but doesn't output

Everything else **is** considered an output expression:
- Values: `42`, `"hello"`, `true`
- Arithmetic: `2 + 2`
- Function calls: `sys::time::now(null)`
- Variable references: `x`
- Struct/variant/tuple construction: `{x: 10, y: 20}`
- Blocks with output expressions as their last value

This is why you can type `let x = 42` in the REPL and not see any output - it's a binding, not an output expression.

### Why Programs Keep Running

Graphix programs are reactive dataflow graphs. When you run an expression that produces output, that output can update over time as upstream values change. The shell keeps the program running to display these updates.

For example:

```graphix
let mut count = 0;
let timer = sys::time::timer(duration:1.s, true);
count <- timer ~ (count + 1);
count
```

The last line `count` is an output expression. Its value changes every second as the timer fires. The shell stays running, printing each new value.

To stop watching the output and return to the REPL prompt, press `Ctrl+C`. The program keeps its bindings: `count` goes on counting, and the next line can read it. To stop the program itself, press `Ctrl+\`: the runtime is replaced by a fresh one, so the bindings made before it are gone. In script mode, `Ctrl+C` exits the entire program.

### Non-Terminating Expressions

Most useful Graphix programs don't terminate naturally because they're reactive systems responding to events. The program runs until you explicitly stop it: `Ctrl+C` in script mode, `Ctrl+\` in the REPL.

However, some expressions produce a single value and effectively "complete":

```graphix
〉2 + 2
-: i64
4
```

Even though this printed its value immediately, the shell is still waiting for potential updates. Since `2 + 2` can never update, nothing more will happen, but you still need `Ctrl+C` to return to the prompt, which keeps the session as above.

### Script Output Behavior

When you run in script mode only the **last top-level expression** produces output. Consider this file:

```graphix
let x = 10;
let y = 20;
x + y;
print("Hello");
x * y
```

This file has multiple top-level expressions. The first two are
bindings (no output). The third (`x + y`) is an output expression but
not the last. The fourth calls `print` which has side effects and
returns `null`. The fifth and final expression (`x * y`) is the
output expression that the shell will print.

When you run this file:
- `print("Hello")` will print "Hello" as a side effect
- The shell will print the value of `x * y` (200) as the program output

### Special Output: TUIs and GUIs

Any package may claim a type for a custom display
(`Package::maybe_init_custom`). In the standard library, two packages do:

- **`tui`**: an output expression of type `Tui` switches the shell into
  TUI mode and renders the widget in the terminal (see
  [TUI Overview](./ui/tui/overview.md)).
- **`gui`**: an output expression of type `Array<&Window>` opens native
  GUI windows (see [GUI Overview](./ui/gui/overview.md)).

Anything else prints to stdout. For example, in the REPL:

```graphix
〉let mut count = 0
〉count <- sys::time::timer(duration:1.s, true) ~ count + 1
〉tui::text::text(&"count is [count]")
```

won't print the expression returned by `tui::text::text(&"count is [count]")` to stdout, it will build a tui,

![TUI Output](ui/tui/media/tui_output_example.gif)

When you type `Ctrl+C` the shell will exit TUI mode and return to the
normal shell mode, with the session kept; `Ctrl+\` returns to it in a
fresh session. You can use this behavior to experiment with TUI widgets
interactively.

## Module Resolution

A crucial feature of the shell is its automatic module path configuration. Understanding how this works is essential for organizing larger projects.

### Running a Local File

When you run a local file, the **parent directory of that file** is automatically added to the module search path:

```bash
graphix /home/user/myproject/src/main.gx
```

This automatically adds `/home/user/myproject/src` to the module path. Any `.gx` files in that directory can be loaded as modules.

For example, if you have:
```text
/home/user/myproject/src/
  main.gx
  utils.gx
  math.gx
```

Then `main.gx` can use:
```graphix,fragment
mod utils;
mod math;

utils::helper()
```

The shell will find `utils.gx` and `math.gx` because they're in the same directory.

### Running a Local Directory

When you run a local directory, the shell looks for `main.gx` in that directory and executes it. The directory is also added to the module search path.

For example, with this structure:
```text
/home/user/myproject/src/
  main.gx
  utils.gx
  math.gx
```

You can run:
```bash
graphix /home/user/myproject/src
```

This executes `main.gx` and adds `/home/user/myproject/src` to the module search path, so `main.gx` can load `utils` and `math` modules.

This is useful for organizing projects where you want both a runnable program (`main.gx`) and a library interface (`mod.gx`) for the same set of modules.

### Running from Netidx

A program run from netidx finds its modules beside it, as a file's do
on disk: the directory of its netidx path is the module search path.

If you run:
```bash
graphix netidx:/my/graphix/modules/myprogram
```

The shell subscribes to `/my/graphix/modules/myprogram`, loads and
executes it, and resolves its modules under `/my/graphix/modules`. So
if `myprogram` contains `mod utils`, the shell looks for
`/my/graphix/modules/utils.gx`, then `/my/graphix/modules/utils/mod.gx`,
each with its interface beside it (`utils.gxi`, `utils/mod.gxi`).

A netidx module is code from whoever may publish at that path. Anyone
with publish permission there supplies the code your program runs. Use
authenticated netidx, and restrict publish permissions to the hosts and
users who should supply this code. If your local modules must win over
published ones, list the file entries before the netidx entries in the
module path.

### Module Search Path Priority

The complete module search path, in order of priority:

1. **File parent directory** (if running a local file)
2. **Netidx parent path** (if running from netidx)
3. **GRAPHIX_MODPATH** entries (from the environment variable)
4. **Platform-specific init directory**:
   - Linux: `~/.local/share/graphix`
   - Windows: `%LOCALAPPDATA%\graphix`
   - macOS: `~/Library/Application Support/graphix`

The shell searches these paths in order, returning the first match found.

### The GRAPHIX_MODPATH Environment Variable

You can extend the module search path by setting `GRAPHIX_MODPATH`:

```bash
export GRAPHIX_MODPATH=netidx:/shared/modules,file:/home/user/graphix-lib
graphix myprogram.gx
```

The syntax is a comma-separated list of entries:
- `file:` entries, and entries with no scheme (a scheme is two or more
  ASCII letters followed by `:`, so Windows drive letters like `C:` are
  not schemes), are filesystem paths; prefix with `file:` to write a
  path whose first component looks like a scheme (e.g. `file:lib:mods`)
  or to make drive letters explicit (`file:C:\graphix\lib`)
- `netidx:` entries are netidx paths (available when netidx is
  enabled)
- Other schemes can be registered by embedders; an entry whose scheme no
  resolver reads is skipped with a warning
- Escape literal commas in paths with `\`
- An entry a resolver refuses stops the shell at startup, naming it

Example:
```bash
GRAPHIX_MODPATH=netidx:/foo,file:/home/user/lib,file:/path/with\,comma
```

This adds:
- `netidx:/foo`
- `/home/user/lib`
- `/path/with,comma`

## Structuring Larger Projects

Understanding module resolution makes it straightforward to structure larger projects.

### Single-Directory Projects

For small to medium projects, keep all `.gx` files in a single directory:

```text
myproject/
  main.gx
  ui.gx
  logic.gx
  utils.gx
```

Run with:
```bash
graphix myproject/main.gx
```

The module resolution will automatically find the other `.gx` files in `myproject/`.

### Hierarchical Projects

For larger projects, use directory hierarchies:

```text
myproject/
  main.gx
  ui/
    mod.gx
    widgets.gx
    layout.gx
  logic/
    mod.gx
    handlers.gx
    state.gx
```

In this structure:
- `ui/mod.gx` defines the `ui` module (loads submodules)
- `ui/widgets.gx` defines the `ui::widgets` module
- `logic/mod.gx` defines the `logic` module
- `logic/handlers.gx` defines the `logic::handlers` module

From `main.gx`:
```graphix,fragment
mod ui;
mod logic;

ui::widgets::button("Click me")
```

The shell will:
1. Find `ui/mod.gx` for the `ui` module
2. Find `ui/widgets.gx` when `ui/mod.gx` does `mod widgets`
3. Similarly for the `logic` hierarchy

### Shared Libraries

To share code across multiple projects, use the init directory or `GRAPHIX_MODPATH`:

**Option 1: Init Directory**

Place shared modules in your platform's init directory (e.g., `~/.local/share/graphix` on Linux):

```text
~/.local/share/graphix/
  common.gx
  mylib.gx
```

Any Graphix program can then use:
```graphix,fragment
mod common;
mod mylib;
```

**Option 2: GRAPHIX_MODPATH**

Keep shared libraries elsewhere and point to them:

```bash
export GRAPHIX_MODPATH=/opt/graphix-libs
graphix myproject/main.gx
```

**Option 3: Netidx**

Publish shared modules to netidx for organization-wide sharing:

```bash
# Publish the library, for as long as this runs
cat > publish_mylib.gx <<'EOF'
sys::net::publish("/shared/graphix/mylib.gx", sys::fs::read_all("mylib.gx")$)$
EOF
graphix publish_mylib.gx

# Use it from any program: `mod mylib` loads /shared/graphix/mylib.gx
GRAPHIX_MODPATH=netidx:/shared/graphix graphix myprogram.gx
```

### The Init Module

In REPL mode only, the shell automatically tries to load a module named `init`. If found, it's loaded before the REPL starts. If not found, the shell continues silently.

Create an `init.gx` file in your init directory to define commonly
used utilities.

Example `~/.local/share/graphix/init.gx`:
```graphix
let debug = |x| { println("DEBUG: [x]"); x };
let twice = |f: fn(x: 'a) -> 'a, x: 'a| f(f(x));
```

The shell loads this as the module `init`, so in any REPL session the
utilities are available as `init::debug`, `init::twice`, etc. — or
bare after a `use init::*`.

## Command-Line Options

The `graphix` command supports several options for controlling its behavior.

### Netidx Configuration

```bash
# Use a specific netidx config file
graphix --config /path/to/netidx.toml myprogram

# Specify the netidx authentication mechanism and credentials
graphix --auth krb5 --upn user@REALM --spn svc/host netidx:/apps/myprogram
graphix --auth tls --identity my-cert netidx:/apps/myprogram

# Opt in to the shared local resolver when no netidx config exists
graphix --local-resolver ./myapp

# Disable netidx entirely (internal-only mode)
graphix --no-netidx ./myapp
```

When no netidx config file exists (and neither `--config` nor
`--local-resolver` is passed), `graphix` defaults to internal-only mode
(the same as `--no-netidx`): `sys::net` works only within the same
process, and `netidx:` scripts fail with an error pointing to
`--config` or `--local-resolver`. Pass `--local-resolver` to opt in to
the shared local resolver explicitly (conflicts with `--config` and
`--no-netidx`), or `--no-netidx` to force internal-only mode even when
a default netidx config exists.

### Publisher Configuration

```bash
# Set the publisher bind address
graphix --bind 127.0.0.1:5000 ./myprogram.gx

# Set a timeout for slow subscribers in seconds (defaults to 30)
graphix --publish-timeout 30 myprogram
```

### Module Resolution

```bash
# Mount a pure-Graphix package directory as a package root, or override a
# compiled-in package's Graphix source from disk (repeatable)
graphix --package mylib=./mylib ./myprogram.gx
graphix --package ./graphix-package-tui ./myprogram.gx

# Set timeout for resolving netidx modules (seconds)
graphix --resolve-timeout 10 netidx:/apps/myprogram

# Skip loading the init module in REPL mode
graphix --no-init
```

### Compiler Warnings

Control which warnings are enabled with the `-W` flag:

```bash
# Warn about unhandled error operators (?) - default in script mode
graphix -W unhandled ./myprogram

# Disable warning about unhandled errors
graphix -W no-unhandled myapp.gx

# Make all warnings into errors
graphix -W error ./myapp
```

Multiple warning flags can be combined:
```bash
graphix -W unhandled -W error myprogram
```

If you specify both a flag and its negation (e.g., `unhandled` and `no-unhandled`), the `no-` variant always wins.

### Startup Cache

The shell caches compiled work so a later start is fast. After compiling
it writes an image of the session (the packages compiled in, and for a
script the program itself, fusion's native code included) under
`$XDG_CACHE_HOME/graphix/registration/<build-id>/`, and a later start of
the same executable restores it instead of compiling. An entry records
every source file the compile read, and the compile flags,
`GRAPHIX_MODPATH`, and `--package` mounts are part of its key: a changed
file, flag, package mount, or search path is a miss, and the program
compiles again. A compiled-package override skips the shared registration
entry so plain runs are unaffected. A new build of `graphix` gets entries
of its own.

```bash
# neither read nor write the cache
graphix --no-cache ./myprogram.gx

# compile, write the cache and exit (prepare a deployment's first start)
graphix --warm ./myprogram.gx
```

On Unix, the cache's own directories and entries must belong to the
effective user and must not be writable by group or others. Your cache
base (`$XDG_CACHE_HOME`, or `~/.cache`) must belong to you and must not be
writable by others; it may be writable by your group, as a user private
group's umask leaves it. It may be a symlink if you own every link and
its target directory meets those requirements. The shell refuses symlinks for its managed subdirectories
and image files. It creates new directories with mode 0700 and entries
with mode 0600. An untrusted cache is a miss and the program compiles
normally; the first refusal prints one line on stderr saying why, and
`--warm` fails if it cannot write a trusted entry.

A `netidx:` script keeps no program entry, since nothing tells the cache
its source changed: the program compiles at every start, and `--warm`
refuses it.

A cached program records the compile-time warnings its build printed,
and a warm start replays them, so a restored program prints the same
warnings as a cold start without needing `--no-cache`.
`--fusion-stats` never starts from the cache's program entry, so it
always prints its profile.

### Checking, Debugging, and Native Code

```bash
# parse and typecheck only (no elaboration, fusion, or execution)
graphix --check ./myprogram.gx

# build, verify #[native] / #[parallel] / def attributes, and print lowered seq machines
graphix --expand ./myprogram.gx

# offer the live debugger socket (`graphix debug` attaches); --debug-wait holds before cycle 0
graphix --debug ./myprogram.gx
graphix --debug=/tmp/myprog.sock --debug-wait ./myprogram.gx

# run every expression in the interpreter (no native code)
graphix --no-fusion ./myprogram.gx

# print the fusion profile (regions attempted and fused, and why
# the rest were not) to stderr after compiling
graphix --fusion-stats ./myprogram.gx
```

### What a program reports

A running program says on stderr when one of its operators fails (a
division by zero) and when a `$` drops an error, naming the place and
the failure. Both engines report the same thing. A report that recurs is
printed once.

```text
ignored error in file ./myprogram.gx at line: 14, column: 20 `ArrayIndexError("array index out of bounds")
arith error in file ./myprogram.gx at line: 10, column: 32 "attempt to divide by zero"
```

When a program does nothing, look here first: a value that never
arrives is very often an error a `$` dropped. Where nothing failed, ask
the running program: see [Debugging a Running Program](./debugger.md).

### Logging

The `RUST_LOG` environment variable says what else to log, and it goes
to stderr:

```bash
RUST_LOG=info graphix ./myprogram
```

A program that draws on the terminal should send its log to a file
instead, with `--log-dir`. Its failures still reach stderr; the dropped
errors are in the file:

```bash
RUST_LOG=debug graphix --log-dir /tmp/graphix-logs ./myprogram
```

To silence the dropped errors, name their target:
`RUST_LOG=off,graphix::dropped=off`.

## Summary

The Graphix shell is designed around the reactive nature of Graphix programs:

- **Output expressions** produce values that can update over time
- **Programs keep running** to display ongoing updates
- **Ctrl+C** gives the prompt back (REPL) or exits (file mode); **`Ctrl+\`**
  resets the session (REPL)
- **Module resolution** is automatic based on where you run from
- **Project structure** can be flat or hierarchical
- **Shared code** can live in the init directory, GRAPHIX_MODPATH, or netidx

Understanding these concepts will help you work efficiently with Graphix, whether you're experimenting in the REPL or building large applications.
