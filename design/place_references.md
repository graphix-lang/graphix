# Place references: `&a[i]`, `&s.f`, `&t.0`, `&m{k}`

Status: built 2026-09-02
Pins: `stdlib/graphix-tests/src/lang/byref.rs` (`place_read_write`,
`place_move_siblings_bad`, `place_through_param`, `place_payload`,
`place_root_bottom_mirror`).

## The rule

A reference whose expression is an accessor chain — array index, tuple
index, struct field, map key, nested — over a variable (or a
dereference) is a **place**: the root binding plus a path. It types as
a reference to the ELEMENT (`&a[i]` is `&T` for `a: Array<T>`: the
access's own `[T, Error<ArrayIndexError>]` minus the error, the way `$`
types). `*r` reads the root through the path. `*r <- v` PATCHES the
root: the value is rebuilt along the path and delivered to the root. A
dynamic key (`&vals[focus]`) makes a moving reference: it points at
whatever the key names when it fires, reads and writes there, and
re-fires its readers when the key moves, never at a write of its root
that leaves it where it was. A bare dereference is a place with an empty
path: `&mut *r` names what `r` names, so a write through it lands there.

A reference lives as long as any copy of it does. The `&` that mints it
shares one keep (`reference::Keep`) among every value it publishes; the
keep pins the binding the reference names (`reference::Lives`), so a
deleted `&` (a slot shrunk away) leaves a reference held elsewhere
reading and writing its place, and a binding deleted while a reference
names it keeps its value. When the last copy drops, the cell's chain
link, place and value, and an orphaned binding's value, are released at
the next cycle's start (`ExecCtx::release_references`). A reference
decoded from an image keeps nothing: the `&` publishes a new one at its
first update.

Function values use the same binding lifetime accounting through
`reference::Captures`. A definition's check records the names its body,
nested literals and labeled defaults capture, and each emitted definition
resolves those names in its own lexical snapshot and pins their ids. A deleted
binding loses its current lexical name but keeps its type record and stored
value while pinned, so a later call can compile against it. Capturing does not
keep the initializer running. Pins:
`lang::functions::closure_outlives_collection_slot`,
`closure_outlives_collection_slot_transitively`,
`closure_outlives_collection_slot_default`, and
`reference::test::captures_release_orphans_after_the_last_owner`.

A binding deleted while pinned is an orphan, and its own value may hold
what pins it: a value holding a reference to itself (`x <- {me: &x, ..}`),
or a `let rec` function, which captures its own binding. Such a cycle never
drops by itself, so the orphans are collected (`Lives::collect`, called by
`release_references` before the releases). The collection walks every
orphan's stored value, and the cells its references own, through the
shared allocations netidx-value reports (`Value::edges`,
`trace::Edge::children`: an array's inner arc and base, an error's arc,
each of a map's nodes, an abstract), reading a reference's keep, a nominal abstract's
payload and a function value's captures itself. An allocation whose owners
the walk did not all find (its strong count exceeds the edges to it) is
held from outside, and so is an orphan with a pin the walk did not find;
everything such a holder reaches lives, and the other orphans are
released, with the cells of the references collected: a cell mirrors its
place, so its value holds the reference too. A binding may hold others
with no value between them (`Lives::hold`: the dispatcher of a deleted
trait declaration holds the trait's defaults and its impls' methods,
`design/module_system.md`, "A function keeps the trait it dispatches
through"): what an orphan holds is pinned by that orphan in the walk, and
is released when it is. What the walk
cannot read keeps what it holds, so a collection only ever releases too
little. It runs when an orphan was made or lost a pin since the last one;
one that kept an orphan with nothing changed waits 1, 2, 4.. up to 1024
cycles before it looks again. Pins: `lang::orphans`.

Failures are runtime facts, as for indexing: a read of a place that
does not exist bottoms (warned). A write to a key a map lacks inserts
it, as `map::insert` would; any other write into a place that does not
exist (an index past the end, a path below a missing key) is dropped
and logged as a failure (`FAILURE_TARGET`), the root untouched. A write
made before the reference has ever resolved to an address — whether the
reference expression is absent or initially delivers bottom (across
`let`, formal parameters, `select .. never()`, or `k$` over initial
`null`) — waits for the reference and lands when its first target fires;
`ConnectDeref::sleep` drops any pending pre-arrival write so a wake
never writes. Once the reference has resolved to an address, a write
while its address is bottom (a moving reference whose key is bottom, a
place through a dereference of a bottom reference) does not happen and
is not logged, as no operation with a bottom input does: when the
address returns, nothing written meanwhile lands there. Arrays are immutable values, so a write
is a copy along the path — O(n) for an array, fine for a form, not for
a hot loop.

### Why

`&x` names a binding's value channel: it mints a cell, the byref chain
maps the cell to `x`, `*r` reads and `*r <- v` writes `x`. `&e` for any
other expression made a DERIVED channel — readable, but a write into it
went nowhere. So a reference into a value was unwritable, and no widget
API written over `&State` could reach a state held in a collection: the
admin TUI's form over nine editors could not use
`line_edit::handle(&st, e)` and grew a pure `step` and an
array-rebuilding twin, an API shaped by the hole. Eric: "not having
this changed the way you wrote an API in tui; that qualifies as a now
change."

## `&T` and `&mut T`

A reference is read-only (`&e`, typed `&T`) or writable (`&mut e`, typed
`&mut T`); `Type::ByRef(Mutability, T)`, one runtime representation (a
cell id). `*r <- v` requires every reference `r` may hold to be `&mut`,
and `v` to fit each one's referent (`ConnectDeref::typecheck0_with`).

- `&T ⊇ &U` and `&T ⊇ &mut U` iff `T ⊇ U` (a read-only reference is
  covariant); `&mut T ⊇ &mut U` iff `T = U`; `&mut T ⊉ &U`.
- A union merges two `&` into one over the union of their referents;
  two `&mut` merge only when equal.
- `&mut x` and a `&mut` place over a binding are pinned to the binding's
  type. A `&mut` place rooted at `*r` (a bare `&mut *r` among them)
  requires `r: &mut` and is pinned to `r`'s referent: what `*r` reads is
  written back whole (`ByRef::typecheck0_with`; pins
  `lang::byref::writable_index_place_through_a_dereference_is_held_to_the_referent`
  and its neighbours). A parameter with no annotation that is read and
  written through is each call's reference. `&mut e` over
  any other expression mints a fresh cell only the reference reaches:
  its type is a variable with the lower bound `⊇ typeof(e)`, decided
  by the uses (`&mut null` into `&mut [i64, null]`), in a definition's
  body as at the top, and `typeof(e)` where nothing decides it.
- An optional writable argument is `[&mut T, null]` (queuefn's
  `#count`): `&mut [T, null]` would refuse `&mut x` for `x: T`.

### Why

Covariance with writes let `&a` (`a: i64`) be typed `&[i64, string]`
and `*r <- "s"` store a string in `a`; the JIT then panicked on the
slot type. Plain invariance refused the
optional props every widget takes (`&x` into `&[T, null]`). Most
references are only read, so the split keeps those covariant, makes
the writable ones exact, and shows the grant at the call site. Eric:
"a &T and &mut T is perfect, most of our ref usage is not for writing
anyway, and it gives an enhanced guarantee to the programmer."

## Equality and order

A reference's value is the cell its `&` minted, so two references to
one binding (`&x` written twice, or `&x` and a parameter holding
another `&x`) have different values. `==` and `!=` compare what they
name: `bind::ref_target` resolves a cell to its registered place (root
and path), else the binding at the end of its byref chain, else the
cell itself (`&mut` over a value is its own place). A comparison whose
operand type holds a reference (`Type::compares_refs`) rewrites each
reference in both values to `[root, step..]` (`ExecCtx::ref_targets` /
`ExecCtx::ref_targets_collecting` over `Type::map_refs`, by the
type, through unions by runtime test) and compares the results; it is
decided at the node's first update and never fuses. `Eq` and `Ne`
subscribe to the moving place reference cells collected from their
operands (`Equality::Targets`), so equality updates whenever a dynamic
index or place moves — including for held copies and composite values
holding references, matching `*r`. A moving reference
compares by where it points now. Paths are compared as written, so
`&a[-1]` and `&a[1]` of a two-element array differ.

References have no order: cells are numbered in whatever order
compiling made them. The orderings, sorts, `min`/`max`, `dedup` and
map keys take the `Ordered` bound, which refuses a reference
(`design/tvar_constraints.md`). `uniq` compares as `==` does
(`ExecCtx::ref_targets`, which `==` uses too).

## Two writes to one root in one cycle

Each write is queued as a **patch** — path and value — and resolved
against the root's value AS IT STANDS WHEN THE PATCH IS DELIVERED, in
the runtime's delivery (`GX::deliver`). The same-variable-
same-cycle rule already defers the second delivery to the next cycle;
resolving late means it lands on the first patch's result, never on the
stale whole both writers read. `RtView::patch_var` / `GXRt::patch_var`
beside `RtView::set_var` / `GXRt::set_var`; `VarUpdate::{Set, Patch}` in
the queue.

## Mechanics

- `node::place`: `Step::{Index, Field, Key}`, `Path`, `read_path`,
  `write_path` (a struct is its sorted `[name, value]` pairs; a map
  insert is the immutable map's; `Index(0)` is also an error's or an
  abstract value's payload, which `&e.0` reaches where `e.0` types).
<!-- XCR claude for claude: [doc-drift/low] This bullet places `ByRef` in `node/bind.rs`.
It is declared in `graphix-compiler/src/node/place.rs` (`pub struct ByRef`), beside
`Place::of`. The `Rt::set_ref_path` and `Rt::ref_path` this section cites belong to the
removed `Rt` trait (runtime-07). Fix the path. (semantics-10) -->
<!-- 2026-12-17 gemini: Updated ByRef location in design/place_references.md. -->

- `ByRef` (`node/place.rs`, `Place::of`): detects the chain at compile,
  compiles the root and the dynamic keys beside the whole access — the
  cell still mirrors the element, so embedders keep reading it —
  registers the cell's place with the runtime (`RtView::set_ref_path`,
  re-registered when a key moves) and re-fires when it moves. Plain
  references are unchanged: same cell, same chain.

A reference's value is its own runtime form, an abstract holding its
cell (`graphix_types::reference`): no number passes a reference's test
and no reference a number's, so a select over `Any` cannot read a
cell's id or forge a reference. The cell relocates through `BindId`'s
`Pack` in an image, and a reference prints as `&ref`. References to
different types still share that form, so a reference test where the
scrutinee admits `Any` is refused (`Type::ref_over_any`). Pin:
`lang::byref::any_holds_no_reference_number`.
- `Deref`: a cell with a registered place (`RtView::ref_path`) reads the
  root through the path, with interest on the root.
- `ConnectDeref`: a cell with a place patches the root.
- References still de-fuse.

Not built: a place rooted at an expression that is neither a variable
nor a dereference (`&f(x)[0]` stays a derived channel); slices as
places; a patch that grows an array.

## The rules in brief

- **References** (`design/place_references.md`): `&e` is read-only
  (`&T`, covariant); `&mut e` is writable (`&mut T`, invariant) and
  `*r <- v` requires it of every reference `r` may hold. A read through a
  union of references has the union of their referent types; a write must
  fit every referent. Reads and writes expand typedefs through the same
  `node::reference_targets` walk. `&mut` of a
  non-place expression is a fresh cell it bounds from below, which its
  uses decide (else its type); an optional
  writable argument is `[&mut T, null]`. `&a[i]`, `&s.f`, `&t.0`,
  `&m{k}` are root + path; writes patch the root at delivery; a dynamic
  key is a moving reference, and once a reference has resolved, a write
  while its address is bottom (a bottom key, a dereference of a bottom
  reference) does not happen, silently; one made before the reference
  first resolves (whether absent or initially bottom) waits and lands
  when its first target fires, and is dropped on `sleep`. A reference keeps its cell, its place and the binding it
  names alive while any copy of it lives, past the deletion of the `&`
  that minted it or of the binding; the last copy to drop releases them,
  at the next cycle's start (`reference::Lives`,
  `ExecCtx::release_references`). References de-fuse. A reference's value is
  its own cell, so `==`/`!=` compare references by what they name
  (`bind::ref_target`: the place, else the byref chain's binding, else
  the cell), rewriting each one the operand type holds
  (`Type::map_refs`) before the value comparison and subscribing to
  moving place cells (`ExecCtx::ref_targets_collecting`,
  `Equality::Targets`) so `==`/`!=` update when a dynamic place moves. An `Any` part walks its
  runtime value; statically reference-free parts are shared untouched.
  Such a comparison never fuses. References under `Any` are refused at
  runtime by ordering operators, min/max, sorts, dedup and map-key
  operations, including singleton collections and cast-created maps;
  the operation logs a failure and bottoms (a cast returns its error).
  An abstract's own `Eq` or `Ord` controls its corresponding operation.
  References and functions have no order (`Ordered`);
  under `Any` a function orders by an id minted in run order, so an
  order over `Any`-typed functions is nondeterministic, and the fuzzer
  excludes a program that may make one (`oracle_tier`).
