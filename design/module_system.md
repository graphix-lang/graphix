# The module system: Rust-2018-style names

Status: built 2026-08-22
Pins: `stdlib/graphix-tests/src/lang/modules.rs` (`sig_type_through_use_alias`,
`private_type_in_public_body`, `imported_type_in_body`,
`private_type_union_member`, `use_in_value_position_is_compile_error`,
`declaration_in_value_position_is_compile_error`),
`graphix-types/src/expr/parser/test.rs` (`use_groups`, `use_new_grammar`,
`keyword_rooted_typath`), `graphix-types/src/env/` (`mod_root_strips_marked`).

## The invariant

> Each module's namespace is an explicit table — name → resolved
> target, private items included — and that table is the only thing
> ANY resolution consults: immediate, deferred, instance-time, or
> consumer-side.

Resolution is a pure function of `(module, name)`. The table is never
stripped or truncated for the module's own use; the interface (`.gxi`)
gates only lookups that CROSS into the module from outside.

### Why

Before this, name resolution was a function of ambient context:
`use` was OCaml `open` (a search-path injection), and a bare name from
scope `S` walked every enclosing scope to the root, at each level also
searching every module that level had opened. Three consequences, all
bugs the admin-TUI port hit:

1. **Resolution was time- and place-sensitive.** Anything resolving a
   name LATER (per-callsite instance elaboration, `TypeRef::lookup_ref`
   at consumer touch) or from a DIFFERENT scope (interface types read
   by consumers) had to reconstruct the def-site's implicit
   environment, and each reconstruction site was a place to get it
   wrong: a gxi type field spelled through a use-alias broke at
   consumer touch; a module-private type in a public lambda's body
   broke at instance elaboration; a use-imported bare type name in a
   body annotation broke the same way. The def site accepted spellings
   the use site could not resolve.
2. **Position-dependent visibility.** A submodule saw its parent's
   bindings only if the `mod` declaration came after them —
   declaration ORDER was a visibility rule.
3. **Ambient ambiguity.** From inside `netidx_admin::tui`, the path
   `tui::overlay::Layer` meant the root package only because no
   ancestor happened to have a nested `tui`.

The change was made while there was no installed base.

## Surface language

### Paths

Rust 2018 rules, in expression AND type positions (`super::helper(x)`,
`let p: package::tui::Pump = …`). A path's leading segment is one of:

- a **package name** (the package prelude): `tui::line`, `array::len`;
- **`package`** — the current package's root (Rust's `crate`);
- **`self`** — the current module (also names the module itself in a
  group: `use tui::overlay::{self, layer}`);
- **`super`** — the parent module, chainable.

`self`, `super`, `package` and `pub` are fully reserved: full
reservation keeps the path grammar LL-simple and the diagnostics honest
("`package` is a reserved word"), and the no-installed-base window made
the breakage free.

### `use`

`use` imports NAMES into the declaring scope; it is not an open.

```graphix
use tui::line;                       // one name
use tui::{line, span, style};        // group
use tui::overlay::{self, layer};     // the module and an item
use sys::{net, time};                // nesting
use tui::line as tline;              // rename
use tui::*;                          // glob
use super::{answer, identicon};      // relative
use package::tui::pump;              // package-relative
```

An imported name covers every declaration kind that shares it (value,
type, module). Globs are legal and discouraged by style: name what you
use and import a widget's function by path (`use gui::text::text`),
avoiding `{self, *}` (though the kind-filter rule below permits it).
`use` is legal inside any block or lambda body,
importing into that lexical scope only. It compiles to a static env
mutation plus a `Nop` node; there is no reactive `Use` node that
un-imports on delete. A `use` in a `.gxi` is a private import shared
with the impl, not a re-export. `pub use` parses and refuses
("re-exports (`pub use`) are not yet supported") so the grammar does
not move twice when re-exports arrive.

The parser retains comments on use-tree entries in `UseComments`, outside
syntax equality and hashing. Each comment records its prefix depth,
whether it stands above an entry, ends its line, or sits below a group,
and its line (`Comment`, which says whether a blank line stands above it
in its block).
A comment on a single path follows its imported name; a group comment
follows its prefix. `UseItem::sorted` moves this metadata to the first
canonical leaf of that prefix. If grouping joins several ending comments
at one prefix, they become leading lines there. The formatter retains
braces around a commented group even when it contains only one name, and
its ornament check verifies the normalized comment records on reparse.
Pins: `comments_in_use_trees` in `expr/format.rs`.

### `mod`

`mod foo;` declares the submodule and introduces the name `foo` — a
declaration, not an import. A `mod` may appear anywhere in the file and
the submodule sees NOTHING of the parent implicitly; it writes `use
super::…` for what it needs. A module's BODY still executes in graph
order, and only module and type names are visible whatever their order:
values are not pre-registered, so a value must be bound before the
`mod` whose body imports it (`mod c; let top = 1;` with `c.gx` doing
`use super::top` is refused, "top not defined").

### Preludes — the only implicit names

1. **The core prelude**: the root items of `core`'s interface plus the
   primitive type names, an implicit glob of `/core` in every module,
   shadowable by declarations and imports.
2. **The package prelude**: every registered package's NAME is a path
   root anywhere (`Env.package_roots`, populated by `defpackage!`'s
   generated `register` and by `--package [NAME=]DIR` source packages
   served through `PackageFilesResolver`). Only the name is implicit,
   never the items.

### Shadowing and collisions

Precedence, first hit wins, kind-filtered: own declaration → explicit
import → glob → package prelude → core prelude.

- A name is declared once in a statement list: a `use` of a name the
  list declares as a type or a trait, or of a module under the name of
  one of its `mod`s, errors at the import wherever each stands
  (`Env::import`, `Env::check_import_beside` once the list has compiled).
  A target still missing then counts as a module: a later module may
  declare it.
  A `use` colliding with a declaration the scope already holds errors
  too. A `let` after an import rebinds the name (idiomatic Graphix, and
  own-first precedence makes it well-defined).
- Two explicit imports of one name: error (rename one). The REPL
  compiles with `CFlag::ReplaceImports` so a re-`use` shadows, like a
  `let` re-binding; file modules keep the error.
- Two globs providing one name: allowed at import, **error at first
  use** naming both sources, unless both reach the same item (Rust's
  rule — glob pairs are common and mostly disjoint).
- An explicit import covers only the kinds its target has; a kind miss
  falls through to globs. This permits `{self, *}`: the module name is
  the explicit entry, and a same-named val arrives by glob.
- Path roots consult module-kind entries only, so `let array = …` never
  breaks `array::len` (Rust's locals-don't-block-paths rule). The
  earlier ruling that an item named like a package is refused was
  dropped for this: `tui::list` is a stdlib module named like the
  `list` package, and examples `use tui::list`. Importing a package
  under its own name is a no-op.

Expression-level lexical scoping is untouched: blocks, lambda params,
select-arm binds and local `let`s chain lexically, and the chain stops
at the module root instead of continuing into ancestor modules.

### Declarations are statement-position-only

`use`, static `mod`, `type`, `trait` and `impl` refuse in value
position (a `let` RHS, a call argument, a block's value slot, a select
arm body). They are ⊥-typed with a phantom value channel, and a
value-position one let a connect route runtime values through a ⊥
binding. A `let` refuses in value position too, a block's value slot
excepted: it has no value, and its name would bind in the enclosing
block, past the expression that holds it. A dynamic `mod` stays an expression with a real
`[error, null]` value.

### Interfaces

Unchanged in role: `use`, `type`, `trait` and `mod` in the `.gxi` apply
to the `.gx` automatically (requiring duplication is ceremony), spliced
into its body (`resolver::add_interface_modules`): each after the body's
last declaration of every interface item listed before it, whatever
order the body declares them in, ahead of the body when it declares
none of them, and in interface order among themselves; a type, or a
trait with no default body, reads no value and goes ahead of the body.
One listed after a `val` the body does not declare goes after the body,
which the interface's check refuses for the missing item, unless the
compile fails first: the spliced item, or a body statement reading it,
that reads the missing name is refused as not defined.
The `.gx` may not define a type or trait its interface
defines: only a hidden type (`type T;`) takes a definition there, an
abstract with the declared parameters (`node/module/sig.rs::check_redefinition`).
The reverse does not hold: a name the `.gxi` writes resolves through
what the `.gxi` imports and declares, the prelude and other modules'
paths, never through the `.gx`'s imports or its own types, so an
interface means one thing whatever its implementation imports. The
interface check resolves each item's names in that view
(`node/module/sig.rs::interface_env`, `check_interface_names`) and refuses one it
does not give; a script's interface alike. So the `.gx` may not declare
a type of its own under a name its `.gxi` writes
(`node/module/sig.rs::check_one_meaning`): the two would be written alike in one
scope and mean two types, and what compares types by their written name
(`Type::takes_constructor_of`, `TypeRef`'s equality) would take the
implementation's for the interface's, so `type Number = string; let g =
|x: Number| x` would fit `val g: fn(x: Number) -> string` and be handed
a number. The refusal is at the body's type and says to rename it. Pins:
`lang::interfaces::a_body_s_own_type_takes_no_name_its_interface_writes`
and its dynamic twin. A dynamic module's `sig` is
held to it at the program's check as at each load
(`node/module/sig.rs::check_sig_decls`), both in the env its statement compiled
in (`Body::Dynamic::sig_env`): a type the script or the module's body
around it declares below the dynamic module is not in that env, and a
sig naming one, by an import or by its path, is refused, "declare it
before its first use". Trait defaults declared inside a dynamic
module's `sig` likewise compile and check once in `sig`'s own env
(`Body::Dynamic::sig_traits`, `Trait::compile_sig_defaults`) — surviving
reloads via `Trait::reinstall_sig_glob` without leaking host imports to
guests (stripped from the `sig` spliced into each guest load via
`sig_without_trait_defaults`). Each loaded dynamic module's top-level
statements fuse under `fusion::in_runtime_emission`, enforcing `#[native]`
and `#[tail_recursive]` at load time (`check_attribute_targets`,
`check_tail_loops`, `check_attribute_census`). A private
item is visible to the defining module and its descendants, uniformly
for values and types — a private type in a public lambda's body is the
module's own business when the body is instance-elaborated elsewhere.

At run time a `val` and the binding implementing it are one variable,
the val's, from the module's check on (`node/module/sig.rs::Proxy`, joined in
`StaticCallees`). The two stay two bindings to the checker, each with
its own type, and the runtime reads the implementing binding's id as
the val's (`branch::VarAliases`, given to the runtime and the cycle's
event at `ExecCtx::apply_deferred`; the runtime's store, reader and
notify calls take the `branch::Var` an id names, resolved by each table
a read or delivery consults, `VarAliases::var_of`): the body's `let` publishes to the
val, its readers read it, a `<-` in the body or a write through an
exported `&mut` waits in the val's one queue, in the order the writes
were made, each landing on the value the one before it left, and a
level written through either replaces the one waiting before it. A
wake's re-raise of a seq machine's own name in the body
(`design/sleep_and_wake.md`) is taken back by the block around the
module, as a block's own is. Direct `<-` and `&mut` are restricted to
bindings declared in the same module (`node::check_same_module_write`:
`mod_root(&bind.scope) == mod_root(&scope.lexical)`), so a module's
`val` and a dynamic module's `sig` imports are read-only from outside;
external writes go through an explicitly exported `&mut` (`*r <- v`) or
a setter function. Mutability (`env::Bind.mutable`) is checked across every name in its
join (`CompileCtx::var_written`), so a `let mut` implementing a `val`
stays non-static, keeps its value across wakes, and is treated as
mutable by `#[pure]`; a seq's plan counts the pair one variable
(`design/dependency_summaries.md` §3).

The joins are one table (`StaticCallees`), shared by the runtime and
every branch of a forked cycle, and counted at each change. A cycle
makes one at a dynamic module's load and at each instance of a function
whose body declares the module, so forked siblings can each join. A table
read from it carries that count (`VarAliases::read_at`), and each view
of the runtime, the runtime's own and each forked branch's, takes the
joins again whenever the count has passed its table's
(`ExecCtx::sync_var_aliases`, `StaticCallees::aliases_after`): a branch
that joins reads its own join whatever its siblings read first, and one
that joins nothing may read a sibling's early, which names bindings it
never uses. A branch's table grows (`VarAliases::absorb`), except by
the bindings that left their variables in it or in a branch it merged
(`ForkRt::left`, below), which it stops naming at once. The tables it
read replay into the runtime in the branch's order at the merge, so a
retired body's readers leave before its join does; the runtime keeps the
later reading of two (`VarAliases::older_than`), so a table a sibling
took while a reload compiled, replayed after the reload's own, does not
bring the retired binding back; and once the branches have merged the
runtime reads the joins as they stand and each view gives the cycle's
event its table (`branch::merge_in_order`). Pins: `lang::modules::
a_write_through_a_binding_retired_beside_syncing_siblings_misses_the_val`
and `a_reload_in_a_forked_branch_retires_its_binding_in_the_event`.

A join costs its change, not the table. The table is a persistent map,
and each reading is made from the one before it by the bindings whose
joins changed since (`StaticCallees::aliases_after`,
`VarAliases::updated`), so two readings, and the tables branches make
from them, share every subtree no change between them reached. A table
made from another keeps the pairs it lacks of it, so the runtime's walk
of the bindings that left and a branch's absorb visit those alone where
one table was made from the other. Otherwise, as where a sibling's sync
came between a branch's fork and its own, they visit the pairs outside
the subtrees the two maps share that the other map's node in their place
does not hold (`VarAliases::maybe_lacked`, `env::each_unshared`): the
pairs the changes between the two tables reached, at most the leaf and
the inner nodes on each change's path. An absorb that walks builds on
the larger of the two tables and visits the smaller's
(`VarAliases::with_kept`), so a branch whose reading lost pairs to
retirements does not put each back one at a time. Pins:
`branch::tests::a_table_made_from_another_is_compared_by_what_changed`,
`sibling_tables_are_compared_by_what_changed`,
`a_table_that_lacks_pairs_of_the_kept_one_is_built_on_it`,
`static_callees_tests::a_view_takes_in_only_what_changed_since_its_table`
and `env::test::unshared_pairs_hold_every_difference_and_little_else`.

**A dynamic module load retires whole.** A reload joins its new body's
binding before the body it replaces retires; while the new source compiles,
the replaced body's bindings are no names of the variable
(`StaticCallees::set_aside`), so a write it made marks nothing the reload
sees. On a failed compile the set-aside body is put back intact
(`Module::put_back`, `Retire::Rollback`) and runs on unchanged.

On a successful reload (`Retire::Reload`) or module deletion
(`Retire::Delete`), the previous load retires whole (`Module::retire`,
`LoadToken::retire`):

- **Identity and lifetime (`LoadToken`, `ActiveLoads`).** Each dynamic
  load mints a `LoadToken` carrying its `outer` load, `scope`, `key`,
  `interface`, an atomic `retired` flag, the module's `reload_var: BindId`,
  and a live-only state holding the load's private abstract types and its
  import tables (`LoadToken::keep_names`, `names_at`: concurrent live
  instances of a function declaring `mod d dynamic` share one
  `scope.lexical`, so each live load reads its own tables while live;
  `LoadToken::retire` clears `names` immediately). A lexical view carries
  `ActiveLoads { own, callers }`: `own` is the load a definition belongs
  to, and `callers` is a flat deduplicated list of other loads whose
  generic call instantiated it (`ActiveLoads::called_in`). A function value
  retires as soon as *any* token in its `ActiveLoads` retires
  (`ActiveLoads::is_retired`).
- **Invalidation and walk pruning (`CallSite::load_watch`).** Calls
  through the module (`d::f(x)`) follow reloads automatically through the
  `sig`'s proxy bindings. A function value copied out of a dynamic load
  (`saved <- d::f`, or a closure created in that load, including one
  returned by a host helper called from inside the load) is invalidated
  when its load retires:
  - Calling a retired function refuses to bind in `CallSite::build_bound`,
    produces bottom, and logs once under `FAILURE_TARGET`.
  - Any standing `CallSite` bound to a function with a non-empty
    `ActiveLoads` watches each token's `reload_var` via a `late_reader`
    (`LoadWatch`). When `Module::retire` fires `reload_var`
    (`Notify::Roots`), every standing site — whether placed before or after
    the module, over constant arguments under walk pruning, or inside a
    collection slot (`skip_idle_slot` / `MapQ`) — wakes on that cycle,
    tears down its instance, and publishes `FRESH_BOTTOM`.
  - Writes the retired body made through its private bindings and had not
    landed are dropped (`RtView::forget_writes`), and its proxy joins are
    unjoined (`StaticCallees::unjoin`); the `val` goes on as the new
    body's.
- **Undeclared non-core `impl`s are private to their load.** Public
  `impl`s that outside code should dispatch to are declared in `sig`
  (`impl Show for T;`), so callers dispatch through the `sig`'s proxy
  method bindings and follow reloads automatically (including under walk
  pruning and constant arguments). A non-core `impl` written in a dynamic
  body without a `sig` declaration carries `ImplDef::load = Some(token)`
  and is hidden from views whose `ActiveLoads` does not include that load
  (`Env::impl_hidden`), while remaining visible inside the load and to
  host or cross-module helpers called from inside it (`ActiveLoads::called_in`).
  Because public dispatch goes through `sig` proxies and private impls
  retire with their load, call sites keep no registry-impl dependency
  tracking.
- **Private abstract types clean up immediately.** An abstract type
  declared only in a dynamic body belongs to that load alone (keyed by
  `LoadToken::key`, `design/nominal_abstract_types.md`), so each reload
  may declare a new type of the name with any representation and core
  impls (`Eq`, `Ord`, `Display`, `Cast`). When the load retires,
  `LoadToken::retire` immediately clears its private types' names
  (`AbstractId::load_gone`), `Module::retire` removes their
  `abstract_reps` and drops their core-trait hook sites
  (`coretraits::drop_sites`), and `Impl::delete` unregisters their core
  impls without leaving them in `kept_impls` or `kept_traits`. An abstract
  type declared in `sig` is one type across reloads (its first load fixes
  its representation) and dispatches its `sig`-declared core impls through
  the current load.

An image holds no scope with a live load (`image::scope_encode`), and
`Body::Dynamic`'s `reload_var` is minted fresh on image decode. Pins:
`lang::modules::a_function_saved_across_a_reload_retires_and_bottoms`,
`a_retired_saved_function_with_constant_arg_tears_down_under_pruning`,
`a_closure_an_outside_function_made_for_a_load_retires_on_reload`,
`a_failed_reload_keeps_the_live_load_and_saved_functions_running`,
`a_sig_declared_impl_follows_reloads_through_constant_args_wrappers_and_other_modules`,
`an_undeclared_non_core_impl_in_a_dynamic_module_is_private_to_its_load`,
`a_reload_declares_a_new_private_abstract_type_with_a_new_representation`,
`a_sig_declared_abstract_type_and_core_impl_follow_reloads`,
`a_call_of_an_outside_function_follows_a_reloaded_impl`,
`a_call_of_an_outside_function_keeps_its_instance_over_a_reload_that_leaves_its_impl`,
`a_reload_of_an_outer_dynamic_module_retires_saved_functions`,
`a_nested_dynamic_module_reload_retires_saved_functions_and_follows_through_module`,
`a_function_saved_past_another_instances_load_keeps_its_imports` (and its
`reads_its_own_import`, `keeps_a_blocks_imports`, `past_a_failed_reload`,
`keeps_a_nested_modules_imports` siblings),
`a_dynamic_module_in_a_loaded_body_reads_its_own_imports`,
`lib_tests::leaks::a_function_saved_across_reloads_keeps_nothing_once_dropped`,
`a_dispatching_function_saved_across_reloads_keeps_nothing_once_dropped`,
`a_function_saved_across_reloads_keeps_its_loads_type_no_longer`,
`a_retired_loads_type_goes_immediately_on_reload`,
`a_reloaded_module_keeps_its_retired_loads_type_no_longer`,
`a_deleted_modules_type_goes_immediately`,
`a_saved_function_calling_an_outside_function_keeps_nothing_once_dropped`,
`a_saved_function_calling_another_modules_function_keeps_nothing_once_dropped`,
`a_function_saved_past_a_declared_impl_keeps_nothing_once_dropped`,
`a_function_escaping_a_dropped_dynamic_module_retires_cleanly`,
`a_function_over_a_dropped_dynamic_modules_trait_retires_cleanly`,
`a_function_escaping_a_dropped_load_around_a_dynamic_module_retires_cleanly`,
and graphix-shell's `retired_binding_image` (cold and from an image).

**A deleted static interface module keeps what values still name.** At a
static module's deletion (e.g. a deleted collection slot whose body
declares `mod m`), a `val`'s binding is deleted with the body's as a
`let`'s is (`ExecCtx::delete_binding`), and the pair behaves as one plain
`let`. Where values name each of the two (a function the body made and one
made outside it over `m::v`), they stay one variable
(`StaticCallees::keep`, `ExecCtx::part_deleted_pair`): a write through
either reaches the readers of both. When the last value naming one of
them goes, the other keeps the variable's value
(`ExecCtx::release_kept`); until then the orphan collection walks that
value once, as the val's. Where values name the body's binding alone it
leaves with the value (`RtView::store_own`, `GXRt::set_var_aliases`), and
a write made through it that has not landed lands on it
(`Waiting::move_from`). This is the rule of a deleted slot
(`design/activation_state.md`, Closure lifetimes): the capture is kept
alive, its initializer no longer runs, and the kept value goes with the
last function value or reference that names it
(`ExecCtx::release_references`). Pins:
`lang::modules::a_function_escaping_a_deleted_interface_module_keeps_its_binding`,
`both_sides_of_a_deleted_interface_module_stay_one_variable`,
`a_write_waiting_at_an_interface_modules_deletion_lands`,
`lib_tests::leaks::a_function_escaping_deleted_interface_modules_keeps_nothing_once_dropped`,
`both_sides_of_deleted_interface_modules_keep_nothing_once_dropped`,
`a_held_function_outlives_a_collected_reader_of_its_val`, and
graphix-shell's `retired_binding_image` (cold and from an image).

What the interface declared goes with the module too (`SigDecls`,
`Module::delete`). A declared impl's method bindings are deleted as the
vals are and its entry leaves the registry; a declared trait's
dispatchers are deleted as a body's are (`ExecCtx::delete_dispatcher`)
and its record is given back; and every name the interface made at the
module's scope or below leaves the lexical maps
(`Env::unbind_lexical_under`). So a module an embedder drops is declared
again by the next compile, its core-trait impls included. A reload of a
source that declares a nested dynamic module gives the record and the
entries back before the new source compiles (`Module::unregister`), as a
body's own `trait` and `impl` do, and the module's delete, which follows,
leaves the new load's: a declared impl is its load's
(`ImplDef::same_definition` compares the origin, since every load names
the declaration's block alike). On a failed reload, the previous load's
interface declarations are put back intact. The import tables at scopes
that cross a body go with their input ("A table goes with its input",
below). Pins: `lib_tests::leaks::a_dropped_module_takes_its_declared_core_impl`,
`a_dropped_module_takes_its_declared_trait_and_impl`,
`a_dropped_interface_module_takes_what_its_interface_declared`,
`a_dropped_root_module_is_declared_again`,
`a_function_saved_across_reloads_around_an_interface_module_keeps_nothing_once_dropped`,
`lang::image::a_restored_module_dropped_is_declared_again`, and
`lang::modules::a_reload_around_an_interface_module_declares_its_impl_again`,
`a_reload_around_a_declared_core_impl_declares_it_again`,
`a_failed_reload_around_an_interface_module_leaves_its_interface_registered`.

**A function keeps the static trait it dispatches through.** A function
value may outlive the declaration of a static trait its body calls: an
embedder drops the expression that declared it and keeps the function in a
root binding. The function builds its body in its definition's view
whenever it is next called, so what that view names must still mean what
it did. Every declaration mints an anchor binding beside its methods'
dispatchers (`TraitDef::anchor`, at `<trait path>::#decl`), which a trait
with no method needs and which tells two declarations at one path apart.
A function names a dispatcher as it names any capture, and a function
whose signature names a trait as a bound (a parameter's type, a
variable's `'a: Sh`) or whose body holds such a lambda names its anchor
(`Env::bound_dispatchers`, recorded in the definition's captures at its
check; a nested lambda's come in with its captures). The walk reads the
trait a bound's resolution cell holds, which the definition's gate
fills, and stops at a typedef's name: a typedef's body holds no trait,
so only its arguments are walked. So a dispatcher deleted while a value
names it is orphaned (`ExecCtx::delete_dispatcher`), and those dispatchers
keep the rest (`Env::kept_traits`, a `KeptTrait` per deleted static
declaration, under each of its dispatchers a value names).
`ExecCtx::keep_trait` opens one before a static declaration is deleted, a
`trait` statement's at `Trait::delete` and a static interface's at
`Module::delete` (dynamic modules skip `keep_trait` and `keep_impl` since
their loads retire whole). It takes the record with its defaults, the impl
entries the registry holds for the record at that moment, and the typedefs
those signatures and heads name, which a resolution cell holds only
weakly. An impl still registered then is kept whenever it is dropped
later: one in another input, or one a static module's interface declares
of a trait outside the module. A declaration that is not the record opens
none: an interface's splice into its module's body is kept with the
interface's. Each such dispatcher holds the bindings a call through it
reaches, the defaults and the impls' methods, as a function value holds
its captures (`Lives::hold`), so they are orphaned when their own
declarations go, whichever function was made first. The collection of
orphans counts what a holder holds as pinned by the holder
(`Lives::collect`), so a default that calls its own trait's dispatcher
is collected with it. A dispatcher deleted while no value names it
releases its share and what it held at once, one orphaned releases them
when the last value goes (`Env::release_dispatcher`), and the
`KeptTrait` goes with the last share. A view reads a kept declaration
only where it names it: its anchor binding at the trait's path is one of
the declaration's dispatchers, the interface's or the ones the splice
into the module's body minted (`Env::kept_trait`). There `Env::trait_def`
gives the kept record and `impls_of` and `find_impl` the kept entries
ahead of the registered ones, after a load's own. So a trait and an impl
declared again at the same path serve the functions made under them and
leave the functions of the dropped ones alone, whether the head is an
abstract type or not.

**An impl given back while its trait stands.** A function that calls a
dispatcher, names the anchor as a bound, or captures a binding whose type
names the trait as a bound (a generic function of an earlier input it
calls or passes on), also names the method
bindings of the registered impls of that trait that its definition's
view names under their own scope, where the impl's block or module
encloses the definition (`capture_impls`, `Env::impl_bindings`), so a
function value pins them. `Impl::give_back` keeps the entry under the
method bindings a value names (`ExecCtx::keep_impl`, `Env::kept_impls`,
a `KeptImpl` with the typedefs its head names); the entry goes with the
last of them (`Env::release_dispatcher`). A view reads a kept entry only
where it names it: one of its methods at the entry's scope, or the entry
in `Lexical::kept` (`Env::kept_impls_named`), ahead of the registered
ones of its head, so an impl of the same head declared again serves the
functions made under it and leaves the older ones alone. An instance a
static call builds names in `Lexical::kept` the kept entries its
caller's view names whose scope its own view holds nothing at
(`Env::name_kept_impls`, in `make_init`), so a trait's default method, a
function of an earlier input and an impl's first method dispatch to the
entry their caller was made beside. No name lookup reads that set, so a
method's names still mean what they meant where it was defined: a later
method of its impl does not shadow the trait's dispatcher. A run-time
bind's instance names the same, read from the view its call site was
checked in (`CallSite::kept`, `KeptView`, held only where the view names
a kept entry), since the bind itself runs under the run-time env. Not
kept: an entry that writes no method, and one a function reaches only
through a captured function whose type names no trait bound. Pins:
`lib_tests::leaks::
a_function_escaping_a_dropped_block_dispatches_to_its_impl`,
`.._to_its_defaults`,
`a_function_escaping_a_dropped_interface_module_dispatches_to_its_impl`,
`a_function_over_a_dropped_interface_modules_trait_dispatches_to_its_impl`,
`a_function_escaping_a_dropped_trait_dispatches_past_its_redeclaration`,
`a_function_escaping_dropped_impls_of_plain_heads_dispatches_past_their_redeclaration`,
`a_function_escaping_a_dropped_block_dispatches_to_its_impl_of_a_standing_trait`,
`.._of_a_plain_head`,
`a_function_outliving_its_impl_beside_a_standing_trait_dispatches_to_it`,
`a_function_reaching_a_dropped_impl_through_an_earlier_definition_dispatches_to_it`,
`a_run_time_bind_beside_a_dropped_impl_of_a_standing_trait_dispatches_to_it`,
`a_method_of_a_dropped_impl_naming_a_later_method_dispatches_by_the_trait`,
`a_method_of_a_dropped_impl_calling_a_later_sibling_through_the_trait_dispatches_to_it`,
`a_method_of_a_dropped_impl_reaching_a_later_sibling_through_an_outside_function_dispatches_to_it`,
`a_function_outliving_another_inputs_trait_dispatches_to_its_impl`,
`a_function_made_before_an_impl_dispatches_to_it_once_both_are_dropped`,
`a_function_over_an_interfaces_impl_of_a_dropped_outside_trait_dispatches`,
`a_function_over_a_dropped_trait_as_a_parameters_type_binds_its_calls`,
`a_function_over_a_dropped_trait_as_a_variables_bound_binds_its_calls`,
`a_function_over_a_dropped_trait_with_no_methods_binds_its_calls`,
`.._bound_in_a_nested_function_..`, `.._bound_in_a_function_it_names_..` and
`.._bound_inferred_through_a_callee_..` (the same `binds_its_calls`)
and `reference::test::a_holder_pins_what_it_holds_until_it_goes`.

### A `val` annotates its implementation

Before a module or standalone `.gx`+`.gxi` script compiles,
`expr::declared::declare_vals` applies each `val` in the interface to its
implementing top-level `let` (called by `Module::compile_inner` for both
static and dynamic bodies, `compile_script` for scripts, and
`graphix_ast_pack::emit` for package build-time signature extraction). It
tracks the last top-level binding of each name (so shadowed `let`s are left
alone), skips destructuring patterns, and leaves any `let` that already
carries a written type annotation untouched:

- **Builtins** (static bodies and `graphix_ast_pack::emit`): `let trim =
  'str_trim` becomes the lambda the `val` spells, and a builtin's lambda
  short of an annotation takes what it lacks from it (`design/builtins.md`).
- **Graphix lambdas** (including `let rec` and lambdas in parenthesized or
  block-tail position): when the `val`'s type (expanding function type
  aliases) is a function type whose parameter shape matches the lambda (same
  positional count, no variadic in the `val`, every `val` label present, no
  extra required label; extra defaulted labels are allowed), an unannotated
  lambda takes the `val`'s parameter types, return type, `throws`, and
  constraints, leaving the `let`'s own type annotation `None` so `Bind`
  generalizes it. A partially annotated lambda keeps every written
  annotation and its own constraints, filling only missing positions whose
  declared type contains no type variable or trait name. When `declare_vals`
  fills a lambda's return type, its `ExprId` is recorded in
  `CompileCtx::declared_returns` so `Lambda::typecheck0` omits the
  `"drop -> 'a"` hint for a return annotation the author did not write.
- **Non-lambda bindings** (and lambdas whose `val` is a non-function type,
  such as `[fn(..), null]`): when the binding is not `let rec` and the
  `val`'s type is monomorphic (no type variables, holes, quantified function
  types, or trait-as-parameter types), the `val`'s type becomes the `let`'s
  annotation, so `val x: [i64, null]` over `let x = 3` types `x` directly at
  `[i64, null]` without restating the type in the `.gx`.

Every binding that `declare_vals` annotates is recorded in
`CompileCtx::declared_vals` (cleaned up after each dynamic load so reloads
leak nothing). If `Bind::typecheck0` refuses that binding, it wraps the leaf
error with `Told::over(..., "val {name} is declared {typ}")` so CLI and LSP
diagnostics show which interface declaration supplied the type while keeping
the underline at the mismatching expression.

### A `val`'s type variables

A `val` is a scheme its uses copy: every val whose type holds a variable
is generalized (`Env::poly_binds`), and a read of a function-typed val
and a call through a function type a val holds instantiate the
variables standing inside function types. A variable outside every
function type (`val v: Array<'a>`) no use copies, so a
write at one type and a read at another would share one cell: the
module's check refuses such a val, "declare the val at one type"
(`node/module/sig.rs::check_val_variables` over the val's binding, run before the
static body's statements check, a variable counted whatever a use has bound
it to, so a sibling's check decides nothing here;
`Type::variable_outside_functions`: a typedef as its expansion, an abstract
type's parameters and an unresolved name's arguments outside, a typedef met
inside itself over grown parameters counting its arguments outside). A
dynamic module's `sig` is held to it at the program's check, a script's
interface at `check_script_sig`.

### Checking implementations against `val` and trait declarations

After the body checks, `node/module/sig.rs::check_val` checks every exported `val`
against its implementing binding's type through `typ::bounds::fits(env, typ,
declared, outer, false)` (`design/tvar_constraints.md`): one instance of the
implementation's scheme must fit `declared` with every variable of
`declared` (including variables named only in its bounds) held rigid as a
constant. This checks bindings `declare_vals` did not rewrite (explicitly
annotated `let`s, destructuring bindings, non-lambda polymorphic values such
as `val c: {f: fn(x: 'a) -> 'a}`, or call results) and confirms that
bindings `declare_vals` did annotate still satisfy the declaration (for
example, a binding that is also written with `<-` or captures an outer
undecided cell).

- An implementation cell no use copies (a written `let`'s, an outer
  binding's, a call result's) cannot stand where `declared` has a rigid
  variable: `bounds::fits` refuses it with `SealedSink`, which
  `node/module/sig.rs::check_val` downcasts and passes to `Holder::of` to name
  the nearest captured holder (`Captured`, `Written`, `Instance`) with
  tailored remedies (falling back to `SealedSink`'s `Display` for
  `Lambda`/`NoLambda`). Pins:
  `lang::interfaces::*_over_an_outer_binding_refused`,
  `lang::interfaces::rank2_val_over_a_written_let_refused`,
  `graphix-shell/tests/shell/typedef_holder_remedy.rs`.
- Every bound the implementation needs on a declared variable (including
  predicate bounds such as `Singleton`, `Discernible`, `OneNumber`, and
  `NoError`) must be declared on the `val`; an implementation's own explicit
  variables and bounds are checked by the same solver against `declared`'s
  rigid variables.
- A trait method's body (an impl's or a default) is held to its declaration
  by the same judgment (`traits.rs::fits_declared`, calling `bounds::fits`
  with `shared = true`). A method lambda takes missing annotations from the
  trait signature via `expr::declared::annotate_lambda`; a non-lambda method
  expression that does not read a binding (`traits::signature_of`) takes the
  method's signature as its `let` annotation, while a binding read (`let put
  = s.g`, or a default `= s.g`) takes no annotation so a generic binding's
  scheme (`bind::Held::Scheme`) forwards through and is checked by
  `fits_declared`.

Direct writes (`<-`) and `&mut` are restricted to bindings declared in
the same module (`node::check_same_module_write`): `Connect::compile`
and `ByRef::compile` (when `Mutability::Mut` targets a named binding or
a place rooted at one) compare `mod_root(&bind.scope) ==
mod_root(&scope.lexical)`. This single rule enforces module
encapsulation across packages, static submodules, and dynamic module
`sig` imports alike. External mutation requires an explicitly exported
`&mut T` (`ConnectDeref`, `*r <- v`) or a setter function. Because
external code can never directly target a `val` proxy, `val`s are never
written from outside and the intra-block written-lets pre-pass never
descends into static child modules.

A val generic in a variable, wherever its function types stand (a
struct, an array, a typedef's arguments) and whether it writes its own
quantifiers (`fn<'a: ..>`) or not, is read as a copy
(`Type::scheme_read`, which copies a typedef application whose arguments
hold a cell a copy takes, `Type::copied_outside_functions`, as it copies
a function type). A name that aliases a generalized binding and is
written locally (`let mut g = m::c; g <- ..`) holds an instance of its own,
the value restriction (`Bind::forwards`).

## Resolution

### The table

`Env.names: Map<ModPath, ScopeNames>`, where a `ScopeNames` is
`imports: name → ImportEntry { scope, name, keyword_anchored }` plus the scope's
glob source list in declaration order and the `use` statements that filled
the two (`installed`, each a place in a source). Scope paths are globally
unique, so `names` is a per-context registry of every module's and
block's import table, and it is EXEMPT from `Env::swap_lexical` (the
context's `with_restored`) — never swapped out by the module privacy
swap. That exemption IS the
invariant: `ctx.env.names[def_scope]` equals a captured
`f.env.names[def_scope]` by construction, which is what lets instance
elaboration, `TypeRef::lookup_ref` and the interface bridging walks all
resolve through the DEFINING module's table whenever they run. The
places that used to rely on `Use::delete` scrub explicitly: a dynamic
module recompile clears `names` under its scope; `unbind_scope_subtree`
scrubs it for the LSP.

**A `use` installs once in a table** (`compile_use_items_at`). A function's
body compiles again at the same scope path for each instance, a warm start's
included, and an interface's `use` is spliced into the body it was registered
for. Each finds the statement recorded in the table its view reads
(`Env::use_installed`) and installs nothing: resolved again, its path could go
through what the statement itself brought (`{ use {sub::*, m::*}; v }`,
where `m` has a `sub` of its own), and the instance would read another binding
than the check did. A dynamic module's statement starts its table again
(`Env::open_module_names`): in a function of another load the registry holds
none, and takes back the one that load kept, which its interface's `use`s find
filled. Pins: `lang::modules::{a_use_of_a_body_installs_once,
a_use_of_a_loads_function_installs_once,
a_module_in_a_loads_function_keeps_its_imports}`,
`lang::image::a_restored_bodys_uses_stay_installed`.

**A table goes with its input.** A scope that crosses a body (a `#`
component) is named by one top-level input's compile and no other, and
the only code that compiles there afterwards runs under a lexical view
made in that input: a definition's (`LambdaDef::env`, at each new
instance) or a module's (`Module::env`, at each load). So each top-level
compile (`compile_top`) makes an `InputHold`, which every view made while
it compiles carries (`Lexical::input`), and a table made at any scope but
the root is tagged with it, weakly (`ScopeNames::input`,
`Env::names_mut`). The next top-level compile drops the tables whose input
no view holds (`Env::sweep_names`): a dropped expression's go once the
last function that left it is gone, and not before, since that function
builds its body against them at every new call site; a deleted module's
own, at a path that crosses no body, go the same way, so the next module
declared at the path reads none of its imports. The root's table is no
input's and stays: later inputs write it. A view decoded from an image
holds no input, and the tables the image carries are untagged.
A module declared at the path of a deleted one whose input is still held
(a function that left it) does not write its table: the old input keeps
the table for its views (`InputTables`, read by `Env::displaced_at`) and
the registry gets a table of its own (`Env::displace_names`).
A live expression that keeps no view (`{ use str::len; len("ab") }`)
loses its tables at the next top-level compile too: nothing compiles
there again, a type its block imported was resolved while it compiled
(the cell is filled), the unused-import scan runs before the next
compile, and a tool reads the copy of the env its check returned. A
lookup at a scope that crosses a body asserts (debug) that a view made in
one input reads no other input's table. Pins: `lib_tests::leaks::
a_dropped_block_takes_its_import_table`,
`a_function_escaping_a_dropped_block_keeps_its_imports_while_held`,
`a_blocks_imported_type_outlives_its_table`,
`a_dropped_module_at_the_root_takes_its_import_table`,
`a_module_declared_at_a_dropped_modules_path_reads_none_of_its_imports`,
`a_function_escaping_a_dropped_dynamic_module_retires_beside_a_new_module`,
`a_function_escaping_a_dropped_file_module_keeps_its_imports_past_an_edit`,
and the `a_dropped_*module*` tests there, whose count includes
`env.names`.

### Marked block components

Generated block scope components carry a `#` prefix (`#do123`, `#fn7`,
`#sel9`); identifiers cannot start with `#`, so no module can collide.
`mod_root(scope)` strips trailing `#`-components. This beats testing
membership in `env.modules` because it works in EVERY env with zero
lookups — the modules set is env-relative and a private-env snapshot
need not contain the module's own path.

### The algorithm

A bare name from scope `S`, walking `S`, `dirname(S)`, … to
`mod_root(S)`: own declarations (kind-specific) → explicit imports (one
redirect, kind-checked at the target) → globs (all sources checked,
two distinct hits is the ambiguity error). Past the module root: the
package prelude (module-kind lookups only), then the core prelude.

Qualified paths resolve the leading segment module-kind-only through
the same chain, then descend `modules` with privacy by presence in the
consulted env's view; interior imports of the modules walked are not
consulted (plain `use` is private), except through `self::`/`super::`
roots, which are inside the privacy boundary. The package prelude gates
at the DESCENT: `package_roots` membership alone answers the leading
segment, so a dynamic module's view may keep `/sys/net` without
`/sys`.

Keyword roots resolve structurally. `self::x` looks up at
`mod_root(S)`. `package::x` looks up at the package root — `/pkg` when
`S`'s first component is a registered package, else `/` (the program
is the package). A script's top level is the root in every mode (the
check, the LSP, the REPL and the run all compile it there), so
`package::m` reaches a script's file-top `mod m` from any depth, and a
script's `mod` named like a package is a duplicate.
`super` is SCOPE-relative, not module-relative: one `super` from module
`M` anchors at `dirname(M)` and resolves along that anchor's chain (an
entry carries `keyword_anchored: true`; a `super::*` glob expands to one source
per chain level at use time). This is what makes script files work: a
submodule's `use super::x` must reach the file's top-level lets, which
live at the root. Climbing above `/` or a registered package's root is
an error.

### Headers

Before compiling a block's children, `compile_block_children`
pre-registers the block's `mod` NAMES (refusing a duplicate there; each
`mod` statement then compiles with `predeclared` set, so its own
duplicate guard does not trip; a dynamic module written where a value is,
`let st = mod foo dynamic { .. }`, a call's argument or a dynamic module's
source, is pre-registered the same way, found by `declared_modules` without
entering a nested scope, and compiles `predeclared` by
`Env::list_declares_module`), and `bind_sig` pre-registers sig `mod`
items the same way, so declaration order carries no visibility meaning
and a sibling submodule wins over a same-named package (`list::List`
inside tui is the submodule). Values are NOT pre-registered: forward
value references remain errors, because body evaluation order is
semantics in a dataflow language.

### Import compilation

Every MODULE segment of a use path validates eagerly (headers make
forward `mod`s visible). The terminal name may not exist yet
(`use self::sub::x` may legitimately precede `mod sub;` in body order):
the entry is stored and re-checked when the enclosing top-level
statement finishes compiling, so a typo'd import still errors at the
right position. Glob items validate the module path only.

The first segment of a `use`'s path is what every reader of its list finds
it to be, in whatever order the list's `use`s are written: `{ use sub::x;
use a::*; x }` reads `a::sub` where `a` declares a `sub`, as with the two
swapped. `drain_uses`, which a statement list and an interface share, holds a
`use` back while another of the list may still bring that segment, by name or
by a glob; the list's own declarations and its installed imports by name are
over any glob (`Env::shadows_globs`), so nothing holds a path that starts at
one. The segment is the first after `self`, `package` or `super::m` where
those lead back to the list's own level (`level_segment`). Where each of
several waits for what the others turn out to bring (`use gui::text; use
text::*; use tui::block; use block::*`), those that nothing found so far holds
and another needs go first, and a later one that brings a segment one of them
read is refused, as are `use`s that wait for each other: neither can be read
first. A `use` that others wait for and that names nothing without them is
refused as one that names nothing. The items of one statement never see what their siblings bring, and
`use m` alone leaves `m` the meaning it has without it. Pins:
`lang::modules::{the_uses_of_a_list_mean_the_same_in_any_order,
the_uses_of_a_module_mean_the_same_in_any_order,
uses_that_wait_for_each_other_are_refused,
uses_that_wait_for_each_other_by_name_are_refused,
a_use_that_binds_the_name_it_read_is_refused,
a_use_that_names_only_what_waits_for_it_is_refused,
a_glob_that_brings_the_name_it_was_reached_by_is_refused}`.

A `use` whose first segment a module of its own list may bring waits for
that module, and is never read past it: after `mod ui; use ui::*;` or
`use ui::list;`, the `list` of `use list::len` is `ui::list` where `ui`
declares one, not the package. The list is open (`Env::open_list`) before its
uses install (`install_uses_in`), so the lookup refuses such a name
(`ChangesLater`) and the `use` stays in `WaitingUses` until the `mod` has
compiled; the names it binds are refused above that, and so is the `use`
itself where it is written above the `mod`. What a glob of a
module can bring as a path segment is known from the module's text
(`ListModule::provides`: its interface's modules and traits, else its
body's), so a `use str::len` beside `use ui::*` waits only where `ui`
declares a `str`. An interface is bound before its implementation's
modules compile, so its own `use` cannot wait: one that would is refused,
and goes in the implementation (`drain_sig_uses_in`); one that a later
sibling of the module may bring is refused naming the sibling. Pins:
`lang::modules::{a_use_goes_through_what_a_declared_module_brings,
a_name_of_a_use_that_waits_is_refused_above_the_module,
an_interface_use_through_its_own_module_is_refused,
an_interface_use_through_a_later_sibling_is_refused_by_its_name}`.

Renames key
the entry under the `as` name; `use m` alone stores a module-kind entry.
Use segments accept type names (an uppercase interior segment refuses
at resolution), which `use super::{Client, Response}` needs.

A dynamic module's `source` expression compiles in the ENCLOSING scope:
it is loader-side code, and compiling it under the module's own scope
made `let src = …; mod foo dynamic { … source src }` inexpressible
(inside a block no spelling reaches the block-local; `super::` names
module items only). The sig still binds under the module.

### What a dynamic module's body sees

A dynamic module's body compiles under a lexical view that holds what its
sig imports and nothing else (`Env::imported_view`, built in
`Module::compile_dynamic` from the env as it stood before the sig was
bound, so the sig's own declarations are the body's to make). There is no
sandbox statement: the sig's `use` items are the grant, and they are the
same items the load splices into the body.

- An imported name keeps every kind it has at the level it names (value,
  type, trait), with what is under it: a module's contents, a trait's
  scope. A keyword-anchored import (`use super::x`) keeps the name at
  every level of the anchor's chain.
- A glob keeps a level's own names and the modules it declares, with
  their contents, never a package and never the module itself, so
  `use super::*` at a script's root brings the script's names and no
  `array`.
- A package imported under its own name (`use core;`) installs no entry,
  the prelude naming it already, so `compile_dynamic` passes those to the
  view from the sig's items.
- Nothing else is there: the core prelude's implicit glob finds an empty
  `/core`, and a package root answers a path's first segment and nothing
  below it. Operators, literals and the built-in type constructors are
  syntax and need no name.
- The sig still grants the traits it declares impls of (`Env::grant_trait`),
  wherever they are declared.
- A dynamic module is its own trait coherence boundary
  (`traits::check_target`): a loaded body may only implement a trait it
  declares, for a type it declares, or an `impl` explicitly declared in
  its `sig`. It cannot hijack global core or host trait impls for
  imported host types.
- **Trust model**: a dynamic module's `sig` confines names and
  capabilities (reads, explicit `&mut`/setter write grants, and
  `sig`-declared impls), not CPU time or memory. A loaded body runs on
  the host's runtime; isolating untrusted code belongs at the OS level
  (separate process, container, or micro-VM), not in per-load runtime
  fuel checks.
- A block's types are named through the global `Env::block_types`
  wherever a view lists no names for the block, so the view lists, for
  each block around the module, the names the imports bring of it, if
  none: `super::Foo` over a block's `Foo` the sig does not import is
  undefined (pins `a_body_names_no_type_of_the_block_around_it_its_sig_does_not_import`,
  `a_sig_import_shows_the_type_of_the_block_around_it`).

An import must name something where the module is declared
(`Env::import_target_declared`): the view is made once, there, so a
binding declared further down would be imported by the check and missing
at every load. A type that a block's statement list declares further down
is the exception: the block's types name it once it is declared
(`Env::block_types`). A dynamic sig's imports are never reported unused.
A body that reaches past the view fails at the load, in the module's
status. Pins: `lang::modules::{a_body_sees_no_core_its_sig_does_not_import,
a_body_of_operators_needs_no_import, an_imported_function_loads,
a_function_beside_an_imported_one_is_refused,
an_imported_module_brings_its_functions,
a_sig_glob_of_the_loader_brings_no_package,
a_sig_import_of_a_later_binding_is_refused}`, `env::test::an_imported_view_*`,
the shell's `sig_imports`.

### Diagnostics

The table knows exactly what is in scope, so an unresolved name gets a
real error, an ambiguous glob names both sources, and `resolve_pure`
logs structural resolution errors before mapping them to `None` so an
ambiguity cannot masquerade as "undefined type".

## What was deleted

The ancestor-module visibility walk; `use`-as-open; the `used`
search-path map and its deferred re-resolution of written use names;
positional `mod` visibility and the gxi ordering rule; the reactive
`Use` node; the "use paths are absolute" fiction (root was just the
last ancestor tried).

Not touched: the node graph, the JIT, module SOURCE loading
(`ModuleResolver`/GRAPHIX_MODPATH — file resolution is orthogonal to
name resolution), the dynamic catch scope.

Not built: `pub use` re-exports.

## The rules in brief

**Module loading** is the `ModuleResolver` trait (`expr/resolver.rs`);
`VfsResolver`/`FilesResolver` are in-core, `NetidxResolver` is in
`graphix-package-sys`. `sys::net` owns its netidx through `NetState` in
`ctx.libstate`; `NetHandles` shares the raw publisher/subscriber between
the loader and `NetState`; unseeded contexts get a process-internal
netidx on demand, so programs that never touch `sys::net` have zero
network. The shell library is netidx-agnostic; the CLI is the
netidx-aware embedder (`ShellBuilder::setup_context`,
`resolver_factories`, `GXHandle::with_ctx`).

- **Module system** (`design/module_system.md`): Rust-2018-style
  `use`; every name arrives by declaration, `use`, or prelude;
  `self`/`super`/`package` roots (`package::` is the registered
  package, else `/`, where a script's top level is in every mode);
  declarations, `let` included, are statement-position only. A module
  with an interface compiles its body with its `mod` statement and
  checks it with the statement (`Module::typecheck0`), in a compile task
  of its own; a run of them checks in parallel, after the statements
  before it. Siblings reach each other only through interfaces: an impl
  a body adds undeclared is hidden from its siblings' checks
  (`Env::hidden_impls`) and seen after them, and a module's check that
  would write a cell created outside the module is refused and the
  write not made (`tvar::decided`; annotate the binding it would
  decide; `design/parallel_compile.md`); a raise of nothing joins no
  handler (`error::join_raised`), and an error the body raises to the
  function around the module, whose throws are a cell only its check
  writes, is refused: catch it inside the module. Direct writes (`<-`)
  and `&mut` are restricted to bindings declared in the same module
  (`node::check_same_module_write`), so cross-module, cross-package, and
  dynamic-import writes require an explicitly exported `&mut` or setter
  function. A job a compile puts on a shared pool runs
  under its spawner's `tvar::TaskContext` (task, level; the thread's
  foreign-write record set aside), never the thread's: a runtime
  compiles on its own pool (`Control::eval_pool`), and a worker blocked
  in a join runs jobs stolen from any of its compiles (`branch::Live`,
  `check_in_tasks`, `fusion::fuse_each`). Every cell of an interface
  `val`'s function type is generic, a constructor trait's element
  included: a call copies it. A `val`'s type variable stands only
  inside function types (a typedef as its expansion; an abstract
  type's parameter is outside), else it is refused: declare the val at
  one type (`Type::variable_outside_functions`). Before a module or
  `.gx`+`.gxi` script compiles, `expr::declared::declare_vals` applies each
  `val` as the annotation on its implementing top-level `let` (builtins,
  matching Graphix lambdas, and monomorphic non-lambda bindings;
  `CompileCtx::declared_returns` omits the `"drop -> 'a"` hint on
  val-supplied return types and `CompileCtx::declared_vals` attaches a
  `Told::over` note on refusal). After the body checks,
  `node/module/sig.rs::check_val` (and `traits.rs::fits_declared` for trait methods)
  confirms through `typ::bounds::fits` that one instance of the
  implementation fits the declaration with the declaration's variables held
  rigid, so an implementation cell no use copies (a written `let`'s, an
  outer binding's, a call result's) may not stand where the declaration has
  a variable a use picks. A val whose type
  holds a variable, its own quantifiers and a typedef's arguments
  included, is generic (`Env::poly_binds`): each read copies it, a
  typedef's arguments as its function types (`Type::scheme_read`).
