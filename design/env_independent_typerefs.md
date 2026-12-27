# Env-independent TypeRefs: carried resolution cells

Status: built 2026-07-14
Pins: `stdlib/graphix-package-gui/src/test/data_table_test.rs` (`empty_table`), `stdlib/graphix-package-gui/src/test/widgets_test.rs` (`context_menu_renders`), `stdlib/graphix-tests/src/lang/fusion_parity.rs`

## The defect

`TypeRef` was `(scope, name, params)` — a *query* evaluated against
whatever env the consumer holds. A retained instance signature outlives
the def env, and later consumers' envs answer the query differently
(transient scopes vanish; a name means different things in different
modules). Static-instance typechecking first bought env-independence by
eagerly expanding every ref into structure, which destroyed
name-compression: at widget-union scale a signature became a tree-sized
type per call site (the 41GB GUI wedge and the exponential `contains`
residual of `type_operation_scaling.md`).

The ruling: resolve the *name once*, while the right env is at hand,
and keep the *structure* lazy.

## The cell

<!-- CR claude for claude: [doc-drift/low] The cell is `Arc<OnceLock<Resolution>>`.
`Resolution` is `Def(TypeDefId, Weak<ResolvedRef>)` or `Trait(TraitId)`, and an unfilled
cell is the open one: there is no `Open` state and no mutex, so "Lock discipline" below
describes nothing in the code (the `OnceLock` is what makes the cell write-once).
`ResolvedRef::def_key` is the definition's monotonic `TypeDefId`, not "the params
allocation of one `TypeDef`" as the "Same definition" section says twice, and the
difference matters because an allocation's address can be reused after a drop. Correct
all four passages. Found by reading; not run. (t-typ-mod-04) -->
`TypeRef.resolved: Arc<Mutex<Resolution>>` (`typ/mod.rs`): `Open`,
`Def(Weak<ResolvedRef>)` or `Trait`. `ResolvedRef` snapshots exactly
what `lookup_ref` reads from the env via `Env::resolve_type_name`: the
def's formal params and constraints, the body
`Type`, the canonical scope, and the def's pos/ori (so `TypeRefSite`
recording survives cache hits). Substitution (`replace_tvars`), the
arity check and constraint registration stay per call — pure given the
snapshot.

Substitution is by name and avoids capture (`typ::tvar::under_quantifiers`).
A function type finds its quantifiers by name (`FnType::each_quantifier`,
a call's fresh quantifiers, the constraint view), and a function type with
quantifiers of its own stands only as a definition's scheme
(`typ::QUANTIFIED_FN`), so what is substituted into one is a trait method's
signature for its impl or a method value: the signature's own quantifiers
there are names like any other, and one named like a variable the
substituted type holds is renamed to the first `'a1`, `'a2`, .. nothing
there holds, through a copy of its cell (`impl<'a> T for Box<'a>` over
`val conv: fn(self, x: 'a) -> 'a`). An abstract type's representation
substitutes the same way. Pins: `lang::traits::method_tvar_named_like_target_tvar`
and its interface twin.

- **Write-once.** Filled on the first successful `lookup_ref`, never
  overwritten: clones share the cell, and refilling would leak one
  context's view into every aliasing type. A name that means a trait (a
  bound) fills the cell with the trait (`Resolution::Trait`) when the
  seed walk reaches it, at a definition's check; session images
  (`REGISTRATION_FORMAT` in `graphix-compiler/src/image/registration.rs`)
  carry that state.
- **Lock discipline.** The snapshot is computed WITHOUT the cell lock
  (resolution re-enters through constraint checking, and `deref_typ`
  holds TVar guards); compute, then lock-check-store.
- **Identity-excluded**, like pos/ori (Eq/Hash/Ord untouched).
  The syntax codec skips the cell: a decoded ref has an empty cell and
  re-resolves in the loading env, which is correct — a packed
  interface's names mean the public view there. A session image carries
  the cell (`image::refcell_len`, `TypeRef`'s `PackTrait` under
  `image::is_encoding`).
- **Params-independent.** The cell caches the NAME resolution, so
  param-substituting rebuilds SHARE it (`TypeRef::with_params`, used by
  normalize/resolve_tvars/union and, load-bearing, by
  `reset_tvars`/`replace_tvars` — the expansion-commit copies in
  `ContainsHist` must keep seeded cells). A scope change changes the
  resolution, so `scope_refs` mints a new cell (`with_scope`), filled
  from the source's cell when that is filled (a filled cell is the
  name's final target, which the new scope may not even reach). The
  field is `pub(in crate::typ)`; outside construction goes through
  `TypeRef::new`/`synthetic`, so a fresh cell is compiler-enforced.
- **Weak, owned by the definition.** A recursive typedef's body
  reaches its own cell once seeded, so a strong cell is a cycle. The
  `TypeDef` holds its `ResolvedRef` (a `std::sync::Arc`, the one
  allocation per definition that every resolution hands out) and a
  cell holds a `Weak`. A cell whose definition is gone, a type that
  outlived the env entry that defined it, is refused by `resolve_in`
  and logged, never re-resolved: the name may mean something else now.
  In an image the definition is an object by identity; a cell met
  while its definition is still decoding takes the `Weak` of an
  `Arc::new_cyclic` under construction, and a dead cell travels dead.
  Pins: `env::test::recursive_typedefs_free_with_their_env`,
  `image::tests::typedef_cells_decode_onto_their_definition`.

## Seeding: lazy, plus one eager pass at the order-correct moment

A fill is correct iff the resolving env already holds the name's FINAL
target. Mid-compile envs are truncated by registration order, so eager
transitive seeding is wrong by construction: seeding a union body when
some earlier walk touches it resolves sibling names too early (a
`` `List(list::List) `` member meaning the tui `list` SUBMODULE's type
captured the list PACKAGE's `List<'a>` during an earlier sibling's def
gate; both a LambdaDef-creation seed and a fill-implies-transitively-
seeded invariant shipped this bug and were removed).

What remains:

1. **Opportunistic fill-on-lookup** (`resolve_in`): fills only the
   looked-up ref, at genuine-use time. Tag discrimination and the
   Ref×Ref name fast paths defer nested expansion until a walk needs
   it, which happens at check time under the full env. Elaboration is
   not under it: an instance elaborates under its definition's env,
   where a type its signature carries in from the caller's scope does
   not resolve by name.
2. **`Env::seed_typedef_refs`** walks every typedef body (and abstract
   rep) through `Type::seed_refs` — a query-style walk with a permanent
   visited set over composite addresses and ref/tvar cells, recursing
   through filled snapshots — at the check's end, before elaboration,
   and again right before fusion. The check's end is the order-correct
   moment: every name's final target is registered. It exists because a
   recursive type's INNER occurrence is reached by no check walk (the
   Ref×Ref fast path answers without expanding), and elaboration (a
   collection instance's prototype call under `/array`, pin
   `lang::types::instance_expands_caller_recursive_typedef`) and fusion
   must expand it env-free. Fusion's pass runs in both modes, so a pass
   the fusion gate owns never changes what the typechecker sees.
3. **`seed_node_types`** fills, at the same moment, the names of every
   node's type outside a definition (a module's statements under the
   module's own env), as `DefTable::record` fills a body's rows at its
   check: a value carries the type it was built at, and `typ::regular`
   keys an abstract value's parameters by the definitions their names
   fill to, so a name written inline in a parameter (`B<[`Nil, `Cons(i64,
   R<i64>)]>`) must be filled where `B<R<i64>>` is. The bodies of the
   definitions the names fill to are the typedef seeder's
   (`Type::seed_names_seen`).

## Block types outlive their block

A typedef a block declares (a `do` block, a function body, a select
arm's body, a catch, a labeled default: a scope whose last component is
generated, `#do12.5~3fa9c2e1b07d`) is in the lexical maps only while its block
compiles, under `with_restored`. A name naming it may be resolved after
that: an instance's body is compiled again and typed from its
definition's rows, with its written annotations open; a default is
compiled at each omitting call; fusion freezes types; a seed walk runs at
the check's end; a value is cast at run time. The late lookup ran in an
env the block was gone from and walked outward, to an outer type of the
same name (a kernel reading `3` as a string), a name a `use` brings, or
nothing.

`Env::block_types` keeps every block typedef findable after its block:

- **By scope and name, held weakly.** A block's scope names one source
  occurrence (where its expression is written, in which load of which
  source: design/program_image.md, Scope names), so an entry means one
  thing from wherever it is reached, cold or restored. Name resolution reads it at a block
  level no lexical map holds, before the level's imports. A typedef a
  module inside a block declares is not registered: the module's scope
  ends in its name, which a reload declares again with other text.
- **A name means the block's type throughout the block.** Before a block's
  statements compile, `Env::open_block` records the names its typedefs
  declare (`Lexical::block_names`, carried by every snapshot taken inside
  the block, a definition's included). At such a level a name the block
  declares and the lexical maps do not hold yet is the block's type all
  the same: the registry's, where an earlier compile declared it, else
  refused with "names the type a later statement of this block declares".
  It is never an outer type of the name, so a function written above
  the declaration and checked at once, its later instances, its rows and a
  late lookup outside the block all read one type. A check that defers
  the name (`TypeRef::names_something`, a typedef body) finds the block's
  type once declared, so `{ let f = |x: i64| { let a: Foo = 42; a + x };
  type Foo = i64; f(1) }` checks, and over an outer `type Foo = string`
  as well, while an outer `L` beside a later `type L = string` makes `let
  b: L = 3` above it a mismatch (pins `lang::block_types::
  block_type_named_above_its_declaration_*`,
  `lang::select::abstract_pattern_renamed_by_a_later_typedef_written`).
  Every reader of a type name takes it from this one lookup
  (`Env::resolve_type_name`): an abstract constructor and pattern through
  `Env::lookup_typedef`, and the visibility of an abstract's definition
  (`Env::abstract_rep`) through the registry at a block level, so `W(v)`,
  `W(p)` and `w.0` in a function above `type W` are the block's `W` (pins
  `lang::block_types::block_abstract_*`).
  Where such a name, written above the declaration, has another meaning
  at the block's level or outside it (an outer type or trait, an
  import), the definition's check warns at the name, naming both
  declarations (`Env::later_block_type_note`, warned by
  `warn_later_block_names` at a body's annotations, type tests, casts,
  `never<T>` and lambda signatures; never in an instance's body: pin
  `lang::block_types::a_later_block_type_beside_another_warns`).
- **A deferred typedef is judged through the registry too.**
  `Env::check_typedef` and `check_typedef_guard` find a block typedef in the
  lexical maps while its block compiles and in the registry after, so a
  function body's `type T = [i64, Zed<T>]` over a `Zed` the module declares
  below is judged at the check's end like a block's (pins
  `lang::types::fn_body_typedef_*`).
- **A module's body and a script are held to the same rule.**
  `Env::open_block` records the names of every statement list's typedefs,
  a module's and a script's too, and a name its module declares below is
  never one a `use` or a prelude brings. A module's typedefs have no
  registry (they stay in the lexical maps, and a definition's snapshot
  taken above the declaration never holds them), so at a module level a
  recorded name the maps do not hold is refused: "names the type a later
  statement of this module declares". A reader that defers the name finds
  the module's type once declared: a `let` annotation, and a typedef body,
  which reads the name as not defined yet, so the shape check stays open
  until the declaration, which then sees every cycle it completes
  (`expansive::definition`), and an alias applied below is one not defined
  above (`through_aliases`). A function above the declaration checks under
  its snapshot and is refused, in its signature and in its body. The note
  is the block's, saying "module" (pins `lang::block_types::module_type_*`,
  `script_type_*`, `lang::types::typedef_names_its_modules_later_type_*`,
  `alias_shadowing_an_import_*`). A module's and a script's names are
  recorded only while their statements compile (`Env::close_block`), and
  in the snapshots taken meanwhile: once compiled, the maps hold every
  type the list declares, and a name they lose is no longer its own. So
  in a script's interface, whose view hides what the script alone
  declares (`Env::interface_view`), such a name is what the interface has
  in view or undefined, and a type deleted with its module leaves its
  name to a glob's other sources and the prelude (pins
  `script_interface::a_scripts_own_type_is_not_its_interfaces`,
  `interface_names_resolve_in_the_interface`,
  `lang::block_types::a_deleted_modules_type_frees_its_name`).
- **A list's declarations are in force throughout it** (Rust's rule,
  Eric 2026-11-24): a `use`, a `type`, a `mod` and a `trait` name what
  they declare above their statement as below it, a name is declared once
  in a list, and an inner scope may shadow an outer one. `let` stays
  ordered, and so does a module: its `mod` stands above what needs its
  names at once (Eric 2026-11-24: reading a module's interface ahead of
  its body is not worth the compiler change, a `mod` goes at the top of
  its file). As built:
  - **Imports.** `compile_block_children` installs every `use` of its list
    before any statement compiles (`module::install_uses`; one whose path
    goes through another's import is installed once that one is, and one
    that cannot be installed yet, a path through a trait the list
    declares, is left to its statement). The statement itself then finds
    its items installed (`resolve_use_item`, `compiled_here`). So every
    reader, a cast and a type test included, reads the import wherever the
    `use` stands. An import pending because its target did not exist yet
    is dropped at the end of the list once it does
    (`module::settle_list_imports`), where a module the list declares for
    itself is in view; what is still pending is the top-level check's.
  - **Once per list.** `Env::import` refuses a second import of a name,
    the same item again included, and a name the list declares as a type
    (`Lexical::block_names`). An implementation reads what its interface
    imports. A `let` rebinds from where it stands, an imported name too.
  - **Types.** `compile_block_children` compiles its list's `type`
    statements before any other, each standing where it is written, so a
    cast, a type test, a parameter, a destructuring `let` and an abstract
    constructor above a declaration read it, as an annotation did, and so
    does a module the list declares above it. A recursive type that passes
    its parameter through an alias the list defines below it is declared
    once the alias is (`AppliedLate`, retried); one whose alias a module
    of the list defines is left to its own statement, below the `mod`. A
    type's body still names a type the list declares below it
    (`Unseen::Later`, which waits).
  - **Modules stay ordered:** a name a `use` imports from a module declared
    below. `Unsettled` records the modules a list has still to compile
    (`Env::open_list`, `settle_statement`), and `Env::resolve_type_name`
    refuses with `ChangesLater` a name whose import finds nothing while its
    module is one of them; a definition's snapshot keeps the record
    (`Lexical::open`). A typedef's body, an annotation and a signature wait
    for the module instead (a typedef's shape stays open until the
    definition that completes it); a statement that needs the type as it
    compiles (a type test, a cast, a `let` that takes it apart, an abstract
    constructor) is refused, naming the `mod` to move up. A trait is
    declared above the statements that name it, since its default bodies
    are values.
  Pins: `lang::types::typedef_above_the_use_*`, `typedef_above_a_glob*`,
  `type_test_above_the_use`, `cast_above_the_use`,
  `destructuring_let_above_*`, `trait_parameter_above_*`,
  `signature_trait_parameter_above_a_glob`,
  `lambda_parameter_above_the_module_*`, `repeated_import_refused`,
  `a_type_and_an_import_of_one_name_in_a_list_refused`;
  `lang::modules::a_let_shadows_an_import_of_its_list`;
  `lang::interfaces::implementation_*_its_interfaces_import*`; the
  module-below refusals `*_between_a_use_and_its_module_refused`,
  `type_test_above_the_module_its_use_imports_from_refused`; for types,
  `lang::block_types::{module,script}_type_in_a_*_above_its_declaration`,
  `lang::types::a_destructure_names_the_type_its_block_declares_below`,
  `alias_below_its_recursive_application`,
  `lang::interfaces::dynamic_sig_import_of_a_type_declared_below`.
- **One source typedef, one definition.** A block compiled again (an
  instance, a default at a call, a runtime bind) declares its typedef
  with the live definition the registry holds, and its `TypeDef` node owns
  that one: two references to one source typedef fill to one definition,
  whichever compile filled them (`same_definition`, `def_key`).
- **Owned while anything names it.** The registry holds a `Weak`; the
  owners are the `TypeDef` node that declared it (imaged with the node)
  and what outlives the node: a definition's `DefTable` owns the
  definitions its rows name, filled at its check (`Type::named_defs`). A
  lookup that meets a dead entry is refused (`type L outlived its
  definition`), never continued outward: outside the block the name may
  mean something else.
- **Global like the import tables.** One registry per runtime, shared by
  every copy of the env (a compile task's, a snapshot). Finding the live
  definition or declaring a new one is one step under the registry's lock
  (`BlockTypes::declare`), so parallel compiles of one block declare one
  definition. `unbind_scope_subtree` leaves them: a check unbinds on
  a copy it then drops, and the shared registry has no copy to restore;
  the check's load names its blocks apart. Dead entries are swept as the
  registry grows. A session image carries the live entries, under the
  scope names it wrote, which a block compiled again after the restore
  spells alike, so it declares the restored definition.
- **Seeded with the rest.** `Env::seed_typedef_refs` seeds the bodies of
  live block typedefs as it does the lexical ones.

With every name findable, the rows of a labeled default are kept whatever
names they hold (`DefTable::record_defaults`), and a definition's rows
are seeded in its own env with the registry and import tables beside it.
Pins: `lang::block_types`, `lang::image::a_restored_block_type_is_found`,
`lang::image::a_restored_block_type_outlives_its_activation`,
`graphix-shell/tests/shell/block_types.rs` (a later REPL input's `type L`;
an earlier input's beside a block's later one; two inputs of one text),
`graphix-shell/tests/shell/block_type_image.rs` (a script run twice with
the cache on).

## Every written name names something

A definition's check (its gate, and each annotated `let` and each
`never<T>` in its body), and each type definition's body, bounds and
representation once every name of its statement list is registered
(`node::defer_typedef_names`, so a later sibling counts), asks of
every name its written types hold, parameters and bounds included,
whether it names something (`TypeRef::names_something`: the
filled cell, a visible typedef, or a trait), without filling a cell. A
name that does not is deferred to the end of the check
(`ExecCtx::pending_names`, `check_pending_names`), where every name is
registered: a `use` an interface defers (a module that imports from a
later sibling) names it by then. Still nothing there is an undefined
type, refused at its annotation, whether or not any relation ever
expands it.

## Same definition

Name equality does not imply same meaning (REPL redefinition,
cross-env views), so the Ref×Ref fast paths ask whether two refs mean
one definition through `TypeRef::same_definition`: two filled cells by
their definition's identity (`ResolvedRef::def_key`), two empty cells
by written scope and name, a filled and an empty one never;
disagreement falls through to the expansion arms. It gates the fast
paths of `contains` (identical params) and `could_match`
(each under equal scope and name: one name over two definitions, a
reload's, is compared by what each means), `union` and
`union_identical` (`setops.rs`: refs to one definition merge or compare
by their params) and `contains`' arm for two applications of one
definition, which compares their arguments, each as the definition's
body meets its parameter (`Type::applications_hold`,
`design/tvar_constraints.md`, Two applications of one definition).
Equal params would decide a cell where the expansion asks less (`T<'c>`
against `T<Any>`, the parameter in a callback's argument, asks nothing
of `'c`), so the order of a function type's positions would decide a
program. Where the arguments cannot stand for the expansions (a
parameter bare in a union, a definition a name it reaches is not yet
defined for) equal arguments holding no open cell are one type, and
anything else is compared by the expansions, as two definitions are
(pins `typ::contains::tests::applications_of_one_definition_compare_by_their_arguments`,
`lang::types::recursive_typedef_instances_over_an_open_cell_agree_with_the_expansion`).

`ResolvedRef::def_key` is the params allocation of one `TypeDef`,
which every cell filled from it shares. A type a module's interface
declares has one definition: the types the interface alone defines are
spliced into the implementation (`expr::resolver::add_interface_modules`),
and the implementation's own definition of one is refused
(`node/module/` `check_redefinition`), except for a type the interface
hides (`type T;`), which the implementation alone defines, as an abstract
with the declared parameters.

`RefHist::ref_id` fills the cell first and derives a ref's identity
from the resolution's definition (`ResolvedRef::def_key`, the params
allocation every cell filled from one `TypeDef` shares) and its
params, so one ref has one identity in a walk and an old-cell ref never
aliases a redefined def's identity. A constructor application and a
hole key on their content like any other type; only a ref unresolvable
in the ambient env has no identity (`None`), and it expands to nothing,
so no walk recurses under that key. The value walks
(`is_a`, casts, typed printing, union flattening) key the path of names
they expand on the same `def_key`.

## Fusion: refs at the freeze boundary

Instance signatures stay ref-compressed, so `Type::Ref` reaches
`freeze_for_abi`/`abi_kind` through raw-frozen node types. Both
classifiers expand through the FILLED cell (`TypeRef::expand_cell` —
env-free substitution of the ref's params into the snapshot body),
`Seen`-guarded like the Abstract arm; an empty cell or a recursive
named type is `None` = de-fuse. The fusion-side `expand_refs`
(`fusion/lowering.rs`; capped, expanding, env-backed) is the pre-pass
for kernel-signature derivation; its Ref arm short-circuits through
cells, so it can no longer run under the wrong env.

## Measurement (debug build, at landing)

- GUI wedge (`empty_table` + `context_menu_renders`): 0.68s with full
  eager instance checking — better than the 0.92s pre-instance-check
  baseline (eager expansion: 2.79s/157MB; unmitigated: 41GB OOM).
- The ~8 GUI interaction tests that hung in `contains`: all pass in
  ~2.3s; the full GUI suite in ~5s. The exponential Set⊇Set walks are
  gone because depth stops at names — the Ref×Ref fast path, the
  `ref_id` expansion memo and `same_content` prune at every named
  level.
