# The type check: bounds

The checker solves by bounds. This is the model and the rules as built; the skill
(`ide/skills/graphix-lang/`) is the author's view of the same rules, and its case lines
are checked by the gate. Rulings behind the rules: `~/ptmp/cr-discuss.md`, D47 to D53.

Pins: `stdlib/graphix-tests/src/lang/{types,select,select_undecided,quantified,traits,repl_inputs,interfaces}.rs`,
`graphix-shell/tests/shell/lsp/`, `graphix-shell/tests/deep_nesting.rs` (cost),
`graphix-fuzz/src/mustreject/` (`design/must_reject.md`).

## The model

**Cells.** A type the program does not write is a cell (`TVar`). A cell holds lower
bounds (what flows into it) and upper bounds (what its uses demand), never a guess. A
relation `a <= b` ("a value of `a` may stand where a `b` is wanted") between a type and a
cell records a bound and passes it on: a new lower bound meets every upper bound and a new
upper bound meets every lower bound (`typ/sub.rs::step`, `Solving::cells`, `arrive`, `record`). Both solver subtyping and decided subtyping share the one engine in `typ/sub.rs` (`SubMode` on `Solving` and `Decided`), with `Solving` delegating pairs that hold no unbound cell to `Decided`.
Open union choices are held rather than eagerly committed on arrival, and pending work
at fixing follows directed dataflow order (cycles of pending uses and ambiguous
multi-member union choices are refused rather than picked arbitrarily), so statement
order does not change the verdict.

**Fixing.** Cells are fixed at each definition's close (`generalize`), in each
instance's own solver, on demand for a waiting use, and at the end of a check
(`Solving::finish`, `fix_scope`, `fix`, `fixed`); a scheme's quantified variables are
never fixed, and a cell in a cycle may be fixed again once its feeder settles
(`fixed_again_after`). Fixing gives a cell the union of its lower bounds, or with none:
for a type-directed cell (`reads_type`: bounded `Concrete` or `Function`), the narrowest
existing demand (or unique union member) its uses ask for; for any other cell, bottom
(`_`). A use
registered on a cell (`Use::Field`, `Index`, `Element`, `Call`, `With`, `Write`,
`Method`, `Select`/`Routed`) runs at every arrival and, if still unmet, at
fixing. A `?` or `$` and a held union choice wait in
`Solving::strips` and `held` and are paid in `fix_scope` (`fix_pending` and `fix_cells`
in two stages: first draining unfed pending uses and non-waiting cells to a fixed point,
then refusing any unblocked ambiguous union choice or directed cycle of pending uses via
`refuse_pending_cycle` before forcing remaining cells). `Number` is a union of numeric
primitives, not a
predicate; `Singleton` is enforced in `fixed`; predicates (`Ordered`, `Discernible`,
`NoError`, `NoFun`, `Function`, `Concrete`, traits) are queued by `fix_cell` and judged in
`judge_cell` from `judge` once every cell of the input is fixed. Type-directed builtins
(`str::parse`, and the json, toml, pack, sqlite and db reads) express their
target-type requirements as `Concrete` constraints so refusals happen at the check
rather than in elaboration, leaving `Apply::typecheck1` to extract the already-decided
type.

**Levels, schemes, instances.** A definition's check runs one level deeper than its
surroundings. Closing it (`Solving::generalize`) quantifies the cells its type reaches,
along with own cells fed by scheme variables, through a bound (`quantify_fed`) or a
waiting select (`quantify_selected`), and cells an instance needs its own copy of
(`instances_own`), promotes cells fed by outer bindings to the enclosing level
(`given_late`, `produced_from_outside`), leaves open cells reaching a cell decided later
(`held_back`), and fixes the rest. A read of a generic binding copies the scheme
(`instantiate_into`, `copy_in`): each variable's copy takes copies of its bounds and of
what the definition left to each instance (`Left`: `Held`, `Single`, `Waiting`,
`Compared`, `Asked`). A bound is kept by the deeper of its two sides; a type too deep
for a cell is copied out to the cell's level first (`extrude`).

**A declared variable.** A variable a definition writes, in its header (`'a: B |..|`)
or bare in a position (`|x: 'a|`), is one type each call picks, and its bound is exactly
what is written for it, `Any` where nothing is. It is rigid while the body is checked:
the body may relate it only to itself, to its bound and to what holds it, and asks no
predicate of it the bound does not imply, `Singleton` included (`Solving::relate_in`,
`TVar::add_body_bound`). A refusal names what to write: "the body needs 'a within
Number + Singleton, which the signature does not declare: write 'a: Number +
Singleton" (`TVar::undeclared_bound`, `undeclared_needs`). Where one type is asked, a
declared variable beside another type is refused in the definition, since a call picks
the variable (`Solving::one_at_every_call`). A predicate over data that holds declared
variables is judged by their bounds (`Solving::hold_declared`), and a cell demanded as
one declared variable hands it every predicate asked of the cell (`Solving::fixed`). A
typedef the signature applies writes its parameter's bound for the variable it is
applied to, alone or as a member of a union (`bounds::bounded_by_names`, before the
body is checked and in `bounds::fits`). Inference is for what is left unwritten: an
untyped parameter's bound is what its body needs.

**Unions.** A value two members of a union could take — or an open-feeder value
against a union with a variable member, or any check inside a trial (`attempts > 0`) —
is held until something decides (`below_union`, `held`); a member that can never take
it is out at once. At an input's end (`fix_scope`), if one member uniquely holds the
value (or one open member remains beside decided ones) it goes there; if more than one
member could still take it, the choice is refused (`refuse_pending_cycle`); an open
member something else decided is fixed first and takes no other type.

**Selects.** A select registers its arms on its scrutinee (`bounds::select`). Each value
that reaches the scrutinee is routed down the arms (`select_route`, `route_reach`,
`route_in`): an arm takes the part its pattern admits and passes on the rest, a name is
bound to the union of the parts that reach it, and what no arm takes is a missing case
(formatted from the `Rem` remainder by `Rem::format_missing`). A number or string literal
and a guarded arm remove nothing from what is passed on; array/list patterns whose
element patterns are all irrefutable track remaining lengths (`Rem::Lengths`), while
refutable element patterns leave their lengths uncovered. With no arm that takes
everything the arms bound the
scrutinee. Dead arms are judged at the end, over everything that was routed
(`dead_arms`). A pair of typedef names met again inside its own walk shares no value
until the walk shows one (`Walks`): values are finite.

**Inputs.** A REPL input, a script and a dynamic module's load are each checked alone,
and every cell an input makes (other than a scheme's quantified variables, which
`settle_input` skips) is fixed at its end (`CellFact::Settled`). A later input relates to
what an earlier one left as to any decided type.

**Where a refusal is.** `Node::typecheck0` marks the expression being checked
(`bounds::Site`). A refusal found later (fixing a cell, routing a value that arrived
after its select was checked, judging an instance's select) is placed where the cell
was first bounded, at the select, or at the use that made the instance.

**Interfaces and traits.** An implementation is held to a declared signature by one
instance of it fitting the declaration with the declaration's variables as constants
(`bounds::fits`): it may take more and give less.

## Rules

Each line is `ok PROGRAM` or `no "text" PROGRAM`, as `--check` judges it.

### Bindings

| rule | where |
|---|---|
| an unannotated binding is the union of what is written to it | `Solving::fixed` |
| an annotation is the binding's type, and a wider write names the union to declare | `node/bind.rs`, `Connect` |
| a destructuring `let`'s annotation gives each name its part, as a bound above and below: no write widens one. A bare variable writes no part | `Solving::select_route_at`, `destructure_let` |
| a use decides nothing | `Solving::arrive` |
| a value a type-directed operation makes takes its type from what is asked of it | `Solving::fixed` (`made_by_type`) |
| what is asked of it through a generic function is what is asked of the instance's own cells, however many functions the program put between: the type of an argument beside it is asked only where nothing else is, and only through a parameter that may hold more than the variable (`['a, null]`) | `Solving::upper_demand`, `Known::copied` |
| a cell the value passed as open on its way to what is asked, and that was decided meanwhile, asks its type too, so the value is all that every cell above it takes | `Solving::upper_demand` |

```graphix,cases
ok let mut x = never(); x <- 1; x <- "s"; x
no "i64 does not contain string" let mut x = never(); x <- 1; x <- "s"; let y: i64 = x; y
no "declare x: [i64, string]" let mut x: i64 = 0; x <- "s"; x
no "i64 does not contain string" let mut (a, b): (i64, i64) = (1, 2); a <- "s"; a
no "i64 does not contain string" let mut {x}: {x: i64} = {x: 1}; let r = &mut x; *r <- "s"; x
ok let mut (a, b): ([i64, string], i64) = (1, 2); a <- "s"; a
ok let (a, b): 'x = any((1, 2), ("s", 3)); a
ok let v: i64 = str::parse("1")$; v
ok let w = |x, y| opt::or_default(x, y); let v: Array<[i64, null]> = w(json::read("null")$, [1]); v
ok let w = |x, y| opt::or_default(x, y); w(str::parse("1")$, 0) + 1
no "JsonData refuses" let w = |x, y| opt::or_default(x, y); let v: [i64, string] = w(json::read("1")$, 1); v
no "must be known here" let f = |x: 'a, y: 'a| -> 'a y; f(str::parse("1"), 1)
no "the type [null, _] must be fully known here" opt::is_some(json::read("1")$)
ok let f = |x: ['a, 'b], y: 'a| -> 'a y; let v = str::parse("3")$; let r = f(v, 1); let s: f64 = v; r
```

### Functions

| rule | where |
|---|---|
| a function is generic where a binding names it; each read is an instance | `node/bind.rs` (`Held`), `Solving::generalize` |
| anything else is one instance, whose variables all its uses decide between them | `Solving::fixed` |
| a call's arguments of one variable widen it; a bound refuses | `Solving::call_at` |
| arithmetic takes one numeric type, judged at each instance | `node/op.rs` (`arith_rule`), `Left::Single` |
| a comparison takes operands where one's type holds the other's; any two numbers order | `node/op.rs`, `Left::Compared` |
| a comparison no instance can satisfy is refused where its definition closes, called or not: operands made of declared variables alone are what the signature says of them, and two constructors of different kinds (a reference and a function, a number and an abstract type) hold one another whatever is under them | `Solving::judge_declared`, `bounds::kinds_apart` |
| a comparison is each instance's to judge where an operand holds a cell an instance copies, or is a cell of the definition that waits on a variable of its scheme (an operand bound by a `let` first): the verdict is the same written in place or bound | `Solving::generalize` |
| a variable a definition writes is rigid in its body, and its bound is exactly what is written (`Any` if nothing) | `node/lambda/gate.rs` (`DefGate`), `Solving::relate_in` |
| every variable a definition writes as its own, in its header or bare in its signature, is its scheme's once its check closes, so a call of a lambda where it is written copies it as a call by name does; one of a definition around it stays that definition's | `node/lambda/gate.rs` (`DefGate::open`, `DefGate::close`), `Solving::own` |
| one type is asked of a declared variable only where it declares `Singleton`, and never beside another type | `Solving::one_at_every_call` |
| an instance's variable that nothing meets is bottom | `Known::copied` |
| `Function` is judged by shape where the value arrives | `Solving::relate_in` |
| a let a block writes is one value, which every instance of what the block defines shares | `node/bind.rs` (`binds_definition`, `outside_parts`) |
| a part of a definition's value that is computed once (a call among data that holds a function, a statement of a function-giving block) is compiled and checked at the level around the outermost definition it is a part of: its cells are no scheme's, so a read nothing asks a type of is refused there as anywhere | `node/bind.rs` (`Defining::around`, `Bind::outside`), `Node::typecheck0` |
| an open cell that flows into a cell fixed before it holds that cell, not its type: a type is asked of it only where one is asked of the cell it flows into, never by what else flowed there | `Solving::fix_cell`, `Solving::asked_of_above` |
| an argument that is no value says nothing of its parameter: the instance keeps the definition's own type for it (a callback's, which a collection is built from) | `CallSite::instance_signature` |
| a function no binding names is checked at the level it was compiled at: one written in a statement that a function-giving block runs once belongs to the level around the block | `node/lambda/` (`Lambda::around`, `DefGate::open`) |
| a function held as a function type is called as that type lists its arguments; a variadic one is called as one wherever its own type reaches the call | `Solving::fn_below`, `Use::Call` |
| `?` and `$` take the errors off their operand, or with none the null, and it holds one of the two; over an operand no value reaches there is nothing to take, and a `?` raises nothing. `ErrChain` is a plain nominal covariant typedef: `?` extends an existing `ErrChain` only when its error operand is visibly typed `ErrChain<..>`, and wraps any other error (including a structural lookalike or an opaque type variable) | `bounds::strip`, `typ/ops.rs` (`chain_error_type`), `bounds::Taken` |
| a handler nothing raises to takes its type from what it is used as, which need hold no error; a seq's own handler in a function called under one has nothing to rethrow, and its instance judges no `?` of it | `Qop::typecheck0_instance` |
| a constructor trait requires a single concrete type constructor; a union of applications such as `[Array<i64>, Array<Array<i64>>]` is refused | `bounds/uses.rs` (`Use::Method`), `node/traits.rs` (`receiver_constructor`) |
| an impl in a labeled argument's default is refused where the function is defined: the default compiles at every call that leaves the label out | `node/traits.rs` (`impl_outside_defaults`) |
| what a `?` or a `$` leaves a variable of a closing scheme, and what a `?` raises to one, is the scheme's too: a function returning a typed read through one is as generic in it as one returning the read's result whole, and each call decides it. What it leaves any other cell is the definition's own, whatever that cell reaches | `Solving::stripped` |
| a `?` or a `$` whose operand is not decided when a scheme closes is paid there by the operand's shape: the types that reach it through the definition's cells, and a variable of a called function's signature as itself (`opt::or(a, b)$` takes the null off `['a, null]`). It fixes nothing, so it does not wait for a select over a parameter, which each instance decides. For `$` when an error member is already present beside an unannotated parameter's cell (e.g. `{ let t = xs[0]; t }$`, matching `xs[0]$`), local non-signature cells unpack so the error is stripped while the parameter cell stands for itself; `?`, null-stripping beside an unannotated parameter, and any variable that itself holds what is taken are refused | `Solving::fix_pending`, `given_by_instances`, `bounds::shaped` |
| every instance takes off what its definition's check decided a `?` or a `$` takes: an instance's own operand may hold an error where the definition took a null, and that error is a value there | `bounds::Taken`, `node/error.rs` (`QopTakes`) |
| a union, written out or named (`Option<'b>`), that flows into an open cell and holds a variable is each of its members flowing in, so each variable of it feeds the cell: a cell of a scheme that such a union reaches is the scheme's, and each instance has its own. A union whose only variables an operation reads the type of (`reads_type`) stays whole, since what is asked of it is asked of the read. A cell that what a paid `?` or `$` leaves reaches is the scheme's too, before any of them is fixed | `Solving::handle_cells`, `Solving::quantify_fed`, `Solving::quantify_paid` |
| a let of a block that ends in a generic name, or of a sample of one, names that name's instance, closed as the let's own scheme: the cell the read was compiled as is the instance | `Solving::name_as` |
| a variable's twin at a shallower level asks nothing of it: a `Concrete` variable is "asked" only by a type, or by a cell that is not its own twin | `Solving::type_asked` |
| a named `let f = \|..\| ..` that captures an outer binding with an open cell is monomorphized when unannotated, or refused when explicitly generic (annotate the captured binding); already-decided unwritten outer bindings are settled on demand so schemes stay closed | `node/bind.rs`, `node/lambda/gate.rs` (`open_outer_capture`), `bounds/fix.rs` (`try_settle_captured`) |
| an order asked of a function is refused where the definition asking it closes, called or not | `Solving::generalize` (`hold_shape`) |
| a cell of a definition that a variable of its scheme flows into (a call's cell in a function inside it) is the scheme's too, so each instance has its own | `Solving::quantify_fed` |
| a cell a definition leaves undecided that must be one type is left to its instances only where it reaches a variable of its scheme; one that waits on a cell of the code around (arithmetic over an outer function's parameter) is left by the definition around whose variable it reaches | `Solving::generalize` |
| an empty cell nothing flows into stays bottom (`_`) unless it carries `Concrete` or `Function` (`reads_type`): type-directed empty cells take the narrowest existing demand (or unique union member) above them (narrowed by `NoError` via `within_no_error`), while all other empty cells fix to bottom (`⊥ <: T`) | `Solving::fixed`, `bounds::reads_type`, `bounds::within_no_error` |
| what a select binds and any local open cells in its waiting scrutinees (including `&mut` targets) are each instance's where the value it waits on is decided by a variable of the scheme, as is every cell those bindings flow into, through as many selects as the value passes: a value goes through a select as it does through a bound, and none of these cells is fixed at the end of the input; the wait is left to every variable the value reaches, so an instance has these cells and what else is asked of them. In the closing definition, `&mut`-carrying pattern positions untouched by the undecided part are bound so writes through them count there | `Solving::quantify_selected`, `Solving::quantify_fed`, `Solving::bind_untouched_select_parts` |
| two selects left waiting are one only where they bind the same cells: two calls of a function wait at one place, may wait on one value, and give each its own result | `Left::same` (`Template::same_select`) |
| the simplification of a definition's type makes two cells one only where they hold the same values in every instance: each flows into the other, one takes only what the other does, or the same cells flow into both, the same reads give to them and their lower bounds are the same. A cell the rest of the check names stays, and a parameter and a result stay two | `Solving::contract` (`bounds/contract.rs`: `Flows::cycles`, `chains`, `twins`; `Pins`) |
| two reads of a definition (a field, an element, a call, an update, a select, the parts of a type above a cell) give the same only where they do the same with the same types and all that either takes is the same, cells already found to be one counted as one (so two equal chains of reads become one at once): of `f0(f0(x))`, where an arm of `f0` gives `x`, both selects take `x` and the outer one alone takes what the inner one gives, so as one they would give the inner one's bindings its own result | `Read::alike` |
| a type-directed cell nothing flows into is no type where the type demanded of it holds a cell it flows into: fixed at that type it would hold itself | `Solving::fixed`, `bounds::takes` |
| the type a type-directed cell is decided at flows on into the cells above it, as the type of a value does, so a loop a read starts holds it all the way round | `Solving::fix_cell`, `lang::cr_bounds_fix::typed_read_that_starts_a_loop` |
| a type-directed cell nothing flows into that is asked for as one declared variable of a definition is that variable where the variable's own bounds hold whatever else is asked of the cell: the result of `math::zero()` used as a function's `'a: Number + Singleton` is `'a`, each instance's own type, where the cell's bound `Number` alone made it `Number`, which no declared variable takes | `Solving::fixed` (`as_declared`) |
| the types demanded of a type-directed cell nothing flows into are met by picking an existing demand (or unique member of a union demand) that every other demand holds, one with no open cell, and a member of one, before one that has any: `[Array<Row>, null]` and `Array<'a>` meet in `Array<Row>`, while `['a, null]` alone is undecided, never `null` | `Solving::meet` |
| a cell that flows into a deeper cell held to one type is held to one type too: a bound is kept by the deeper side, so the shallower cell keeps the types the deeper one is held to and not the cell. With nothing flowing into it it is no type, where fixed at those types it would flow on as a value of each; given two, it is refused whether they come before the deeper cell's definition or after | `Solving::arrive` |
| a type with a part nothing reaches (a tuple, struct or variant holding bottom) is judged by its shape in every relation, the part fitting any type as bottom does: the check and the build hold it alike, written in place or bound first. A select routes such a type down no arm, so what its arms' tests admit judges its shape where it is routed, as the bound they put on a scrutinee nothing has decided does | `Solving::select_shape`, `bounds::admitted` |
| a type-directed cell fixed by what is asked of it holds that type for the cells fixed after it, and `fix_cells` fixes constraining flowing cells (`singleton`), then `reads_type` empty cells, whose type goes to the open member of a union that has room for it before the rest are fixed, then remaining flowing and empty cells; `Solving::fixed` walks upward through open undecided cells without forcing sibling lower bounds. A cell nothing decided while a cell that flows into it was being fixed around it is fixed again once that cell is, and asks nothing of it meanwhile | `Solving::settled`, `Solving::fix_cells`, `Solving::fixed`, `Solving::fix_cell` |
| a scheme's variable no instance could change is copied as its value, the union of what flows into it and into each cell it holds as a bound: a cell that closed before a shallower one took its type holds that one as a bound and was given nothing since | `Solving::copy_frozen`, `bounds::frozen` |
| a write through a reference takes its shape from a writable reference asked of the cell, never from a read-only one: a read of `*r` asks only that `r` be a reference, so a parameter read and written through is each call's reference | `Use::Write`, `Solving::apply_use` |
| a writable place through a dereference (`&mut (*r)[i]`, `&mut *r`) writes through `r`: what `*r` reads is written back whole, so the place's root is exactly `r`'s referent and `r` is writable | `node/place.rs` (`ByRef::typecheck0_with`) |
| the last fixing round is repeated while it fixes something: a cell it fixes may give a waiting select its value, and the select a cell its first bound | `Solving::fix_scope` |
| at an input's end every scheme has closed: a cell that reaches a scheme's variable (a value a named function reads) waits for nothing, and is fixed in order with the rest, so a use waiting on it is paid | `bounds::later`, `Solving::fixable` |
| every return-position `Concrete` or `Function` cell instantiated from a scheme is marked made (`mark_return_reads_type`) and refused at `Solving::finish` if it fixes to bottom, regardless of whether its binding survives | `Solving::mark_return_reads_type`, `Solving::judge_cell` |
| a waiting use (a held choice, a select, a `?` or `$`) is paid in directed dataflow order (`!fed_by` over forward `pending_reaches`) in a two-stage fixpoint; unblocked ambiguous multi-member union choices and directed cycles of pending uses are refused at `last`, with the place of each use in the cycle | `Solving::fix_scope`, `fix_pending`, `pending_reaches`, `refuse_pending_cycle` |
| distinct recursive typedefs whose bodies are identical (at any polarity) or disjoint-head strict-subset unions (at covariant self-reference polarity) compare by parameter variance instead of unfolding; divergent recursive pairs hit a per-`(def_a, def_b)` `WALK_PAIRS` expansion cap rather than exhausting memory | `variance::bodies_embed`, `Solving::unfolded`, `Holds::expanded` |
| type-mismatch refusals print generated open cells at their lower bounds while keeping user-written variable names intact | `Solving::at_lower_bound`, `Solving::unfolded` |
| refutable or shape-mismatched `let` destructuring patterns report `let pattern {written} does not match {type}` (preserving written patterns across generic instances) | `node/pattern/compile.rs` (`destructure_let`), `Solving::destructure_written` |
| a labeled default is compiled under its definition's own share, at every call that omits it: what the compile rewrites in it (a seq, a trait method named as a value) is the rewrite the check typed | `LambdaDef::in_signature`, `InstanceTypes::of_default` |

```graphix,cases
ok let f = |x| x; (f(1), f("s"))
ok let mk = |z| |x| x; let h = mk(0); (h(1), h("s"))
no "cannot compute with [i64, f64]" let mk = |z| |x| x + x; let h = mk(0); (h(1), h(1.5))
ok let f = |x: 'a, y: 'a| -> 'a x; f(1, "s")
no "Number does not contain string" let f = 'a: Number |x: 'a| -> 'a x; f("s")
no "cannot compute with [i64, f64]" let f = |x, y| x + y; f(1, 2.5)
no "write 'a: Number + Singleton" let f = |x: 'a, y: 'a| x + y; f(1, 2)
no "write 'a: Number + Singleton" let f = 'a: Number |x: 'a, y: 'a| x + y; f(1, 2)
ok let f = 'a: Number + Singleton |x: 'a, y: 'a| x + y; f(1, 2)
no "write 'c: i64" let g = |x: i64| x; let f = |y: 'c| g(y); f(1)
no "must be one type, but the declared variable 'a may differ" let f = 'a: Number + Singleton |x: 'a| x + 1; f(1)
no "add Discernible to the bound of 'a" let f = 'a: Any |x: 'a, y: 'a| (x, 1) == (y, 1); f(1, 2)
ok let x: [i64, null] = 3; x == 3
no "cannot compare i64 with string" 1 == "b"
ok 1 < 2.5
no "add Discernible to the bound of 'a" let f = 'a: Any |x: 'a, y: 'a| x == y; f(1, 2)
ok let f = |g: fn(x: 'a) -> i64, h: fn(x: 'a) -> i64| 0; f(|x: i64| 0, |x: null| 0)
no "it has a defaulted label" queuefn(#clock: never(), |#scale: i64 = 10, x: i64| -> i64 x * scale)(5)
no "u64 does not contain string" let f = { let mut tm = |x| x; let r = &mut tm; *r <- |x: u64| x + u64:1; tm }; f("s")
ok let f = { let mut acc = []; |x| { acc <- array::push(acc, x); acc } }; (f(1), f("s"))
no "a variadic function where one of 1 arguments is wanted" let f: fn(x: i64) -> i64 = all; f(1)
ok let s = {f: all}; s.f(2, 2)
no "it has no error and no null" let x = 1; x$
ok let x: Any = 1; x$
no "i64 does not contain string" let mut v = {a: 0}; let f = |x: i64| v.a; let t: i64 = f(1); v <- {a: "s"}; t
no "null does not contain i64" let v = 0; let f = |x: i64| (v +? x)$; let t: null = f(1); t
ok let v = {a: 0}; let f = |x| (x, v.a); (f(1), f("s"))
no "functions have no order" let ge = |p| p >= |n| n; 1
ok let h = { array::map([0], |x| |y| true); |n| n }; (h(1), h("s"))
no "must be a function here" let t = |x| [queuefn, x]; array::flat_map([1], t)
ok let f = |x| { let z = [x]; let g = |y: i64| array::len(z); g(0) }; (f(3), f("s"))
ok let second = |xs| xs[1]$; let a: Array<string> = array::map(never(), second); a
ok let f = |#k: i64 = seq 0 { 5 }, y| (k, y); f("s")
ok let v = {a: 1 + 1, b: 2}; let r = select v { {b: q, ..} => q }; let f = |x: i64| v.a; (r, f(0))
ok let g = { let f = (array::map(["a", "bb"], |s| s), |z| z); f }; (g.0, g.1(1), g.1("s"))
no "must be known here" let a = [|x| x, json::read("1")]; [a, -1, str::len]
no "must be known here" let x = json::read("true")$; let f = |q| { let arr = [false, x]; 0 }; f(0)
ok let x = json::read("true")$; let f = |q| { let arr: Array<bool> = [false, x]; arr[1]$ }; f(0)
no "neither type holds the other" let pick = |a| &a == |x: i64| -> i64 1; 0
no "cannot compare Option<'a> with i64" let f = 'a: Discernible |o: Option<'a>| o == 0; 0
ok let f = 'a: Discernible |o: ['a, null], v: 'a| select o { null => false, x => x == v }; f(1, 1)
ok let c = ["a", "b"]; let r = Collection::fold(c, 0, never()); 0
ok type T0 = Any; let n: T0 = 1; let m = {n => 1, |k| k * 2 => 2}; map::len(m)
ok let x = never(); let a = ([x, [x, 1]], 2 - { let t = x; t }); 0
ok let x = never(); let y: i64 = x; let z: string = x; 0
ok let f = 'b: Number, 'c: string |x0: 'c, x1: 'b| 0; let v = never(); f(v, v)
ok (|v| -> [i64, Error<`Oops>] select v { 1 => error(`Oops), _ => v }); 0
ok let a = []; let b: Array<i64> = a; array::len(array::push(a, "s"))
ok let a = []; let b: Array<i64> = a; let c: Array<string> = a; 0
ok let a = never(); let g = |x: i64| a; array::find_map(a, g); 0
ok let v = never(); let g = |o: Option<'a>| 0; (g(v), str::len(v)); 0
ok let v = never(); let g = |o: [i64, null]| 0; (g(v), str::len(v)); 0
ok let x = never(); let f = |i| array::map([0, x], |j| x); let r = array::map([2], f); 1
ok let s = json::read("1")$; let u = { let t = s; t } + 1; (u, once(s))
no "i64 does not contain string" let k = |p: {f: fn(x: i64) -> i64}| 0; let s = {f: |x| x}; let t = {a: s, b: seqq 1 { k(s) }}; t.a.f("x")
ok let t = |k: i64| str::parse("[k]")$; let a: i64 = t(1); let b: f64 = t(2); (a, b)
no "must be known here" let t = |k: i64| str::parse("[k]")$; t(0)
no "i64 does not contain string" let f = |x| x; let g = { 0; f }; let a = g(1); let b = g("s"); a + 1
ok let f = |x| x; let c = 1; let g = c ~ f; let a = g(1); let b = g("s"); a + 1
no "must be known here" let r = { let f = (1, |k: i64| str::parse("[k]")); 0; f }; r
no "must be known here" let r = { 0; (1, |k: i64| str::parse("[k]")) }; r
ok let f = 'a: Concrete |g: fn(v: 'a) -> i64| 0; let h = [list::nil, &[f]]; 0
no "must be known here" let f = 'a: Concrete |g: fn(v: 'a) -> i64| 0; let h = (list::nil, &[f]); (*(h.1))[0]$(|v| 0)
ok let f = |v| { let r = cast<{ x: i64 }>({ x: 1 }); r$.x }; f(0)
ok let mut got = never(); catch(e) got <- select e.0.error { `E(n) => n }; (|x| error(`E(x))?)(7); got
no "cannot compute with [i64, f64]" let f = |a| { let g = |x| { let rec s = |n| select n { 0 => 0, _ => s(n - a) }; s(3) }; g(0) }; f(1.0)
ok let f = |a| { let g = |x| { let rec s = |n| select n { 0 => 0, _ => s(n - a) }; s(3) }; g(0) }; f(1)
ok |x| [x, cast<string>(x), |acc, (k, v)| map::insert(acc, k, x)]; 100
ok let v0 = (cast<i64>(1)$, 1); let v1 = select v0 { (2, 1) => 1.0, (_, v3) => 2.5 }; let tm = |v2| v0.0; tm(0)
ok let mut err0: Error<ErrChain<`A(string)>> = never(); catch(e) err0 <- e; catch(e) e?; 10
ok let ka = |s| { let f = |x: [i64, 'a]| -> [i64, 'a] x; let r = f(s); "[r]" }; (ka("abc"), ka(1.5))
ok let v1 = [&"a"]; let v4 = |v5: i64| { let t = v1[-1]; *(t$) }; let s: string = v4(1); s
no "i64 does not contain string" let v1 = [&"a"]; let v4 = |v5: i64| { let t = v1[-1]; *(t$) }; let s: i64 = v4(1); s
no "i64 does not contain string" let v1 = [{x: "a"}]; let v4 = |v5: i64| { let t = v1[-1]; (t$).x }; let s: i64 = v4(1); s
no "i64 does not contain string" let fs = [|x: i64| x + 1]; let v4 = |a| { let t = fs[0]; (t$)(a) }; v4("s")
ok let f = |x| [<1>] == { let t = [<x>]; t }; (f(1), f(2))
no "cannot compare List<i64> with List<string>" let f = |x| [<1>] == { let t = [<x>]; t }; f("a")
ok let f = |x, y| cast<[i64, duration]>("3.0")$ == { let t = [<0, x>]; t }; 1
ok let x = never(); type T = [i64, null]; let p: T = x; let r = [10, 20][-x]$; 3
ok let x = never(); type T = [string, null]; let p: T = x; let r = [10, 20][-x]$; 3
no "nothing matches `Done(_)" let s = select { let t = `Done({ 1; 0; }); t } { error as e => 1, null as _ => 2 }; 5
no "nothing matches `Done(_)" let s = select `Done({ 1; 0; }) { error as e => 1, null as _ => 2 }; 5
ok let s = select { let t = `Done({ 1; 0; }); t } { `Done(x) => 1, null as _ => 2 }; 5
ok let s = select `Done({ 1; 0; }) { `Done(x) => 1, null as _ => 2 }; 5
no "nothing matches `Done(i64)" select { let t = `Done(0); t } { error as e => 1, null as _ => 2 }
no "string does not contain (i64, _)" let n = str::len((5, never())); 3
ok let x: (i64, string) = (5, never()); 3
no "nothing matches { bar: i64, baz: _ }" let f = |{ bar, baz: _, foo: _ }| 0; f({ bar: 0, baz: never() })
no "{ f: _, g: i64 } does not contain i64" let f = ({ f: never(), g: 1 }) + 1; 0
no "i64 does not contain { f: _, g: i64 }" let s = { f: never(), g: 1 }; let f = s + 1; 0
no "string does not contain (i64, i64)" str::len((5, 6))
ok let y = never(); let t = |x| x + y; let m = t; 42
ok let y = array::iter(never()); let t = |x| x + y; let m = { let z = 1; { let q = t; q } }; 42
no "f64 does not contain i64" let y = never(); let t = |x| x + y; let m = t; (m(1), y + 2.0)
no "cannot compute with [i64, f64]" let y = never(); let t = |x| x + y; let m = t; (m(1), m(2.0))
no "cannot compute with [i64, f64]" let mut y = never(); let t = |x| x + y; y <- 1; y <- 2.5; 0
ok let y = array::iter(never()); let t = |x| x + y; let m = array::map([1], y); 42
ok let y = array::iter(never()); let m = array::map([1], y); let t = |x| x + y; 42
no "does not contain i64" let y = array::iter(never()); let m = array::map([1], y); let t = |x| x + y; t(1)
ok let t = |x| { let g = |z| z + x; x(1) }; 42
no "does not contain i64" let t = |x| { let g = |z| z + x; x(1) }; t(1)
ok let f = |acc, v| select { let t = v; t } % 2 { 0 => v, _ => acc }; let m = { let z = 1; { let q = f; q } }; 7
ok let rec f = |x: i64| select x > 5 { true => (|v| f(v))(x - 1), false => x }; f(8)
no "i64 does not contain string" let mut a: Array<i64> = [10, 20]; let r = &mut a; let s = &mut (*r)[0]; *s <- "kiwi"; a
no "can't write through a read-only reference" let a: i64 = 1; let r = &a; let s = &mut *r; *s <- 2; a
ok let mut a = 1; let f = |r| { *r <- 5; *r }; f(&mut a)
no "can't write through a read-only reference" let a: Array<i64> = [1]; let f = |r| { let s = &mut (*r)[0]; *s <- 5 }; f(&a); a
ok let inner = |x: i64| -> i64 seq let a = x { a + 1 }; let relay = |x: i64| { let mut r = 0; catch(e) r <- e; inner(x) }; relay(1)
no "a constructor trait requires one type constructor" let y: [Array<i64>, Array<Array<i64>>] = [[1], [2, 3]]; Collection::fold(y, 0, |acc, x| acc + 1)
no "is in a labeled argument's default" let f = |#foo: i64 = { type Tag = Abstract<string>; impl Cast for Tag; 1 }, x| foo; (f(1), f(2))
```

### Select

| rule | where |
|---|---|
| a select over a value not decided where it stands is judged against what the value turns out to be | `Solving::select_waiting` |
| over an unannotated parameter the arms say what a call may pass, refused at the call | `node/select.rs` (`check_by_bounds`), `select_route` |
| a name is the union of the parts that reach its arm | `bounds/select/route.rs` (`route_in`) |
| a partial struct pattern takes every member that has its fields | `bounds/select/route.rs` (`route_in`) |
| an arm nothing reaches is refused, over an undecided parameter too | `Solving::dead_arms` |
| a written test cannot name a declared type variable | `bounds/select/mod.rs` (`Solving::tested`) |
| no arm tells apart two types of one runtime form | `Type::rep_collision` |

```graphix,cases
ok let f = |x| select (x, 0) { (`J, _) => 1, (`M, _) => 2 }; f(`M)
no "missing match cases: nothing matches (`K, i64)" let f = |x| select (x, 0) { (`J, _) => 1, (`M, _) => 2 }; f(`K)
ok let a: [{a: i64, x: i64}, {x: i64, z: i64}] = {a: 1, x: 2}; select a { {x, ..} => x + 1 }
no "pattern 5 will never match" let f = |x| select x { _ => 3, 5 => 1 }; f(5)
no "will never match" let mut x = never(); let y = select x { null as _ => 0, i64 as i => i }; x <- 1; y
no "Number does not contain Any" |x: Any| select x { (a, b) => a + b + 1, _ => 0 }
```

### Unions, traits and interfaces

| rule | where |
|---|---|
| a value two undecided members could take is held; one nothing decides is refused | `Solving::below_union`, `fix_scope` |
| an update of a union of records is one record for each member, so what the fields say of each other is kept (`lang::cr_bounds_fix::updates_keep_records_apart_at_any_count`). A chain of conditional updates makes a product of what each writes: past 32 records of one kind in one place, one record stands for those, each field the union of theirs. A kind is the tags of the record the updates started from, so records with different tags are never joined below 256 kinds; naming the union on a `let` between two updates starts a new count (`bounds::uses`, `struct_with_many_field_updates_collapses_linearly`) | `Solving::apply_with_record` |
| a trait dispatch over a union tests each member; a folded member no impl holds whole is taken apart | `Type::dispatch_members_of` |
| a method or a val is held to its declaration by one instance fitting it, the declaration's variables constants | `bounds::fits`, `node/traits.rs`, `node/module/` |

```graphix,cases
no "the implementation requires ['a, `X] to be NoError" trait T { val m: fn(self, x: ['a, `X]) -> i64 }; impl T for i64 { let m = 'q: NoError |s, x: 'q| -> i64 0 }; T::m(1, error(`E))
ok trait T { val m: fn(self, x: 'a) -> 'a }; impl T for i64 { let rec m = |s, x| select s { 0 => x, n => m(n - 1, x) } }; (T::m(2, 3), T::m(1, "a"))
```

## Cost

The check must stay instant. A walk over a type meets each shared part once (a type is
a graph: `map_cells_in`, `map_parts`, `negative_cells` keep what they have met), and a
part that comes out of a walk as it went in is the part itself, so sharing survives.
Budgets: `graphix-shell/tests/deep_nesting.rs`, `lang::types::holder_chain_*`.

## Debugging

`GRAPHIX_BOUNDS_DEBUG=1` prints each relation and each fixed cell. A copy prints under
its scheme variable's name: `GRAPHIX_BOUNDS_DEBUG=cells` adds each line's cells with
their address, level and whether each is quantified (`Q`), a copy (`C`) or bound (`B`).
`GRAPHIX_ELAB_AUDIT=1` reports a build refusing what the check accepted,
which is a checker bug.

## Sources

The check is built from published work. `paper/` has the long form, what was taken
from each and what was not, and the bibliography (`paper/refs.bib`).

- **Bounds on a variable, levels, `extrude`:** Parreaux, *The Simple Essence of
  Algebraic Subtyping* (ICFP 2020), after Dolan and Mycroft, *Polymorphism,
  Subtyping, and Type Inference in MLsub* (POPL 2017), and Dolan, *Algebraic
  Subtyping* (thesis, Cambridge, 2016).
- **Structural types over that solver:** Parreaux and Chau, *MLstruct* (OOPSLA
  2022). Not taken: its union of two types of one constructor is the constructor
  of the union, and its match leaves a negation type.
- **A match as one use on its scrutinee, and one type constructor for arithmetic:**
  Grosse, *Subtype Inference by Example* (cubiml), parts 3 and 6 (blog series,
  2020). Earlier forms: Heintze, *Set-Based Analysis of ML Programs* (LFP 1994);
  Pottier, *A Versatile Constraint-Based Type Inference System* (Nordic Journal of
  Computing, 2000).
- **A union choice held until it is decided, or refused with an annotation named:**
  Chaudhuri et al., *Fast and Precise Type Checking for JavaScript* (OOPSLA 2017),
  the nearest built system.
- **Exact unions, deep patterns, an arm typed by what earlier arms left:** Frisch,
  Castagna and Benzaken, *Semantic Subtyping* (JACM 2008), and CDuce (ICFP 2003).
  Not taken: negation types and inference by tallying.
- **One type for every variable from its bounds:** the Kotlin specification,
  chapter "Type constraints" (per call). For a compiler: Chandra et al., *Type
  Inference for Static Compilation of JavaScript* (OOPSLA 2016); Rastogi, Chaudhuri
  and Hosmer, *The Ins and Outs of Gradual Type Inference* (POPL 2012).
- **The advice this design goes against:** Grosse, *Designing type inference for
  high quality type errors* (2025), rule 5: no static type inference in the
  run-time model.
