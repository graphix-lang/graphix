# Must-reject mutation

Status: BUILT (2026-09-25): the type map (`Ide::expr_types`,
`GXHandle::check_with_types`), the right-site check, every family
(`graphix-fuzz/src/mustreject.rs`, run by every typemorph subject), the
labeled/optional generation and its typemorph transforms. Each family
says what of it is built; what it lists as open is not.
Pins: `graphix-fuzz` `must_reject_families_are_refused_where_their_rules_say`;
`graphix-tests` `lib_tests::expr_types`.

## The gap

`typemorph` (`graphix_fuzz.md` §8) tests the ACCEPTANCE plane: a program
the checker accepts, transformed so it still must be accepted. The
other direction, a program the checker accepts but must not, has no
lane of its own. Today it is caught only when the lie runs and goes
wrong in a type-shaped way in the runtime lanes, and a lie in an arm
that never runs, or whose values happen to fit, is never caught.

Must-reject mutation fills it: take a program the checker accepts,
apply ONE mutation that must be rejected by construction, and require
the rejection. An accepted mutant is the finding.

A seventh family, and the generation it needs, covers labeled and
optional arguments; that generation also feeds the regular soak.

The mutations of interest are not shallow ones (a fresh field name, a
dropped argument): those test name resolution and arity, which rarely
break. They are mutations that only unification, instantiation,
rigidity and coverage can catch, built without annotations, using what
the base's check already knows: the type of every expression.

## Principle: a rigid consumer

Inference re-infers around a change, so "must reject" needs a reason
that no inference can repair. Every mutation below names a RIGID
CONSUMER: a use whose required type is fixed independently of the
mutated value, by a rule the language states (`design/tvar_constraints.md`, and each
feature's own doc). The
mutation puts a value the consumer cannot take in front of it. The
certainty argument is always the pair (the consumer's rule, the type
the base's check gave the value), and a candidate whose argument does
not hold is skipped, never guessed.

Stacking comes from the base, not from the mutation: a base is a
typemorph subject, already far from anything written by hand, and each
base yields one mutant per chosen site. A mutant is never mutated
again.

## The type map

The base is checked once with a type map: every expression's type,
resolved (`resolve_tvars`, so later unification cannot move it) and
keyed by its span in the body; nodes sharing a span answer with the
first type recorded. It is a new `Ide` sink, filled by one
walk over the checked root nodes after typecheck — including each
lambda's definition-check body, labeled defaults, and nested lambdas
from its `DefTable` — and only when a check asks for it; a check
without it pays nothing. A reference's entry also names its binding
(`ExprTypeSite::bind`), whose declared type the check's env holds.

A candidate uses the map to pick its site and its disjoint type. A
type is DISJOINT from `T` when it is a primitive `T` does not contain
and that contains nothing of `T`; a site whose `T` holds `Any`, an open
cell or an abstract type is skipped (nothing is disjoint from `Any`,
and an open cell has not decided).

## Families

Each family: the site, the mutation, the rule that must refuse it, and
what disqualifies a site.

**1. Monomorphic reuse (instantiation).** Site: `let f = |..| ..` used
at two uses whose instances take different primitive first parameters:
a VALUE use's by the map's type of it, a call's by the map's type of its
first positional argument where the lambda's first parameter is left
open. Not where any such use's is a decided type of many values: it may be
the one the others fit. Not a lambda that declares a variable and leaves a parameter or its
return unannotated: in a written binding that is a cell outside the
definition, and meeting the variable is its escape, refused first. Nor one
whose first parameter's declared variable another parameter or the return
holds: the copy narrowed to one type asks its body to take the two as one,
which the definition refuses ("['a, T] must be one type").
Mutation: route the lambda through a binding something writes, and write
it the lambda with its first parameter annotated at the first use's type
and without the declared variables that leaves its signature not holding
(one declared and held nowhere is refused first, for itself),
`let f = { let tm__0 = |..| ..; let tm__1 = &mut tm__0; *tm__1 <- |x: T,
..| ..; tm__0 }`. Rule: a binding something writes is not generalized
(the value restriction, `CompileCtx::monomorphic`), and `f`, a `let` of a
block whose value names it, forwards that one instance (a block's own
let that the block writes is no definition, `bind::binds_definition`,
pinned by `lang::quantified::a_written_local_a_block_gives_is_one_instance`;
a single name something writes holds an instance of its own, pinned by
`lang::interfaces::written_alias_of_*`), so every use, a call's included,
shares its cells. The instance's type is the union of what flows into it
(R1 is dropped), so the two uses alone meet as the union and check; the
written value takes only the first use's type, and a call through the
instance may reach it, so the other use's argument is refused:
`f(1); f(1.5)` over it is refused. A block alone would not hold it: a
`let` of a block whose value is a lambda, a generalized binding or a
field or tuple read of one generalizes (Generalization, "Generic only
where a binding names it", in `tvar_constraints.md`); a select's arms
are not seen through (CR holder-block-select-01). Right site: the
definition, or the statement of any use up to the second of the two:
every use shares the written binding's cells, so the checker refuses at
whichever conflicts first, a use the map gives no primitive first
parameter included. Where the uses conflict only once their cells are
fixed, at the check's end, the refusal is "a value here is used as T and
as U, and no value is both", placed where the cell was first bounded
(`bounds::Site`), the use. An unannotated `let g = f`
forwards the wrapped binding, so the value uses of `g` are uses of `f`
(family 7's sites follow the same aliases).

**2. Rigid variables.** Site: a lambda with declared variables (`'a`,
`'b`) whose parameters `x: 'a`, `y: 'b` are in scope in the body.
Mutation: add a statement that asks one to be a concrete type (`x + 1`:
arithmetic takes one numeric type) or binds it to ⊥ (`let b: _ = x`). A
comparison asks neither: one operand's type holding the other's is each
call's to judge, so `x == 1` checks in the definition. Rule: a
def's declared variables are rigid in its body check: none binds to a
concrete type or to ⊥, no two unify and none escapes into a cell outside
the definition (a write to an outer binding, through a reference, a
function sharing its type or a callee's bound tying it to an outer cell's
constraint: `DefGate::check_declared_kept`; a variable the
signature names undeclared is lowered with the outer cell instead, and the
definition is monomorphic in it). Skip: a variable with a constraint the concrete type satisfies
only through the constraint (`'a: Number` against `1` is still refused,
but keep the first cut to unconstrained variables). Built: a first
statement adding a literal to a parameter `x: 'a` or, in turn,
binding it under a `_` annotation, or adding it to itself (`x + x`) where
its header bounds it by `Any` or writes it bare, or calling a
parameter `f: fn(x: 'a) -> ..` with one (`'a` not `f`'s own
quantifier: each call picks that anew), right site the definition. The
first refuses "['a, i64] must be one type, but the declared variable 'a
may differ from its other members": a call picks `'a`, so it is `i64` at
some calls only. The third's rule is that a declared variable's bound is
exactly what is written for it, `Any` where nothing is
(`tvar_constraints.md`, "A declared variable"): it refuses "the body
needs 'a within Number + Singleton, which the signature does not declare"
(`Family::refuses_with`). Open: equating two declared variables;
writing a parameter `x: 'a` to an outer `let y = never()` (`y <- x`).

**3. Call conflicts.** Site: a call argument. (a) The callee's resolved
parameter type is concrete: substitute a literal of a disjoint type.
(b) The callee declares the parameter over a variable its header bounds
by a class of primitives (`'a: Number`): substitute a literal the bound
does not hold. Rule: containment for (a); for (b) a variable is within
its declared bound at every call. Arguments of one variable widen it (a
call's `'a` is the union of what its arguments give it), so an argument
of another type is refused only by the bound: an unbounded variable takes
it. Skip: labeled defaults, variadic positions, a parameter typed `Any`,
another argument of the variable whose type its uses decide (a `let`
over `never()`, or a value holding one, `[n]`), and an inferred bound on
a recursive call inside the callee's own `let rec` definition (whose
mutated argument may be what inferred the bound, or whose body use
places the refusal before the call). Built: (b), the callee's
declared type read from its binding (the map holds the call's instance,
whose variables are decided), the second of two parameters of one
variable where there are two, else the first bounded one, right site
the call; (a) is family 4's argument case. A variable a select of the
body tests is within what the arms take: the refusal there is the
select's ("missing match cases").

**4. Widening into a rigid consumer.** Site: a use of a value `v: T`
whose parent is one of:
- an arithmetic operand (exactly one numeric type, each operand
  containing the other; `[i64, string] + 1` is refused);
- a select scrutinee with no catch-all arm (a bind or `_` at the top,
  or a type-test arm that `U` fits), the coverage rule;
- a struct field read (a union with a non-struct member is refused);
- a call argument with a concrete parameter type, the callee no lambda
  with an unannotated parameter (which may be a cell shared with the
  environment, `|y| z <- y` over `let z = never()`, that the call widens)
  and no function of the subject's own modules (whose state is such a
  cell as well): a bare callee is rigid only as a builtin or a `let` of
  a lambda literal with every parameter annotated, since any other name
  the body binds (a destructuring `let`, a `use`, an alias) may be such
  a lambda; and no call with an argument that is no value (`never()`),
  which is never made: a `seq` gathers a call's arguments into one value
  and selects over it, and no arm is checked that nothing reaches;
- the value of a writer to a binding an annotation types (one its
  initializer types widens to hold the write).

Mutation: replace the use with `select (i64:1 == i64:1) { true => v,
false => u }`, `u` a literal of a disjoint type (typing never evaluates
the scrutinee). Rule: the consumer's. Skip: any of the parent forms above
that can absorb `U`. Built: the value directly under an arithmetic
operator, a field read, or an argument whose parameter is declared a
concrete primitive (the callee's declared type, read from its binding:
one over a variable widens with its argument); right site the consumer,
and under an arithmetic operator whose other operand reads a binding
something writes, every statement that names that binding: the operands are
one type, so the literal's type reaches the binding's other readers, and a
select over it refuses the value where the select stands
(`mustreject.rs::written_readers`).
A comparison is no consumer: one operand's type holding the other's
suffices, and the widened operand holds the literal's. One hop is built
(see Hops). A
widened value that makes a union of structs whose members' fields differ
is refused at a writable reference to such a field (`&mut s.c`: a
writable field step needs one field type), and one that reaches a select
through an abstract constructor's parameter (`select W(v).0 { 0 => ..,
_ => .. }`) leaves that parameter a cell its lower bound holds, which the
arms cannot decide to the literal they test ("not decided at this
select"): the family counts both as its own refusals.

**5. Variant widening (the common case of 4).** Built: the widened
scrutinee, directly under a select with no catch-all and no type-test
arm, right site the select. Open: the new arm at the producer and the
retyped payload. Site: a value whose
type is a set of variants `` [`A, `B(..)] `` consumed by a select that
covers exactly those tags. Mutations:
- a new tag into the flow: `` select c { true => v, false => `Fresh } ``,
  or a new arm `` .. => `Fresh `` added to the select or function that
  PRODUCES the set, so the set grows where it is built;
- a payload retyped: `` `B(e) `` → `` `B(u) `` at one construction site,
  `u` disjoint from the payload type the consumer's pattern binds and
  uses rigidly.

Rule: select exhaustiveness is enforced; an or-arm narrows only the
alternatives it names. Skip: a consumer with a catch-all, a tag-only
arm over a payload-free set that the new tag would match, a consumer
reached only through `Any`.

**6. Retyping at a distance.** Site: an unannotated `let v = e` with a
non-⊥ initializer and a use pinned by a literal (`v + 1`, `v == "s"`).
Mutations: the initializer replaced with a value of a disjoint type, or,
where the pinned use is arithmetic, a writer `v <- u` added. Rule: an
unannotated `let` holds its initializer and every write to it, as one
union; the pinned use then conflicts (arithmetic takes one numeric type,
a comparison a type that holds the literal's or is held by it), or a
select over what it reached misses the new type's case. A writer before
a comparison is no mutant: the wider `v` holds the literal's type, and
neither is a retyped initializer under a comparison where the program
writes `v` (a connect, a `&mut`). The right sites of `v` end at a
statement that binds `v` itself to a value not built from it (one built
from it carries the new type on under the name, and what an earlier `let`
took from `v` stays affected past the rebinding); one that only may (a
module) hides nothing for sure, and a lambda's parameter or an arm's name
binds inside its own expression. A data-predicate refusal (`'a: JsonData
refuses ..`) is the mutation's too, where the retyped value is written
out, and so is a same-runtime-form refusal (`Discernible`), where
retyping a binding makes a reference union built from it collide at a
comparison or match. A `let`
over ⊥ is skipped: its type is a cell the first use decides, so an
inserted writer decides it (`ExprTypeSite::cell` marks it). The
initializer-replacement mutation is also skipped when the replaced
initializer leaks bindings or references an earlier open binding
(`typemorph::open_lets`), since deleting the initializer can drop the
sole constraint pinning that earlier binding. So is a
`let` over a call whose callee's declared type returns a cell that no
parameter holds, nor the bound of one a parameter holds, nor a payload
bounds from below (a type-directed read's `'b: Concrete` target such as
`str::parse` or `json::read`, `sys::exit`'s result, `db::tree`'s key and
value): no argument decides that part of the result, so its first use does
(`mustreject.rs::open_return`). The same judgment of an open value
(`open_init`) skips family 3's argument, the hop's `let`, family 5's
scrutinee, 9 (b)'s referent and family 11's value. Right site:
both ways, the `let` and every later statement that reads or writes `v`,
a `let` built from it, or what a connect relates to it (its target, and a
cell it reads, which the connect decides), since every one now meets the
new type and the checker reports whichever it reaches first. An initializer
only its uses decided takes the writer's type, so a use refuses it.

**7. Labeled and optional arguments.** The rules, as the checker has
them:
- a call supplies every required label, names no label the callee
  lacks, and may omit a label with a default; labels match by name,
  never by position;
- a default is checked at the definition against its parameter's type
  (or a declared variable's constraints, `lambda.rs::check_defaults`; a
  variable nested in the type is any instance of it there, and a default
  holding an enclosing definition's declared variable fits its parameter
  whole) and again at each site that omits it, where it may narrow that
  site's cells, never an enclosing definition's scheme
  (`callsite::Judge`);
- `F ⊇ G` for function types (`fntyp.rs::align`): the same number of
  positionals, paired in order; every label of `F` present in `G`;
  every label of `G` that `F` lacks optional in `G`; and never `?#x` in
  `F` against a required `#x` in `G` (a caller of `F` may omit `x`).

Mutations, shallow first: a label the callee lacks; a required label
dropped; a label passed twice. Deep, from the type map: a labeled
argument of a type disjoint from the parameter's resolved type; an
omitted default made explicit with a disjoint value (the site then
narrows differently from the definition); a labeled function passed
where the expected function type fails `align`, by a label the
expected type has and the value lacks, or a required label where the
expected type says optional. Skip: a parameter typed `Any`, a
polymorphic labeled parameter whose other uses are not concrete. Built,
as three families so their ids stay distinct: `label-unknown` (a label
the callee lacks) and `label-missing` (a required label dropped), right site the call; `label-default` (a labeled lambda passed as a value
loses a default the expected type lets a caller omit), right site the
definition and every statement using the lambda; the expected type is
one the callee declares (a parameter typed by a variable, as `error`'s,
or by nothing takes the argument's own type and expects nothing of it,
and so does a callee whose type its uses decide, `let g = never()`).
Open: a label passed
twice, the disjoint labeled argument, the explicit disjoint default.

**8. Function bounds.** Site: a call argument whose parameter type is a
cell with the `Function` conjunct (`queuefn`'s `f`). Mutation: the
argument replaced with a literal. Rule: `'a: Function` admits only a
function type with no variadic argument and no defaulted label
(`Type::function_holds`), judged of the argument's shape where it
arrives ("must be Function here"). Built (`function-bound`), the callee's
declared type read from its binding, right site the call. Not at a call
with an argument that is no value: it is never made, and a seq, which
gathers a call's arguments into one value and selects over it, asks
nothing of the others.

**9. Writable references.** Site: `let r = &mut x` over a binding.
(a) A later `*r <- ..` and no rebinding of `r` between: the `&mut`
becomes `&`. Rule: a write needs every reference it may go through to be
`&mut` (`ConnectDeref::typecheck0_with`), as does a call passing `r`
to a `&mut` parameter (`&mut T` does not contain `&T`, `contains.rs`).
Right site: the write, or a statement between that uses `r`. (b) The
map shows `x` a concrete primitive and a later statement computes with
`x`, in a use `x`'s own binding reaches (`typemorph::for_each_reached`:
not under a parameter or an arm of its name): the let is annotated
`&mut Any`. Rule: `&mut T ⊇ &mut U` only when
`T = U`, so the annotation makes `x` an `Any`, which arithmetic refuses.
Right site: the let, a statement that uses `r` (what takes `r` meets a
`&mut Any`), or one from `x`'s own let on that reads `x` or a binding
built from it: `x` is an `Any` from where it is bound, so arithmetic on
what an earlier statement took from it is refused too, and a select over
what it holds for the case `Any` adds ("missing match cases"). Built (`ref-write`, `ref-widen`); the generator's `&mut`
writes are the sites (`generate/funcs.rs`). (c) `&mut e` of a value (not
a binding) in a definition's body, annotated at a type that does not hold
`e`'s (`let r: &mut string = &mut [x]`). Rule: the value bounds the
reference's fresh cell from below (`check_contains_lower`), so the
annotation must hold it, in a body as at the top level. Right site: the
let. Open.

**10. One runtime form.** Site: a select over a scrutinee `s` the map
types a concrete `T`. Mutation: `select <&s or &u> { &T as r => select
*r { arms }, _ => never() }`, `u` a literal of a type disjoint from `T`
(`disjoint_literal`), `T` holding no function (a type test over one is
refused by its own rule first). Rule: no arm may tell apart two types with one
runtime form, here two references (`Type::rep_collision`, checked per
arm in `Select::typecheck0_with`). Right site: the outer select. Built
(`same-form`). The rule's other site, a trait dispatch over a union self
(`trait_contains` refuses a union whose members collide), has no
mutation: the generator's trait unions are of abstract types, which
never share a form.

**11. Abstract parameters.** Site: a statement `let v = e` the map types
`B<i64>`, a generated module's parameterized abstract type (the
generator's `type B<'a> = Abstract<'a>`, entering the vocabulary at
`B<i64>` through `mkb`/`unb`). Mutation: the let annotated
`m::B<string>`. Rule: a constructed value's parameter holds its
payload's type (`TCell::lower`), and an abstract type's parameters are
invariant, whatever its rep does with them (`contains.rs`, `equal_int`
over the parameters). A wider annotation (`m::B<[i64, string]>`) is no
mutant: the payload bounds the parameter from below, so the annotation
decides it. The map holds the type by id, so the module is
the one whose `mkb`/`unb` the body reaches, or with several the one
whose `mkb` the let calls; a value with a leaf its uses typed is
skipped, since a let annotation decides a parameter left open. Right
site: the let and every statement that reads its name, or the let of a
binding its value reads, or of one that binding's value reads, and every
statement that reads that binding (one decided after this let, by a `?`
or a select still waiting, meets the annotation where its own value
arrives, or where a later use asks another type of it or of the annotated
name).
Built (`abstract-param`).

**12. Function types with variables of their own.** Not generated: a
function type with type variables of its own anywhere but a declared
signature's top is refused where the type is written
(`typ::QUANTIFIED_FN`, `design/tvar_constraints.md`), a rule that reads
the written type alone, so no inference can repair around a mutant: the
shallow kind the principle above leaves to its pins (`lang::quantified`).
The rule's deep half, that a function no binding names is one instance,
is family 1's, whose call sites it made.

**13. Escaping `&mut` and contravariant params.** Site: an unwritten,
unannotated, non-recursive top-level `let f = |.., x: 'a, ..| body` with a
positional parameter typed directly by a declared type variable `'a`.
Mutation: bind an outer open cell `let tm__0 = never()` before `f`, and
prepend inside `f`'s body either `tm__0 <- &mut x` (escaping an invariant
writable reference) or `let tm__1: Tm__0<'a> = |tm__2| 0; tm__0 <- tm__1`
over `type Tm__0<'p> = fn('p) -> i64` (escaping a contravariant typedef
application). Rule: `Solving::extrude` (`typ/bounds/mod.rs`) extrudes
`ByRef(Mut, _)` invariantly (`Polarity::Inv`) and contravariant `Type::Ref`
parameters negatively (`Polarity::Neg`), refusing to twin a rigid declared
variable so `escapes()` / `DefGate::check_declared_kept` rejects the escape
("declared type variable meets a value from outside"). Right site: the
inserted outer binding(s) and the mutated `let f`. Built (`escape-mut`).

**14. Contravariant and invariant typedef subtyping.** Site: (a) an
existing single-parameter unconstrained alias `type Foo<'a> = ...` whose
body puts `'a` in an optional-label parameter (`DefaultType::Param`,
invariant), an explicit labeled default (`DefaultType::Of`, covariant), a
required/positional function parameter alone (contravariant), or `&mut 'a`
(invariant); (b) a top-level `let` whose checked type `T` is concrete,
non-opaque, and holds no `Bottom`/`Fn`/`Error`/`ByRef`, with disjoint
primitive `U`. Mutation: insert a coercion lambda violating the typedef's
variance — `Foo<[i64, string]> -> Foo<i64>` for invariant `DefaultType::Param`
or `&mut 'a`, `Foo<string> -> Foo<i64>` for covariant `DefaultType::Of`, or
`Foo<i64> -> Foo<[i64, string]>` for contravariant `fn('a) -> i64` (using
synthetic `Tm__0<'a>` over `[T, U]` and `T` for (b)). Rule: `Scan::walk`
(`typ/variance.rs`) walks `Type::Fn` via `FnType::try_for_each_polarized`
so `DefaultType::Param` is invariant, `DefaultType::Of` is covariant, and
arguments are contravariant; `Holds` (`typ/holds.rs`) refuses the coercion
("does not contain"). Right site: the coercion lambda (and synthetic
typedef). Built (`variance-coerce`).

**15. `?` over unguarded rigid variables without `NoError`.** Site: an
unwritten, unannotated, non-recursive top-level `let f = |.., x: 'a, ..|
body` with a positional parameter `x: 'a` whose variable `'a` is unguarded
(every constraint on `'a` is `Any` or absent, and no signature position
applies a typedef to `'a` that could supply a bound). Mutation: prepend a
block `{ catch(tm__e) 0; ... ? }` stripping an error union that holds `'a`
via (0) a deferred open cell (`let tm__1 = never(); tm__1 <- error(`Tm__0);
tm__1 <- x; tm__1?`), (1) a direct union (`let tm__1: ['a, Error<`Tm__0>] =
x; tm__1?`), or (2) a deferred alias (`type Tm__0<'p> = 'p`). Rule:
`bounds::strippable` and `bounds::strip` (`typ/bounds/mod.rs`,
`node/error.rs::Qop::check_by_bounds`) require `NoError` on every open or
rigid member when raising (`?`), refusing any unguarded rigid variable
("declare 'a: NoError"). Right site: the mutated `let f`. Built
(`qop-no-error`).

**16. Trait bounds with unexpected type arguments.** Site: (a) any existing
trait bound `Type::Ref(tr)` with empty `tr.params` on a lambda constraint,
typedef parameter, or impl header (matching a local trait or an unshadowed
builtin trait); (b) any local `trait T`; (c) any unannotated, non-recursive
top-level `let f = |.., x: 'a, ..| body`. Mutation: append `<i64>` (or
`<'_>`) to the trait bound, insert `'tm__a: T<i64> |tm__x: 'tm__a| -> i64 0`
after `trait T`, or add `'a: core::Eq<i64>` / `'a: core::Collection<i64>`
to `f`'s constraints. Rule: `TypeRef::check_trait_bound_params` via
`Type::check_bound` and `TypeRef::check_application` (`typ/mod.rs`) refuses
any non-empty type argument list on a trait reference in a bound ("takes no
type arguments"). Right site: the mutated declaration or inserted lambda.
Built (`trait-bound-args`).

**17. Alias orphan and coherence bypass.** Site: (a) an existing top-level
monomorphic `impl` for a local unsealed trait; (b) an existing top-level
unsealed `trait T` with no supertraits; (c) a top-level `type` or `mod`
(including a dynamic module binding). Mutation: rewrite the `impl` target
(or insert an `impl`) through a 2-hop alias `type Tm__0 = ...; type Tm__1 =
Tm__0` pointing to a forbidden target (a union `[i64, string]` / `[i64, 'a]`,
`Any`, or the trait itself) for (a)/(b), or to a foreign type for a foreign
trait (`Array<'a>` for `core::Collection`, or `sys::process::Proc` for
`sys::io::Close`) for (c). Rule: `traits::resolve_target` and `check_target`
(`node/traits.rs`) follow multi-hop aliases to the canonical target and
defining scope (treating built-in constructors as `/core`), refusing unions,
`Any`, traits, and orphan package/dynamic-module bypasses. Right site: the
mutated or inserted `impl` (and alias statements for trait targets). Built
(`alias-orphan`).

**18. Non-contractive and expansive forward typedefs.** Site: (a) an
existing top-level recursive parametric alias `type T<'a, ..> = body` with
unconstrained parameters where a recursive `T<..>` passes a formal `'a`
unchanged; (b) any dynamic module `mod m dynamic { sig { .. }; .. }`; (c)
any top-level `type`. Mutation: wrap the recursive parameter argument in
`Array<'a>` for (a), or inject a 2-hop forward non-contractive cycle
(`type Tm__0 = Tm__1<[i64, Tm__0]>; type Tm__1<'a> = 'a`) or forward
expansive cycle (`type Tm__0<'a> = [`Tm__N, `Tm__C(Tm__1<Array<'a>>)]; type
Tm__1<'b> = Tm__0<'b>`) into `sig` for (b) or beside the `type` for (c).
Rule: `Type::reaches_unguarded` (`typ/mod.rs`), `typ::expansive`
(`typ/expansive.rs`), and `bind_sig_item` (`node/module.rs`) follow filled
`TypeRef` cells and recheck pending forward typedefs in blocks and `sig`s,
refusing unguarded self-recursion ("refers back to itself") and growing
recursive parameters ("grows its parameter"). Right site: the mutated
typedef, dynamic module, or inserted typedef pair. Built
(`non-contractive`).

**19. Abstract `Cast` violations.** Site: (a) an existing top-level
single-parameter unconstrained `type Foo<'a> = Abstract<rep>` whose `rep`
mentions `'a`; (b) in a subject with `cast<..>` or `Abstract<..>`, an
unwritten, unannotated, non-recursive top-level `let v = e` of concrete
single primitive type `T` with disjoint primitive `U`. Mutation: insert
`impl Cast for Foo<fn(i64) -> i64> {}` for (a); for (b), declare `type
Tm__0<'a> = Abstract<'a>` with `impl Cast for Tm__0<U> {}` ONLY, wrap `v`
as `Tm__0<T>`, and cast it to `Tm__0<U>` or `[Tm__0<U>, null]` (or declare
`impl Cast for Tm__0<fn(T) -> U> {}`). Rule: `target_admits_abstract` and
`uncastable_source` (`typ/cast.rs`) require matching type parameters (no
cross-instantiation `Cast` bypass: "has no Cast implementation"), and
`Impl::compile` (`node/traits.rs`) instantiates parameterized abstract
representations before rejecting functions/references ("its representation
holds a function or a reference"). Right site: the inserted `cast` or
`impl Cast`. Built (`abstract-cast`).

**20. Parameterized abstract whole-capture over `Any`.** Site: any top-level
`let` or `type` statement. Mutation: insert `type Tm__B<'a> = Abstract<'a>` and
a `select` matching `Any` with a whole-capture abstract pattern
`b@ Tm__B(_) => b` (without a `Tm__B<T> as ..` type test). Rule: no single
type holds every instance of a parameterized abstract, so whole-capture over an
untyped `Any` scrutinee is refused ("needs its instance"). Right site: the
inserted `let` holding the `select`. Built (`abstract-whole-capture`).

**21. Partial struct pattern over `Any` or an unbounded rigid variable.** Site:
any top-level `let` statement. Mutation: insert `let tm__ps = |x: Any| select x
{ {a, ..} => a, _ => i64:0 }` or `let tm__ps = |x: 't| -> i64 select x { {a,
..} => a, _ => i64:0 }`. Rule: a partial struct pattern (`..`) needs a struct
shape from its scrutinee or a type test and cannot match `Any` or an unbounded
type variable ("a partial struct pattern"). Right site: the inserted `let`.
Built (`partial-struct-any`).

**Choice points.** Not generated. A type two undecided members of a
union could take goes to neither (`AmbiguousMember`,
`design/tvar_constraints.md`; a call's argument is refused so unless the
arguments before it decided the members), and an undecided type two
decided members would decide differently goes to neither either
(`UndecidedTaker`): the refusal is at the use, not at a mutated
definition; pins `lang::types::*_refused_at_its_use`,
`write_into_a_union_of_two_undecided_refused`,
`undecided_element_into_a_union_of_two_decided_arrays_refused`.

**Interface vals.** Not generated: the module generator writes every
`val` at one type. A val's variable outside a function type is refused
by a rule that reads the written type alone (`Type::
variable_outside_functions`), the shallow kind left to its pins
(`lang::interfaces::val_variable_*`). The rule that holds an
implementation cell no use copies under a val's variable
(`typ::bounds::fits` via `module.rs::check_val`, trait methods included) needs a generated val
with a variable, which the generator does not write; its pins are
`lang::interfaces::*_over_an_outer_binding_refused`,
`lang::traits::*method_over_an_outer_binding_refused`,
`*method_value_no_lambda_*_refused`, `method_made_by_a_call_refused`,
`method_value_read_*_refused`. Direct cross-module writes (`<-` and
`&mut`) are refused unconditionally (`node::check_same_module_write`),
pinned in `lang::interfaces::cross_module_*_refused`, `sibling_*_refused`,
and `lang::modules::a_dynamic_guest_cannot_*`.

## Labeled and optional arguments across the fuzzer

Family 7 needs call sites to work on, and today the generators have
almost none: they pass the required labels of a few stdlib functions
(`str::sub(#start: .., #len: ..)`, `take(#n: ..)`), always all of them,
always in one order, and never define a function with a labeled
parameter; about a dozen corpus pins have labeled lambdas, and no
mutation knows about labels. The logic is soaked only by accident, in
either direction, and it has runtime semantics as well as typing ones
(a default is its expression, evaluated in the callee, and stands at a
new activation: a constant default fires only in a birth,
`bind_driven_bodies.md`), so the work serves
the regular soak, not only this lane.

**Generation (every lane).** The generators define functions with
labeled parameters, required and defaulted, and call them:
- defaults are literals, expressions over earlier bindings, and
  occasionally a value a stream supplies, so a default that stands at a
  new activation and one that fires are both exercised under the
  schedules;
- some labeled parameters are polymorphic (`#x: 'a = ..`, with the
  default checked against the variable) and some are function-typed
  (a labeled callback);
- each call supplies or omits each default at random and orders the
  labeled arguments at random;
- labeled functions travel as values: bound, passed to a function that
  calls them (supplying some labels, omitting others), and stored in
  arrays or structs whose element type names the labels, so function
  type containment with labels runs on every such site;
- the reactive generator adds labeled calls inside select arms and seq
  steps, so a default's first dispatch meets sleep and wake.

Program generation stays type-correct by construction: a generated call
always satisfies the rules above, and `gen-check`'s compile rate must
stay at its current level.

**Must-accept transforms (typemorph).**
- `label-permute`: reorder the labeled arguments of a call. Labels bind
  by name, so this is graded SOUND: a flip is a compiler bug.
- `default-materialize`: write an omitted default out explicitly, as
  the default expression itself; and its reverse, `default-elide`:
  drop an explicit argument whose text is the callee's default. Graded
  EXPECTED: the omitting site's check may narrow cells differently from
  a supplied argument, which is a rule to learn, not necessarily a bug.

## Hops

Families 4, 5 and 6 follow the value from the mutation to the consumer.
A hop is allowed only through a form that passes the type unchanged: a
`let` without annotation (its binding's uses), parentheses, a block's
last expression, a select arm's value. The type map must show each hop
with the same type as the value; any other form (a polymorphic call, a
select that builds a union, a callback, a reference) ends the chain and
the site is skipped. Distance is capped (a few hops): the certainty of
the argument falls with each one, and false findings cost triage time
(sep25a: 42 of 49 typemorph flips were transform assumptions, not
checker bugs). Built: one hop for family 4 (its own id, `widen-hop`, so
the direct sites never fill its cap), an unannotated, non-⊥,
concrete top-level `let w = e` whose `w` a reached use puts under an
arithmetic operator, a comparison opposite a literal, or a field read
gets `e` widened;
right site the `let` and every statement `w`'s new type meets (family
6's closure), with the readers of a written binding those statements read
(family 4's). Open: longer chains, and hops for 5.

## Verdicts

Every mutant is checked like a typemorph probe (`typemorph-one`: a
warm runtime, `--check` semantics, a fresh process to confirm).

- **Rejected at the right site, for the family's reason: pass.** The
  refusal's `ErrorSite` (the innermost expression an error is attached
  to) lies inside the mutated node or the rigid consumer, or the refusal
  passed through an expression there and a cell it reached placed it
  elsewhere (a select over a binding the consumer reads: the frames an
  error prints, `mustreject::passed`), and its head
  is one the family's rule produces (`Family::refuses_with`). The
  mutated node's span is found in the printed mutant by its preorder
  index, like every typemorph site.
- **Rejected at the right site for another reason: a finding.** The
  checker refused the mutant, but not by the rule the family cites.
- **Rejected elsewhere: a finding of its own class.** Either the
  mutation broke something the argument did not account for, or the
  checker attaches the error to the wrong place; both need a look, and
  neither counts as a pass.
- **Accepted: the finding.** Adjudicated by running the mutant through
  the differential engines: a run that goes wrong in a type-shaped way
  (a runtime type error, a JIT ABI mismatch) confirms unsoundness; a
  clean run most likely means the certainty argument was wrong, and the
  catalog is corrected.

A mutant's line in a typemorph report is `REJECT <family>#<site> ok`,
or `FLIP <id> LEAK: accepted at <site>` / `FLIP <id> MISPLACED: <head>` /
`FLIP <id> WRONG REFUSAL: <head>`; a FLIP is
confirmed in a fresh process and recorded like any typemorph flip, as
`typeflip_N.gx` once per class (the id without its site + the
normalized head), so both lanes share confirmation and dedup. Open: the
differential run that adjudicates a LEAK.

## Integration

The families run inside the typemorph source: a subject yields its
must-accept probes as now and its must-reject probes on the same base,
the subject's own body.
The cap per family per subject is typemorph's (`TM_CAP`). No new soak
source: the typemorph share covers it, re-weighed from findings per
CPU-second once it runs.

## Tests

Each family has cases in the lib test in the style of typemorph's
(`extract_skips_param_type_reads`): sites it must take, sites it must
skip, and the text of the mutant.

## Findings

The first runs (150 generated programs and the 507 corpus pins, about
1,400 right-site refusals) found no LEAK. One MISPLACED was a checker
bug: a select's scrutinee and guard errors were not wrapped, so the
error sat on the whole select (`node/select.rs`, pin
`lang::select::a_guard_or_scrutinee_error_is_placed_there`). The rest
were skip-list holes (a retyped `let` meets its other uses first; a
`let` over ⊥ is a cell), fixed in the catalog.

## Risks

- **Rules move.** A family's argument cites a rule; when the rule
  changes (the widening rule changed this week), the family changes in
  the same commit, or its findings are false.
- **Coverage of the argument.** A family is only as good as its skip
  list. The first runs will mostly find skip-list holes; they are fixed
  in the catalog, the same way typemorph's preconditions were.
