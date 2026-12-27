# Or-patterns

Status: built 2026-08-31
Pins: `stdlib/graphix-tests/src/lang/select.rs` (`or_*`: `or_first_match`, `or_same_binds_err`, `or_union_types`, `or_binds_union`, `or_dead_alt_err`, `or_dup_alt_err`, `or_slice_ladder`, `or_variant_exhaust`, `or_capture_union`, `or_native`, `or_owned_binds`, `or_guard_prologue`), `graphix-types/src/expr/parser/test.rs` (`or_patterns_parse`)

Functional-programming orthodoxy, no deviations: same binds, one guard,
first structural match wins. Two Graphix-specific syntax rulings:
top-level or-patterns are select-arm-only, and `@`-captures are
per-alternative.

## Syntax

```graphix
select x {
    `A | `B => 0,                    // arm-level alternation
    `C(1 | 2, y) => y,               // nested — any bracketed position
    (0, y) | (y, 0) if y > 10 => y,  // binds in both; ONE guard per arm
    t@ `D(_) | t@ `E(_) => f(t),     // capture repeated per alternative
    _ => 3
}
```

- `|` is the loosest pattern operator. An arm parses as
  `[typ as] sp1 | sp2 | … [if guard]`: the optional TYPE predicate
  prefixes the whole alternation (type alternation is already spelled
  `[i64, string] as v`), and the single guard covers the whole
  alternation.
- Nested alternation is legal in every bracketed element position:
  slice and list-slice elements, tuple elements, variant payloads,
  struct field sub-patterns, abstract payloads. All are
  delimiter-closed, so `|` is unambiguous there — including inside
  lambda params (`|(a | b, c)| e`; the tuple owns the input to `)`).
- **Top-level or-patterns are select-arm-only.** `let a | b = e` and a
  lambda param `|a | b| e` refuse: the positions are irrefutable (an
  or-pattern there is useless outside degenerate cases) and the lambda
  arg list's own delimiter is `|`. `let` refuses with a direct message;
  a lambda param fails at the phantom close.
- **`@`-capture is per-alternative.** There are no grouping parens in
  patterns, so there is no `x@ (p1 | p2)`; the capture is another bind
  and the same-binds rule enforces symmetry: `x@ `A(_) | x@ `B(_)` is
  legal, `x@ `A(_) | `B(_)` is a bind-set mismatch. No precedence
  interaction between `@` and `|` exists.

## Semantics

- Alternatives try LEFT TO RIGHT; the first structural match selects,
  and only its binds deliver. One value channel per name.
<!-- CR claude for claude: [doc-drift/medium] This section describes the select check
that typ/bounds/select replaced. It says `(x, _) | {x, ..}` over a tuple and a struct is
refused; the check accepts it and both engines answer correctly, since the two carry
different kind markers. `hold_slice_members`, `join_alternatives`,
`PatternNode::wholes_by_member`, `PatternNode::atoms`, `Reach::arm` and
`Type::union_exact_of_alternatives` no longer exist, and the pin
`a_call_through_a_name_alternatives_share_over_open_parts_needs_its_type` is in no test.
The code is right: rewrite the section from how `Pat::Or` is routed, drop the refusal
here and in "The rules in brief", and leave coverage and dead arms to
select_coverage.md. Keep the rules whose pins still exist (`or_name_meets_its_functions`
and its siblings). Checked by running `let f = |v: [(i64, string), {x: string, y: i64}]|
select v { (x, _) | {x, ..} => x }` on a value of each member. (x-typecheck-patterns-06)
-->
- **Each alternative is typed over the scrutinee, as a separate arm
  is.** Under an inferred predicate the arm's predicate is a Set with
  one member per alternative, and the select's narrowing (`reaching ⊇
  predicate`) narrows each member against what reaches the arm on its
  own: an alternative's binds hold every value of every scrutinee
  member its type can match. Alternatives share nothing before that;
  `StructPatternNode::leaves` judges them after it. The run time takes
  the first alternative whose STRUCTURE matches, so a value of another
  alternative's type that an earlier structure accepts binds through
  it: that is sound because those binds were narrowed over the whole
  scrutinee, unless the two types have one runtime form at the
  positions the structure tests, which is refused
  (`StructPatternNode::footprint`: `(x, _) | {x, ..}` over a tuple and
  a struct; as separate arms each gets its deep type test and is
  accepted).
- **Same binds.** Every alternative binds exactly the same name set,
  and a shared name types as the UNION of its per-alternative narrowed
  types, a payload bind, an `@`-capture or a slice rest alike (`t:
  [`D(..), `E(..)]` above): whichever alternative matches, the value it
  binds is in the union. Under an explicit type predicate the union is
  taken at pattern compile; under an inferred one after narrowing
  (`StructPatternNode::leaves`), each shared name's cell being fresh
  (`fresh_ids`). A call through the name takes one function type, so
  the functions among its parts meet as a field read's and a select's
  arms do (`Type::union_exact_of_alternatives`,
  `design/tvar_constraints.md`), at each join that types the name:
  across the members its arm matches (`PatternNode::wholes_by_member`),
  across the alternatives over one member (`merge_leaves`) and across
  the members of a slice's element
  (`StructPatternNode::hold_slice_members`). A name the slices of
  several alternatives bind is joined over them before anything binds
  its cell (`join_alternatives`: each slice's union, and the leaf of an
  alternative that binds it outside a slice), so alternatives whose
  elements differ (`` `A([h, ..]) | `B([h, ..]) `` over
  `` [`A(Array<i64>), `B(Array<string>)] ``) give `h: [i64, string]`
  as the same binds outside a slice do; where a part of the union is an
  open cell the slices bind the name one after the other, which makes
  their elements one cell (`design/tvar_constraints.md`) (pins
  `slices_of_an_or_arm_over_a_written_union_whose_elements_differ_bind_their_union`
  and `_of_other_shapes_`). Over `` `A(|x| x, 1) `` and
  `` `B(|y| y + 1, "s") ``, `` `A(r, n) | `B(r, n) => r(2) `` calls
  either, and the open `|x| x` is the `i64` function from there on,
  called or not. The met function is every one of its definitions, a
  join of joins included (`LambdaIds::joining`), so a call that omits a
  label judges each one's default, and the annotation the refusal names
  is one written function type whose label holds every default.
  Functions that do not meet stay two members, and a call through the
  name is refused, naming them; an open function beside two that are not
  one type is refused at the join, whatever the order of the members and
  of the alternatives (`design/tvar_constraints.md`, pin
  `or_name_refuses_a_function_two_could_decide`) (pins `or_name_meets_its_functions`,
  `or_name_is_its_met_function`, `or_name_judges_every_default` and its
  `_under_a_constructor`, `_in_a_slice`, `_in_a_list`, `_of_one_member`
  and `_a_member_joined` forms, `or_name_defaults_under_one_written_type`,
  `or_name_holds_the_functions_that_do_not_meet`). Over a scrutinee not
  yet decided the name is a union of open cells, and a call or a field
  read through it needs its type known, as a read through one open cell
  does: a union with an open member whose other members the read takes
  is refused naming the annotation, as nothing waits for that member
  (`node::needs_member_type`, pins
  `a_call_through_a_name_alternatives_share_over_open_parts_needs_its_type`
  and its annotated twin).
  A member that is a declared variable bounded by a struct or a tuple is read
  through its bound, as a read of that variable alone is (`data.rs::union_of`,
  pin `a_field_read_through_a_union_of_bounded_variables`).
- **A shadowed alternative is a dead-arm error** (the house select
  rule applied within the arm): `` `A | `A ``, `_ | p`, and
  `[x, r..] | [a, b, c]` are errors. At compile a duplicate, or any
  alternative after a bare name or `_`, is refused (under an explicit
  predicate, any after an alternative that matches anything); the rest
  is `Reach::arm`'s walk, which subtracts each irrefutable alternative
  from what reaches the next against its own member.
- **Coverage is per coverage atom** (`PatternNode::atoms`, `node/pattern/`):
  an or-arm claims once per alternative against its own member of the
  raw inferred Set, so `true | false` completes bool and `[] | [_, ..]`
  feeds the slice length ladder (the bound spelling `[] | [x, rest..]`
  is ill-typed first, by same-binds). Exhaustiveness, dead-arm analysis
  against earlier arms and scrutinee narrowing ride the union predicate
  (`infer_type_predicate(Or) = union`).
- Sleep/wake, selection memory and guard consultation are unchanged —
  the alternation is inside ONE arm; the arm's identity, guard and body
  are singular.

## Representation

`StructurePattern::Or(Arc<[StructurePattern]>)` (`expr/pattern.rs`),
appended last in the enum for Pack tag stability. Flat by
construction: the parser folds a chain into one `Or` (≥ 2
alternatives; a 1-element Or is never built) and an alternative is
never itself an `Or` (the grammar cannot spell one). The printer emits
`p1 | p2 | …` and needs no parens.

`StructPatternNode::Or { alts }` on the node side (`node/pattern/`).
`is_match(Or)` = any; `bind(Or)` = bind of the FIRST matching
alternative; `ids`/`fresh_ids`/`delete` walk alternative 0 only (the
others share its ids — walking all would double-visit);
`covers(Or)` holds against a type each of whose union members some
alternative covers (`` [`A, `B] `` under `` `A | `B ``, at an arm or
inside a composite pattern), and is false otherwise;
`matches_anything(Or)` = false: an alternative matches anything of its
own member only, which the select's walk judges per alternative.
`binds_uniq` applies within one alternative — the SAME name across
alternatives is required, not a duplicate.

## BindId sharing — the one real design point

The arm body references each bound name by ONE `BindId`, so every
alternative must bind the SAME id per name. Compile threads a
reborrowable `BindMode`: alternative 0 compiles under `Record`
(allocating ids via `env.bind_variable` and recording `name → (id,
type)`), later alternatives under `Reuse` (each leaf LOOKS UP the id
instead of allocating and binds nothing in the env — no shadowing, no
cleanup). Under an explicit predicate a reused leaf of another type
widens the name to the union. Under an inferred one a reused leaf only
shares the id, and the union is taken after narrowing (above), so no
alternative's literal decides another's cell. A nested Or composes: under `Record` its first alternative
records into the outer map; under `Reuse` every alternative reuses.
An Or inside a slice element pairs with that element's own member of
the slice's element Set (`infer_slice`: one member per element, then a
cell for the rest).

## Engines

- **Interp**: `PatternNode::arm_match` consults `is_match` and `bind`
  as for any pattern. The shallow discriminator (`PatternNode::shallow_discriminant`)
  shallows each alternative's member of the arm's predicate, as for any
  union predicate.
- **JIT**: or-arms emit natively via `emit_or_chain`
  (`fusion/emit/select.rs`). `or_arm` pairs each alternative with the
  members of the arm's predicate it may admit and emits any explicit
  type predicate once, ANDing it into each alternative's condition.
  The alternatives' structure conditions run left to right in their own
  block runs (`emit_alt_match` via `emit_structure_cond`); the FIRST
  match materializes ITS binds through the ordinary `install_arm_binds`
  into a temporary env scope and forwards the values (ownership
  transferred), through a block of its own, to ONE `done` block, whose
  params bind the arm's canonical locals once under the shared BindIds.
  The layout's ids are total by same-binds (a mismatch Errs, de-fuse,
  never miscompiles); each id takes its alternatives' common kind, or a
  Value where they differ (the shared name's type is the union of
  theirs), and an alternative's block widens its scalar to the Value
  words. In the sequential arm chain, `emit_select_arms` evaluates each
  arm's guard inline only when the scrutinee is present, no earlier arm
  claimed the value, and this arm's pattern admits it; the take chain
  passes the arm's fail block and `done` is match-only. The arm's env
  mark is taken BEFORE the chain, so the select-arm-exit scope drops
  cover the chain's owned binds on every edge. Refusal residue is
  whatever an alternative's own shape refuses — the single-arm
  vocabulary, per alternative. An or-pattern at an element or a variant
  payload fuses whether or not it binds: non-binding tests OR their
  alternatives in one block, and binding ones emit via
  `SelectArmBind::Or` and `emit_or_chain`.

## Open

A dead ALTERNATIVE beyond duplicate/post-wildcard/range/type-dead
(structural overlap like `` `A(1) | x@ `A(_) ``) is not yet refused.

## The rules in brief

- **Or-patterns** (`design/or_patterns.md`): select arms and bracketed
  element positions; each alternative is typed over the scrutinee as a
  separate arm is, alternatives bind the same names, and a shared name
  is the union of the alternatives' types; alternatives a
  structure test cannot tell apart are refused
  (`StructPatternNode::footprint`); one guard per arm; dead alternatives
  are errors; they fuse natively.
