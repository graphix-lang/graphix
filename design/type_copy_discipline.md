# Type-copy discipline and single instantiation

Status: current principle
Pins: `graphix-fuzz/findings/instance-copy-skew-jul2026/`, `graphix-fuzz/findings/bound-cell-cycle-accepts-aug2026/`

Eric's principle: **be extremely skeptical of every deep copy of a
type. A copy made while any type checking is still pending forks live
inference state — facts recorded after the fork land on one side only,
and no later check can see both.** Every copy site must justify itself
against a quiescence boundary: the source's inference is finished, its
facts are frozen (bindings plus cell conjuncts), and the copy is a
fresh instantiation that will never be confused with its sibling
copies. `type_operation_scaling.md` and `env_independent_typerefs.md`
are its applications.

## Why

The instance-elaboration acceptance family (null through an i64 slot,
cross-type compares, mixed-numeric accumulators — ~90% of one soak's
findings by volume, one of them an address leak) all reduced to forked
type state: a call site held SEVERAL instantiation copies of the
callee's ftype, the source's `elem := null` fact landed in one copy's
cells and the predicate's `cmp := i64` fact settled another, and no
cell ever held both. Strict enforcement in any position cannot catch a
contradiction that never materializes in one place.

## The fork vectors

### Directed constraints instead of cell forks

Open inference cells are related by directed flow constraints inside the
bounds solver (`typ/bounds/`), rather than ad-hoc deep copies that split
live inference state. Every constraint recorded on a cell lands in one
shared solver graph for the check, so contradictory facts from different
positions meet on the same cell before the check closes.

### A select arm's bind is its member's part

An arm's name over a union that stays two or more members takes the
union of each member's part (`Type::narrow_per_member`), and each part
is the member's own type, cells and all. A copy there forks the
scrutinee: the arm's body decides the copy's cells (a call through a
lambda the member holds, arithmetic on an element of an array still
empty), the member's own cells stay open, and a later write or read
decides them another way. Parts that are one function up to the names
of their cells collapse to one and weld those cells
(`setops::union_collapses`); a var that shared a welded cell stands for
the surviving one through the forward link the weld leaves, and
`setops::Identity` reads through it. A part that is the bind's own
cell (the arms' patterns typed the scrutinee, so a member is the arm's
predicate) is no part to join: the bind holds the other parts as that
member does, so an open cell among them merges with it, and the arms'
binds of one part end as one cell. Such a cell is not copied for the
member that holds it at the same part (`own_parts` in
`Type::narrow_per_member`): the copy would carry its lower bounds back
into it. Arms that bind one part of one variant tag leave one member,
their cells a union under the tag, and the same holds inside it: a bind
whose cell is one of that union's cells is one cell with the open ones
(`Type::binds_beside`). The select's settle against a scrutinee that is no
open cell leaves such a union of binds out (`Type::binds_apart`, a part
made `Any`): containing the scrutinee's part in it would commit every
value there to its first cell, so two undecided values that meet at the
part would end as one type, where each arm's bind takes the part as it
stands when the arm narrows. Pins:
`lang::select::arms_binding_one_variant_part_*`,
`lang::select::arm_bind_over_members_*`,
`or_arm_bind_over_members_calls_their_lambdas`,
`lang::types::part_bound_in_three_*`,
`part_bound_in_four_literal_arms_over_an_undecided_payload`,
`payload_bound_in_two_*`.

### `reset_tvars` — the legal deep copies

| site | why it is legal |
|---|---|
| `node/callsite/` site instantiation | the def→site boundary: the def gate has closed and the signature holds what the body bound, relations between its positions included. This is THE instantiation. |
| `node/genn.rs` builtin generic ftype | the same boundary |
| `name_auto_variables` | display only |

A new `reset_tvars` call must name its quiescence boundary the same
way.

### Binding copies

Copying a BINDING is copying a fact — safe iff the fact is final and
the receiving cell's conjuncts admit it. The instantiation path
(`reset_tvars_int` writing a fresh cell's binding) copies only after the
definition's check has closed; if a witness ever shows a copied binding
violating a fresh cell's seeded conjuncts, validate copied bindings
against those conjuncts at the instantiating call site.

## The enforcement stack

1. **`('a, 'a)` comparisons** probe both directions unbound, commit the
   widening one, and reject disjoint operands — killing cross-type
   compares under discriminant order and the emitter's mixed-primitive
   hole.
2. **Strict argument-boundary instance checks**: each argument's type
   must be contained by the instance's resolved formal. `UnresolvableRef`
   (name resolution under a dead (env, scope) context) is the one
   structured artifact class still swallowed.
3. **Single-instantiation bounds** keep a call site's facts in one solver
   graph so (2) sees every constraint together.

Arithmetic is homogeneous (`fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a`): `i64 + f64`
is a type error, not a `[i64, f64]` union that the runtime silently
promotes — the union was a static lie in the conservative direction and
the direct cause of the mixed-accumulator witnesses surviving the copy
chain.

## The end state

One instance per (site, callee), owned by the `CallSite`, read by
init, analysis, freeze and fusion alike; an instantiation snapshots its
def's `LambdaIds` (`LambdaIds::instantiate`) so def-body facts carry
while a site's inflows land on the site's copy. Copies that never share
a cell drift, which is why there must be exactly one instance per site.

A written function type takes its own `LambdaIds` each time `Type::scope_refs`
scopes it (a `let`'s annotation, a lambda's signature), so the compiles of one
`let` in a body (its check and each instance) never link their lambdas onto one
node: a judgment over the definitions a value may be names the lambdas of the
compile it is in.
