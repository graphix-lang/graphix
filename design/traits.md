# Traits

Status: built 2026-08-24 (v1, the core traits `Eq`/`Ord`/`Display`, the io traits)
Pins: `stdlib/graphix-tests/src/lang/traits.rs` (`poly_value_two_types`, `trait_method_value_then_generic`, `trait_union_dispatch`, `trait_union_dispatch_in_lambda`, `trait_union_dispatch_over_a_dag_of_names`, `trait_dynamic_impl_*`, `trait_dynamic_core_impl`, `trait_interface_outer_default`, `dynamic_module_typecheck1`, `core_impl_interface_declared`, `core_impl_interface_rust_backed_refused`, `interface_type_after_impl`), `stdlib/graphix-tests/src/lib_tests/tls.rs` (`socket_union_dispatch`)
Supersedes: interfaces.md

## 1. Why a language feature

The forcing case was io. `io::Stream<'a>` was a closed Rust enum of
tokio types with a phantom tag parameter typing the socket-only
operations; no package outside sys could produce one. Half of that had
a Rust-only fix (a `dyn` stream plus an exported wrapper). The other
half is what justifies a language feature: a stream written IN GRAPHIX
— a buffered reader over a stream, a decoder, a record framer, a test
mock — could never be a `Stream`, because the only way to be one was to
be a Rust value. The same wall stood in front of every abstraction a
package might want to leave open: printing, ordering for a user-defined
sort key, a serializer. The feature stands on that; io is the first
client.

The nominal-abstract ruling (`nominal_abstract_types.md`) made it
acute: a boxed `Counter` gets `(id, payload)` equality and printing
nobody can override, and the first newtypes anyone writes (a set as a
sorted array, a case-folded key, a handle whose identity is its id, a
`Color` printing as `#ff0000`) are exactly where that default is wrong.

Alternatives rejected: **functors** — the half Graphix can use (a
bundle of types and values passed explicitly) it has structurally, and
the half it lacks (expression-level resolution by type) functors do not
give; **dictionary passing** — a new value shape and a dynamic call at
every method call, which de-fuses; **nothing** — off the table once the
abstract fix created the need. Type classes and traits are the same
thing in Rust spelling, MONOMORPHIZED, which matches per-call-site
instances and fuses; higher-kinded classes are forgone by choice
(`self<'a>` is the one constructor form, §5).

## 2. A trait is an open predicate on a cell

A tvar constraint is already an open predicate: `fn<'a: Number>` seeds
`'a`'s cell with a conjunct, and binding the cell checks every conjunct
with `contains` (`typ/contains.rs`, `cell_constraints_ok`). `Number` is
a closed set and `+` is, in effect, its method with builtin impls. A
trait is the same mechanism with one change: membership is OPEN —
declared by `impl`, not enumerated by the compiler. `Read + Write` is a
two-conjunct cell.

It must stay a PREDICATE, never an eager union. If a signature froze
`Read` into `[File, Tcp, Tls]` when it was checked, a package loaded
later (or an `impl` typed at the REPL) could never call it. A
constraint is checked at INSTANTIATION against the table as it stands
then, so generic code written before an impl existed accepts it.

**Scope (Rust's rule).** A trait is a NAME and resolves like any other
— by declaration, `use io::Read;`, or the prelude. Impls are not names;
they are global facts (§4). The trait name (in `'a: Read`,
`Read::read(f, n)`, `impl Read for File`) needs the trait in scope; a
method called BARE (`read(f, n)`) needs the item (`use io::Read::read`
or `use io::Read::*` — traits register as module-like scopes and the
import engine does the rest); constraint discharge, the generated
union select (§3) and parameterized-head lookup (§4) resolve by trait
IDENTITY through the global table, so a generic `action` declared where
`Read` is in scope is callable from a module that never imports `Read`,
and `==`/interpolation find the core traits with no name at all. There
is no method-call syntax — `f.read(n)` stays field access — so the
language never searches scope for a method by the receiver's type.

`Read` in an argument position is a fresh `'a: Read` per occurrence
(`fn(a: Read, b: Read)` is two variables — Rust's `impl Trait` rule).
In any other position (return type, struct field, array element) it
cannot mean that and is an error; a struct parameterizes
(`type Server<'a: Read> = {conn: 'a}`).

A typedef's body names no trait as a type, whichever of the two a
block declares first: the end of the block (`defer_typedef_names`) asks
again of every name that was not a trait when the typedef compiled, and
a body that still held a name unresolved there (a trait an enclosing
block declares below it) asks once more when the check ends
(`Pending::Body`). A trait as a typedef parameter's bound stays legal
above its declaration. Pins: `lang::types::typedef_above_its_trait` and
its siblings.

A `let`'s annotation and a function's signature are met the same way,
once every name their block declares is registered
(`defer_written_names`): a name in one that means a trait outside a
variable's bounds was written above the trait, where it meant nothing
and nothing made a bound of it, so it is refused ("trait Sh used as a
type above its declaration"), a parameter's own type included: a trait
is a parameter's bound only below its declaration. Pins:
`lang::types::annotation_above_its_trait`, `parameter_above_its_trait`,
`parameter_part_above_its_trait`.

## 3. Dispatch is static, and a union self generates the select

An unresolvable method call is a compile error: a self type still an
unbound tvar after typecheck has no runtime witness to fall back on,
and the only alternative would be dictionary passing. Static resolution
also gives, for free: effect inference sees the callee (a trait
method's Sync/Async classification is per IMPL — `File::read` is
async, a mock's is not), and fusion sees the callee (a `Display`/`Ord`
call over scalars is an ordinary static call and fuses).

The enabler is per-call-site elaboration: each instance of a generic
lambda re-checks its body with the call's types, and static resolution
happens in `CallSite::typecheck1`; method resolution is the same pass.
The error fires in one shape only — a polymorphic lambda never called
through a static site (stored in a struct field or a `&`, called
through a dynamic CallSite) — and names the site and the open
variable.

A self type that is a UNION of implementors is a different, decidable
case. `let s = select use_tls { true => tls::connect(..)?, false =>
tcp::connect(..)? }` types as `[TlsStream, TcpStream]`, and
`read(s, n)` lowers to the select the programmer would otherwise
write, with a static call in each arm:

```graphix
select s { TlsStream as t => TlsStream::read(t, n), TcpStream as t => TcpStream::read(t, n) }
```

It is a call, and however it is lowered it behaves as one
(`CFlag::Dispatch`, which the select node and the fused select both
read): it emits what the method it takes emits. The receiver's delivery
is that method's argument's, so a receiver that fires at the call
(`read(go ~ s, n)`) fires nothing of the dispatch's own, where a select
written by hand fires with what its arm holds, an async method's answer
before. A quiet result a receiver's fire or move reaches is MOVED, since
it may be another member's method's: taking another member's method is
an activation, not an event. A receiver with no value names no method,
so the call is bottom, as the select is. The select is a sleep boundary
the user did not write: the methods of the members the receiver is not
sleep. Pins: `lang::traits::union_dispatch_{answers_once_a_call,
fires_as_a_call_does, fires_once_a_receiver_fire}`,
`lib_tests::sys::a_union_of_readers_reads_under_a_buffer`.

Primitive
and structural members (`Display` on `[i64, string]`) cost nothing
because select has those predicates; abstract members discriminate by
the runtime tag — Rust-backed and Graphix-minted alike carry a
path-derived id (`nominal_abstract_types.md`). One mechanism, the tag
test, serves trait dispatch and lifts select's refusal of abstract
predicates.

What this leaves uncovered is a value whose implementor set is
unknowable at the type — Rust's `dyn`. In a language that types every
value the union is always inferable at the call site, and a library
struct parameterizes like a Rust generic struct. No `dyn` until a real
program demands one; the closure-record encoding is the fallback and a
programmer can write it by hand today.

## 4. Impl targets: abstract anywhere; anything else only in the trait's package

Impls are GLOBAL once their module loads — scope governs only whether
a method's NAME may be written bare, never whether an impl applies.
Coherence demands it: a value must be equal to the same things and
print the same way everywhere (a map built under one `Eq` and queried
under another is silent corruption), and the core traits are used
implicitly by `==` and interpolation.

In a structural language a type IS its shape, so an impl on a
structural target applies to every type of that shape, program-wide.
That is a bomb when strangers can write it: `impl Display for Point`
with `type Point = {x: i64, y: i64}` in package A changes how package
B's unrelated `{x: i64, y: i64}` prints the moment A loads, and a
second such impl in B is a conflict between two packages that never
heard of each other. The one legitimate non-abstract case names the
rule: a user trait is useless without impls over builtin shapes
(`impl ToJson for i64`, `for string`, `for Array<'a: ToJson>` —
Rust's `impl<T: Tr> Tr for Vec<T>`), and those are written by the
TRAIT'S AUTHOR, who is answerable for the trait's semantics over every
shape.

**The rule:** an impl target is either an ABSTRACT type (`Abstract<rep>`
or Rust-backed), impl'd in the type's package or the trait's (the
orphan rule); or ANY other type (primitive, constructor with
constrained element tvars, struct, tuple, variant, alias) — but ONLY
inside the trait's own package. A dynamic module is its own coherence
boundary: its loaded body may only implement a trait it declares, for a
type it declares, or an `impl` explicitly declared in its `sig`. Unions
are never targets (members resolve first, §3); a bare tvar as the whole
target (blanket impl) is not offered; `Any` and ⊥ refuse. Coherence is
one key — one impl per (trait, canonical type) — and a conflict can only
ever be between two impls in one package: the author's own bug, never a
load-time surprise between strangers.

Consequences. Core writes NO impls: its structural default for the
core traits IS the typed walk (§6), so outside core those traits are
implementable for abstract types only. A struct or ADT that should
carry behaviour gets a name — `type Shape = Abstract<[`Circle(f64),
`Rect(f64, f64)]>` — at the cost of one unwrap before each `select`.
NAME-DIRECTED dispatch on a transparent alias (`Point`'s impl for
things called `Point`) is not offered because it cannot be honest:
`Type::Ref` keeps the alias name for printing and compression but
unification expands it, so whether a value "is still a Point" at the
print site would depend on the inference path. Only `Abstract<...>`
makes a name matter.

**Parameterized targets** — `type Point<'a> = {x: 'a, y: 'a}; impl<'a:
SomeTrait> SomeTrait for Point<'a> { .. }` — are allowed inside
`SomeTrait`'s package: the instance-with-context form, and what makes
structural impls useful. Head tvars bind the constraints (every
quantified tvar appears in the target; each required impl is for a
strictly smaller component, so resolution terminates); lookup is by
UNIFICATION against a fresh instantiation of the head, not exact key
(`{x: i64, y: string}` does not unify and falls through); two heads
that unify within the package are refused — no specialization; a union
satisfies a constraint iff EVERY member does. Monomorphization does the
rest: the body is a lambda generic in `'a`, each use elaborates it,
and the inner `SomeTrait::m(self.x)` resolves statically — so it
fuses.

## 5. Staging

**v1 (built): no trait parameters, no associated types.** Every
method's type is the trait's declared signature with `self := 'a`. The
property that makes v1 clean: TYPING never needs resolution — the
call's type is known from the trait alone, and impl selection is a
typecheck1 decision, the same place `try_static_resolve` lives.

**v2 (deferred): trait parameters, one impl per self type.** With the
coherence rule "one impl per self type" the parameters are OUTPUTS of
impl selection — associated-type behaviour without projection types in
unification, which is the hard part of associated types everywhere.
The cost v1 does not pay: selecting the impl BINDS tvars, so typing
depends on resolution and resolution order matters. Build it against a
real module when one asks. The first candidate is **arithmetic as
traits**: `datetime - datetime` is refused by design (arithmetic is
`fn<'a: Number + Singleton>(x: 'a, y: 'a) -> 'a`; datetime/duration arithmetic is
`sys::time` functions). The principled endgame is what `Eq`/`Ord`
already are for `==` and `<` — the operators dispatch statically on the
left operand's type, primitives keep the native fast path, user
abstract types get operators (`Meters + Meters`; `Meters + Seconds`
refused), datetime/duration become core impls. The useful cases are
HETEROGENEOUS (`datetime - datetime -> duration`, `datetime + duration
-> datetime`, `duration * f64 -> duration`), so the trait is Rust's
`Sub<Rhs> { type Output }`: a trait parameter for the right operand and
an associated result type. A homogeneous `trait Arith` covers only
`duration + duration`.

**Constructor self (`self<'a>`)** is built as the last-parameter hole:
`trait Collection { val fold: fn(self<'a>, ..) .. }` in core's
interface, with `Type::App` for an application whose constructor is
open and `'_` as the hole spelling; a filled application IS its filled
type (`Type::app_filled`). Design and rationale in
`recursive_activations.md` §7. `['a, null]` (Option) is a structural
union and cannot be a target.

Also not built: trait aliases (`type T = A + B`; write the bound
inline) and `Hash` — nothing consults one (map keys are `Ord`-keyed),
so it would be dead API.

## 6. Core traits: `Eq`, `Ord`, `Display`

A fourth core trait, `Cast`, rides the same seam: its methods are what
casts and writers call for an abstract type (design/abstract_cast.md).
Unlike the three below it has no structural default for every type,
no operator dispatches it, and a program never calls its methods.

Declared in core's interface (`graphix-package-core/src/graphix/
mod.gxi`): `trait Eq { val eq: fn(self, other: self) -> bool; val
hash: fn(self) -> Any }`, where `hash` is optional and, like `Cast`'s
methods, called only by the runtime: it is the part of the value `eq`
reads, which `GxAbstract`'s `Hash` takes (with the id and the
parameters) where an `Eq` implementation decides equality; left out,
the value hashes by its type alone (`CoreTrait::runtime_method`),
`trait Ord { val cmp: fn(self, other: self) -> Ordering }` with
`type Ordering = [`Less, `Equal, `Greater]`, `trait Display { val fmt:
fn(self) -> string }`. Their ids are path-derived like every trait's,
so the compiler names them without a registration handshake
(`node::coretraits::CoreTrait`).

**The rule:** at a print or comparison site, if the value's type has
an impl, call it; if not, the type-directed structural case, recursing
with the element types — Haskell's derived instance done by the walk
instead of by a materialized blanket impl per composite, so the
structural case stays ONE Rust loop. Every type has the derived
behaviour, so `|a, b| a == b` inferring `'a: Eq` breaks nothing; the
core traits hold as bounds for every type.

**THE VALUE SEAM.** The first build hooked each SITE (a plan over the
static type per `==`, per interpolation part, per print builtin), and
a site-by-site system cannot reach the place ordering matters most: a
map is keyed by the chunkmap comparator over `Value`, which no plan
can see. The shipped design hooks the VALUE instead: netidx's abstract
vtable routes `Value::eq`, `Value::partial_cmp` and `{:?}` for a
`Value::Abstract` to `GxAbstract`'s own Rust impls
(`abstract_value.rs`), which consult a thread-local dispatch handle.
One seam covers every consumer at once — map keys (insert, lookup,
iteration order), `array::sort`, `min`/`max`, `uniq`, the comparison
operators on both engines (the JIT's `graphix_value_eq` calls
`Value::eq`), the typed and naked printers, `dbg` — and `a == b`,
`(a, x) == (b, y)` and a map keyed by `a` mean the same thing by
construction, wherever the value sits, `Any` included. `==`/`!=` on
abstracts fuse with no lowering at all.

**The loan.** `GxAbstract::{eq, cmp, Debug}` run at arbitrary depth
inside operations that cannot take a context. The frame that HOLDS
`&mut ExecCtx` and is about to run a comparing or printing operation
loans it into the thread-local as a type-erased handle for that
operation's duration (`coretraits::with_hooks`, over
`abstract_value::with_value_hooks` — per-holder reborrow, save/restore
so loans nest). Armed sites: the six comparison operators, the
`CachedArgs` family (min/max/all/sort/the map builtins), `uniq`, the
map literal and `m{key}` nodes, `FusedKernel::update`'s invocation, string
interpolation, and the print family. No loan — another thread, a
context with no core impls (probed before arming) — means the
structural case: publisher dedup, the wire and the REPL's handle-side
echo stay structural, the conservative answer for representation
machinery.

**The dispatch.** A per-context registry (`CoreHookSites::sites`,
keyed `(Method, AbstractId)`) holds hook CALL SITES — a `genn::apply` of
the impl's method binding over synthesized argument bindings, delivered
through `event.variables` like a collection slot's callback; resolved
per (trait, tag, instantiation) on first sight (`SiteEntry::by_type`),
the entry checked against its `coretraits::Version` (the trait's impl
list and the registry's reload generation) at every dispatch
and rebuilt when the implementation list changed, so an impl a dynamic
module loads later is consulted; a POOL per key so a re-entrant
comparison (an impl whose body compares its own
type) mints a fresh site per activation. Every dispatch delivers its
arguments FIRED: a dispatch is a fresh logical invocation. A dispatch runs as often as its consumer
compares or prints (a sort, a map's rebalance, the self-probes, a
kernel recomputing a stale part), so core declares every core-trait
method `#[pure]`, which the check holds each body to (**Declared
requirements** below).

**THE BOTTOM-KEY RULE.** A bottoming implementation inside a Value
comparison cannot bottom the chunkmap, and a structural fallback per
PAIR breaks the total order (two orders mixed is intransitive), as does
any constant answer for bottoming pairs. Per KEY it is total, and it is
the NaN rule: a key the implementation bottoms on sorts below every
real key and equal to its fellow bottom keys; real pairs answer by the
implementation. Bottomness is detected by SELF-PROBES (`cmp(k, k)`),
run only on the bottom path; a pair that bottoms while neither key
self-bottoms is an inconsistent implementation — warn and answer
`Equal` for `Ord`, and `false` (unequal) for `Eq`; the warning names that
answer. `eq` otherwise follows the same bottom-key classification. A bottoming `fmt` renders
structurally with a warning (printing has no algebra to preserve).
`a == b` on a hooked type with a bottoming impl therefore answers by
the bottom-key rule like every other consumer rather than bottoming
the operator — uniformity over per-site behaviour.

**Parametric `Eq` and `Ord` impls.** An `Eq` or `Ord` impl on a
parametric abstract type `T<'a, ..>` must cover every instantiation of
`T` through one uniform impl (`traits::check_core_eq_ord_head`): its
head must take `T`'s own distinct type parameters with no concrete
specialization (`impl Eq for Opt<i64>` and `impl<'a> Eq for Pair<'a,
'a>` are refused), no bounds beyond what `T` itself declares, and every
parameter bound must be **union-closed** (`Env::is_union_closed_bound`:
allowing `Any`, `Ordered`, `Discernible`, `Data`, `NoError`, `NoFun`, `Concrete`,
`Number`/`Real`/`Int`/primitives, and concrete types/unions covariant
in head parameters; refusing `Singleton`, `OneNumber`, `Function`,
`JsonData`/`TomlData`/`PackData`, all traits — including `Eq`, `Ord`,
`Display`, `Cast`, user and constructor traits — and
contravariant/invariant cross-parameter bounds). A method therefore runs
over a union wherever two instances meet, and what it may ask of its
declared parameters holds there too: `Ord::cmp` and `Eq::eq` take a union
as `<` and `==` do, so the body is checked once. `Display::fmt` alone does
not take every union (it is refused, as a user's trait is, where two members
share a runtime form or one holds a function), so a declared variable takes
it only where its bound says so: the bound is `Display`, or admits no such
union (`Type::unions_dispatch`: `Number` and `[i64, string]` do, `Ordered`,
`Array<Ordered>` and a recursive type do not). That holds in any body; the
head of an `Eq` or `Ord` impl may not name `Display`, so its methods write
`"[x]"`. Pins
`lang::traits::d100_*`, `display_fmt_*`.

Because one impl covers every instantiation and its bounds survive
unioning, two values of `T` at different type arguments (or one holding
`Bottom` from an undecided constructor) compare through that single impl
at the union of their parameters (`GxAbstract::common_typ` lifts
`Bottom` and unions differing parameters, e.g. `Job<[i64, string]>`)
with zero structural fallback on mixed pairs. `Display` and `Cast` are
unary and remain free to specialize or add bounds.

**Declared requirements.** A trait method may require `#[pure]` or
`#[sync]` of every body (`TraitMethod::attrs`, `TraitMethodDef::
requires`, validated by `traits::method_decl`): an implementation's
method and the default are judged from the definition alone when the check
ends (`traits::Requirement`, a `Pending` of the input), so `--check`
refuses what a build would, and an impl with parameters is judged as one
without. The definition's check records what it does at types it has not
decided (`OpenUses`: a trait's method by its receiver, an `==` or a
builtin's equality by what it compares), and its callees' and callbacks'
at the types they are used at; the types settle with the definition, and
`analysis::settled_facts` then finds each receiver's implementation. One
still open (a method called on the impl's own `'a`, or a sibling on its
`Array<'a>`) has what the trait declares of the method, so the called trait
must require `#[pure]` or `#[sync]` too
(`lang::traits::generic_impl_sync_method_*`).
A function the check cannot trace (held in a structure, the method's own
`self` included, or returned by a call) is judged async. A label's default
counts where a call leaves the label out, a recursion's own calls included,
and a recursion counts what it hands to a parameter it calls. A function of
a module checked beside this one has no definition yet: its call is an
`OpenUse` too (`Calls`, `Hands`). The method's own function parameters stay the
caller's to supply: both assertions are compiled onto the body as well,
and the analysis judges each instance like a written one's. A passed
`#[pure]` assertion is recorded on the definition
(`LambdaDef::pure_passed`) so later compiles do not judge it again; a new
call instance or a reloaded definition is. `#[pure]` allows diagnostic
output (`IoCall::diagnostic`, `dbg`; `LambdaFacts::world` is Io
without it) and warns of it once per definition, and refuses capturing a
`let mut` binding (written or not) directly or through a callee
(`LambdaFacts::reads_written`).
The core traits require `#[pure]`: how many times a hook runs is the
consumer's implementation detail, and two engines must agree, so a
stateful, effectful, or written-state-dependent method has no meaning.

**Trust and consistency.** Purity is checked; consistency is not: an
impl that is not a consistent total order corrupts its maps exactly as
in Rust. Direct self-dispatch inside an abstract type's `Eq`, `Ord`, or
`Display` impl (`a == b`, `a < b`, `"[w]"`) is refused at `--check`
(`Impl::check_core_self_recursion`, naming `{param}.0`, while allowing
structural recursion on pattern-bound sub-values in `select` arms), and
`dispatch_hash` hashes `g.payload` when `Eq::hash` returns an abstract of
the same `(id, params)`.
An `Ord`-keyed map consults `Ord` only (like `BTreeMap`); keeping `Eq`
consistent with it is the implementor's duty. A core-trait
implementation for a Rust-backed abstract is REFUSED
(`traits::check_target`): the core traits ride the value through
`GxAbstract`, and a Rust-backed value has no payload for the impl to
read, so such an impl would compile and never be consulted. The
refusal is the IMPLEMENTATION's, never an interface declaration's: at
signature time a hidden `type X;` has no representation yet
(`check_target`'s `declared` flag).

The dispatchers are the operators (`CallSite::lower_core_call`:
`Eq::eq(a, b)` ≡ `a == b`, `Display::fmt(x)` ≡ `"[x]"`, `Ord::cmp(a, b)`
lowers directly to a three-way `Cmp` node calling `Value::cmp` once), and
`Eq::eq` and `Ord::cmp` take what the operators take: any union, though
`other` is `self` too, since no member is tested (`Type::bound_refusal`).
A call's self is the union of its arguments' types, and `==` compares both
at it, so `Eq::eq(1, "a")` is false where `1 == "a"` is refused (pin
`lang::traits::core_comparison_methods_take_a_union`). The
dispatchers work on every value, and a known type holds all three but for
what `==` and `<` refuse and the unions `Display::fmt` does (above); a
declared variable holds the ones its bound implies. A core-trait impl
method (`Eq`, `Ord`, `Display`, or `Cast`)
may capture a `let` only if that `let` stands above the first use of the
type in the compilation unit (`coretraits::check_core_impl_captures`, one
walk in text order). A use is a statement that mentions the type and does
more than build values, the captured `let`'s own initializer included. One
that only builds values can run no method: literals, constructors,
functions, tuples, structs, arrays, lists, reads of `let`s, and a block of
such statements (`only_builds`; a map literal compares its keys, and any
operator, access, call or interpolation may run code). A statement mentions
the type by a type it holds, through an alias or another abstract type's
representation too (comparing a wrapper compares what it wraps), or by reading
a name whose own text mentions it, so the call `f(1)` of a function that
compares is a use where the `let f` is not; no call is followed. A `trait` or
an `impl` runs nothing where it stands. The text of an impl belongs to the
first use that can run it: one by which its trait has been mentioned (a core
trait's impl needs no mention, an operator or a print runs it) and, where its
target is an abstract type, that type too (`Uses::used`). So `T::m(1)` above
`let k` is a use of `P` when an `impl T for i64` anywhere below it, in another
module or in an earlier input compares two `P`s, and an `==` of two `Q`s is one
when `Q`'s `Eq` does; the refusal ends "through `impl T for i64`". Which impl
the call takes is not asked, so an impl of `T` for a type that is not abstract
counts at every mention of `T`. In the same way a method that calls `T::m`
reads the `let`s that every impl of `T` reads in `m` (`called_methods`). A
`let` inside the initializer of one a method reads is part of it and needs no
place of its own; the refusal names the outermost `let` the impl is not itself
in (`Uses::outermost`), a function's too where its block makes what the
function reads. It says to move that `let` above the use, or, where its own
initializer is the use, to have it only build values (pins
`lang::traits::core_trait_reads_*`, `core_trait_capture_*`,
`core_trait_function_*`).
A dynamic module may not implement a core trait for a
`sig`-declared type without declaring the `impl` in `sig`. Maps built
before a late `impl Ord` arrives (e.g. in a later REPL input) or before
a dynamic module reload changes a `sig`-declared `Ord` method's text
keep their previous key order and must be rebuilt; the compiler emits a
warning in both cases (reloading a dynamic module whose `Ord` method
text is unchanged emits no warning).
`bind::lower_over_operands` is the lowering device for union dispatch
and `Eq`/`Display` dispatcher sugar — operand NODES move into `let #x`
bindings, never recompiled source (recompiling at typecheck1 cannot see
a lambda's parameters).

## 7. v1 as built

**Syntax** (`expr/parser/traitexp.rs`): `trait T { val m: fn(self, ..)
-> R [= default]; .. }`, `impl[<'a: C + D, ..>] T for Target [{ let m =
..; .. }]` (the bodiless form declares an impl in a `.gxi` or
implements an all-defaults trait), both also signature items. The
receiver type is spelled `self` — parsed as the type variable named
`self` (`typexp::self_tvar`), so same-named occurrences alias like any
quantifier; a fn-type positional written bare `self` is `self: self`;
`self` is also legal as a lambda parameter name and a bare expression.
Bounds join with `+` (`typexp::bound`, flattened to one `(tvar,
conjunct)` pair per member). A value path may carry an uppercase
interior segment (`Read::read`, `io::Read::read` — `valpath`).

**Identity and registries** (`env.rs`): `TraitId::of(scope, name)` is
path-derived like `AbstractId`, so an interface's declaration and the
implementation's re-declaration are one trait. `Env.traits` maps names
per scope (lexical, like `typedefs`); `trait_defs` (by id),
`trait_methods` (dispatcher `BindId` → `(trait, method)`) and `impls`
(per trait, a list of `ImplDef`) are GLOBAL like `names`. The first
registration is the definition of record; a re-declaration adds its
compiled default bodies through `set_trait_defaults`. A declaration
deleted while a function value names one of its dispatchers is kept for
that function, record and impl entries (`Env::kept_traits`;
`design/module_system.md`, "A function keeps the trait it dispatches
through"). The trait's own
scope `<mod>::T` is entered in `env.modules` and its dispatcher
bindings live there — which is all it takes for `T::m` paths and `use
T::m` to ride the import engine. Default bodies compile as typed
bindings in a block under the DECLARING module (so they see its items)
with the trait scope glob-imported (so siblings are callable bare);
impl methods likewise under a per-impl scope. A method block binds its
names at its end (`compile_block_children`), so in a method a bare
method name is the dispatcher, whether the method it names is written
above or below; only a `let rec` method's own name is itself, in its
own body. A runtime method is so never called bare either, and no
method's name is written or borrowed `&mut`. Pins:
`lang::traits::impl_method_calls_its_sibling_through_dispatch`,
`generic_impl_method_calls_its_sibling_on_its_elements`,
`impl_method_runtime_sibling_*`. A method lambda takes the
declared signature (at the target) as its own parameter annotations
(`annotate_lambda`), which is what lets `|c| c.0` see `c: Counter`.
A method's `let` takes the signature as its annotation, where it writes
none, whatever its value is but a read of a binding: past parentheses
and a block's final expression, a name, or a field or tuple of one
(`signature_of`, `reads_binding`). That one is typed as a `let` of the
read is, so a read of a generalized binding (`let put = f`)
forwards its scheme and each call copies it, as a `val`
implemented so does (a field read like `s.g` is a monomorphic instance
and is refused under a polymorphic method, as `book/src/udt/traits.md`
says). `implements` then holds the binding's own type to
the declaration, which may be less general but not wider (a wider
result, a narrower `self`), as a `val`'s may not; the refusal says so
and names the lambda, which takes the declared type
(`design/module_system.md`; pins `lang::traits::method_value_read_*`,
`default_method_value_read_*`,
`method_value_made_by_a_call_under_a_wider_declaration`).
Where a method's `let` took the signature, the signature's variables are
the declaration's and the value decides none of them: they are held
rigid while the impl's body, or the trait's defaults, are checked, and
the trait's own are again where the impl holds the method's type to it
(`traits::hold_declared`). A written member holds no rigid cell
(`design/tvar_constraints.md`, "A union's member takes a type by rule"),
so a variable beside one under one constructor, ahead of the position
that decides it (`val m: fn(self, x: [Array<'a>, Array<string>], y: 'a)
-> 'a`), is the method's own variable there, whether the lambda leaves
`x` to the declaration or writes the declaration's type. A value
narrower than a declared variable (`|s, x: i64|` under `x: 'a`) is
refused where the `let` holds it, "fn(self: i64, x: 'a: unbound) -> i64
does not contain fn(s: i64, x: i64) -> i64". An annotation the method
writes on its own `let` is a `let`'s: its variables are the value's to
decide in the order written, so `let m: fn(self, x: [Array<'c>,
Array<string>], y: 'c) -> 'c` under that declaration gives 'c to the
written member and is refused, "signature has type variable 'a where
implementation has string", and with `y` first it holds (pins
`lang::traits::method_variable_beside_a_written_member_*`,
`default_method_variable_beside_a_written_member_ahead_of_its_decider`,
`method_narrower_than_a_declared_variable_is_refused`,
`method_let_annotation_variable_*`).
A method that took the signature is that signature, so the impl's last
containment, which holds an annotated method or a binding's read to the
declaration, passes it by. The positions the declaration fills into the
lambda are the declaration's own cells, `self` apart: the `let`'s
annotation and the lambda's signature mint each cell once
(`bind::Bind::compile`, `lambda::MethodCells`), so the declared variable
beside a written member under a place the declaration holds from above
(its result, a callback's parameter) is one cell on both sides of the
`let`'s containment: `val m: fn(self) -> [Array<'a>, Array<string>]` runs
with `|s| ["x"]`, a default alike, and a callback's parameter alike (pins
`lang::traits::method_result_variable_beside_a_written_member`,
`default_result_variable_beside_a_written_member`,
`method_callback_variable_beside_a_written_member`,
`method_variable_beside_a_written_member_in_a_block_value`). A type the
lambda writes names variables of its own, even one named like the
declaration's, so `|s| -> [Array<'a>, Array<string>] ["x"]` (and an
annotation over `'c`, and a read of a generic binding) is refused as an
undecided taker, and runs with the place written as the member it gives,
`|s| -> Array<string> ["x"]` (pin
`method_result_variable_beside_a_written_member_written`). The refusal at
the method names that remedy, or leaving the type unwritten, in place of
the relation's own hint, which has no place to write one
(`traits::taker_refusal`; pins `lang::traits::method_*_beside_member_names_remedy`).
In an impl, `self` is the impl's target in every type the impl writes,
as a default's `self` is its trait's: a method's `let` annotation, its
lambda's parameters and result, and a lambda, `let`, cast, `never<T>`,
type test or `type` anywhere in its value, and the `val`s (the bounds
their headers declare included) and `type`s of a module's signature
there, a dynamic module's or an interface's (`traits::self_as_target`
substitutes it before the method compiles; a generic impl's target keeps
the head's variables). So `|s: self, x|` in
`impl T for i64` is `|s: i64, x|`, `[self, 'c]` is `[i64, 'c]`, and a
written `self` that disagrees with the trait (`x: self` where the trait
declares `x: string`) is an impl that does not implement it.
The signature a method is held to is the trait's at the target
(`traits::method_sig_at`): `self` is the target in its parameters, its
result and its variables' bounds alike, and a variable of the trait
named like one the target holds is renamed apart, in the bounds that
name it too. So under `val m: fn<'b: [self, null]>(self, x: 'b) -> 'b`
both `'q: [self, null] |s, x: 'q| -> 'q x` and `'q: [i64, null] ..`
implement it in `impl T for i64`, `'q: self` does not (`implements`
refuses a bound the declared one does not imply), and a body that writes
no bound reads `x` under `[i64, null]` (pins
`lang::traits::impl_method_written_bound_*`, `generic_impl_*bound*`,
`default_reads_a_bound_holding_self`). Each impl reads such a bound at
its own target, and a call narrows only the receiver, so a union self
cannot be dispatched over a trait with one: the union does not
implement the trait, as where another parameter is `self`, and the
refusal names the method and the select to write (`trait_refusal`; pins
`lang::traits::union_self_*`). `self` as the result alone stays: the
call's type is the union of the members' results.
The target's names mean what the head reads: they are resolved before
the substitution, so a block in the method that declares a `type` of
one of those names does not take `self` (nor is the reader warned of
it). A `type` names only its own parameters, so one that writes `self`
in a generic impl, whose target holds the impl's variables, is refused
(`type P<'b> = ..` applied as `P<'a>` is the form). A module's signature
names only variables of its own (each `val`'s are its quantifiers), so
one that writes `self` is refused in a generic impl, and in a default,
where `self` is the trait's variable (`traits::default_module_sigs`);
it writes a variable of its own (pins
`lang::traits::{generic_impl,default}_self_in_a_module_signature_refused`).

**Constraint discharge** (`typ/contains.rs`): a trait `Ref` on the
left of `contains` is the predicate `trait_contains`: ⊥ yes, `Any` no,
a union iff every member its dispatch tests (below), no member's dispatch test
is or holds a function (`dispatch_holds_fn`, including functions inside an
abstract type's type parameters, while allowing a parameterless abstract type
wrapping a function), and no method of
the trait takes `self` beyond its receiver (`TraitDef::
self_beyond_receiver`: in another parameter, in the bound of a
variable its signature holds, through bounds, or where its result takes
a value of it in: under a function's parameter an odd number of times,
as a writable reference's referent, or as an abstract type's parameter,
through the typedefs it names
(`Type::mentions_self_taken_in`), since the dispatch's arms return each
member's own function, reference, or invariant abstract value where the
declared result takes the union; `self` as data or as what a returned
function returns is fine), an open cell yes
(the tvar merge carries the conjunct) unless it is RIGID without the
conjunct, a typedef by its expansion, anything else by
`Env::find_impl` — abstract targets by id and parameters (shared with
`Env::implements_type`, `casts_type`, `compared_rep`, and
`reference_rep`), other heads by unification against a fresh
instantiation (head bounds discharge through the cells) then equivalence;
a type with an open interior cell never matches. A trait on the right is contained only by
`Any` or itself. `settle` never picks a trait conjunct as a witness; a
cell bounded by traits alone stays open. A bound's reference resolves
once, like a typedef's: the seed walk at a definition's check
(`DefTable` rows, `Type::seed_refs`) fills its resolution cell with the
trait (`Resolution::Trait`), so an instance built at run time, after the
block that declared the trait has left the environment, checks the bound
from the cell; `trait_of_ref` reads a filled cell and walks the table
only for an empty one.

**Dispatch** (`node/callsite/`): `try_static_resolve` finds no
lambda behind a dispatcher `Ref` and calls `resolve_trait_call`: the
instantiated signature's self-argument type, resolved and
alias-expanded, selects the impl (or the trait's default); the call's
function node is RE-POINTED at that binding and pre-bound statically
when the lambda is known — after which it is an ordinary static call.
<!-- CR claude for claude: [doc-drift/low] This describes something the check refuses. A
trait method with a defaulted label is rejected where it is declared ("trait methods do
not support defaulted labels", node/traits.rs), `CallSite::decided_methods` does not
exist, and the `method_own_default_*` and `trait_body_default_beside_*` pins named here
are in no test file. Replace it with the rule as built, and drop the clause about "one
with an optional label" from the paragraph on a method named as a value. `fn_below` and
`callsite::Judge` are gone too, and are still cited by design/must_reject.md (family 7),
design/tvar_constraints.md (`Solving::fn_below`) and comments in typ/bounds/relate.rs,
typ/bounds/copy.rs and node/lambda/gate.rs. probe:
design/review-2026-12-26/repro/t-fntyp-trait-default-label.gx (t-fntyp-03) -->
A call that omits a method's labeled default is judged at the check as a
named function's is, against the default of the impl its self type
decides (`CallSite::decided_methods`: no open cell, no constructor or
structural core trait); a union self judges each member's impl default,
every member against its own copy of the signature as the arguments left
it, since the lowered call is one call per member and the members' variables
are separate instances. Pins
`lang::traits::{method_own_default_conflicting_with_an_argument_refused,
trait_body_default_beside_an_argument_of_another_type_takes_both,
method_own_default_holding_a_defaulted_fn_conflicting_refused,
method_own_default_of_a_union_self_member_conflicting_with_an_argument_refused,
method_own_default_of_a_union_self_fitting_its_arguments,
method_own_default_is_left_to_its_calls}`.
An open self type inside a definition gate is the polymorphic case,
left for the instances; open at depth zero is the compile error. A self
type holding a declared (rigid) variable is a constant to the impl
lookup (`find_impl_with` refuses only `has_free`): `impl<'b: Show> Show
for Array<'b>` serves `'a: Show |x: Array<'a>|`, and the impl's bounds
are handed to the declared variable as a body's call hands it one, so
each call checks them. One holding an open variable is refused: two heads
that fit it would each commit a guess. A
union self type lowers the call to `{ let #s = self; let #a_i = arg_i;
..; select #s { M as #t => #bind::N(#t, #a_i, ..), .. } }` — `#bind::N`
being the compiler's private spelling for a binding by id — and the
`CallSite` delegates every `Update` method to the lowered node. The
check asks its question of `Type::dispatch_members`: the union flattened
through its names, each named type expanded once and each member asked
once, in the order first met, so a DAG of named unions costs its names,
not its paths. The arms are `Type::dispatch_arms`, those members one per
type and a narrower one first: of two spellings of one type (each holds
the other: `Array<X>` beside `Array<[i64, string]>`) the first met is
the arm, and a member another holds (`Array<i64>` beside `Array<[i64,
string]>`) is tested before it. Only members that share a constructor
are compared. A member the arms before it leave no value is then left
out, by the walk the select makes of its arms (`could_match` against
what reaches the arm, `diff` by each arm kept): `` Error<[`A, `B]> ``
after `` Error<`A> `` and `` Error<`B> `` has no arm, and its values
take theirs. So no arm is dead. The select types an arm's bind as its
member and its part of each member that shares its constructor, so such
an arm takes its bind at the member's own type (`M as #t => { let #t: M
= #t; #bind::N(#t, ..) }`), which a generic impl's head then matches as
it did in the check (pins
`lang::traits::trait_union_dispatch_{one_type_spelled_twice,
member_another_holds, member_the_others_cover}`,
`typ::setops::tests::dispatch_arms_are_one_per_type_narrower_first`,
`dispatch_arms_leave_out_a_member_the_arms_before_cover`).

**Members that cross are refused.** Two members cross where one value
may be a value of both and neither holds the other (`Array<[i64,
string]>` beside `Array<[i64, null]>`, which share `[1]`). The order
`dispatch_members` met them in is the sorted union's, and a name sorts
by its spelling, so the arms would give a value of both to an impl
chosen by how a typedef is named. The call is refused instead
(`Type::dispatch_crossing`, asked by `trait_contains` in the check and
again where `resolve_trait_call` lowers the call), and the refusal names
the annotation: give the value one member's type. Impls are not
restricted, and a select written by hand gives a shared value to the arm
written first. One impl serving both members changes nothing: it would
still run at one member's type or the other's. What is shared is
`Type::shares_value`: `could_match` either way, where two arrays, two
lists and two maps share the empty one whatever they hold, and two
instantiations of an abstract type made in Graphix share a value only at
the same parameters, which a value carries. A value is finite, so a pair
of names met again inside itself is apart, and what is found apart resting
on a pair still in progress is kept only once that pair is done:
`type Ti = [`L(i64), `N(Ti, Ti)]` and `type Ts = [`L(string), `N(Ts,
Ts)]` share no value. One typedef at two
parameters that are apart shares what its expansions share, so the walk
expands it there: `(Arr<i64>, i64)` beside `(Arr<string>, i64)` over
`type Arr<'a> = Array<'a>` share `([], 1)`. So `[Array<i64>,
Array<string>]` is refused too, and `[Array<i64>, Array<[i64, string]>]`
is not: the narrower is tested first, by rule. An open cell is any type
it may yet bind. A member holding one crosses whatever it may share a
value with (`('a, Array<i64>)` beside `(string, Array<string>)`), so a
generic definition is refused where one of its instances would be. Two
members that are instantiations of one abstract type made in Graphix
never cross, a cell in their parameters or not (`[W<'a>, W<i64>]`): they
are one type or share no value. A member that is an open cell is left
to the form rule (`dispatch_collision`), so
`['a, null]` dispatches; with typed bounds it crosses a member whose
form another type shares where every bound may share a value with that
member. Two recursive types met again inside their own pair are read as
sharing a value, as `could_match` reads them. Pins
`lang::traits::trait_union_dispatch_{members_that_cross_refused,
members_that_cross_named_s_n_refused,
members_that_cross_named_a1_b1_refused, crossing_members_one_at_a_time,
two_arrays_cross_refused, two_tuples_cross_refused,
crossing_under_an_impl_bound_refused,
declared_variable_may_cross_refused, ring_of_members_refused,
members_apart, one_typedef_at_two_parameters_refused,
one_typedef_at_two_parameters_named_refused,
recursive_typedef_at_two_parameters_refused,
one_typedef_at_two_parameters_apart,
crossing_names_an_inferred_union}`,
`typ::setops::tests::dispatch_crossing_is_a_shared_value_neither_member_holds`.
The generated select fuses over a union of primitives
(`lang::traits::native_on_a_union_dispatch` holds a `#[native]` call);
over a union of abstract types it de-fuses (coverage residue). A
dispatcher is only ever a call's own function: a trait method named as a
value is its eta-expansion at the method's signature
(`node/compiler.rs::eta_dispatcher`: `Desc::desc` is `'#self: Desc
|self: '#self| -> string Desc::desc(self)`, its variables generic as
written ones are), an ordinary function value that can be passed,
stored, written and called polymorphically. It carries the trait's
names, so a message or a hover prints the method's signature
(`fn<'b: Number>(self: T, x: 'b) -> 'b`): its parameters', except one
named like the method as the body calls it (`use T::m`), which takes
`#eta<i>`, and a label of that name, which the body cannot rename: there the
body calls the trait's own path (`T::m`) or `self::m`, whichever reaches the
same binding from the value's scope, and a value where neither does is
refused naming the fix (`eta_dispatcher`, `unhidden_path`; no binding id
appears in the body, so it prints as written and an image holds a plain
path); its variables', except that the receiver is `#self`, as
`|self: T|` names its quantifier (`self` would name an impl's receiver),
and an unbounded variable a definition around it declares is numbered
apart (`'a1`), since by name it would be that definition's (a bounded one
is the expansion's own, its constraint declares it). A lambda declaring
`'#self`, a name no source writes, is a lowering's (`Expr::is_lowered`),
so a refusal's chain never quotes the expansion's text. Pins
`lang::traits::trait_method_value_{prints_the_traits_names,
variable_named_like_an_enclosing_one,
bounded_variable_named_like_an_enclosing_one,
parameter_named_like_the_method, label_named_like_the_method,
label_named_like_the_method_out_of_reach, frames_quote_the_program}` and the
language server's `a_trait_method_value_hovers_under_the_traits_names`.
A variadic method has no
expansion (a lambda cannot pass its rest on) and is refused as a
value, and so is one with an optional label: its default is each
impl's, which no expansion can give.

**A value occurrence is a call site.** A reference to a GENERALIZED
binding — a let-bound lambda, an interface `val`, a trait dispatcher,
or a `let g = f` forwarding one (`Env::poly_binds`) — instantiates the
signature afresh in `Ref::typecheck0`, exactly as `CallSite::typecheck0`
does for a call, with the same knots kept on the definition's own cells
(a self-reference inside the definition's gate, a fn-typed parameter
during its gate, the instance being elaborated). Typecheck time, not
compile time: the definition's gate must have recorded the body's facts
first, and a call site typechecks a `Ref` argument ahead of its operand
pre-bind so the pre-bind never sees the definition's cells. Without
this a polymorphic lambda used as a value at one type pinned its cells
for every later use (`array::map([1], f); array::map([1.5], f)` was
refused).

**Argument-position traits** (`Type::rewrite_trait_args`): a trait as
a parameter's type becomes a fresh quantifier named `#<param>` bound by
the trait (rigid in the def gate, printed back as the trait); a trait
anywhere else is an error. Applied at `Lambda::compile`, `bind_sig` and
`deftype`, after `scope_refs` — which re-mints type variables WITH
their cell constraints, so a bound written in a `let` annotation or a
`.gxi` `val` is enforced.

**Targets**: `check_target` (`node/traits.rs`) enforces §4 —
`package_root` of the scopes decides the package; a whole program
outside any package is one package, so sibling modules may implement
for primitives. `register_impl` refuses overlapping heads
(`heads_overlap`: fresh instantiations contain each other either way).

**Interfaces — a declared impl is the entry of record.** `bind_sig`
registers a `trait` item like a typedef (the declaration is prepended
to the implementation's body by `add_interface_modules`; a written
re-declaration must match) and an `impl T for X;` item as a `declared`
impl whose method bindings are minted from the trait's signatures at
the target. The implementation's `impl T for X { .. }` in the same
module FULFILS it (`register_impl` returns the declaration instead of
registering the implementation) and `check_sig` proxies each declared
method binding to the binding behind it — the implementation's own for
a method it writes, the trait's default for one it leaves — exactly as
a `val` proxies (`node::module::Proxy`; the default's binding is
shared, so its production is copied, not moved). Every consumer
therefore resolves to the SAME bindings whether it compiled before or
after the implementation exists, which is what a dynamic module needs:
its consumers compile against the signature alone, and a reload mints
fresh implementation bindings behind unchanged declared ones. Static
modules take the same path. A loaded body's own calls are the
exception: they resolve to the body's own method bindings and defaults,
which a function made in it keeps past a reload
(`design/module_system.md`, A load keeps what it registered). A dynamically loaded source is
`typecheck1`'d and has the signature's declarations spliced in like a
file, so a sig-declared trait is in scope in the source it governs.

## 8. The io traits

io was the feature's first client and its acceptance test; the old
`Stream<'a>` and its phantom tag are gone and the API break was
accepted pre-release.

**A nominal type a stream, one representation.** `sys::fs::File`,
`sys::tcp::TcpStream`, `sys::tls::TlsStream`, a type per direction of a
child's pipes (`sys::process::ChildStdin`, `ChildStdout`,
`ChildStderr`) and of the process's own streams (`sys::io::Stdin`,
`Stdout`, `Stderr`), the memory cursors and `sys::io::Buffered` are
Rust-backed abstract types (body-less in their `.gxi`s), each
implementing only the traits its direction allows, so a read of a
write-only stream is a type error. Behind each is one handle (`Halves`:
the two halves locked apart, the read buffer, close) over a boxed tokio
IO object of whatever type its maker gives (`StreamKind`): read, write
and close are the same code whatever the object, and an operation on
the whole object (a seek, a TLS upgrade) asks for the type it needs.
What makes them distinct Rust types (which is what the abstract
registry keys a UUID on) is a marker parameter: `Stream<K: StreamMark>`
with a `stream_kinds!` list minting the markers and wrappers
(`graphix-package-sys/src/lib.rs`). Each registers the trait object
`dyn StreamHandle` with netidx-value's trait registry, and `stream_of`
asks a value for it (`Abstract::as_dyn`), so the io builtins are shared
and a stream type of another package joins by registering the same
trait. The TYPE says which operations are legal and the trait
implementations enforce it.

**A trait a Rust object stands behind.** A builtin handed a value typed
by a trait can use it through a Rust trait object only if every type
that implements the trait registered the object. A package says so of a
trait (`typ::register_native_trait(path, TypeId::of::<dyn Tr>(),
instead)`, from its `defpackage!`'s `registered` hook, which also
forces its wrappers so the registry is full before any check), and
`check_target` then admits an impl of that trait only for a Rust-backed
abstract type whose registration has the object
(`Abstract::has_trait`), refusing any other with what to do instead.
`sys::io::BufRead` is the one such trait: the readers written in Rust
take any `BufRead`, a type written in Graphix does not implement it, and
a reader written in Graphix becomes one through `sys::io::buffered`
(`design/stdlib_notes.md`). `Read`, `Write` and `Lines` stay open.

**The traits** (`sys/graphix/io.gxi`): `Read { read; read_exact =
default; read_all = default }`, `Lines { lines; lines_batched }`,
`Write { write; write_exact = default; flush }`, `Close { close }`,
plus `sys::fs::Seek { seek }` and `sys::tcp::Socket { shutdown;
peer_addr; local_addr }` (implemented by `TlsStream` too — a TLS
session is still a socket). `read` is the only method a `Read`
implementation must supply; `read_exact` and `read_all` are Graphix
over it, and the system streams OVERRIDE `read_exact`/`write_exact`
with the builtin, which loops under one lock. That split is the
payoff: a stream written in Graphix gets the derived methods for free,
and the native ones keep their exact behaviour.

`Lines` is its own trait rather than a `Read` default because framing
is at the BYTE level: a multi-byte character split across a read
boundary is destroyed by decoding each chunk on its own, and nothing
the caller controls decides where the boundary falls. Deriving it in
Graphix would need a byte-level search vocabulary and would change the
delivery cadence; fold it into `Read` if that vocabulary lands.

**The defaults are reactive loops**, and their accumulator connect
must be gated on the chunk: `acc <- b ~ buffer::concat(acc, b)`, never
`acc <- buffer::concat(acc, b)`. A connect fires when its RHS fires,
so the ungated form re-fires on its own write — the counter idiom
(`x <- x + 1`) by accident.

**Consumers**: `toml` and `xls` parse from `bytes`/`string` and
serialize to them. `json` and `pack` do too, and read and write a stream
of values besides: `read` takes text, or the next value of a `BufRead`,
`read_many` reads one to its end in batches, and `write`/`write_many`
write to a `Write`. The stream readers are Rust over the stream handle
(`graphix-package-sys/src/typed.rs`), so the two packages depend on
`graphix-package-sys`.

**Rust-backed abstracts register path-derived UUIDs**
(`abstract_wrapper!`, `impl_abstract_arc!`'s path form), which makes a
runtime type test on one exact and trait dispatch over a union of them
work (`Socket` over `[TcpStream, TlsStream]`,
`socket_union_dispatch`). Explicit predicates on Rust-backed abstract
types are therefore accepted; the contract is the package's —
`abstract_wrapper!` or your values match no type test. The test is
NOMINAL, not a full type check: parameters are not carried at runtime.

**API**: `Read::read(s, n)`, `Seek::seek`, `Socket::shutdown`;
`process::Redirect` is the redirect config (the name `Stdio` freed for
the handle); `Child`'s pipe fields are `[ChildStdin, null]`,
`[ChildStdout, null]` and `[ChildStderr, null]`. A TLS upgrade
CONSUMES the TCP handle: the session moves into the returned
`TlsStream` and the handle passed in is left empty, so a stray
plaintext read on it errors instead of silently reading the encrypted
session; a failed upgrade leaves it untouched.

## 9. Supertraits, markers and sealed traits

Built 2026-11-30 (Eric, D66 in the CR discussion file), for
`CoreCollection`: the type a builtin written in Rust takes where it
walks any of the runtime's own collections.

**Supertraits.** `trait Sub: Base + Other { .. }` names traits a type
that implements `Sub` implements too (`TraitExpr::supers`,
`TraitDef::supers`, resolved where the trait is declared by
`traits::supertraits`). Two rules carry it:

- *What holds the trait holds its supertraits.* A declared variable
  bounded by `Sub`, and a parameter typed by it, is used where `Base` is
  asked for: a call of `Base::f`, a function bounded by `Base`. One
  question answers it, `Env::trait_extends(sub, sup)`, asked where a
  rigid variable's conjuncts are read (`Type::trait_holds_inner`) and
  where one trait is held to another (`holds::step`, through which
  `Type::implies` goes). A method is still named through its own trait
  (`Base::f`, never `Sub::f`).
- *An implementation stands on its supertraits'.* `impl Sub for T` is
  refused unless `T` implements each supertrait, naming the impl to
  write. It is judged at the impl's check (`Impl::supertraits_implemented`),
  when every impl of the block is registered, so the order they are
  written in decides nothing.

A supertrait is a trait already declared, named once. That makes a
cycle unwritable, and it is why an interface's trait with a supertrait
is spliced into the body in interface order and not ahead of it
(`resolver::needs_no_value`).

**A marker.** A trait's receiver is a type or a type constructor
(`TraitDef::hole`), and a trait inherits which from its supertraits: one
with no method of its own over a constructor trait is a constructor
trait, so `impl Mine for Array<'_> {}` and `c: Mine<string>` are
written. Supertraits that disagree, and methods that disagree with
them, are refused (`Env::deftrait`).

**The element of a trait-typed parameter.** `c: Collection<string>` is
`'c: Collection, c: 'c<string>`: the one argument a constructor trait's
name takes is its element (`Type::trait_param`, in a definition's own
parameters and in a signature's, `rewrite_trait_args_inner`). The
argument was accepted and ignored before, so `|c: Collection<string>|`
took an array of anything. More than one argument, and any argument to
a trait over a type, is refused. The bound itself names no element
(`TypeRef::unapplied`).

**Sealed.** `#[sealed]` above `trait` (the one attribute a trait
declaration takes; `TraitExpr::sealed`, read by the declaration in an
interface and from the expression's decorations elsewhere,
`parser::traitexp::sealed_above`) leaves the trait to its own package
to implement, for a type of any package (`check_target`). What holds a
sealed trait is then a set its author closed, which is what lets code
that cannot call a Graphix method take it. Sealing is by package: any
module of the package implements it. The native-trait rule of section 8
is the other closed kind, for a trait a Rust object stands behind.

**`CoreCollection`** (`core/graphix/mod.gxi`) is `#[sealed] trait
CoreCollection: Collection {}`, implemented for `Array`, `List` and
`Map`. Pins: `lang::traits` (`a_trait_stands_for_its_supertraits`
through `an_interface_signature_holds_the_element_of_its_trait_parameter`).

## The rules in brief

- **Traits v1** (`design/traits.md`): static dispatch on the self
  argument's type; a union self lowers to a select; impls are global
  facts; core `Eq`/`Ord`/`Display` ride the value (map keys, sort,
  operators, printers, both engines), `Eq`'s optional `hash` the part
  `array::dedup` hashes (left out, a value hashes by its type alone), and
  core `Cast` the casts and writers (no structural default; these
  methods are never called by a program); a method
  may take `self` only in its result, and no call dispatches it. A
  method's `#[pure]`/`#[sync]` (above its `val`) is asserted of every
  body, each impl's and the default, by the check (`traits::Requirement`); core's
  methods are `#[pure]`, since a hook runs as often as its consumer
  needs. A quantifier bounded by
  constructor traits alone (`'c: Collection`) is a constructor applied
  (`'c<'c#elem>`), as a trait-typed parameter (`c: Collection`) is, and
  an interface's bounds pair with the implementation's through the
  matched types, whichever form each side writes. The io traits `Read`/`Lines`/
  `Write`/`Close`/`Seek`/`Socket` over twelve stream types. `trait Sub:
  Base` makes what holds `Sub` hold `Base`, and an impl of `Sub` stand on
  one of `Base`; a trait with no method over a constructor trait is one;
  `c: Collection<string>` writes the element; `#[sealed]` leaves a trait
  to its own package (section 9).
