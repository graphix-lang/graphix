# Distinct runtime forms for tuples, structs and variants

Status: built 2026-10-18 (Eric: marker tags, netidx unchanged).
Pins: `stdlib/graphix-tests/src/lang/types.rs`
(`discernible_refuses_one_runtime_form`), `stdlib/graphix-tests/src/lang/select.rs`
(`same_form_references_refused` and the open-member pins after it),
`lib_tests::json::untyped_arrays_cast_to_lists_whole`, must-reject
family 10 (`design/must_reject.md`).

## The problem

Graphix values are `netidx_value::Value`, which has no tuple, struct or
variant kind. Without a mark of its own, a tuple, a struct, a payload
variant and a list cell would all be arrays and a bare variant a string,
so no run-time test could tell them apart from an array, a string or
each other, and the checker would have to refuse every select, dispatch
or comparison that needs to (`Type::rep_collision`, "one runtime
form"). New netidx `Value` variants would have changed the wire
protocol, Pack, the archive formats and every Rust reader in both
repositories; the design below changes none of them.

## The design (Eric 2026-10-18)

Netidx is not changed. A Graphix tuple, struct, variant and list stays a
`Value::Array`, with a kind marker flattened into element 0:

- `[TMARK, a, b]` for a tuple;
- `[SMARK, ["x", 1], ["y", 2]]` for a struct;
- `[VMARK, "A", p..]` for a payload variant;
- `[VMARK, "A"]` for a bare variant;
- `[LMARK, h, t]` for a list cell;
- `[AMARK, "Name", data]` for a marked-data abstract value (live
  abstracts remain `GxAbstract`; `to_marked_data` wraps their `Cast` data
  with `Kind::Abstract` and their unqualified type name).

**The markers.** One Rust-registered netidx abstract, `Marker(Kind)`
(`graphix-types/src/rep.rs`), represents all five kinds (`Tuple`,
`Struct`, `Variant`, `List`, `Abstract`) and no Graphix type can name it. It decodes
only inside an image session (`ids::in_session`) or a scoped, validated
binary data read (`rep::decode_marked_data` for pack and db), never in
text or netidx data. So no array's element 0 is ever a marker, and
arrays need no tag.

**Cost.**

- One allocation per tuple, struct and payload variant, with one slot
  for the marker.
- A bare variant becomes an array: constants are shared, while variants
  built at run time or read from data allocate.

**What every boundary does.**

- Text and netidx writers strip markers through `to_data`; their reads
  reconstruct composites through the target's cast.
- Pack and db values preserve composite and abstract kinds through
  `to_marked_data`, encoded on the wire by `rep::encode_marked_data` with
  compact 1-byte kind framing in `0x80..=0x87` (`TAG_TUPLE`,
  `TAG_STRUCT`, `TAG_VARIANT`, `TAG_LIST`, `TAG_ABSTRACT`, `TAG_ARRAY`,
  `TAG_MAP`, `TAG_ERROR`; flat list encoding). `rep::decode_marked_data`
  decodes the compact wire format iteratively with an `owed`-byte OOM
  guard, and still accepts legacy `< 0x80` `Value::decode` bytes under
  `validate_marked_data` (markers only in composite headers, sorted
  struct fields, variant tags, list tails, abstract tags). Other abstract
  values remain forbidden. Abstract values cross through `Cast` and carry
  their `Kind::Abstract` type name tag, so unions of abstracts (such as
  `[B, i64]` and `[Meters, Feet]`) round-trip faithfully.
- Rust readers (the derives, and the gui/tui hand impls that read a
  bare variant as a string) either see stripped values or learn the
  marker.

`rep.rs` and `list.rs` are the only code that knows the forms. This
removes the cross-kind collisions:

- a tuple, struct, variant or list against an array;
- a variant against a string;
- kinds against each other.

**Same-kind collisions remain.** Two maps, two errors, two references,
two functions, and two composites whose parts may collide (`[]` is any
array) are each one kind on both sides, so only types tell them apart.
For `Result<'a, E>` it is a predicate bound on the typedef,
`type Result<'r: NoError, 'e> = ['r, Error<'e>]` (built,
`design/tvar_constraints.md`). Any other
generic union with an open member beside one of these is refused at the
definition, as `==` refuses it today.

## As built

**Forms** (`graphix-types/src/rep.rs`, `list.rs`). One registered abstract,
`Marker(Kind)`, `Kind` one of `Tuple`, `Struct`, `Variant`, `List`,
`Abstract`; a `Value` per kind per thread (`rep::marker`), so pushing one
is a refcount bump no other thread contends. On the pack/db wire,
`rep::encode_marked_data` frames composites and tagged abstracts with
1-byte tags `0x80..=0x87` (while `Marker`'s `Pack` impl still encodes
under image sessions and legacy `< 0x80` reads). `rep::kind` reads a value's marker; `TUPLE_BASE` and
`STRUCT_BASE` are 1. A list cell is `[LMARK, h, t]` and
nil is `[LMARK]`, one value per thread, so `[]` and `[<>]` differ. The strict
readers (`tuple_elems`, `struct_fields`, `variant`, `array_elems`) see only
their own kind; `read_tuple`/`read_struct`/`read_variant` also take data
and report `Parts::Data`, which a cast rebuilds; `GraphixShape` (the
derives) builds marked and reads leniently.

**Data.** `rep::strip` writes a value as data: a tuple as an array, a
struct as its pairs, a bare variant as its tag string, a payload variant
as `[tag, payload..]`, a list as a flat array. `abstract_value::to_data`
writes a value in one walk (`rewrite`): each level's markers go
(`rep::strip_with`) and each abstract value writes as its `Cast`
implementation's data, and a map two of whose keys write as the same data
(`"A"` and `` `A ``) is refused. Its twin `to_marked_data` converts the
abstracts and keeps every form (`rep::map_parts`), so what differs or
orders apart as a value still does: a store's keys and values
(`write_marked_data`). Every reader casts, and db reads every stored value
back through its cast (`data_target`).

**Casts.** A union target tries the members of the value's own class
first, a marked value's own class being its kind and a data string's
being `string` (`in_own_class`, `carries_tag` read strictly): data `"A"`
cast to `` [string, `A] `` stays a string, to `` [`A, `B] `` becomes the
variant. The class comes before exactness: every member of the class is
tried at every degree of exactness before any other member, so
`cast<[f32, string]>(0.1)` is the f32 and `cast<[i64, string]>(3.5)` the
integer 3; text then tries the members of the class of the scalar it
parses as (`parsed_scalar`: `cast<[duration, decimal]>("3.0")` is the
decimal, as the value 3.0 is), then the rest. A text is parsed as a
literal once however many members try it (`CastCx::scalar`), and only
where a member may read a scalar outside the text's class (a number,
bool, datetime or duration member: `takes_scalar`). Unmarked array data reads
as a tuple of its length, then a struct, before the rest of its class,
so what a writer emits of a tuple or a struct reads back as it
(`Type::cast_member`). An array the source type says is one
(`Type::cast_with`, which both engines' casts call) reads as an array
member it inhabits before any of that. Within each group (`Type::tier`)
a union tries its members three times (`Holds`): every leaf held exactly
(`holds_exactly`; a bool is held by the number 1 or 0), then held exactly
or rounded to a real member's precision (`holds_rounded`: an f64 into an
f32, a decimal or a long integer into an f64, never an infinity a finite
value overflows to), then any conversion (a fraction or a sub-second
part dropped), so `cast<[i64, f32]>(0.1)` is the f32 and `cast<[(i64,
i64), (f32, f32)]>([0.5, 0.1])` the f32 tuple; a primitive set walks the
same groups and rounds among its bits. Short of a dropped part, an
integer reading of a float or a decimal, as a value or as its text,
gives way to a later reading in its round that keeps every float and
decimal real (`Choice`; counted at the leaves, `NumReads`, so a union of
composites is judged by every leaf): `cast<[i64, decimal]>(3.0)` and
`cast<[i64, decimal]>("3.0")` are both the decimal 3.0 (a decimal made
of a whole float keeps its point, `float_decimal`, so its text reads
back as a decimal), a whole float's print reads back as the float, and
where no member is real the integer holds it (`cast<[i64,
datetime]>("3.0")` is 3). The kind is kept both ways: an integer, value
or text, goes to a real member only where no integer member holds it
exactly, which a primitive set's canonical order (integers first) gives
and `Choice` gives a union that names or orders its members otherwise
(`cast<[f64, B]>(2)` is the `u8` 2 with `type B = u8`). Where every
reading crosses, the first member in canonical order wins.
`cast<string>` of a bare variant is its tag; no other marked
value has a primitive form, and the primitive `array` holds arrays only
(`contains`, `is_a`, `setops`). A list casts to an array element by
element, and an untyped array to a list likewise.

**Types.** `rep_collision` (`typ/cast.rs`) compares kinds first, then arity,
names, tag and parts, and `rep_overlaps` decides the heads its arms do not; `MemberFacts` keys the shallow discriminant by
kind, which an arm takes only where one scrutinee member has its kind and the
arm's predicate can match that member (an instance's scrutinee is its own
member of a declared variable's bound). What still shares a form: two references (under a select arm; `==`
compares them by what they name), two function types, a Rust-backed
abstract at two instantiations. `Discernible` therefore refuses only
function unions and the open cells beside them. The must-reject family 10
mutates a select into a reference test (`design/must_reject.md`).

**Printing.** The naked printer renders a marked value in Graphix syntax
(`(..)`, `{f: ..}`, `` `A(..) ``, `[<..>]`) and descends into errors, as
the typed printer does; interpolating a bare variant gives `` `A ``. A
whole finite float prints with its point (`3.0`, `typ::PlainScalar`), in
both engines' interpolation, the printers and `cast<string>`; netidx's
own typed print (`f64:3.`) is untouched.

**JIT.** Constructors push the marker through
`graphix_value_buf_push_marker`; tuple and array literals emit apart
(`emit_seq_new_node`); a bare variant is an array constant; tuple reads,
HOF destructure leaves and the tuple fold accumulator index from
`TUPLE_BASE`.

<!-- CR claude for claude: [doc-drift/medium] This paragraph, down to 'Seq machines',
and the lines of 'The rules in brief' that repeat it describe the rule through machinery
the check by bounds replaced: `PendingSettle::Told`, `PendingSettle::Discernible`,
`Type::rep_collision_tested`, `Type::rep_collision_written` and `Open::Unknown` 'judged
at the statement's settle' are in no source file at de62fb262 (grep). The rule as built
is in typ/cast/shape.rs (`Type::rep_collision`, `test_rep_collision`,
`rep_collision_open`, `rep_collision_open_only`), `Type::ref_over_any` in
typ/cast/check.rs, and in how a select's routing models a test
(typ/bounds/select/narrow.rs: a reference passes a test for any reference type with the
type it had, and the written type bounds the name). Rewrite these paragraphs against
that code, or cut them down to a pointer at design/tvar_constraints.md, Select. The
'Types' paragraph above cites `typ/cast.rs`, which is now the directory typ/cast/.
(paper-14) -->

**Open members** (x-typecheck-patterns-04/05, Eric 10-18: refuse at the
definition). A select arm's type test against what else reaches it is
judged again at the statement's settle with open cells read as any type
they may yet bind (`PendingSettle::Told`), and a union dispatch reads its
open members the same way (`dispatch_members` keeps them): beside a
reference, a function, an error, a map, an array or a Rust-backed abstract
an open member is refused ("annotate it"). A `NoError` cell shares no
error's form, so a select over `Result<'a, E>` stays legal. The arm's own
test is judged from the arm's side (`Type::rep_collision_tested`): a
cell of the test's, bound or open, is a part the arm binds and does not
test (a bind, a slice's rest), so it collides with nothing and the walk
looks on, except against a type bound of what else reaches the arm: a
value of the bound passes the test whole, so the test's cell is judged as
any type there (`` 'b: `Keep(&i64) `` refuses `` `Keep(r) `` over `` ['b,
`Keep('c)] ``); an open cell of what else reaches the arm may be any type,
even where the arm's capture shares it, so `` |x: ['b, `Keep('b)]| select
x { `Keep(r) => r, r => r } `` is refused as its `` `Keep(i64) `` spelling
is. An inferred predicate is judged that way at its arm too, with open
cells as no type yet, so an arm of names over members that hold two
function types or two references checks and its bind holds every member
the arm's tests admit: `(r, n)` over `[(fn(x: i64) -> i64, i64), (fn(y:
string) -> string, string)]` gives `r` both, `(r, 1)` the first alone. A
written test is judged at its arm whole, its variables as the types they
took (`Type::rep_collision_written`): one written twice is tested at one
part as the type another decided, so `('q, 'q)` over `(fn(x: i64) -> i64,
[fn(x: i64) -> i64, fn(y: string) -> i64])` is refused, the second part's
other function passing as the first. A part of what else reaches the arm
that a union of the test's holds collides with nothing there, since a
value of it that passes is typed as it (`Type::matching_type`): a
difference keeps a product the test holds without being it, so `('q, i64)
as (r, n)` over `[(fn(x: i64) -> i64, i64), (fn(y: string) -> string,
i64), null]`, where `'q` took both functions, checks beside a `_` arm for
the null and gives `r` both. A union the test writes holds its members the same way, at the
arm and at the settle: `([&mut i64, &mut string], i64) as (r, n)` over
`[(&mut i64, i64), (&mut string, i64)]` gives `r` both references, and is
refused where a `(&mut f64, i64)` reaches the arm too. The search for the
member reads each name of the union once. A test over a product (a tuple,
struct or variant) collides at a part only where every other part of the
test passes a value of its counterpart (`cast.rs::parts_collision`): a
value passes a product's test part by part (`Type::is_a`), so a member
another part tells apart never passes it. `(&i64, i64) as (r, n)` over
`[(&i64, i64), (&string, string)]` checks, and so does `{n: 1, ..}` over
two structs whose `f` fields are two function types and whose `n` fields
are an `i64` and a `string`. What a part passes is the run-time test's
answer, not the types' (`cast.rs::may_pass`): an empty array, list or map
passes the test for any, and a reference or function the test for any
other, so `(Array<i64>, &i64)` over `[(Array<i64>, &i64), (Array<string>,
&string)]` is refused; a part not decided (an open cell, a declared
variable, `Any`) may pass, and so may a pair of names met inside itself
or a pair past the walk's budget (`MAX_PASS_PAIRS`). A walk holds the
pairs of names it has met clear, which is so only while its first
collision ends it, so no walk drops a collision it found: the first walk
of a test's judgment tells nothing, and where it finds a collision a
second (`cast.rs::test_collision`) passes over each product a part tells
apart before it looks inside. A member a part tells apart so hides none
after it: with `X` and `Y` naming two structs that hold a `&i64` and a
`&string`, `(X, string, bool)` over `[(X, string, bool), (Y, i64, i64),
(Y, string, bool)]` is refused for the last member. A union trait
dispatch tests its members whole, as an arm does, and takes both walks
(`Type::rep_collision_open`): a `Show` call over `[(&i64, i64), (&string,
string)]` checks, and one over `[(&i64, Array<i64>), (&string,
Array<string>)]` is refused. The judgments beside a test (a comparison, a
map key) report the first part's collision whatever the others hold: an
ordering reads its parts in turn. A slice pattern's predicate is a
Set whose rest cell holds the whole
element type, so as a type it covers every array and subtracts everything
from what reaches the arm; its test is its elements', each of which sees
any member of the element type. So each element that is not a bind is
judged on its own, its test among the element type less itself
(`StructPatternNode::element_tests`, through tuples, variants, structs
and nested slices): `` [`Keep(r), ..] `` over `` Array<['b, `Keep('b)]> ``
is refused, `[h, ..]` over it is not. Over an unannotated parameter the
slice's rest is an open cell of the definition, so a tested element whose
form another type shares is refused there too ("annotate it").

**Seq machines.** A machine's `pc` holds its step labels as bare variants
(`seq_machine.rs`, `SeqAbort`).

**Tests.** `run!` checks the value against its static type
(`testing::observed`) and hands the predicate `testing::data`;
`next_update` returns data, `next_update_raw` and `Fixture::new` the raw
value for Rust readers (the gui/tui harnesses). Embedders building
values in Rust use `rep` or a `GraphixShape` derive.

## The rules in brief

- **Composite forms** (`graphix-types/src/rep.rs`,
  `design/distinct_composite_forms.md`): a tuple, struct, variant (bare
  included), list cell, or marked-data abstract is an array whose element
  0 is its kind's marker, a Rust-registered abstract (`Kind::{Tuple,
  Struct, Variant, List, Abstract}`); an array is unmarked. Only `rep.rs`
  and `list.rs` know the layout. Text and netidx writers strip markers
  through `abstract_value::to_data` (`rep::strip`: a list as a flat array,
  a bare variant as its tag), and the reader's cast rebuilds the forms
  (`rep::read_*` report `Parts::Data`). Pack and db values keep composite
  and abstract kinds through `to_marked_data` (encoded on the wire by
  `rep::encode_marked_data` with compact 1-byte `0x80..=0x87` framing);
  their reader, `rep::decode_marked_data`, decodes compact framing and
  legacy `< 0x80` data, admitting markers only in well-formed composites
  and tagged abstracts, with no other abstract value admitted. Image reads
  admit markers within the image session.
  A primitive `array` holds
  arrays only; `cast<string>` of a bare variant is its tag.

- **One runtime form** (`Type::rep_collision`): no select arm, and so no
  union trait dispatch, may tell apart two types that share a runtime
  form: a reference and another reference, two function types, a
  Rust-backed abstract at two instantiations.
  Checked per arm, after its narrowing, in the definition's check;
  members that share a constructor are told apart by their parts. An open
  member there, or in a union dispatch, reads as any type it may yet bind
  (`Open::Unknown`, judged at the statement's settle, `PendingSettle::
  Told`): beside a member whose form another type may share it is refused
  ("annotate it"), a `NoError` cell sharing no error's form. A cell of
  the arm's own test, bound or open (a bind, a slice's rest: a part it
  binds, not one it tests), collides with nothing, except against a type
  bound of what else reaches the arm; an open one of what else reaches
  the arm does, even where the arm's capture shares it
  (`Type::rep_collision_tested`). A written test's variable is the type
  it took at its arm (`Type::rep_collision_written`), and in both
  judgments a part of what else reaches the arm that a union of the
  test's holds passes as itself, and a tuple, struct or variant test
  collides at a part only where every other part passes a value of its
  counterpart (`cast.rs::parts_collision`, by the run-time test: an empty
  array passes any array's). Each
  element of a slice pattern is a
  test of its own among the whole element type, whatever the rest covers
  (`StructPatternNode::element_tests`). A
  compared type (`==` and the orderings), a map key type and what the
  stdlib compares or hashes (`uniq`, `min`/`max`, the sorts, `dedup`,
  `map::` keys) may hold no such pair anywhere: the `'a: Discernible`
  bound (`Type::indiscernible`; an abstract type without `Eq` is judged by
  its representation for equality, and one without `Ord` for ordering,
  the refusal naming the abstract and the missing trait), which a generic definition's variable
  takes from its body, so each call checks it; what orders or hashes
  (the orderings, sorts, `min`/`max`, `dedup`, map keys) takes
  `'a: Ordered`, which also refuses a reference, a function or a type holding two
  numeric types; a member still open at
  the statement's settle reads as any type it may yet bind
  (`PendingSettle::Discernible`, `design/tvar_constraints.md`).
  `flat_map`'s callback returns the collection (`fn(x: 'a) ->
  Array<'b>`), so nothing splices by shape; `filter_map`'s returns
  `` [`Keep('b), null] ``: null drops an element, `` `Keep(v) `` keeps
  `v`, null included, and the unwrap strips that one layer, so a `'b`
  that is itself a `` `Keep `` round trips.
