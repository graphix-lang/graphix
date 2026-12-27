#!/bin/bash
# pack and db write an abstract value under its type's bare name, with no
# module and no parameters, so two members of a union that share a name write
# as one: pack reads a value back as the other type, and a db key of one
# overwrites the other's entry
# run: GRAPHIX=/path/to/graphix bash t-rep-pack-same-name-abstracts.sh
# expected: 1. (["user", "order"], ["user", "order"])
#           2. (["a", "b"], ["a", "b"])
#           3. prev null, get user: user one
#   or a refusal at the check, as json gives for the same types:
#   "Id<`User> and Id<`Order> .. share the tag Id, so what one writes as JSON
#   data may read back as the other"
# observed: 1. (["user", "order"], ["order", "order"])
#           2. (["a", "b"], ["a", "a"])
#           3. prev user one get user: order one
G="${GRAPHIX:-graphix}"
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
cat > "$D/one.gx" <<'EOP'
type Id<'a> = Abstract<i64>;
impl<'a> Cast for Id<'a> {};
let u: Id<`User> = Id(1);
let o: Id<`Order> = Id(2);
let v: Array<[Id<`User>, Id<`Order>]> = [u, o];
let kind = |x: [Id<`User>, Id<`Order>]| select x {
    Id<`User> as _ => "user",
    Id<`Order> as _ => "order"
};
let back: Result<Array<[Id<`User>, Id<`Order>]>, pack::ReadError> =
    pack::read(pack::write_bytes(v)$);
let r = (array::map(v, |x| kind(x)), array::map(back$, |x| kind(x)));
sys::exit(sys::time::after_idle(duration:200.ms, 0));
r
EOP
cat > "$D/ma.gx" <<'EOP'
type Id = Abstract<i64>;
impl Cast for Id {};
let mk = |x: i64| Id(x)
EOP
cp "$D/ma.gx" "$D/mb.gx"
cat > "$D/two.gx" <<'EOP'
mod ma; mod mb;
let v: Array<[ma::Id, mb::Id]> = [ma::mk(1), mb::mk(2)];
let kind = |x: [ma::Id, mb::Id]| select x { ma::Id as _ => "a", mb::Id as _ => "b" };
let back: Result<Array<[ma::Id, mb::Id]>, pack::ReadError> = pack::read(pack::write_bytes(v)$);
sys::exit(sys::time::after_idle(duration:200.ms, 0));
(array::map(v, |x| kind(x)), array::map(back$, |x| kind(x)))
EOP
cat > "$D/three.gx" <<EOP
type Id<'a> = Abstract<i64>;
impl<'a> Cast for Id<'a> {};
let u: Id<\`User> = Id(1);
let o: Id<\`Order> = Id(1);
seq {
    let d = db::open("$D/db")\$;
    let t: db::Tree<[Id<\`User>, Id<\`Order>], string> = db::tree(d, "t")\$;
    let a = db::insert(t, u, "user one")\$;
    let b = db::insert(t, o, "order one")\$;
    let c = db::get(t, u)\$;
    println("prev [b] get user: [c]");
    sys::exit(0)
}
EOP
for p in one two three; do timeout -s KILL 60 "$G" --no-cache "$D/$p.gx"; done
