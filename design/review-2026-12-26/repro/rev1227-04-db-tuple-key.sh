#!/bin/sh
# Title: a db key type whose members differ only in same-named abstract types: one row overwrites the other
# Command: GRAPHIX=/path/to/graphix sh d96-db-tuple-key.sh
# Expected: refused (ruling D96(a)), or get user: user one
# Head and base: prev user one get user: order one
G=${GRAPHIX:-graphix}
d=$(mktemp -d)
cat > "$d/p.gx" <<'GX'
type Id<'a> = Abstract<i64>;
impl<'a> Cast for Id<'a> {};
type UK = (`Row, Id<`User>, Id<`User>);
type OK = (`Row, Id<`Order>, Id<`Order>);
let u: Id<`User> = Id(1);
let o: Id<`Order> = Id(1);
seq {
    let d = db::open("DBPATH")$;
    let t: db::Tree<[UK, OK], string> = db::tree(d, "t")$;
    let a = db::insert(t, (`Row, u, u), "user one")$;
    let b = db::insert(t, (`Row, o, o), "order one")$;
    let c = db::get(t, (`Row, u, u))$;
    println("prev [b] get user: [c]");
    sys::exit(0)
}
GX
sed -i "s|DBPATH|$d/db|" "$d/p.gx"
"$G" --no-cache "$d/p.gx"
echo "exit $?"
rm -rf "$d"
