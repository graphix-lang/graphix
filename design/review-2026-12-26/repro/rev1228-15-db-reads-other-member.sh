# Title: a db row is read back as another member of its value type, silently (one abstract type, no shared name)
# Command: GRAPHIX=/path/to/graphix sh rev1228-15-db-reads-other-member.sh
# Expected: read `Set(OrderId(1), "5", "007")
# Observed, head = base = gx-old: read `Set(OrderId(1), 5, 7)
G=${GRAPHIX:-graphix}; d=$(mktemp -d); cat > $d/p.gx <<'GX'
type OrderId = Abstract<i64>; impl Cast for OrderId {};
type Ev = [`Set(OrderId, string, string), `Set(OrderId, i64, i64)];
seq {
    let d = db::open("DBPATH")$;
    let t: db::Tree<string, Ev> = db::tree(d, "t")$;
    let a = db::insert(t, "k", `Set(OrderId(1), "5", "007"))$;
    let c = db::get(t, "k")$;
    println("wrote `Set(OrderId(1), \"5\", \"007\") read [c]");
    sys::exit(0)
}
GX
sed -i "s|DBPATH|$d/db|" $d/p.gx; $G --no-cache $d/p.gx; echo "exit $?"; rm -rf $d
