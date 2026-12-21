use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints},
};
use netidx::subscriber::Value;

run!(sqlite_open_memory, r#"{
    let db = sqlite::open(":memory:")?;
    let closed = sqlite::close(db)?;
    closed ~ true
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::None);

// A typed struct query: exec_batch creates the schema, query reads back
// structs.
run!(sqlite_typed_query, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "
        CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT);
        INSERT INTO t(id, name) VALUES(1, 'alice');
        INSERT INTO t(id, name) VALUES(2, 'bob');
    ")$;
    let rows: Array<{id: i64, name: string}> = sqlite::query(setup ~ db, "SELECT id, name FROM t ORDER BY id", [])$;
    (rows[0]$).name == "alice" && (rows[1]$).name == "bob" && (rows[0]$).id == 1
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// A row reads the columns its target names: `select *` over a table with
// more columns reads, and `#strict` refuses the column the target does
// not name.
run!(sqlite_query_reads_the_columns_its_target_names, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "
        CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT, note TEXT);
        INSERT INTO t(id, name, note) VALUES(1, 'alice', 'x');
    ")$;
    type Row = {id: i64, name: string};
    let rows: Array<Row> = sqlite::query(setup ~ db, "SELECT * FROM t", [])$;
    let strict: Result<Array<Row>, [`SqliteError(string), `InvalidCast(string)]> =
        sqlite::query(#strict: true, setup ~ db, "SELECT * FROM t", []);
    (rows, select strict { error as e => "[e]", _ => "read" })
}"#, prints(r##"[[[["id", i64:1], ["name", "alice"]]], "error:`InvalidCast(\"[0]: can't cast [[\\\"id\\\", 1], [\\\"name\\\", \\\"alice\\\"], [\\\"note\\\", \\\"x\\\"]] to { id: i64, name: string }: the type names no field note\")"]"##); FuseExpect::Jit);

// A raw map query: the same data annotated as Map.
run!(sqlite_raw_map_query, r#"{
    type SqlVal = [i64, f64, string, bytes, null];
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "
        CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT);
        INSERT INTO t(id, name) VALUES(1, 'alice');
        INSERT INTO t(id, name) VALUES(2, 'bob');
    ")$;
    let rows: Array<Map<string, SqlVal>> = sqlite::query(setup ~ db, "SELECT id, name FROM t ORDER BY id", [])$;
    let r0 = rows[0]$;
    let r1 = rows[1]$;
    let n0 = r0{"name"}$;
    let n1 = r1{"name"}$;
    cast<string>(n0)? == "alice" && cast<string>(n1)? == "bob"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// exec with params, verified via a typed query.
run!(sqlite_exec_params, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "CREATE TABLE t(id INTEGER PRIMARY KEY, val REAL)")$;
    let inserted = sqlite::exec(setup ~ db, "INSERT INTO t(id, val) VALUES(?, ?)", [1, 3.14])$;
    let rows: Array<{id: i64, val: f64}> = sqlite::query(inserted ~ db, "SELECT id, val FROM t", [])$;
    let row = rows[0]$;
    row.id == 1 && row.val == 3.14
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(sqlite_transaction, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "
        CREATE TABLE t(x INTEGER);
        BEGIN;
        INSERT INTO t(x) VALUES(10);
        INSERT INTO t(x) VALUES(20);
        COMMIT;
    ")$;
    let rows: Array<{x: i64}> = sqlite::query(setup ~ db, "SELECT x FROM t ORDER BY x", [])$;
    array::len(rows) == 2
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(sqlite_rollback, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "
        CREATE TABLE t(x INTEGER);
        INSERT INTO t(x) VALUES(1);
        BEGIN;
        INSERT INTO t(x) VALUES(2);
        ROLLBACK;
    ")$;
    let rows: Array<{x: i64}> = sqlite::query(setup ~ db, "SELECT x FROM t", [])$;
    array::len(rows) == 1
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Nullable fields: `[i64, null]` for a column that may be NULL.
run!(sqlite_nullable_field, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "
        CREATE TABLE t(x INTEGER);
        INSERT INTO t(x) VALUES(42);
        INSERT INTO t(x) VALUES(NULL);
    ")$;
    let rows: Array<{x: [i64, null]}> = sqlite::query(setup ~ db, "SELECT x FROM t ORDER BY rowid", [])$;
    let first = (rows[0]$).x;
    let second = (rows[1]$).x;
    let a = select first { i64 as n => n == 42, _ => false };
    let b = select second { null as _ => true, _ => false };
    a && b
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// A typed query on an empty table returns an empty array.
run!(sqlite_empty_result, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "CREATE TABLE t(x INTEGER)")$;
    let rows: Array<{x: i64}> = sqlite::query(setup ~ db, "SELECT x FROM t", [])$;
    array::len(rows) == 0
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// Two result columns of one name are refused, naming it: a row reads by
// column name, and one of them would be lost.
run!(sqlite_duplicate_columns_refused, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "CREATE TABLE t (id INTEGER); INSERT INTO t VALUES (1);")$;
    let r: Result<Array<Map<string, sqlite::SqlVal>>, [`SqliteError(string), `InvalidCast(string)]> =
        sqlite::query(setup ~ db, "SELECT a.id, b.id FROM t AS a, t AS b", []);
    "[r]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.contains("two columns are named id"))
}; FuseExpect::Jit);

// A statement runs on a blocking thread no abort stops, so an exec whose
// arm sleeps while it runs still inserts, and nothing answers it.
run!(sqlite_exec_is_not_answered_after_a_sleep, r#"{
    let db = sqlite::open(":memory:")$;
    let made = sqlite::exec_batch(db, "CREATE TABLE t(x INTEGER)")$;
    let mut is_on = true;
    let n = select is_on { true => sqlite::exec(db, made ~ "INSERT INTO t VALUES (?)", [1])$, false => never() };
    is_on <- made ~ false;
    is_on <- is_on ~ select is_on { false => true, true => never() };
    let mut answered = false;
    answered <- n ~ true;
    let rows: Array<{c: i64}> =
        sqlite::query(sys::time::timer(duration: 10.ms, true) ~ db, "SELECT count(*) AS c FROM t", [])$;
    let inserted = select (rows[0]$).c { 1 => 1, _ => never() };
    skip(#n: 4, inserted) ~ answered
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(false)))
}; FuseExpect::Jit);

// Parameters are any core collection: a list's elements, a map's values
// in key order.
run!(sqlite_params_are_any_core_collection, r#"{
    let db = sqlite::open(":memory:")$;
    let setup = sqlite::exec_batch(db, "CREATE TABLE t(id INTEGER PRIMARY KEY, val TEXT)")$;
    let a = sqlite::exec(setup ~ db, "INSERT INTO t(id, val) VALUES(?, ?)", [<1, "one">])$;
    let b = sqlite::exec(a ~ db, "INSERT INTO t(id, val) VALUES(?, ?)", {"x" => 2, "y" => "two"})$;
    let rows: Array<{id: i64, val: string}> = sqlite::query(b ~ db, "SELECT id, val FROM t WHERE id > ? ORDER BY id", [<0>])$;
    array::map(rows, |r| "[r.id]=[r.val]")
}"#, prints(r#"["1=one", "2=two"]"#); FuseExpect::Jit);
