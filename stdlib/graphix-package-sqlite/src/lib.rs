#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    CompileCtx, ExecCtx, Node, Rt, Scope, errf, expr::ExprId, image::ImageBuf,
    node::coretraits, typ::FnType,
};
use graphix_package_core::{
    CachedArgsAsync, CachedVals, CastTarget, EvalCachedAsync, ImageState, Reaped,
    elements_array, unnamed,
};
use netidx_core::pack::{Pack, PackError};
use netidx_value::{ValArray, Value};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use std::sync::Arc;

/// A connection, closed on a blocking thread when the last handle goes:
/// closing a WAL database checkpoints and syncs.
type Conn = Arc<Reaped<Mutex<Option<rusqlite::Connection>>>>;

#[derive(Debug)]
struct ConnectionValue {
    inner: Conn,
}

graphix_package_core::impl_abstract_arc!(
    ConnectionValue,
    static CONNECTION_WRAPPER = "sqlite::Connection"
);

/// The connection argument `cached` holds first.
fn conn(cached: &CachedVals) -> Option<Conn> {
    conn_at(cached, 0)
}

fn conn_at(cached: &CachedVals, i: usize) -> Option<Conn> {
    cached.abstract_arg::<ConnectionValue>(i).map(|c| c.inner.clone())
}

/// A TEXT that is not UTF-8 is refused, naming its column: read as "" it
/// would be lost on write back.
fn sqlite_to_value(
    v: rusqlite::types::ValueRef<'_>,
    col: &str,
) -> std::result::Result<Value, Value> {
    use rusqlite::types::ValueRef;
    Ok(match v {
        ValueRef::Null => Value::Null,
        ValueRef::Integer(i) => Value::I64(i),
        ValueRef::Real(f) => Value::F64(f),
        ValueRef::Text(s) => match std::str::from_utf8(s) {
            Ok(s) => Value::String(ArcStr::from(s)),
            Err(e) => return Err(errf!("SqliteError", "column {col}: {e}")),
        },
        ValueRef::Blob(b) => Value::Bytes(bytes::Bytes::copy_from_slice(b).into()),
    })
}

/// A parameter bound as it stands, borrowed: an `SqlVal` member, refused
/// otherwise.
struct Param<'a>(&'a Value);

impl rusqlite::types::ToSql for Param<'_> {
    fn to_sql(&self) -> rusqlite::Result<rusqlite::types::ToSqlOutput<'_>> {
        use rusqlite::types::{ToSqlOutput::Borrowed, ValueRef};
        Ok(Borrowed(match self.0 {
            Value::I64(i) => ValueRef::Integer(*i),
            Value::F64(f) => ValueRef::Real(*f),
            Value::String(s) => ValueRef::Text(s.as_bytes()),
            Value::Bytes(b) => ValueRef::Blob(b),
            Value::Null => ValueRef::Null,
            v => {
                return Err(rusqlite::Error::ToSqlConversionFailure(
                    format!("{v} is not an SqlVal").into(),
                ));
            }
        }))
    }
}

/// `ps`, bound borrowed.
fn params(ps: &ValArray) -> impl rusqlite::Params + '_ {
    rusqlite::params_from_iter(ps.iter().map(Param))
}

/// `f` on a blocking thread.
async fn blocking(f: impl FnOnce() -> Value + Send + 'static) -> Value {
    match tokio::task::spawn_blocking(f).await {
        Ok(v) => v,
        Err(e) => errf!("SqliteError", "spawn_blocking failed: {e}"),
    }
}

fn closed() -> Value {
    errf!("SqliteError", "connection closed")
}

async fn with_conn<F>(conn_arc: Conn, f: F) -> Value
where
    F: FnOnce(&mut rusqlite::Connection) -> Value + Send + 'static,
{
    blocking(move || match conn_arc.lock().as_mut() {
        Some(conn) => f(conn),
        None => closed(),
    })
    .await
}

#[derive(Debug, Default)]
struct SqliteOpenEv;

impl EvalCachedAsync for SqliteOpenEv {
    type Args = ArcStr;

    const NAME: &str = "sqlite_open";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        cached.get::<ArcStr>(0)
    }

    fn eval(path: Self::Args) -> impl Future<Output = Value> + Send {
        blocking(move || match rusqlite::Connection::open(&*path) {
            Err(e) => errf!("SqliteError", "{e}"),
            Ok(conn) => CONNECTION_WRAPPER.wrap(ConnectionValue {
                inner: Arc::new(Reaped::new(Mutex::new(Some(conn)))),
            }),
        })
    }
}

type SqliteOpen = CachedArgsAsync<SqliteOpenEv>;

#[derive(Debug, Default)]
struct SqliteExecEv;

impl EvalCachedAsync for SqliteExecEv {
    type Args = (Conn, ArcStr, ValArray);

    const NAME: &str = "sqlite_exec";
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let conn = conn(cached)?;
        let sql = cached.get::<ArcStr>(1)?;
        let params = elements_array(cached.value(2)?)?;
        Some((conn, sql, params))
    }

    fn eval((conn_arc, sql, params): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            with_conn(conn_arc, move |conn| match conn.prepare_cached(&sql) {
                Err(e) => errf!("SqliteError", "{e}"),
                Ok(mut stmt) => match stmt.execute(self::params(&params)) {
                    Err(e) => errf!("SqliteError", "{e}"),
                    Ok(n) => Value::U64(n as u64),
                },
            })
            .await
        }
    }
}

type SqliteExec = CachedArgsAsync<SqliteExecEv>;

#[derive(Debug, Default)]
struct SqliteExecBatchEv;

impl EvalCachedAsync for SqliteExecBatchEv {
    type Args = (Conn, ArcStr);

    const NAME: &str = "sqlite_exec_batch";
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let conn = conn(cached)?;
        let sql = cached.get::<ArcStr>(1)?;
        Some((conn, sql))
    }

    fn eval((conn_arc, sql): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            with_conn(conn_arc, move |conn| match conn.execute_batch(&sql) {
                Err(e) => errf!("SqliteError", "{e}"),
                Ok(()) => Value::Null,
            })
            .await
        }
    }
}

type SqliteExecBatch = CachedArgsAsync<SqliteExecBatchEv>;

/// The tag of an error sqlite gives.
const TAG: ArcStr = literal!("SqliteError");

/// `sqlite::query`: the rows a statement gives, each read into the call
/// site's row type. A struct reads the columns it names: one it does not
/// name is dropped, or refused under `#strict`, the first argument.
#[derive(Debug, Default)]
struct QueryEv {
    target: CastTarget,
}

impl ImageState for QueryEv {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.target.encode(buf)
    }

    fn image_decode<R: Rt>(
        _ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        Ok(Self { target: CastTarget::decode(buf)? })
    }
}

// XCR claude for claude: [risk/low] sqlite::query runs through TypedRead, which takes
// EvalCachedAsync's default CANCEL_SAFE = true, unlike exec, exec_batch, begin, commit,
// rollback and close. Its blocking work cannot be stopped, so at a sleep the query
// keeps running while the site forgets it, and after the wake the site's next call does
// not wait for it: a query that writes (INSERT .. RETURNING) can be overtaken by the
// next one. async_sleep_outputs.md lists every sqlite op as not cancel-safe. Fix: give
// ReadFormat a CANCEL_SAFE const (default true) that TypedRead forwards, and set it
// false for Query. Found by reading; not run. (http-sqlite-db1-06)
// 2026-11-29 claude: 11-29: sqlite::query no longer rides TypedRead: its own reader
// (QueryEv) sets CANCEL_SAFE = false, as the other sqlite calls do. No test pins it:
// the overtaking the CR describes was found by reading and is not reproduced, so a
// revert to true would pass the suite.
impl EvalCachedAsync for QueryEv {
    const NAME: &str = "sqlite_query";
    const CANCEL_SAFE: bool = false;
    type Args = (bool, Conn, ArcStr, ValArray);

    fn init<R: Rt>(
        ctx: &mut CompileCtx<R>,
        _typ: &FnType,
        resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node<R>],
        _top_id: ExprId,
    ) -> Self {
        Self { target: CastTarget::of(&ctx.env, resolved) }
    }

    fn typecheck1<R: Rt>(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
        resolved: &FnType,
    ) -> anyhow::Result<()> {
        self.target.refresh(&ctx.env, resolved);
        Ok(())
    }

    /// `eval` answers the rows beside its call's `#strict`.
    fn map_value<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>, v: Value) -> Option<Value> {
        let Value::Array(a) = &v else { return Some(v) };
        let [Value::Bool(strict), rows] = &a[..] else { return Some(v) };
        Some(coretraits::with_display_hooks(ctx, |env| {
            self.target.read(env, &TAG, rows.clone(), unnamed(*strict))
        }))
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let strict = cached.get::<bool>(0)?;
        let conn = conn_at(cached, 1)?;
        let sql = cached.get::<ArcStr>(2)?;
        let params = elements_array(cached.value(3)?)?;
        Some((strict, conn, sql, params))
    }

    fn eval(
        (strict, conn_arc, sql, params): Self::Args,
    ) -> impl Future<Output = Value> + Send {
        async move {
            let rows = with_conn(conn_arc, move |conn| {
                let mut stmt = match conn.prepare_cached(&sql) {
                    Ok(s) => s,
                    Err(e) => return errf!("SqliteError", "{e}"),
                };
                let mut rows = match stmt.query(self::params(&params)) {
                    Ok(r) => r,
                    Err(e) => return errf!("SqliteError", "{e}"),
                };
                // the columns of the statement as stepped: a schema change
                // re-prepares it on its first step
                let mut sorted_cols: LPooled<Vec<(usize, ArcStr)>> = LPooled::take();
                let mut result_rows: LPooled<Vec<Value>> = LPooled::take();
                loop {
                    let row = match rows.next() {
                        Err(e) => return errf!("SqliteError", "{e}"),
                        Ok(None) => break,
                        Ok(Some(row)) => row,
                    };
                    if result_rows.is_empty() {
                        let stmt = row.as_ref();
                        sorted_cols.extend((0..stmt.column_count()).map(|i| {
                            (i, ArcStr::from(stmt.column_name(i).unwrap_or("")))
                        }));
                        sorted_cols.sort_by(|a, b| a.1.cmp(&b.1));
                        // a row reads as a struct or a map by column name
                        if let Some(w) = sorted_cols.windows(2).find(|w| w[0].1 == w[1].1) {
                            return errf!(
                                "SqliteError",
                                "two columns are named {}: give each its own name with AS",
                                w[0].1
                            );
                        }
                    }
                    let mut vals: LPooled<Vec<Value>> = LPooled::take();
                    for (idx, name) in sorted_cols.iter() {
                        let v = match row.get_ref(*idx) {
                            Ok(v) => v,
                            Err(e) => return errf!("SqliteError", "{e}"),
                        };
                        let v = match sqlite_to_value(v, name) {
                            Ok(v) => v,
                            Err(e) => return e,
                        };
                        vals.push(Value::Array([Value::String(name.clone()), v].into()));
                    }
                    result_rows
                        .push(Value::Array(ValArray::from_iter_exact(vals.drain(..))));
                }
                Value::Array(ValArray::from_iter_exact(result_rows.drain(..)))
            })
            .await;
            Value::Array(ValArray::from_iter_exact(
                [Value::Bool(strict), rows].into_iter(),
            ))
        }
    }
}

type SqliteQuery = CachedArgsAsync<QueryEv>;

macro_rules! simple_sql_builtin {
    ($ev_name:ident, $type_name:ident, $builtin_name:literal, $sql:literal) => {
        #[derive(Debug, Default)]
        struct $ev_name;

        impl EvalCachedAsync for $ev_name {
            type Args = Conn;

            const NAME: &str = $builtin_name;
            const CANCEL_SAFE: bool = false;

            fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
                conn(cached)
            }

            fn eval(conn_arc: Self::Args) -> impl Future<Output = Value> + Send {
                async move {
                    with_conn(conn_arc, |conn| match conn.execute_batch($sql) {
                        Err(e) => errf!("SqliteError", "{e}"),
                        Ok(()) => Value::Null,
                    })
                    .await
                }
            }
        }

        type $type_name = CachedArgsAsync<$ev_name>;

        graphix_package_core::unit_image_state!($ev_name);
    };
}

simple_sql_builtin!(SqliteBeginEv, SqliteBegin, "sqlite_begin", "BEGIN");
simple_sql_builtin!(SqliteCommitEv, SqliteCommit, "sqlite_commit", "COMMIT");
simple_sql_builtin!(SqliteRollbackEv, SqliteRollback, "sqlite_rollback", "ROLLBACK");

#[derive(Debug, Default)]
struct SqliteCloseEv;

impl EvalCachedAsync for SqliteCloseEv {
    type Args = Conn;

    const NAME: &str = "sqlite_close";
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        conn(cached)
    }

    fn eval(conn_arc: Self::Args) -> impl Future<Output = Value> + Send {
        blocking(move || match conn_arc.lock().take() {
            Some(_) => Value::Null,
            None => closed(),
        })
    }
}

type SqliteClose = CachedArgsAsync<SqliteCloseEv>;

graphix_package_core::unit_image_state!(
    SqliteOpenEv,
    SqliteExecEv,
    SqliteExecBatchEv,
    SqliteCloseEv,
);

graphix_derive::defpackage! {
    builtins => [
        SqliteOpen,
        SqliteExec,
        SqliteExecBatch,
        SqliteQuery,
        SqliteBegin,
        SqliteCommit,
        SqliteRollback,
        SqliteClose,
    ],
}
