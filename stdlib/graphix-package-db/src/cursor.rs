use crate::{
    encoding::{decode_key, decode_value, encode_key, encode_prefix},
    tree::{DbError, Entry, Reaped, Tree, TreeValue, blocking},
};
use anyhow::{Result, bail};
use graphix_compiler::{ExecCtx, Rt, effects::Effect};
use graphix_derive::builtin;
use graphix_package_core::{CachedArgs, CachedVals, EvalCached, write_marked_data};
use netidx::publisher::Typ;
use netidx_derive::{FromValue, IntoValue};
use netidx_value::{ValArray, Value};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use std::{fmt, ops::Bound, result, sync::Arc};

/// A cursor's iterator; `None` iterates nothing (a prefix no key can
/// have), and an error, every read answers (a key that cannot be written
/// as data).
pub(crate) struct CursorInner {
    iter: Mutex<Result<Option<sled::Iter>>>,
    tree: Tree,
}

impl CursorInner {
    fn next(&self) -> Result<Option<Entry>> {
        let next = match &mut *self.iter.lock() {
            Err(e) => bail!("{e:#}"),
            Ok(iter) => iter.as_mut().and_then(|i| i.next()),
        };
        match next {
            None => Ok(None),
            Some(r) => {
                let (k, v) = r?;
                Ok(Some(Entry(decode_key(self.tree.key_typ, &k)?, decode_value(&v)?)))
            }
        }
    }
}

impl fmt::Debug for CursorInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("CursorInner").finish()
    }
}

type Cursor = Arc<Reaped<CursorInner>>;

#[derive(Debug, Clone)]
pub(crate) struct CursorValue {
    inner: Cursor,
}

graphix_package_core::impl_abstract_arc!(
    CursorValue,
    static CURSOR_WRAPPER = "db::cursor::Cursor"
);

fn wrap_cursor(iter: Result<Option<sled::Iter>>, tree: Tree) -> Value {
    CURSOR_WRAPPER.wrap(CursorValue {
        inner: Arc::new(Reaped::new(CursorInner { iter: Mutex::new(iter), tree })),
    })
}

#[derive(Debug, Default)]
pub(crate) struct DbCursorNewEv;

impl<R: Rt> EvalCached<R> for DbCursorNewEv {
    const NAME: &str = crate::sig::db_cursor_new::NAME;
    const EFFECT: Effect = Effect::Sync;

    fn eval(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        use crate::sig::db_cursor_new::index as a;
        let tree = from.get::<TreeValue>(a::t)?.inner;
        let iter =
            write_marked_data(ctx, from.value(a::prefix)?).map(|prefix| match prefix {
                Value::Null => Some(tree.tree.iter()),
                v => encode_prefix(tree.key_typ, &v)
                    .ok()
                    .map(|p| tree.tree.scan_prefix(&*p)),
            });
        Some(wrap_cursor(iter, tree))
    }
}

pub(crate) type DbCursorNew = CachedArgs<DbCursorNewEv>;

/// A range bound's key encoded, `None` when no key can have it.
fn parse_bound(key_typ: Option<Typ>, v: &Value) -> Option<Option<Bound<Vec<u8>>>> {
    #[derive(FromValue)]
    #[value(shape = "graphix_compiler::rep::GraphixShape")]
    enum Repr {
        Included(Value),
        Excluded(Value),
    }
    let encode = |k: &Value| encode_key(key_typ, k).ok().map(|k| k.to_vec());
    Some(match v.clone().cast_to::<Option<Repr>>().ok()? {
        None => Some(Bound::Unbounded),
        Some(Repr::Included(k)) => encode(&k).map(Bound::Included),
        Some(Repr::Excluded(k)) => encode(&k).map(Bound::Excluded),
    })
}

#[derive(Debug, Default)]
pub(crate) struct DbCursorRangeEv;

impl<R: Rt> EvalCached<R> for DbCursorRangeEv {
    const NAME: &str = crate::sig::db_cursor_range::NAME;
    const EFFECT: Effect = Effect::Sync;

    fn eval(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        use crate::sig::db_cursor_range::index as a;
        let tree = from.get::<TreeValue>(a::t)?.inner;
        let lo = write_marked_data(ctx, from.value(a::start)?);
        let hi = write_marked_data(ctx, from.value(a::end)?);
        let iter = match (lo, hi) {
            (Err(e), _) | (_, Err(e)) => Err(e),
            (Ok(lo), Ok(hi)) => {
                let lo = parse_bound(tree.key_typ, &lo)?;
                let hi = parse_bound(tree.key_typ, &hi)?;
                Ok(lo.zip(hi).map(|r| tree.tree.range(r)))
            }
        };
        Some(wrap_cursor(iter, tree))
    }
}

pub(crate) type DbCursorRange = CachedArgs<DbCursorRangeEv>;

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Eof {
    Eof,
}

#[derive(Debug)]
pub(crate) enum CursorItem {
    Entry(Entry),
    Eof,
}

impl From<CursorItem> for Value {
    fn from(item: CursorItem) -> Self {
        match item {
            CursorItem::Entry(e) => e.into(),
            CursorItem::Eof => Eof::Eof.into(),
        }
    }
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_cursor_read(
    c: CursorValue,
    trigger: Value,
) -> result::Result<CursorItem, DbError> {
    let _ = trigger;
    blocking(move || Ok(c.inner.next()?.map_or(CursorItem::Eof, CursorItem::Entry))).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_cursor_read_many(
    c: CursorValue,
    n: i64,
) -> result::Result<ValArray, DbError> {
    blocking(move || {
        let mut entries: LPooled<Vec<Value>> = LPooled::take();
        for _ in 0..n.max(0) {
            match c.inner.next()? {
                Some(e) => entries.push(e.into()),
                None => break,
            }
        }
        Ok(ValArray::from_iter_exact(entries.drain(..)))
    })
    .await
}

graphix_package_core::unit_image_state!(DbCursorNewEv, DbCursorRangeEv);

#[cfg(test)]
mod test {
    use super::*;
    use crate::tree::{open_db, wrap_tree};

    #[tokio::test]
    async fn cursors_keep_the_database_registered() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let path = dir.path().to_str().unwrap();
        let db = open_db(path.into()).await?;
        let weak = Arc::downgrade(&db);
        let value = wrap_tree(db.clone(), db.open_tree("t")?, Some(Typ::String));
        let Value::Abstract(value) = value else { panic!("expected tree") };
        let tree = value.downcast_ref::<TreeValue>().unwrap().inner.clone();
        let tree_weak = Arc::downgrade(&tree);
        let cursor = wrap_cursor(Ok(Some(tree.tree.iter())), tree);
        drop(value);
        assert!(tree_weak.upgrade().is_some(), "cursor must retain its tree");
        drop(db);
        let owner = weak.upgrade().expect("cursor must retain the registered database");
        assert!(Arc::ptr_eq(&owner, &open_db(path.into()).await?));
        drop(cursor);
        Ok(())
    }
}
