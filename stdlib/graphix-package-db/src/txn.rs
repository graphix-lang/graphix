use crate::{
    tree::{
        Db, DbError, DbValue, KeyTyp, META_TREE, MetaStore, OpenTreeEv, TreeOpener,
        TreeTypes, blocking, encoded, insert_arg, key_arg, meta_key, opt_value,
        writes_arg,
    },
    watch::{self, Changes},
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_derive::builtin;
use graphix_package_core::{CachedArgsAsync, CachedVals};
use netidx::publisher::Typ;
use netidx_derive::IntoValue;
use netidx_value::Value;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use sled::{
    IVec,
    transaction::{ConflictableTransactionError, TransactionError, TransactionalTree},
};
use std::{collections::hash_map::Entry, fmt, result, sync::Arc};

#[derive(Debug, PartialEq, Eq, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum CommitError {
    DbError(ArcStr),
    Conflict,
    NotDurable(ArcStr),
}

impl From<DbError> for CommitError {
    fn from(DbError::DbError(msg): DbError) -> Self {
        Self::DbError(msg)
    }
}

/// The tree a transaction's part is over: one that stood when it was
/// opened, or a name the commit creates, empty until then.
enum Target {
    Tree(sled::Tree),
    New(ArcStr),
}

/// One tree's part of a transaction: each key it read, with the value it
/// saw, and each write it will make (`None` removes).
struct TreeTxn {
    target: Target,
    read: AHashMap<IVec, Option<IVec>>,
    write: AHashMap<IVec, Option<IVec>>,
}

impl TreeTxn {
    /// The key's value as this transaction sees it: its own write, else
    /// what it read before, else the tree's, which is recorded.
    fn current(&mut self, key: &IVec) -> Result<Option<IVec>> {
        if let Some(v) = self.write.get(key).or_else(|| self.read.get(key)) {
            return Ok(v.clone());
        }
        let v = match &self.target {
            Target::Tree(tree) => tree.get(key)?,
            Target::New(_) => None,
        };
        self.read.insert(key.clone(), v.clone());
        Ok(v)
    }

    fn get(&mut self, key: &[u8]) -> Result<Option<Value>> {
        opt_value(self.current(&IVec::from(key))?)
    }

    /// Buffer a write and answer the value it replaces.
    fn put(&mut self, key: &[u8], value: Option<IVec>) -> Result<Option<Value>> {
        let key = IVec::from(key);
        let prev = self.current(&key)?;
        self.write.insert(key, value);
        opt_value(prev)
    }
}

/// Why a commit's sled transaction aborted.
enum Refused {
    Conflict,
    Meta(anyhow::Error),
}

/// A transaction: reads go to the trees as they stand and writes are
/// buffered, so nothing is held between the program's operations;
/// `commit` checks every read and applies every write in one sled
/// transaction.
struct TxnState {
    trees: Vec<TreeTxn>,
    /// The slot of each tree opened, by meta key: a tree opened twice is
    /// one slot, so both handles see one transaction.
    opened: AHashMap<ArcStr, usize>,
    pending_meta: AHashMap<ArcStr, TreeTypes>,
    /// Declared last: the trees drop while it holds the database, which
    /// it drops on a blocking thread.
    db: Db,
}

impl TxnState {
    fn open_tree(&mut self, name: Option<ArcStr>, types: TreeTypes) -> Result<usize> {
        types.concrete()?;
        let key = ArcStr::from(meta_key(name.as_ref())?);
        if !self.db.open_tree(META_TREE)?.check(&key, &types)? {
            match self.pending_meta.entry(key.clone()) {
                Entry::Vacant(e) => {
                    e.insert(types);
                }
                Entry::Occupied(e) if *e.get() != types => {
                    bail!("conflicting types for tree '{key}' within transaction")
                }
                Entry::Occupied(_) => (),
            }
        }
        if let Some(idx) = self.opened.get(&key) {
            return Ok(*idx);
        }
        let target = match name {
            None => Target::Tree((****self.db).clone()),
            Some(n) if self.db.tree_names().iter().any(|t| *t == n.as_bytes()) => {
                Target::Tree(self.db.open_tree(n.as_bytes())?)
            }
            Some(n) => Target::New(n),
        };
        let idx = self.trees.len();
        self.trees.push(TreeTxn {
            target,
            read: AHashMap::new(),
            write: AHashMap::new(),
        });
        self.opened.insert(key, idx);
        Ok(idx)
    }

    fn tree(&mut self, idx: usize) -> Result<&mut TreeTxn> {
        self.trees.get_mut(idx).ok_or_else(|| anyhow!("invalid tree index"))
    }

    /// Every key read still holds the value read, the new trees' types are
    /// stored and the writes made, or nothing is.
    fn check_and_apply(
        &self,
        tx: &[TransactionalTree],
        changes: &mut Changes,
    ) -> Result<(), ConflictableTransactionError<Refused>> {
        let abort = |r| Err(ConflictableTransactionError::Abort(r));
        for (t, tx) in self.trees.iter().zip(tx) {
            for (k, v) in &t.read {
                if tx.get(k)? != *v {
                    return abort(Refused::Conflict);
                }
            }
        }
        if let Some(meta) = tx.get(self.trees.len()) {
            for (name, types) in &self.pending_meta {
                if let Err(e) = meta.check_or_store(name, types) {
                    return abort(Refused::Meta(e));
                }
            }
        }
        for (i, (t, tx)) in self.trees.iter().zip(tx).enumerate() {
            for (k, v) in &t.write {
                let old = match v {
                    Some(v) => tx.insert(k.clone(), v.clone())?,
                    None => tx.remove(k.clone())?,
                };
                changes.record(i, k, old.as_deref(), v.as_deref());
            }
        }
        Ok(())
    }

    /// Apply the transaction. A tree it opened that did not stand is
    /// created here, and dropped again when the commit does not apply and
    /// nothing claimed it meanwhile. An applied commit that wrote is made
    /// durable once `creating` is released: applied and visible either
    /// way, a failed flush is its own outcome, never a DbError a retry would
    /// apply again.
    fn commit(self) -> Result<result::Result<(), CommitError>> {
        let outcome = {
            let _creating = self.db.creating.lock();
            let mut created: LPooled<Vec<ArcStr>> = LPooled::take();
            let res = self.apply(&mut created);
            if !matches!(res, Ok(Outcome::Applied)) {
                if let Err(e) = self.drop_unclaimed(&created) {
                    log::warn!("db: dropping the trees a failed commit created: {e:#}");
                }
            }
            res?
        };
        Ok(match outcome {
            Outcome::Conflict => Err(CommitError::Conflict),
            Outcome::Applied if !self.writes() => Ok(()),
            Outcome::Applied => match self.db.flush() {
                Ok(_) => Ok(()),
                Err(e) => {
                    Err(CommitError::NotDurable(format_compact!("{e}").as_str().into()))
                }
            },
        })
    }

    /// Whether applying the transaction writes anything.
    fn writes(&self) -> bool {
        !self.pending_meta.is_empty() || self.trees.iter().any(|t| !t.write.is_empty())
    }

    /// Drop each of `created` that is still empty and has no types: a
    /// program that opened it outside the transaction stored its types.
    fn drop_unclaimed(&self, created: &[ArcStr]) -> Result<()> {
        let meta = self.db.open_tree(META_TREE)?;
        for name in created {
            if self.db.open_tree(name.as_bytes())?.is_empty()
                && meta.get(name.as_bytes())?.is_none()
            {
                self.db.drop_tree(name.as_bytes())?;
            }
        }
        Ok(())
    }

    fn apply(&self, created: &mut Vec<ArcStr>) -> Result<Outcome> {
        let mut trees: Vec<sled::Tree> = Vec::with_capacity(self.trees.len() + 1);
        for t in &self.trees {
            trees.push(match &t.target {
                Target::Tree(tree) => tree.clone(),
                Target::New(name) => {
                    if !self.db.tree_names().iter().any(|t| *t == name.as_bytes()) {
                        created.push(name.clone());
                    }
                    self.db.open_tree(name.as_bytes())?
                }
            });
        }
        if !self.pending_meta.is_empty() {
            trees.push(self.db.open_tree(META_TREE)?);
        }
        if trees.is_empty() {
            return Ok(Outcome::Applied);
        }
        let res =
            watch::transaction(&self.db, &trees, self.trees.len(), |tx, changes| {
                self.check_and_apply(tx, changes)
            });
        match res {
            Ok(()) => Ok(Outcome::Applied),
            Err(TransactionError::Abort(Refused::Conflict)) => Ok(Outcome::Conflict),
            Err(TransactionError::Abort(Refused::Meta(e))) => Err(e),
            Err(TransactionError::Storage(e)) => Err(e.into()),
        }
    }
}

/// Whether a commit applied: a conflict applies nothing.
enum Outcome {
    Applied,
    Conflict,
}

pub(crate) struct TxnInner {
    /// `None` once committed or rolled back.
    state: Mutex<Option<TxnState>>,
}

impl TxnInner {
    fn with_state<T>(&self, f: impl FnOnce(&mut TxnState) -> Result<T>) -> Result<T> {
        match &mut *self.state.lock() {
            Some(s) => f(s),
            None => bail!("the transaction has ended"),
        }
    }

    fn end(&self) -> Result<TxnState> {
        self.state.lock().take().ok_or_else(|| anyhow!("the transaction has ended"))
    }
}

impl fmt::Debug for TxnInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("TxnInner").finish()
    }
}

#[derive(Debug, Clone)]
pub(crate) struct TxnValue {
    inner: Arc<TxnInner>,
}

graphix_package_core::impl_abstract_arc!(
    TxnValue,
    static TXN_WRAPPER = "db::txn::Txn"
);

pub(crate) struct TxnTreeInner {
    txn: Arc<TxnInner>,
    tree_idx: usize,
    key_typ: Option<Typ>,
}

impl fmt::Debug for TxnTreeInner {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("TxnTreeInner").field("tree_idx", &self.tree_idx).finish()
    }
}

impl KeyTyp for Arc<TxnTreeInner> {
    fn key_typ(&self) -> Option<Typ> {
        self.key_typ
    }
}

#[derive(Debug, Clone)]
pub(crate) struct TxnTreeValue {
    inner: Arc<TxnTreeInner>,
}

graphix_package_core::impl_abstract_arc!(
    TxnTreeValue,
    static TXN_TREE_WRAPPER = "db::txn::TxnTree"
);

#[builtin]
pub(crate) async fn db_txn_begin(db: DbValue) -> Result<TxnValue, DbError> {
    let state = TxnState {
        trees: Vec::new(),
        opened: AHashMap::new(),
        pending_meta: AHashMap::new(),
        db: db.inner,
    };
    Ok(TxnValue { inner: Arc::new(TxnInner { state: Mutex::new(Some(state)) }) })
}

#[derive(Debug)]
pub(crate) struct FromTxn;

impl TreeOpener for FromTxn {
    const NAME: &str = crate::sig::db_txn_tree::NAME;
    const TREE_NAME: usize = crate::sig::db_txn_tree::index::name;
    type Handle = Arc<TxnInner>;

    fn handle(cached: &CachedVals) -> Option<Arc<TxnInner>> {
        cached.get::<TxnValue>(crate::sig::db_txn_tree::index::txn).map(|txn| txn.inner)
    }

    fn open(
        txn: Arc<TxnInner>,
        name: Option<ArcStr>,
        types: TreeTypes,
    ) -> impl Future<Output = Value> + Send {
        async move {
            blocking(move || {
                let key_typ = types.key;
                let tree_idx = txn.with_state(|s| s.open_tree(name, types))?;
                Ok(TXN_TREE_WRAPPER.wrap(TxnTreeValue {
                    inner: Arc::new(TxnTreeInner { txn, tree_idx, key_typ }),
                }))
            })
            .await
            .unwrap_or_else(DbError::into_error)
        }
    }
}

pub(crate) type DbTxnTree = CachedArgsAsync<OpenTreeEv<FromTxn>>;

/// One operation on a transaction's tree, over its arguments as `enc`
/// encodes them; a failed encoding is the builtin's DbError.
async fn txn_op<A, T, const N: usize>(
    t: TxnTreeValue,
    args: [Value; N],
    enc: impl FnOnce(&Arc<TxnTreeInner>, [Value; N]) -> Result<A> + Send + 'static,
    f: impl FnOnce(&mut TreeTxn, A) -> Result<T> + Send + 'static,
) -> result::Result<T, DbError>
where
    T: Send + 'static,
{
    encoded(t.inner, args, enc, |tt, a| tt.txn.with_state(|s| f(s.tree(tt.tree_idx)?, a)))
        .await
}

#[builtin(cancel_safe = false, data_args(key), data_result)]
pub(crate) async fn db_txn_get(
    t: TxnTreeValue,
    key: Value,
) -> result::Result<Option<Value>, DbError> {
    txn_op(t, [key], key_arg, |t, key| t.get(&key)).await
}

#[builtin(cancel_safe = false, data_args(key), data_result)]
pub(crate) async fn db_txn_remove(
    t: TxnTreeValue,
    key: Value,
) -> result::Result<Option<Value>, DbError> {
    txn_op(t, [key], key_arg, |t, key| t.put(&key, None)).await
}

#[builtin(cancel_safe = false, data_args(key, value), data_result)]
pub(crate) async fn db_txn_insert(
    t: TxnTreeValue,
    key: Value,
    value: Value,
) -> result::Result<Option<Value>, DbError> {
    txn_op(t, [key, value], insert_arg, |t, (k, v)| {
        t.put(&k, Some(IVec::from(v.as_slice())))
    })
    .await
}

#[builtin(cancel_safe = false, data_args(ops), data_result)]
pub(crate) async fn db_txn_batch(
    t: TxnTreeValue,
    ops: Value,
) -> result::Result<(), DbError> {
    txn_op(t, [ops], writes_arg, |t, mut writes| {
        t.write.extend(writes.drain(..));
        Ok(())
    })
    .await
}

#[builtin(cancel_safe = false)]
pub(crate) async fn db_txn_commit(txn: TxnValue) -> result::Result<(), CommitError> {
    blocking(move || txn.inner.end()?.commit()).await?
}

#[builtin(cancel_safe = false)]
pub(crate) async fn db_txn_rollback(txn: TxnValue) -> result::Result<(), DbError> {
    blocking(move || txn.inner.end().map(|_| ())).await
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::tree::open_db;
    use poolshark::global::GPooled;
    use std::thread::{self, ThreadId};

    static ENCODED_ON: Mutex<Option<ThreadId>> = Mutex::new(None);

    fn probe_key_arg(
        tree: &Arc<TxnTreeInner>,
        args: [Value; 1],
    ) -> Result<GPooled<Vec<u8>>> {
        *ENCODED_ON.lock() = Some(thread::current().id());
        key_arg(tree, args)
    }

    #[tokio::test]
    async fn txn_encoding_runs_on_a_blocking_thread() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let db = open_db(dir.path().to_str().unwrap().into()).await?;
        let tree = TreeTxn {
            target: Target::Tree(db.open_tree("t")?),
            read: AHashMap::new(),
            write: AHashMap::new(),
        };
        let txn = Arc::new(TxnInner {
            state: Mutex::new(Some(TxnState {
                trees: vec![tree],
                opened: AHashMap::new(),
                pending_meta: AHashMap::new(),
                db,
            })),
        });
        let tree = TxnTreeValue {
            inner: Arc::new(TxnTreeInner {
                txn,
                tree_idx: 0,
                key_typ: Some(Typ::String),
            }),
        };
        let get =
            txn_op(tree, [Value::from("key")], probe_key_arg, |tree, key| tree.get(&key));
        assert!(ENCODED_ON.lock().is_none(), "a call not yet run must not encode");
        assert_eq!(get.await.unwrap(), None);
        assert_ne!(*ENCODED_ON.lock(), Some(thread::current().id()));
        assert!(ENCODED_ON.lock().is_some());
        Ok(())
    }

    /// A commit sends its changes to the trees' watches; one that fails
    /// sends nothing.
    #[tokio::test]
    async fn commit_reaches_watches() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let db = open_db(dir.path().to_str().unwrap().into()).await?;
        let tree = db.open_tree("t")?;
        let (tx, mut heard) = futures::channel::mpsc::unbounded();
        let _watch = db.watches(&tree).add(b"k", tx);
        let types = TreeTypes::string_to_string();
        let enc = |v: &str| {
            crate::encoding::encode_value(&Value::String(ArcStr::from(v))).unwrap()
        };
        let commit =
            |write: &str, read: bool| -> Result<result::Result<(), CommitError>> {
                let write = IVec::from(enc(write).as_slice());
                let mut state = TxnState {
                    trees: Vec::new(),
                    opened: AHashMap::new(),
                    pending_meta: AHashMap::new(),
                    db: db.clone(),
                };
                let t = state.open_tree(Some("t".into()), types.clone())?;
                if read {
                    state.tree(t)?.get(b"k1")?;
                    tree.insert(b"k1", enc("moved").as_slice())?;
                }
                state.tree(t)?.put(b"k1", Some(write.clone()))?;
                state.tree(t)?.put(b"other", Some(write))?;
                state.commit()
            };
        assert_eq!(commit("v", false)?, Ok(()));
        let batch = heard.try_recv()?;
        assert_eq!(batch.len(), 1);
        let change = &batch[0];
        assert_eq!(&*change.key, b"k1");
        assert_eq!(change.value.as_deref(), Some(enc("v").as_slice()));
        assert!(heard.try_recv().is_err(), "a key outside the prefix was heard");
        assert_eq!(commit("w", true)?, Err(CommitError::Conflict));
        assert!(heard.try_recv().is_err(), "a failed commit was heard");
        Ok(())
    }

    /// A commit that fails drops the tree it created, and a later open
    /// starts it empty with its own types.
    #[tokio::test]
    async fn failed_commit_drops_its_new_tree() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let db = open_db(dir.path().to_str().unwrap().into()).await?;
        let types = TreeTypes::string_to_string();
        let old = db.open_tree("old")?;
        let mut state = TxnState {
            trees: Vec::new(),
            opened: AHashMap::new(),
            pending_meta: AHashMap::new(),
            db: db.clone(),
        };
        let o = state.open_tree(Some("old".into()), types.clone())?;
        let f = state.open_tree(Some("fresh".into()), types)?;
        assert!(!db.tree_names().iter().any(|n| &**n == b"fresh"));
        state.tree(o)?.get(b"k")?;
        state.tree(f)?.put(b"k", Some(IVec::from(b"v")))?;
        old.insert(b"k", b"changed")?;
        let conflict = state.commit()?;
        assert_eq!(conflict, Err(CommitError::Conflict));
        assert!(!db.tree_names().iter().any(|n| &**n == b"fresh"));
        Ok(())
    }
}
