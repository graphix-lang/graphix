use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use enumflags2::BitFlags;
use graphix_compiler::{
    CompileCtx, ExecCtx, Node, Rt, Scope,
    env::Env,
    expr::ExprId,
    image::ImageBuf,
    typ::{FnType, Type},
};
use graphix_derive::builtin;
use graphix_package_core::{
    CachedArgsAsync, CachedVals, EvalCachedAsync, ImageState, elements,
};
use netidx::{path::Path, publisher::Typ};
use netidx_core::pack::{Pack, PackError};
use netidx_derive::{IntoValue, Pack};
use netidx_value::{ValArray, Value};
use parking_lot::Mutex;
use poolshark::{global::GPooled, local::LPooled};
use std::{
    fmt,
    marker::PhantomData,
    ops::Deref,
    path::PathBuf,
    pin::pin,
    result,
    sync::{Arc, LazyLock, Weak},
};

use crate::{
    encoding::{
        ENCODE_MANY_POOL, decode_key, decode_value, encode_key, encode_value,
        for_batch_ops,
    },
    watch::{self, Changes, Watches},
};

use sled::transaction::{ConflictableTransactionError, TransactionError};
use tokio::sync::Notify;

pub(crate) use graphix_package_core::Reaped;

pub(crate) struct Database {
    db: sled::Db,
    /// Held while a tree is created with its types or dropped, and by
    /// every commit and import, so a transaction's commit that created a
    /// tree and failed drops only one nothing else has claimed.
    pub(crate) creating: Mutex<()>,
    /// The watches on each tree, by its name, while anything holds them.
    watches: Mutex<AHashMap<sled::IVec, Weak<Watches>>>,
    // The database drops before waiting openers are notified.
    _registration: Registration,
}

impl Deref for Database {
    type Target = sled::Db;

    fn deref(&self) -> &Self::Target {
        &self.db
    }
}

impl Database {
    /// The watches on `tree`.
    pub(crate) fn watches(&self, tree: &sled::Tree) -> Arc<Watches> {
        let mut all = self.watches.lock();
        let name = tree.name();
        if let Some(w) = all.get(&name).and_then(Weak::upgrade) {
            return w;
        }
        all.retain(|_, w| w.strong_count() > 0);
        let w = Arc::new(Watches::default());
        all.insert(name, Arc::downgrade(&w));
        w
    }

    /// End the watches on a dropped tree, each told so: one made later
    /// under its name starts with none.
    fn forget_watches(&self, name: &[u8]) {
        let watches = self.watches.lock().remove(name).and_then(|w| w.upgrade());
        if let Some(w) = watches {
            w.end()
        }
    }
}

struct Registration(PathBuf);

impl Drop for Registration {
    fn drop(&mut self) {
        OPEN.dbs.lock().remove(&self.0);
        OPEN.closed.notify_waiters();
    }
}

pub(crate) type Db = Arc<Reaped<Database>>;

#[derive(Debug, Clone)]
pub struct DbValue {
    pub(crate) inner: Db,
}

graphix_package_core::impl_abstract_arc!(
    DbValue,
    pub(crate) static DB_WRAPPER = "db::Db"
);

/// One sled handle per database in the process: sled locks a database's
/// files while any handle lives, so a second open would fail.
struct OpenDbs {
    dbs: Mutex<AHashMap<PathBuf, Weak<Reaped<Database>>>>,
    closed: Notify,
}

static OPEN: LazyLock<OpenDbs> =
    LazyLock::new(|| OpenDbs { dbs: Mutex::new(AHashMap::new()), closed: Notify::new() });

fn try_open_db(path: &str) -> Result<Option<Db>> {
    let mut open = OPEN.dbs.lock();
    if let Ok(path) = std::fs::canonicalize(path)
        && let Some(db) = open.get(&path)
    {
        return Ok(db.upgrade());
    }
    let db = sled::open(path)?;
    let path = std::fs::canonicalize(path)?;
    let db = Arc::new(Reaped::new(Database {
        db,
        creating: Mutex::new(()),
        watches: Mutex::new(AHashMap::new()),
        _registration: Registration(path.clone()),
    }));
    open.insert(path, Arc::downgrade(&db));
    Ok(Some(db))
}

pub(super) async fn open_db(path: ArcStr) -> Result<Db> {
    loop {
        let mut closed = pin!(OPEN.closed.notified());
        closed.as_mut().enable();
        let path = path.clone();
        match tokio::task::spawn_blocking(move || try_open_db(&path)).await?? {
            Some(db) => return Ok(db),
            None => closed.await,
        }
    }
}

#[derive(Debug)]
pub(crate) struct TreeInner {
    pub(crate) tree: sled::Tree,
    pub(crate) key_typ: Option<Typ>,
    pub(crate) watches: Arc<Watches>,
    _db: Db,
}

impl TreeInner {
    /// Write to the tree with `f`, which records what it changed as tree 0.
    fn write<T>(
        &self,
        f: impl FnOnce(&sled::Tree, &mut Changes) -> Result<T>,
    ) -> Result<T> {
        watch::write(&[(&self.watches, &self.tree)], |changes| f(&self.tree, changes))
    }

    pub(crate) fn insert(&self, key: &[u8], value: &[u8]) -> Result<Option<sled::IVec>> {
        self.write(|tree, changes| {
            let old = tree.insert(key, value)?;
            changes.record(0, key, old.as_deref(), Some(value));
            Ok(old)
        })
    }

    pub(crate) fn remove(&self, key: &[u8]) -> Result<Option<sled::IVec>> {
        self.write(|tree, changes| {
            let old = tree.remove(key)?;
            changes.record(0, key, old.as_deref(), None);
            Ok(old)
        })
    }

    /// Remove the least key's entry, or the greatest's when `max`.
    pub(crate) fn pop(&self, max: bool) -> Result<Option<(sled::IVec, sled::IVec)>> {
        self.write(|tree, changes| {
            let popped = if max { tree.pop_max()? } else { tree.pop_min()? };
            if let Some((k, v)) = &popped {
                changes.record(0, k, Some(v), None);
            }
            Ok(popped)
        })
    }

    pub(crate) fn compare_and_swap(
        &self,
        key: &[u8],
        old: Option<&[u8]>,
        new: Option<&[u8]>,
    ) -> Result<Result<(), sled::CompareAndSwapError>> {
        self.write(|tree, changes| {
            let res = tree.compare_and_swap(key, old, new)?;
            if res.is_ok() {
                changes.record(0, key, old, new);
            }
            Ok(res)
        })
    }

    /// Apply `writes` in order, atomically.
    pub(crate) fn apply_batch(&self, writes: &Writes) -> Result<()> {
        self.write(|tree, changes| {
            if !changes.wanted() {
                for (k, v) in writes.iter() {
                    changes.touched(0, k, v.as_deref());
                }
            } else {
                let mut now: LPooled<AHashMap<sled::IVec, Option<sled::IVec>>> =
                    LPooled::take();
                for (k, v) in writes.iter() {
                    let old = match now.get(k) {
                        Some(old) => old.clone(),
                        None => tree.get(k)?,
                    };
                    changes.record(0, k, old.as_deref(), v.as_deref());
                    now.insert(k.clone(), v.clone());
                }
            }
            let mut batch = sled::Batch::default();
            for (k, v) in writes.iter() {
                match v {
                    Some(v) => batch.insert(k.clone(), v.clone()),
                    None => batch.remove(k.clone()),
                }
            }
            if let Err(e) = tree.apply_batch(batch) {
                changes.clear();
                return Err(e.into());
            }
            Ok(())
        })
    }
}

pub(crate) type Tree = Arc<Reaped<TreeInner>>;

#[derive(Debug, Clone)]
pub struct TreeValue {
    pub(crate) inner: Tree,
}

graphix_package_core::impl_abstract_arc!(
    TreeValue,
    pub(crate) static TREE_WRAPPER = "db::Tree"
);

pub(crate) fn tree_inner(db: Db, tree: sled::Tree, key_typ: Option<Typ>) -> Tree {
    let watches = db.watches(&tree);
    Arc::new(Reaped::new(TreeInner { tree, key_typ, watches, _db: db }))
}

pub(super) fn wrap_tree(db: Db, tree: sled::Tree, key_typ: Option<Typ>) -> Value {
    TREE_WRAPPER.wrap(TreeValue { inner: tree_inner(db, tree, key_typ) })
}

#[derive(Debug, PartialEq, Eq, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum DbError {
    DbError(ArcStr),
}

impl DbError {
    pub(crate) fn into_error(self) -> Value {
        Value::Error(Value::from(self).into())
    }
}

impl From<anyhow::Error> for DbError {
    fn from(e: anyhow::Error) -> Self {
        Self::DbError(format_compact!("{e:#}").as_str().into())
    }
}

/// Run `f` on a blocking thread; its error, or its panic, is a `DbError`.
pub(crate) async fn blocking<T, F>(f: F) -> result::Result<T, DbError>
where
    T: Send + 'static,
    F: FnOnce() -> Result<T> + Send + 'static,
{
    match tokio::task::spawn_blocking(f).await {
        Err(e) => {
            Err(DbError::DbError(format_compact!("task panicked: {e}").as_str().into()))
        }
        Ok(Err(e)) => Err(e.into()),
        Ok(Ok(v)) => Ok(v),
    }
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct Entry(pub(crate) Value, pub(crate) Value);

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum CasMismatch {
    Mismatch(Option<Value>),
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct TypePair(ArcStr, ArcStr);

pub(crate) fn opt_value(v: Option<sled::IVec>) -> Result<Option<Value>> {
    v.map(|v| decode_value(&v)).transpose()
}

fn entry(tree: &TreeInner, e: Option<(sled::IVec, sled::IVec)>) -> Result<Option<Entry>> {
    e.map(|(k, v)| Ok(Entry(decode_key(tree.key_typ, &k)?, decode_value(&v)?)))
        .transpose()
}

pub(crate) const META_TREE: &[u8] = b"$$__graphix_meta__$$";
const DEFAULT_TREE_META: &str = "$$__graphix_default__$$";

/// The names a program may not open, drop or see: the meta tree, the
/// default tree's meta key, and sled's own name for the default tree.
const RESERVED: [&[u8]; 3] =
    [META_TREE, DEFAULT_TREE_META.as_bytes(), b"__sled__default"];

/// The meta key of the tree a program names, null for the default tree.
pub(crate) fn meta_key(name: Option<&ArcStr>) -> Result<&str> {
    match name {
        None => Ok(DEFAULT_TREE_META),
        Some(n) if RESERVED.contains(&n.as_bytes()) => {
            bail!("tree name '{n}' is reserved")
        }
        Some(n) => Ok(n),
    }
}

/// The version of the stored form: the meta entry's text and the key
/// encoding. A tree written under another version does not open.
const META_VERSION: &str = "3";

/// The types a tree was opened with, `key` set when its keys are one
/// primitive type (stored untagged).
#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct TreeTypes {
    pub(crate) key: Option<Typ>,
    key_str: ArcStr,
    val_str: ArcStr,
}

impl TreeTypes {
    fn with(key: Option<Typ>, key_str: ArcStr, val_str: ArcStr) -> Self {
        Self { key, key_str, val_str }
    }

    fn of(resolved: Option<&FnType>, env: &Env) -> Self {
        let Some(params) = resolved.and_then(|ft| tree_params_of_result_type(&ft.rtype))
        else {
            return Self::default();
        };
        Self::with(
            prim_typ(&params[0]),
            stored_type(&params[0], env),
            stored_type(&params[1], env),
        )
    }

    #[cfg(test)]
    pub(crate) fn string_to_string() -> Self {
        Self::with(Some(Typ::String), "string".into(), "string".into())
    }

    pub(crate) fn concrete(&self) -> Result<()> {
        let concrete = |s: &str| !s.is_empty() && !s.starts_with('\'');
        if !concrete(&self.key_str) || !concrete(&self.val_str) {
            bail!("tree requires concrete type annotations")
        }
        Ok(())
    }

    fn entry(&self) -> compact_str::CompactString {
        format_compact!("{META_VERSION}\0{}\0{}", self.key_str, self.val_str)
    }

    /// Whether a stored meta entry is these types.
    fn check(&self, name: &str, stored: &[u8]) -> Result<()> {
        let (k, v) = parse_meta(name, stored)?;
        if k != self.key_str || v != self.val_str {
            bail!(
                "tree '{name}' has type Tree<{k}, {v}> but was opened as Tree<{}, {}>",
                self.key_str,
                self.val_str
            )
        }
        Ok(())
    }
}

impl ImageState for TreeTypes {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.key.map(|t| t as u64).encode(buf)?;
        self.key_str.encode(buf)?;
        self.val_str.encode(buf)
    }

    fn image_decode<R: Rt>(
        _ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let key = <Option<u64>>::decode(buf)?
            .map(|bits| {
                BitFlags::<Typ>::from_bits(bits)
                    .ok()
                    .and_then(|f| f.exactly_one())
                    .ok_or(PackError::UnknownTag)
            })
            .transpose()?;
        let key_str = ArcStr::decode(buf)?;
        let val_str = ArcStr::decode(buf)?;
        Ok(Self::with(key, key_str, val_str))
    }
}

fn parse_meta<'a>(name: &str, stored: &'a [u8]) -> Result<(&'a str, &'a str)> {
    let mut parts = std::str::from_utf8(stored)?.split('\0');
    match (parts.next(), parts.next(), parts.next(), parts.next()) {
        (Some(META_VERSION), Some(k), Some(v), None) => Ok((k, v)),
        _ => bail!("tree '{name}' was written by another version of the db package"),
    }
}

/// What every tree opener does to the meta tree: an absent entry is
/// written, a present one must be these types.
pub(crate) trait MetaStore {
    fn get(&self, key: &[u8]) -> Result<Option<sled::IVec>>;
    fn insert_if_absent(&self, key: &[u8], value: &[u8]) -> Result<Option<sled::IVec>>;

    fn check_or_store(&self, name: &str, types: &TreeTypes) -> Result<()> {
        match self.insert_if_absent(name.as_bytes(), types.entry().as_bytes())? {
            None => Ok(()),
            Some(stored) => types.check(name, &stored),
        }
    }

    /// Whether the stored entry, if any, is these types.
    fn check(&self, name: &str, types: &TreeTypes) -> Result<bool> {
        match self.get(name.as_bytes())? {
            None => Ok(false),
            Some(stored) => types.check(name, &stored).map(|()| true),
        }
    }
}

impl MetaStore for sled::Tree {
    fn get(&self, key: &[u8]) -> Result<Option<sled::IVec>> {
        Ok(sled::Tree::get(self, key)?)
    }

    fn insert_if_absent(&self, key: &[u8], value: &[u8]) -> Result<Option<sled::IVec>> {
        match self.compare_and_swap(key, None as Option<&[u8]>, Some(value))? {
            Ok(()) => Ok(None),
            Err(cas_err) => Ok(cas_err.current),
        }
    }
}

impl MetaStore for sled::transaction::TransactionalTree {
    fn get(&self, key: &[u8]) -> Result<Option<sled::IVec>> {
        Ok(sled::transaction::TransactionalTree::get(self, key)?)
    }

    fn insert_if_absent(&self, key: &[u8], value: &[u8]) -> Result<Option<sled::IVec>> {
        match sled::transaction::TransactionalTree::get(self, key)? {
            Some(existing) => Ok(Some(existing)),
            None => {
                self.insert(key, value)?;
                Ok(None)
            }
        }
    }
}

fn prim_typ(t: &Type) -> Option<Typ> {
    match t {
        Type::Primitive(flags) => flags.exactly_one(),
        _ => None,
    }
}

fn tree_params_of_result_type(t: &Type) -> Option<&[Type]> {
    match t {
        Type::Ref(r) if Path::basename(&*r.name) == Some("Result") => {
            r.params.iter().find_map(|p| match p {
                Type::Ref(t)
                    if matches!(Path::basename(&*t.name), Some("Tree" | "TxnTree"))
                        && t.params.len() == 2 =>
                {
                    Some(&*t.params)
                }
                _ => None,
            })
        }
        _ => None,
    }
}

/// A key or value type as its tree's meta stores it: printed with every
/// typedef expanded, a recursive one by name inside its own expansion, so
/// two programs agree on the text exactly when they agree on the type.
// CR claude for eric: [bug/medium] The stored text names a recursive typedef where its
// cycle closes, so it depends on the name. A tree made as Tree<string, L>, with `type L
// = [`Cons(i64, L), `Nil]`, refuses to open as M (the same body under another name) or
// as W<i64>, though the check holds them equal (`let y: M = x` with x: L checks).
// Renaming the typedef locks a program out of its own data. The doc's "agree on the
// text exactly when they agree on the type" does not hold. The text also unrolls the
// cycle once more at the top than inside a container, because the resolved 'v arrives
// expanded and Array<L> does not. Print a closed cycle as a back-reference by depth
// instead of by name, from one unrolling. That changes the stored text of every
// recursive type, so it needs a META_VERSION decision. probe:
// design/review-2026-11-16/repro/db2-recursive-type-meta-by-name.gx (db2-04)
fn stored_type(t: &Type, env: &Env) -> ArcStr {
    const MAX_DEPTH: usize = 256;
    fn expand(t: &Type, env: &Env, open: &mut Vec<*const ()>) -> Type {
        if open.len() > MAX_DEPTH {
            return t.clone();
        }
        if let Type::Ref(tr) = t {
            let Some(r) = tr.resolve_in(env) else { return t.clone() };
            let id = &*r as *const _ as *const ();
            if open.contains(&id) {
                return t.clone();
            }
            let Ok(body) = t.lookup_ref(env) else { return t.clone() };
            open.push(id);
            let body = expand(&body, env, open);
            open.pop();
            return body;
        }
        let mut go = |t: &Type| expand(t, env, open);
        match t {
            Type::Set(ts) => Type::Set(ts.iter().map(go).collect()),
            Type::Tuple(ts) => Type::Tuple(ts.iter().map(go).collect()),
            Type::Error(t) => Type::Error(triomphe::Arc::new(go(t))),
            Type::Array(t) => Type::Array(triomphe::Arc::new(go(t))),
            Type::List(t) => Type::List(triomphe::Arc::new(go(t))),
            Type::Map(m) => Type::map(go(&m.key), go(&m.value)),
            Type::Struct(fs) => {
                Type::Struct(fs.iter().map(|(n, t, w)| (n.clone(), go(t), *w)).collect())
            }
            Type::Variant(n, ts, w) => {
                Type::Variant(n.clone(), ts.iter().map(go).collect(), *w)
            }
            Type::Abstract { id, params } => {
                Type::Abstract { id: *id, params: params.iter().map(go).collect() }
            }
            t => t.clone(),
        }
    }
    let t = expand(&t.resolve_tvars(), env, &mut vec![]).normalize();
    ArcStr::from(format_compact!("{t}").as_str())
}

/// `f` over a handle and its arguments as `enc` encodes them, both on a
/// blocking thread; a failed encoding is the builtin's DbError.
pub(crate) async fn encoded<H, A, T, const N: usize>(
    h: H,
    args: [Value; N],
    enc: impl FnOnce(&H, [Value; N]) -> Result<A> + Send + 'static,
    f: impl FnOnce(&H, A) -> Result<T> + Send + 'static,
) -> result::Result<T, DbError>
where
    H: Send + 'static,
    T: Send + 'static,
{
    blocking(move || {
        let a = enc(&h, args)?;
        f(&h, a)
    })
    .await
}

pub(crate) fn key_arg(tree: &impl KeyTyp, [key]: [Value; 1]) -> Result<GPooled<Vec<u8>>> {
    encode_key(tree.key_typ(), &key)
}

/// A batch's writes in order, each a key and the value it writes (`None`
/// removes).
pub(crate) type Writes = LPooled<Vec<(sled::IVec, Option<sled::IVec>)>>;

pub(crate) fn writes_arg(tree: &impl KeyTyp, [batch]: [Value; 1]) -> Result<Writes> {
    let Some(ops) = elements(&batch) else {
        bail!("not a batch: {}", graphix_compiler::typ::Naked(&batch))
    };
    let mut writes: Writes = LPooled::take();
    for_batch_ops(tree.key_typ(), ops, |k, v| {
        writes.push((sled::IVec::from(k), v.map(sled::IVec::from)))
    })?;
    Ok(writes)
}

pub(crate) fn insert_arg(
    tree: &impl KeyTyp,
    [key, value]: [Value; 2],
) -> Result<(GPooled<Vec<u8>>, GPooled<Vec<u8>>)> {
    Ok((encode_key(tree.key_typ(), &key)?, encode_value(&value)?))
}

/// What knows a tree's key type: a tree or a transaction's tree.
pub(crate) trait KeyTyp {
    fn key_typ(&self) -> Option<Typ>;
}

impl KeyTyp for Tree {
    fn key_typ(&self) -> Option<Typ> {
        self.key_typ
    }
}

fn many_keys_arg(
    tree: &Tree,
    [keys]: [Value; 1],
) -> Result<GPooled<Vec<GPooled<Vec<u8>>>>> {
    let Some(each) = elements(&keys) else { bail!("not a collection of keys: {keys}") };
    let mut encoded = ENCODE_MANY_POOL.take();
    for key in each {
        encoded.push(encode_key(tree.key_typ, key)?);
    }
    Ok(encoded)
}

type Swap = (GPooled<Vec<u8>>, Option<GPooled<Vec<u8>>>, Option<GPooled<Vec<u8>>>);

fn swap_arg(tree: &Tree, [key, old, new]: [Value; 3]) -> Result<Swap> {
    let opt = |v: &Value| match v {
        Value::Null => Ok(None),
        v => encode_value(v).map(Some),
    };
    Ok((encode_key(tree.key_typ, &key)?, opt(&old)?, opt(&new)?))
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_flush(db: DbValue) -> result::Result<(), DbError> {
    blocking(move || {
        db.inner.flush()?;
        Ok(())
    })
    .await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_generate_id(db: DbValue) -> result::Result<u64, DbError> {
    blocking(move || Ok(db.inner.generate_id()?)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_size_on_disk(db: DbValue) -> result::Result<u64, DbError> {
    blocking(move || Ok(db.inner.size_on_disk()?)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_was_recovered(db: DbValue) -> result::Result<bool, DbError> {
    blocking(move || Ok(db.inner.was_recovered())).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_checksum(db: DbValue) -> result::Result<u32, DbError> {
    blocking(move || Ok(db.inner.checksum()?)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_tree_names(db: DbValue) -> result::Result<ValArray, DbError> {
    blocking(move || {
        let mut names: LPooled<Vec<Value>> = LPooled::take();
        for n in db.inner.tree_names() {
            if !RESERVED.contains(&&*n)
                && let Ok(s) = std::str::from_utf8(&n)
            {
                names.push(Value::String(ArcStr::from(s)));
            }
        }
        Ok(ValArray::from_iter_exact(names.drain(..)))
    })
    .await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_first(t: TreeValue) -> result::Result<Option<Entry>, DbError> {
    blocking(move || entry(&t.inner, t.inner.tree.first()?)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_last(t: TreeValue) -> result::Result<Option<Entry>, DbError> {
    blocking(move || entry(&t.inner, t.inner.tree.last()?)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_pop_min(t: TreeValue) -> result::Result<Option<Entry>, DbError> {
    blocking(move || entry(&t.inner, t.inner.pop(false)?)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_pop_max(t: TreeValue) -> result::Result<Option<Entry>, DbError> {
    blocking(move || entry(&t.inner, t.inner.pop(true)?)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_len(t: TreeValue) -> result::Result<u64, DbError> {
    blocking(move || Ok(t.inner.tree.len() as u64)).await
}

#[builtin(cancel_safe = false, data_result)]
pub(crate) async fn db_is_empty(t: TreeValue) -> result::Result<bool, DbError> {
    blocking(move || Ok(t.inner.tree.is_empty())).await
}

#[builtin(cancel_safe = false, data_args(key), data_result)]
pub(crate) async fn db_get(
    t: TreeValue,
    key: Value,
) -> result::Result<Option<Value>, DbError> {
    encoded(t.inner, [key], key_arg, |t, k| opt_value(t.tree.get(&*k)?)).await
}

#[builtin(cancel_safe = false, data_args(key), data_result)]
pub(crate) async fn db_remove(
    t: TreeValue,
    key: Value,
) -> result::Result<Option<Value>, DbError> {
    encoded(t.inner, [key], key_arg, |t, k| opt_value(t.remove(&k)?)).await
}

#[builtin(cancel_safe = false, data_args(key), data_result)]
pub(crate) async fn db_contains_key(
    t: TreeValue,
    key: Value,
) -> result::Result<bool, DbError> {
    encoded(t.inner, [key], key_arg, |t, k| Ok(t.tree.contains_key(&*k)?)).await
}

#[builtin(cancel_safe = false, data_args(key), data_result)]
pub(crate) async fn db_get_lt(
    t: TreeValue,
    key: Value,
) -> result::Result<Option<Entry>, DbError> {
    encoded(t.inner, [key], key_arg, |t, k| entry(t, t.tree.get_lt(&*k)?)).await
}

#[builtin(cancel_safe = false, data_args(key), data_result)]
pub(crate) async fn db_get_gt(
    t: TreeValue,
    key: Value,
) -> result::Result<Option<Entry>, DbError> {
    encoded(t.inner, [key], key_arg, |t, k| entry(t, t.tree.get_gt(&*k)?)).await
}

#[builtin(cancel_safe = false, data_args(key, value), data_result)]
pub(crate) async fn db_insert(
    t: TreeValue,
    key: Value,
    value: Value,
) -> result::Result<Option<Value>, DbError> {
    encoded(t.inner, [key, value], insert_arg, |t, (k, v)| opt_value(t.insert(&k, &v)?))
        .await
}

#[builtin(cancel_safe = false, data_args(ops), data_result)]
pub(crate) async fn db_batch(t: TreeValue, ops: Value) -> result::Result<(), DbError> {
    encoded(t.inner, [ops], writes_arg, |t, writes| t.apply_batch(&writes)).await
}

#[builtin(cancel_safe = false, data_args(keys), data_result)]
pub(crate) async fn db_get_many(
    t: TreeValue,
    keys: Value,
) -> result::Result<ValArray, DbError> {
    encoded(t.inner, [keys], many_keys_arg, |t, keys| {
        let mut vals: LPooled<Vec<Value>> = LPooled::take();
        for k in keys.iter() {
            vals.push(opt_value(t.tree.get(&**k)?)?.unwrap_or(Value::Null));
        }
        Ok(ValArray::from_iter_exact(vals.drain(..)))
    })
    .await
}

#[builtin(cancel_safe = false, data_args(key, old, new), data_result)]
pub(crate) async fn db_compare_and_swap(
    t: TreeValue,
    key: Value,
    old: Value,
    new: Value,
) -> result::Result<Option<CasMismatch>, DbError> {
    encoded(t.inner, [key, old, new], swap_arg, |t, (k, old, new)| {
        let old = old.as_ref().map(|v| v.as_slice());
        let new = new.as_ref().map(|v| v.as_slice());
        match t.compare_and_swap(&k, old, new)? {
            Ok(()) => Ok(None),
            Err(e) => Ok(Some(CasMismatch::Mismatch(opt_value(e.current)?))),
        }
    })
    .await
}

#[builtin(cancel_safe = false, data_args(name), data_result)]
pub(crate) async fn db_get_type(
    db: DbValue,
    name: Option<ArcStr>,
) -> result::Result<Option<TypePair>, DbError> {
    blocking(move || {
        let key = meta_key(name.as_ref())?;
        match db.inner.open_tree(META_TREE)?.get(key.as_bytes())? {
            None => Ok(None),
            Some(stored) => {
                let (k, v) = parse_meta(key, &stored)?;
                Ok(Some(TypePair(k.into(), v.into())))
            }
        }
    })
    .await
}

#[builtin(cancel_safe = false, data_args(name), data_result)]
pub(crate) async fn db_drop_tree(
    db: DbValue,
    name: ArcStr,
) -> result::Result<bool, DbError> {
    blocking(move || {
        meta_key(Some(&name))?;
        let db = &db.inner;
        let _creating = db.creating.lock();
        let existed = db.drop_tree(name.as_bytes())?;
        db.forget_watches(name.as_bytes());
        db.open_tree(META_TREE)?.remove(name.as_bytes())?;
        Ok(existed)
    })
    .await
}

#[derive(Pack)]
struct ExportTree {
    typ: Vec<u8>,
    name: Vec<u8>,
    entries: Vec<Vec<Vec<u8>>>,
}

#[derive(Pack)]
struct ExportData {
    trees: Vec<ExportTree>,
}

#[builtin(cancel_safe = false, data_args(path), data_result)]
pub(crate) async fn db_export(db: DbValue, path: ArcStr) -> result::Result<(), DbError> {
    blocking(move || {
        use std::io::Write;
        let data = ExportData {
            trees: db
                .inner
                .export()
                .into_iter()
                .map(|(typ, name, iter)| ExportTree {
                    typ,
                    name,
                    entries: iter.collect(),
                })
                .collect(),
        };
        let mut buf = Vec::with_capacity(data.encoded_len());
        data.encode(&mut buf)?;
        let mut w = std::io::BufWriter::new(std::fs::File::create(&*path)?);
        w.write_all(&buf)?;
        w.flush()?;
        Ok(())
    })
    .await
}

struct ImportTree {
    name: Vec<u8>,
    entries: LPooled<Vec<[Vec<u8>; 2]>>,
}

fn import_data(db: &Database, data: ExportData) -> Result<()> {
    if data.trees.is_empty() {
        return Ok(());
    }
    let data = data
        .trees
        .into_iter()
        .map(|tree| {
            if tree.typ != b"tree" {
                bail!("invalid import collection type")
            }
            let entries = tree
                .entries
                .into_iter()
                .map(|entry| {
                    entry.try_into().map_err(|_| {
                        anyhow!("invalid import entry: expected key and value")
                    })
                })
                .collect::<Result<LPooled<Vec<_>>>>()?;
            Ok(ImportTree { name: tree.name, entries })
        })
        .collect::<Result<LPooled<Vec<_>>>>()?;
    let mut order: LPooled<Vec<usize>> = (0..data.len()).collect();
    order.sort_unstable_by(|&a, &b| data[a].name.cmp(&data[b].name));
    if order.windows(2).any(|pair| data[pair[0]].name == data[pair[1]].name) {
        bail!("duplicate import collection")
    }
    for tree in &*data {
        order.clear();
        order.extend(0..tree.entries.len());
        order.sort_unstable_by(|&a, &b| tree.entries[a][0].cmp(&tree.entries[b][0]));
        if order
            .windows(2)
            .any(|pair| tree.entries[pair[0]][0] == tree.entries[pair[1]][0])
        {
            bail!("duplicate import key")
        }
    }
    let _creating = db.creating.lock();
    let existing: LPooled<Vec<_>> = db.tree_names().into_iter().collect();
    for tree in &*data {
        if existing.iter().any(|name| name.as_ref() == tree.name) {
            let dest = db.open_tree(&tree.name)?;
            for [key, _] in &*tree.entries {
                if dest.contains_key(key)? {
                    bail!("import would overwrite an existing key")
                }
            }
        }
    }
    let trees = data
        .iter()
        .map(|tree| db.open_tree(&tree.name))
        .collect::<sled::Result<LPooled<Vec<_>>>>()?;
    let res = watch::transaction(db, &trees, trees.len(), |tx, changes| {
        for (i, (src, dest)) in data.iter().zip(tx).enumerate() {
            for [key, value] in &*src.entries {
                if dest.get(key)?.is_some() {
                    return Err(ConflictableTransactionError::Abort(anyhow!(
                        "import would overwrite an existing key"
                    )));
                }
                dest.insert(key.as_slice(), value.as_slice())?;
                changes.record(i, key, None, Some(value));
            }
        }
        Ok(())
    });
    match res {
        Ok(()) => Ok(()),
        Err(TransactionError::Abort(e)) => Err(e),
        Err(TransactionError::Storage(e)) => Err(e.into()),
    }
}

#[builtin(cancel_safe = false, data_args(path), data_result)]
pub(crate) async fn db_import(db: DbValue, path: ArcStr) -> result::Result<(), DbError> {
    blocking(move || {
        let buf = std::fs::read(&*path)?;
        let data = ExportData::decode(&mut buf.as_slice())?;
        import_data(&db.inner, data)
    })
    .await
}

#[builtin]
pub(crate) async fn db_open(path: ArcStr) -> result::Result<DbValue, DbError> {
    Ok(DbValue { inner: open_db(path).await? })
}

/// How a tree opener reaches its tree: `db::tree` from a database,
/// `db::txn::tree` from a transaction.
pub(crate) trait TreeOpener: fmt::Debug + Send + Sync + 'static {
    const NAME: &str;
    /// Where the opener takes the tree's name, among its arguments.
    const TREE_NAME: usize;
    type Handle: fmt::Debug + Send + Sync + 'static;

    fn handle(cached: &CachedVals) -> Option<Self::Handle>;

    fn open(
        h: Self::Handle,
        name: Option<ArcStr>,
        types: TreeTypes,
    ) -> impl Future<Output = Value> + Send;
}

#[derive(Debug)]
pub(crate) struct OpenTreeEv<O> {
    types: TreeTypes,
    opener: PhantomData<O>,
}

impl<O> OpenTreeEv<O> {
    fn with(types: TreeTypes) -> Self {
        Self { types, opener: PhantomData }
    }
}

impl<O> Default for OpenTreeEv<O> {
    fn default() -> Self {
        Self::with(TreeTypes::default())
    }
}

impl<O: TreeOpener> ImageState for OpenTreeEv<O> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.types.image_encode(buf)
    }

    fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        Ok(Self::with(TreeTypes::image_decode(ctx, buf)?))
    }
}

impl<O: TreeOpener> EvalCachedAsync for OpenTreeEv<O> {
    type Args = (O::Handle, Option<ArcStr>, TreeTypes);

    const NAME: &str = O::NAME;
    const CANCEL_SAFE: bool = false;

    fn init<R: Rt>(
        ctx: &mut CompileCtx<R>,
        _typ: &FnType,
        resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node<R>],
        _top_id: ExprId,
    ) -> Self {
        Self::with(TreeTypes::of(resolved, &ctx.env))
    }

    fn typecheck1<R: Rt>(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
        resolved: &FnType,
    ) -> Result<()> {
        self.types = TreeTypes::of(Some(resolved), &ctx.env);
        Ok(())
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let h = O::handle(cached)?;
        let name = cached.get::<Option<ArcStr>>(O::TREE_NAME)?;
        Some((h, name, self.types.clone()))
    }

    fn eval((h, name, types): Self::Args) -> impl Future<Output = Value> + Send {
        O::open(h, name, types)
    }
}

#[derive(Debug)]
pub(crate) struct FromDb;

impl TreeOpener for FromDb {
    const NAME: &str = crate::sig::db_tree::NAME;
    const TREE_NAME: usize = crate::sig::db_tree::index::name;
    type Handle = Db;

    fn handle(cached: &CachedVals) -> Option<Db> {
        cached.get::<DbValue>(crate::sig::db_tree::index::db).map(|db| db.inner)
    }

    fn open(
        db: Db,
        name: Option<ArcStr>,
        types: TreeTypes,
    ) -> impl Future<Output = Value> {
        async move {
            blocking(move || {
                types.concrete()?;
                let key = meta_key(name.as_ref())?;
                let tree = {
                    let _creating = db.creating.lock();
                    db.open_tree(META_TREE)?.check_or_store(key, &types)?;
                    match name {
                        None => (*db.db).clone(),
                        Some(n) => db.open_tree(n.as_bytes())?,
                    }
                };
                // CR claude for claude: [risk/low] wrap_tree registers the tree's Watches
                // (db.watches) after `creating` is released. A db::drop_tree of the name
                // can land in between: it drops the sled tree and finds no watches of this
                // handle to end. This handle then puts a fresh, never-ended Watches under
                // the name. Its subscriptions never hear "the tree was dropped". The next
                // db::tree of the name (a new tree, maybe of other types, since the drop
                // removed the meta) shares that Watches, so its writes reach subscriptions
                // on the dead handle. Build the TreeInner inside the creating block. Found
                // by reading; not run. (db2-06)
                Ok(wrap_tree(db, tree, types.key))
            })
            .await
            .unwrap_or_else(DbError::into_error)
        }
    }
}

pub(crate) type DbTree = CachedArgsAsync<OpenTreeEv<FromDb>>;

#[cfg(test)]
pub(crate) mod test {
    use super::*;
    use std::{
        sync::mpsc,
        thread::{self, ThreadId},
        time::Duration,
    };

    static ENCODED_ON: Mutex<Option<ThreadId>> = Mutex::new(None);

    fn probe_key_arg(tree: &Tree, args: [Value; 1]) -> Result<GPooled<Vec<u8>>> {
        *ENCODED_ON.lock() = Some(thread::current().id());
        key_arg(tree, args)
    }

    #[tokio::test]
    async fn tree_encoding_runs_on_a_blocking_thread() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let db = open_db(dir.path().to_str().unwrap().into()).await?;
        let tree = tree_inner(db.clone(), db.open_tree("t")?, Some(Typ::String));
        let get = encoded(tree, [Value::from("key")], probe_key_arg, |tree, key| {
            opt_value(tree.tree.get(&*key)?)
        });
        assert!(ENCODED_ON.lock().is_none(), "a call not yet run must not encode");
        assert_eq!(get.await.unwrap(), None);
        assert_ne!(*ENCODED_ON.lock(), Some(thread::current().id()));
        assert!(ENCODED_ON.lock().is_some());
        Ok(())
    }

    #[tokio::test]
    async fn trees_keep_the_database_registered() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let path = dir.path().to_str().unwrap();
        let db = open_db(path.into()).await?;
        let weak = Arc::downgrade(&db);
        let tree = wrap_tree(db.clone(), db.open_tree("t")?, Some(Typ::String));
        drop(db);
        let owner = weak.upgrade().expect("tree must retain the registered database");
        assert!(Arc::ptr_eq(&owner, &open_db(path.into()).await?));
        drop(tree);
        Ok(())
    }

    fn exported(name: &[u8], entries: &[(&[u8], &[u8])]) -> ExportTree {
        ExportTree {
            typ: b"tree".to_vec(),
            name: name.to_vec(),
            entries: entries.iter().map(|(k, v)| vec![k.to_vec(), v.to_vec()]).collect(),
        }
    }

    async fn import_result(
        db: Db,
        trees: Vec<ExportTree>,
    ) -> result::Result<(), DbError> {
        let file = tempfile::NamedTempFile::new().unwrap();
        let mut buf: LPooled<Vec<u8>> = LPooled::take();
        ExportData { trees }.encode(&mut *buf).unwrap();
        std::fs::write(file.path(), &*buf).unwrap();
        db_import(DbValue { inner: db }, file.path().to_str().unwrap().into()).await
    }

    fn assert_import_error(res: result::Result<(), DbError>) {
        let Err(DbError::DbError(msg)) = res else {
            panic!("expected DbError, got {res:?}")
        };
        assert!(!msg.contains("panicked"), "import panicked: {msg}");
    }

    #[tokio::test]
    async fn import_accepts_empty_archives() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let db = open_db(dir.path().to_str().unwrap().into()).await?;
        let checksum = db.checksum()?;
        assert_eq!(import_result(db.clone(), vec![]).await, Ok(()));
        assert_eq!(db.checksum()?, checksum);
        Ok(())
    }

    #[tokio::test]
    async fn malformed_import_leaves_database_unchanged() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let db = open_db(dir.path().to_str().unwrap().into()).await?;
        let checksum = db.checksum()?;
        for invalid in [
            ExportTree {
                typ: b"unknown".to_vec(),
                name: b"bad".to_vec(),
                entries: vec![],
            },
            ExportTree {
                typ: b"tree".to_vec(),
                name: b"bad".to_vec(),
                entries: vec![vec![b"key".to_vec()]],
            },
            exported(b"bad", &[(b"same", b"1"), (b"same", b"2")]),
            exported(b"new", &[(b"other", b"value")]),
        ] {
            assert_import_error(
                import_result(
                    db.clone(),
                    vec![exported(b"new", &[(b"k", b"v")]), invalid],
                )
                .await,
            );
            assert_eq!(db.checksum()?, checksum);
            assert!(!db.tree_names().iter().any(|n| &**n == b"new"));
        }
        Ok(())
    }

    #[tokio::test]
    async fn colliding_import_leaves_database_unchanged() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let db = open_db(dir.path().to_str().unwrap().into()).await?;
        db.open_tree(META_TREE)?.insert(b"existing", b"2\0string\0i64")?;
        let checksum = db.checksum()?;
        assert_import_error(
            import_result(
                db.clone(),
                vec![
                    exported(b"new", &[(b"k", b"v")]),
                    exported(META_TREE, &[(b"existing", b"2\0string\0i64")]),
                ],
            )
            .await,
        );
        assert_eq!(db.checksum()?, checksum);
        assert!(!db.tree_names().iter().any(|n| &**n == b"new"));
        Ok(())
    }

    #[test]
    fn reopening_waits_for_deferred_close() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let path = ArcStr::from(dir.path().to_str().unwrap());
        let runtime = || {
            tokio::runtime::Builder::new_current_thread()
                .max_blocking_threads(1)
                .enable_time()
                .build()
        };
        let reaper = runtime()?;
        let opener = runtime()?;
        let db = opener.block_on(open_db(path.clone()))?;
        let (started_tx, started) = mpsc::channel();
        let (release, released) = mpsc::channel();
        reaper.spawn_blocking(move || {
            started_tx.send(()).unwrap();
            released.recv().unwrap();
        });
        started.recv_timeout(Duration::from_secs(5))?;
        {
            let _enter = reaper.enter();
            drop(db);
        }
        let pending = try_open_db(&path);
        opener.block_on(async move {
            let mut reopened = pin!(open_db(path));
            let waiting =
                tokio::time::timeout(Duration::from_millis(30), &mut reopened).await;
            let release_copy = release.clone();
            let progress = tokio::time::timeout(
                Duration::from_secs(1),
                tokio::task::spawn_blocking(move || release_copy.send(())),
            )
            .await;
            let _ = release.send(());
            assert!(waiting.is_err(), "reopen must wait for the old database to close");
            assert!(
                progress.is_ok(),
                "waiting for close must not occupy a blocking worker"
            );
            assert!(pending?.is_none());
            let db = tokio::time::timeout(Duration::from_secs(5), reopened).await??;
            drop(db);
            Ok::<_, anyhow::Error>(())
        })?;
        Ok(())
    }
}
