use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use enumflags2::BitFlags;
use graphix_compiler::{
    CompileCtx, ExecCtx, Node, Scope,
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
            tree.apply_batch(batch)?;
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
const META_VERSION: &str = "5";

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

    fn image_decode(_ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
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

/// A key or value type as its tree's meta stores it: every typedef expanded
/// and bisimilar cycles collapsed to their minimal regular tree, with closed
/// cycles printed as structural depth back-references (`#0`, `#1`, ...) from
/// one unrolling so two programs agree on the text exactly when they agree on
/// the type.
fn stored_type(t: &Type, env: &Env) -> ArcStr {
    use compact_str::CompactString;
    use graphix_compiler::typ::AbstractId;
    use netidx_core::pack::encode_varint;
    use smallvec::SmallVec;
    use std::fmt::Write;

    const MAX_NODES: usize = 16_384;

    enum RNode {
        Bottom,
        Leaf(ArcStr),
        Prim(BitFlags<Typ>),
        Array(usize),
        List(usize),
        Error(usize),
        ByRef(&'static str, usize),
        Map(usize, usize),
        Tuple(SmallVec<[usize; 4]>),
        Struct(SmallVec<[(ArcStr, usize); 4]>),
        Variant(ArcStr, SmallVec<[usize; 4]>),
        Abstract(AbstractId, SmallVec<[usize; 2]>),
        Union(SmallVec<[usize; 4]>),
        Forward(Option<usize>),
    }

    #[derive(Default)]
    struct Graph {
        nodes: Vec<RNode>,
        refs: AHashMap<
            (graphix_compiler::typ::TypeDefId, graphix_compiler::typ::DefSlice),
            usize,
        >,
    }

    impl Graph {
        fn push(&mut self, n: RNode) -> usize {
            self.nodes.push(n);
            self.nodes.len() - 1
        }

        fn leaf_node(t: &Type) -> RNode {
            RNode::Leaf(ArcStr::from(format_compact!("{t}").as_str()))
        }

        // XCR gemini for gemini: [bug/high] `stored_type::Graph::node` and
        // `stored_type::render` recurse on arbitrarily deep types without
        // `graphix_types::stack::ensure_sufficient`. Furthermore, `Graph::node` checks
        // `self.nodes.len() >= MAX_NODES` on entry while every container arm (`Array`,
        // `List`, `Tuple`, `Struct`, `Variant`, `Map`, `Set`, `Error`, `ByRef`,
        // `Abstract`, `TVar`) recurses on its children before calling `self.push`, so
        // `self.nodes.len()` stays zero all the way down a deep composite type and the
        // process aborts with a stack overflow during `typecheck1` (`--expand` or run)
        // before `MAX_NODES` can fire. Wrap `Graph::node` in `ensure_sufficient`,
        // count/reserve nodes before descending so `MAX_NODES` actually bounds depth,
        // and guard or make `stored_type::render` iterative like `typ::regular`. probe:
        // design/review-2026-12-12/repro/x-stack-db-stored-type-deep.sh (x-stack-06)
        // 2026-12-13 gemini: Made stored_type::Graph::node iterative with upfront
        // MAX_NODES slot reservation, replaced O(N^2) Moore refinement with O((V+E) log
        // V) two-phase dirty-parent Hopcroft partition refinement, and made
        // stored_type::render iterative with O(1) path cycle lookup. Pins:
        // graphix-package-db
        // tree::test::{stored_type_deep_40k_array_does_not_overflow_or_hang,stored_type_cyclic_and_deep_union_equivalence},
        // graphix-tests
        // lang::cr_w2e::db_deep_nested_array_compiles_without_stack_overflow.
        fn node(&mut self, root: &Type, env: &Env) -> usize {
            let root_slot = self.push(RNode::Forward(None));
            let mut work: LPooled<Vec<(usize, Type)>> = LPooled::take();
            work.push((root_slot, root.clone()));
            while let Some((slot, typ)) = work.pop() {
                if self.nodes.len() >= MAX_NODES {
                    self.nodes[slot] = Self::leaf_node(&typ);
                    continue;
                }
                match &typ {
                    Type::Bottom => self.nodes[slot] = RNode::Bottom,
                    Type::Primitive(p) => self.nodes[slot] = RNode::Prim(*p),
                    Type::TVar(tv) => match tv.binding() {
                        Some(b) => work.push((slot, b)),
                        None => self.nodes[slot] = Self::leaf_node(&typ),
                    },
                    Type::Ref(tr) => {
                        if let Some(def) = tr.resolve_in(env)
                            && let Ok(body) = typ.lookup_ref(env)
                        {
                            let key = (
                                def.def_key(),
                                graphix_compiler::typ::DefSlice::resolve(&tr.params, env),
                            );
                            if let Some(&id) = self.refs.get(&key) {
                                self.nodes[slot] = RNode::Forward(Some(id));
                                continue;
                            }
                            self.refs.insert(key, slot);
                            let body_slot = self.push(RNode::Forward(None));
                            self.nodes[slot] = RNode::Forward(Some(body_slot));
                            work.push((body_slot, body));
                        } else {
                            self.nodes[slot] = Self::leaf_node(&typ);
                        }
                    }
                    Type::Set(ts) => {
                        if self.nodes.len().saturating_add(ts.len()) > MAX_NODES {
                            self.nodes[slot] = Self::leaf_node(&typ);
                            continue;
                        }
                        let mut ks: SmallVec<[usize; 4]> =
                            SmallVec::with_capacity(ts.len());
                        for _ in ts.iter() {
                            ks.push(self.push(RNode::Forward(None)));
                        }
                        for (&k, m) in ks.iter().zip(ts.iter()).rev() {
                            work.push((k, m.clone()));
                        }
                        self.nodes[slot] = RNode::Union(ks);
                    }
                    Type::Error(inner) => {
                        let k = self.push(RNode::Forward(None));
                        self.nodes[slot] = RNode::Error(k);
                        work.push((k, (**inner).clone()));
                    }
                    Type::Array(inner) => {
                        let k = self.push(RNode::Forward(None));
                        self.nodes[slot] = RNode::Array(k);
                        work.push((k, (**inner).clone()));
                    }
                    Type::List(inner) => {
                        let k = self.push(RNode::Forward(None));
                        self.nodes[slot] = RNode::List(k);
                        work.push((k, (**inner).clone()));
                    }
                    Type::ByRef(m, inner) => {
                        let k = self.push(RNode::Forward(None));
                        self.nodes[slot] = RNode::ByRef(m.prefix(), k);
                        work.push((k, (**inner).clone()));
                    }
                    Type::Map(m) => {
                        if self.nodes.len().saturating_add(2) > MAX_NODES {
                            self.nodes[slot] = Self::leaf_node(&typ);
                            continue;
                        }
                        let k = self.push(RNode::Forward(None));
                        let v = self.push(RNode::Forward(None));
                        self.nodes[slot] = RNode::Map(k, v);
                        work.push((v, m.value.clone()));
                        work.push((k, m.key.clone()));
                    }
                    Type::Tuple(ts) => {
                        if self.nodes.len().saturating_add(ts.len()) > MAX_NODES {
                            self.nodes[slot] = Self::leaf_node(&typ);
                            continue;
                        }
                        let mut ks: SmallVec<[usize; 4]> =
                            SmallVec::with_capacity(ts.len());
                        for _ in ts.iter() {
                            ks.push(self.push(RNode::Forward(None)));
                        }
                        for (&k, t) in ks.iter().zip(ts.iter()).rev() {
                            work.push((k, t.clone()));
                        }
                        self.nodes[slot] = RNode::Tuple(ks);
                    }
                    Type::Struct(fs) => {
                        if self.nodes.len().saturating_add(fs.len()) > MAX_NODES {
                            self.nodes[slot] = Self::leaf_node(&typ);
                            continue;
                        }
                        let mut sorted: SmallVec<[(&ArcStr, &Type); 8]> =
                            fs.iter().map(|(n, t, _)| (n, t)).collect();
                        sorted.sort_by(|(a, _), (b, _)| a.cmp(b));
                        let mut fields: SmallVec<[(ArcStr, usize); 4]> =
                            SmallVec::with_capacity(sorted.len());
                        for &(n, _) in sorted.iter() {
                            fields.push((n.clone(), self.push(RNode::Forward(None))));
                        }
                        for ((_, k), (_, t)) in fields.iter().zip(sorted.iter()).rev() {
                            work.push((*k, (*t).clone()));
                        }
                        self.nodes[slot] = RNode::Struct(fields);
                    }
                    Type::Variant(tag, ts, _) => {
                        if self.nodes.len().saturating_add(ts.len()) > MAX_NODES {
                            self.nodes[slot] = Self::leaf_node(&typ);
                            continue;
                        }
                        let mut ks: SmallVec<[usize; 4]> =
                            SmallVec::with_capacity(ts.len());
                        for _ in ts.iter() {
                            ks.push(self.push(RNode::Forward(None)));
                        }
                        for (&k, t) in ks.iter().zip(ts.iter()).rev() {
                            work.push((k, t.clone()));
                        }
                        self.nodes[slot] = RNode::Variant(tag.clone(), ks);
                    }
                    Type::Abstract { id, params } => {
                        if self.nodes.len().saturating_add(params.len()) > MAX_NODES {
                            self.nodes[slot] = Self::leaf_node(&typ);
                            continue;
                        }
                        let mut ks: SmallVec<[usize; 2]> =
                            SmallVec::with_capacity(params.len());
                        for _ in params.iter() {
                            ks.push(self.push(RNode::Forward(None)));
                        }
                        for (&k, t) in ks.iter().zip(params.iter()).rev() {
                            work.push((k, t.clone()));
                        }
                        self.nodes[slot] = RNode::Abstract(*id, ks);
                    }
                    other => self.nodes[slot] = Self::leaf_node(other),
                }
            }
            root_slot
        }

        fn target(&self, mut n: usize) -> usize {
            for _ in 0..self.nodes.len() {
                match self.nodes[n] {
                    RNode::Forward(Some(next)) if next != n => n = next,
                    _ => break,
                }
            }
            n
        }

        /// Flatten every `RNode::Union` transitively through `Forward` and
        /// nested `Union` nodes, merging reachable `Prim` flags and dropping
        /// `Bottom`.
        fn flatten_unions(&mut self) {
            let orig_n = self.nodes.len();
            let mut visited: LPooled<Vec<bool>> = LPooled::take();
            let mut stack: LPooled<Vec<usize>> = LPooled::take();
            for i in 0..orig_n {
                if !matches!(self.nodes[i], RNode::Union(_)) {
                    continue;
                }
                visited.clear();
                visited.resize(self.nodes.len(), false);
                stack.clear();
                visited[i] = true;
                stack.push(i);
                let mut prims = BitFlags::empty();
                let mut members: SmallVec<[usize; 4]> = SmallVec::new();
                while let Some(u) = stack.pop() {
                    let t = self.target(u);
                    match &self.nodes[t] {
                        RNode::Union(ks) => {
                            for &k in ks.iter() {
                                let kt = self.target(k);
                                if kt >= visited.len() {
                                    visited.resize(kt + 1, false);
                                }
                                if !visited[kt] {
                                    visited[kt] = true;
                                    stack.push(kt);
                                }
                            }
                        }
                        RNode::Prim(p) => prims |= *p,
                        RNode::Bottom | RNode::Forward(_) => (),
                        _ => members.push(t),
                    }
                }
                self.nodes[i] = match (prims.is_empty(), members.len()) {
                    (true, 0) => RNode::Bottom,
                    (false, 0) => RNode::Prim(prims),
                    (true, 1) if members[0] != i => RNode::Forward(Some(members[0])),
                    (true, 1) => RNode::Bottom,
                    (false, _) => {
                        let p = self.push(RNode::Prim(prims));
                        members.push(p);
                        RNode::Union(members)
                    }
                    (true, _) => RNode::Union(members),
                };
            }
        }

        fn sig(&self, i: usize, rank: &[usize]) -> Sig {
            let mut label: LPooled<Vec<u8>> = LPooled::take();
            let mut kids: SmallVec<[usize; 4]> = SmallVec::new();
            let mut union = false;
            match &self.nodes[i] {
                RNode::Bottom => label.push(b'_'),
                RNode::Leaf(s) => {
                    label.push(b'f');
                    label.extend_from_slice(s.as_bytes());
                }
                RNode::Prim(p) => {
                    label.push(b'p');
                    label.extend_from_slice(&p.bits().to_le_bytes());
                }
                RNode::Array(k) => {
                    label.push(b'A');
                    kids.push(rank[self.target(*k)]);
                }
                RNode::List(k) => {
                    label.push(b'L');
                    kids.push(rank[self.target(*k)]);
                }
                RNode::Error(k) => {
                    label.push(b'e');
                    kids.push(rank[self.target(*k)]);
                }
                RNode::ByRef(p, k) => {
                    label.push(b'&');
                    label.extend_from_slice(p.as_bytes());
                    kids.push(rank[self.target(*k)]);
                }
                RNode::Map(k, v) => {
                    label.push(b'm');
                    kids.push(rank[self.target(*k)]);
                    kids.push(rank[self.target(*v)]);
                }
                RNode::Tuple(ks) => {
                    label.push(b't');
                    kids.extend(ks.iter().map(|k| rank[self.target(*k)]));
                }
                RNode::Struct(fs) => {
                    label.push(b's');
                    for (name, k) in fs.iter() {
                        encode_varint(name.len() as u64, &mut *label);
                        label.extend_from_slice(name.as_bytes());
                        kids.push(rank[self.target(*k)]);
                    }
                }
                RNode::Variant(tag, ks) => {
                    label.push(b'V');
                    label.extend_from_slice(tag.as_bytes());
                    kids.extend(ks.iter().map(|k| rank[self.target(*k)]));
                }
                RNode::Abstract(id, ks) => {
                    label.push(b'b');
                    label.extend_from_slice(&id.inner().to_le_bytes());
                    kids.extend(ks.iter().map(|k| rank[self.target(*k)]));
                }
                RNode::Union(ks) => {
                    union = true;
                    kids.extend(ks.iter().map(|k| rank[self.target(*k)]));
                    kids.sort_unstable();
                    kids.dedup();
                }
                RNode::Forward(_) => (),
            }
            Sig { label, union, kids }
        }
    }

    #[derive(PartialEq, Eq, PartialOrd, Ord)]
    struct Sig {
        label: LPooled<Vec<u8>>,
        union: bool,
        kids: SmallVec<[usize; 4]>,
    }

    fn for_each_child(node: &RNode, mut f: impl FnMut(usize)) {
        match node {
            RNode::Array(k) | RNode::List(k) | RNode::Error(k) | RNode::ByRef(_, k) => {
                f(*k)
            }
            RNode::Map(k, v) => {
                f(*k);
                f(*v);
            }
            RNode::Tuple(ks) | RNode::Variant(_, ks) | RNode::Union(ks) => {
                for &k in ks.iter() {
                    f(k);
                }
            }
            RNode::Abstract(_, ks) => {
                for &k in ks.iter() {
                    f(k);
                }
            }
            RNode::Struct(fs) => {
                for (_, k) in fs.iter() {
                    f(*k);
                }
            }
            RNode::Bottom | RNode::Leaf(_) | RNode::Prim(_) | RNode::Forward(_) => (),
        }
    }

    fn refine_partition(g: &Graph, live: &[usize], rank: &mut Vec<usize>) -> usize {
        let n = g.nodes.len();
        rank.clear();
        rank.resize(n, 0);
        if live.is_empty() {
            return 0;
        }
        let mut parents: LPooled<Vec<SmallVec<[usize; 2]>>> = LPooled::take();
        parents.resize_with(n, SmallVec::new);
        for &i in live.iter() {
            for_each_child(&g.nodes[i], |c| {
                let ct = g.target(c);
                if parents[ct].last() != Some(&i) {
                    parents[ct].push(i);
                }
            });
        }
        // Round 0: split live nodes by 0-step signatures (all ranks are 0).
        let mut init_sigs: LPooled<Vec<(usize, Sig)>> =
            live.iter().map(|&i| (i, g.sig(i, rank))).collect();
        init_sigs.sort_by(|a, b| a.1.cmp(&b.1).then_with(|| a.0.cmp(&b.0)));
        let mut class_members: LPooled<Vec<LPooled<Vec<usize>>>> = LPooled::take();
        let mut idx = 0;
        while idx < init_sigs.len() {
            let start = idx;
            idx += 1;
            while idx < init_sigs.len() && init_sigs[idx].1 == init_sigs[start].1 {
                idx += 1;
            }
            class_members.push(init_sigs[start..idx].iter().map(|(u, _)| *u).collect());
        }
        drop(init_sigs);
        // Keep the largest initial class at rank 0 so only smaller classes seed `dirty`.
        if let Some((largest, _)) =
            class_members.iter().enumerate().max_by_key(|(_, m)| m.len())
            && largest != 0
        {
            class_members.swap(0, largest);
        }
        let mut pos_in_class: LPooled<Vec<usize>> = LPooled::take();
        pos_in_class.resize(n, 0);
        for (c, members) in class_members.iter().enumerate() {
            for (pos, &u) in members.iter().enumerate() {
                rank[u] = c;
                pos_in_class[u] = pos;
            }
        }
        let mut dirty: LPooled<Vec<usize>> = LPooled::take();
        let mut in_dirty: LPooled<Vec<bool>> = LPooled::take();
        in_dirty.resize(n, false);
        for members in class_members.iter().skip(1) {
            for &u in members.iter() {
                for &p in parents[u].iter() {
                    if !in_dirty[p] {
                        in_dirty[p] = true;
                        dirty.push(p);
                    }
                }
            }
        }
        let mut is_dirty_now: LPooled<Vec<bool>> = LPooled::take();
        is_dirty_now.resize(n, false);
        let mut by_class: LPooled<Vec<(usize, usize)>> = LPooled::take();
        let mut next_dirty: LPooled<Vec<usize>> = LPooled::take();
        let mut pending_splits: LPooled<Vec<(usize, LPooled<Vec<usize>>)>> =
            LPooled::take();
        let mut sigs: LPooled<Vec<(usize, Sig)>> = LPooled::take();
        while !dirty.is_empty() {
            by_class.clear();
            for &u in dirty.iter() {
                in_dirty[u] = false;
                is_dirty_now[u] = true;
                by_class.push((rank[u], u));
            }
            dirty.clear();
            by_class.sort_unstable();
            pending_splits.clear();
            let mut bi = 0;
            while bi < by_class.len() {
                let c = by_class[bi].0;
                let start = bi;
                while bi < by_class.len() && by_class[bi].0 == c {
                    bi += 1;
                }
                let class_len = class_members[c].len();
                if class_len <= 1 {
                    continue;
                }
                let dirty_slice = &by_class[start..bi];
                sigs.clear();
                if dirty_slice.len() < class_len {
                    let rep = *class_members[c]
                        .iter()
                        .find(|&&u| !is_dirty_now[u])
                        .expect("at least one clean node in class");
                    let rep_sig = g.sig(rep, rank);
                    for &(_, u) in dirty_slice.iter() {
                        let s = g.sig(u, rank);
                        if s != rep_sig {
                            sigs.push((u, s));
                        }
                    }
                    if sigs.is_empty() {
                        continue;
                    }
                    sigs.sort_by(|a, b| a.1.cmp(&b.1).then_with(|| a.0.cmp(&b.0)));
                    let mut groups: SmallVec<[LPooled<Vec<usize>>; 4]> = SmallVec::new();
                    let mut si = 0;
                    while si < sigs.len() {
                        let gs = si;
                        si += 1;
                        while si < sigs.len() && sigs[si].1 == sigs[gs].1 {
                            si += 1;
                        }
                        groups.push(sigs[gs..si].iter().map(|(u, _)| *u).collect());
                    }
                    let remaining_len = class_len - sigs.len();
                    let best_split = groups
                        .iter()
                        .enumerate()
                        .max_by_key(|(_, grp)| grp.len())
                        .map(|(gi, grp)| (gi, grp.len()));
                    if let Some((keep_gi, keep_len)) = best_split
                        && keep_len > remaining_len
                    {
                        // Hopcroft smaller-half rule: keep the largest split subgroup in
                        // class `c` and move the smaller remainder out.
                        let mut moved_mask: LPooled<Vec<usize>> =
                            sigs.iter().map(|(u, _)| *u).collect();
                        moved_mask.sort_unstable();
                        let rem: LPooled<Vec<usize>> = class_members[c]
                            .iter()
                            .copied()
                            .filter(|u| moved_mask.binary_search(u).is_err())
                            .collect();
                        pending_splits.push((c, rem));
                        for (gi, grp) in groups.into_iter().enumerate() {
                            if gi != keep_gi {
                                pending_splits.push((c, grp));
                            }
                        }
                    } else {
                        for grp in groups {
                            pending_splits.push((c, grp));
                        }
                    }
                } else {
                    for &(_, u) in dirty_slice.iter() {
                        sigs.push((u, g.sig(u, rank)));
                    }
                    sigs.sort_by(|a, b| a.1.cmp(&b.1).then_with(|| a.0.cmp(&b.0)));
                    let mut groups: SmallVec<[LPooled<Vec<usize>>; 4]> = SmallVec::new();
                    let mut si = 0;
                    while si < sigs.len() {
                        let gs = si;
                        si += 1;
                        while si < sigs.len() && sigs[si].1 == sigs[gs].1 {
                            si += 1;
                        }
                        groups.push(sigs[gs..si].iter().map(|(u, _)| *u).collect());
                    }
                    if groups.len() <= 1 {
                        continue;
                    }
                    let keep_gi = groups
                        .iter()
                        .enumerate()
                        .max_by_key(|(_, grp)| grp.len())
                        .map(|(gi, _)| gi)
                        .unwrap();
                    for (gi, grp) in groups.into_iter().enumerate() {
                        if gi != keep_gi {
                            pending_splits.push((c, grp));
                        }
                    }
                }
            }
            for &(_, u) in by_class.iter() {
                is_dirty_now[u] = false;
            }
            next_dirty.clear();
            for (old_c, grp) in pending_splits.drain(..) {
                let new_c = class_members.len();
                for (new_pos, &u) in grp.iter().enumerate() {
                    let old_pos = pos_in_class[u];
                    let old_vec = &mut class_members[old_c];
                    old_vec.swap_remove(old_pos);
                    if old_pos < old_vec.len() {
                        let swapped = old_vec[old_pos];
                        pos_in_class[swapped] = old_pos;
                    }
                    rank[u] = new_c;
                    pos_in_class[u] = new_pos;
                    for &p in parents[u].iter() {
                        if !in_dirty[p] {
                            in_dirty[p] = true;
                            next_dirty.push(p);
                        }
                    }
                }
                class_members.push(grp);
            }
            std::mem::swap(&mut dirty, &mut next_dirty);
        }
        class_members.len()
    }

    enum RenderStep {
        Enter(usize),
        Str(&'static str),
        Owned(ArcStr),
        Exit,
        UnionNext {
            members: SmallVec<[usize; 4]>,
            next: usize,
            parts: LPooled<Vec<CompactString>>,
            parent_out: LPooled<String>,
            active: bool,
        },
    }

    fn render(
        root_class: usize,
        classes: usize,
        rep: &[usize],
        rank: &[usize],
        g: &Graph,
    ) -> ArcStr {
        let child = |n: usize| rank[g.target(n)];
        let mut out: LPooled<String> = LPooled::take();
        let mut path: LPooled<Vec<usize>> = LPooled::take();
        let mut path_pos: LPooled<Vec<usize>> = LPooled::take();
        path_pos.resize(classes, usize::MAX);
        let mut work: LPooled<Vec<RenderStep>> = LPooled::take();
        work.push(RenderStep::Enter(root_class));
        'render: while let Some(step) = work.pop() {
            match step {
                RenderStep::Str(s) => out.push_str(s),
                RenderStep::Owned(s) => out.push_str(&s),
                RenderStep::Exit => {
                    let c = path.pop().expect("balanced render path");
                    path_pos[c] = usize::MAX;
                }
                RenderStep::UnionNext {
                    members,
                    mut next,
                    mut parts,
                    parent_out,
                    active,
                } => {
                    if active {
                        parts.push(CompactString::from(out.as_str()));
                        out.clear();
                    }
                    while next < members.len() {
                        let m = members[next];
                        next += 1;
                        match &g.nodes[rep[m]] {
                            RNode::Prim(p) => {
                                for prim in p.iter() {
                                    parts.push(CompactString::from(prim.name()));
                                }
                            }
                            _ => {
                                work.push(RenderStep::UnionNext {
                                    members,
                                    next,
                                    parts,
                                    parent_out,
                                    active: true,
                                });
                                work.push(RenderStep::Enter(m));
                                continue 'render;
                            }
                        }
                    }
                    out = parent_out;
                    parts.sort();
                    parts.dedup();
                    out.push('[');
                    for (i, part) in parts.iter().enumerate() {
                        if i > 0 {
                            out.push_str(", ");
                        }
                        out.push_str(part);
                    }
                    out.push(']');
                }
                RenderStep::Enter(class) => {
                    let pos = path_pos[class];
                    if pos != usize::MAX {
                        let depth = path.len() - 1 - pos;
                        let _ = write!(out, "#{depth}");
                        continue;
                    }
                    path_pos[class] = path.len();
                    path.push(class);
                    match &g.nodes[rep[class]] {
                        RNode::Bottom => {
                            out.push('_');
                            path.pop();
                            path_pos[class] = usize::MAX;
                        }
                        RNode::Leaf(s) => {
                            out.push_str(s);
                            path.pop();
                            path_pos[class] = usize::MAX;
                        }
                        RNode::Prim(p) => {
                            let _ = write!(out, "{}", Type::Primitive(*p));
                            path.pop();
                            path_pos[class] = usize::MAX;
                        }
                        RNode::Array(k) => {
                            out.push_str("Array<");
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::Str(">"));
                            work.push(RenderStep::Enter(child(*k)));
                        }
                        RNode::List(k) => {
                            out.push_str("List<");
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::Str(">"));
                            work.push(RenderStep::Enter(child(*k)));
                        }
                        RNode::Error(k) => {
                            out.push_str("Error<");
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::Str(">"));
                            work.push(RenderStep::Enter(child(*k)));
                        }
                        RNode::ByRef(p, k) => {
                            out.push_str(p);
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::Enter(child(*k)));
                        }
                        RNode::Map(k, v) => {
                            out.push_str("Map<");
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::Str(">"));
                            work.push(RenderStep::Enter(child(*v)));
                            work.push(RenderStep::Str(", "));
                            work.push(RenderStep::Enter(child(*k)));
                        }
                        RNode::Tuple(ks) => {
                            out.push('(');
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::Str(")"));
                            for (i, k) in ks.iter().enumerate().rev() {
                                work.push(RenderStep::Enter(child(*k)));
                                if i > 0 {
                                    work.push(RenderStep::Str(", "));
                                }
                            }
                        }
                        RNode::Struct(fs) => {
                            out.push_str("{ ");
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::Str(" }"));
                            for (i, (name, k)) in fs.iter().enumerate().rev() {
                                work.push(RenderStep::Enter(child(*k)));
                                work.push(RenderStep::Str(": "));
                                work.push(RenderStep::Owned(name.clone()));
                                if i > 0 {
                                    work.push(RenderStep::Str(", "));
                                }
                            }
                        }
                        RNode::Variant(tag, ks) => {
                            out.push('`');
                            out.push_str(tag);
                            if ks.is_empty() {
                                path.pop();
                                path_pos[class] = usize::MAX;
                            } else {
                                out.push('(');
                                work.push(RenderStep::Exit);
                                work.push(RenderStep::Str(")"));
                                for (i, k) in ks.iter().enumerate().rev() {
                                    work.push(RenderStep::Enter(child(*k)));
                                    if i > 0 {
                                        work.push(RenderStep::Str(", "));
                                    }
                                }
                            }
                        }
                        RNode::Abstract(id, ks) => {
                            match id.name() {
                                Some(name) => out.push_str(&name),
                                None if ks.is_empty() => out.push_str("abstract"),
                                None => {
                                    let _ = write!(out, "<abstract#{}>", id.inner());
                                }
                            }
                            if ks.is_empty() {
                                path.pop();
                                path_pos[class] = usize::MAX;
                            } else {
                                out.push('<');
                                work.push(RenderStep::Exit);
                                work.push(RenderStep::Str(">"));
                                for (i, k) in ks.iter().enumerate().rev() {
                                    work.push(RenderStep::Enter(child(*k)));
                                    if i > 0 {
                                        work.push(RenderStep::Str(", "));
                                    }
                                }
                            }
                        }
                        RNode::Union(ks) => {
                            let mut members: SmallVec<[usize; 4]> =
                                ks.iter().map(|k| child(*k)).collect();
                            members.sort_unstable();
                            members.dedup();
                            let parent_out = std::mem::replace(&mut out, LPooled::take());
                            work.push(RenderStep::Exit);
                            work.push(RenderStep::UnionNext {
                                members,
                                next: 0,
                                parts: LPooled::take(),
                                parent_out,
                                active: false,
                            });
                        }
                        RNode::Forward(_) => {
                            unreachable!("forward node in quotient graph")
                        }
                    }
                }
            }
        }
        ArcStr::from(out.as_str())
    }

    let resolved = t.resolve_tvars();
    let mut g = Graph::default();
    let root = g.node(&resolved, env);
    g.flatten_unions();
    let n = g.nodes.len();
    let mut live: LPooled<Vec<usize>> = LPooled::take();
    let mut rank: LPooled<Vec<usize>> = LPooled::take();
    let mut classes;
    loop {
        live.clear();
        live.extend((0..n).filter(|i| !matches!(g.nodes[*i], RNode::Forward(_))));
        classes = refine_partition(&g, &live, &mut rank);
        let mut collapsed = false;
        for &i in live.iter() {
            let single = match &g.nodes[i] {
                RNode::Union(ks) if !ks.is_empty() => {
                    let first = g.target(ks[0]);
                    let r = rank[first];
                    (first != i && ks[1..].iter().all(|k| rank[g.target(*k)] == r))
                        .then_some(first)
                }
                _ => None,
            };
            if let Some(target) = single {
                g.nodes[i] = RNode::Forward(Some(target));
                collapsed = true;
            }
        }
        if !collapsed {
            break;
        }
    }
    let mut rep: LPooled<Vec<usize>> = LPooled::take();
    rep.resize(classes, usize::MAX);
    for &i in live.iter() {
        let r = rank[i];
        if rep[r] == usize::MAX {
            rep[r] = i;
        }
    }
    render(rank[g.target(root)], classes, &rep, &rank, &g)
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

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        Ok(Self::with(TreeTypes::image_decode(ctx, buf)?))
    }
}

impl<O: TreeOpener> EvalCachedAsync for OpenTreeEv<O> {
    type Args = (O::Handle, Option<ArcStr>, TreeTypes);

    const NAME: &str = O::NAME;
    const CANCEL_SAFE: bool = false;

    fn init(
        ctx: &mut CompileCtx,
        _typ: &FnType,
        resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self::with(TreeTypes::of(resolved, &ctx.env))
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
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
                let wrapped = {
                    let _creating = db.creating.lock();
                    db.open_tree(META_TREE)?.check_or_store(key, &types)?;
                    let tree = match name {
                        None => (*db.db).clone(),
                        Some(n) => db.open_tree(n.as_bytes())?,
                    };
                    wrap_tree(db.clone(), tree, types.key)
                };
                Ok(wrapped)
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

    #[test]
    fn parse_meta_rejects_old_version() {
        assert!(parse_meta("t", b"4\0string\0i64").is_err());
        assert_eq!(parse_meta("t", b"5\0string\0i64").unwrap(), ("string", "i64"));
    }

    #[test]
    fn stored_type_deep_40k_array_does_not_overflow_or_hang() {
        use graphix_compiler::Gc;
        let mut t = Type::Primitive(Typ::I64.into());
        for _ in 0..40_000 {
            t = Type::Array(Gc::new(t));
        }
        let env = Env::default();
        let started = std::time::Instant::now();
        let s = stored_type(&t, &env);
        assert!(s.starts_with("Array<Array<"));
        assert!(
            started.elapsed() < Duration::from_secs(5),
            "stored_type took {:?} on 40k nested Array",
            started.elapsed()
        );
    }

    #[test]
    fn stored_type_cyclic_and_deep_union_equivalence() -> Result<()> {
        use graphix_compiler::expr::{ModPath, TypeDefBody, parser::parse_type};
        let typed = |defs: &[(&str, &str)], t: &str| -> Result<(Env, Type)> {
            let root = ModPath::root();
            let mut env = Env::default();
            for (name, body) in defs {
                env.deftype(
                    &root,
                    name,
                    triomphe::Arc::from_iter([]),
                    &TypeDefBody::Alias(parse_type(body)?),
                    true,
                    None,
                    Default::default(),
                    Default::default(),
                    triomphe::Arc::new(Default::default()),
                )?;
            }
            let ty = parse_type(t)?;
            Ok((env, ty))
        };

        let (env_a, ty_a) = typed(&[("A", "[`Node(A), `Nil]")], "A")?;
        let (env_b, ty_b) = typed(&[("B", "[`Node([`Node(B), `Nil]), `Nil]")], "B")?;
        let sa = stored_type(&ty_a, &env_a);
        let sb = stored_type(&ty_b, &env_b);
        assert_eq!(sa, sb, "bisimilar recursive types must render identically");
        assert!(sa.contains('#'), "recursive type must carry cycle back-ref: {sa}");

        let (env_u, ty_u) = typed(
            &[("A", "[`Node(A), `Nil]"), ("B", "[`Node([`Node(B), `Nil]), `Nil]")],
            "[A, B]",
        )?;
        assert_eq!(stored_type(&ty_u, &env_u), sa);

        let (env_c, ty_c) =
            typed(&[], "Map<string, [{ b: i64, a: [i64, string] }, (bool, List<u8>)]>")?;
        assert_eq!(
            stored_type(&ty_c, &env_c),
            "Map<string, [(bool, List<u8>), { a: [i64, string], b: i64 }]>"
        );
        Ok(())
    }
}
