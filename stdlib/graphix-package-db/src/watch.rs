use crate::tree::Database;
use futures::channel::mpsc;
use parking_lot::{Mutex, RwLock};
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use sled::{
    IVec,
    transaction::{
        ConflictableTransactionResult, TransactionResult, Transactional,
        TransactionalTree,
    },
};
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    ptr,
    sync::{Arc, LazyLock},
};

/// A change a write made to a tree: the key and the value it holds now,
/// `None` once removed.
#[derive(Debug, Clone)]
pub(crate) struct Change {
    pub(crate) key: IVec,
    pub(crate) value: Option<IVec>,
}

/// One write, batch, or transaction commit's changes for a single watch.
pub(crate) type ChangeBatch = GPooled<Vec<Change>>;

static CHANGE_BATCH_POOL: LazyLock<Pool<Vec<Change>>> =
    LazyLock::new(|| Pool::new(128, 4096));

#[derive(Debug, Clone)]
struct Watch {
    prefix: Box<[u8]>,
    tx: mpsc::UnboundedSender<ChangeBatch>,
}

/// The watches on one tree. A write holds `order` shared while the tree
/// has no watch, else exclusive until what it changed is sent, so each
/// watch receives the tree's changes in the order they were made. The
/// list is replaced whole under its own lock, so registering or dropping
/// a watch never waits for a write.
#[derive(Debug)]
pub(crate) struct Watches {
    order: RwLock<()>,
    /// None once the tree is dropped.
    list: Mutex<Option<Arc<[Watch]>>>,
}

impl Default for Watches {
    fn default() -> Self {
        Self { order: RwLock::new(()), list: Mutex::new(Some(Arc::new([]))) }
    }
}

impl Watches {
    fn list(&self) -> Option<Arc<[Watch]>> {
        self.list.lock().clone()
    }

    fn watched(&self) -> bool {
        self.list.lock().as_ref().is_some_and(|l| !l.is_empty())
    }

    /// Send each change to a key under `prefix` to `tx`, until the
    /// registration drops; an ended list closes `tx` at once.
    pub(crate) fn add(
        self: &Arc<Self>,
        prefix: &[u8],
        tx: mpsc::UnboundedSender<ChangeBatch>,
    ) -> Registered {
        match &mut *self.list.lock() {
            Some(list) => {
                let watch = Watch { prefix: prefix.into(), tx: tx.clone() };
                *list = list.iter().cloned().chain([watch]).collect();
            }
            None => tx.close_channel(),
        }
        Registered { watches: self.clone(), tx }
    }

    /// End every watch, now and to come: each receiver sees its channel
    /// close after the changes of every write applied before.
    pub(crate) fn end(&self) {
        let _order = self.order.write();
        for w in self.list.lock().take().iter().flat_map(|l| l.iter()) {
            w.tx.close_channel();
        }
    }

    #[cfg(test)]
    pub(crate) fn is_empty(&self) -> bool {
        !self.watched()
    }
}

/// A watch's registration: dropping it ends the watch.
#[derive(Debug)]
pub(crate) struct Registered {
    watches: Arc<Watches>,
    tx: mpsc::UnboundedSender<ChangeBatch>,
}

impl Drop for Registered {
    fn drop(&mut self) {
        if let Some(list) = &mut *self.watches.list.lock() {
            *list =
                list.iter().filter(|w| !w.tx.same_receiver(&self.tx)).cloned().collect();
        }
    }
}

/// What a write changed on each of its trees.
pub(crate) struct Changes {
    changes: LPooled<Vec<(usize, Change)>>,
    exact: bool,
}

impl Changes {
    /// Whether the changes must be exact: a write that must read to learn
    /// whether a write changes its key reads only then.
    pub(crate) fn wanted(&self) -> bool {
        self.exact
    }

    /// The write set `key` of its `tree`th tree from `old` to `new`.
    pub(crate) fn record(
        &mut self,
        tree: usize,
        key: &[u8],
        old: Option<&[u8]>,
        new: Option<&[u8]>,
    ) {
        if old != new {
            self.touched(tree, key, new)
        }
    }

    /// The write set `key` of its `tree`th tree to `new`, whatever it held.
    pub(crate) fn touched(&mut self, tree: usize, key: &[u8], new: Option<&[u8]>) {
        self.changes.push((tree, Change { key: key.into(), value: new.map(IVec::from) }));
    }

    /// Forget what was recorded: the write it describes did not happen.
    pub(crate) fn clear(&mut self) {
        self.changes.clear()
    }
}

/// Held by every sender a write found unwatched when it began.
static LATE: Mutex<()> = Mutex::new(());

/// Write to `trees` with `write`, which records what it changed (tree `i`
/// is `trees[i]`); on `Ok`, each change is sent to the watches whose prefix
/// its key has before the trees are released. On `Err`, recorded changes are
/// discarded so a failed write notifies no watch. A watch registered while a
/// write that found none ran gets each key it changed as the tree holds it
/// after, sent under [`LATE`], so the last value a watch receives for a
/// key is the key's.
pub(crate) fn write<T, E>(
    trees: &[(&Watches, &sled::Tree)],
    write: impl FnOnce(&mut Changes) -> Result<T, E>,
) -> Result<T, E> {
    let mut order: SmallVec<[&Watches; 4]> = trees.iter().map(|(w, _)| *w).collect();
    order.sort_unstable_by_key(|w| *w as *const Watches);
    order.dedup_by(|a, b| ptr::eq(*a, *b));
    let exact = order.iter().any(|w| w.watched());
    let mut changes = Changes { changes: LPooled::take(), exact };
    if !exact {
        let _shared: SmallVec<[_; 4]> = order.iter().map(|w| w.order.read()).collect();
        let res = write(&mut changes);
        if res.is_err() {
            changes.clear();
            return res;
        }
        if order.iter().any(|w| w.watched()) {
            let _late = LATE.lock();
            send(trees, &mut changes, true);
        }
        return res;
    }
    let _exclusive: SmallVec<[_; 4]> = order.iter().map(|w| w.order.write()).collect();
    let res = write(&mut changes);
    if res.is_ok() {
        send(trees, &mut changes, false);
    } else {
        changes.clear();
    }
    res
}

/// One sled transaction over `trees`, the first `watched` of them
/// watched (tree `i` of the changes is `trees[i]`). Each attempt records
/// what it changes; the watches receive exactly what the attempt that
/// applied changed, and nothing when none did.
pub(crate) fn transaction<T, E>(
    db: &Database,
    trees: &[sled::Tree],
    watched: usize,
    attempt: impl Fn(
        &[TransactionalTree],
        &mut Changes,
    ) -> ConflictableTransactionResult<T, E>,
) -> TransactionResult<T, E> {
    let watches: LPooled<Vec<Arc<Watches>>> =
        trees[..watched].iter().map(|t| db.watches(t)).collect();
    let locked: SmallVec<[_; 4]> =
        watches.iter().map(|w| &**w).zip(trees.iter()).collect();
    write(&locked, |changes| {
        let changes = RefCell::new(changes);
        trees.transaction(|tx| {
            let mut changes = changes.borrow_mut();
            changes.clear();
            attempt(tx, &mut changes)
        })
    })
}

/// Send each watch its share of `changes` under its key prefix as one
/// pooled batch, a `late` change with the value its key holds now.
fn send(trees: &[(&Watches, &sled::Tree)], changes: &mut Changes, late: bool) {
    let lists: SmallVec<[Option<Arc<[Watch]>>; 4]> =
        trees.iter().map(|(w, _)| w.list()).collect();
    let total_watches: usize =
        lists.iter().map(|l| l.as_ref().map_or(0, |l| l.len())).sum();
    if total_watches == 0 {
        changes.clear();
        return;
    }
    let mut offsets: SmallVec<[usize; 4]> = SmallVec::with_capacity(lists.len());
    let mut off = 0;
    for l in &lists {
        offsets.push(off);
        off += l.as_ref().map_or(0, |l| l.len());
    }
    let mut batches: LPooled<Vec<Option<ChangeBatch>>> = LPooled::take();
    batches.resize_with(total_watches, || None);
    for (tree, mut change) in changes.changes.drain(..) {
        let Some(list) = &lists[tree] else { continue };
        let base = offsets[tree];
        let mut matched = false;
        for (i, w) in list.iter().enumerate() {
            if !change.key.starts_with(&w.prefix) {
                continue;
            }
            if !matched {
                matched = true;
                if late && let Ok(now) = trees[tree].1.get(&change.key) {
                    change.value = now;
                }
            }
            batches[base + i]
                .get_or_insert_with(|| CHANGE_BATCH_POOL.take())
                .push(change.clone());
        }
    }
    for (list, base) in lists.iter().zip(offsets) {
        let Some(list) = list else { continue };
        for (i, w) in list.iter().enumerate() {
            if let Some(batch) = batches[base + i].take() {
                let _ = w.tx.unbounded_send(batch);
            }
        }
    }
}
