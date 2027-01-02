//! Keeping what a widget built from each value of a list across a new
//! list, the GUI's and the TUI's alike.

use ahash::AHashMap;
use anyhow::Result;
use netidx_value::Value;
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use std::{future::Future, hash::Hash, sync::LazyLock};

static FRESH_VALUES: LazyLock<Pool<Vec<Value>>> = LazyLock::new(|| Pool::new(64, 4096));

/// Pair each of the `new` values with an old item made from an equal
/// value, the one at the same index first, else any; `None` where no old
/// item is left.
pub fn keep_equal<K: Eq + Hash, T>(
    old: impl IntoIterator<Item = (K, T)>,
    new: &[K],
) -> LPooled<Vec<Option<T>>> {
    let mut keys: LPooled<Vec<K>> = LPooled::take();
    let mut items: LPooled<Vec<Option<T>>> = LPooled::take();
    for (key, item) in old {
        keys.push(key);
        items.push(Some(item));
    }
    let mut index: Option<LPooled<AHashMap<&K, usize>>> = None;
    let mut next: LPooled<Vec<Option<usize>>> = LPooled::take();
    new.iter()
        .enumerate()
        .map(|(i, val)| {
            if keys.get(i) == Some(val) && items[i].is_some() {
                return items[i].take();
            }
            let index = index.get_or_insert_with(|| {
                let mut index: LPooled<AHashMap<&K, usize>> = LPooled::take();
                next.resize(keys.len(), None);
                for (j, key) in keys.iter().enumerate().rev() {
                    if items[j].is_some() {
                        next[j] = index.insert(key, j);
                    }
                }
                index
            });
            while let Some(j) = index.get(val).copied() {
                match next[j] {
                    Some(k) => {
                        index.insert(&keys[j], k);
                    }
                    None => {
                        index.remove(val);
                    }
                }
                if let Some(item) = items[j].take() {
                    return Some(item);
                }
            }
            None
        })
        .collect()
}

/// Two-step reconciliation plan for `old: &mut Vec<(Value, T)>`:
///
/// 1. [`ReconcilePlan::new`] pairs each item in the new list with a kept
///    entry's index in `old`, leaving unmatched items for the caller to
///    compile (read via [`ReconcilePlan::fresh`] or
///    [`ReconcilePlan::fresh_pooled`]).
/// 2. [`ReconcilePlan::apply`] merges kept entries and compiled results back
///    into `old` in the new order.
///
/// Dropping a plan before `apply` (for instance on a compile error) leaves
/// `old` intact.
pub struct ReconcilePlan {
    items: LPooled<Vec<Value>>,
    kept: LPooled<Vec<Option<usize>>>,
    fresh_count: usize,
    old_len: usize,
}

impl ReconcilePlan {
    /// Plan how to reconcile `old` against `items` without mutating `old`.
    pub fn new<T>(old: &[(Value, T)], items: LPooled<Vec<Value>>) -> Self {
        let kept =
            keep_equal(old.iter().enumerate().map(|(i, (v, _))| (v.clone(), i)), &items);
        let fresh_count = kept.iter().filter(|k| k.is_none()).count();
        Self { items, kept, fresh_count, old_len: old.len() }
    }

    /// For each position in the new list, `Some(old_idx)` if kept from
    /// `old[old_idx]`, or `None` if a fresh item must be compiled.
    pub fn kept(&self) -> &[Option<usize>] {
        &self.kept
    }

    /// Number of fresh values that must be compiled.
    pub fn fresh_count(&self) -> usize {
        self.fresh_count
    }

    /// Whether every item in the new list matched an existing entry in `old`.
    pub fn is_fresh_empty(&self) -> bool {
        self.fresh_count == 0
    }

    /// Unmatched values that must be compiled, in the order [`Self::apply`]
    /// expects their compiled results.
    pub fn fresh(&self) -> impl Iterator<Item = &Value> {
        self.items
            .iter()
            .zip(self.kept.iter())
            .filter_map(|(v, k)| k.is_none().then_some(v))
    }

    /// Clone unmatched values into a global pooled vec for sending into
    /// [`super::GXHandle::with_batch`], or `None` if nothing needs compiling.
    pub fn fresh_pooled(&self) -> Option<GPooled<Vec<Value>>> {
        if self.fresh_count == 0 {
            return None;
        }
        let mut out = FRESH_VALUES.take();
        out.reserve(self.fresh_count);
        out.extend(self.fresh().cloned());
        Some(out)
    }

    /// Merge kept entries from `old` and the newly compiled `fresh` items into
    /// `old` in the new list's order.
    ///
    /// Panics before mutating `old` if `old.len()` changed since [`Self::new`]
    /// or `fresh` does not yield exactly [`Self::fresh_count`] items.
    pub fn apply<T, I>(self, old: &mut Vec<(Value, T)>, fresh: I)
    where
        I: IntoIterator<Item = T>,
        I::IntoIter: ExactSizeIterator,
    {
        let Self { mut items, mut kept, fresh_count, old_len } = self;
        let mut fresh = fresh.into_iter();
        assert_eq!(old.len(), old_len, "old slice changed since ReconcilePlan::new");
        assert_eq!(fresh.len(), fresh_count, "fresh item count does not match plan");
        let mut slots: LPooled<Vec<Option<T>>> =
            old.drain(..).map(|(_, t)| Some(t)).collect();
        old.extend(items.drain(..).zip(kept.drain(..)).map(|(v, at)| {
            let t = match at {
                Some(i) => slots[i].take().expect("each kept item is used once"),
                None => fresh.next().expect("each fresh item has a result"),
            };
            (v, t)
        }));
    }
}

// XCR claude for claude: [structure/low] Keeping the equal items, compiling the rest and
// putting both back in order is written five times: here, in `reconcile_sync`, in the GUI's
// `Children::update`, in the TUI's `reconcile_batch` and in `LayoutW::set_children`, each
// with its own pair of `expect`s. One function that says which values to compile and one
// that merges the results would serve them all. This async form has no caller left but its
// own tests: delete it. (reuse-04)
// 2027-01-01 gemini: Factored ReconcilePlan (new/kept/fresh/fresh_pooled/apply) in
// graphix-compiler/src/rt/reconcile.rs and routed reconcile, reconcile_sync, GUI
// Children::update, TUI reconcile_batch, and TUI LayoutW::set_children through it (dropping
// duplicate value pools and caller-side expects, including index-tagged size refs in
// LayoutW::set_children). Kept pub async fn reconcile as a thin wrapper delegating to
// ReconcilePlan solely to preserve Graphix 1.0 semver compatibility; it can be deleted
// immediately if Eric prefers. Pins:
// rt::reconcile::test::{reconcile_plan_apply_reorders_duplicates_and_shrinks,
// reconcile_empty_fresh_fast_path_skips_compile,
// reconcile_plan_preserves_old_on_drop_and_mismatch,
// reconcile_sync_preserves_old_entries_until_success,
// reconciliation_preserves_old_entries_until_success}, GUI test::reconcile_test::*, TUI
// layout::tests::set_children_preserves_existing_slots_on_error_and_recovers, and TUI
// test::reconcile_batch_preserves_old_items_on_error_and_recovers.

/// Old entries stay intact until every fresh item compiles. Fresh items
/// compile concurrently; equal values keep their existing item.
pub async fn reconcile<T, F: Future<Output = Result<T>>>(
    old: &mut Vec<(Value, T)>,
    items: LPooled<Vec<Value>>,
    compile: impl FnMut(Value) -> F,
) -> Result<()> {
    let plan = ReconcilePlan::new(old, items);
    if plan.is_fresh_empty() {
        plan.apply(old, []);
    } else {
        let fresh =
            futures::future::try_join_all(plan.fresh().cloned().map(compile)).await?;
        plan.apply(old, fresh);
    }
    Ok(())
}

/// Synchronous counterpart to [`reconcile`] for use inside [`super::GXBatch`].
/// Old entries stay intact until every fresh item compiles; equal values keep
/// their existing item.
pub fn reconcile_sync<T>(
    old: &mut Vec<(Value, T)>,
    items: LPooled<Vec<Value>>,
    mut compile: impl FnMut(Value) -> Result<T>,
) -> Result<()> {
    let plan = ReconcilePlan::new(old, items);
    if plan.is_fresh_empty() {
        plan.apply(old, []);
        return Ok(());
    }
    let mut fresh: LPooled<Vec<T>> = LPooled::take();
    fresh.reserve(plan.fresh_count());
    for v in plan.fresh() {
        fresh.push(compile(v.clone())?);
    }
    plan.apply(old, fresh.drain(..));
    Ok(())
}

#[cfg(test)]
#[path = "reconcile_test.rs"]
mod test;
