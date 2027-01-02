//! Keeping what a widget built from each value of a list across a new
//! list, the GUI's and the TUI's alike.

use ahash::AHashMap;
use anyhow::Result;
use netidx_value::Value;
use poolshark::local::LPooled;
use std::{future::Future, hash::Hash};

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

// CR claude for claude: [structure/low] Keeping the equal items, compiling the rest and
// putting both back in order is written five times: here, in `reconcile_sync`, in the GUI's
// `Children::update`, in the TUI's `reconcile_batch` and in `LayoutW::set_children`, each
// with its own pair of `expect`s. One function that says which values to compile and one
// that merges the results would serve them all. This async form has no caller left but its
// own tests: delete it. (reuse-04)

/// Old entries stay intact until every fresh item compiles. Fresh items
/// compile concurrently; equal values keep their existing item.
pub async fn reconcile<T, F: Future<Output = Result<T>>>(
    old: &mut Vec<(Value, T)>,
    mut items: LPooled<Vec<Value>>,
    mut compile: impl FnMut(Value) -> F,
) -> Result<()> {
    let mut kept =
        keep_equal(old.iter().enumerate().map(|(i, (v, _))| (v.clone(), i)), &items);
    let fresh = items
        .iter()
        .zip(kept.iter())
        .filter(|(_, t)| t.is_none())
        .map(|(v, _)| compile(v.clone()));
    let mut fresh = futures::future::try_join_all(fresh).await?.into_iter();
    let mut slots: LPooled<Vec<Option<T>>> =
        old.drain(..).map(|(_, t)| Some(t)).collect();
    old.extend(items.drain(..).zip(kept.drain(..)).map(|(v, at)| {
        let t = match at {
            Some(i) => slots[i].take().expect("each kept item is used once"),
            None => fresh.next().expect("each fresh item has a result"),
        };
        (v, t)
    }));
    Ok(())
}

/// Synchronous counterpart to [`reconcile`] for use inside [`super::GXBatch`].
/// Old entries stay intact until every fresh item compiles; equal values keep
/// their existing item.
pub fn reconcile_sync<T>(
    old: &mut Vec<(Value, T)>,
    mut items: LPooled<Vec<Value>>,
    mut compile: impl FnMut(Value) -> Result<T>,
) -> Result<()> {
    let mut kept =
        keep_equal(old.iter().enumerate().map(|(i, (v, _))| (v.clone(), i)), &items);
    let mut fresh: LPooled<Vec<T>> = LPooled::take();
    for (v, k) in items.iter().zip(kept.iter()) {
        if k.is_none() {
            fresh.push(compile(v.clone())?);
        }
    }
    let mut fresh = fresh.drain(..);
    let mut slots: LPooled<Vec<Option<T>>> =
        old.drain(..).map(|(_, t)| Some(t)).collect();
    old.extend(items.drain(..).zip(kept.drain(..)).map(|(v, at)| {
        let t = match at {
            Some(i) => slots[i].take().expect("each kept item is used once"),
            None => fresh.next().expect("each fresh item has a result"),
        };
        (v, t)
    }));
    Ok(())
}

#[cfg(test)]
#[path = "reconcile_test.rs"]
mod test;
