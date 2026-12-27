//! Persistent maps and sets a compile task forks and joins: a fork
//! records every key it writes, and joining it writes those keys'
//! values as the fork left them, or their absence, back.

use crate::env::{Map, Set};
use poolshark::local::LPooled;
use std::{
    fmt::Debug,
    hash::Hash,
    ops::Deref,
    sync::atomic::{AtomicU64, Ordering},
};

static NEXT_FORK_ID: AtomicU64 = AtomicU64::new(1);

/// Add a joined fork's touched keys to the parent's, whose order does
/// not matter: the larger list is kept and the smaller copied in, so a
/// chain of nested forks copies each key a bounded number of times.
fn absorb<K>(mine: &mut LPooled<Vec<K>>, theirs: &mut LPooled<Vec<K>>) {
    if theirs.len() > mine.len() {
        std::mem::swap(mine, theirs)
    }
    mine.extend(theirs.drain(..))
}

/// Whether two of a map's values are one write: identity for a shared
/// value, equality for a plain one. [`TrackedMap::join`] asks it of each
/// key a fork wrote, so a write made since the fork is never replaced
/// unseen.
pub trait SameValue {
    fn same_value(&self, other: &Self) -> bool;
}

impl<T: ?Sized> SameValue for triomphe::Arc<T> {
    fn same_value(&self, other: &Self) -> bool {
        triomphe::Arc::ptr_eq(self, other)
    }
}

macro_rules! same_by_eq {
    ($($t:ty),*) => {$(
        impl SameValue for $t {
            fn same_value(&self, other: &Self) -> bool {
                self == other
            }
        }
    )*};
}

same_by_eq!((), u32, crate::BindId, crate::LambdaId, netidx_value::Value);

/// Scoped write-recording token returned by [`TrackedMap::mark_writes`].
pub struct WriteMark<K> {
    prev: Option<LPooled<Vec<K>>>,
}

/// A [`Map`] with fork and join.
#[derive(Clone, Debug)]
pub struct TrackedMap<K: Hash + Eq + Clone + Debug, V: Clone + Debug + SameValue> {
    map: Map<K, V>,
    /// The keys written since the fork; `None` outside one.
    touched: Option<LPooled<Vec<K>>>,
    /// Bumped by every write.
    generation: u64,
    /// The generation of the map this one forked from, at the fork.
    forked_at: u64,
    /// The map this one forked from, as it stood at the fork.
    base: Option<Map<K, V>>,
    /// Zero on the root map, unique non-zero id on each forked map.
    fork_id: u64,
    /// Bumped whenever a fork carrying writes joins into this map.
    join_gen: u64,
}

impl<K: Hash + Eq + Clone + Debug, V: Clone + Debug + SameValue> Default
    for TrackedMap<K, V>
{
    fn default() -> Self {
        Self::from(Map::default())
    }
}

impl<K: Hash + Eq + Clone + Debug, V: Clone + Debug + SameValue> From<Map<K, V>>
    for TrackedMap<K, V>
{
    fn from(map: Map<K, V>) -> Self {
        Self {
            map,
            touched: None,
            generation: 0,
            forked_at: 0,
            base: None,
            fork_id: 0,
            join_gen: 0,
        }
    }
}

impl<K: Hash + Eq + Clone + Debug, V: Clone + Debug + SameValue> Deref
    for TrackedMap<K, V>
{
    type Target = Map<K, V>;

    fn deref(&self) -> &Map<K, V> {
        &self.map
    }
}

impl<K: Hash + Eq + Clone + Debug, V: Clone + Debug + SameValue> TrackedMap<K, V> {
    fn touch(&mut self, k: &K) {
        self.generation += 1;
        if let Some(t) = &mut self.touched {
            t.push(k.clone())
        }
    }

    pub fn insert(&mut self, k: K, v: V) -> Option<V> {
        self.touch(&k);
        self.map.insert_cow(k, v)
    }

    pub fn remove(&mut self, k: &K) -> Option<V> {
        self.touch(k);
        self.map.remove_cow(k)
    }

    pub fn contains_key(&self, k: &K) -> bool {
        self.map.get(k).is_some()
    }

    pub fn iter(&self) -> <&Map<K, V> as IntoIterator>::IntoIter {
        (&self.map).into_iter()
    }

    pub fn extend(&mut self, kvs: impl IntoIterator<Item = (K, V)>) {
        for (k, v) in kvs {
            self.insert(k, v);
        }
    }

    pub fn clear(&mut self) {
        let mut all: LPooled<Vec<K>> =
            self.map.into_iter().map(|(k, _)| k.clone()).collect();
        self.remove_many(all.drain(..))
    }

    pub fn get_mut(&mut self, k: &K) -> Option<&mut V> {
        self.map.get(k)?;
        self.touch(k);
        self.map.get_mut_cow(k)
    }

    pub fn get_or_default(&mut self, k: K) -> &mut V
    where
        V: Default,
    {
        self.touch(&k);
        self.map.get_or_default_cow(k)
    }

    pub fn remove_many(&mut self, ks: impl IntoIterator<Item = K>) {
        let mut ks: LPooled<Vec<K>> = ks.into_iter().collect();
        for k in ks.iter() {
            self.touch(k);
        }
        self.map = self.map.remove_many(ks.drain(..));
    }

    /// Keep only the entries `keep` accepts.
    pub fn retain(&mut self, mut keep: impl FnMut(&K, &V) -> bool) {
        let mut gone: LPooled<Vec<K>> = self
            .map
            .into_iter()
            .filter(|(k, v)| !keep(k, v))
            .map(|(k, _)| k.clone())
            .collect();
        if !gone.is_empty() {
            self.remove_many(gone.drain(..))
        }
    }

    /// Begin recording keys written to this map until [`Self::finish_writes`].
    pub fn mark_writes(&mut self) -> WriteMark<K> {
        WriteMark { prev: self.touched.replace(LPooled::take()) }
    }

    /// End a [`Self::mark_writes`] scope, returning the keys written since it
    /// began while preserving any enclosing fork's write log.
    pub fn finish_writes(&mut self, mark: WriteMark<K>) -> LPooled<Vec<K>> {
        let cur = self.touched.take().unwrap_or_else(LPooled::take);
        if let Some(mut prev) = mark.prev {
            prev.extend(cur.iter().cloned());
            self.touched = Some(prev);
        }
        cur
    }

    /// Zero on the root map, non-zero unique id on a forked map.
    pub fn fork_id(&self) -> u64 {
        self.fork_id
    }

    /// Monotonic count of fork joins that merged writes into this map.
    pub fn join_generation(&self) -> u64 {
        self.join_gen
    }

    /// A copy that records what it writes.
    pub fn fork(&self) -> Self {
        Self {
            map: self.map.clone(),
            touched: Some(LPooled::take()),
            generation: self.generation,
            forked_at: self.generation,
            base: Some(self.map.clone()),
            fork_id: NEXT_FORK_ID.fetch_add(1, Ordering::Relaxed),
            join_gen: self.join_gen,
        }
    }

    /// Write back what `fork` wrote. A map written nowhere since the
    /// fork takes the fork's whole.
    pub fn join(&mut self, fork: Self) {
        let Self { map, touched, generation, forked_at, base, fork_id: _, join_gen: _ } =
            fork;
        if self.generation == forked_at {
            let wrote = generation != forked_at
                || touched.as_ref().is_some_and(|t| !t.is_empty());
            self.map = map;
            self.generation = generation;
            if wrote {
                self.join_gen = self.join_gen.wrapping_add(1);
            }
            if let (Some(mine), Some(mut theirs)) = (&mut self.touched, touched) {
                absorb(mine, &mut theirs)
            }
            return;
        }
        let Some(mut touched) = touched.filter(|t| !t.is_empty()) else {
            return;
        };
        self.generation += 1;
        self.join_gen = self.join_gen.wrapping_add(1);
        let same = |a: Option<&V>, b: Option<&V>| match (a, b) {
            (None, None) => true,
            (Some(a), Some(b)) => a.same_value(b),
            _ => false,
        };
        for k in touched.iter() {
            let theirs = map.get(k);
            if same(theirs, self.map.get(k)) {
                continue;
            }
            // a write since the fork is replaced only by a different one: in
            // a release build too, where the loss would otherwise be silent
            assert!(
                base.as_ref().is_none_or(|base| same(self.map.get(k), base.get(k))),
                "a fork's write to {k:?} would replace a write made since the fork"
            );
            match theirs {
                Some(v) => {
                    self.map.insert_cow(k.clone(), v.clone());
                }
                None => {
                    self.map.remove_cow(k);
                }
            }
        }
        if let Some(mine) = &mut self.touched {
            absorb(mine, &mut touched)
        }
    }

    /// Write back what `fork` wrote, resolving keys modified in both `self`
    /// and `fork` since the fork via `merge(mine, theirs)`.
    pub fn join_with(
        &mut self,
        fork: Self,
        mut merge: impl FnMut(Option<&V>, Option<&V>) -> Option<V>,
    ) {
        let Self { map, touched, generation, forked_at, base, fork_id: _, join_gen: _ } =
            fork;
        if self.generation == forked_at {
            let wrote = generation != forked_at
                || touched.as_ref().is_some_and(|t| !t.is_empty());
            self.map = map;
            self.generation = generation;
            if wrote {
                self.join_gen = self.join_gen.wrapping_add(1);
            }
            if let (Some(mine), Some(mut theirs)) = (&mut self.touched, touched) {
                absorb(mine, &mut theirs)
            }
            return;
        }
        let Some(mut touched) = touched.filter(|t| !t.is_empty()) else {
            return;
        };
        self.generation += 1;
        self.join_gen = self.join_gen.wrapping_add(1);
        let same = |a: Option<&V>, b: Option<&V>| match (a, b) {
            (None, None) => true,
            (Some(a), Some(b)) => a.same_value(b),
            _ => false,
        };
        let mut merged_keys: Option<ahash::AHashSet<&K>> = None;
        for k in touched.iter() {
            let theirs = map.get(k);
            let mine = self.map.get(k);
            if same(theirs, mine) || merged_keys.as_ref().is_some_and(|s| s.contains(&k))
            {
                continue;
            }
            let next = if base.as_ref().is_none_or(|base| same(mine, base.get(k))) {
                theirs.cloned()
            } else {
                merged_keys.get_or_insert_default().insert(k);
                merge(mine, theirs)
            };
            match next {
                Some(v) => {
                    self.map.insert_cow(k.clone(), v);
                }
                None => {
                    self.map.remove_cow(k);
                }
            }
        }
        drop(merged_keys);
        if let Some(mine) = &mut self.touched {
            absorb(mine, &mut touched)
        }
    }
}

/// A set with fork and join: a [`TrackedMap`] to `()`, so a join checks a
/// fork's writes as the map's does.
#[derive(Clone, Debug)]
pub struct TrackedSet<K: Hash + Eq + Clone + Debug>(TrackedMap<K, ()>);

impl<K: Hash + Eq + Clone + Debug> Default for TrackedSet<K> {
    fn default() -> Self {
        Self(TrackedMap::default())
    }
}

impl<K: Hash + Eq + Clone + Debug> From<Set<K>> for TrackedSet<K> {
    fn from(set: Set<K>) -> Self {
        Self(TrackedMap::from(
            set.into_iter().map(|k| (k.clone(), ())).collect::<Map<K, ()>>(),
        ))
    }
}

impl<K: Hash + Eq + Clone + Debug> TrackedSet<K> {
    /// The underlying persistent map (`K -> ()`), preserving its tree
    /// nodes' identities for shared serialization.
    pub(crate) fn as_map(&self) -> &Map<K, ()> {
        &self.0.map
    }

    /// The members as a plain set.
    pub fn to_set(&self) -> Set<K> {
        self.iter().cloned().collect()
    }

    /// The member equal to `k`, as the set holds it.
    pub fn get(&self, k: &K) -> Option<&K> {
        self.0.map.get_key(k)
    }

    pub fn contains<Q: ?Sized + Hash + Eq>(&self, k: &Q) -> bool
    where
        K: std::borrow::Borrow<Q>,
    {
        self.0.map.get(k).is_some()
    }

    pub fn len(&self) -> usize {
        self.0.map.len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Whether `k` was not a member.
    pub fn insert(&mut self, k: K) -> bool {
        self.0.insert(k, ()).is_none()
    }

    /// Whether `k` was a member.
    pub fn remove(&mut self, k: &K) -> bool {
        self.0.remove(k).is_some()
    }

    pub fn iter(&self) -> impl Iterator<Item = &K> {
        self.0.iter().map(|(k, ())| k)
    }

    pub fn extend(&mut self, ks: impl IntoIterator<Item = K>) {
        self.0.extend(ks.into_iter().map(|k| (k, ())))
    }

    pub fn remove_many(&mut self, ks: impl IntoIterator<Item = K>) {
        self.0.remove_many(ks)
    }

    /// Keep only the members `keep` accepts.
    pub fn retain(&mut self, mut keep: impl FnMut(&K) -> bool) {
        self.0.retain(|k, ()| keep(k))
    }

    pub fn clear(&mut self) {
        self.0.clear()
    }

    /// A copy that records what it writes.
    pub fn fork(&self) -> Self {
        Self(self.0.fork())
    }

    /// Write back what `fork` wrote; see [`TrackedMap::join`].
    pub fn join(&mut self, fork: Self) {
        self.0.join(fork.0)
    }
}

impl<'a, K: Hash + Eq + Clone + Debug, V: Clone + Debug + SameValue> IntoIterator
    for &'a TrackedMap<K, V>
{
    type Item = <&'a Map<K, V> as IntoIterator>::Item;
    type IntoIter = <&'a Map<K, V> as IntoIterator>::IntoIter;

    fn into_iter(self) -> Self::IntoIter {
        (&self.map).into_iter()
    }
}

#[cfg(test)]
#[path = "tracked_test.rs"]
mod test;
