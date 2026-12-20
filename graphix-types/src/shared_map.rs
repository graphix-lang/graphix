//! `Pack` for the environment's persistent maps that preserves their
//! sharing. A persistent update copies the path from the root and
//! shares every other node, so an environment's snapshots are mostly
//! one tree; packed by contents they would decode to as many trees as
//! there are snapshots. [`SharedMap`] and [`SharedSet`] walk the tree
//! through imhm's node API and write each node as an image object
//! ([`image::object_encode`]): a definition at its first sight, a
//! reference to its ordinal afterwards, so the decoded forest shares
//! exactly what the encoded one did, and a length under a session is
//! exact like any other image object's. imhm rebuilds each decoded
//! node only if the map could have built it.
//!
//! The codecs are image codecs: they run under an [`image::EncodeImage`]
//! / [`image::DecodeImage`] session, whose encoder and decoder hold the
//! nodes seen (one per image, one per runtime, so an instance decoded
//! later resolves references into nodes decoded earlier). Outside a
//! session an encode or a decode fails with `InvalidFormat`.

use crate::{
    env::{Hasher, Map, Set},
    image::{self, ImageBuf},
};
use bytes::{Buf, BufMut};
use imhm::{Contents, NewSlot, NodeHandle, NodeRef, SlotRef};
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use smallvec::SmallVec;
use std::{any::Any, hash::Hash};

/// Each pair of `of` outside the subtrees its tree shares with `with`'s
/// that the node of `with` in its place does not hold: every pair `of`
/// holds that `with` lacks or holds another value for is among them, and
/// no pair of a shared subtree is.
pub fn each_unshared<K: Eq, V: Eq>(
    of: &Map<K, V>,
    with: &Map<K, V>,
    mut f: impl FnMut(&K, &V),
) {
    if let Some(root) = of.root() {
        unshared(root, with.root(), &mut f)
    }
}

/// [`each_unshared`] under `of`, a node at the depth of `with`. An inner
/// node's children are in fragment order and a leaf's pairs in hash
/// order, so the children of `of` that `with` lacks between two it shares
/// are compared, in order, with the children of `with` between those two:
/// their counterparts, unless a fragment there was filled or emptied.
fn unshared<'a, K: Eq, V: Eq>(
    of: NodeRef<'a, K, V>,
    with: Option<NodeRef<'_, K, V>>,
    f: &mut impl FnMut(&'a K, &'a V),
) {
    if with.is_some_and(|w| w.identity() == of.identity()) {
        return;
    }
    let mut nodes: SmallVec<[NodeRef<'_, K, V>; 32]> = SmallVec::new();
    let mut pairs: SmallVec<[(&K, &V); 32]> = SmallVec::new();
    match with.map(|w| w.contents()) {
        Some(Contents::Leaf(theirs)) => pairs.extend(theirs),
        Some(Contents::Inner(theirs)) => {
            for slot in theirs {
                match slot {
                    SlotRef::Entry(k, v) => pairs.push((k, v)),
                    SlotRef::Node(n) => nodes.push(n),
                }
            }
        }
        None => (),
    }
    let mut held = 0;
    match of.contents() {
        Contents::Leaf(mine) => {
            for (k, v) in mine {
                if !holds(&pairs, &mut held, k, v) {
                    f(k, v)
                }
            }
        }
        Contents::Inner(slots) => {
            let (mut next, mut counterpart) = (0, 0);
            for slot in slots {
                match slot {
                    SlotRef::Entry(k, v) => {
                        if !holds(&pairs, &mut held, k, v) {
                            f(k, v)
                        }
                    }
                    SlotRef::Node(n) => {
                        match nodes[next..]
                            .iter()
                            .position(|t| t.identity() == n.identity())
                        {
                            Some(at) => {
                                next += at + 1;
                                counterpart = next
                            }
                            None => {
                                unshared(n, nodes.get(counterpart).copied(), f);
                                counterpart += 1
                            }
                        }
                    }
                }
            }
        }
    }
}

/// Whether `pairs`, from `next` on, hold `k` at `v`, then past it.
fn holds<K: Eq, V: Eq>(pairs: &[(&K, &V)], next: &mut usize, k: &K, v: &V) -> bool {
    match pairs[*next..].iter().position(|(tk, tv)| *tk == k && *tv == v) {
        Some(at) => {
            *next += at + 1;
            true
        }
        None => false,
    }
}

/// A map packed with its sharing. The wrapped map is the environment's
/// own (an `Arc` clone), so wrapping is free. Its keys must decode to
/// the values they were written as: a node is rebuilt where it was, and
/// a key that decodes to another value (a relocated `image_id!`) hashes
/// to another place, which fails the read. Such a map is a
/// [`RelocatedMap`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SharedMap<K: Hash + Eq + Clone, V: Clone>(pub Map<K, V>);

/// A set packed with its sharing, keyed as a [`SharedMap`] is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SharedSet<K: Hash + Eq + Clone>(pub Set<K>);

/// A map keyed by a relocated id: packed as its pairs and rebuilt by
/// inserting them where the decoded keys hash.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RelocatedMap<K: Hash + Eq + Clone, V: Clone>(pub Map<K, V>);

/// A set keyed as a [`RelocatedMap`] is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RelocatedSet<K: Hash + Eq + Clone>(pub Set<K>);

/// What a map's keys and values must be to travel in an image.
pub(crate) trait Item: Hash + Eq + Clone + Send + Sync + 'static {}
impl<T: Hash + Eq + Clone + Send + Sync + 'static> Item for T {}

impl<K, V> image::Object for NodeHandle<K, V>
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    fn into_obj(self) -> image::Obj {
        image::any_obj(self)
    }

    fn of(obj: &image::Obj) -> Option<&Self> {
        image::any_of(obj)
    }
}

/// A node's table key and pin: held for the session, so its identity
/// names it alone.
fn pinned<K, V>(
    node: &NodeRef<'_, K, V>,
) -> impl FnOnce(&usize) -> (usize, Box<dyn Any + Send + Sync>)
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    let keep = node.keep();
    move |k| (*k, Box::new(keep))
}

fn tree_len<K, V>(node: Option<NodeRef<'_, K, V>>) -> usize
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    1 + node.map_or(0, |n| node_len(&n))
}

fn node_len<K, V>(node: &NodeRef<'_, K, V>) -> usize
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    image::object_len(&node.identity(), pinned(node), |e| &mut e.map_nodes)
}

fn tree_encode<K, V, B: BufMut>(
    node: Option<NodeRef<'_, K, V>>,
    buf: &mut B,
    pair_encode: &mut impl FnMut(&K, &V, &mut ImageBuf) -> Result<(), PackError>,
) -> Result<(), PackError>
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    let Some(node) = node else { return false.encode(buf) };
    true.encode(buf)?;
    node_encode(node, buf, pair_encode)
}

/// A definition is the node's depth and kind, then a leaf's pairs, or
/// an inner node's slots, each a pair or a child node.
fn node_encode<K, V, B: BufMut>(
    node: NodeRef<'_, K, V>,
    buf: &mut B,
    pair_encode: &mut impl FnMut(&K, &V, &mut ImageBuf) -> Result<(), PackError>,
) -> Result<(), PackError>
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    image::object_encode(
        &node.identity(),
        pinned(&node),
        |e| &mut e.map_nodes,
        buf,
        |buf| {
            node.depth().encode(buf)?;
            match node.contents() {
                Contents::Leaf(pairs) => {
                    true.encode(buf)?;
                    encode_varint(pairs.len() as u64, buf);
                    for (k, v) in pairs {
                        pair_encode(k, v, buf)?;
                    }
                }
                Contents::Inner(slots) => {
                    false.encode(buf)?;
                    encode_varint(slots.len() as u64, buf);
                    for slot in slots {
                        match slot {
                            SlotRef::Entry(k, v) => {
                                false.encode(buf)?;
                                pair_encode(k, v, buf)?;
                            }
                            SlotRef::Node(n) => {
                                true.encode(buf)?;
                                node_encode(n, buf, pair_encode)?;
                            }
                        }
                    }
                }
            }
            Ok(())
        },
    )
}

fn tree_decode<K, V>(
    buf: &mut &[u8],
    pair_decode: &mut impl FnMut(&mut &[u8]) -> Result<(K, V), PackError>,
) -> Result<Option<NodeHandle<K, V>>, PackError>
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    if !bool::decode(buf)? {
        return Ok(None);
    }
    node_decode(buf, 0, pair_decode).map(Some)
}

/// Maximum node depth of a 64-bit 5-bits-per-level HAMT: inner nodes live at
/// `0..MAX_TREE_DEPTH` and collision leaves at `0..=MAX_TREE_DEPTH`.
const MAX_TREE_DEPTH: u8 = 13;

/// A node the map could not have built (a corrupt image, or one hashed
/// by another build) fails the read.
fn node_decode<K, V>(
    buf: &mut &[u8],
    expected_depth: u8,
    pair_decode: &mut impl FnMut(&mut &[u8]) -> Result<(K, V), PackError>,
) -> Result<NodeHandle<K, V>, PackError>
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    if expected_depth > MAX_TREE_DEPTH {
        return Err(PackError::InvalidFormat);
    }
    // one of the two closures runs, so the shared cell is never
    // borrowed twice
    let pd = std::cell::RefCell::new(pair_decode);
    image::object_decode(
        buf,
        |sub| {
            let pair_decode = &mut **pd.borrow_mut();
            let depth = u8::decode(sub)?;
            let leaf = bool::decode(sub)?;
            if depth != expected_depth || (!leaf && depth >= MAX_TREE_DEPTH) {
                return Err(PackError::InvalidFormat);
            }
            let hasher = Hasher::default();
            let node = if leaf {
                let n = usize::try_from(decode_varint(sub)?)
                    .map_err(|_| PackError::InvalidFormat)?;
                if n > 1 && n > sub.remaining() {
                    return Err(PackError::InvalidFormat);
                }
                let mut pairs = Vec::with_capacity(n.min(image::PREALLOC_CAP));
                for _ in 0..n {
                    pairs.push(pair_decode(sub)?);
                }
                NodeHandle::leaf(&hasher, depth, pairs)
            } else {
                let n = image::decode_count(sub, 1)?;
                if n > 32 {
                    return Err(PackError::InvalidFormat);
                }
                let mut slots = Vec::with_capacity(n);
                for _ in 0..n {
                    slots.push(match bool::decode(sub)? {
                        false => {
                            let (k, v) = pair_decode(sub)?;
                            NewSlot::Entry(k, v)
                        }
                        true => {
                            let next = depth + 1;
                            let child = if next & 3 == 0 {
                                crate::stack::ensure_sufficient(|| {
                                    node_decode(sub, next, pair_decode)
                                })
                            } else {
                                node_decode(sub, next, pair_decode)
                            }?;
                            NewSlot::Node(child)
                        }
                    });
                }
                NodeHandle::inner(&hasher, depth, slots)
            };
            node.map_err(|_| PackError::InvalidFormat)
        },
        |sub| node_decode(sub, expected_depth, &mut **pd.borrow_mut()),
    )
}

/// The walkers behind the `Pack` impls, for a map whose values need
/// their own codec: a map of maps shares at both levels only when the
/// inner maps go through these too.
pub(crate) fn map_len<K, V>(map: &Map<K, V>) -> usize
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    tree_len(map.root())
}

pub(crate) fn map_encode<K, V, B: BufMut>(
    map: &Map<K, V>,
    buf: &mut B,
    pair_encode: &mut impl FnMut(&K, &V, &mut ImageBuf) -> Result<(), PackError>,
) -> Result<(), PackError>
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    tree_encode(map.root(), buf, pair_encode)
}

pub(crate) fn map_decode<K, V>(
    buf: &mut impl Buf,
    pair_decode: &mut impl FnMut(&mut &[u8]) -> Result<(K, V), PackError>,
) -> Result<Map<K, V>, PackError>
where
    K: Item,
    V: Clone + Send + Sync + 'static,
{
    let tree = image::with_slice(buf, |sub| tree_decode(sub, pair_decode))?;
    Map::from_root(tree, Hasher::default()).map_err(|_| PackError::InvalidFormat)
}

/// Measure and encode a set backed by `Map<K, ()>` (such as `TrackedSet`) in
/// [`SharedSet`]'s wire format without rebuilding a `Set`, preserving node
/// identity across `encoded_len` and `encode`.
pub(crate) fn set_map_len<K: Item>(map: &Map<K, ()>) -> usize {
    tree_len(map.root())
}

pub(crate) fn set_map_encode<K: Item + Pack, B: BufMut>(
    map: &Map<K, ()>,
    buf: &mut B,
) -> Result<(), PackError> {
    tree_encode(map.root(), buf, &mut |k: &K, _: &(), buf| k.encode(buf))
}

/// Measure and encode a relocated set from its count and key iterator in
/// [`RelocatedSet`]'s wire format without allocating a temporary `Set`.
pub(crate) fn relocated_set_len<'a, K: Pack + 'a>(
    len: usize,
    iter: impl Iterator<Item = &'a K>,
) -> usize {
    netidx_core::pack::varint_len(len as u64) + iter.map(Pack::encoded_len).sum::<usize>()
}

pub(crate) fn relocated_set_encode<'a, K: Pack + 'a, B: BufMut>(
    len: usize,
    iter: impl Iterator<Item = &'a K>,
    buf: &mut B,
) -> Result<(), PackError> {
    encode_varint(len as u64, buf);
    for k in iter {
        k.encode(buf)?;
    }
    Ok(())
}

impl<K, V> Pack for SharedMap<K, V>
where
    K: Item + Pack,
    V: Clone + Pack + Send + Sync + 'static,
{
    fn encoded_len(&self) -> usize {
        map_len(&self.0)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        map_encode(&self.0, buf, &mut |k: &K, v: &V, buf| {
            k.encode(buf)?;
            v.encode(buf)
        })
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(SharedMap(map_decode(buf, &mut |buf| Ok((K::decode(buf)?, V::decode(buf)?)))?))
    }
}

impl<K> Pack for SharedSet<K>
where
    K: Item + Pack,
{
    fn encoded_len(&self) -> usize {
        tree_len(self.0.root())
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        tree_encode(self.0.root(), buf, &mut |k: &K, _: &(), buf| k.encode(buf))
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let tree = image::with_slice(buf, |sub| {
            tree_decode(sub, &mut |b| Ok((K::decode(b)?, ())))
        })?;
        let set = Set::from_root(tree, Hasher::default())
            .map_err(|_| PackError::InvalidFormat)?;
        Ok(SharedSet(set))
    }
}

impl<K, V> Pack for RelocatedMap<K, V>
where
    K: Hash + Eq + Clone + Pack,
    V: Clone + Pack,
{
    fn encoded_len(&self) -> usize {
        let pairs: usize =
            self.0.iter().map(|(k, v)| k.encoded_len() + v.encoded_len()).sum();
        netidx_core::pack::varint_len(self.0.len() as u64) + pairs
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        encode_varint(self.0.len() as u64, buf);
        for (k, v) in self.0.iter() {
            k.encode(buf)?;
            v.encode(buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let n =
            usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)?;
        if n > buf.remaining() {
            return Err(PackError::BufferShort);
        }
        let mut map = Map::default();
        for _ in 0..n {
            let k = K::decode(buf)?;
            if map.insert_cow(k, V::decode(buf)?).is_some() {
                return Err(PackError::InvalidFormat);
            }
        }
        Ok(Self(map))
    }
}

impl<K> Pack for RelocatedSet<K>
where
    K: Hash + Eq + Clone + Pack,
{
    fn encoded_len(&self) -> usize {
        relocated_set_len(self.0.len(), self.0.iter())
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        relocated_set_encode(self.0.len(), self.0.iter(), buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let n =
            usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)?;
        if n > buf.remaining() {
            return Err(PackError::BufferShort);
        }
        let mut set = Set::default();
        for _ in 0..n {
            if set.insert_cow(K::decode(buf)?) {
                return Err(PackError::InvalidFormat);
            }
        }
        Ok(Self(set))
    }
}

#[cfg(test)]
#[path = "shared_map_test.rs"]
mod test;
