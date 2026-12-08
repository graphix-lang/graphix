//! Thread-safe cycle-collecting shared pointers ([`Gc`], [`GcSlice`]), backed by
//! [`trashpit`].

use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, encode_varint, varint_len};
use std::{
    borrow::Borrow,
    cmp::Ordering,
    fmt::{self, Debug, Display},
    hash::{Hash, Hasher},
    ops::Deref,
};
pub use trashpit::{
    GcMutex, GcMutexGuard, GcOnceLock, GcRwLock, GcRwLockReadGuard, GcRwLockWriteGuard,
    Trace, TraceAbort, TraceResult, Visitor, collect, set_collect_threshold,
};

/// Thread-safe 8-byte cycle-collecting shared pointer with `Arc`-compatible
/// formatting, ordering, hashing, and `Pack` codecs.
#[repr(transparent)]
pub struct Gc<T: Trace + 'static>(trashpit::Gc<T>);

unsafe impl<T: Trace + Send + Sync + 'static> Send for Gc<T> {}
unsafe impl<T: Trace + Send + Sync + 'static> Sync for Gc<T> {}

impl<T: Trace + 'static> Gc<T> {
    #[inline]
    pub fn new(value: T) -> Self
    where
        T: Send + Sync,
    {
        Self(trashpit::Gc::new(value))
    }

    #[inline]
    pub fn ptr_eq(this: &Self, other: &Self) -> bool {
        trashpit::Gc::ptr_eq(&this.0, &other.0)
    }

    #[inline]
    pub fn as_ptr(this: &Self) -> *const T {
        trashpit::Gc::as_ptr(&this.0)
    }

    #[inline]
    pub fn strong_count(this: &Self) -> usize {
        trashpit::Gc::strong_count(&this.0)
    }

    #[inline]
    pub fn is_unique(&self) -> bool {
        Self::strong_count(self) == 1
    }

    #[inline]
    pub fn is_acyclic(this: &Self) -> bool {
        trashpit::Gc::is_acyclic(&this.0)
    }

    #[inline]
    pub fn get_mut(this: &mut Self) -> Option<&mut T> {
        trashpit::Gc::get_mut(&mut this.0)
    }

    #[inline]
    pub fn refresh_acyclic(this: &mut Self) {
        trashpit::Gc::refresh_acyclic(&mut this.0)
    }
}

impl<T: Trace + Clone + Send + Sync + 'static> Gc<T> {
    #[inline]
    pub fn make_mut(this: &mut Self) -> &mut T {
        trashpit::Gc::make_mut(&mut this.0)
    }
}

unsafe impl<T: Trace + 'static> Trace for Gc<T> {
    const MAY_CYCLE: bool = T::MAY_CYCLE;

    #[inline]
    fn is_acyclic(&self) -> bool {
        self.0.is_acyclic()
    }

    #[inline]
    fn trace(&self, visitor: &mut Visitor<'_>) -> TraceResult {
        self.0.trace(visitor)
    }
}

impl<T: Trace + 'static> Clone for Gc<T> {
    #[inline]
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T: Trace + 'static> Deref for Gc<T> {
    type Target = T;

    #[inline]
    fn deref(&self) -> &T {
        &self.0
    }
}

impl<T: Trace + 'static> AsRef<T> for Gc<T> {
    #[inline]
    fn as_ref(&self) -> &T {
        &self.0
    }
}

impl<T: Trace + 'static> Borrow<T> for Gc<T> {
    #[inline]
    fn borrow(&self) -> &T {
        &self.0
    }
}

impl<T: Trace + Default + Send + Sync + 'static> Default for Gc<T> {
    #[inline]
    fn default() -> Self {
        Self::new(T::default())
    }
}

impl<T: Trace + Debug + 'static> Debug for Gc<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Debug::fmt(&*self.0, f)
    }
}

impl<T: Trace + Display + 'static> Display for Gc<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Display::fmt(&*self.0, f)
    }
}

impl<T: Trace + 'static> fmt::Pointer for Gc<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Pointer::fmt(&self.0, f)
    }
}

impl<T: Trace + PartialEq + 'static> PartialEq for Gc<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        *self.0 == *other.0
    }
}

impl<T: Trace + Eq + 'static> Eq for Gc<T> {}

impl<T: Trace + PartialOrd + 'static> PartialOrd for Gc<T> {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        (*self.0).partial_cmp(&*other.0)
    }
}

impl<T: Trace + Ord + 'static> Ord for Gc<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        (*self.0).cmp(&*other.0)
    }
}

impl<T: Trace + Hash + 'static> Hash for Gc<T> {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        (*self.0).hash(state)
    }
}

impl<T: Trace + Send + Sync + 'static> From<T> for Gc<T> {
    #[inline]
    fn from(value: T) -> Self {
        Self::new(value)
    }
}

impl<T: Trace + Send + Sync + 'static> From<Box<T>> for Gc<T> {
    #[inline]
    fn from(b: Box<T>) -> Self {
        Self::new(*b)
    }
}

impl<T: Pack + Trace + Send + Sync + 'static> Pack for Gc<T> {
    fn encoded_len(&self) -> usize {
        Pack::encoded_len(&**self)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        Pack::encode(&**self, buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(Self::new(Pack::decode(buf)?))
    }
}

// ---------------------------------------------------------------------------
// GcSlice
// ---------------------------------------------------------------------------

/// Single-word (8-byte) cycle-collected slice backed by [`trashpit::GcSlice`].
#[repr(transparent)]
pub struct GcSlice<T: Trace + 'static>(trashpit::GcSlice<T>);

unsafe impl<T: Trace + Send + Sync + 'static> Send for GcSlice<T> {}
unsafe impl<T: Trace + Send + Sync + 'static> Sync for GcSlice<T> {}

impl<T: Trace + 'static> GcSlice<T> {
    #[inline]
    pub fn ptr_eq(this: &Self, other: &Self) -> bool {
        trashpit::ThinGc::ptr_eq(&this.0, &other.0)
    }

    #[inline]
    pub fn as_slice_ptr(this: &Self) -> *const [T] {
        this.0.slice() as *const [T]
    }

    #[inline]
    pub fn strong_count(this: &Self) -> usize {
        trashpit::ThinGc::strong_count(&this.0)
    }

    #[inline]
    pub fn is_unique(&self) -> bool {
        Self::strong_count(self) == 1
    }

    #[inline]
    pub fn is_acyclic(this: &Self) -> bool {
        trashpit::ThinGc::is_acyclic(&this.0)
    }

    #[inline]
    pub fn from_exact_iter<I>(items: I) -> Self
    where
        T: Send + Sync,
        I: ExactSizeIterator<Item = T>,
    {
        Self(trashpit::ThinGc::from_header_and_iter((), items))
    }
}

unsafe impl<T: Trace + 'static> Trace for GcSlice<T> {
    const MAY_CYCLE: bool = T::MAY_CYCLE;

    #[inline]
    fn is_acyclic(&self) -> bool {
        self.0.is_acyclic()
    }

    #[inline]
    fn trace(&self, visitor: &mut Visitor<'_>) -> TraceResult {
        self.0.trace(visitor)
    }
}

impl<T: Trace + 'static> Clone for GcSlice<T> {
    #[inline]
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T: Trace + 'static> Deref for GcSlice<T> {
    type Target = [T];

    #[inline]
    fn deref(&self) -> &[T] {
        self.0.slice()
    }
}

impl<T: Trace + 'static> AsRef<[T]> for GcSlice<T> {
    #[inline]
    fn as_ref(&self) -> &[T] {
        self.0.slice()
    }
}

impl<T: Trace + 'static> Borrow<[T]> for GcSlice<T> {
    #[inline]
    fn borrow(&self) -> &[T] {
        self.0.slice()
    }
}

impl<T: Trace + Send + Sync + 'static> Default for GcSlice<T> {
    #[inline]
    fn default() -> Self {
        Self::from_exact_iter(std::iter::empty())
    }
}

impl<T: Trace + Debug + 'static> Debug for GcSlice<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Debug::fmt(&**self, f)
    }
}

impl<T: Trace + PartialEq + 'static> PartialEq for GcSlice<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        **self == **other
    }
}

impl<T: Trace + Eq + 'static> Eq for GcSlice<T> {}

impl<T: Trace + PartialOrd + 'static> PartialOrd for GcSlice<T> {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        (**self).partial_cmp(&**other)
    }
}

impl<T: Trace + Ord + 'static> Ord for GcSlice<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        (**self).cmp(&**other)
    }
}

impl<T: Trace + Hash + 'static> Hash for GcSlice<T> {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        (**self).hash(state)
    }
}

impl<T: Trace + Send + Sync + 'static, const N: usize> From<[T; N]> for GcSlice<T> {
    #[inline]
    fn from(v: [T; N]) -> Self {
        Self(trashpit::ThinGc::from(v))
    }
}

impl<T: Trace + Clone + Send + Sync + 'static> From<&[T]> for GcSlice<T> {
    #[inline]
    fn from(slice: &[T]) -> Self {
        Self(trashpit::ThinGc::from(slice))
    }
}

impl<T: Trace + Send + Sync + 'static> From<Vec<T>> for GcSlice<T> {
    #[inline]
    fn from(v: Vec<T>) -> Self {
        Self(trashpit::ThinGc::from(v))
    }
}

impl<T: Trace + Send + Sync + 'static> FromIterator<T> for GcSlice<T> {
    #[inline]
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        Self(trashpit::ThinGc::from_iter(iter))
    }
}

impl<T: Pack + Trace + Send + Sync + 'static> Pack for GcSlice<T> {
    fn encoded_len(&self) -> usize {
        self.iter().fold(varint_len(self.len() as u64), |len, t| {
            len + <T as Pack>::encoded_len(t)
        })
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        encode_varint(self.len() as u64, buf);
        for t in &**self {
            <T as Pack>::encode(t, buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let v = <Vec<T> as Pack>::decode(buf)?;
        Ok(Self::from(v))
    }
}
