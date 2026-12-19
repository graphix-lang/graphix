//! Immutable reference-counted pointers ([`TypArc`], [`TypSlice`]) for acyclic
//! type ASTs, backed by [`triomphe::Arc`] / [`triomphe::ThinArc`] with an O(1)
//! [`TypeFlags`] summary header.

use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, encode_varint, varint_len};
use smallvec::SmallVec;
use std::{
    borrow::Borrow,
    cmp::Ordering,
    fmt::{self, Debug, Display},
    hash::{Hash, Hasher},
    ops::{BitOr, BitOrAssign, Deref},
};
use triomphe::{Arc, HeaderWithLength, ThinArc};

/// Bitmask summarizing which non-ground variable / provenance variants appear
/// anywhere structurally inside a [`crate::typ::Type`] allocation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[repr(transparent)]
pub struct TypeFlags(u8);

impl TypeFlags {
    pub const EMPTY: Self = Self(0);
    pub const TVAR: Self = Self(1 << 0);
    pub const SCHEME: Self = Self(1 << 1);
    pub const RIGID: Self = Self(1 << 2);
    pub const PARAM: Self = Self(1 << 3);
    pub const SETTLED: Self = Self(1 << 4);
    pub const LOCAL: Self = Self(1 << 5);
    pub const RIGID_LOCAL: Self = Self(1 << 6);

    #[inline]
    pub const fn is_empty(self) -> bool {
        self.0 == 0
    }

    #[inline]
    pub const fn contains(self, other: Self) -> bool {
        (self.0 & other.0) == other.0
    }

    #[inline]
    pub const fn intersects(self, other: Self) -> bool {
        (self.0 & other.0) != 0
    }

    #[inline]
    pub const fn union(self, other: Self) -> Self {
        Self(self.0 | other.0)
    }

    #[inline]
    pub const fn without(self, other: Self) -> Self {
        Self(self.0 & !other.0)
    }
}

impl BitOr for TypeFlags {
    type Output = Self;

    #[inline]
    fn bitor(self, rhs: Self) -> Self {
        Self(self.0 | rhs.0)
    }
}

impl BitOrAssign for TypeFlags {
    #[inline]
    fn bitor_assign(&mut self, rhs: Self) {
        self.0 |= rhs.0;
    }
}

/// Computes the structural [`TypeFlags`] summary of a type node or field.
pub trait HasTypeFlags {
    fn type_flags(&self) -> TypeFlags;
}

#[repr(C)]
struct Flagged<T> {
    value: T,
    flags: TypeFlags,
}

/// 8-byte reference-counted pointer carrying an O(1) [`TypeFlags`] summary.
#[repr(transparent)]
pub struct TypArc<T>(Arc<Flagged<T>>);

#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<TypArc<usize>>() == 8);

impl<T> TypArc<T> {
    #[inline]
    pub fn new(value: T) -> Self
    where
        T: HasTypeFlags,
    {
        let flags = value.type_flags();
        Self(Arc::new(Flagged { value, flags }))
    }

    #[inline]
    pub fn flags(&self) -> TypeFlags {
        self.0.flags
    }

    #[inline]
    pub fn ptr_eq(this: &Self, other: &Self) -> bool {
        Arc::ptr_eq(&this.0, &other.0)
    }

    #[inline]
    pub fn as_ptr(this: &Self) -> *const T {
        &this.0.value as *const T
    }

    #[inline]
    pub fn strong_count(this: &Self) -> usize {
        Arc::count(&this.0)
    }

    #[inline]
    pub fn is_unique(&self) -> bool {
        Arc::is_unique(&self.0)
    }
}

impl<T> Clone for TypArc<T> {
    #[inline]
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T> Deref for TypArc<T> {
    type Target = T;

    #[inline]
    fn deref(&self) -> &T {
        &self.0.value
    }
}

impl<T> AsRef<T> for TypArc<T> {
    #[inline]
    fn as_ref(&self) -> &T {
        &self.0.value
    }
}

impl<T> Borrow<T> for TypArc<T> {
    #[inline]
    fn borrow(&self) -> &T {
        &self.0.value
    }
}

impl<T: Default + HasTypeFlags> Default for TypArc<T> {
    #[inline]
    fn default() -> Self {
        Self::new(T::default())
    }
}

impl<T: Debug> Debug for TypArc<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Debug::fmt(&self.0.value, f)
    }
}

impl<T: Display> Display for TypArc<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Display::fmt(&self.0.value, f)
    }
}

impl<T> fmt::Pointer for TypArc<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Pointer::fmt(&Self::as_ptr(self), f)
    }
}

impl<T: PartialEq> PartialEq for TypArc<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.0.value == other.0.value
    }
}

impl<T: Eq> Eq for TypArc<T> {}

impl<T: PartialOrd> PartialOrd for TypArc<T> {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        self.0.value.partial_cmp(&other.0.value)
    }
}

impl<T: Ord> Ord for TypArc<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        self.0.value.cmp(&other.0.value)
    }
}

impl<T: Hash> Hash for TypArc<T> {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.value.hash(state)
    }
}

impl<T: HasTypeFlags> From<T> for TypArc<T> {
    #[inline]
    fn from(value: T) -> Self {
        Self::new(value)
    }
}

impl<T: HasTypeFlags> From<Box<T>> for TypArc<T> {
    #[inline]
    fn from(b: Box<T>) -> Self {
        Self::new(*b)
    }
}

impl<T: Pack + HasTypeFlags> Pack for TypArc<T> {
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
// TypSlice
// ---------------------------------------------------------------------------

/// 8-byte reference-counted slice backed by [`ThinArc`] carrying an O(1)
/// [`TypeFlags`] summary in its header.
#[repr(transparent)]
pub struct TypSlice<T>(ThinArc<TypeFlags, T>);

#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<TypSlice<usize>>() == 8);

impl<T> TypSlice<T> {
    #[inline]
    pub fn flags(&self) -> TypeFlags {
        self.0.header.header
    }

    #[inline]
    pub fn ptr_eq(this: &Self, other: &Self) -> bool {
        std::ptr::eq(this.0.as_ptr(), other.0.as_ptr())
    }

    #[inline]
    pub fn as_slice_ptr(this: &Self) -> *const [T] {
        &this.0.slice as *const [T]
    }

    #[inline]
    pub fn strong_count(this: &Self) -> usize {
        ThinArc::strong_count(&this.0)
    }

    #[inline]
    pub fn is_unique(&self) -> bool {
        Self::strong_count(self) == 1
    }

    #[inline]
    pub fn from_exact_iter<I>(items: I) -> Self
    where
        T: HasTypeFlags,
        I: ExactSizeIterator<Item = T>,
    {
        let mut flags = TypeFlags::EMPTY;
        let mut arc = Arc::from_header_and_iter(
            HeaderWithLength::new(TypeFlags::EMPTY, items.len()),
            items.map(|x| {
                flags |= x.type_flags();
                x
            }),
        );
        Arc::get_mut(&mut arc).expect("fresh Arc is unique").header.header = flags;
        Self(Arc::into_thin(arc))
    }
}

impl<T> Clone for TypSlice<T> {
    #[inline]
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T> Deref for TypSlice<T> {
    type Target = [T];

    #[inline]
    fn deref(&self) -> &[T] {
        &self.0.slice
    }
}

impl<T> AsRef<[T]> for TypSlice<T> {
    #[inline]
    fn as_ref(&self) -> &[T] {
        &self.0.slice
    }
}

impl<T> Borrow<[T]> for TypSlice<T> {
    #[inline]
    fn borrow(&self) -> &[T] {
        &self.0.slice
    }
}

impl<T: HasTypeFlags> Default for TypSlice<T> {
    #[inline]
    fn default() -> Self {
        Self(ThinArc::from_header_and_iter(TypeFlags::EMPTY, std::iter::empty()))
    }
}

impl<T: Debug> Debug for TypSlice<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Debug::fmt(&**self, f)
    }
}

impl<T: PartialEq> PartialEq for TypSlice<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        **self == **other
    }
}

impl<T: Eq> Eq for TypSlice<T> {}

impl<T: PartialOrd> PartialOrd for TypSlice<T> {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        (**self).partial_cmp(&**other)
    }
}

impl<T: Ord> Ord for TypSlice<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> Ordering {
        (**self).cmp(&**other)
    }
}

impl<T: Hash> Hash for TypSlice<T> {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        (**self).hash(state)
    }
}

impl<T: HasTypeFlags, const N: usize> From<[T; N]> for TypSlice<T> {
    #[inline]
    fn from(v: [T; N]) -> Self {
        let mut flags = TypeFlags::EMPTY;
        for x in &v {
            flags |= x.type_flags();
        }
        Self(ThinArc::from_header_and_iter(flags, v.into_iter()))
    }
}

impl<T: Clone + HasTypeFlags> From<&[T]> for TypSlice<T> {
    #[inline]
    fn from(slice: &[T]) -> Self {
        let mut flags = TypeFlags::EMPTY;
        for x in slice {
            flags |= x.type_flags();
        }
        Self(ThinArc::from_header_and_iter(flags, slice.iter().cloned()))
    }
}

impl<T: HasTypeFlags> From<Vec<T>> for TypSlice<T> {
    #[inline]
    fn from(v: Vec<T>) -> Self {
        let mut flags = TypeFlags::EMPTY;
        for x in &v {
            flags |= x.type_flags();
        }
        Self(ThinArc::from_header_and_iter(flags, v.into_iter()))
    }
}

impl<T: HasTypeFlags> FromIterator<T> for TypSlice<T> {
    #[inline]
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        let buf: SmallVec<[T; 8]> = iter.into_iter().collect();
        let mut flags = TypeFlags::EMPTY;
        for x in &buf {
            flags |= x.type_flags();
        }
        Self(ThinArc::from_header_and_iter(flags, buf.into_iter()))
    }
}

impl<T: Pack + HasTypeFlags> Pack for TypSlice<T> {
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
