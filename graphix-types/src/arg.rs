//! What the Rust side of a builtin reads of its Graphix signature.
//!
//! A package's build writes a `sig` module from its `.gx` and `.gxi`
//! (`graphix_ast_pack`), a submodule a builtin: its parameters by name,
//! and the [`kind`] of each one's type and of its result's. [`Arg`] and
//! [`Ret`] say which Rust types read and answer a kind, so a Rust
//! function that disagrees with its Graphix signature does not build.

use crate::typ::Type;
use arcstr::ArcStr;
use chrono::{DateTime, Utc};
use compact_str::{CompactString, format_compact};
use netidx_value::{Map, PBytes, Typ, ValArray, Value};
use rust_decimal::Decimal;
use smallvec::SmallVec;
use std::time::Duration;

/// The kinds of Graphix types: the one `Value` variant a type's values
/// have, [`Nullable`](kind::Nullable) of one, or [`Any`](kind::Any).
pub mod kind {
    use std::marker::PhantomData;

    macro_rules! kinds {
        ($($(#[$doc:meta])* $name:ident),+ $(,)?) => {$(
            $(#[$doc])*
            pub struct $name;
        )+};
    }

    kinds!(
        /// A type the build names no one variant for: a type variable, a
        /// union, a struct, a named type.
        Any,
        Bool,
        U8,
        I8,
        U16,
        I16,
        U32,
        V32,
        I32,
        Z32,
        U64,
        V64,
        I64,
        Z64,
        F32,
        F64,
        Decimal,
        DateTime,
        Duration,
        String,
        Bytes,
        Array,
        Map,
    );

    /// `[T, null]`, `T` of kind `K`.
    pub struct Nullable<K>(PhantomData<K>);
}

/// A Rust type that reads an argument whose Graphix type has kind `K`.
/// `&Value` reads every kind.
pub trait Arg<'a, K>: Sized {
    /// None where `v` is not of the kind: the signature a builtin is
    /// bound under is trusted, so only a binding it was not built from
    /// answers it.
    fn arg(v: &'a Value) -> Option<Self>;
}

/// A Rust type that is a value of a Graphix type of kind `K`. `Value`
/// is one of every kind.
pub trait Answer<K> {
    fn answer(self) -> Value;
}

/// A Rust type a builtin answers where its Graphix result has kind `K`:
/// an [`Answer`], or `Option<Value>`, whose `None` is no answer this
/// cycle.
pub trait Ret<K> {
    fn ret(self) -> Option<Value>;
}

impl<'a, K> Arg<'a, K> for &'a Value {
    fn arg(v: &'a Value) -> Option<Self> {
        Some(v)
    }
}

/// An argument cloned: what a builtin's task keeps past the call.
impl<'a, K> Arg<'a, K> for Value {
    fn arg(v: &'a Value) -> Option<Self> {
        Some(v.clone())
    }
}

impl<K> Answer<K> for Value {
    fn answer(self) -> Value {
        self
    }
}

impl<K> Ret<K> for Value {
    fn ret(self) -> Option<Value> {
        Some(self)
    }
}

impl<K> Ret<K> for Option<Value> {
    fn ret(self) -> Option<Value> {
        self
    }
}

impl<'a, K, T: Arg<'a, K>> Arg<'a, kind::Nullable<K>> for Option<T> {
    fn arg(v: &'a Value) -> Option<Self> {
        match v {
            Value::Null => Some(None),
            v => T::arg(v).map(Some),
        }
    }
}

macro_rules! copied {
    ($($kind:ident($t:ty) = $variant:ident),+ $(,)?) => {$(
        impl<'a> Arg<'a, kind::$kind> for $t {
            fn arg(v: &'a Value) -> Option<Self> {
                match v {
                    Value::$variant(x) => Some(*x),
                    _ => None,
                }
            }
        }

        impl Answer<kind::$kind> for $t {
            fn answer(self) -> Value {
                Value::$variant(self)
            }
        }

        impl Ret<kind::$kind> for $t {
            fn ret(self) -> Option<Value> {
                Some(Value::$variant(self))
            }
        }
    )+};
}

copied!(
    Bool(bool) = Bool,
    U8(u8) = U8,
    I8(i8) = I8,
    U16(u16) = U16,
    I16(i16) = I16,
    U32(u32) = U32,
    V32(u32) = V32,
    I32(i32) = I32,
    Z32(i32) = Z32,
    U64(u64) = U64,
    V64(u64) = V64,
    I64(i64) = I64,
    Z64(i64) = Z64,
    F32(f32) = F32,
    F64(f64) = F64,
);

macro_rules! boxed {
    ($($kind:ident($t:ty) = $variant:ident),+ $(,)?) => {$(
        impl<'a> Arg<'a, kind::$kind> for $t {
            fn arg(v: &'a Value) -> Option<Self> {
                match v {
                    Value::$variant(x) => Some(**x),
                    _ => None,
                }
            }
        }

        impl Answer<kind::$kind> for $t {
            fn answer(self) -> Value {
                Value::from(self)
            }
        }

        impl Ret<kind::$kind> for $t {
            fn ret(self) -> Option<Value> {
                Some(Value::from(self))
            }
        }
    )+};
}

boxed!(Decimal(Decimal) = Decimal, DateTime(DateTime<Utc>) = DateTime, Duration(Duration) = Duration);

macro_rules! shared {
    ($($kind:ident($t:ty) = $variant:ident),+ $(,)?) => {$(
        impl<'a> Arg<'a, kind::$kind> for &'a $t {
            fn arg(v: &'a Value) -> Option<Self> {
                match v {
                    Value::$variant(x) => Some(x),
                    _ => None,
                }
            }
        }

        impl<'a> Arg<'a, kind::$kind> for $t {
            fn arg(v: &'a Value) -> Option<Self> {
                match v {
                    Value::$variant(x) => Some(x.clone()),
                    _ => None,
                }
            }
        }

        impl Answer<kind::$kind> for $t {
            fn answer(self) -> Value {
                Value::$variant(self)
            }
        }

        impl Ret<kind::$kind> for $t {
            fn ret(self) -> Option<Value> {
                Some(Value::$variant(self))
            }
        }
    )+};
}

shared!(
    String(ArcStr) = String,
    Bytes(PBytes) = Bytes,
    Array(ValArray) = Array,
    Map(Map) = Map
);

impl<'a> Arg<'a, kind::String> for &'a str {
    fn arg(v: &'a Value) -> Option<Self> {
        match v {
            Value::String(s) => Some(s),
            _ => None,
        }
    }
}

impl<'a> Arg<'a, kind::Bytes> for &'a [u8] {
    fn arg(v: &'a Value) -> Option<Self> {
        match v {
            Value::Bytes(b) => Some(b),
            _ => None,
        }
    }
}

impl<'a> Arg<'a, kind::Array> for &'a [Value] {
    fn arg(v: &'a Value) -> Option<Self> {
        match v {
            Value::Array(a) => Some(a),
            _ => None,
        }
    }
}

/// What a builtin's generated `Args` holds for a parameter, read as the
/// Rust type `T` its function takes: one argument, by [`Arg`], or the
/// variadic arguments, as they stand.
pub trait Slot<'a, K, T> {
    fn read(self) -> Option<T>;
}

impl<'a, K, T: Arg<'a, K>> Slot<'a, K, T> for &'a Value {
    fn read(self) -> Option<T> {
        T::arg(self)
    }
}

impl<'a, K> Slot<'a, K, &'a [Value]> for &'a [Value] {
    fn read(self) -> Option<&'a [Value]> {
        Some(self)
    }
}

/// A call gave a builtin another number of arguments than the signature
/// its package was built from takes.
#[cold]
#[inline(never)]
pub fn arity(name: &str, takes: usize, variadic: bool, given: usize) -> ! {
    let least = if variadic { "at least " } else { "" };
    panic!(
        "builtin {name} takes {least}{takes} arguments and was called with {given}: \
         it is bound under a signature its package was not built from"
    )
}

fn variant(t: Typ) -> Option<&'static str> {
    Some(match t {
        Typ::Bool => "Bool",
        Typ::U8 => "U8",
        Typ::I8 => "I8",
        Typ::U16 => "U16",
        Typ::I16 => "I16",
        Typ::U32 => "U32",
        Typ::V32 => "V32",
        Typ::I32 => "I32",
        Typ::Z32 => "Z32",
        Typ::U64 => "U64",
        Typ::V64 => "V64",
        Typ::I64 => "I64",
        Typ::Z64 => "Z64",
        Typ::F32 => "F32",
        Typ::F64 => "F64",
        Typ::Decimal => "Decimal",
        Typ::DateTime => "DateTime",
        Typ::Duration => "Duration",
        Typ::String => "String",
        Typ::Bytes => "Bytes",
        Typ::Array => "Array",
        Typ::Map => "Map",
        Typ::Null | Typ::Error | Typ::Abstract => return None,
    })
}

fn members(typ: &Type, null: &mut bool, out: &mut SmallVec<[Option<&'static str>; 4]>) {
    match typ {
        Type::Primitive(p) => p.iter().for_each(|t| match t {
            Typ::Null => *null = true,
            t => out.push(variant(t)),
        }),
        Type::Set(ts) => ts.iter().for_each(|t| members(t, null, out)),
        Type::Array(_) => out.push(Some("Array")),
        Type::Map(_) => out.push(Some("Map")),
        _ => out.push(None),
    }
}

/// The [`kind`] of a type as written, as a path under `kinds`: what a
/// generated `sig` module names it by.
pub fn kind_path(kinds: &str, typ: &Type) -> CompactString {
    let (mut null, mut out) = (false, SmallVec::new());
    members(typ, &mut null, &mut out);
    match (&out[..], null) {
        ([Some(k)], false) => format_compact!("{kinds}::{k}"),
        ([Some(k)], true) => format_compact!("{kinds}::Nullable<{kinds}::{k}>"),
        _ => format_compact!("{kinds}::Any"),
    }
}
