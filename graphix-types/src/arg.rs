//! What the Rust side of a builtin reads of its Graphix signature.
//!
//! A package's build writes a `sig` module from its `.gx` and `.gxi`
//! (`graphix_ast_pack`), a submodule a builtin: its parameters by name,
//! and the [`kind`] of each one's type and of its result's. [`Arg`] and
//! [`Ret`] say which Rust types read and answer a kind in place, so a
//! Rust function that disagrees with its Graphix signature does not
//! build; a type of the author's own reads what has parts by `FromValue`
//! ([`Read`], [`Casts`]), and the Rust type behind an abstract Graphix
//! type reads its values ([`held`]).

use crate::{expr::LambdaExpr, typ::Type};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use chrono::{DateTime, Utc};
use compact_str::{CompactString, format_compact};
use netidx_value::{FromValue, Map, PBytes, Typ, ValArray, Value};
use rust_decimal::Decimal;
use smallvec::SmallVec;
use std::{
    any::{Any, type_name},
    cell::Cell,
    fmt,
    marker::PhantomData,
    result,
    time::Duration,
};

/// The kinds of Graphix types: the one `Value` variant a type's values
/// have, [`Nullable`](kind::Nullable) of one, [`Result`](kind::Result)
/// of one, or [`Any`](kind::Any).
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
        Null,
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

    /// `[T, null]` or `Option<T>`, `T` of kind `K`.
    pub struct Nullable<K>(PhantomData<K>);

    /// `Result<T, E>` or `[T, Error<E>]`, `T` of kind `K`.
    pub struct Result<K>(PhantomData<K>);
}

/// A Rust type that reads an argument whose Graphix type has kind `K`.
/// `&Value` reads every kind.
pub trait Arg<'a, K>: Sized {
    /// Whether this type reads only some values of the kind, by a test
    /// of its own: an abstract type's handle, among the values of `Any`.
    /// No build checks that test against the Graphix type, so a value it
    /// does not read is a builtin that disagrees with its own signature,
    /// and [`ReadExact`] panics.
    const PARTIAL: bool = false;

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

impl<'a> Arg<'a, kind::Null> for () {
    fn arg(v: &'a Value) -> Option<Self> {
        match v {
            Value::Null => Some(()),
            _ => None,
        }
    }
}

impl Answer<kind::Null> for () {
    fn answer(self) -> Value {
        Value::Null
    }
}

impl Ret<kind::Null> for () {
    fn ret(self) -> Option<Value> {
        Some(Value::Null)
    }
}

impl<'a, K, T: Arg<'a, K>> Arg<'a, kind::Nullable<K>> for Option<T> {
    const PARTIAL: bool = T::PARTIAL;

    fn arg(v: &'a Value) -> Option<Self> {
        match v {
            Value::Null => Some(None),
            v => T::arg(v).map(Some),
        }
    }
}

impl<K, T: Answer<K>> Answer<kind::Nullable<K>> for Option<T> {
    fn answer(self) -> Value {
        match self {
            Some(v) => v.answer(),
            None => Value::Null,
        }
    }
}

/// An error payload as a Graphix error value: a `Value::Error` stays as
/// it is (`err!`/`errf!`), and any other value (a derived `IntoValue`
/// enum or struct) is wrapped as `Value::Error`.
fn error_value(v: Value) -> Value {
    match v {
        e @ Value::Error(_) => e,
        v => Value::Error(v.into()),
    }
}

impl<K, T: Answer<K>, E: Into<Value>> Answer<kind::Result<K>> for result::Result<T, E> {
    fn answer(self) -> Value {
        match self {
            Ok(v) => v.answer(),
            Err(e) => error_value(e.into()),
        }
    }
}

impl<K, T: Answer<K>, E: Into<Value>> Ret<kind::Result<K>> for result::Result<T, E> {
    fn ret(self) -> Option<Value> {
        Some(self.answer())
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

/// The Rust type `T` behind an abstract Graphix type, where `v` is a
/// value of it: what `abstract_wrapper!` (graphix-package-core) reads a
/// handle parameter by.
pub fn held<T: Any + Send + Sync>(v: &Value) -> Option<&T> {
    match v {
        Value::Abstract(a) => a.downcast_ref::<T>(),
        _ => None,
    }
}

/// What `FromValue` answers: named here so that a macro's expansion in
/// another crate need not.
pub type Cast<T> = anyhow::Result<T>;

/// [`held`], cloned: a handle a builtin's task keeps.
pub fn held_owned<T: Any + Send + Sync + Clone>(v: &Value) -> Cast<T> {
    held::<T>(v).cloned().ok_or_else(|| anyhow::anyhow!("not a {}", type_name::<T>()))
}

/// The kinds a Rust type of the author's own may read by `FromValue` and
/// answer by `Into<Value>`: what has parts, or is none of the build's
/// own. A scalar is read as itself alone: a cast would turn one number
/// into another without a word.
pub trait Casts {}

impl Casts for kind::Any {}
impl Casts for kind::String {}
impl Casts for kind::Bytes {}
impl Casts for kind::Array {}
impl Casts for kind::Map {}
impl<K: Casts> Casts for kind::Nullable<K> {}

/// What a builtin's generated `Args` holds for a parameter (`&Value`, or
/// the variadic's `&[Value]`), to be read as the Rust type `T` its
/// function takes. `#[builtin]` calls `(&Read::new(..)).read(..)`, which
/// is [`ReadExact`]'s where `T` reads the kind `K` in place and
/// [`ReadCast`]'s otherwise: the reference decides, a type that is both
/// being read in place.
pub struct Read<S, K, T>(S, PhantomData<fn() -> (K, T)>);

impl<S, K, T> Read<S, K, T> {
    pub fn new(from: S) -> Self {
        Self(from, PhantomData)
    }
}

/// An argument read in place ([`Arg`]): `None` where it is not of the
/// kind. A [partial](Arg::PARTIAL) reader that does not read it panics,
/// as a cast that fails does.
pub trait ReadExact<T> {
    fn read(&self, builtin: &str, param: &str) -> Option<T>;
}

impl<'a, K, T: Arg<'a, K>> ReadExact<T> for Read<&'a Value, K, T> {
    fn read(&self, builtin: &str, param: &str) -> Option<T> {
        match T::arg(self.0) {
            None if T::PARTIAL => unread(builtin, param, self.0, None),
            t => t,
        }
    }
}

impl<'a, K> ReadExact<&'a [Value]> for Read<&'a [Value], K, &'a [Value]> {
    fn read(&self, _: &str, _: &str) -> Option<&'a [Value]> {
        Some(self.0)
    }
}

/// An argument cloned and converted by `FromValue`, for a kind that
/// [`Casts`]. The Graphix type is checked and the Rust type is the
/// author's reading of it, so one that does not convert is a builtin
/// that disagrees with its own signature: it panics, naming both.
pub trait ReadCast<T> {
    fn read(&self, builtin: &str, param: &str) -> Option<T>;
}

impl<'a, K: Casts, T: FromValue> ReadCast<T> for &Read<&'a Value, K, T> {
    fn read(&self, builtin: &str, param: &str) -> Option<T> {
        match T::from_value(self.0.clone()) {
            Ok(t) => Some(t),
            Err(e) => unread(builtin, param, self.0, Some(&e)),
        }
    }
}

#[cold]
#[inline(never)]
fn unread(builtin: &str, param: &str, v: &Value, why: Option<&anyhow::Error>) -> ! {
    let why = why.map(|e| format_compact!(" ({e:#})")).unwrap_or_default();
    panic!(
        "builtin {builtin}: its argument {param} is {v}, which the Rust type its \
         function takes for {param} does not read{why}: that type and the Graphix \
         type declared for {param} disagree"
    )
}

/// What a builtin's function answered, of the Rust type `T`, for a
/// result of kind `K`: [`RetExact`]'s or [`AnswerExact`]'s where `T`
/// answers the kind, else by `Into<Value>` where the kind [`Casts`], the
/// reference deciding as for [`Read`].
pub struct Wrote<K, T>(Cell<Option<T>>, PhantomData<fn() -> K>);

impl<K, T> Wrote<K, T> {
    pub fn new(answer: T) -> Self {
        Self(Cell::new(Some(answer)), PhantomData)
    }
}

pub trait RetExact {
    fn ret(&self) -> Option<Value>;
}

impl<K, T: Ret<K>> RetExact for Wrote<K, T> {
    fn ret(&self) -> Option<Value> {
        self.0.take()?.ret()
    }
}

pub trait RetCast {
    fn ret(&self) -> Option<Value>;
}

impl<K: Casts, T: Into<Value>> RetCast for &Wrote<K, T> {
    fn ret(&self) -> Option<Value> {
        self.0.take().map(Into::into)
    }
}

impl<K: Casts, T: Into<Value>, E: Into<Value>> RetCast
    for &Wrote<kind::Result<K>, result::Result<T, E>>
{
    fn ret(&self) -> Option<Value> {
        Some(match self.0.take()? {
            Ok(v) => v.into(),
            Err(e) => error_value(e.into()),
        })
    }
}

pub trait AnswerExact {
    fn answer(&self) -> Value;
}

impl<K, T: Answer<K>> AnswerExact for Wrote<K, T> {
    fn answer(&self) -> Value {
        self.0.take().map_or(Value::Null, Answer::answer)
    }
}

pub trait AnswerCast {
    fn answer(&self) -> Value;
}

impl<K: Casts, T: Into<Value>> AnswerCast for &Wrote<K, T> {
    fn answer(&self) -> Value {
        self.0.take().map_or(Value::Null, Into::into)
    }
}

impl<K: Casts, T: Into<Value>, E: Into<Value>> AnswerCast
    for &Wrote<kind::Result<K>, result::Result<T, E>>
{
    fn answer(&self) -> Value {
        match self.0.take() {
            Some(Ok(v)) => v.into(),
            Some(Err(e)) => error_value(e.into()),
            None => Value::Null,
        }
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

fn is_core_type<'a>(typ: &'a Type, name: &str, arity: usize) -> Option<&'a [Type]> {
    match typ {
        Type::Ref(r)
            if r.params.len() == arity
                && (r.name == [name] || r.name == ["core", name]) =>
        {
            Some(&r.params)
        }
        _ => None,
    }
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
        t => match is_core_type(t, "Option", 1) {
            Some([inner]) => {
                *null = true;
                members(inner, null, out);
            }
            _ => out.push(None),
        },
    }
}

fn val_kind_of(typ: &Type) -> ValKind {
    let (mut null, mut out) = (false, SmallVec::new());
    members(typ, &mut null, &mut out);
    match (&out[..], null) {
        ([Some(k)], false) => ValKind::One(k),
        ([Some(k)], true) => ValKind::Nullable(k),
        ([], true) => ValKind::One("Null"),
        _ => ValKind::Any,
    }
}

/// The non-error [`kind`] of a type: the one `Value` variant its values
/// have, [`Nullable`](Self::Nullable) of one, or [`Any`](Self::Any).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValKind {
    Any,
    /// The one `Value` variant the type's values have, by its name.
    One(&'static str),
    /// `[T, null]` or `Option<T>`, `T` of that one variant.
    Nullable(&'static str),
}

impl ValKind {
    fn path(self, kinds: &str) -> CompactString {
        match self {
            ValKind::Any => format_compact!("{kinds}::Any"),
            ValKind::One(k) => format_compact!("{kinds}::{k}"),
            ValKind::Nullable(k) => format_compact!("{kinds}::Nullable<{kinds}::{k}>"),
        }
    }

    fn expr(self, arg: &str) -> CompactString {
        match self {
            ValKind::Any => format_compact!("{arg}::ValKind::Any"),
            ValKind::One(k) => format_compact!("{arg}::ValKind::One(\"{k}\")"),
            ValKind::Nullable(k) => format_compact!("{arg}::ValKind::Nullable(\"{k}\")"),
        }
    }

    fn reads(self, bound: ValKind) -> bool {
        match (self, bound) {
            (ValKind::Any, _) => true,
            (ValKind::One(k), ValKind::One(b)) => k == b,
            (ValKind::Nullable(k), ValKind::One(b) | ValKind::Nullable(b)) => k == b,
            (ValKind::One(_), _) | (ValKind::Nullable(_), ValKind::Any) => false,
        }
    }

    fn answers(self, bound: ValKind) -> bool {
        match (self, bound) {
            (ValKind::Any, _) | (_, ValKind::Any) => true,
            (ValKind::One(k), ValKind::One(b) | ValKind::Nullable(b)) => k == b,
            (ValKind::Nullable(k), ValKind::Nullable(b)) => k == b,
            (ValKind::Nullable(_), ValKind::One(_)) => false,
        }
    }
}

impl fmt::Display for ValKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ValKind::Any => write!(f, "any type"),
            ValKind::One(k) => write!(f, "{}", k.to_ascii_lowercase()),
            ValKind::Nullable(k) => write!(f, "[{}, null]", k.to_ascii_lowercase()),
        }
    }
}

/// The [`kind`] of a type, as a value: what a package's build records of
/// each builtin ([`Built`]) and the compiler reads of a binding.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// A non-error type of kind `ValKind`.
    Value(ValKind),
    /// `Result<T, E>` or `[T, Error<E>]`, whose success type has this kind.
    Result(ValKind),
}

impl Kind {
    pub const ANY: Kind = Kind::Value(ValKind::Any);

    /// The kind of a type as written.
    pub fn of(typ: &Type) -> Self {
        if let Some([ok, _]) = is_core_type(typ, "Result", 2) {
            return Kind::Result(val_kind_of(ok));
        }
        if let Type::Set(ts) = typ {
            let (mut has_err, mut ok_count, mut null) = (false, 0usize, false);
            let mut out = SmallVec::new();
            let mut walk = |t: &Type| match t {
                Type::Error(_) => has_err = true,
                t => {
                    ok_count += 1;
                    members(t, &mut null, &mut out);
                }
            };
            fn split(ts: &[Type], f: &mut impl FnMut(&Type)) {
                for t in ts {
                    match t {
                        Type::Set(inner) => split(inner, f),
                        t => f(t),
                    }
                }
            }
            split(ts, &mut walk);
            if has_err && ok_count > 0 {
                let v = match (&out[..], null) {
                    ([Some(k)], false) => ValKind::One(k),
                    ([Some(k)], true) => ValKind::Nullable(k),
                    ([], true) => ValKind::One("Null"),
                    _ => ValKind::Any,
                };
                return Kind::Result(v);
            }
        }
        Kind::Value(val_kind_of(typ))
    }

    /// The kind as a type under the module `kinds`: what a generated
    /// `sig` module names a parameter's by.
    pub fn path(self, kinds: &str) -> CompactString {
        match self {
            Kind::Value(v) => v.path(kinds),
            Kind::Result(v) => format_compact!("{kinds}::Result<{}>", v.path(kinds)),
        }
    }

    /// The kind as an expression, where `arg` names this module.
    pub fn expr(self, arg: &str) -> CompactString {
        match self {
            Kind::Value(v) => format_compact!("{arg}::Kind::Value({})", v.expr(arg)),
            Kind::Result(v) => format_compact!("{arg}::Kind::Result({})", v.expr(arg)),
        }
    }

    /// Whether a reader built for this kind reads every value of a
    /// parameter bound with the kind `bound`.
    fn reads(self, bound: Kind) -> bool {
        match (self, bound) {
            (Kind::Value(ValKind::Any), _) => true,
            (Kind::Value(s), Kind::Value(b)) => s.reads(b),
            (Kind::Value(_), Kind::Result(_)) => false,
            (Kind::Result(s), Kind::Value(b) | Kind::Result(b)) => s.reads(b),
        }
    }

    /// Whether an answer built as this kind is a value of a result bound
    /// with the kind `bound`. One built as `Any` is a `Value` no build
    /// knows the kind of: the binding's word is taken for it.
    fn answers(self, bound: Kind) -> bool {
        match (self, bound) {
            (Kind::Value(ValKind::Any), _) | (_, Kind::Value(ValKind::Any)) => true,
            (Kind::Result(_), Kind::Value(_)) => false,
            (Kind::Value(s), Kind::Value(b) | Kind::Result(b)) => s.answers(b),
            (Kind::Result(s), Kind::Result(b)) => s.answers(b),
        }
    }
}

impl fmt::Display for Kind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Kind::Value(v) => write!(f, "{v}"),
            Kind::Result(v) => write!(f, "Result<{v}, _>"),
        }
    }
}

/// The parameter count a builtin takes: `params` fixed parameters,
/// and whether it accepts trailing variadic arguments.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Arity {
    pub params: usize,
    pub variadic: bool,
}

impl Arity {
    pub const fn fixed(params: usize) -> Self {
        Self { params, variadic: false }
    }

    pub const fn variadic(params: usize) -> Self {
        Self { params, variadic: true }
    }

    pub const fn matches(self, given: usize) -> bool {
        if self.variadic { given >= self.params } else { given == self.params }
    }

    pub fn matches_fn(self, typ: &crate::typ::FnType) -> bool {
        typ.args.len() == self.params && typ.vargs.is_some() == self.variadic
    }
}

/// The kinds a builtin's Rust side was built to read and to answer: its
/// parameters' in order, its variadic arguments', its result's. A
/// binding of the builtin under kinds these do not read is refused
/// ([`Built::admits`]), so what the package's build took for the
/// builtin's signature is what every binding of it has.
#[derive(Debug, Clone, Copy)]
pub struct Built {
    pub params: &'static [Kind],
    pub vargs: Option<Kind>,
    pub ret: Kind,
}

impl Built {
    pub const fn arity(&self) -> Arity {
        Arity { params: self.params.len(), variadic: self.vargs.is_some() }
    }
    /// Refuse the binding `l` of the builtin `name` where its Rust side
    /// would not read an argument the binding takes, or answers what the
    /// binding does not return.
    pub fn admits(&self, name: &str, l: &LambdaExpr) -> Result<()> {
        let bound = |t: Option<&Type>| t.map_or(Kind::ANY, Kind::of);
        let takes = |n: usize, variadic: bool| {
            let s = if n == 1 { "" } else { "s" };
            let more = if variadic { " and more" } else { "" };
            format_compact!("{n} parameter{s}{more}")
        };
        if l.args.len() != self.params.len() || l.vargs.is_some() != self.vargs.is_some()
        {
            bail!(
                "'{name} was built with {} and is bound here with {}: bind it with the \
                 parameters its package declares",
                takes(self.params.len(), self.vargs.is_some()),
                takes(l.args.len(), l.vargs.is_some())
            )
        }
        const WHY: &str = "its package's build read another declaration than this \
                           binding has (write the types on the binding)";
        for (i, (a, built)) in l.args.iter().zip(self.params).enumerate() {
            let b = bound(a.constraint.as_ref());
            if !built.reads(b) {
                let p = match a.pattern.single_bind() {
                    Some(p) => format_compact!("{p}"),
                    None => format_compact!("its argument {i}"),
                };
                bail!(
                    "'{name} was built to read {p} as {built} and is bound here with {p} of {b}: {WHY}"
                )
            }
        }
        if let (Some(built), Some(v)) = (self.vargs, &l.vargs) {
            let b = bound(v.as_ref());
            if !built.reads(b) {
                bail!(
                    "'{name} was built to read its variadic arguments as {built} and is bound here with them of {b}: {WHY}"
                )
            }
        }
        let b = bound(l.rtype.as_ref());
        if !self.ret.answers(b) {
            bail!(
                "'{name} was built to answer {} and is bound here returning {b}: {WHY}",
                self.ret
            )
        }
        Ok(())
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use netidx_value::ValArray;

    fn s(s: &str) -> Value {
        Value::String(ArcStr::from(s))
    }

    // What reads a kind in place is read in place, a wrong variant
    // answering nothing; a scalar is never cast.
    #[test]
    fn exact_reads_stand() {
        let v = s("a");
        let r: Option<&str> = (&Read::<_, kind::String, &str>::new(&v)).read("b", "p");
        assert_eq!(r, Some("a"));
        let n = Value::I64(3);
        let r: Option<&str> = (&Read::<_, kind::String, &str>::new(&n)).read("b", "p");
        assert_eq!(r, None);
        let r: Option<i64> = (&Read::<_, kind::I64, i64>::new(&n)).read("b", "p");
        assert_eq!(r, Some(3));
        let rest = [n.clone(), v.clone()];
        let r: Option<&[Value]> =
            (&Read::<_, kind::Any, &[Value]>::new(&rest[..])).read("b", "args");
        assert_eq!(r.map(|r| r.len()), Some(2));
    }

    // What has parts is read by `FromValue` where no reader in place
    // takes the Rust type, and answered by `Into<Value>`.
    #[test]
    fn casts_read_what_has_parts() {
        let a = Value::Array(ValArray::from_iter_exact(
            [Value::I64(1), Value::I64(2)].into_iter(),
        ));
        let r: Option<Vec<i64>> =
            (&Read::<_, kind::Array, Vec<i64>>::new(&a)).read("b", "xs");
        assert_eq!(r, Some(vec![1, 2]));
        let v = s("a");
        let r: Option<String> =
            (&Read::<_, kind::String, String>::new(&v)).read("b", "p");
        assert_eq!(r.as_deref(), Some("a"));
        let null = Value::Null;
        let r: Option<Option<String>> =
            (&Read::<_, kind::Any, Option<String>>::new(&null)).read("b", "p");
        assert_eq!(r, Some(None));
        assert_eq!((&Wrote::<kind::Array, _>::new(vec![1i64, 2])).ret(), Some(a.clone()));
        assert_eq!((&Wrote::<kind::I64, _>::new(3i64)).ret(), Some(Value::I64(3)));
        assert_eq!((&Wrote::<kind::Any, Option<Value>>::new(None)).ret(), None);
        assert_eq!((&Wrote::<kind::Array, _>::new(vec![1i64, 2])).answer(), a);
    }

    #[test]
    #[should_panic(expected = "builtin b: its argument xs is \"a\"")]
    fn a_cast_that_fails_panics() {
        let v = s("a");
        let _: Option<Vec<i64>> =
            (&Read::<_, kind::Array, Vec<i64>>::new(&v)).read("b", "xs");
    }

    #[test]
    fn result_and_null_answers() {
        let err_payload = crate::rep::make_variant(arcstr::literal!("E"), [s("bad")]);
        let err_val = Value::Error(err_payload.clone().into());
        assert_eq!((&Wrote::<kind::Null, ()>::new(())).answer(), Value::Null);
        assert_eq!((&Wrote::<kind::Null, ()>::new(())).ret(), Some(Value::Null));
        let ok_u64: result::Result<u64, Value> = Ok(7);
        assert_eq!(
            (&Wrote::<kind::Result<kind::U64>, _>::new(ok_u64)).answer(),
            Value::U64(7)
        );
        let ok_unit: result::Result<(), Value> = Ok(());
        assert_eq!(
            (&Wrote::<kind::Result<kind::Null>, _>::new(ok_unit)).ret(),
            Some(Value::Null)
        );
        let ok_opt: result::Result<Option<i64>, Value> = Ok(None);
        assert_eq!(
            (&Wrote::<kind::Result<kind::Nullable<kind::I64>>, _>::new(ok_opt)).answer(),
            Value::Null
        );
        let ok_cast: result::Result<String, Value> = Ok("hi".into());
        assert_eq!(
            (&Wrote::<kind::Result<kind::String>, _>::new(ok_cast)).answer(),
            s("hi")
        );
        // an error payload is wrapped as Value::Error; an existing Value::Error is kept
        let err_raw: result::Result<u64, Value> = Err(err_payload);
        assert_eq!(
            (&Wrote::<kind::Result<kind::U64>, _>::new(err_raw)).answer(),
            err_val
        );
        let err_already: result::Result<u64, Value> = Err(err_val.clone());
        assert_eq!(
            (&Wrote::<kind::Result<kind::U64>, _>::new(err_already)).answer(),
            err_val
        );
        let err_cast: result::Result<Vec<i64>, Value> = Err(err_val.clone());
        assert_eq!(
            (&Wrote::<kind::Result<kind::Array>, _>::new(err_cast)).ret(),
            Some(err_val)
        );
    }

    #[test]
    fn result_and_option_kinds_of_types() {
        let of = |src: &str| Kind::of(&crate::expr::parser::parse_type(src).unwrap());
        assert_eq!(of("null"), Kind::Value(ValKind::One("Null")));
        assert_eq!(of("Option<i64>"), Kind::Value(ValKind::Nullable("I64")));
        assert_eq!(of("Result<u64, `E(string)>"), Kind::Result(ValKind::One("U64")));
        assert_eq!(of("[u64, Error<`E(string)>]"), Kind::Result(ValKind::One("U64")));
        assert_eq!(of("Result<null, `E>"), Kind::Result(ValKind::One("Null")));
        assert_eq!(
            of("Result<Option<string>, `E>"),
            Kind::Result(ValKind::Nullable("String"))
        );
        assert_eq!(
            of("[string, null, Error<`E>]"),
            Kind::Result(ValKind::Nullable("String"))
        );
        assert_eq!(of("Result<Foo, `E>"), Kind::Result(ValKind::Any));
        assert_eq!(of("Error<`E>"), Kind::ANY);
        assert!(
            !Kind::Result(ValKind::One("U64")).answers(Kind::Value(ValKind::One("U64")))
        );
        assert!(
            Kind::Result(ValKind::One("U64")).answers(Kind::Result(ValKind::One("U64")))
        );
        assert!(
            !Kind::Result(ValKind::One("U64")).answers(Kind::Result(ValKind::One("I64")))
        );
        assert!(
            Kind::Value(ValKind::One("U64")).answers(Kind::Result(ValKind::One("U64")))
        );
    }
}
