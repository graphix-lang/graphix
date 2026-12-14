#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
// what `#[builtin]` and the generated `sig` module name this crate by
extern crate self as graphix_package_core;

use ahash::AHashSet;
use anyhow::{Result, bail};
use arcstr::{ArcStr, literal};
use bytes::{Buf, BufMut};
use compact_str::format_compact;
use futures::{
    channel::oneshot,
    future::{self, FutureExt, Shared},
};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, FastFn, IoSite, Node, Refs, Scope, Tag,
    TagValue, TagView, TypedFastFn, WriteTarget,
    arg::Built,
    effects::{Effect, IoCall},
    env::Env,
    err, errf,
    expr::{Expr, ExprId},
    image::{self, ImageBuf},
    node::{coretraits, genn, list},
    rep,
    typ::{AbstractId, CastInput, FnType, Naked, TVal, Type, Unnamed},
};
use graphix_derive::builtin;
use netidx::{path::Path, publisher::Typ, subscriber::Value};
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use netidx_value::{FromValue, Num, ValArray};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    any::Any,
    borrow::Cow,
    cmp::Ordering,
    collections::VecDeque,
    fmt::{Debug, Write},
    marker::PhantomData,
    sync::atomic::{AtomicUsize, Ordering as SyncOrdering},
    time::Duration,
};
use tokio::{sync::Notify, time::Instant};

pub(crate) mod buffer;
pub(crate) mod math;
pub(crate) mod opt;
pub(crate) mod queuefn;

/// How long a TLS handshake may take before the stream is dropped: the
/// standard TCP timeout. rustls has no clock of its own, so a peer that
/// goes quiet mid-handshake would otherwise hold its socket and task until
/// it hung up.
pub const TLS_HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(120);

/// The success member `T` of a `Result<T, E>` return type, in either the
/// named form or the expanded `[T, Error<E>]` form. Shape only; the
/// typecheck-time validation is [`data_target`].
pub fn cast_target(rtype: &Type) -> Option<Type> {
    let target = rtype.with_deref(|t| match t? {
        Type::Ref(tr)
            if Path::basename(&*tr.name) == Some("Result") && tr.params.len() == 2 =>
        {
            Some(tr.params[0].clone())
        }
        Type::Set(elements) if elements.len() == 2 => {
            elements.iter().find(|elem| !matches!(elem, Type::Error(_))).cloned()
        }
        _ => None,
    })?;
    without_errors(&target)
}

/// `t` with its error members gone: data is never cast into an error (a
/// checker may bind the success type to a union holding one), and a type
/// that is only errors is no target.
fn without_errors(t: &Type) -> Option<Type> {
    fn member(t: &Type) -> Option<Type> {
        t.with_deref(|d| match d? {
            Type::Error(_) => None,
            Type::Primitive(p) if p.contains(Typ::Error) => {
                let mut p = *p;
                p.remove(Typ::Error);
                (!p.is_empty()).then(|| Type::Primitive(p))
            }
            _ => Some(t.clone()),
        })
    }
    t.with_deref(|d| match d? {
        Type::Set(els) => {
            let mut kept = els.iter().filter_map(member);
            match (kept.next(), kept.next()) {
                (None, _) => None,
                (Some(one), None) => Some(one),
                (Some(a), Some(b)) => Some(Type::Set(
                    graphix_compiler::GcSlice::from_iter([a, b].into_iter().chain(kept)),
                )),
            }
        }
        _ => member(t),
    })
}

/// The success member of the `Result` `t`, when a read can cast to it.
fn result_cast_type(env: &Env, t: &Type) -> Option<Type> {
    cast_target(t).filter(|t| castable(env, t))
}

/// Whether a read can cast to `t`: the checker's Concrete rule.
pub fn castable(env: &Env, t: &Type) -> bool {
    t.is_concrete(env)
}

/// A type-directed builtin's target: the success type of its resolved
/// return type, set at init and again at `typecheck1`, imaged with it.
#[derive(Debug, Default, Clone, netidx_derive::Pack)]
pub struct CastTarget {
    typ: Option<Type>,
    check_keys: bool,
}

impl CastTarget {
    fn convert(
        &self,
        t: &Type,
        env: &Env,
        v: Value,
        input: CastInput,
        unnamed: Unnamed,
    ) -> Value {
        t.cast_with(env, None, v, input, self.check_keys, unnamed).unwrap_or_else(|e| e)
    }

    pub fn of(env: &Env, resolved: Option<&FnType>) -> Self {
        Self::of_result(env, resolved.map(|ft| &ft.rtype))
    }

    /// The target of a value of the `Result` type `result`.
    pub fn of_result(env: &Env, result: Option<&Type>) -> Self {
        let typ = result.and_then(|t| result_cast_type(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    /// The target of an element of this target, an array.
    pub fn element(&self, env: &Env) -> Self {
        let elem = self.typ.as_ref().and_then(|t| {
            t.with_deref(|t| match t? {
                Type::Array(e) => Some((**e).clone()),
                _ => None,
            })
        });
        let typ = elem.filter(|t| castable(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    /// The target of the field `name` of the struct the `Result` a call
    /// returns holds, past a `Result` the field itself may be.
    pub fn of_field(env: &Env, resolved: Option<&FnType>, name: &str) -> Self {
        let mut held = resolved.and_then(|ft| cast_target(&ft.rtype));
        // the struct may be written by a name
        while let Some(named) = held.as_ref().and_then(|t| {
            t.with_deref(|t| t.filter(|t| matches!(t, Type::Ref(_))).cloned())
        }) {
            held = named.lookup_ref(env).ok()
        }
        let field = held.and_then(|t| {
            t.with_deref(|t| match t? {
                Type::Struct(fields) => {
                    fields.iter().find(|(n, _, _)| n == name).map(|(_, t, _)| t.clone())
                }
                _ => None,
            })
        });
        // the field may hold a `Result` of what is read
        let field = field.map(|t| cast_target(&t).unwrap_or(t));
        let typ = field.filter(|t| castable(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    pub fn refresh(&mut self, env: &Env, resolved: &FnType) {
        *self = Self::of(env, Some(resolved))
    }

    /// Whether a part of the target reads a number exactly
    /// (`Type::holds_exact_number`).
    pub fn holds_exact_number(&self, env: &Env) -> bool {
        self.typ.as_ref().is_some_and(|t| t.holds_exact_number(env))
    }

    /// `v` cast to the target, or as it is when there is none.
    pub fn cast(&self, env: &Env, v: Value, unnamed: Unnamed) -> Value {
        match &self.typ {
            Some(t) => self.convert(t, env, v, CastInput::Data, unnamed),
            None => v,
        }
    }

    /// One value of `input` data read into the target. `Err` is the
    /// refusal, so an error value the data holds is told from it.
    pub fn read_one(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        input: CastInput,
        unnamed: Unnamed,
    ) -> std::result::Result<Value, Value> {
        match &self.typ {
            Some(t) => t.cast_with(env, None, v, input, self.check_keys, unnamed),
            None => Err(errf!(tag, "no concrete return type found")),
        }
    }

    /// The target of one value of a reader that answers batches,
    /// `` [`Eof, Array<T>] ``: T.
    pub fn of_batch(env: &Env, resolved: Option<&FnType>) -> Self {
        fn element(t: &Type) -> Option<Type> {
            t.with_deref(|t| match t? {
                Type::Array(e) => Some((**e).clone()),
                Type::Set(ts) => ts.iter().find_map(element),
                _ => None,
            })
        }
        let typ = resolved
            .and_then(|ft| cast_target(&ft.rtype))
            .and_then(|t| element(&t))
            .filter(|t| castable(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    /// The values `found` at the front of a buffer, each read into the
    /// target, and the bytes they take. They stop before one the cast
    /// refuses; where the first is refused, the answer is its refusal and
    /// its bytes alone, so the reader that takes them is past it.
    pub fn read_front<F: FrontFormat>(
        &self,
        env: &Env,
        found: &mut Vec<(Value, usize)>,
        all: usize,
        unnamed: Unnamed,
    ) -> (std::result::Result<LPooled<Vec<Value>>, Value>, usize) {
        let mut read: LPooled<Vec<Value>> = LPooled::take();
        let mut before = 0;
        for (v, end) in found.drain(..) {
            match self.read_one(env, &F::TAG, v, F::INPUT, unnamed) {
                Ok(v) => {
                    read.push(v);
                    before = end
                }
                Err(e) if read.is_empty() => return (Err(e), end),
                Err(_) => return (Ok(read), before),
            }
        }
        (Ok(read), all)
    }

    /// What a reader whose errors are tagged `tag` hands back: its own
    /// error as it is, and data as [`Self::read_data`] does.
    pub fn read(&self, env: &Env, tag: &ArcStr, v: Value, unnamed: Unnamed) -> Value {
        match v {
            v @ Value::Error(_) => v,
            v => self.read_data(env, tag, v, unnamed),
        }
    }

    /// [`Self::read`] of JSON or TOML data (`CastInput::Text`), whose
    /// decimals stand for floats read exactly where `exact_floats`.
    pub fn read_text(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        exact_floats: bool,
        unnamed: Unnamed,
    ) -> Value {
        match (&self.typ, v) {
            (Some(t), v) if !matches!(v, Value::Error(_)) => {
                self.convert(t, env, v, CastInput::Text { exact_floats }, unnamed)
            }
            (_, v) => self.read(env, tag, v, unnamed),
        }
    }

    /// Binary data with preserved composite kinds, read into the target.
    pub fn read_marked_data(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        unnamed: Unnamed,
    ) -> Value {
        match &self.typ {
            Some(t) => self.convert(t, env, v, CastInput::Marked, unnamed),
            None => errf!(tag, "no concrete return type found"),
        }
    }

    /// Data cast to the target (an error in it refused like any value the
    /// target does not admit), or with no target an error saying so.
    pub fn read_data(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        unnamed: Unnamed,
    ) -> Value {
        match &self.typ {
            Some(t) => self.convert(t, env, v, CastInput::Data, unnamed),
            None => errf!(tag, "no concrete return type found"),
        }
    }
}

/// A text format's input: a string, or bytes holding one.
#[derive(Debug)]
pub enum ReadInput {
    Str(ArcStr),
    Bytes(bytes::Bytes),
}

impl ReadInput {
    /// `v`, when it is a string or bytes.
    pub fn of(v: &Value) -> Option<Self> {
        match v {
            Value::String(s) => Some(Self::Str(s.clone())),
            Value::Bytes(b) => Some(Self::Bytes((**b).clone())),
            _ => None,
        }
    }
}

/// A format a typed reader parses: what it reads its input from, how it
/// parses it, and the tag of its own errors.
pub trait ReadFormat: Debug + Send + Sync + 'static {
    const NAME: &str;
    const TAG: ArcStr;
    /// Where the reader `NAME` takes `#strict` and its input, among its
    /// arguments.
    const STRICT: usize;
    const INPUT: usize;
    type Args;

    /// What `parse` takes for the reader's `input`, none where the format
    /// does not read such a value; `exact` when the target holds a number
    /// read exactly ([`CastTarget::holds_exact_number`]), which a number
    /// the format names past a float's precision should reach exactly.
    fn args(input: &Value, exact: bool) -> Option<Self::Args>;

    /// The parsed value, or an error tagged `TAG`.
    fn parse(args: Self::Args) -> Value;

    /// What the reader hands back for what `parse` made.
    fn read(target: &CastTarget, env: &Env, v: Value, unnamed: Unnamed) -> Value {
        target.read(env, &Self::TAG, v, unnamed)
    }
}

/// What a typed reader does with a field of the data that a struct of its
/// target does not name: dropped, or refused under `#strict`.
pub fn unnamed(strict: bool) -> Unnamed {
    match strict {
        true => Unnamed::Refused,
        false => Unnamed::Dropped,
    }
}

/// A builtin that parses its input with `F` and casts what it parsed to
/// its call site's type, in the cycle its input arrives. A struct of the
/// type reads the fields it names: a field of the data it does not name
/// is dropped, or refused under `#strict`, the builtin's first argument.
#[derive(Debug)]
pub struct TypedRead<F> {
    target: CastTarget,
    exact: bool,
    format: PhantomData<fn() -> F>,
}

impl<F> TypedRead<F> {
    fn new(env: &Env, target: CastTarget) -> Self {
        Self { exact: target.holds_exact_number(env), target, format: PhantomData }
    }
}

impl<F> Default for TypedRead<F> {
    fn default() -> Self {
        Self { target: CastTarget::default(), exact: false, format: PhantomData }
    }
}

impl<F> ImageState for TypedRead<F> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.target.encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        Ok(Self::new(&ctx.env, CastTarget::decode(buf)?))
    }
}

impl<F: ReadFormat> EvalCached for TypedRead<F> {
    const NAME: &str = F::NAME;
    const EFFECT: Effect = Effect::Stateless(None);

    fn init(
        ctx: &mut CompileCtx,
        _typ: &FnType,
        resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self::new(&ctx.env, CastTarget::of(&ctx.env, resolved))
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.target.refresh(&ctx.env, resolved);
        self.exact = self.target.holds_exact_number(&ctx.env);
        Ok(())
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        let unnamed = unnamed(from.get::<bool>(F::STRICT)?);
        let parsed = F::parse(F::args(from.value(F::INPUT)?, self.exact)?);
        let v = coretraits::with_display_hooks(ctx, |env| {
            F::read(&self.target, env, parsed, unnamed)
        });
        (!ctx.interrupted()).then_some(v)
    }
}

/// A format whose values a reader takes off the front of a buffer: what
/// frames a stream of them.
pub trait FrontFormat: Debug + Send + Sync + 'static {
    const TAG: ArcStr;

    /// The data a value `front` found is, to the cast that reads it.
    const INPUT: CastInput;

    /// The whole values at the front of `data`, at most `max` of them,
    /// each with the offset it ends at, and how many bytes all of them
    /// take with what separates them from the next. Where more data may
    /// follow (`!at_end`), a value the data cuts short is left for it, as
    /// is one that runs to the data's end and may go on; at the end the
    /// first is an error tagged `TAG` and the second is whole. `exact` as
    /// [`ReadFormat::prepare_args`] has it.
    fn front(
        data: &[u8],
        max: usize,
        at_end: bool,
        exact: bool,
    ) -> std::result::Result<(LPooled<Vec<(Value, usize)>>, usize), Value>;
}

/// Program arguments stored in LibState. Index 0 is the script filename.
#[derive(Default, Clone)]
pub struct ProgramArgs(pub Vec<ArcStr>);

/// How `sys::exit` ends a program, seeded into `ctx.libstate` by an
/// embedder that ends in order (a display cleared, its runtime stopped)
/// and then exits with the code. Without one the runtime ends the process
/// after the program's last cycle. The request is made inside the
/// program's last cycle (`Control::exit`), which may still be running when
/// it arrives: the runtime is idle (`GXHandle::wait_idle`) once that
/// cycle's batch is sent.
#[derive(Clone)]
pub struct ExitRequest(
    triomphe::Arc<parking_lot::Mutex<Option<tokio::sync::oneshot::Sender<i32>>>>,
);

impl ExitRequest {
    pub fn new() -> (Self, tokio::sync::oneshot::Receiver<i32>) {
        let (tx, rx) = tokio::sync::oneshot::channel();
        (Self(triomphe::Arc::new(parking_lot::Mutex::new(Some(tx)))), rx)
    }

    /// Ask to exit with `code`. A program already exiting keeps its first
    /// code, and one whose embedder no longer listens has been dropped by
    /// it: the process is the embedder's to end.
    pub fn request(&self, code: i32) {
        if let Some(tx) = self.0.lock().take() {
            let _ = tx.send(code);
        }
    }
}

/// Print-capture sink, seeded into `ctx.libstate` by harnesses. When
/// present, `print`/`println`/`dbg` Stdout and Stderr output appends
/// here (exactly the bytes the stream would receive) instead of the
/// process streams. Log destinations are unaffected.
#[derive(Debug, Default, Clone)]
pub struct PrintSink(triomphe::Arc<parking_lot::Mutex<SinkBuf>>);

/// Every captured write, with the cycle that made it, in the order made.
#[derive(Debug, Default)]
struct SinkBuf(Vec<(u64, String)>);

impl PrintSink {
    fn push(&self, cycle: u64, line: &str, suffix: &str) {
        let mut text = String::with_capacity(line.len() + suffix.len());
        text.push_str(line);
        text.push_str(suffix);
        self.0.lock().0.push((cycle, text));
    }

    /// Take the captured text, leaving the sink empty.
    pub fn take(&self) -> String {
        self.0.lock().0.drain(..).map(|(_, t)| t).collect()
    }

    /// Take the writes made in cycles up to and including `cycle`, one
    /// entry a print call; later writes stay in the sink.
    pub fn take_through(&self, cycle: u64) -> Vec<(u64, String)> {
        let mut b = self.0.lock();
        let keep = b.0.iter().position(|(c, _)| *c > cycle).unwrap_or(b.0.len());
        b.0.drain(..keep).collect()
    }
}

/// What this crate's macros name: a crate that calls them need not depend
/// on these itself.
#[doc(hidden)]
pub mod __m {
    pub use {bytes, graphix_compiler, netidx_core, netidx_value};
}

/// Implement `netidx_core::pack::Pack` as a non-serializable stub.
/// Use this for abstract wrapper types that should never be encoded/decoded.
#[macro_export]
macro_rules! impl_no_pack {
    ($t:ty) => {
        impl $crate::__m::netidx_core::pack::Pack for $t {
            fn encoded_len(&self) -> usize {
                0
            }

            fn encode(
                &self,
                _buf: &mut impl $crate::__m::bytes::BufMut,
            ) -> ::core::result::Result<(), $crate::__m::netidx_core::pack::PackError>
            {
                Err($crate::__m::netidx_core::pack::PackError::Application(0))
            }

            fn decode(
                _buf: &mut impl $crate::__m::bytes::Buf,
            ) -> ::core::result::Result<Self, $crate::__m::netidx_core::pack::PackError>
            {
                Err($crate::__m::netidx_core::pack::PackError::Application(0))
            }
        }
    };
}

/// Generates `PartialEq`, `Eq`, `PartialOrd`, `Ord`, `Hash`, `impl_no_pack!`,
/// and the `LazyLock<AbstractWrapper<T>>` static for an abstract value type
/// whose identity is the address its `inner` Arc points at (`@identity
/// T.field` names another field): equal only to itself, ordered and hashed
/// by that address, so its order holds within a run and not between runs.
#[macro_export]
macro_rules! impl_abstract_arc {
    ($name:ident, $wrapper_vis:vis static $wrapper:ident = $path:literal) => {
        $crate::impl_abstract_arc!(@identity $name);
        $crate::abstract_wrapper!($name, $wrapper_vis static $wrapper = $path);
    };
    (@identity $name:ident) => {
        $crate::impl_abstract_arc!(@identity $name.inner);
    };
    (@identity $name:ident . $field:ident) => {
        impl PartialEq for $name {
            fn eq(&self, other: &Self) -> bool {
                std::ptr::eq(&*self.$field, &*other.$field)
            }
        }
        impl Eq for $name {}
        impl PartialOrd for $name {
            fn partial_cmp(&self, other: &Self) -> ::core::option::Option<::std::cmp::Ordering> {
                Some(self.cmp(other))
            }
        }
        impl Ord for $name {
            fn cmp(&self, other: &Self) -> std::cmp::Ordering {
                (&raw const *self.$field).addr().cmp(&(&raw const *other.$field).addr())
            }
        }
        impl std::hash::Hash for $name {
            fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
                (&raw const *self.$field).addr().hash(state)
            }
        }
        $crate::impl_no_pack!($name);
    };
}

/// The `LazyLock<AbstractWrapper<T>>` static for a Rust-backed abstract
/// type, registered under the UUID derived from its Graphix path
/// (`graphix_compiler::typ::abstract_uuid`), which is what makes a
/// runtime type test (`File as f`) exact; and what a builtin takes and
/// answers a value of the type by. A parameter `&T` reads the handle in
/// place and `T` a clone of it (so `T: Clone`: a handle holds an `Arc`),
/// both panicking on a value of another type, since the parameter's
/// Graphix type is then not the one `T` is registered as; `T` is a
/// `Value` by `into()`.
#[macro_export]
macro_rules! abstract_wrapper {
    ($name:ty, $wrapper_vis:vis static $wrapper:ident = $path:literal) => {
        $wrapper_vis static $wrapper: ::std::sync::LazyLock<
            $crate::__m::netidx_value::abstract_type::AbstractWrapper<$name>,
        > = ::std::sync::LazyLock::new(|| {
            $crate::__m::netidx_value::Abstract::register::<$name>(
                $crate::__m::graphix_compiler::typ::abstract_uuid($path),
            )
            .expect(concat!("failed to register ", $path))
        });

        impl<'a> $crate::__m::graphix_compiler::arg::Arg<'a, $crate::__m::graphix_compiler::arg::kind::Any>
            for &'a $name
        {
            const PARTIAL: bool = true;

            fn arg(v: &'a $crate::__m::netidx_value::Value) -> ::core::option::Option<Self> {
                $crate::__m::graphix_compiler::arg::held(v)
            }
        }

        impl $crate::__m::netidx_value::FromValue for $name {
            fn from_value(v: $crate::__m::netidx_value::Value) -> $crate::__m::graphix_compiler::arg::Cast<Self> {
                $crate::__m::graphix_compiler::arg::held_owned(&v)
            }
        }

        impl ::core::convert::From<$name> for $crate::__m::netidx_value::Value {
            fn from(t: $name) -> Self {
                $wrapper.wrap(t)
            }
        }
    };
}

pub mod handler;
pub mod memo;
pub mod testing;

pub use handler::{Handler, Held, Inbox, Release, Reply};
pub use memo::FastMemo;

/// How a writer serializes a value: an object's entries or a sequence's
/// elements, each with the type that directs it, or a leaf.
pub enum Shape {
    Object(LPooled<Vec<(ArcStr, Value, Option<Type>)>>, Keys),
    Seq(LPooled<Vec<(Value, Option<Type>)>>),
    Pairs(LPooled<Vec<(Value, Option<Type>, Value, Option<Type>)>>),
    Leaf(Value),
}

/// Whose keys an object's are: a struct's fields, which a cast reads
/// back as null when one is left out, or data (a map's, an abstract
/// value's name).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Keys {
    Fields,
    Data,
}

/// How a writer writes the values it meets.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Form {
    /// JSON or TOML: an abstract value as an object of one entry keyed by
    /// its type's name, the data its `Cast` implementation writes inside,
    /// so a reader tells it from every other value; a `Transparent` value
    /// as what its parameter writes, under no key; a map as an object
    /// only under a `string` key type.
    Text,
    /// The data inside an abstract value of [`Form::Text`] whose `Cast`
    /// implementation reads it with `from_value`, a cast of data: an
    /// abstract value as the data its implementation writes; a map as
    /// under `Text`.
    Data,
    /// A template's data, which nothing reads back: an abstract value as
    /// the data its implementation writes; a map whose keys are scalars
    /// that print apart as an object keyed by their text.
    Template,
}

/// The f64 a text writer gives an f32: the one its shortest decimal
/// names, which is the number the program wrote and reads back to it.
pub fn f32_as_written(n: f32) -> f64 {
    format_compact!("{n}").parse().unwrap_or(n as f64)
}

/// The data the abstract value `v`, `depth` implementations into a
/// write, is written as, with the type that directs it: its
/// representation's type when that is the data, else none.
fn data_of(env: &Env, v: &Value, depth: usize) -> Result<(Option<Type>, Value)> {
    use graphix_compiler::abstract_value::{Written, written_as};
    Ok(match written_as(v, depth)? {
        Written::Representation(g) => (
            env.abstract_reps.get(&g.id).map(|r| r.instantiate_with(&g.params)),
            g.payload.clone(),
        ),
        Written::Ran(d) => (None, d),
    })
}

/// The form the data of a text's abstract value of type `id` at `params` is
/// written in: as its reader reads it, text where it reads the representation,
/// else data, which `from_value` casts.
fn form_inside(
    env: &Env,
    id: AbstractId,
    params: &graphix_compiler::GcSlice<Type>,
) -> Form {
    match env.read_as_representation_type(id, params) {
        true => Form::Text,
        false => Form::Data,
    }
}

/// What a writer writes of a value: its data, with the type that directs
/// it, the name of the abstract type whose object a text holds it in,
/// and the form its parts are written in.
struct Written<'a> {
    t: Option<Type>,
    v: Cow<'a, Value>,
    wrapper: Option<ArcStr>,
    form: Form,
}

/// `v` as a writer writes it in `form`. What `abstract_value::to_data`
/// refuses is refused.
fn written<'a>(
    env: &Env,
    mut t: Option<Type>,
    v: &'a Value,
    mut form: Form,
) -> Result<Written<'a>> {
    use graphix_compiler::abstract_value::{self, GxAbstract};
    let transparent = |g: &&GxAbstract| g.id == AbstractId::transparent();
    let mut v = Cow::Borrowed(v);
    for depth in 0.. {
        let Value::Abstract(_) = &*v else { break };
        let (dt, d) = match (form, abstract_value::get(&v)) {
            (Form::Text, Some(mut g)) if transparent(&g) => {
                while let Some(p) = abstract_value::get(&g.payload).filter(transparent) {
                    g = p
                }
                match abstract_value::get(&g.payload) {
                    Some(p) => {
                        form = form_inside(env, p.id, &p.params);
                        data_of(env, &g.payload, depth)?
                    }
                    None => (g.params.first().cloned(), g.payload.clone()),
                }
            }
            (Form::Text, g) => {
                let wrapper = g.map(|g| g.name.clone());
                let form = g.map_or(Form::Text, |g| form_inside(env, g.id, &g.params));
                let (t, d) = data_of(env, &v, depth)?;
                return Ok(Written { t, v: Cow::Owned(d), wrapper, form });
            }
            (Form::Data | Form::Template, _) => data_of(env, &v, depth)?,
        };
        t = dt;
        v = Cow::Owned(d);
    }
    Ok(Written { t, v, wrapper: None, form })
}

/// `v`'s shape under `t`, the type its call site gave it, and the form
/// its parts are written in: a struct is an object, a map as `form`
/// says; an array, a list, a tuple or a variant's tag and payload a
/// sequence; a bare variant its tag; a union reads as the member `v`
/// inhabits. `v` is the program's value: its kind markers decide
/// members, lists and composites, and an abstract value in it is written
/// as `form` says. Where the type says nothing (`None`, `Any`, an open
/// variable), an unmarked non-empty array of `(string, _)` pairs in key
/// order (data a read left untyped) reads as an object.
pub fn shape(
    env: &Env,
    t: Option<&Type>,
    v: &Value,
    form: Form,
) -> Result<(Shape, Form)> {
    let w = written(env, t.and_then(|t| constructor(env, t)), v, form)?;
    let (t, v, form) = (w.t, w.v, w.form);
    if let Some(name) = w.wrapper {
        let mut entry: LPooled<Vec<_>> = LPooled::take();
        entry.push((name, v.into_owned(), t));
        return Ok((Shape::Object(entry, Keys::Data), form));
    }
    let t = t.and_then(|t| constructor(env, &t));
    let v = &*v;
    let shape = match (t.as_ref(), v) {
        (Some(Type::Set(ts)), v) => {
            let member = graphix_compiler::typ::member_of(env, ts, v).map(|i| &ts[i]);
            return shape(env, member, v, form);
        }
        (Some(Type::Struct(fs)), v) => match rep::read_struct(v).map(rep::Parts::elems) {
            Some(a) if fs.len() == a.len() => {
                let mut entries: LPooled<Vec<_>> = LPooled::take();
                for (f, (_, t, _)) in a.iter().zip(fs.iter()) {
                    if let Some((k, v)) = rep::field(f) {
                        entries.push((k.clone(), v.clone(), Some(t.clone())));
                    }
                }
                Shape::Object(entries, Keys::Fields)
            }
            _ => untyped_shape(env, v, form)?,
        },
        (Some(Type::Map(t)), Value::Map(m)) => {
            map_shape(env, Some(&t.key), Some(&t.value), m, form)?
        }
        (Some(Type::Array(e)), v) if let Some(a) = rep::array_elems(v) => {
            Shape::Seq(a.iter().map(|x| (x.clone(), Some(Type::clone(e)))).collect())
        }
        (Some(Type::List(e)), v) if graphix_compiler::list::is_list(v) => Shape::Seq(
            graphix_compiler::list::Iter::new(v.clone())
                .map(|x| (x, Some(Type::clone(e))))
                .collect(),
        ),
        (Some(Type::Tuple(ts)), v) => match rep::read_tuple(v).map(rep::Parts::elems) {
            Some(a) if ts.len() == a.len() => Shape::Seq(
                a.iter()
                    .zip(ts.iter())
                    .map(|(x, t)| (x.clone(), Some(t.clone())))
                    .collect(),
            ),
            _ => untyped_shape(env, v, form)?,
        },
        (Some(Type::Variant(_, ps, _)), v) => match rep::read_variant(v) {
            Some((tag, p)) if !ps.is_empty() && p.elems().len() == ps.len() => {
                let payload = p
                    .elems()
                    .iter()
                    .zip(ps.iter())
                    .map(|(x, t)| (x.clone(), Some(t.clone())));
                let tag = (Value::String(tag.clone()), None);
                Shape::Seq(std::iter::once(tag).chain(payload).collect())
            }
            _ => untyped_shape(env, v, form)?,
        },
        (_, v) => untyped_shape(env, v, form)?,
    };
    Ok((shape, form))
}

/// `v` written as data: every tuple, struct, variant and list in it in
/// its data form, markers gone, and every abstract value in it the data
/// its `Cast` implementation writes it as (`abstract_value::to_data`),
/// under the hooks the implementation runs through.
pub fn write_data(ctx: &mut ExecCtx<'_>, v: &Value) -> Result<Value> {
    coretraits::with_hooks(ctx, || graphix_compiler::abstract_value::to_data(v))
}

/// [`write_data`] with its tuples, structs, variants and lists kept as
/// values ([`graphix_compiler::abstract_value::to_marked_data`]).
pub fn write_marked_data(ctx: &mut ExecCtx<'_>, v: &Value) -> Result<Value> {
    coretraits::with_hooks(ctx, || graphix_compiler::abstract_value::to_marked_data(v))
}

/// `t` through its variables and names to its constructor; `None` for
/// `Any` or an open variable.
fn constructor(env: &Env, t: &Type) -> Option<Type> {
    let mut t = t.deref_cloned()?;
    while let Type::Ref(_) = &t {
        t = t.lookup_ref_peek(env).ok()?.deref_cloned()?;
    }
    match t {
        Type::Any => None,
        t => Some(t),
    }
}

/// A map's shape in `form`: an object where its key type is `string`, the
/// array of its `[key, value]` pairs under any other key type or none;
/// for a template an object wherever its keys are scalars that print
/// apart ([`template_key`]), else the pairs.
fn map_shape(
    env: &Env,
    key_type: Option<&Type>,
    value_type: Option<&Type>,
    m: &netidx_value::Map,
    form: Form,
) -> Result<Shape> {
    let pairs = || {
        Shape::Pairs(
            m.into_iter()
                .map(|(k, v)| {
                    (k.clone(), key_type.cloned(), v.clone(), value_type.cloned())
                })
                .collect(),
        )
    };
    match form {
        Form::Text | Form::Data => {
            let text = key_type
                .and_then(|t| constructor(env, t))
                .is_some_and(|t| matches!(t, Type::Primitive(p) if p == Typ::String));
            if !text {
                return Ok(pairs());
            }
            let entries = m
                .into_iter()
                .map(|(k, v)| match k {
                    Value::String(k) => Ok((k.clone(), v.clone(), value_type.cloned())),
                    k => bail!("a map key of type string holds {k}"),
                })
                .collect::<Result<_>>()?;
            Ok(Shape::Object(entries, Keys::Data))
        }
        Form::Template => {
            let mut keys: LPooled<AHashSet<ArcStr>> = LPooled::take();
            let mut object: LPooled<Vec<_>> = LPooled::take();
            for (k, v) in m.into_iter() {
                match template_key(k)? {
                    Some(k) if keys.insert(k.clone()) => {
                        object.push((k, v.clone(), value_type.cloned()))
                    }
                    _ => return Ok(pairs()),
                }
            }
            Ok(Shape::Object(object, Keys::Data))
        }
    }
}

/// The text a template keys a map's entry by: a scalar key's data, a
/// string itself, a datetime in RFC3339, a duration in seconds and any
/// other scalar as it prints; `None` for a key that is no scalar.
fn template_key(k: &Value) -> Result<Option<ArcStr>> {
    Ok(match graphix_compiler::abstract_value::to_data(k)? {
        Value::String(s) => Some(s),
        Value::DateTime(dt) => Some(dt.to_rfc3339().into()),
        Value::Duration(d) => {
            Some(format_compact!("{}", d.as_secs_f64()).as_str().into())
        }
        k if matches!(k, Value::Bool(_)) || Typ::number().contains(Typ::get(&k)) => {
            Some(format_compact!("{}", Naked(&k)).as_str().into())
        }
        _ => None,
    })
}

/// `v`'s shape by its kind marker, or as data where it has none.
fn untyped_shape(env: &Env, v: &Value, form: Form) -> Result<Shape> {
    let seq = |vs: &[Value]| Shape::Seq(vs.iter().map(|x| (x.clone(), None)).collect());
    let object = |fs: &[Value]| {
        Shape::Object(
            fs.iter()
                .filter_map(|f| rep::field(f).map(|(k, v)| (k.clone(), v.clone(), None)))
                .collect(),
            Keys::Fields,
        )
    };
    Ok(match rep::kind(v) {
        Some(rep::Kind::Struct) => object(rep::struct_fields(v).unwrap_or(&[])),
        Some(rep::Kind::Tuple) => seq(rep::tuple_elems(v).unwrap_or(&[])),
        Some(rep::Kind::Variant) => match rep::variant(v) {
            Some((tag, [])) => Shape::Leaf(Value::String(tag.clone())),
            Some((tag, payload)) => Shape::Seq(
                std::iter::once((Value::String(tag.clone()), None))
                    .chain(payload.iter().map(|x| (x.clone(), None)))
                    .collect(),
            ),
            None => seq(&[]),
        },
        Some(rep::Kind::List) => Shape::Seq(
            graphix_compiler::list::Iter::new(v.clone()).map(|x| (x, None)).collect(),
        ),
        Some(rep::Kind::Abstract) => match rep::abstract_data(v) {
            Some((name, data)) => {
                let mut entry: LPooled<Vec<_>> = LPooled::take();
                entry.push((name.clone(), data.clone(), None));
                Shape::Object(entry, Keys::Data)
            }
            None => Shape::Leaf(v.clone()),
        },
        None => match v {
            Value::Array(a) if rep::is_struct(a) => object(a),
            Value::Array(a) => seq(a),
            Value::Map(m) => map_shape(env, None, None, m, form)?,
            v => Shape::Leaf(v.clone()),
        },
    })
}

// XCR gemini for gemini: [bug/high] `bottom_of`, `Resident::set_bottom`, `Uniq::update`,
// `CachedVals::update` (`Invocation::Bottom`), and `WrapperApply::update` in `queuefn`
// collapse bottom input tags to a single boolean (`triggers()`), discarding
// `Tag::MOVED`. Whenever an input transitions quietly to bottom on wake
// (`Tag::STALE_BOTTOM | Tag::MOVED`), every raw-`Apply` builtin built on these helpers
// (`uniq`, `count`, `take`, `skip`, `filter`, `filter_err`, `queue`, `iter`, `iterq`,
// `throttle`, `once`, `range`, `CachedArgsAsync`, and `queuefn` wrappers) returns bare
// `Tag::STALE_BOTTOM` without `MOVED`, so `Bind::update` skips publishing bottom and
// every `let`-bound consumer resurrects its stale non-bottom value forever in both
// Interp and JIT. Preserve `Tag::MOVED` across `bottom_of`, `Resident::set_bottom_as`,
// `Uniq::update`, `CachedVals::update` (`Invocation::Bottom`), and
// `WrapperApply::update`. probe:
// design/review-2026-12-12/repro/x-sleep-wake-core-bottom-of-moved.gx (x-sleep-wake-08)
// 2026-12-13 gemini: Preserved Tag::MOVED across bottom_of,
// Resident::set_bottom_as/eclipse/ride_or, Invocation::Bottom(Tag), CachedVals::update,
// CachedArgsAsync, Uniq, Range, WrapperApply, and PrintCall::update (matching W2-D
// x-sleep-wake-06 JIT SiteDispatch::Io); pinned in lang::cr_w2c::x_sleep_wake_08_* and
// x_sleep_wake_06_*.
/// The production of a raw builtin whose consumed values are `tags`
/// (a trigger's fire is not a value), when any of them is bottom: a
/// bottom (a fresh one if any bottom fired), which the builtin returns
/// where it would ride. Pair with [`Resident`] so the first ride after a
/// returned bottom carries [`Tag::MOVED`].
pub fn bottom_of(tags: impl IntoIterator<Item = Tag>) -> Option<&'static TagValue> {
    let mut any = false;
    let mut trig = false;
    let mut moved = false;
    for t in tags {
        if t.is_bottom() {
            any = true;
            trig |= t.triggers();
            moved |= t.moved();
        }
    }
    any.then(|| TagValue::bottom_null_as(trig, moved))
}

/// The resident output of a raw builtin whose consumed inputs can go
/// bottom: returning a bottom remembers that the resident was eclipsed,
/// and the first ride after the inputs recover tags the re-surfacing
/// resident [`Tag::MOVED`] so consumers recompute from it without firing.
#[derive(Debug)]
pub struct Resident {
    out: TagValue,
    eclipsed: bool,
}

impl Resident {
    pub fn phantom() -> Self {
        Self { out: TagValue::phantom(), eclipsed: false }
    }

    pub fn set(&mut self, tv: TagValue) -> &TagValue {
        self.eclipsed = false;
        self.out.set(tv)
    }

    pub fn set_bottom(&mut self, trig: bool) -> &TagValue {
        self.eclipsed = false;
        self.out.set_bottom(trig)
    }

    pub fn set_bottom_as(&mut self, tag: Tag) -> &TagValue {
        self.eclipsed = false;
        self.out.set_bottom_as(tag)
    }

    pub fn eclipse(
        &mut self,
        tags: impl IntoIterator<Item = Tag>,
    ) -> Option<&'static TagValue> {
        let bottom = bottom_of(tags)?;
        let first = !self.eclipsed && !self.out.tag().is_bottom();
        self.eclipsed = !self.out.tag().is_bottom();
        Some(if first && !bottom.tag().triggers() {
            TagValue::bottom_null_as(false, true)
        } else {
            bottom
        })
    }

    pub fn ride(&mut self) -> &TagValue {
        if std::mem::take(&mut self.eclipsed) && !self.out.tag().is_bottom() {
            self.out.retag(Tag::MOVED)
        } else {
            self.out.ride()
        }
    }

    pub fn ride_or(&mut self, bottom: Option<&'static TagValue>) -> &TagValue {
        match bottom {
            Some(b) => {
                let first = !self.eclipsed && !self.out.tag().is_bottom();
                self.eclipsed = !self.out.tag().is_bottom();
                if first && !b.tag().triggers() {
                    TagValue::bottom_null_as(false, true)
                } else {
                    b
                }
            }
            None => self.ride(),
        }
    }

    pub fn is_bottom(&self) -> bool {
        self.out.tag().is_bottom()
    }

    pub fn clear(&mut self) {
        self.out = TagValue::phantom();
        self.eclipsed = false;
    }
}

/// The TICK view of a production at a builtin's arg seam — `Some` iff
/// this delivery is an event that advances the builtin's state. Only
/// `Fired` ticks; stale deliveries and bottoms do not.
pub fn seam_tick<'a>(tv: &'a TagValue) -> Option<&'a TagValue> {
    match tv.view() {
        TagView::Fired(tv) => Some(tv),
        TagView::Stale(_) | TagView::FreshBottom | TagView::StaleBottom => None,
    }
}

/// The VALUE view of a production at a builtin's arg seam — `Some` for
/// any value-bearing delivery (fired or stale), `None` for bottoms.
/// For config/label args whose consumption is not event counting.
pub fn seam_value<'a>(tv: &'a TagValue) -> Option<&'a TagValue> {
    match tv.view() {
        TagView::Fired(tv) | TagView::Stale(tv) => Some(tv),
        TagView::FreshBottom | TagView::StaleBottom => None,
    }
}

/// The per-arg read for raw-Apply builtins: update the arg node and
/// return `(value, fired)` — `None` for bottoms, and whether this
/// delivery is an event. Every arg must be read every cycle, so call
/// this for each of `from` unconditionally before any early return.
pub fn seam_arg(ctx: &mut ExecCtx<'_>, node: &mut Node) -> (Option<Value>, bool) {
    match seam_value(node.update(ctx)) {
        Some(tv) => {
            let fired = tv.is_fired();
            (Some(tv.value_cloned()), fired)
        }
        None => (None, false),
    }
}

/// What a builtin's argument update means for its invocation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Invocation {
    /// nothing fired
    Quiet,
    /// an argument fired and every argument holds a value
    Fired,
    /// an argument is bottom, so the invocation is, carrying the joined
    /// production tag (triggers and `Tag::MOVED` preserved)
    Bottom(Tag),
}

/// A runtime variable a builtin answers through, and the expression that
/// refers to it: recorded at the build, recorded again at an image's
/// decode, re-minted where an answer under the old id must land nowhere,
/// released at delete.
#[derive(Debug)]
pub struct RtVar {
    pub id: BindId,
    top_id: ExprId,
}

impl RtVar {
    pub fn new(ctx: &mut CompileCtx, top_id: ExprId) -> Self {
        Self::recorded(ctx, BindId::new(), top_id)
    }

    fn recorded(ctx: &mut CompileCtx, id: BindId, top_id: ExprId) -> Self {
        ctx.record_ref(id, top_id);
        Self { id, top_id }
    }

    pub fn top_id(&self) -> ExprId {
        self.top_id
    }

    pub fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.id.encode(buf)?;
        self.top_id.encode(buf)
    }

    pub fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Self::recorded(ctx, id, top_id))
    }

    /// Answer under a fresh id: what was sent under the old one lands
    /// nowhere.
    pub fn remint(&mut self, ctx: &mut ExecCtx<'_>) {
        self.release(ctx);
        self.fresh(ctx);
    }

    /// Answer under a fresh id and return the old one, still referenced:
    /// the caller releases it once what is owed under it has come.
    pub fn fresh(&mut self, ctx: &mut ExecCtx<'_>) -> BindId {
        let old = std::mem::replace(&mut self.id, BindId::new());
        ctx.ref_var(self.id, self.top_id);
        old
    }

    pub fn release(&self, ctx: &mut ExecCtx<'_>) {
        ctx.release_var(self.id, self.top_id)
    }
}

#[derive(Debug)]
pub struct CachedVals {
    /// Each argument's last value (`Value::Null` when not yet delivered; see `tags`).
    values: Box<[Value]>,
    /// Each argument's arrival tag and whether a value has ever been delivered.
    tags: Box<[(Tag, bool)]>,
    evaluated: Evaluated,
}

impl CachedVals {
    fn with(values: Box<[Value]>, tags: Box<[(Tag, bool)]>) -> Self {
        CachedVals { values, tags, evaluated: Evaluated(false) }
    }

    /// The slots with those at `idx` as data leaving the program, their
    /// forms kept ([`write_marked_data`]).
    fn as_data(&self, ctx: &mut ExecCtx<'_>, idx: &[usize]) -> Result<CachedVals> {
        let mut values = self.values.clone();
        for i in idx {
            if self.tags.get(*i).is_some_and(|(_, p)| *p) {
                values[*i] = write_marked_data(ctx, &values[*i])?;
            }
        }
        let mut out = Self::with(values, self.tags.clone());
        out.evaluated = self.evaluated;
        Ok(out)
    }
}

/// Whether `eval` (or `quiet`) has run over the slots as they stand.
#[derive(Debug, Default, Clone, Copy)]
struct Evaluated(bool);

/// A builtin payload's image: its state after `init` and the typecheck
/// passes, restored in the context it was built in. `unit_image_state!`
/// implements it for a payload with no state, `pack_image_state!` for
/// one whose state is its `Pack` encoding.
pub trait ImageState: Sized {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError>;
    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError>;
}

/// Write `v` through the reference `r`: a place reference (`&s.f`,
/// `&a[i]`) patches its root at its path, any other writes the binding
/// its reference chain names.
pub(crate) fn write_through(ctx: &mut ExecCtx<'_>, r: BindId, v: Value) {
    match ctx.write_target(r) {
        Some(WriteTarget::Place(root, path)) => ctx.rt.patch_var(root, path, v, None),
        Some(WriteTarget::Bind(target)) => ctx.rt.set_var(target, v),
        None => (),
    }
}

/// How `iter` and `iterq` walk a collection: a cursor over a value's
/// elements, one at a time.
pub trait Elements: Debug + Send + Sync + 'static {
    const ITER: &str;
    const ITERQ: &str;
    /// Where `ITER` takes its collection, and `ITERQ` its clock and its
    /// collection, among their arguments.
    const ITER_SOURCE: usize;
    const ITERQ_CLOCK: usize;
    const ITERQ_SOURCE: usize;
    type Cursor: Debug + Send + Sync + 'static;

    /// A cursor at the first element, or `None` when `v` holds none.
    fn cursor(v: Value) -> Option<Self::Cursor>;

    /// The cursor's element, the cursor moved past it; `None` at the end.
    fn next(c: &mut Self::Cursor) -> Option<Value>;
}

/// `iter`: each element of every collection that fires, one per cycle,
/// in order.
#[derive(Debug)]
pub struct Iter<C: Elements> {
    var: RtVar,
    queue: VecDeque<C::Cursor>,
    in_flight: bool,
    out: Resident,
    elems: PhantomData<fn() -> C>,
}

impl<C: Elements> Iter<C> {
    fn new(var: RtVar) -> Self {
        Self {
            var,
            queue: VecDeque::new(),
            in_flight: false,
            out: Resident::phantom(),
            elems: PhantomData,
        }
    }

    fn pump(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.in_flight {
            return;
        }
        while let Some(front) = self.queue.front_mut() {
            if let Some(e) = C::next(front) {
                ctx.rt.set_var(self.var.id, e);
                self.in_flight = true;
                return;
            }
            self.queue.pop_front();
        }
    }
}

impl<C: Elements> BuiltIn for Iter<C> {
    const NAME: &str = C::ITER;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() <= C::ITER_SOURCE {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl<C: Elements> Apply for Iter<C> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.in_flight || !self.queue.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        // an element owed to a collection that fired earlier delivers;
        // a bottom collection stands in place of a ride
        let x = from[C::ITER_SOURCE].update(ctx);
        let bottom = bottom_of([x.tag()]);
        let delivered = ctx.event.variables.get(&self.var.id).map(|tv| tv.value_cloned());
        if delivered.is_some() {
            self.in_flight = false;
        }
        if let Some(v) = seam_tick(x).map(|tv| tv.value_cloned())
            && let Some(c) = C::cursor(v)
        {
            self.queue.push_back(c);
        }
        self.pump(ctx);
        match delivered {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride_or(bottom),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        self.queue.clear();
        self.in_flight = false;
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.in_flight = false;
        self.out.clear();
    }
}

/// What a builtin sent through its own reply variable and has not yet
/// received. A sleep takes it back, so a pause loses no delivery: the
/// reply id is reminted and the items are sent again from the wake.
#[derive(Debug)]
struct InFlight<T>(VecDeque<T>);

impl<T> Default for InFlight<T> {
    fn default() -> Self {
        Self(VecDeque::new())
    }
}

impl<T> InFlight<T> {
    fn send(&mut self, ctx: &mut ExecCtx<'_>, var: &RtVar, item: T, v: Value) {
        ctx.rt.set_var(var.id, v);
        self.0.push_back(item);
    }

    /// The delivery this cycle, if one arrived.
    fn receive(&mut self, ctx: &ExecCtx<'_>, var: &RtVar) -> Option<Value> {
        self.receive_item(ctx, var).map(|(_, v)| v)
    }

    /// The delivery and its tracked item this cycle, if one arrived.
    fn receive_item(&mut self, ctx: &ExecCtx<'_>, var: &RtVar) -> Option<(T, Value)> {
        let v = ctx.event.variables.get(&var.id).map(|tv| tv.value_cloned())?;
        let item = self.0.pop_front()?;
        Some((item, v))
    }

    fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// The items not yet received, oldest first, for a remint.
    fn take_back(&mut self) -> std::collections::vec_deque::Drain<'_, T> {
        self.0.drain(..)
    }
}

/// `iterq`: one element per `#clock` fire, the collections queued in the
/// order they fired.
#[derive(Debug)]
pub struct IterQ<C: Elements> {
    triggered: usize,
    queue: VecDeque<C::Cursor>,
    /// Elements a sleep took back, sent again before the cursors.
    returned: VecDeque<Value>,
    sent: InFlight<Value>,
    var: RtVar,
    out: Resident,
}

impl<C: Elements> IterQ<C> {
    fn new(var: RtVar) -> Self {
        Self {
            triggered: 0,
            queue: VecDeque::new(),
            returned: VecDeque::new(),
            sent: InFlight::default(),
            var,
            out: Resident::phantom(),
        }
    }
}

impl<C: Elements> BuiltIn for IterQ<C> {
    const NAME: &str = C::ITERQ;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() <= C::ITERQ_CLOCK.max(C::ITERQ_SOURCE) {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl<C: Elements> Apply for IterQ<C> {
    /// The queue and the banked fires exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.triggered > 0
            || !self.queue.is_empty()
            || !self.returned.is_empty()
            || !self.sent.is_empty()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let fired = seam_tick(from[C::ITERQ_CLOCK].update(ctx)).is_some();
        let x = from[C::ITERQ_SOURCE].update(ctx);
        let x_tag = x.tag();
        if fired {
            self.triggered += 1;
        }
        if let Some(v) = seam_tick(x).map(|tv| tv.value_cloned())
            && let Some(c) = C::cursor(v)
        {
            self.queue.push_back(c);
        }
        let bottom = bottom_of([x_tag]);
        while self.triggered > 0
            && let Some(e) = self.returned.pop_front()
        {
            self.sent.send(ctx, &self.var, e.clone(), e);
            self.triggered -= 1;
        }
        while self.triggered > 0
            && let Some(c) = self.queue.front_mut()
        {
            if ctx.interrupted() {
                return self.out.ride();
            }
            match C::next(c) {
                Some(e) => {
                    self.sent.send(ctx, &self.var, e.clone(), e);
                    self.triggered -= 1;
                }
                None => {
                    self.queue.pop_front();
                }
            }
        }
        match self.sent.receive(ctx, &self.var) {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride_or(bottom),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        let back: SmallVec<[Value; 4]> = self.sent.take_back().collect();
        self.triggered += back.len();
        for e in back.into_iter().rev() {
            self.returned.push_front(e)
        }
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.returned.clear();
        self.triggered = 0;
        self.out.clear();
    }
}

/// A pure builtin whose eval is its fast fn: the unit evaluator `$ev`,
/// its `CachedArgs` alias `$alias`, its name and its fast fn.
#[macro_export]
macro_rules! fast_builtin {
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; cached; ordered($start:literal..$end:expr)) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc, None,
            $crate::CachedArgs<$crate::OrderChecked<$ev, $start, { $end }>>);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; cached) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc, None,
            $crate::CachedArgs<$ev>);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; ordered($start:literal..$end:expr)) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Plain($fc)),
            $crate::CachedArgs<$crate::OrderChecked<$ev, $start, { $end }>>);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; ordered($start:literal..$end:expr); check($check:path)) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Plain($fc)),
            $crate::CachedArgs<$crate::OrderChecked<$ev, $start, { $end }>>, $check);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Plain($fc)),
            $crate::CachedArgs<$ev>);
    };
    (@impl $(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path, $fast:expr, $wrapped:ty $(, $check:path)? $(; $built:expr)?) => {
        $(#[$meta])*
        #[allow(non_camel_case_types)]
        #[derive(Debug, Default)]
        $vis struct $ev;
        $crate::unit_image_state!($ev);

        impl
            $crate::EvalCached for $ev
        {
            const EFFECT: ::graphix_compiler::effects::Effect =
                ::graphix_compiler::effects::Effect::Stateless($fast);
            const NAME: &str = $name;
            $(const BUILT: Option<::graphix_compiler::arg::Built> = Some($built);)?

            fn eval(
                &mut self,
                ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                from: &$crate::CachedVals,
            ) -> Option<::netidx_value::Value> {
                $crate::fast_eval(ctx, $fc, from)
            }

            $(
                fn check(
                    env: &::graphix_compiler::env::Env,
                    args: &[::graphix_compiler::typ::Type],
                ) -> ::anyhow::Result<()> {
                    $check(env, args)
                }
            )?
        }

        #[allow(non_camel_case_types)]
        $vis type $alias = $wrapped;
    };
}

/// An ordered fast builtin's node-walk guard, decided by its argument type.
#[derive(Debug, Default)]
pub struct OrderChecked<T, const START: usize, const END: usize> {
    inner: T,
    check: bool,
}

impl<T, const START: usize, const END: usize> OrderChecked<T, START, END> {
    fn with(inner: T, check: bool) -> Self {
        OrderChecked { inner, check }
    }
}

impl<T: ImageState, const START: usize, const END: usize> ImageState
    for OrderChecked<T, START, END>
{
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.check.encode(buf)?;
        self.inner.image_encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        let check = bool::decode(buf)?;
        Ok(Self::with(T::image_decode(ctx, buf)?, check))
    }
}

impl<T: EvalCached, const START: usize, const END: usize> EvalCached
    for OrderChecked<T, START, END>
{
    const NAME: &str = T::NAME;
    const EFFECT: Effect = T::EFFECT;
    const ORDER_ARG: Option<usize> = Some(START);
    const ORDERED: bool = T::ORDERED;
    const BUILT: Option<Built> = T::BUILT;

    fn init(
        ctx: &mut CompileCtx,
        typ: &FnType,
        resolved: Option<&FnType>,
        scope: &Scope,
        from: &[Node],
        top_id: ExprId,
    ) -> Self {
        Self::with(
            T::init(ctx, typ, resolved, scope, from, top_id),
            resolved.is_none_or(|t| t.args[START].typ.orders_refs(&ctx.env)),
        )
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, from: &mut [Node]) -> Result<()> {
        self.inner.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.inner.typecheck1(ctx, from, resolved)?;
        self.check = resolved.args[START].typ.orders_refs(&ctx.env);
        Ok(())
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        if self.check
            && !coretraits::with_hooks(ctx, || {
                from.values()
                    .skip(START)
                    .take(END - START)
                    .all(|v| v.is_some_and(coretraits::ordered))
            })
        {
            return None;
        }
        self.inner.eval(ctx, from)
    }

    fn check(env: &Env, args: &[Type]) -> Result<()> {
        T::check(env, args)
    }
}

/// [`fast_builtin`] for a `FastCall::Typed` fn, directed by the call
/// site's resolved function type.
#[macro_export]
macro_rules! typed_fast_builtin {
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; cached) => {
        $crate::typed_fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc, None);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path) => {
        $crate::typed_fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Typed($fc)));
    };
    (@impl $(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path, $fast:expr $(; $built:expr)?) => {
        $(#[$meta])*
        #[allow(non_camel_case_types)]
        #[derive(Debug, Default)]
        $vis struct $ev {
            resolved: Option<::graphix_compiler::typ::FnType>,
        }

        impl $crate::ImageState for $ev {
            fn image_encode(
                &self,
                buf: &mut ::graphix_compiler::image::ImageBuf,
            ) -> ::std::result::Result<(), ::netidx_core::pack::PackError> {
                ::netidx_core::pack::Pack::encode(&self.resolved, buf)
            }

            fn image_decode(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                Ok(Self { resolved: ::netidx_core::pack::Pack::decode(buf)? })
            }
        }

        impl
            $crate::EvalCached for $ev
        {
            const EFFECT: ::graphix_compiler::effects::Effect =
                ::graphix_compiler::effects::Effect::Stateless($fast);
            const NAME: &str = $name;
            $(const BUILT: Option<::graphix_compiler::arg::Built> = Some($built);)?

            fn init(
                _ctx: &mut ::graphix_compiler::CompileCtx,
                _typ: &::graphix_compiler::typ::FnType,
                resolved: Option<&::graphix_compiler::typ::FnType>,
                _scope: &::graphix_compiler::Scope,
                _from: &[::graphix_compiler::Node],
                _top_id: ::graphix_compiler::expr::ExprId,
            ) -> Self {
                Self { resolved: resolved.cloned() }
            }

            fn typecheck1(
                &mut self,
                _ctx: &mut ::graphix_compiler::CompileCtx,
                _from: &mut [::graphix_compiler::Node],
                resolved: &::graphix_compiler::typ::FnType,
            ) -> ::anyhow::Result<()> {
                self.resolved = Some(resolved.clone());
                Ok(())
            }

            fn eval(
                &mut self,
                ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                from: &$crate::CachedVals,
            ) -> Option<::netidx_value::Value> {
                $crate::fast_eval_typed(ctx, $fc, self.resolved.as_ref()?, from)
            }
        }

        #[allow(non_camel_case_types)]
        $vis type $alias = $crate::CachedArgs<$ev>;
    };
}

/// [`ImageState`] for a unit struct; the destructuring fails to
/// compile for a payload that has fields.
#[macro_export]
macro_rules! unit_image_state {
    ($($t:ident),* $(,)?) => {$(
        impl $crate::ImageState for $t {
            fn image_encode(
                &self,
                _buf: &mut ::graphix_compiler::image::ImageBuf,
            ) -> ::std::result::Result<(), ::netidx_core::pack::PackError> {
                let $t = self;
                Ok(())
            }

            fn image_decode(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                _buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                Ok($t)
            }
        }
    )*};
}

/// [`ImageState`] for a payload whose state is its `Pack` encoding
/// (`#[derive(netidx_derive::Pack)]` on a struct with fields).
#[macro_export]
macro_rules! pack_image_state {
    ($($t:ident),* $(,)?) => {$(
        impl $crate::ImageState for $t {
            fn image_encode(
                &self,
                buf: &mut ::graphix_compiler::image::ImageBuf,
            ) -> ::std::result::Result<(), ::netidx_core::pack::PackError> {
                ::netidx_core::pack::Pack::encode(self, buf)
            }

            fn image_decode(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                ::netidx_core::pack::Pack::decode(buf)
            }
        }
    )*};
}

impl CachedVals {
    pub fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        encode_varint(self.values.len() as u64, buf);
        for (v, (_, present)) in self.values.iter().zip(self.tags.iter()) {
            present.then(|| v.clone()).encode(buf)?;
        }
        for (t, _) in self.tags.iter() {
            t.bits().encode(buf)?;
        }
        Ok(())
    }

    pub fn image_decode(from: &[Node], buf: &mut &[u8]) -> Result<Self, PackError> {
        let n = image::decode_count(buf, 2)?;
        if n != from.len() {
            return Err(PackError::InvalidFormat);
        }
        let mut values = Vec::with_capacity(n.min(image::PREALLOC_CAP));
        let mut present: LPooled<Vec<bool>> = LPooled::take();
        for _ in 0..n {
            match <Option<Value> as Pack>::decode(buf)? {
                Some(v) => {
                    values.push(v);
                    present.push(true);
                }
                None => {
                    values.push(Value::Null);
                    present.push(false);
                }
            }
        }
        let mut tags = Vec::with_capacity(values.len());
        for p in present.drain(..) {
            tags.push((Tag::from_raw(u8::decode(buf)?), p));
        }
        Ok(CachedVals::with(values.into(), tags.into()))
    }

    pub fn new(from: &[Node]) -> CachedVals {
        Self::from_values(from.iter().map(|_| None))
    }

    /// Slots holding `values`, each as if it just fired.
    pub fn from_values(values: impl IntoIterator<Item = Option<Value>>) -> CachedVals {
        let iter = values.into_iter();
        let (lo, _) = iter.size_hint();
        let mut vals = Vec::with_capacity(lo);
        let mut tags = Vec::with_capacity(lo);
        for v in iter {
            match v {
                Some(v) => {
                    vals.push(v);
                    tags.push((Tag::FIRED, true));
                }
                None => {
                    vals.push(Value::Null);
                    tags.push((Tag::FIRED, false));
                }
            }
        }
        CachedVals::with(vals.into(), tags.into())
    }

    pub fn len(&self) -> usize {
        self.values.len()
    }

    pub fn is_empty(&self) -> bool {
        self.values.is_empty()
    }

    /// Argument `i`'s value, when it has one.
    pub fn value(&self, i: usize) -> Option<&Value> {
        self.tags.get(i).and_then(|(_, p)| p.then(|| &self.values[i]))
    }

    /// Each argument's value, `None` where it has none.
    pub fn values(&self) -> impl Iterator<Item = Option<&Value>> {
        self.values.iter().zip(self.tags.iter()).map(|(v, (_, p))| p.then_some(v))
    }

    /// The contiguous argument slice when every slot has been delivered.
    pub fn as_slice(&self) -> Option<&[Value]> {
        self.tags.iter().all(|(_, p)| *p).then_some(&*self.values)
    }

    /// The tag argument `i` last arrived with.
    pub fn tag(&self, i: usize) -> Option<Tag> {
        Some(self.tags.get(i)?.0)
    }

    pub fn clear(&mut self) {
        self.values.fill(Value::Null);
        self.tags.fill((Tag::FIRED, false));
        self.evaluated = Evaluated(false);
    }

    /// True if any arg slot is bottom — tainted or never delivered. The
    /// wrapper bottoms the invocation on this instead of calling `eval`,
    /// so builtin authors never see a bottomed or missing arg.
    pub fn any_bottom(&self) -> bool {
        self.tags.iter().any(|(t, p)| !*p || t.is_bottom())
    }

    /// Update the slots from the arg nodes (a stale production refreshes
    /// its slot silently; a tainted one marks the slot's tag but keeps the
    /// value) and say what that means for the invocation.
    pub fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> Invocation {
        let prod = self.update_full(ctx, from);
        if self.any_bottom() {
            Invocation::Bottom(prod.unwrap_or(Tag::STALE_BOTTOM))
        } else if prod.is_some_and(|t| t.triggers()) {
            Invocation::Fired
        } else {
            Invocation::Quiet
        }
    }

    /// [`Self::update`] with the full production summary: `None` = no
    /// production; `Some(tag)` = TAINT if any tainted, else FIRED if any
    /// fired, else STALE.
    pub fn update_full(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        from: &mut [Node],
    ) -> Option<Tag> {
        let mut prod: Option<Tag> = None;
        for (src, (slot, (slot_tag, present))) in
            from.iter_mut().zip(self.values.iter_mut().zip(self.tags.iter_mut()))
        {
            let tv = src.update(ctx);
            let tag = tv.tag();
            if tag.is_bottom() {
                if !slot_tag.is_bottom() {
                    self.evaluated = Evaluated(false);
                }
                *slot_tag = Tag::STALE_BOTTOM;
            } else {
                let evaluated = &mut self.evaluated;
                tv.with_value(|v| {
                    let same = *present
                        && graphix_compiler::tval::value_words(slot)
                            == graphix_compiler::tval::value_words(v);
                    if !same {
                        *slot = v.clone();
                        *present = true;
                        *evaluated = Evaluated(false);
                    }
                });
                *slot_tag = tag;
            }
            prod = Some(match prod {
                None => tag,
                Some(p) => p.join(tag),
            });
        }
        prod
    }

    /// Argument `i` as the abstract type `T` it holds.
    pub fn abstract_arg<T: Any + Send + Sync>(&self, i: usize) -> Option<&T> {
        match self.value(i)? {
            Value::Abstract(a) => a.downcast_ref::<T>(),
            _ => None,
        }
    }

    pub fn get<T: FromValue>(&self, i: usize) -> Option<T> {
        self.value(i).and_then(|v| v.clone().cast_to::<T>().ok())
    }
}

/// A once-per-instance latch: `take` is true the first time it is called
/// after construction or `reset`.
#[derive(Debug, Default, Clone, Copy)]
pub struct FireOnce(bool);

impl Pack for FireOnce {
    fn encoded_len(&self) -> usize {
        1
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.0.encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(Self(bool::decode(buf)?))
    }
}

impl FireOnce {
    pub fn take(&mut self) -> bool {
        !std::mem::replace(&mut self.0, true)
    }

    pub fn reset(&mut self) {
        self.0 = false
    }
}

/// The elements of a core collection, borrowed from it in order: an
/// array's, a list's heads, a map's values. `None` where `v` is none of
/// the three, which is what a `CoreCollection` parameter never holds.
pub fn elements(v: &Value) -> Option<impl Iterator<Item = &Value>> {
    let (array, cells, map) = match v {
        Value::Map(m) => (None, None, Some(m)),
        v if list::is_list(v) => (None, Some(v), None),
        Value::Array(a) if rep::kind(v).is_none() => (Some(a), None, None),
        _ => return None,
    };
    let values = map.into_iter().flat_map(|m| m.into_iter().map(|(_, v)| v));
    Some(
        array
            .into_iter()
            .flat_map(|a| a.iter())
            .chain(cells.into_iter().flat_map(list::heads))
            .chain(values),
    )
}

/// A core collection's elements as an array: the array itself, a list's
/// or a map's copied once.
pub fn elements_array(v: &Value) -> Option<ValArray> {
    match v {
        Value::Array(a) if rep::kind(v).is_none() => Some(a.clone()),
        v => {
            let mut held: LPooled<Vec<Value>> = elements(v)?.cloned().collect();
            Some(ValArray::from_iter_exact(held.drain(..)))
        }
    }
}

/// Each value of `args`, a core collection among them standing for its
/// elements: what `@args: ['a, Array<'a>, List<'a>, Map<'k, 'a>]` holds.
pub fn spread(args: &[Value]) -> impl Iterator<Item = &Value> {
    args.iter().flat_map(|v| {
        let many = elements(v);
        let one = many.is_none().then_some(v);
        many.into_iter().flatten().chain(one)
    })
}

/// Typed argument read for a fast fn (clone + cast).
pub fn fast_get<T: FromValue>(args: &[Value], i: usize) -> Option<T> {
    args.get(i).and_then(|v| v.clone().cast_to::<T>().ok())
}

/// Run a builtin's fast fn over the cached argument slots —
/// the node-walk half of a fastcall builtin, so `eval` and the JIT share
/// one implementation.
pub fn fast_eval(ctx: &mut ExecCtx<'_>, f: FastFn, from: &CachedVals) -> Option<Value> {
    let args = from.as_slice()?;
    coretraits::with_hooks(ctx, || f(args))
}

/// [`fast_eval`] for a `FastCall::Typed` fn: `typ` is the call site's
/// resolved function type (from `typecheck1`).
pub fn fast_eval_typed(
    ctx: &mut ExecCtx<'_>,
    f: TypedFastFn,
    typ: &FnType,
    from: &CachedVals,
) -> Option<Value> {
    let args = from.as_slice()?;
    coretraits::with_display_hooks(ctx, |env| f(env, typ, args))
}

/// A value as `#numeric` compares it: a number, or a string writing an
/// integer or a decimal, exactly ([`Num`]); any other value cast to
/// f64 where it casts, and in `Value`'s order where it does not.
enum NumKey {
    Num(Num),
    Other(Value),
}

impl NumKey {
    fn of(v: &Value) -> Self {
        match v {
            v if let Some(n) = Num::of(v) => Self::Num(n),
            Value::String(s) if let Some(n) = Num::parse(s.trim()) => Self::Num(n),
            v => match v.clone().cast(Typ::F64) {
                Some(Value::F64(f)) => Self::Num(Num::Float(f)),
                _ => Self::Other(v.clone()),
            },
        }
    }

    fn cmp(&self, other: &Self) -> Ordering {
        // a number orders against any other value as an f64 does
        let number = Value::F64(0.);
        match (self, other) {
            (Self::Num(a), Self::Num(b)) => a.cmp(b),
            (Self::Num(_), Self::Other(b)) => number.cmp(b),
            (Self::Other(a), Self::Num(_)) => a.cmp(&number),
            (Self::Other(a), Self::Other(b)) => a.cmp(b),
        }
    }
}

/// The sort every collection's `sort` and `sort_by` run: `items` in the
/// order of their keys, equal keys in the order they came. `dir` is the
/// `Direction` tag (`Ascending`/`Descending`, anything else is no
/// value), `numeric` compares keys as numbers ([`NumKey`]).
pub fn sort_by_key<T: Clone + 'static>(
    dir: &Value,
    numeric: bool,
    items: impl Iterator<Item = T>,
    key: impl Fn(&T) -> &Value,
) -> Option<LPooled<Vec<T>>> {
    let Some((dir, [])) = rep::variant(dir) else { return None };
    let descending = match dir.as_str() {
        "Ascending" => false,
        "Descending" => true,
        _ => return None,
    };
    let mut buf: LPooled<Vec<T>> = items.collect();
    // an Ord that is no total order (a user impl) may panic the sort,
    // which leaves every element in the buffer: its order is wrong, and
    // the runtime goes on
    let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        if numeric {
            // each element keyed once, beside it
            let mut keyed: LPooled<Vec<(NumKey, T)>> =
                buf.iter().map(|t| (NumKey::of(key(t)), t.clone())).collect();
            if descending {
                keyed.sort_by(|a, b| b.0.cmp(&a.0))
            } else {
                keyed.sort_by(|a, b| a.0.cmp(&b.0))
            }
            buf.clear();
            buf.extend(keyed.drain(..).map(|(_, t)| t));
        } else if descending {
            buf.sort_by(|a, b| key(b).cmp(key(a)))
        } else {
            buf.sort_by(|a, b| key(a).cmp(key(b)))
        }
    }));
    Some(buf)
}

/// A builtin over cached arguments. `eval` runs unarmed: a fast fn is
/// armed by [`fast_eval`] (it sees only its arguments), and an `eval`
/// that compares or prints values itself takes the loan
/// (`coretraits::with_hooks`, `with_display_hooks`) around
/// that operation, with nothing of the context inside, so a core-trait
/// implementation on an abstract value applies.
pub trait EvalCached: Debug + Default + Send + Sync + ImageState + 'static {
    const NAME: &str;
    /// The builtin's classification — see `graphix_compiler::Effect`.
    const EFFECT: Effect;
    /// See `graphix_compiler::BuiltIn::ORDERED`.
    const ORDERED: bool = false;
    const ORDER_ARG: Option<usize> = None;
    const EQ_ARG: Option<usize> = None;
    /// See `graphix_compiler::BuiltIn::BUILT`.
    const BUILT: Option<Built> = None;

    fn init(
        _ctx: &mut CompileCtx,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self::default()
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value>;

    /// See `graphix_compiler::BuiltIn::check`.
    fn check(_env: &Env, _args: &[Type]) -> Result<()> {
        Ok(())
    }

    /// The call's value over arguments that did not fire, without the
    /// effect an `Effect::Io` builtin's `eval` performs.
    fn quiet(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        self.eval(ctx, from)
    }

    fn typecheck0(&mut self, _ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        _ctx: &mut CompileCtx,
        _from: &mut [Node],
        _resolved: &FnType,
    ) -> Result<()> {
        Ok(())
    }
}

#[derive(Debug)]
pub struct CachedArgs<T> {
    /// Set by `sleep()`, taken by the next update.
    woke_pending: bool,
    cached: CachedVals,
    /// The last value `eval` produced; a stale arg refresh re-surfaces
    /// it retagged STALE instead of re-running `eval`.
    last_result: TagValue,
    t: T,
}

impl<T> CachedArgs<T> {
    fn with(woke_pending: bool, cached: CachedVals, t: T) -> Self {
        CachedArgs { woke_pending, cached, last_result: TagValue::phantom(), t }
    }
}

impl<T: EvalCached> BuiltIn for CachedArgs<T> {
    const EFFECT: Effect = T::EFFECT;
    const NAME: &str = T::NAME;
    const ORDERED: bool = T::ORDERED;
    const ORDER_ARG: Option<usize> = T::ORDER_ARG;
    const EQ_ARG: Option<usize> = T::EQ_ARG;
    const BUILT: Option<Built> = T::BUILT;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a graphix_compiler::typ::FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let t = CachedArgs::<T>::with(
            false,
            CachedVals::new(from),
            T::init(ctx, typ, resolved, scope, from, top_id),
        );
        Ok(Box::new(t))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if let Some(built) = T::BUILT
            && (from.len() < built.params.len()
                || (from.len() > built.params.len() && built.vargs.is_none()))
        {
            return Err(PackError::InvalidFormat);
        }
        let woke_pending = bool::decode(buf)?;
        let cached = CachedVals::image_decode(from, buf)?;
        let t = T::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(woke_pending, cached, t)))
    }

    fn check(env: &Env, args: &[Type]) -> Result<()> {
        T::check(env, args)
    }
}

impl<T: EvalCached> Apply for CachedArgs<T> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.woke_pending.encode(buf)?;
        self.cached.image_encode(buf)?;
        self.t.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let woke = std::mem::take(&mut self.woke_pending);
        let (ev, cached, last_result) =
            (&mut self.t, &mut self.cached, &mut self.last_result);
        Self::update_inner(ev, cached, last_result, woke, ctx, from)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, from: &mut [Node]) -> Result<()> {
        self.t.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.t.typecheck1(ctx, from, resolved)
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.woke_pending = true;
        self.cached.evaluated = Evaluated(false);
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.cached.evaluated = Evaluated(false);
    }
}

pub trait EvalCachedAsync: Debug + Default + Send + Sync + ImageState + 'static {
    const NAME: &str;

    /// See `graphix_compiler::BuiltIn::BUILT`.
    const BUILT: Option<Built> = None;

    const CALLS: Calls = Calls::Fifo;

    /// Whether an `eval` may be dropped before it completes. One that may
    /// not (a write cut off mid-way, a read that accumulates, a handshake,
    /// work on a blocking thread, a spawned child) is let finish when its
    /// site sleeps. Either way nothing answers after a sleep: a reply to a
    /// call made before it is dropped, or handed to [`Self::reclaim`]'s
    /// closure. Never `false` under [`Calls::Latest`], which aborts.
    const CANCEL_SAFE: bool = true;

    /// What settles the reply of a call `args` made, for an eval not
    /// cancel-safe: called once, with the reply when its site slept before
    /// answering it (a stream read returns its bytes to the stream), or
    /// with `None` when the site answers it. `None` here: nothing to settle.
    fn reclaim(_args: &Self::Args) -> Option<Reclaim> {
        None
    }

    /// The arguments that leave as data (a store's keys and values):
    /// each abstract value in them is written as its `Cast`
    /// implementation says before `prepare_args`, their tuples, structs,
    /// variants and lists kept as values ([`write_marked_data`]), so keys
    /// differ and order as the program's values do; what the builtin
    /// stores as data it strips (`rep::strip`).
    const DATA_ARGS: &[usize] = &[];

    /// Whether the answer is data read back as the call's resolved success
    /// type: cast to it, which reads an abstract type through its `Cast`
    /// implementation.
    const DATA_RESULT: bool = false;

    type Args: Debug + Any + Send + Sync;

    fn init(
        _ctx: &mut CompileCtx,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self::default()
    }

    /// Take runtime state `init` could not reach (it compiles, the
    /// runtime is not there); runs at each update, before `prepare_args`.
    fn attach(&mut self, _ctx: &mut ExecCtx<'_>) {}

    /// map the final value with access to self and ctx
    fn map_value(&mut self, _ctx: &mut ExecCtx<'_>, v: Value) -> Option<Value> {
        Some(v)
    }

    fn typecheck0(&mut self, _ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        _ctx: &mut CompileCtx,
        _from: &mut [Node],
        _resolved: &FnType,
    ) -> Result<()> {
        Ok(())
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args>;
    fn eval(args: Self::Args) -> impl Future<Output = Value> + Send;
}

impl<T> CachedArgs<T> {
    fn update_inner<'a>(
        ev: &mut T,
        cached: &mut CachedVals,
        last_result: &'a mut TagValue,
        woke: bool,
        ctx: &mut ExecCtx<'_>,
        from: &mut [Node],
    ) -> &'a TagValue
    where
        T: EvalCached,
    {
        // whether the arguments alone decide the value
        let of_args = matches!(T::EFFECT, Effect::Stateless(_) | Effect::Io(_));
        // with no argument that value is a constant: it fires where it is
        // born and stands after, as a literal does
        if from.is_empty() && of_args {
            if cached.evaluated.0 {
                return last_result.ride();
            }
            cached.evaluated = Evaluated(true);
            let born = ctx.event.born();
            return match ev.eval(ctx, cached) {
                Some(v) if born => last_result.set(TagValue::fired(v)),
                Some(v) => last_result.set(TagValue::stale(v)),
                None => last_result.ride(),
            };
        }
        let prod = cached.update_full(ctx, from);
        match prod {
            None => last_result.ride(),
            // a bottom arg bottoms the invocation without calling eval
            Some(t) if cached.any_bottom() => last_result.set_bottom_as(t),
            Some(t) if t.is_fired() => {
                cached.evaluated = Evaluated(true);
                match ev.eval(ctx, cached) {
                    Some(v) => last_result.set(TagValue::tagged(v, t)),
                    // no value this cycle, as a kernel's fast call reads it
                    None => last_result.set_bottom_as(t),
                }
            }
            Some(t) if !last_result.tag().is_bottom() => {
                // Args may have drifted while asleep, or moved. A value
                // the arguments alone decide is recomputed from the
                // present slots, and moved when one did; a stateful one
                // must not be (its last result is its state), and an
                // event it did not take did not move it.
                if of_args && (woke || t.moved()) {
                    cached.evaluated = Evaluated(true);
                    match ev.quiet(ctx, cached) {
                        Some(v) => last_result.set(TagValue::tagged(v, t)),
                        None => last_result.set_bottom_as(t),
                    }
                } else {
                    last_result.retag(Tag::STALE)
                }
            }
            // a bottom eval already gave over these slots stands
            Some(_) if cached.evaluated.0 => last_result.ride(),
            Some(t) => {
                // Nothing to re-surface yet: compute the value once to
                // establish the value channel, quiet.
                cached.evaluated = Evaluated(true);
                let t = if of_args { t } else { Tag::STALE };
                match ev.quiet(ctx, cached) {
                    Some(v) => last_result.set(TagValue::tagged(v, t)),
                    None => last_result.ride(),
                }
            }
        }
    }
}

/// How an async call site runs its invocations.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Calls {
    /// One at a time, in order.
    Fifo,
    /// A new invocation aborts the calls in flight and drops those
    /// queued, so the call answers only its latest arguments; a call that
    /// completed before the abort reached it still answers. Only for an
    /// `eval` that loses nothing when dropped before it completes.
    Latest,
    /// Each at once; the replies come in the order the calls complete.
    Concurrent,
}

/// Settles a reply: takes it back when it will not be answered
/// ([`EvalCachedAsync::reclaim`]).
pub type Reclaim = Box<dyn FnOnce(Option<Value>) + Send>;

/// The replies of a site whose evals finish across a sleep, oldest first,
/// and the sleeps it has had: a reply to a call made before the latest
/// sleep is reclaimed, never answered.
struct KeptReplies {
    sleeps: u64,
    replies: VecDeque<(Value, Option<Reclaim>)>,
    /// calls made before the latest sleep still running: a `Fifo` site's
    /// next call waits for them
    running: usize,
    /// the reply id the site answers under now, which the last of those
    /// calls to finish wakes
    id: BindId,
}

impl KeptReplies {
    fn new(id: BindId) -> Self {
        Self { sleeps: 0, replies: VecDeque::new(), running: 0, id }
    }

    /// Take back every reply waiting, for a sleep, of the `inflight`
    /// calls not answered yet: those not among them still run.
    fn reclaim_all(&mut self, inflight: usize) {
        self.sleeps += 1;
        self.running += inflight.saturating_sub(self.replies.len());
        for (v, reclaim) in self.replies.drain(..) {
            if let Some(reclaim) = reclaim {
                reclaim(Some(v))
            }
        }
    }
}

impl std::fmt::Debug for KeptReplies {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("KeptReplies").field("replies", &self.replies.len()).finish()
    }
}

type Kept = triomphe::Arc<parking_lot::Mutex<KeptReplies>>;

/// The abort for every call a site has in flight: dropping it resolves
/// each call's receiver.
#[derive(Debug)]
struct Abort {
    _tx: oneshot::Sender<()>,
    rx: Shared<oneshot::Receiver<()>>,
}

impl Abort {
    fn new() -> Self {
        let (tx, rx) = oneshot::channel();
        Self { _tx: tx, rx: rx.shared() }
    }
}

#[derive(Debug)]
pub struct CachedArgsAsync<T: EvalCachedAsync> {
    cached: CachedVals,
    var: RtVar,
    queued: VecDeque<T::Args>,
    /// calls spawned under `id` and not answered yet
    inflight: usize,
    /// the reply ids of calls a later one replaced, held until each
    /// answers: one that completed before it was replaced still answers
    replaced: SmallVec<[BindId; 1]>,
    abort: Option<Abort>,
    /// the replies of an eval not [`EvalCachedAsync::CANCEL_SAFE`], oldest
    /// first: they wait here, and the reply variable only wakes the site,
    /// so a sleep can take back those it will not answer
    kept: Option<Kept>,
    /// the error tag a panicking eval answers under, from the call's
    /// declared return type; none when it declares no such error
    panic_tag: Option<ArcStr>,
    /// the type a `DATA_RESULT` answer is read back as, where it holds an
    /// abstract type
    data_result: Option<Type>,
    out: TagValue,
    t: T,
}

/// The type a builtin answering with stored data reads it back as: its
/// success type. Stored data preserves composite kinds and reads
/// abstract types through their Cast implementation.
pub fn data_target(env: &Env, resolved: Option<&FnType>) -> Option<Type> {
    result_cast_type(env, &resolved?.rtype)
}

/// Stored data `v` read back as `t` ([`data_target`]); data it can't be is
/// an error tagged `tag`.
pub fn read_back(ctx: &mut ExecCtx<'_>, t: &Type, tag: &ArcStr, v: Value) -> Value {
    match coretraits::with_display_hooks(ctx, |env| t.cast_marked_value(env, v)) {
        Value::Error(e) => errf!(tag.clone(), "{}", ErrorText(&e)),
        v => v,
    }
}

/// The message an error's payload carries: a variant's one string
/// (`InvalidCast(msg)`), else the payload's naked form.
pub struct ErrorText<'a>(pub &'a Value);

impl std::fmt::Display for ErrorText<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match rep::variant(self.0) {
            Some((_, [Value::String(m)])) => f.write_str(m),
            _ => write!(f, "{}", graphix_compiler::typ::Naked(self.0)),
        }
    }
}

fn data_result<T: EvalCachedAsync>(env: &Env, resolved: Option<&FnType>) -> Option<Type> {
    T::DATA_RESULT.then(|| data_target(env, resolved)).flatten()
}

impl<T: EvalCachedAsync> CachedArgsAsync<T> {
    fn with(
        cached: CachedVals,
        var: RtVar,
        panic_tag: Option<ArcStr>,
        data_result: Option<Type>,
        t: T,
    ) -> Self {
        let kept = (!T::CANCEL_SAFE).then(|| {
            triomphe::Arc::new(parking_lot::Mutex::new(KeptReplies::new(var.id)))
        });
        Self {
            cached,
            var,
            queued: VecDeque::new(),
            inflight: 0,
            replaced: SmallVec::new(),
            abort: None,
            kept,
            panic_tag,
            data_result,
            out: TagValue::phantom(),
            t,
        }
    }

    /// Data that does not cross, answered as the call's declared error.
    fn not_data(&self, why: &impl std::fmt::Display) -> Value {
        match &self.panic_tag {
            Some(tag) => errf!(tag.clone(), "{why}"),
            None => errf!(literal!("InvalidCast"), "{why}"),
        }
    }
}

/// The tag a caught panic answers under: the first variant with one
/// string payload in an error `t` declares.
fn panic_tag(env: &Env, t: &Type) -> Option<ArcStr> {
    fn error_tag(env: &Env, t: &Type) -> Option<ArcStr> {
        match &constructor(env, t)? {
            Type::Set(ts) => ts.iter().find_map(|t| error_tag(env, t)),
            Type::Variant(tag, ps, _) => match &ps[..] {
                [Type::Primitive(p)] if p.exactly_one() == Some(Typ::String) => {
                    Some(tag.clone())
                }
                _ => None,
            },
            _ => None,
        }
    }
    match &constructor(env, t)? {
        Type::Set(ts) => ts.iter().find_map(|t| panic_tag(env, t)),
        Type::Error(e) => error_tag(env, e),
        _ => None,
    }
}

/// The reply of an eval that panicked where the call declares no error
/// to answer with: the call answers nothing.
static PANICKED: std::sync::LazyLock<Value> = std::sync::LazyLock::new(|| {
    errf!(arcstr::literal!("Panicked"), "an async builtin panicked")
});

/// The reply of an eval aborted before it completed: it answers nothing.
static ABORTED: std::sync::LazyLock<Value> = std::sync::LazyLock::new(|| {
    errf!(arcstr::literal!("Aborted"), "an async builtin was aborted")
});

impl<T: EvalCachedAsync> CachedArgsAsync<T> {
    /// Abort the calls in flight, drop those queued and release the reply
    /// ids, which are this call's alone, as is what was stored for them.
    fn release(&mut self, ctx: &mut ExecCtx<'_>) {
        self.drop_calls(ctx);
        self.var.release(ctx);
    }

    /// `release`, then answer under a fresh reply id.
    fn renew(&mut self, ctx: &mut ExecCtx<'_>) {
        self.drop_calls(ctx);
        self.var.remint(ctx);
    }

    /// Abort the calls in flight, drop those queued and release the ids
    /// of the calls replaced.
    fn drop_calls(&mut self, ctx: &mut ExecCtx<'_>) {
        self.abort = None;
        if let Some(kept) = &self.kept {
            kept.lock().reclaim_all(self.inflight)
        }
        self.inflight = 0;
        self.queued.clear();
        for id in self.replaced.drain(..) {
            ctx.release_var(id, self.var.top_id());
        }
    }

    /// Abort the calls in flight for a newer one, answering under a fresh
    /// reply id; the old id stays until its reply comes, since a call that
    /// completed before the abort reached it has already done its work.
    fn replace(&mut self, ctx: &mut ExecCtx<'_>) {
        self.abort = None;
        self.inflight = 0;
        self.queued.clear();
        let old = self.var.fresh(ctx);
        self.replaced.push(old);
    }

    /// Whether calls made before the latest sleep still run, which a
    /// `Fifo` site's next call waits for.
    fn waits_on_old(&self) -> bool {
        T::CALLS == Calls::Fifo
            && self.kept.as_ref().is_some_and(|k| k.lock().running > 0)
    }

    /// Answer `v` as a call in flight would, in a later cycle.
    fn answer_next_cycle(&mut self, ctx: &mut ExecCtx<'_>, v: Value) {
        self.inflight += 1;
        match &self.kept {
            None => ctx.rt.set_var(self.var.id, v),
            Some(kept) => {
                kept.lock().replies.push_front((v, None));
                ctx.rt.set_var(self.var.id, Value::Null)
            }
        }
    }

    /// The reply of the first replaced call that completed, its id
    /// released; another's waits for a later cycle under its own id.
    fn replaced_reply(&mut self, ctx: &mut ExecCtx<'_>) -> Option<Value> {
        let mut reply = None;
        let top_id = self.var.top_id();
        self.replaced.retain(|id| match ctx.event.variables.remove(id) {
            None => true,
            Some(tv) => match tv.value() {
                v if v != *ABORTED && reply.is_some() => {
                    ctx.rt.set_var(*id, v);
                    true
                }
                v => {
                    ctx.release_var(*id, top_id);
                    if v != *ABORTED {
                        reply = Some(v);
                    }
                    false
                }
            },
        });
        reply
    }
}

impl<T: EvalCachedAsync> BuiltIn for CachedArgsAsync<T> {
    const NAME: &str = T::NAME;
    const BUILT: Option<Built> = T::BUILT;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        const {
            assert!(
                T::CANCEL_SAFE || !matches!(T::CALLS, Calls::Latest),
                "a Latest call aborts what it replaces, so its eval must be cancel-safe"
            )
        };
        let var = RtVar::new(ctx, top_id);
        let panic_tag = panic_tag(&ctx.env, &resolved.unwrap_or(typ).rtype);
        let data_result = data_result::<T>(&ctx.env, resolved);
        let t = CachedArgsAsync::<T>::with(
            CachedVals::new(from),
            var,
            panic_tag,
            data_result,
            T::init(ctx, typ, resolved, scope, from, top_id),
        );
        Ok(Box::new(t))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if let Some(built) = T::BUILT
            && (from.len() < built.params.len()
                || (from.len() > built.params.len() && built.vargs.is_none()))
        {
            return Err(PackError::InvalidFormat);
        }
        let cached = CachedVals::image_decode(from, buf)?;
        let var = RtVar::image_decode(ctx, buf)?;
        let panic_tag = Pack::decode(buf)?;
        let data_result = Pack::decode(buf)?;
        let t = T::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(cached, var, panic_tag, data_result, t)))
    }
}

impl<T: EvalCachedAsync> Apply for CachedArgsAsync<T> {
    /// The queue holds arguments already prepared for `eval`, and a
    /// running eval is a task, which exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.queued.is_empty() || self.inflight > 0 || !self.replaced.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.cached.image_encode(buf)?;
        self.var.image_encode(buf)?;
        self.panic_tag.encode(buf)?;
        self.data_result.encode(buf)?;
        self.t.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        self.t.attach(ctx);
        let invocation = self.cached.update(ctx, from);
        let start = invocation == Invocation::Fired;
        let event = ctx.event.variables.remove(&self.var.id);
        let mut reply = match &self.kept {
            None => event.map(|tv| tv.value()),
            Some(kept) if event.is_some() => {
                let mut kept = kept.lock();
                let v = kept.replies.pop_front().map(|(v, reclaim)| {
                    if let Some(reclaim) = reclaim {
                        reclaim(None)
                    }
                    v
                });
                // one answer a cycle: the next wakes the site again
                if !kept.replies.is_empty() {
                    ctx.rt.set_var(self.var.id, Value::Null);
                }
                v
            }
            Some(_) => None,
        };
        if reply.is_some() {
            self.inflight -= 1;
        }
        if let Some(earlier) = self.replaced_reply(ctx) {
            // one answer a cycle: the replaced call's first, this one's next
            if let Some(v) = reply.replace(earlier) {
                self.answer_next_cycle(ctx, v);
            }
        }
        let mut res = reply.and_then(|v| match v {
            v if self.panic_tag.is_none() && v == *PANICKED => None,
            v => self.t.map_value(ctx, v),
        });
        if let (Some(t), Some(v)) = (&self.data_result, &res)
            && !matches!(v, Value::Error(_))
        {
            let tag = self.panic_tag.clone().unwrap_or(literal!("InvalidCast"));
            res = Some(read_back(ctx, t, &tag, res.take().expect("a value")));
        }
        let data;
        let mut not_data = None;
        let cached = match T::DATA_ARGS {
            _ if !start => None,
            [] => Some(&self.cached),
            idx => match self.cached.as_data(ctx, idx) {
                Ok(c) => {
                    data = c;
                    Some(&data)
                }
                Err(e) => {
                    not_data = Some(self.not_data(&format_compact!("{e:#}")));
                    None
                }
            },
        };
        if let Some(cached) = cached
            && let Some(args) = self.t.prepare_args(cached)
        {
            if T::CALLS == Calls::Latest && self.inflight > 0 {
                self.replace(ctx);
            }
            self.queued.push_back(args);
        }
        while (T::CALLS == Calls::Concurrent
            || (self.inflight == 0 && !self.waits_on_old()))
            && let Some(args) = self.queued.pop_front()
        {
            self.inflight += 1;
            let (id, panic_tag) = (self.var.id, self.panic_tag.clone());
            let kept = self.kept.clone().map(|k| {
                let sleeps = k.lock().sleeps;
                (k, sleeps, T::reclaim(&args))
            });
            let aborted = kept
                .is_none()
                .then(|| self.abort.get_or_insert_with(Abort::new).rx.clone());
            let eval = std::panic::AssertUnwindSafe(T::eval(args)).catch_unwind();
            ctx.rt.spawn_var(async move {
                let outcome = match aborted {
                    Some(aborted) => {
                        match future::select(std::pin::pin!(eval), aborted).await {
                            future::Either::Left((res, _)) => Some(res),
                            future::Either::Right(_) => None,
                        }
                    }
                    None => Some(eval.await),
                };
                let v = match outcome {
                    Some(Ok(v)) => v,
                    // a panicking eval still answers, so the site runs its next call
                    Some(Err(_)) => {
                        log::error!(target: graphix_compiler::FAILURE_TARGET, "{} panicked", T::NAME);
                        match &panic_tag {
                            Some(tag) => errf!(tag.clone(), "{} panicked", T::NAME),
                            None => PANICKED.clone(),
                        }
                    }
                    None => ABORTED.clone(),
                };
                match kept {
                    None => (id, v),
                    Some((kept, sleeps, reclaim)) => {
                        let mut kept = kept.lock();
                        if kept.sleeps == sleeps {
                            kept.replies.push_back((v, reclaim));
                            return (id, Value::Null);
                        }
                        if let Some(reclaim) = reclaim {
                            reclaim(Some(v))
                        }
                        kept.running -= 1;
                        match kept.running {
                            // the last call before the sleep lets the queue go on
                            0 => (kept.id, Value::Null),
                            _ => (id, Value::Null),
                        }
                    }
                }
            });
        }
        let res = match (res, not_data) {
            // a completed reply from a prior invocation wins the cycle
            (Some(v), Some(e)) => {
                self.answer_next_cycle(ctx, e);
                Some(v)
            }
            (res, e) => res.or(e),
        };
        match res {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => match invocation {
                Invocation::Bottom(tag) => self.out.set_bottom_as(tag),
                Invocation::Quiet | Invocation::Fired => self.out.ride(),
            },
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, from: &mut [Node]) -> Result<()> {
        self.t.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.data_result = data_result::<T>(&ctx.env, Some(resolved));
        self.t.typecheck1(ctx, from, resolved)
    }

    // XCR claude for gemini: [bug/high] `CachedArgsAsync::delete` runs `release` ->
    // `drop_calls`, which drops `self.abort` and aborts calls in flight even when the
    // eval is not `EvalCachedAsync::CANCEL_SAFE` (`self.kept.is_some()`), because every
    // spawned task selects on `aborted`. Unlike `CachedArgsAsync::sleep` (which leaves
    // `self.abort` intact so the future finishes and `KeptReplies::reclaim_all` returns
    // unread bytes to the stream), deleting a site—such as restarting a `fresh` block,
    // removing a collection slot, or replacing a callee—drops a `Read::read_exact` or
    // `Read::read_all` future mid-way and permanently loses bytes already taken from
    // the stream (or cuts `Write::write_exact` mid-write), violating
    // `design/async_sleep_outputs.md`. Spawn calls for sites with `self.kept.is_some()`
    // without selecting on `self.abort` (nothing else cancels them, as `Calls::Latest`
    // requires `CANCEL_SAFE` and `renew` is only for cancel-safe sleep) so
    // `KeptReplies::reclaim_all` in `drop_calls` reclaims their replies cleanly. probe:
    // design/review-2026-12-12/repro/x-node-contract-delete-aborts-read-exact.gx
    // (x-node-contract-01)
    // 2026-12-13 gemini: Skipped abort select when self.kept.is_some() (!CANCEL_SAFE)
    // in CachedArgsAsync so delete lets in-flight futures finish and
    // KeptReplies::reclaim_all returns unread bytes cleanly; pinned in
    // lang::cr_w2c::x_node_contract_01_fresh_delete_reclaims_read_exact_bytes.
    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.release(ctx);
        self.cached.clear();
    }

    /// Nothing made before a sleep answers after it: the calls in flight
    /// are aborted and those queued dropped, under a fresh reply id. An
    /// eval not cancel-safe is let finish instead, its replies taken back
    /// ([`EvalCachedAsync::reclaim`]).
    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match &self.kept {
            None => self.renew(ctx),
            Some(kept) => {
                let mut kept = kept.lock();
                kept.reclaim_all(self.inflight);
                self.queued.clear();
                self.inflight = 0;
                self.var.remint(ctx);
                kept.id = self.var.id;
            }
        }
    }

    /// Born again, the site holds no answer: its last one was the last
    /// run's.
    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.out = TagValue::phantom();
    }
}

#[builtin]
fn core_is_err(e: &Value) -> bool {
    matches!(e, Value::Error(_))
}

#[builtin]
fn core_error(e: &Value) -> Value {
    Value::Error(e.clone().into())
}

#[derive(Debug)]
struct FilterErr {
    out: Resident,
}

impl FilterErr {
    fn new() -> Self {
        Self { out: Resident::phantom() }
    }
}

impl BuiltIn for FilterErr {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_filter_err::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new()))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_filter_err::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new()))
    }
}

impl Apply for FilterErr {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let x = from[crate::sig::core_filter_err::index::e].update(ctx);
        if let Some(bottom) = self.out.eclipse([x.tag()]) {
            return bottom;
        }
        match seam_tick(x) {
            Some(tv) if tv.with_value(|v| matches!(v, Value::Error(_))) => {
                self.out.set(TagValue::fired(tv.value_cloned()))
            }
            _ => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.out.clear();
    }
}

#[derive(Debug)]
struct Once {
    val: bool,
    out: TagValue,
}

impl Once {
    fn with(val: bool) -> Self {
        Once { val, out: TagValue::phantom() }
    }
}

impl BuiltIn for Once {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_once::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Once::with(bool::decode(buf)?)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_once::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Once::with(false)))
    }
}

impl Apply for Once {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.val.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let Some(v) = from.get_mut(crate::sig::core_once::index::v) else {
            return self.out.ride();
        };
        let x = v.update(ctx);
        if self.val {
            return self.out.ride();
        }
        if let Some(bottom) = bottom_of([x.tag()]) {
            return bottom;
        }
        match seam_tick(x) {
            Some(tv) => {
                self.val = true;
                self.out.set(TagValue::fired(tv.value_cloned()))
            }
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.val = false;
        self.out = TagValue::phantom();
    }
}

/// Set the count `#n` gives take and skip: a fired `#n` restarts it, and
/// a standing one seeds a count not running (after a rebirth, or at a
/// birth whose fire a sibling consumed).
fn seed_count(n: &TagValue, left: &mut Option<usize>) {
    if let Some(tv) = seam_value(n)
        && (tv.is_fired() || left.is_none())
        && let Ok(n) = tv.value_cloned().cast_to::<i64>()
    {
        // a negative count is none
        *left = Some(n.max(0) as usize)
    }
}

/// `take` (`TAKE`) passes `#n` updates and drops the rest; `skip` drops
/// `#n` updates and passes the rest.
#[derive(Debug)]
struct Counted<const TAKE: bool> {
    n: Option<usize>,
    out: Resident,
}

impl<const TAKE: bool> Counted<TAKE> {
    fn with(n: Option<usize>) -> Self {
        Counted { n, out: Resident::phantom() }
    }

    const N: usize = if TAKE {
        crate::sig::core_take::index::n
    } else {
        crate::sig::core_skip::index::n
    };
    const E: usize = if TAKE {
        crate::sig::core_take::index::e
    } else {
        crate::sig::core_skip::index::e
    };
}

type Take = Counted<true>;
type Skip = Counted<false>;

impl<const TAKE: bool> BuiltIn for Counted<TAKE> {
    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let arity = if TAKE {
            crate::sig::core_take::ARITY
        } else {
            crate::sig::core_skip::ARITY
        };
        if from.len() != arity {
            return Err(PackError::InvalidFormat);
        }
        let n = Option::<u64>::decode(buf)?
            .map(|n| usize::try_from(n).map_err(|_| PackError::InvalidFormat))
            .transpose()?;
        Ok(Box::new(Self::with(n)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str =
        if TAKE { crate::sig::core_take::NAME } else { crate::sig::core_skip::NAME };

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::with(None)))
    }
}

impl<const TAKE: bool> Apply for Counted<TAKE> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.n.map(|n| n as u64).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let n = from[Self::N].update(ctx);
        let n_tag = n.tag();
        seed_count(n, &mut self.n);
        let x = from[Self::E].update(ctx);
        if TAKE && self.n == Some(0) {
            return self.out.ride();
        }
        if let Some(bottom) = self.out.eclipse([n_tag, x.tag()]) {
            return bottom;
        }
        let res = seam_tick(x).and_then(|tv| {
            let counting = matches!(self.n, Some(n) if n > 0);
            if let Some(n) = &mut self.n
                && *n > 0
            {
                *n -= 1;
            }
            // take passes while its count runs; skip once it has run out,
            // or when it has none
            (counting == TAKE).then(|| TagValue::fired(tv.value_cloned()))
        });
        match res {
            Some(tv) => self.out.set(tv),
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.n = None;
        self.out.clear();
    }
}

fn fc_all(args: &[Value]) -> Option<Value> {
    let [a, args @ ..] = args else { return None };
    args.iter().all(|v| v == a).then(|| a.clone())
}

/// `all`: its first argument when every argument equals it, references
/// compared by what they name, as `==` compares them.
#[derive(Debug, Default)]
pub(crate) struct AllEv {
    /// per-argument types, when any argument may hold references
    refs: Option<Box<[Type]>>,
}

impl AllEv {
    fn ref_types(env: &Env, from: &[Node]) -> Option<Box<[Type]>> {
        from.iter()
            .any(|n| n.typ().compares_refs(env))
            .then(|| from.iter().map(|n| n.typ().clone()).collect())
    }
}

impl ImageState for AllEv {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        match &self.refs {
            None => false.encode(buf),
            Some(ts) => {
                true.encode(buf)?;
                encode_varint(ts.len() as u64, buf);
                for t in ts {
                    t.encode(buf)?;
                }
                Ok(())
            }
        }
    }

    fn image_decode(_ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        let refs = match bool::decode(buf)? {
            false => None,
            true => {
                let n = decode_varint(buf)? as usize;
                if n > netidx_core::pack::MAX_VEC {
                    return Err(PackError::TooBig);
                }
                let mut ts = Vec::with_capacity(n);
                for _ in 0..n {
                    ts.push(Type::decode(buf)?);
                }
                Some(ts.into_boxed_slice())
            }
        };
        Ok(Self { refs })
    }
}

impl EvalCached for AllEv {
    const EFFECT: Effect =
        Effect::Stateless(Some(graphix_compiler::FastCall::Plain(fc_all)));
    const NAME: &str = crate::sig::core_all::NAME;
    const EQ_ARG: Option<usize> = Some(crate::sig::core_all::index::a);

    fn init(
        ctx: &mut CompileCtx,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        // XCR gemini for gemini: [bug/high] `AllEv::init` inspects only the first
        // argument's type (`from.get(a::a)`) and `AllEv::eval` passes that single
        // `Type` to `ExecCtx::ref_targets` for every variadic argument. When the first
        // argument is `r: &i64` and a later argument is `x: [&i64, Array<&i64>] = [r]`
        // (or `Any`), `ref_targets` normalizes `[r]` under `&i64` instead of its own
        // type, causing `all(r, x)` to falsely equate `r == [r]` and emit `r` while
        // `all(x, r)` returns bottom. Store per-argument types whenever any argument
        // satisfies `compares_refs`, pass each argument's own type to
        // `ExecCtx::ref_targets` in `AllEv::eval`, and update `AllEv`'s `ImageState`
        // encode/decode accordingly. probe:
        // design/review-2026-12-12/repro/x-xcr-data-nodes-all-asymmetric-ref-eq.gx
        // (x-xcr-data-nodes-09)
        // 2026-12-13 gemini: Stored per-argument types Box<[Type]> in AllEv (with
        // updated ImageState codec and with_value_hooks) so each variadic argument
        // normalizes under its own type; pinned in
        // lang::cr_w2c::x_xcr_data_nodes_09_all_asymmetric_ref_eq.
        Self { refs: Self::ref_types(&ctx.env, from) }
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        use crate::sig::core_all::index as a;
        let Some(typs) = &self.refs else { return fast_eval(ctx, fc_all, from) };
        let hd = from.value(a::a)?;
        let hd_t = typs.get(a::a)?;
        let named = ctx.ref_targets(hd_t, hd);
        for (t, v) in typs.iter().zip(from.values()).skip(a::args) {
            let v = ctx.ref_targets(t, v?);
            if !coretraits::with_value_hooks(ctx, || v == named) {
                return None;
            }
        }
        Some(hd.clone())
    }
}

pub(crate) type All = CachedArgs<AllEv>;

/// The least (`keep` = Less) or greatest of `a` and `args`, each compared
/// as a whole value, as `fn(a: 'a, @args: 'a) -> 'a` promises.
fn extremum<'a>(a: &'a Value, args: &'a [Value], keep: std::cmp::Ordering) -> Value {
    let mut res = a;
    for v in args {
        if v.partial_cmp(res) == Some(keep) {
            res = v
        }
    }
    res.clone()
}

#[builtin(ordered(a..=args))]
fn core_min(a: &Value, args: &[Value]) -> Value {
    extremum(a, args, std::cmp::Ordering::Less)
}

#[builtin(ordered(a..=args))]
fn core_max(a: &Value, args: &[Value]) -> Value {
    extremum(a, args, std::cmp::Ordering::Greater)
}

#[builtin]
fn core_and(args: &[Value]) -> bool {
    args.iter().all(|v| *v == Value::Bool(true))
}

#[builtin]
fn core_or(args: &[Value]) -> bool {
    args.iter().any(|v| *v == Value::Bool(true))
}

macro_rules! int_binop {
    ($l:expr, $r:expr, $op:tt) => {
        match ($l, $r) {
            (Value::U8(l), Value::U8(r)) => Some(Value::U8(l $op r)),
            (Value::I8(l), Value::I8(r)) => Some(Value::I8(l $op r)),
            (Value::U16(l), Value::U16(r)) => Some(Value::U16(l $op r)),
            (Value::I16(l), Value::I16(r)) => Some(Value::I16(l $op r)),
            (Value::U32(l), Value::U32(r)) => Some(Value::U32(l $op r)),
            (Value::V32(l), Value::V32(r)) => Some(Value::V32(l $op r)),
            (Value::I32(l), Value::I32(r)) => Some(Value::I32(l $op r)),
            (Value::Z32(l), Value::Z32(r)) => Some(Value::Z32(l $op r)),
            (Value::U64(l), Value::U64(r)) => Some(Value::U64(l $op r)),
            (Value::V64(l), Value::V64(r)) => Some(Value::V64(l $op r)),
            (Value::I64(l), Value::I64(r)) => Some(Value::I64(l $op r)),
            (Value::Z64(l), Value::Z64(r)) => Some(Value::Z64(l $op r)),
            _ => None,
        }
    };
}

macro_rules! int_shift {
    ($l:expr, $r:expr, $method:ident) => {
        match ($l, $r) {
            (Value::U8(l), Value::U8(r)) => Some(Value::U8(l.$method(*r as u32))),
            (Value::I8(l), Value::I8(r)) => Some(Value::I8(l.$method(*r as u32))),
            (Value::U16(l), Value::U16(r)) => Some(Value::U16(l.$method(*r as u32))),
            (Value::I16(l), Value::I16(r)) => Some(Value::I16(l.$method(*r as u32))),
            (Value::U32(l), Value::U32(r)) => Some(Value::U32(l.$method(*r as u32))),
            (Value::V32(l), Value::V32(r)) => Some(Value::V32(l.$method(*r as u32))),
            (Value::I32(l), Value::I32(r)) => Some(Value::I32(l.$method(*r as u32))),
            (Value::Z32(l), Value::Z32(r)) => Some(Value::Z32(l.$method(*r as u32))),
            (Value::U64(l), Value::U64(r)) => Some(Value::U64(l.$method(*r as u32))),
            (Value::V64(l), Value::V64(r)) => Some(Value::V64(l.$method(*r as u32))),
            (Value::I64(l), Value::I64(r)) => Some(Value::I64(l.$method(*r as u32))),
            (Value::Z64(l), Value::Z64(r)) => Some(Value::Z64(l.$method(*r as u32))),
            _ => None,
        }
    };
}

#[builtin]
fn core_bit_and(a: &Value, b: &Value) -> Option<Value> {
    int_binop!(a, b, &)
}

#[builtin]
fn core_bit_or(a: &Value, b: &Value) -> Option<Value> {
    int_binop!(a, b, |)
}

#[builtin]
fn core_bit_xor(a: &Value, b: &Value) -> Option<Value> {
    int_binop!(a, b, ^)
}

#[builtin]
fn core_shl(a: &Value, b: &Value) -> Option<Value> {
    int_shift!(a, b, wrapping_shl)
}

#[builtin]
fn core_shr(a: &Value, b: &Value) -> Option<Value> {
    int_shift!(a, b, wrapping_shr)
}

#[builtin]
fn core_bit_not(a: &Value) -> Option<Value> {
    match a {
        Value::U8(v) => Some(Value::U8(!v)),
        Value::I8(v) => Some(Value::I8(!v)),
        Value::U16(v) => Some(Value::U16(!v)),
        Value::I16(v) => Some(Value::I16(!v)),
        Value::U32(v) => Some(Value::U32(!v)),
        Value::V32(v) => Some(Value::V32(!v)),
        Value::I32(v) => Some(Value::I32(!v)),
        Value::Z32(v) => Some(Value::Z32(!v)),
        Value::U64(v) => Some(Value::U64(!v)),
        Value::V64(v) => Some(Value::V64(!v)),
        Value::I64(v) => Some(Value::I64(!v)),
        Value::Z64(v) => Some(Value::Z64(!v)),
        _ => None,
    }
}

/// Feeds each input value to `pred` and emits it when `pred` returns
/// `true`. A new input arriving while `pred` is still working replaces
/// the pending value; wrap with `queue` for strict pairing.
#[derive(Debug)]
struct Filter {
    pred: genn::Callback,
    pending: Option<Value>,
    out: Resident,
}

impl Filter {
    fn with(pred: genn::Callback) -> Self {
        Self { pred, pending: None, out: Resident::phantom() }
    }
}

impl BuiltIn for Filter {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_filter::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a graphix_compiler::typ::FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        use crate::sig::core_filter::{ARITY, index as a};
        match from.len() {
            ARITY => {
                let ptyp = match &resolved.unwrap_or(typ).args[a::f].typ {
                    Type::Fn(ft) => ft.clone(),
                    t => bail!("expected a function not {t}"),
                };
                let pred = genn::Callback::new(ctx, scope, &ptyp, &["x"], top_id)?;
                Ok(Box::new(Self::with(pred)))
            }
            _ => bail!("expected two arguments"),
        }
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_filter::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let pred = genn::Callback::image_decode(ctx, buf)?;
        if pred.args().len() != 1 {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::with(pred)))
    }
}

impl Apply for Filter {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.pending.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.pred.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_filter::index as a;
        // XCR gemini for gemini: [bug/high] `Filter::update` (and `Group::update` in
        // `graphix-package-array`) silently ignore `from[a::f]` transitioning to
        // bottom: both only update `self.pred` inside `if let Some(tv) =
        // seam_value(...)` and omit `f`'s tag from `self.out.eclipse` / `bottom_of`.
        // When the predicate `f` becomes `never()`, `filter(x, f)` (and `array::group`)
        // neither goes bottom nor stops filtering—it keeps firing events using the dead
        // previous predicate indefinitely, violating `design/representable_bottom.md`.
        // Capture `f`'s tag, include it in `self.out.eclipse` / `bottom_of` (preserving
        // `Tag::MOVED`), and stop running `self.pred` with the stale function while `f`
        // is bottom in both `Filter::update` and `Group::update`. probe:
        // design/review-2026-12-12/repro/x-sleep-wake-filter-group-fn-bottom.gx
        // (x-sleep-wake-11)
        // 2026-12-13 gemini: Tracked predicate f's bottom tag in Filter::update and
        // array::Group::update (moving GroupInFlight::Sent -> Resend on f bottom) so
        // both go bottom with MOVED and stop using dead predicates; pinned in
        // lang::cr_w2c::x_sleep_wake_11_filter_and_group_predicate_bottom.
        let f = from[a::f].update(ctx);
        let f_tag = f.tag();
        if let Some(tv) = seam_value(f) {
            self.pred.feed_fn(ctx, tv.clone());
        }
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        if f_tag.is_bottom() {
            self.pending = None;
            return self.out.eclipse([f_tag, x_tag]).expect("f is bottom");
        }
        if let Some(tv) = seam_value(x) {
            self.pending = Some(tv.value_cloned());
            self.pred.feed_arg(ctx, 0, tv.clone());
        }
        let pred = self.pred.update(ctx);
        if let Some(bottom) = self.out.eclipse([f_tag, x_tag, pred.tag()]) {
            return bottom;
        }
        let res = seam_tick(pred).and_then(|b| match b.value_cloned() {
            Value::Bool(true) => self.pending.clone().map(|v| TagValue::fired(v)),
            _ => None,
        });
        match res {
            Some(tv) => self.out.set(tv),
            None => self.out.ride(),
        }
    }

    fn typecheck0(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
    ) -> anyhow::Result<()> {
        self.pred.typecheck0(ctx)
    }

    fn refs(&self, refs: &mut Refs) {
        self.pred.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pred.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pred.sleep(ctx);
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.pending = None;
        self.out.clear();
    }
}

#[derive(Debug)]
struct Queue {
    triggered: usize,
    /// Each waiting value with its arrival number.
    queue: VecDeque<(u64, Value)>,
    /// How many values have arrived.
    pushed: u64,
    /// The values numbered below it were flushed, even those that had not
    /// arrived yet.
    floor: u64,
    sent: InFlight<(u64, Value)>,
    var: RtVar,
    out: Resident,
}

impl Queue {
    fn new(var: RtVar) -> Self {
        Self {
            triggered: 0,
            queue: VecDeque::new(),
            pushed: 0,
            floor: 0,
            sent: InFlight::default(),
            var,
            out: Resident::phantom(),
        }
    }
}

impl BuiltIn for Queue {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_queue::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }

    const NAME: &str = crate::sig::core_queue::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        match from.len() {
            crate::sig::core_queue::ARITY => {
                Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
            }
            _ => {
                bail!("queue: expected four arguments (#clock, #flush, #flush_before, v)")
            }
        }
    }
}

impl Apply for Queue {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // banked fires and arrivals exist only once a cycle ran
        if self.triggered > 0 || self.pushed > 0 || !self.sent.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_queue::index as a;
        let fired = seam_tick(from[a::clock].update(ctx)).is_some();
        let cleared = seam_tick(from[a::flush].update(ctx)).is_some();
        let before = seam_tick(from[a::flush_before].update(ctx));
        let before = before.and_then(|tv| match tv.value_cloned() {
            Value::I64(n) => Some(n),
            _ => None,
        });
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        if fired {
            self.triggered += 1;
        }
        if cleared {
            self.queue.clear();
            self.floor = self.floor.max(self.pushed);
        }
        if let Some(n) = before {
            self.floor = self.floor.max(n.max(0) as u64);
            let floor = self.floor;
            self.queue.retain(|(i, _)| *i >= floor);
        }
        if let Some(tv) = seam_tick(x) {
            if self.pushed >= self.floor {
                self.queue.push_back((self.pushed, tv.value_cloned()));
            }
            self.pushed += 1;
        }
        let bottom = bottom_of([x_tag]);
        let received = match self.sent.receive_item(ctx, &self.var) {
            Some(((i, _), v)) if i >= self.floor => Some(v),
            Some(_) => {
                self.triggered += 1;
                None
            }
            None => None,
        };
        while self.triggered > 0
            && let Some((i, v)) = self.queue.pop_front()
        {
            self.triggered -= 1;
            self.sent.send(ctx, &self.var, (i, v.clone()), v);
        }
        match received {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride_or(bottom),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        let back: SmallVec<[(u64, Value); 4]> = self.sent.take_back().collect();
        self.triggered += back.len();
        for item in back.into_iter().rev() {
            if item.0 >= self.floor {
                self.queue.push_front(item)
            }
        }
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.triggered = 0;
        self.pushed = 0;
        self.floor = 0;
        self.out.clear();
    }
}

#[derive(Debug)]
struct Hold {
    triggered: usize,
    current: Option<Value>,
    out: TagValue,
}

impl Hold {
    fn with(triggered: usize, current: Option<Value>) -> Self {
        Self { triggered, current, out: TagValue::phantom() }
    }
}

impl BuiltIn for Hold {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_hold::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let triggered =
            usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)?;
        let current = Pack::decode(buf)?;
        Ok(Box::new(Self::with(triggered, current)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_hold::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        match from.len() {
            crate::sig::core_hold::ARITY => Ok(Box::new(Self::with(0, None))),
            _ => bail!("expected two arguments"),
        }
    }
}

impl Apply for Hold {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        encode_varint(self.triggered as u64, buf);
        self.current.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_hold::index as a;
        let mut ticked = false;
        if seam_tick(from[a::clock].update(ctx)).is_some() {
            self.triggered += 1;
            ticked = true;
        }
        if let Some(tv) = seam_tick(from[a::v].update(ctx)) {
            self.current = Some(tv.value_cloned());
            ticked = true;
        }
        if self.triggered > 0
            && ticked
            && let Some(v) = self.current.take()
        {
            self.triggered -= 1;
            self.out.set(TagValue::fired(v))
        } else {
            self.out.ride()
        }
    }

    fn delete(&mut self, _: &mut ExecCtx<'_>) {}

    fn sleep(&mut self, _: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.triggered = 0;
        self.current = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
enum RangeItem {
    /// Half-open span `[next, end)` with `next < end`.
    Span { next: i64, end: i64 },
    /// Deferred error queued behind any earlier elements.
    Err(Value),
}

#[derive(Debug)]
struct Range {
    var: RtVar,
    args: CachedVals,
    queue: VecDeque<RangeItem>,
    in_flight: bool,
    out: TagValue,
}

impl Range {
    fn with(var: RtVar, args: CachedVals) -> Self {
        Range {
            var,
            args,
            queue: VecDeque::new(),
            in_flight: false,
            out: TagValue::phantom(),
        }
    }

    fn pump(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.in_flight {
            return;
        }
        let Some(front) = self.queue.front_mut() else {
            return;
        };
        let next_val = match front {
            RangeItem::Span { next, end } => {
                let v = *next;
                if v + 1 < *end {
                    *next = v + 1;
                } else {
                    self.queue.pop_front();
                }
                Value::I64(v)
            }
            RangeItem::Err(_) => match self.queue.pop_front() {
                Some(RangeItem::Err(e)) => e,
                _ => unreachable!(),
            },
        };
        ctx.rt.set_var(self.var.id, next_val);
        self.in_flight = true;
    }
}

impl BuiltIn for Range {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_range::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let var = RtVar::image_decode(ctx, buf)?;
        let args = CachedVals::image_decode(from, buf)?;
        Ok(Box::new(Self::with(var, args)))
    }

    const NAME: &str = crate::sig::core_range::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let var = RtVar::new(ctx, top_id);
        let args = CachedVals::new(from);
        Ok(Box::new(Self::with(var, args)))
    }
}

impl Apply for Range {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.in_flight || !self.queue.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
        self.args.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_range::index as a;
        let invocation = self.args.update(ctx, from);
        let delivered = ctx.event.variables.get(&self.var.id).map(|tv| tv.value_cloned());
        if delivered.is_some() {
            self.in_flight = false;
        }
        if invocation == Invocation::Fired {
            match (self.args.value(a::i), self.args.value(a::j)) {
                (Some(Value::I64(i)), Some(Value::I64(j))) if i <= j => {
                    if i < j {
                        self.queue.push_back(RangeItem::Span { next: *i, end: *j });
                    }
                }
                _ => {
                    let e = literal!("RangeError");
                    self.queue.push_back(RangeItem::Err(err!(
                        e,
                        "invalid args i must be <= j"
                    )));
                }
            }
        }
        self.pump(ctx);
        match delivered {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => match invocation {
                Invocation::Bottom(tag) => self.out.set_bottom_as(tag),
                _ => self.out.ride(),
            },
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        self.queue.clear();
        self.in_flight = false;
        self.out = TagValue::phantom();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.in_flight = false;
        self.out = TagValue::phantom();
    }
}

/// Where a throttle stands between emissions.
#[derive(Debug, Clone, Copy)]
enum Run {
    /// nothing emitted since it started or was reborn
    Idle,
    /// emitted at `last`, nothing held
    Open { last: Instant },
    /// emitted at `last`; `tid`'s timer releases the value held
    Pending { last: Instant, tid: BindId },
    /// emitted at `last`, a value held across a sleep: its timer starts
    /// again at the next update
    Held { last: Instant },
}

#[derive(Debug)]
struct Throttle {
    wait: Duration,
    run: Run,
    top_id: ExprId,
    last_v: Option<Value>,
    out: Resident,
}

impl Throttle {
    fn with(wait: Duration, top_id: ExprId, last_v: Option<Value>) -> Self {
        Self { wait, run: Run::Idle, top_id, last_v, out: Resident::phantom() }
    }
}

impl BuiltIn for Throttle {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_throttle::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let wait = Duration::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let last_v = Pack::decode(buf)?;
        Ok(Box::new(Self::with(wait, top_id, last_v)))
    }

    const NAME: &str = crate::sig::core_throttle::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::with(Duration::ZERO, top_id, None)))
    }
}

impl Apply for Throttle {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // a running timer and its wall-clock mark exist only once a cycle ran
        if !matches!(self.run, Run::Idle) {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.wait.encode(buf)?;
        self.top_id.encode(buf)?;
        self.last_v.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        // A standing or fired duration retunes the wait; only a fired
        // delivery of the throttled arg is an event to throttle.
        use crate::sig::core_throttle::index as a;
        let rate = from[a::rate].update(ctx);
        let rate_tag = rate.tag();
        let new_wait = seam_value(rate)
            .and_then(|tv| {
                tv.with_value(|v| match v {
                    Value::Duration(d) => Some(**d),
                    _ => None,
                })
            })
            .filter(|d| *d != self.wait);
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        let mut up1 = false;
        // XCR gemini for gemini: [bug/high] `Throttle::update` and `AfterIdle::update`
        // in `graphix-package-sys` overwrite `self.last_v` on every non-bottom
        // `seam_value` even when `tv.is_fired()` is false, so a value that changed
        // while the arm slept (`Tag::MOVED` / standing on wake) silently replaces the
        // held pre-sleep event. In addition, `Throttle::update` runs `maybe_schedule!`
        // on `Run::Held` during the wake cycle, synchronously emitting
        // `TagValue::fired` on wake when the window elapsed while asleep—violating both
        // `design/bind_driven_bodies.md` and `design/async_sleep_outputs.md`. Guard
        // `self.last_v` updates with `if tv.is_fired()` in both `Throttle::update` and
        // `AfterIdle::update`, and in `Throttle::update`'s `Run::Held` branch arm a
        // timer rather than emitting synchronously on wake. probe:
        // design/review-2026-12-12/repro/x-sleep-wake-throttle-after-idle-wake.gx
        // (x-sleep-wake-10)
        // 2026-12-13 gemini: Guarded last_v updates with seam_tick in Throttle::update
        // and AfterIdle::update (keeping initial timeout_up fallback), and armed a
        // timer on Run::Held wake in Throttle::update instead of emitting
        // synchronously; pinned in
        // lang::cr_w2c::x_sleep_wake_10_throttle_and_after_idle_preserve_held_on_wake.
        if let Some(tv) = seam_tick(x) {
            up1 = true;
            self.last_v = Some(tv.value_cloned());
        }
        // a value held for a timer delivers; a bottom stands in place of
        // a ride
        let bottom = bottom_of([rate_tag, x_tag]);
        macro_rules! ride {
            () => {
                return self.out.ride_or(bottom)
            };
        }
        macro_rules! emit {
            () => {{
                match self.last_v.clone() {
                    Some(v) => return self.out.set(TagValue::fired(v)),
                    None => ride!(),
                }
            }};
        }
        // emit now if the wait since `last` has passed, else hold the
        // value for a timer
        macro_rules! maybe_schedule {
            ($last:expr) => {{
                let (last, now) = ($last, Instant::now());
                if now - last >= self.wait {
                    self.run = Run::Open { last: now };
                    emit!()
                } else {
                    let tid = BindId::new();
                    ctx.ref_var(tid, self.top_id);
                    ctx.rt.set_timer(tid, self.wait - (now - last));
                    self.run = Run::Pending { last, tid };
                    ride!()
                }
            }};
        }
        if let Some(d) = new_wait {
            self.wait = d;
            if let Run::Pending { last, tid } = self.run {
                ctx.release_var(tid, self.top_id);
                maybe_schedule!(last)
            }
        }
        if let Run::Held { last } = self.run {
            let rem =
                self.wait.saturating_sub(Instant::now().saturating_duration_since(last));
            let tid = BindId::new();
            ctx.ref_var(tid, self.top_id);
            ctx.rt.set_timer(tid, rem);
            self.run = Run::Pending { last, tid };
            if !up1 {
                ride!()
            }
        }
        if up1 {
            match self.run {
                Run::Idle => {
                    self.run = Run::Open { last: Instant::now() };
                    emit!()
                }
                Run::Open { last } => maybe_schedule!(last),
                Run::Pending { .. } | Run::Held { .. } => (),
            }
        }
        if let Run::Pending { tid, .. } = self.run
            && ctx.event.variables.contains_key(&tid)
        {
            ctx.release_var(tid, self.top_id);
            self.run = Run::Open { last: Instant::now() };
            emit!()
        }
        ride!()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Run::Pending { tid, .. } = self.run {
            ctx.release_var(tid, self.top_id);
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.delete(ctx);
        if let Run::Pending { last, .. } = self.run {
            self.run = Run::Held { last };
        }
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.run = Run::Idle;
        self.last_v = None;
        self.out.clear();
    }
}

#[derive(Debug)]
struct Count {
    count: i64,
    out: Resident,
}

impl Count {
    fn with(count: i64) -> Self {
        Count { count, out: Resident::phantom() }
    }
}

impl BuiltIn for Count {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_count::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Count::with(i64::decode(buf)?)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_count::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Count::with(0)))
    }
}

impl Apply for Count {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.count.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let x = from[crate::sig::core_count::index::x].update(ctx);
        if let Some(bottom) = self.out.eclipse([x.tag()]) {
            return bottom;
        }
        match seam_tick(x) {
            Some(_) => {
                self.count += 1;
                self.out.set(TagValue::fired(Value::I64(self.count)))
            }
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.count = 0;
        self.out.clear();
    }
}

#[derive(Debug, netidx_derive::IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum MeanError {
    MeanError(ArcStr),
}

#[builtin]
fn core_mean(v: &Value, args: &[Value]) -> Result<f64, MeanError> {
    let mut total = 0.;
    let mut samples = 0;
    for v in spread(std::slice::from_ref(v)).chain(spread(args)) {
        total += v.clone().cast_to::<f64>().map_err(|e| {
            MeanError::MeanError(format_compact!("{e:#}").as_str().into())
        })?;
        samples += 1;
    }
    match samples {
        0 => Err(MeanError::MeanError(literal!("mean requires at least one argument"))),
        n => Ok(total / n as f64),
    }
}

/// The last value, as compared; the output; the argument type when it
/// holds a reference, which compares by what it names.
#[derive(Debug)]
struct Uniq(Option<Value>, TagValue, Option<Type>);

impl Uniq {
    fn new(ctx: &CompileCtx, last: Option<Value>, from: &[Node]) -> Self {
        let refs = from
            .get(crate::sig::core_uniq::index::v)
            .map(|n| n.typ())
            .filter(|t| t.compares_refs(&ctx.env));
        Self(last, TagValue::phantom(), refs.cloned())
    }
}

impl BuiltIn for Uniq {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_uniq::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Uniq::new(ctx, Pack::decode(buf)?, from)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_uniq::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Uniq::new(ctx, None, from)))
    }
}

impl Apply for Uniq {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.0.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let (last, out) = (&mut self.0, &mut self.1);
        let tv = from[crate::sig::core_uniq::index::v].update(ctx);
        // a bottom input is a bottom output, and what comes back from it
        // is new
        if tv.tag().is_bottom() {
            *last = None;
            return out.set_bottom_as(tv.tag());
        }
        let Some(v) = seam_tick(tv).map(|tv| tv.value_cloned()) else {
            return out.ride();
        };
        let cmp = match &self.2 {
            Some(t) => ctx.ref_targets(t, &v),
            None => v.clone(),
        };
        // one allocation is one value when every equality is structural:
        // a core Eq implementation need not be reflexive
        let changed = match last.as_ref() {
            Some(l) if !coretraits::eq_hooks_live(&ctx.env) => !structural_eq(l, &cmp),
            _ => coretraits::with_value_hooks(ctx, || Some(&cmp) != last.as_ref()),
        };
        if changed {
            *last = Some(cmp);
            out.set(TagValue::fired(v))
        } else {
            out.ride()
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.0 = None;
        self.1 = TagValue::phantom();
    }
}

/// `a == b` where every equality is structural, an array or a map both
/// share equal without a walk.
fn structural_eq(a: &Value, b: &Value) -> bool {
    let mut pairs: LPooled<Vec<(&Value, &Value)>> = LPooled::take();
    pairs.push((a, b));
    while let Some(pair) = pairs.pop() {
        match pair {
            (Value::Array(l), Value::Array(r)) => {
                if l.len() != r.len() {
                    return false;
                }
                if !std::ptr::eq(l[..].as_ptr(), r[..].as_ptr()) {
                    pairs.extend(l.iter().zip(r.iter()));
                }
            }
            (Value::Map(l), Value::Map(r)) => {
                if l.len() != r.len() {
                    return false;
                }
                if l.root().map(|n| n.identity()) != r.root().map(|n| n.identity()) {
                    for ((kl, vl), (kr, vr)) in l.into_iter().zip(r.into_iter()) {
                        pairs.push((kl, kr));
                        pairs.push((vl, vr));
                    }
                }
            }
            (Value::Error(l), Value::Error(r)) => pairs.push((&**l, &**r)),
            (l, r) if l != r => return false,
            _ => (),
        }
    }
    true
}

#[derive(Debug, Clone, Copy, netidx_derive::FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Level {
    Trace,
    Debug,
    Info,
    Warn,
    Error,
}

#[derive(Debug, Clone, Copy)]
enum LogDest {
    Stdout,
    Stderr,
    Log(Level),
}

impl Pack for LogDest {
    fn encoded_len(&self) -> usize {
        1
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        buf.put_u8(match self {
            Self::Stdout => 0,
            Self::Stderr => 1,
            Self::Log(Level::Trace) => 2,
            Self::Log(Level::Debug) => 3,
            Self::Log(Level::Info) => 4,
            Self::Log(Level::Warn) => 5,
            Self::Log(Level::Error) => 6,
        });
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        Ok(match buf.get_u8() {
            0 => Self::Stdout,
            1 => Self::Stderr,
            2 => Self::Log(Level::Trace),
            3 => Self::Log(Level::Debug),
            4 => Self::Log(Level::Info),
            5 => Self::Log(Level::Warn),
            6 => Self::Log(Level::Error),
            _ => return Err(PackError::UnknownTag),
        })
    }
}

impl FromValue for LogDest {
    fn from_value(v: Value) -> Result<Self> {
        match rep::read_variant(&v).map(|(tag, p)| (tag.as_str(), p.elems().len())) {
            Some(("Stdout", 0)) => Ok(Self::Stdout),
            Some(("Stderr", 0)) => Ok(Self::Stderr),
            _ => Ok(Self::Log(v.cast_to()?)),
        }
    }
}

/// The four printers. Each writes a line to `#dest` at every fire of its
/// message, and fused, through the same [`Printer::emit`] after its
/// kernel's run.
#[derive(Debug, Clone, Copy)]
enum Printer {
    Dbg,
    Log,
    Print,
    Println,
}

impl Printer {
    fn default_dest(self) -> LogDest {
        match self {
            Self::Dbg => LogDest::Stderr,
            Self::Log | Self::Print | Self::Println => LogDest::Stdout,
        }
    }

    /// The call's value: dbg's is its message, the others' null.
    fn result(self, v: &Value) -> Value {
        match self {
            Self::Dbg => v.clone(),
            Self::Log | Self::Print | Self::Println => Value::Null,
        }
    }

    fn emit(
        self,
        ctx: &mut ExecCtx<'_>,
        dest: LogDest,
        arg: &Expr,
        typ: &Type,
        v: &Value,
    ) {
        let mut line: LPooled<String> = LPooled::take();
        match self {
            // a lowering's rewrite of the argument is not what was written
            Self::Dbg if arg.mentions_lowered() => write!(line, "{} dbg: ", arg.pos),
            Self::Dbg => write!(line, "{} dbg({arg}): ", arg.pos),
            Self::Log => write!(line, "{}: ", arg.pos),
            Self::Print | Self::Println => Ok(()),
        }
        .unwrap();
        coretraits::with_display_hooks(ctx, |env| {
            match (self, v) {
                (Self::Print | Self::Println, Value::String(s)) => write!(line, "{s}"),
                (_, v) => write!(line, "{}", TVal { env, typ, v }),
            }
            .unwrap()
        });
        let suffix = match self {
            Self::Print => "",
            Self::Dbg | Self::Log | Self::Println => "\n",
        };
        emit_line(ctx, dest, &line, suffix)
    }

    /// A fused call's effect: the `#dest` and message its kernel queued.
    fn perform(self, ctx: &mut ExecCtx<'_>, site: &IoSite, dest: &Value, msg: &Value) {
        let dest = dest.clone().cast_to::<LogDest>().unwrap_or(self.default_dest());
        self.emit(ctx, dest, &site.arg, site.typ(), msg)
    }
}

fn dbg_result(args: &[Value]) -> Option<Value> {
    Some(args[crate::sig::core_dbg::index::v].clone())
}

fn null_result(_: &[Value]) -> Option<Value> {
    Some(Value::Null)
}

/// A printer's application, `#dest` its argument `DEST` and the message
/// its argument `MSG`. A bottom argument bottoms the call, and its tag is
/// the message's: the kernel's fast call reads `#dest` as stale.
#[derive(Debug)]
struct PrintCall<const DEST: usize, const MSG: usize> {
    printer: Printer,
    dest: LogDest,
    out: TagValue,
}

impl<const DEST: usize, const MSG: usize> PrintCall<DEST, MSG> {
    fn with(printer: Printer, dest: LogDest) -> Self {
        PrintCall { printer, dest, out: TagValue::phantom() }
    }
}

impl<const DEST: usize, const MSG: usize> Apply for PrintCall<DEST, MSG> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.dest.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let dest = from[DEST].update(ctx);
        let dest_tag = dest.tag();
        if let Some(d) =
            seam_value(dest).and_then(|tv| tv.value_cloned().cast_to::<LogDest>().ok())
        {
            self.dest = d;
        }
        let msg = from[MSG].update(ctx);
        let msg_tag = msg.tag();
        let v = match seam_value(msg) {
            Some(tv) if !dest_tag.is_bottom() => tv.value_cloned(),
            _ => {
                let btag =
                    if dest_tag.is_bottom() { msg_tag.join(dest_tag) } else { msg_tag };
                return self.out.set_bottom_as(btag);
            }
        };
        if msg_tag.is_fired() {
            self.printer.emit(ctx, self.dest, from[MSG].spec(), from[MSG].typ(), &v);
        }
        let out_tag = if msg_tag.is_fired() {
            msg_tag
        } else {
            Tag::STALE
                .moved_if(msg_tag.moved() || dest_tag.triggers() || dest_tag.moved())
        };
        self.out.set(TagValue::tagged(self.printer.result(&v), out_tag))
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}
}

/// Where a print builtin's output goes this cycle, and the line it
/// writes there.
fn emit_line(ctx: &mut ExecCtx<'_>, dest: LogDest, line: &str, suffix: &str) {
    use std::io::Write;
    let sink = match dest {
        LogDest::Stdout | LogDest::Stderr => ctx.libstate.get::<PrintSink>(),
        LogDest::Log(_) => None,
    };
    match (dest, sink) {
        (LogDest::Stdout | LogDest::Stderr, Some(sink)) => {
            sink.push(ctx.rt.cycle(), line, suffix)
        }
        // a reader that has gone takes nothing, and the program goes on
        (LogDest::Stdout, None) => {
            let mut out = std::io::stdout().lock();
            let _ = write!(out, "{line}{suffix}");
            if !suffix.ends_with('\n') && !line.ends_with('\n') {
                let _ = out.flush();
            }
        }
        (LogDest::Stderr, None) => {
            let _ = write!(std::io::stderr().lock(), "{line}{suffix}");
        }
        (LogDest::Log(lvl), _) => match lvl {
            Level::Trace => log::trace!("{line}"),
            Level::Debug => log::debug!("{line}"),
            Level::Info => log::info!("{line}"),
            Level::Warn => log::warn!("{line}"),
            Level::Error => log::error!("{line}"),
        },
    }
}

/// The printer builtin `$sig`, its message the parameter `$msg`.
macro_rules! printer {
    ($type:ident, $sig:ident, $msg:ident, $printer:expr, $result:ident, $diagnostic:literal) => {
        struct $type;

        impl $type {
            const DEST: usize = crate::sig::$sig::index::dest;
            const MSG: usize = crate::sig::$sig::index::$msg;
        }

        impl BuiltIn for $type {
            const EFFECT: Effect = Effect::Io(Some(IoCall {
                result: $result,
                trigger: Self::MSG,
                diagnostic: $diagnostic,
            }));
            const NAME: &str = crate::sig::$sig::NAME;

            fn init<'a, 'b, 'c, 'd>(
                _ctx: &'a mut CompileCtx,
                _typ: &'a graphix_compiler::typ::FnType,
                _resolved: Option<&'d FnType>,
                _scope: &'b Scope,
                _from: &'c [Node],
                _top_id: ExprId,
            ) -> Result<Box<dyn Apply>> {
                let printer = $printer;
                let dest = printer.default_dest();
                Ok(Box::new(PrintCall::<{ $type::DEST }, { $type::MSG }>::with(
                    printer, dest,
                )))
            }

            fn image_decode(
                _ctx: &mut ExecCtx<'_>,
                from: &[Node],
                buf: &mut &[u8],
            ) -> Result<Box<dyn Apply>, PackError> {
                if from.len() != crate::sig::$sig::ARITY {
                    return Err(PackError::InvalidFormat);
                }
                let dest = LogDest::decode(buf)?;
                Ok(Box::new(PrintCall::<{ $type::DEST }, { $type::MSG }>::with(
                    $printer, dest,
                )))
            }

            fn perform(ctx: &mut ExecCtx<'_>, site: &IoSite, args: &[Value]) {
                $printer.perform(ctx, site, &args[Self::DEST], &args[Self::MSG])
            }
        }
    };
}

printer!(Dbg, core_dbg, v, Printer::Dbg, dbg_result, true);
printer!(Log, core_log, msg, Printer::Log, null_result, false);
printer!(Print, core_print, msg, Printer::Print, null_result, false);
printer!(Println, core_println, msg, Printer::Println, null_result, false);

/// `array::len` — registered here (the array package binds the name)
/// because core's `Collection` implementation for `Array` needs it.
#[builtin]
fn core_array_len(a: &Value) -> Option<Value> {
    match a {
        Value::Array(a) => Some(Value::I64(a.len() as i64)),
        _ => None,
    }
}

/// `list::len` — registered here because core's `Collection`
/// implementation for `List` needs it; the list package binds the name.
#[builtin]
fn core_list_len(l: &Value) -> Option<Value> {
    Some(Value::I64(list::len(l)? as i64))
}

/// `map::len` — registered here for the `Collection` implementation
/// for `Map`; the map package binds the name.
#[builtin]
fn core_map_len(m: &Value) -> Option<Value> {
    match m {
        Value::Map(m) => Some(Value::I64(m.len() as i64)),
        _ => None,
    }
}

/// `list::cons`, in core because the default `Collection::to_array` builds
/// its array through a list; the list package binds the name.
#[builtin]
fn core_list_cons(x: &Value, l: &Value) -> Value {
    list::cons(x.clone(), l.clone())
}

/// `list::to_array`, in core for `Collection::to_array` over `List`.
#[builtin]
fn core_list_to_array(l: &Value) -> Option<Value> {
    list::to_array(l).map(Value::Array)
}

/// `list::to_array_rev`: the list's elements as an array in REVERSE
/// order, in one walk, the finish for a front-to-back accumulator that
/// consed as it went. In core for the default `Collection::to_array`.
#[builtin]
fn core_list_to_array_rev(l: &Value) -> Option<Value> {
    if !list::is_list(l) {
        return None;
    }
    let mut buf: LPooled<Vec<Value>> = list::heads(l).cloned().collect();
    Some(Value::Array(ValArray::from_iter_exact(buf.drain(..).rev())))
}

/// A map's values in key order, `Collection::to_array` over `Map`; the map
/// package binds the name as `map::values`.
#[builtin]
fn core_map_values(m: &netidx_value::Map) -> ValArray {
    let mut values: LPooled<Vec<Value>> = m.into_iter().map(|(_, v)| v.clone()).collect();
    ValArray::from_iter_exact(values.drain(..))
}

graphix_derive::defpackage! {
    builtins => [
        core_array_len,
        core_list_len,
        core_map_len,
        core_list_cons,
        core_list_to_array,
        core_list_to_array_rev,
        core_map_values,
        core_is_err,
        core_error,
        FilterErr,
        Once,
        Take,
        Skip,
        All,
        core_min,
        core_max,
        core_and,
        core_or,
        core_bit_and,
        core_bit_or,
        core_bit_xor,
        core_bit_not,
        core_shl,
        core_shr,
        Filter,
        Queue,
        queuefn::QueueFn,
        Hold,
        Range,
        Throttle,
        Count,
        core_mean,
        Uniq,
        Dbg,
        Log,
        Print,
        Println,
        buffer::core_bytes_to_string,
        buffer::core_bytes_to_string_lossy,
        buffer::core_bytes_from_string,
        buffer::core_bytes_concat,
        buffer::core_bytes_to_array,
        buffer::core_bytes_from_array,
        buffer::core_bytes_len,
        buffer::core_buffer_encode,
        buffer::BufferDecode,
        math::core_math_sin,
        math::core_math_cos,
        math::core_math_tan,
        math::core_math_asin,
        math::core_math_acos,
        math::core_math_atan,
        math::core_math_atan2,
        math::core_math_sinh,
        math::core_math_cosh,
        math::core_math_tanh,
        math::core_math_asinh,
        math::core_math_acosh,
        math::core_math_atanh,
        math::core_math_exp,
        math::core_math_exp2,
        math::core_math_exp_m1,
        math::core_math_ln,
        math::core_math_ln_1p,
        math::core_math_log2,
        math::core_math_log10,
        math::core_math_log,
        math::core_math_pow,
        math::core_math_sqrt,
        math::core_math_cbrt,
        math::core_math_hypot,
        math::core_math_floor,
        math::core_math_ceil,
        math::core_math_round,
        math::core_math_trunc,
        math::core_math_fract,
        math::core_math_abs,
        math::core_math_signum,
        math::core_math_copysign,
        math::core_math_min,
        math::core_math_max,
        math::core_math_clamp,
        math::core_math_zero,
        math::core_math_one,
        math::core_math_is_nan,
        math::core_math_is_finite,
        math::core_math_is_infinite,
        math::core_math_to_degrees,
        math::core_math_to_radians,
        opt::core_opt_is_some,
        opt::core_opt_is_none,
        opt::core_opt_or_default,
        opt::core_opt_or,
        opt::core_opt_and,
        opt::core_opt_xor,
        opt::core_opt_ok_or,
        opt::core_opt_zip,
        opt::core_opt_unzip,
    ],
}

/// Embedder-provided netidx configuration for `sys::net` (and any
/// other library that wants netidx), seeded into `ctx.libstate` before
/// package registration. Absent → `Internal`.
#[derive(Clone)]
pub enum NetConfig {
    /// Use these pre-built handles.
    Ready {
        publisher: netidx::publisher::Publisher,
        subscriber: netidx::subscriber::Subscriber,
    },
    /// Build from a netidx config + auth on first use.
    Config {
        config: netidx::config::Config,
        auth: netidx::publisher::DesiredAuth,
        bind: Option<netidx::publisher::BindCfg>,
    },
    /// Load a config + auth on first use, then build as `Config` does. A
    /// load that fails fails that use; the next one loads again.
    Load {
        load: std::sync::Arc<
            dyn Fn() -> anyhow::Result<(
                    netidx::config::Config,
                    netidx::publisher::DesiredAuth,
                )> + Send
                + Sync,
        >,
        bind: Option<netidx::publisher::BindCfg>,
    },
    /// Process-internal netidx (resolver + pub/sub) built on demand.
    Internal,
}

impl std::fmt::Debug for NetConfig {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Ready { .. } => write!(f, "Ready"),
            Self::Config { config, auth, bind } => f
                .debug_struct("Config")
                .field("config", config)
                .field("auth", auth)
                .field("bind", bind)
                .finish(),
            Self::Load { bind, .. } => {
                f.debug_struct("Load").field("bind", bind).finish()
            }
            Self::Internal => write!(f, "Internal"),
        }
    }
}

/// Optional embedder-seeded netidx tuning. `publish` bounds the publish
/// flusher's batch commit: a subscriber that doesn't consume updates
/// within the timeout is dropped; `None` uses `sys::net`'s finite default.
#[derive(Debug, Clone)]
pub struct NetTimeouts {
    pub publish: Option<std::time::Duration>,
}

/// A value whose drop runs on a blocking thread, when there is a runtime:
/// dropping the last handle to a database flushes and syncs (sled's log,
/// a WAL checkpoint), which must never stall a cycle.
///
/// The exit waits for the reaps still in flight ([`await_reaps`]) so that
/// what a value does as it dies is done before the process is gone.
pub struct Reaped<T: Send + 'static>(std::mem::ManuallyDrop<T>);

impl<T: Send + 'static> Reaped<T> {
    pub fn new(t: T) -> Self {
        Self(std::mem::ManuallyDrop::new(t))
    }
}

impl<T: Send + 'static> std::ops::Deref for Reaped<T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.0
    }
}

thread_local! {
    /// Set while this thread reaps, or spawns a reap: a reap the value
    /// holds drops in place. A spawn on a pool shutting down drops its
    /// closure under the pool's lock, where a second spawn would deadlock.
    static REAPING: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Runs `f` with [`REAPING`] set, restoring it after.
fn reaping<U>(f: impl FnOnce() -> U) -> U {
    let outer = REAPING.replace(true);
    let r = f();
    REAPING.set(outer);
    r
}

impl<T: Send + 'static> Drop for Reaped<T> {
    fn drop(&mut self) {
        // SAFETY: the value is not touched again
        let t = unsafe { std::mem::ManuallyDrop::take(&mut self.0) };
        match tokio::runtime::Handle::try_current() {
            Ok(rt) if !REAPING.get() => {
                let reap = REAPS.count(t);
                reaping(|| drop(rt.spawn_blocking(move || reaping(|| drop(reap)))))
            }
            _ => drop(t),
        }
    }
}

/// The reaps this process has spawned that have not finished, and the wake
/// for the count reaching zero. Process-wide on purpose: the process is what
/// is exiting, and what a value does as it dies belongs to that exit.
struct Reaps {
    outstanding: AtomicUsize,
    drained: Notify,
}

static REAPS: Reaps =
    Reaps { outstanding: AtomicUsize::new(0), drained: Notify::const_new() };

impl Reaps {
    /// Count `t` as a reap that has been spawned but has not finished.
    fn count<T>(&'static self, t: T) -> Reap<T> {
        self.outstanding.fetch_add(1, SyncOrdering::AcqRel);
        (t, Outstanding(self))
    }
}

/// One reap counted as outstanding until it drops.
struct Outstanding(&'static Reaps);

impl Drop for Outstanding {
    fn drop(&mut self) {
        if self.0.outstanding.fetch_sub(1, SyncOrdering::AcqRel) == 1 {
            self.0.drained.notify_waiters();
        }
    }
}

/// A spawned reap: its value and its count of itself. The value drops first
/// and the count after, whether the pool ran the spawn or cancelled it with
/// the pool — a cancelled spawn drops its value all the same, and a reap that
/// never answered would otherwise hold the exit to its bound.
type Reap<T> = (T, Outstanding);

/// Wait for every reap this process has spawned to finish. What a blocking
/// thread is otherwise stuck in — a read that never returns — is not part of
/// this and the exit does not wait for it.
pub async fn await_reaps() {
    loop {
        if REAPS.outstanding.load(SyncOrdering::Acquire) == 0 {
            return;
        }
        let drained = REAPS.drained.notified();
        tokio::pin!(drained);
        // the waiter is registered before the count is read again, so a reap
        // answering between the two cannot pass without waking us
        drained.as_mut().enable();
        if REAPS.outstanding.load(SyncOrdering::Acquire) == 0 {
            return;
        }
        drained.await;
    }
}

impl<T: Send + 'static> Debug for Reaped<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Reaped<{}>", std::any::type_name::<T>())
    }
}

#[cfg(test)]
mod reaped_test {
    use super::{Reaped, await_reaps};
    use std::{sync::mpsc, thread, time::Duration};

    /// A shut-down runtime cancels a blocking spawn inline, under its pool's
    /// lock: a nested reap dropped by that cancel must not spawn again.
    #[test]
    fn nested_reap_at_shutdown() {
        let rt = tokio::runtime::Runtime::new().unwrap();
        let handle = rt.handle().clone();
        rt.shutdown_background();
        let (tx, rx) = mpsc::channel();
        thread::spawn(move || {
            let _rt = handle.enter();
            drop(Reaped::new(Reaped::new(Reaped::new(()))));
            tx.send(()).unwrap();
        });
        rx.recv_timeout(Duration::from_secs(5)).expect("a nested reap deadlocked");
    }

    /// A drop that takes time: the reap is outstanding until it has run.
    struct Slow(mpsc::Sender<()>);

    const SLOW: Duration = Duration::from_millis(200);

    impl Drop for Slow {
        fn drop(&mut self) {
            thread::sleep(SLOW);
            let _ = self.0.send(());
        }
    }

    /// `await_reaps` returns only once the reap has dropped its value, and
    /// at once when no reap is in flight.
    #[test]
    fn await_reaps_waits_for_the_reap_in_flight() {
        let rt = tokio::runtime::Runtime::new().unwrap();
        rt.block_on(async {
            await_reaps().await;
            let (tx, rx) = mpsc::channel();
            drop(Reaped::new(Slow(tx)));
            let start = std::time::Instant::now();
            tokio::time::timeout(Duration::from_secs(5), await_reaps())
                .await
                .expect("await_reaps never returned");
            let waited = start.elapsed();
            rx.recv_timeout(Duration::from_secs(5))
                .expect("await_reaps returned before the value had dropped");
            assert!(
                waited >= SLOW / 2,
                "await_reaps returned in {waited:?}, before the reap had dropped \
                 the {SLOW:?} its value takes"
            );
            await_reaps().await;
        });
    }
}

#[cfg(test)]
mod handle_test {
    use graphix_compiler::arg::{Read, ReadCast as _, ReadExact as _, kind};
    use netidx_value::{FromValue, Value};
    use std::sync::Arc;

    #[derive(Debug, Clone)]
    struct Probe {
        inner: Arc<u64>,
    }

    crate::impl_abstract_arc!(Probe, static PROBE = "core::handle_test::Probe");

    #[derive(Debug, Clone)]
    struct Other {
        inner: Arc<u64>,
    }

    crate::impl_abstract_arc!(Other, static OTHER = "core::handle_test::Other");

    // What `#[builtin]` reads a parameter by: a handle in place as `&T`,
    // cloned as `T` or as what holds one, and a value by `into`.
    #[test]
    fn a_handle_reads_and_answers_as_its_type() {
        let v: Value = Probe { inner: Arc::new(7) }.into();
        let r: Option<&Probe> = (&Read::<_, kind::Any, &Probe>::new(&v)).read("b", "p");
        assert_eq!(*r.unwrap().inner, 7);
        let r: Option<Probe> = (&Read::<_, kind::Any, Probe>::new(&v)).read("b", "p");
        assert_eq!(*r.unwrap().inner, 7);
        let null = Value::Null;
        let r: Option<Option<Probe>> =
            (&Read::<_, kind::Any, Option<Probe>>::new(&null)).read("b", "p");
        assert!(matches!(r, Some(None)));
        assert_eq!(Value::from(Probe::from_value(v.clone()).unwrap()), v);
    }

    #[test]
    #[should_panic(expected = "builtin b: its argument p is")]
    fn a_borrowed_handle_of_another_type_panics() {
        let v: Value = Other { inner: Arc::new(7) }.into();
        let _: Option<&Probe> = (&Read::<_, kind::Any, &Probe>::new(&v)).read("b", "p");
    }

    #[test]
    #[should_panic(expected = "builtin b: its argument p is")]
    fn an_owned_handle_of_another_type_panics() {
        let v: Value = Other { inner: Arc::new(7) }.into();
        let _: Option<Probe> = (&Read::<_, kind::Any, Probe>::new(&v)).read("b", "p");
    }
}

#[cfg(test)]
mod structural_eq_test {
    use super::structural_eq;
    use netidx::{protocol::valarray::ValArray, subscriber::Value};

    fn arr(vs: impl IntoIterator<Item = Value>) -> Value {
        Value::Array(ValArray::from_iter(vs))
    }

    #[test]
    fn agrees_with_value_equality() {
        let big = arr((0..100).map(Value::I64));
        let map = |vs: &[(i64, f64)]| -> Value {
            Value::Map(vs.iter().map(|(k, v)| (Value::I64(*k), Value::F64(*v))).collect())
        };
        let vals = [
            Value::F64(f64::NAN),
            Value::F64(0.0),
            big.clone(),
            arr((0..100).map(Value::I64)),
            arr((0..99).map(Value::I64)),
            arr([Value::I64(1), big.clone()]),
            arr([Value::I64(1), arr((0..100).map(Value::I64))]),
            arr([Value::I64(2), big.clone()]),
            arr([Value::F64(f64::NAN), big.clone()]),
            map(&[(1, 1.0), (2, f64::NAN)]),
            map(&[(1, 1.0), (2, f64::NAN)]),
            map(&[(1, 1.0), (2, 2.0)]),
            map(&[(1, 1.0)]),
            Value::Error(big.clone().into()),
            Value::Error(arr((0..100).map(Value::I64)).into()),
        ];
        for a in &vals {
            for b in &vals {
                assert_eq!(structural_eq(a, b), a == b, "{a} against {b}");
            }
        }
    }
}

#[cfg(test)]
mod order_check_test {
    use super::*;
    use crate::testing::{FuseExpect, prints};
    use graphix_compiler::{BindId, expr::parser::parse_fn_type, reference, rt::GXRt};

    #[tokio::test]
    async fn ordered_builtin_checks_only_unknown_types() -> Result<()> {
        let mut state = GXRt::new_state()?;
        let sentinel = reference::reference(BindId::new(), None);
        let from = CachedVals::from_values([Some(sentinel.clone())]);
        let mut eval = OrderChecked::<__core_min_ev, 0, { usize::MAX }>::default();
        for (signature, check) in
            [("fn(a: i64) -> i64", false), ("fn(a: Any) -> Any", true)]
        {
            let typ = parse_fn_type(signature)?;
            eval.typecheck1(&mut state, &mut [], &typ)?;
            assert_eq!(eval.check, check);
            let result = eval.eval(&mut state.view(), &from);
            assert_eq!(result, (!check).then(|| sentinel.clone()));
        }
        Ok(())
    }

    #[test]
    fn cached_vals_as_slice_borrows_contiguously() {
        let mut c = CachedVals::from_values([None, Some(Value::I64(2))]);
        assert!(c.as_slice().is_none());
        let c2 = CachedVals::from_values([Some(Value::I64(1)), Some(Value::I64(2))]);
        let slice = c2.as_slice().expect("all slots present");
        assert_eq!(slice, &[Value::I64(1), Value::I64(2)]);
        assert!(std::ptr::eq(&slice[0], c2.value(0).unwrap()));
        c.clear();
        assert!(c.as_slice().is_none());
    }

    #[test]
    fn cached_vals_clear_drops_heap_values() {
        use std::sync::{
            Arc,
            atomic::{AtomicUsize, Ordering},
        };
        #[derive(Debug)]
        struct Counter(Arc<AtomicUsize>);
        impl Drop for Counter {
            fn drop(&mut self) {
                self.0.fetch_add(1, Ordering::Relaxed);
            }
        }
        #[derive(Debug, Clone)]
        struct Probe {
            inner: Arc<Counter>,
        }
        crate::impl_abstract_arc!(Probe, static PROBE_WRAPPER = "test::Probe");

        let drops = Arc::new(AtomicUsize::new(0));
        let mut c = CachedVals::from_values([Some(
            PROBE_WRAPPER.wrap(Probe { inner: Arc::new(Counter(drops.clone())) }),
        )]);
        assert_eq!(drops.load(Ordering::Relaxed), 0);
        c.clear();
        assert_eq!(drops.load(Ordering::Relaxed), 1);
    }

    crate::run!(
        all_abstract_ref_in_lambda_agrees_across_modes,
        r#"{
            type W = Abstract<&i64>;
            let f = |p: W, q: W| all(p, q);
            let x = 7;
            let r = f(W(&x), W(&x));
            *(r.0)
        }"#,
        prints("i64:7");
        FuseExpect::None
    );

    crate::run!(
        range_large_span_streams_lazily,
        r#"{
            let r = range(0, 100000000)$;
            select r { 3 => r, _ => never() }
        }"#,
        prints("i64:3")
    );

    crate::run!(
        range_error_queues_behind_in_flight_elements,
        r#"{
            let j = 5;
            let r = range(0, j);
            j <- select r { 2 => -1, _ => never() };
            let log = "";
            log <- select r {
                i64 as n => n ~ "[log][n],",
                error as _ => never()
            };
            select r { error as e => e ~ log, _ => never() }
        }"#,
        prints(r#""0,1,2,3,4,""#);
        FuseExpect::None
    );

    #[test]
    fn filter_and_handler_decode_reject_mismatched_arities() -> Result<()> {
        use crate::Handler;
        use graphix_compiler::{
            BuiltIn, Gc, Scope,
            expr::ExprId,
            image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
            node::{ErrorRelay, genn},
            typ::FnType,
        };
        use netidx_core::pack::{Pack, PackError};

        let mut src = GXRt::new_state()?;
        let fn0 = Gc::new(parse_fn_type("fn() -> bool")?);
        let fn1 = Gc::new(parse_fn_type("fn(x: i64) -> bool")?);
        let fn2 = Gc::new(parse_fn_type("fn(x: i64, y: i64) -> bool")?);
        let cb0 =
            genn::Callback::new(&mut src.cx, &Scope::root(), &fn0, &[], ExprId::new())?;
        let cb1 = genn::Callback::new(
            &mut src.cx,
            &Scope::root(),
            &fn1,
            &["x"],
            ExprId::new(),
        )?;
        let (relay, _) = ErrorRelay::new(&mut src.cx, &Scope::root(), ExprId::new());
        let dummy_from = |n: usize| -> Vec<Node> {
            (0..n).map(|_| genn::constant(Value::Null, Type::Bottom)).collect()
        };

        // Filter::image_decode must reject wrong `from.len()` and `pred.args().len() != 1`.
        let decode_filter =
            |cb: &genn::Callback, from_len: usize| -> Result<_, PackError> {
                let mut enc = ImageEncoder::new();
                let mut buf = ImageBuf::default();
                EncodeImage::with(&mut enc, || cb.image_encode(&mut buf))?;
                let body_len = buf.len();
                let counts = enc.counts();
                let offsets = enc.finish(&mut buf);
                let bytes = buf.freeze();
                let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
                let mut dst = GXRt::new_state().expect("state");
                let from = dummy_from(from_len);
                let mut dec = shared.lock();
                DecodeImage::with(&mut dec, || {
                    let mut slice = &bytes[..body_len];
                    Filter::image_decode(&mut dst.view(), &from, &mut slice)
                })
            };
        assert!(decode_filter(&cb1, 2).is_ok());
        assert!(matches!(decode_filter(&cb1, 1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_filter(&cb0, 2), Err(PackError::InvalidFormat)));

        // Handler::image_decode must reject `call.args().len() != 1` and `ftyp.args.len() != 1`.
        let decode_handler =
            |cb: &genn::Callback, ftyp: &FnType| -> Result<_, PackError> {
                let mut enc = ImageEncoder::new();
                let mut buf = ImageBuf::default();
                EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                    cb.image_encode(&mut buf)?;
                    relay.image_encode(&mut buf)?;
                    BindId::new().encode(&mut buf)?;
                    ftyp.encode(&mut buf)?;
                    graphix_compiler::image::scope_encode(&Scope::root(), &mut buf)?;
                    ExprId::new().encode(&mut buf)
                })?;
                let body_len = buf.len();
                let counts = enc.counts();
                let offsets = enc.finish(&mut buf);
                let bytes = buf.freeze();
                let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
                let mut dst = GXRt::new_state().expect("state");
                let mut dec = shared.lock();
                DecodeImage::with(&mut dec, || {
                    let mut slice = &bytes[..body_len];
                    Handler::<tokio::sync::oneshot::Sender<Value>>::image_decode(
                        &mut dst.view(),
                        &mut slice,
                    )
                })
            };
        assert!(decode_handler(&cb1, &fn1).is_ok());
        assert!(matches!(decode_handler(&cb0, &fn1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_handler(&cb1, &fn0), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_handler(&cb1, &fn2), Err(PackError::InvalidFormat)));

        // CachedVals::image_decode must reject absurd varints without OOM and
        // enforce `n == from.len()`.
        let mut huge = ImageBuf::default();
        encode_varint(1u64 << 50, &mut huge);
        let huge_bytes = huge.freeze();
        let mut slice = &huge_bytes[..];
        assert!(matches!(
            CachedVals::image_decode(&dummy_from(1), &mut slice),
            Err(PackError::InvalidFormat)
        ));
        let cv = CachedVals::new(&dummy_from(2));
        let mut buf = ImageBuf::default();
        cv.image_encode(&mut buf)?;
        let bytes = buf.freeze();
        let mut slice = &bytes[..];
        assert!(CachedVals::image_decode(&dummy_from(2), &mut slice).is_ok());
        let mut slice = &bytes[..];
        assert!(matches!(
            CachedVals::image_decode(&dummy_from(1), &mut slice),
            Err(PackError::InvalidFormat)
        ));
        Ok(())
    }
}
