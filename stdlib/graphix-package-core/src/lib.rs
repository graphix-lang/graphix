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
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, FastFn, IoSite, Node, Refs, Rt, Scope,
    Tag, TagValue, TagView, TypedFastFn, WriteTarget,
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
use graphix_rt::GXRt;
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
/// typecheck-time validation is [`extract_cast_type`].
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
                (Some(a), Some(b)) => Some(Type::Set(triomphe::Arc::from_iter(
                    [a, b].into_iter().chain(kept),
                ))),
            }
        }
        _ => member(t),
    })
}

// CR claude for claude: [dead/low] `extract_cast_type` has one caller, `data_target`,
// whose body is only a call to it, and nothing outside this file uses it. That makes
// two public names for one function. Delete it, give `data_target` its body
// (`result_cast_type(env, &resolved?.rtype)`), and point `cast_target`'s doc at
// `data_target`. Found by reading; not run. (core-lib-06)
pub fn extract_cast_type(env: &Env, resolved_typ: Option<&FnType>) -> Option<Type> {
    result_cast_type(env, &resolved_typ?.rtype)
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

    fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        Ok(Self::new(&ctx.env, CastTarget::decode(buf)?))
    }
}

// XCR claude for claude: [structure/medium] `json::read`, `toml::read` and `pack::read`
// ride the async reader built for `sqlite::query`, though their `parse` awaits nothing:
// a read answers a cycle after its text, where `str::parse` and every writer answer at
// once. A program that shows a reply beside its parsed body prints each new reply with
// the previous body, a read in a select arm is a call the arm's sleep aborts, and the
// book's json, toml and pack chapters do not say the read is async. Make the three text
// readers `typed_fast_builtin!` builtins as `str::parse` is, keeping `TypedRead` for
// sqlite, or offer both and say which is which. probe:
// design/review-2026-11-16/repro/a-stdlib-json-read-async.gx (a-stdlib-06)
// 2026-11-29 claude: Eric ruled (11-29, D68): 'I'm ok with making it syncronous if the
// data is available, for example it's passed a string, but I don't want to lose the
// proper queuing behavior if it's passed a channel'. The three text readers take a
// string or bytes only (a stream is read first, since b763dbc5c), so the data is always
// at hand: they become synchronous, and sqlite::query keeps the async reader.
// 2026-11-29 claude: Built 11-29: core's TypedRead is an EvalCached (Stateless, cached,
// as the json writers are), so json::read, toml::read and pack::read answer in the
// cycle their text arrives; sqlite::query has an async reader of its own (sqlite's
// QueryEv). The probe prints each text beside its own parse. A regression fails
// lib_tests::json::text_reads_answer_in_the_cycle_of_their_text. Reading a stream (D69:
// a BufRead input, read_many) is built over this and is asynchronous.
impl<R: Rt, F: ReadFormat> EvalCached<R> for TypedRead<F> {
    const NAME: &str = F::NAME;
    const EFFECT: Effect = Effect::Stateless(None);

    fn init(
        ctx: &mut CompileCtx<R>,
        _typ: &FnType,
        resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node<R>],
        _top_id: ExprId,
    ) -> Self {
        Self::new(&ctx.env, CastTarget::of(&ctx.env, resolved))
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
        resolved: &FnType,
    ) -> Result<()> {
        self.target.refresh(&ctx.env, resolved);
        self.exact = self.target.holds_exact_number(&ctx.env);
        Ok(())
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        let unnamed = unnamed(from.get::<bool>(F::STRICT)?);
        let parsed = F::parse(F::args(from.value(F::INPUT)?, self.exact)?);
        Some(coretraits::with_display_hooks(ctx, |env| {
            F::read(&self.target, env, parsed, unnamed)
        }))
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

/// The form the data of a text's abstract value of type `id` is written
/// in: as its reader reads it, text where it reads the representation,
/// else data, which `from_value` casts.
fn form_inside(env: &Env, id: AbstractId) -> Form {
    match env.read_as_representation(id) {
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
                        form = form_inside(env, p.id);
                        data_of(env, &g.payload, depth)?
                    }
                    None => (g.params.first().cloned(), g.payload.clone()),
                }
            }
            (Form::Text, g) => {
                let wrapper = g.map(|g| g.name.clone());
                let form = g.map_or(Form::Text, |g| form_inside(env, g.id));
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
pub fn write_data<R: Rt>(ctx: &mut ExecCtx<'_, R>, v: &Value) -> Result<Value> {
    coretraits::with_hooks(ctx, || graphix_compiler::abstract_value::to_data(v))
}

/// [`write_data`] with its tuples, structs, variants and lists kept as
/// values ([`graphix_compiler::abstract_value::to_marked_data`]).
pub fn write_marked_data<R: Rt>(ctx: &mut ExecCtx<'_, R>, v: &Value) -> Result<Value> {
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
        None => match v {
            Value::Array(a) if rep::is_struct(a) => object(a),
            Value::Array(a) => seq(a),
            Value::Map(m) => map_shape(env, None, None, m, form)?,
            v => Shape::Leaf(v.clone()),
        },
    })
}

/// The production of a raw builtin whose consumed values are `tags`
/// (a trigger's fire is not a value), when any of them is bottom: a
/// bottom (a fresh one if any bottom fired), which the builtin returns
/// where it would ride. An emission owed to an earlier input still
/// delivers, and the resident re-surfaces once the values return.
// CR claude for claude: [bug/high] A builtin that returns this bottom and later rides
// its resident brings a value back from bottom with no fire and no moved mark, which no
// consumer expects. With d bottom for one cycle, `(n, once(d))` and `select once(d)
// {..}` see the value again, `let on = once(d)` and `max(once(d), 0)` stay bottom
// forever (Bind publishes nothing, CachedArgs rides its bottom), and `f(once(d))` or
// `array::map([once(d)], ..)` is bottom in the node-walk and present in the JIT
// (graphix-fuzz reports DIVERGENCE). once, take, filter and queue all do it. Tag the
// first ride after a returned bottom Tag::MOVED, in one helper here that owns the
// resident, so Bind, CachedArgs, formals and slots recompute; or drop the resident as
// Uniq does and say so above. probe:
// design/review-2026-11-16/repro/x-engine-firing-once-resurface-after-bottom.gx
// (x-engine-firing-02)
pub fn bottom_of(tags: impl IntoIterator<Item = Tag>) -> Option<&'static TagValue> {
    let mut bottom = None;
    for t in tags {
        if t.is_bottom() {
            bottom = Some(bottom.unwrap_or(false) || t.triggers());
        }
    }
    bottom.map(TagValue::bottom_null)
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
pub fn seam_arg<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    node: &mut Node<R>,
) -> (Option<Value>, bool) {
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
    /// an argument is bottom, so the invocation is: freshly when an
    /// argument fired or tainted this cycle (design/dense_delivery.md R3)
    Bottom { fresh: bool },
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
    pub fn new<R: Rt>(ctx: &mut CompileCtx<R>, top_id: ExprId) -> Self {
        Self::recorded(ctx, BindId::new(), top_id)
    }

    fn recorded<R: Rt>(ctx: &mut CompileCtx<R>, id: BindId, top_id: ExprId) -> Self {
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

    pub fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Self::recorded(ctx, id, top_id))
    }

    /// Answer under a fresh id: what was sent under the old one lands
    /// nowhere.
    pub fn remint<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.release(ctx);
        self.fresh(ctx);
    }

    /// Answer under a fresh id and return the old one, still referenced:
    /// the caller releases it once what is owed under it has come.
    pub fn fresh<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) -> BindId {
        let old = std::mem::replace(&mut self.id, BindId::new());
        ctx.ref_var(self.id, self.top_id);
        old
    }

    pub fn release<R: Rt>(&self, ctx: &mut ExecCtx<'_, R>) {
        ctx.release_var(self.id, self.top_id)
    }
}

#[derive(Debug)]
pub struct CachedVals {
    /// Each argument's last value and the tag it arrived with.
    slots: Box<[(Option<Value>, Tag)]>,
    evaluated: Evaluated,
}

impl CachedVals {
    fn with(slots: Box<[(Option<Value>, Tag)]>) -> Self {
        CachedVals { slots, evaluated: Evaluated(false) }
    }

    /// The slots with those at `idx` as data leaving the program, their
    /// forms kept ([`write_marked_data`]).
    fn as_data<R: Rt>(
        &self,
        ctx: &mut ExecCtx<'_, R>,
        idx: &[usize],
    ) -> Result<CachedVals> {
        let mut slots = self.slots.clone();
        for i in idx {
            if let Some((Some(v), _)) = slots.get_mut(*i) {
                *v = write_marked_data(ctx, v)?;
            }
        }
        let mut out = Self::with(slots);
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
    fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError>;
}

/// Write `v` through the reference `r`: a place reference (`&s.f`,
/// `&a[i]`) patches its root at its path, any other writes the binding
/// its reference chain names.
pub(crate) fn write_through<R: Rt>(ctx: &mut ExecCtx<'_, R>, r: BindId, v: Value) {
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
pub struct Iter<C> {
    var: RtVar,
    out: TagValue,
    elems: PhantomData<fn() -> C>,
}

impl<C> Iter<C> {
    fn new(var: RtVar) -> Self {
        Self { var, out: TagValue::phantom(), elems: PhantomData }
    }
}

impl<R: Rt, C: Elements> BuiltIn<R> for Iter<C> {
    const NAME: &str = C::ITER;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl<R: Rt, C: Elements> Apply<R> for Iter<C> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        // an element owed to a collection that fired earlier delivers;
        // a bottom collection stands in place of a ride
        let x = from[C::ITER_SOURCE].update(ctx);
        let bottom = bottom_of([x.tag()]);
        if let Some(v) = seam_tick(x).map(|tv| tv.value_cloned())
            && let Some(mut c) = C::cursor(v)
        {
            while let Some(e) = C::next(&mut c) {
                if ctx.interrupted() {
                    return self.out.ride();
                }
                ctx.rt.set_var(self.var.id, e);
            }
        }
        match ctx.event.variables.get(&self.var.id).map(|tv| tv.value_cloned()) {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => match bottom {
                Some(bottom) => bottom,
                None => self.out.ride(),
            },
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.release(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.remint(ctx);
        self.out = TagValue::phantom();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.out = TagValue::phantom();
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
    fn send<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>, var: &RtVar, item: T, v: Value) {
        ctx.rt.set_var(var.id, v);
        self.0.push_back(item);
    }

    /// The delivery this cycle, if one arrived.
    fn receive<R: Rt>(&mut self, ctx: &ExecCtx<'_, R>, var: &RtVar) -> Option<Value> {
        let v = ctx.event.variables.get(&var.id).map(|tv| tv.value_cloned())?;
        self.0.pop_front();
        Some(v)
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
    out: TagValue,
}

impl<C: Elements> IterQ<C> {
    fn new(var: RtVar) -> Self {
        Self {
            triggered: 0,
            queue: VecDeque::new(),
            returned: VecDeque::new(),
            sent: InFlight::default(),
            var,
            out: TagValue::phantom(),
        }
    }
}

impl<R: Rt, C: Elements> BuiltIn<R> for IterQ<C> {
    const NAME: &str = C::ITERQ;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl<R: Rt, C: Elements> Apply<R> for IterQ<C> {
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

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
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
            None => match bottom {
                Some(bottom) => bottom,
                None => self.out.ride(),
            },
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.release(ctx)
    }

    // CR claude for eric: [bug/medium] A woken iterq delivers its last element a second
    // time. This sleep remints the reply variable and takes back what was in flight,
    // but keeps `self.out`. When a select re-enters the arm because its scrutinee
    // fired, it emits the kept element again, and the reader counts it twice.
    // Queue::sleep does the same. Iter, Range, throttle and the timers clear their
    // output at sleep because 'a kept event would be re-raised as if it were new'
    // (design/async_sleep_outputs.md), but that doc classes queue and iterq as State
    // and says nothing of their output. In the shape of
    // async_restart::iter_reentry_emits_no_old_element, an iterq loops forever. If the
    // dequeued element is an event, clear `self.out` here and in Queue::sleep (the
    // contents, credits and taken-back items stay), and pin both beside
    // iter_reentry_emits_no_old_element. probe:
    // design/review-2026-11-16/repro/tests-lang-rest-d-iterq-wake-redelivers.gx
    // (tests-lang-rest-d-01)
    // CR claude for eric: [bug/medium] iterq keeps its last element across a sleep, so
    // a select re-entering its arm fires that element again: array::iterq over [10..16]
    // in an arm that sleeps and wakes delivers [10, 10, 11, ..]. Iter::sleep clears
    // `out` because 'a kept event would be re-raised as if it were new'
    // (design/async_sleep_outputs.md), but that doc files iterq and queue under State,
    // which keeps it. Queue::sleep and array's Group::sleep keep their last event the
    // same way. Decide whether these event-stream outputs clear at sleep (self.out =
    // TagValue::phantom()), fix the audit table to match, and pin it. probe:
    // design/review-2026-11-16/repro/collections-str-iterq-reentry-duplicate.gx
    // (collections-str-02)
    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.remint(ctx);
        let back: SmallVec<[Value; 4]> = self.sent.take_back().collect();
        self.triggered += back.len();
        for e in back.into_iter().rev() {
            self.returned.push_front(e)
        }
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.queue.clear();
        self.returned.clear();
        self.triggered = 0;
        self.out = TagValue::phantom();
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

        impl<R: ::graphix_compiler::Rt>
            $crate::EvalCached<R> for $ev
        {
            const EFFECT: ::graphix_compiler::effects::Effect =
                ::graphix_compiler::effects::Effect::Stateless($fast);
            const NAME: &str = $name;
            $(const BUILT: Option<::graphix_compiler::arg::Built> = Some($built);)?

            fn eval(
                &mut self,
                ctx: &mut ::graphix_compiler::ExecCtx<'_, R>,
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

    fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let check = bool::decode(buf)?;
        Ok(Self::with(T::image_decode(ctx, buf)?, check))
    }
}

impl<R: Rt, T: EvalCached<R>, const START: usize, const END: usize> EvalCached<R>
    for OrderChecked<T, START, END>
{
    const NAME: &str = T::NAME;
    const EFFECT: Effect = T::EFFECT;
    const ORDER_ARG: Option<usize> = Some(START);
    const ORDERED: bool = T::ORDERED;
    const BUILT: Option<Built> = T::BUILT;

    fn init(
        ctx: &mut CompileCtx<R>,
        typ: &FnType,
        resolved: Option<&FnType>,
        scope: &Scope,
        from: &[Node<R>],
        top_id: ExprId,
    ) -> Self {
        Self::with(
            T::init(ctx, typ, resolved, scope, from, top_id),
            resolved.is_none_or(|t| t.args[START].typ.orders_refs(&ctx.env)),
        )
    }

    fn typecheck0(
        &mut self,
        ctx: &mut CompileCtx<R>,
        from: &mut [Node<R>],
    ) -> Result<()> {
        self.inner.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx<R>,
        from: &mut [Node<R>],
        resolved: &FnType,
    ) -> Result<()> {
        self.inner.typecheck1(ctx, from, resolved)?;
        self.check = resolved.args[START].typ.orders_refs(&ctx.env);
        Ok(())
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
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

            fn image_decode<R: ::graphix_compiler::Rt>(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_, R>,
                buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                Ok(Self { resolved: ::netidx_core::pack::Pack::decode(buf)? })
            }
        }

        impl<R: ::graphix_compiler::Rt>
            $crate::EvalCached<R> for $ev
        {
            const EFFECT: ::graphix_compiler::effects::Effect =
                ::graphix_compiler::effects::Effect::Stateless($fast);
            const NAME: &str = $name;
            $(const BUILT: Option<::graphix_compiler::arg::Built> = Some($built);)?

            fn init(
                _ctx: &mut ::graphix_compiler::CompileCtx<R>,
                _typ: &::graphix_compiler::typ::FnType,
                resolved: Option<&::graphix_compiler::typ::FnType>,
                _scope: &::graphix_compiler::Scope,
                _from: &[::graphix_compiler::Node<R>],
                _top_id: ::graphix_compiler::expr::ExprId,
            ) -> Self {
                Self { resolved: resolved.cloned() }
            }

            fn typecheck1(
                &mut self,
                _ctx: &mut ::graphix_compiler::CompileCtx<R>,
                _from: &mut [::graphix_compiler::Node<R>],
                resolved: &::graphix_compiler::typ::FnType,
            ) -> ::anyhow::Result<()> {
                self.resolved = Some(resolved.clone());
                Ok(())
            }

            fn eval(
                &mut self,
                ctx: &mut ::graphix_compiler::ExecCtx<'_, R>,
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

            fn image_decode<R: ::graphix_compiler::Rt>(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_, R>,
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

            fn image_decode<R: ::graphix_compiler::Rt>(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_, R>,
                buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                ::netidx_core::pack::Pack::decode(buf)
            }
        }
    )*};
}

impl CachedVals {
    pub fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        encode_varint(self.slots.len() as u64, buf);
        for (v, _) in self.slots.iter() {
            v.encode(buf)?;
        }
        for (_, t) in self.slots.iter() {
            t.bits().encode(buf)?;
        }
        Ok(())
    }

    pub fn image_decode(buf: &mut &[u8]) -> Result<Self, PackError> {
        let n = decode_varint(buf)? as usize;
        let mut vals: LPooled<Vec<Option<Value>>> = LPooled::take();
        for _ in 0..n {
            vals.push(<Option<Value> as Pack>::decode(buf)?);
        }
        let mut slots = Vec::with_capacity(n);
        for v in vals.drain(..) {
            slots.push((v, Tag::from_raw(u8::decode(buf)?)));
        }
        Ok(CachedVals::with(slots.into()))
    }

    pub fn new<R: Rt>(from: &[Node<R>]) -> CachedVals {
        Self::from_values(from.iter().map(|_| None))
    }

    /// Slots holding `values`, each as if it just fired.
    pub fn from_values(values: impl IntoIterator<Item = Option<Value>>) -> CachedVals {
        CachedVals::with(values.into_iter().map(|v| (v, Tag::FIRED)).collect())
    }

    pub fn len(&self) -> usize {
        self.slots.len()
    }

    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    /// Argument `i`'s value, when it has one.
    pub fn value(&self, i: usize) -> Option<&Value> {
        self.slots.get(i)?.0.as_ref()
    }

    /// Each argument's value, `None` where it has none.
    pub fn values(&self) -> impl Iterator<Item = Option<&Value>> {
        self.slots.iter().map(|(v, _)| v.as_ref())
    }

    /// The tag argument `i` last arrived with.
    pub fn tag(&self, i: usize) -> Option<Tag> {
        Some(self.slots.get(i)?.1)
    }

    pub fn clear(&mut self) {
        for (v, t) in self.slots.iter_mut() {
            *v = None;
            *t = Tag::FIRED;
        }
        self.evaluated = Evaluated(false);
    }

    /// True if any arg slot is bottom — tainted or never delivered. The
    /// wrapper bottoms the invocation on this instead of calling `eval`,
    /// so builtin authors never see a bottomed or missing arg.
    pub fn any_bottom(&self) -> bool {
        self.slots.iter().any(|(v, t)| v.is_none() || t.is_bottom())
    }

    /// Update the slots from the arg nodes (a stale production refreshes
    /// its slot silently; a tainted one marks the slot's tag but keeps the
    /// value) and say what that means for the invocation.
    pub fn update<R: Rt>(
        &mut self,
        ctx: &mut ExecCtx<'_, R>,
        from: &mut [Node<R>],
    ) -> Invocation {
        let triggered = self.update_full(ctx, from).is_some_and(|t| t.triggers());
        if self.any_bottom() {
            Invocation::Bottom { fresh: triggered }
        } else if triggered {
            Invocation::Fired
        } else {
            Invocation::Quiet
        }
    }

    /// [`Self::update`] with the full production summary: `None` = no
    /// production; `Some(tag)` = TAINT if any tainted, else FIRED if any
    /// fired, else STALE.
    pub fn update_full<R: Rt>(
        &mut self,
        ctx: &mut ExecCtx<'_, R>,
        from: &mut [Node<R>],
    ) -> Option<Tag> {
        let mut prod: Option<Tag> = None;
        for (src, (slot, slot_tag)) in from.iter_mut().zip(self.slots.iter_mut()) {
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
                    let same = |old: &Value| {
                        graphix_compiler::tval::value_words(old)
                            == graphix_compiler::tval::value_words(v)
                    };
                    if !slot.as_ref().is_some_and(same) {
                        *slot = Some(v.clone());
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

/// The cached argument slots as a fast fn's `&[Value]` view; `None`
/// if any slot has never been delivered.
// CR claude for claude: [perf/low] Every node-walk evaluation of a fast builtin clones
// all its cached arguments into a pooled Vec, one Arc increment and decrement per
// string, array, map or abstract argument, only to lend them as a slice. Store
// CachedVals' values contiguously (`Box<[Value]>` beside the tags, a never-delivered
// slot marked in its tag and read as None by `value`) and pass that slice to the fast
// fn directly. Found by reading; not run. (core-lib-05)
fn fast_args(from: &CachedVals) -> Option<LPooled<Vec<Value>>> {
    let mut args: LPooled<Vec<Value>> = LPooled::take();
    for v in from.values() {
        args.push(v?.clone());
    }
    Some(args)
}

/// Run a builtin's fast fn over the cached argument slots —
/// the node-walk half of a fastcall builtin, so `eval` and the JIT share
/// one implementation.
pub fn fast_eval<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    f: FastFn,
    from: &CachedVals,
) -> Option<Value> {
    let args = fast_args(from)?;
    coretraits::with_hooks(ctx, || f(&args))
}

/// [`fast_eval`] for a `FastCall::Typed` fn: `typ` is the call site's
/// resolved function type (from `typecheck1`).
pub fn fast_eval_typed<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    f: TypedFastFn,
    typ: &FnType,
    from: &CachedVals,
) -> Option<Value> {
    let args = fast_args(from)?;
    coretraits::with_display_hooks(ctx, |env| f(env, typ, &args))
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
pub trait EvalCached<R: Rt>:
    Debug + Default + Send + Sync + ImageState + 'static
{
    const NAME: &str;
    /// The builtin's classification — see `graphix_compiler::Effect`.
    const EFFECT: Effect;
    /// See `graphix_compiler::BuiltIn::ORDERED`.
    const ORDERED: bool = false;
    const ORDER_ARG: Option<usize> = None;
    /// See `graphix_compiler::BuiltIn::BUILT`.
    const BUILT: Option<Built> = None;

    fn init(
        _ctx: &mut CompileCtx<R>,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node<R>],
        _top_id: ExprId,
    ) -> Self {
        Self::default()
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value>;

    /// See `graphix_compiler::BuiltIn::check`.
    fn check(_env: &Env, _args: &[Type]) -> Result<()> {
        Ok(())
    }

    /// The call's value over arguments that did not fire, without the
    /// effect an `Effect::Io` builtin's `eval` performs.
    fn quiet(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        self.eval(ctx, from)
    }

    fn typecheck0(
        &mut self,
        _ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
    ) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        _ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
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

impl<R: Rt, T: EvalCached<R>> BuiltIn<R> for CachedArgs<T> {
    const EFFECT: Effect = T::EFFECT;
    const NAME: &str = T::NAME;
    const ORDERED: bool = T::ORDERED;
    const ORDER_ARG: Option<usize> = T::ORDER_ARG;
    const BUILT: Option<Built> = T::BUILT;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        typ: &'a graphix_compiler::typ::FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        let t = CachedArgs::<T>::with(
            false,
            CachedVals::new(from),
            T::init(ctx, typ, resolved, scope, from, top_id),
        );
        Ok(Box::new(t))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let woke_pending = bool::decode(buf)?;
        let cached = CachedVals::image_decode(buf)?;
        let t = T::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(woke_pending, cached, t)))
    }

    fn check(env: &Env, args: &[Type]) -> Result<()> {
        T::check(env, args)
    }
}

impl<R: Rt, T: EvalCached<R>> Apply<R> for CachedArgs<T> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.woke_pending.encode(buf)?;
        self.cached.image_encode(buf)?;
        self.t.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let woke = std::mem::take(&mut self.woke_pending);
        let (ev, cached, last_result) =
            (&mut self.t, &mut self.cached, &mut self.last_result);
        Self::update_inner(ev, cached, last_result, woke, ctx, from)
    }

    fn typecheck0(
        &mut self,
        ctx: &mut CompileCtx<R>,
        from: &mut [Node<R>],
    ) -> Result<()> {
        self.t.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx<R>,
        from: &mut [Node<R>],
        resolved: &FnType,
    ) -> Result<()> {
        self.t.typecheck1(ctx, from, resolved)
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.woke_pending = true;
        self.cached.evaluated = Evaluated(false);
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.cached.evaluated = Evaluated(false);
    }
}

// CR claude for claude: [risk/medium] A builtin is tied to its Graphix signature by hand
// in three ways nothing checks. Arguments are read by literal index (about 150 reads in
// the stdlib and 70 in netidx-admin, whose `SessionCeremony::update` does index
// arithmetic against the order of labels in its `.gx`), and a `prepare_args` that reads
// the wrong one answers nothing, with no error. Error tags are strings:
// `QueueFn::update` answers a `QueueFnErr` its `-> 'a` signature does not hold. And the
// signature is written in the `.gxi` and again on each `.gx` binding (430 of them).
// Resolve each argument's index by name from the `FnType` `init` is given, and let a
// builtin binding take its types from its `.gxi` val as an impl method takes its
// trait's. Found by reading; not run. (a-stdlib-11)
// 2026-11-30 claude: Eric ruled (2026-12-01): 'as for a-stdlib-11, I agree with both,
// I'm reading the first item as having no impact on runtime performance and approving
// it under that assumption.' Both: resolving each argument's index by name from the
// FnType at init, with nothing added to a call's cost, and a builtin binding taking its
// types from its .gxi val.
// 2026-12-01 claude: Built 2026-11-30 and 2026-12-01, the first two of the three ties
// (main 3ebfb838a through aa891236f; netidx-admin a9b18a15). Arguments: a package's
// build writes crate::sig from its .gx and .gxi (graphix_ast_pack::sig), and every
// builtin of the stdlib and of netidx-admin reads through it, by #[builtin] on a fn or
// an async fn (names, arity and types checked by rustc) or by sig::..::index; resolution
// is at build time, so a call and an instance's init cost what they did (str::replace
// fused 76.3 -> 76.1 ns). Signatures: a binding takes its val's (a-packages-05, XCR).
// NOT done, so this stays a CR: error tags are still strings no signature is checked
// against (QueueFn::update's QueueFnErr under -> 'a is as this CR says).
// 2026-12-01 claude: Two more of the ties are checked since 2026-12-01: a handle is read
// by its Rust type (abstract_wrapper! gives it the readers), and every binding of a
// #[builtin] is held at compile to the kinds its package's build read for it
// (arg::Built::admits), a trait impl's method included. Still unchecked, so this stays a
// CR: error tags, which remain strings no signature is compared with.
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

    fn init<R: Rt>(
        _ctx: &mut CompileCtx<R>,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node<R>],
        _top_id: ExprId,
    ) -> Self {
        Self::default()
    }

    /// Take runtime state `init` could not reach (it compiles, the
    /// runtime is not there); runs at each update, before `prepare_args`.
    fn attach<R: Rt>(&mut self, _ctx: &mut ExecCtx<'_, R>) {}

    /// map the final value with access to self and ctx
    fn map_value<R: Rt>(&mut self, _ctx: &mut ExecCtx<'_, R>, v: Value) -> Option<Value> {
        Some(v)
    }

    fn typecheck0<R: Rt>(
        &mut self,
        _ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
    ) -> Result<()> {
        Ok(())
    }

    fn typecheck1<R: Rt>(
        &mut self,
        _ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
        _resolved: &FnType,
    ) -> Result<()> {
        Ok(())
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args>;
    fn eval(args: Self::Args) -> impl Future<Output = Value> + Send;
}

impl<T> CachedArgs<T> {
    fn update_inner<'a, R: Rt>(
        ev: &mut T,
        cached: &mut CachedVals,
        last_result: &'a mut TagValue,
        woke: bool,
        ctx: &mut ExecCtx<'_, R>,
        from: &mut [Node<R>],
    ) -> &'a TagValue
    where
        T: EvalCached<R>,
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
            // CR claude for eric: [doc-drift/low] This arm evaluates once over standing
            // arguments for every effect class, so a `Sync` builtin on this wrapper
            // (the stdio handles, `http::client`, `http::default_client`, the db cursor
            // constructors) has a value in an arm entered after the first cycle:
            // `sys::io::stdout(null)` there stands a handle where `count(null)` gives
            // nothing. bind_driven_bodies.md rule 5 says every `Sync` builtin gives
            // nothing until an input fires and that `EFFECT` is the split. Either ride
            // here when `!of_args`, or state in the doc that these constructors stand
            // their value at entry. probe:
            // design/review-2026-11-16/repro/x-sleep-wake-sync-ctor-in-late-arm.gx
            // (x-sleep-wake-07)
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
    extract_cast_type(env, resolved)
}

/// Stored data `v` read back as `t` ([`data_target`]); data it can't be is
/// an error tagged `tag`.
pub fn read_back<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    t: &Type,
    tag: &ArcStr,
    v: Value,
) -> Value {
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
    fn release<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.drop_calls(ctx);
        self.var.release(ctx);
    }

    /// `release`, then answer under a fresh reply id.
    fn renew<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.drop_calls(ctx);
        self.var.remint(ctx);
    }

    /// Abort the calls in flight, drop those queued and release the ids
    /// of the calls replaced.
    // CR claude for eric: [risk/medium] At a delete this aborts the calls of an eval
    // that is not cancel-safe, the ones a sleep lets finish because stopping them
    // mid-way loses what they did. The stream outlives the site: a read_exact that had
    // taken 4 of 10 bytes when its collection slot was deleted lost them (a sleep there
    // gives them back), and a write_exact is cut half written. reclaim_all already
    // settles the replies; only the abort is in the way. Let a kept site's evals run
    // without the abort race, or record why delete differs from sleep. probe:
    // design/review-2026-11-16/repro/x-async-io-delete-aborts-read-exact.gx
    // (x-async-io-06)
    fn drop_calls<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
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
    fn replace<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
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
    fn answer_next_cycle<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>, v: Value) {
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
    fn replaced_reply<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) -> Option<Value> {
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

impl<R: Rt, T: EvalCachedAsync> BuiltIn<R> for CachedArgsAsync<T> {
    const NAME: &str = T::NAME;
    const BUILT: Option<Built> = T::BUILT;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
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
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let cached = CachedVals::image_decode(buf)?;
        let var = RtVar::image_decode(ctx, buf)?;
        let panic_tag = Pack::decode(buf)?;
        let data_result = Pack::decode(buf)?;
        let t = T::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(cached, var, panic_tag, data_result, t)))
    }
}

impl<R: Rt, T: EvalCachedAsync> Apply<R> for CachedArgsAsync<T> {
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

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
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
            let aborted = self.abort.get_or_insert_with(Abort::new).rx.clone();
            let eval = std::panic::AssertUnwindSafe(T::eval(args)).catch_unwind();
            ctx.rt.spawn_var(async move {
                let v = match future::select(std::pin::pin!(eval), aborted).await {
                    future::Either::Left((Ok(v), _)) => v,
                    // a panicking eval still answers, so the site runs its next call
                    future::Either::Left((Err(_), _)) => {
                        log::error!(target: graphix_compiler::FAILURE_TARGET, "{} panicked", T::NAME);
                        match &panic_tag {
                            Some(tag) => errf!(tag.clone(), "{} panicked", T::NAME),
                            None => PANICKED.clone(),
                        }
                    }
                    future::Either::Right(_) => ABORTED.clone(),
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
                Invocation::Bottom { fresh } => self.out.set_bottom(fresh),
                Invocation::Quiet | Invocation::Fired => self.out.ride(),
            },
        }
    }

    fn typecheck0(
        &mut self,
        ctx: &mut CompileCtx<R>,
        from: &mut [Node<R>],
    ) -> Result<()> {
        self.t.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx<R>,
        from: &mut [Node<R>],
        resolved: &FnType,
    ) -> Result<()> {
        self.data_result = data_result::<T>(&ctx.env, Some(resolved));
        self.t.typecheck1(ctx, from, resolved)
    }

    // CR claude for eric: [bug/medium] A delete goes through `drop_calls`, which drops
    // `abort` for a site whose eval is not `CANCEL_SAFE` too. The eval is cut mid-way,
    // which is exactly the loss `CANCEL_SAFE = false` declares. In the probe, a
    // `read_exact` that had consumed 4 of its 8 bytes when its array::map slot was
    // removed loses them, and the stream's next reader gets "BBBB". The same read in an
    // arm that sleeps gives the bytes back and the next reader gets "AAAA". The site
    // goes away but the stream often does not (a removed slot, a replaced function
    // value, a reloaded module). Two options: treat a delete like a sleep for `kept`
    // sites (reclaim_all and let the calls finish unanswered, at the cost of a read on
    // an idle stream holding it open until it ends), or make each non-cancel-safe eval
    // hand back its partial work when dropped (a guard in the read evals that pushes
    // the bytes read so far back to the stream). design/builtins.md says delete aborts,
    // so this needs a ruling. probe:
    // design/review-2026-11-16/repro/core-lib-delete-aborts-unsafe-read.gx Also
    // reported as (x-concurrency-01). (core-lib-01)
    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.release(ctx);
        self.cached.clear();
    }

    /// Nothing made before a sleep answers after it: the calls in flight
    /// are aborted and those queued dropped, under a fresh reply id. An
    /// eval not cancel-safe is let finish instead, its replies taken back
    /// ([`EvalCachedAsync::reclaim`]).
    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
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
    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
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
struct Once {
    val: bool,
    out: TagValue,
}

impl Once {
    fn with(val: bool) -> Self {
        Once { val, out: TagValue::phantom() }
    }
}

impl<R: Rt> BuiltIn<R> for Once {
    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let _ = ctx;
        Ok(Box::new(Once::with(bool::decode(buf)?)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_once::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Once::with(false)))
    }
}

impl<R: Rt> Apply<R> for Once {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.val.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let res = match from.get_mut(crate::sig::core_once::index::v) {
            Some(v) => {
                let x = v.update(ctx);
                // CR claude for eric: [bug/high] A `let` over once stays bottom for
                // good after its input's bottom spell, while the same call written
                // inline recovers. When the input comes back after the shot is spent,
                // update answers `self.out.ride()`, a quiet stale production. The value
                // leaves bottom without firing (design/organic_firing.md rule 2), and a
                // let binding republishes only a production that fires, so its readers
                // keep the bottom. Counted::update (take) and Filter::update do the
                // same. This breaks the skill's holder idiom `let h = once(g)`: with a
                // `_ => never()` arm in g's select, `h(1)` is bottom for the rest of
                // the program. Decide whether once and take stop consuming their input
                // after the shot (never bottom again) or go bottom and fire the held
                // value when the input returns. Either way, pin let-vs-inline agreement
                // for once, take and filter. probe:
                // design/review-2026-11-16/repro/lang-skill-once-stuck-bottom.gx
                // (lang-skill-01)
                if let Some(bottom) = bottom_of([x.tag()]) {
                    return bottom;
                }
                seam_tick(x).and_then(|tv| {
                    if self.val {
                        None
                    } else {
                        self.val = true;
                        Some(TagValue::fired(tv.value_cloned()))
                    }
                })
            }
            _ => None,
        };
        match res {
            Some(tv) => self.out.set(tv),
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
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
    out: TagValue,
}

impl<const TAKE: bool> Counted<TAKE> {
    fn with(n: Option<usize>) -> Self {
        Counted { n, out: TagValue::phantom() }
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

impl<R: Rt, const TAKE: bool> BuiltIn<R> for Counted<TAKE> {
    fn image_decode(
        _ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let n = Option::<u64>::decode(buf)?.map(|n| n as usize);
        Ok(Box::new(Self::with(n)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str =
        if TAKE { crate::sig::core_take::NAME } else { crate::sig::core_skip::NAME };

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::with(None)))
    }
}

impl<R: Rt, const TAKE: bool> Apply<R> for Counted<TAKE> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.n.map(|n| n as u64).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let n = from[Self::N].update(ctx);
        let n_tag = n.tag();
        seed_count(n, &mut self.n);
        let x = from[Self::E].update(ctx);
        if let Some(bottom) = bottom_of([n_tag, x.tag()]) {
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

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.n = None;
        self.out = TagValue::phantom();
    }
}

fn fc_all(args: &[Value]) -> Option<Value> {
    let crate::sig::core_all::Args { a, args } = crate::sig::core_all::args(args);
    args.iter().all(|v| v == a).then(|| a.clone())
}

/// `all`: its first argument when every argument equals it, references
/// compared by what they name, as `==` compares them.
#[derive(Debug, Default)]
pub(crate) struct AllEv {
    /// the argument type, when it holds references
    refs: Option<Type>,
}

impl ImageState for AllEv {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.refs.encode(buf)
    }

    fn image_decode<R: Rt>(
        _ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        Ok(Self { refs: Pack::decode(buf)? })
    }
}

// CR claude for claude: [bug/high] `all` fuses through `fc_all`, which compares values
// raw, while `AllEv::eval` compares references by what they name (`ctx.ref_targets`),
// as `==` does. An abstract type wrapping a reference (`type W = Abstract<&i64>`)
// crosses the kernel boundary as a Value, so `|p: W, q: W| all(p, q)` fuses. There it
// bottoms where the node-walk answers `p`, because two `&x` are two cells naming one
// place. Emit refuses `==` over the same type ("comparison over references requires
// runtime context"), but `all` has no such guard: lowering's `builtin_order_arg` check
// covers only builtins that order. Fix: let a builtin declare the argument it compares
// with its trait (Eq here, Ord for the `OrderChecked` ones), and refuse the fast call
// in `try_register_builtin_call_from_callsite` when the argument's type
// `compares_refs`. Pin it beside `any_reference_all_in_lambda`, whose `Any` never
// reaches a kernel. probe:
// design/review-2026-11-16/repro/x-builtin-effects-all-refs-jit.gx
// (x-builtin-effects-01)
impl<R: Rt> EvalCached<R> for AllEv {
    const EFFECT: Effect =
        Effect::Stateless(Some(graphix_compiler::FastCall::Plain(fc_all)));
    const NAME: &str = crate::sig::core_all::NAME;

    fn init(
        ctx: &mut CompileCtx<R>,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        from: &[Node<R>],
        _top_id: ExprId,
    ) -> Self {
        use crate::sig::core_all::index as a;
        let refs = from.get(a::a).map(|n| n.typ()).filter(|t| t.compares_refs(&ctx.env));
        Self { refs: refs.cloned() }
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        use crate::sig::core_all::index as a;
        let Some(t) = &self.refs else { return fast_eval(ctx, fc_all, from) };
        let hd = from.value(a::a)?;
        let named = ctx.ref_targets(t, hd);
        for v in from.values().skip(a::args) {
            let v = ctx.ref_targets(t, v?);
            if !coretraits::with_hooks(ctx, || v == named) {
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
struct Filter<R: Rt> {
    pred: genn::Callback<R>,
    pending: Option<Value>,
    out: TagValue,
}

impl<R: Rt> Filter<R> {
    fn with(pred: genn::Callback<R>) -> Self {
        Self { pred, pending: None, out: TagValue::phantom() }
    }
}

impl<R: Rt> BuiltIn<R> for Filter<R> {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_filter::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        typ: &'a graphix_compiler::typ::FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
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
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let pred = genn::Callback::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(pred)))
    }
}

impl<R: Rt> Apply<R> for Filter<R> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.pending.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.pred.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        use crate::sig::core_filter::index as a;
        if let Some(tv) = seam_value(from[a::f].update(ctx)) {
            self.pred.feed_fn(ctx, tv.clone());
        }
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        if let Some(tv) = seam_value(x) {
            self.pending = Some(tv.value_cloned());
            self.pred.feed_arg(ctx, 0, tv.clone());
        }
        let pred = self.pred.update(ctx);
        if let Some(bottom) = bottom_of([x_tag, pred.tag()]) {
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
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
    ) -> anyhow::Result<()> {
        self.pred.typecheck0(ctx)
    }

    fn refs(&self, refs: &mut Refs) {
        self.pred.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.pred.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.pred.sleep(ctx);
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.pending = None;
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
    out: TagValue,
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
            out: TagValue::phantom(),
        }
    }
}

impl<R: Rt> BuiltIn<R> for Queue {
    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }

    const NAME: &str = crate::sig::core_queue::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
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

impl<R: Rt> Apply<R> for Queue {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // banked fires and arrivals exist only once a cycle ran
        if self.triggered > 0 || self.pushed > 0 || !self.sent.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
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
        while self.triggered > 0
            && let Some((i, v)) = self.queue.pop_front()
        {
            self.triggered -= 1;
            self.sent.send(ctx, &self.var, (i, v.clone()), v);
        }
        match self.sent.receive(ctx, &self.var) {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => match bottom {
                Some(bottom) => bottom,
                None => self.out.ride(),
            },
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.release(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.remint(ctx);
        let back: SmallVec<[(u64, Value); 4]> = self.sent.take_back().collect();
        self.triggered += back.len();
        for item in back.into_iter().rev() {
            self.queue.push_front(item)
        }
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.queue.clear();
        self.triggered = 0;
        self.pushed = 0;
        self.floor = 0;
        self.out = TagValue::phantom();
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

impl<R: Rt> BuiltIn<R> for Hold {
    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let _ = ctx;
        let triggered = decode_varint(buf)? as usize;
        let current = Pack::decode(buf)?;
        Ok(Box::new(Self::with(triggered, current)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_hold::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        match from.len() {
            crate::sig::core_hold::ARITY => Ok(Box::new(Self::with(0, None))),
            _ => bail!("expected two arguments"),
        }
    }
}

impl<R: Rt> Apply<R> for Hold {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        encode_varint(self.triggered as u64, buf);
        self.current.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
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

    fn delete(&mut self, _: &mut ExecCtx<'_, R>) {}

    fn sleep(&mut self, _: &mut ExecCtx<'_, R>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.triggered = 0;
        self.current = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
struct Range {
    var: RtVar,
    args: CachedVals,
    out: TagValue,
}

impl Range {
    fn with(var: RtVar, args: CachedVals) -> Self {
        Range { var, args, out: TagValue::phantom() }
    }
}

impl<R: Rt> BuiltIn<R> for Range {
    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let var = RtVar::image_decode(ctx, buf)?;
        let args = CachedVals::image_decode(buf)?;
        Ok(Box::new(Self::with(var, args)))
    }

    const NAME: &str = crate::sig::core_range::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        let var = RtVar::new(ctx, top_id);
        let args = CachedVals::new(from);
        Ok(Box::new(Self::with(var, args)))
    }
}

/// Each element of a range is one queued set_var, so the range is
/// capped at `MAX_ARRAY_INIT_LEN` elements.
fn range_len_exceeds_cap(i: i64, j: i64) -> bool {
    j as i128 - i as i128 > graphix_compiler::node::MAX_ARRAY_INIT_LEN as i128
}

impl<R: Rt> Apply<R> for Range {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.var.image_encode(buf)?;
        self.args.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        use crate::sig::core_range::index as a;
        let invocation = self.args.update(ctx, from);
        if invocation == Invocation::Fired {
            let err = match (self.args.value(a::i), self.args.value(a::j)) {
                (Some(Value::I64(i)), Some(Value::I64(j))) if i <= j => {
                    let e = literal!("RangeError");
                    if range_len_exceeds_cap(*i, *j) {
                        Some(errf!(
                            e,
                            "range {i}..{j} exceeds the {} element limit",
                            graphix_compiler::node::MAX_ARRAY_INIT_LEN
                        ))
                    } else {
                        // CR claude for claude: [perf/low] Every element is queued as a
                        // runtime write at once, and the runtime holds them all while
                        // it delivers one a cycle. range(0, 16000000), the cap, peaks
                        // at 1.08 GB RSS against 73 MB idle. The cap bounds one
                        // invocation, so each later firing appends another backlog.
                        // Keep a `(next, end)` cursor per pending range, as `IterQ`
                        // keeps its cursors, and set the next element when the previous
                        // one is delivered. That gives the same pacing in O(1) memory,
                        // and `range_len_exceeds_cap` can go. `Iter::update` clones its
                        // collection into the queue the same way. probe:
                        // design/review-2026-11-16/repro/core-lib-range-eager-memory.sh
                        // (core-lib-04)
                        for v in *i..*j {
                            ctx.rt.set_var(self.var.id, Value::I64(v));
                        }
                        None
                    }
                }
                _ => {
                    let e = literal!("RangeError");
                    Some(err!(e, "invalid args i must be <= j"))
                }
            };
            // CR claude for claude: [bug/low] This returns the RangeError before the
            // delivery check below. An element of an earlier range that the runtime
            // delivers this cycle is never output: range(0, 5) whose `j` turns -1 as
            // element 2 arrives yields 0, 1, err, 3, 4. Send the error through
            // `self.var`, so it queues behind the elements already sent, or hold it for
            // the next cycle as `CachedArgsAsync::update` does with
            // `answer_next_cycle`. probe:
            // design/review-2026-11-16/repro/core-lib-range-error-drops-element.gx
            // (core-lib-03)
            if let Some(e) = err {
                return self.out.set(TagValue::fired(e));
            }
        }
        match ctx.event.variables.get(&self.var.id).map(|tv| tv.value_cloned()) {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => match invocation {
                Invocation::Bottom { fresh } => self.out.set_bottom(fresh),
                _ => self.out.ride(),
            },
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.release(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.remint(ctx);
        self.out = TagValue::phantom();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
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
    out: TagValue,
}

impl Throttle {
    fn with(wait: Duration, top_id: ExprId, last_v: Option<Value>) -> Self {
        Self { wait, run: Run::Idle, top_id, last_v, out: TagValue::phantom() }
    }
}

impl<R: Rt> BuiltIn<R> for Throttle {
    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let _ = ctx;
        let wait = Duration::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let last_v = Pack::decode(buf)?;
        Ok(Box::new(Self::with(wait, top_id, last_v)))
    }

    const NAME: &str = crate::sig::core_throttle::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::with(Duration::ZERO, top_id, None)))
    }
}

impl<R: Rt> Apply<R> for Throttle {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // a running timer and its wall-clock mark exist only once a cycle ran
        if !matches!(self.run, Run::Idle) {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.wait.encode(buf)?;
        self.top_id.encode(buf)?;
        self.last_v.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        // A fired duration retunes the wait; any value-bearing delivery
        // of the throttled arg lands in `last_v`, but only a fired one
        // is an event to throttle.
        // a standing rate this throttle has not taken (a sibling consumed
        // its fire) is taken as a fired one is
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
        if let Some(tv) = seam_value(x) {
            up1 = tv.is_fired();
            self.last_v = Some(tv.value_cloned());
        }
        // a value held for a timer delivers; a bottom stands in place of
        // a ride
        let bottom = bottom_of([rate_tag, x_tag]);
        macro_rules! ride {
            () => {
                return match bottom {
                    Some(bottom) => bottom,
                    None => self.out.ride(),
                }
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
            maybe_schedule!(last)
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

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        if let Run::Pending { tid, .. } = self.run {
            ctx.release_var(tid, self.top_id);
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.delete(ctx);
        if let Run::Pending { last, .. } = self.run {
            self.run = Run::Held { last };
        }
        self.out = TagValue::phantom();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.run = Run::Idle;
        self.last_v = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
struct Count {
    count: i64,
    out: TagValue,
}

impl Count {
    fn with(count: i64) -> Self {
        Count { count, out: TagValue::phantom() }
    }
}

impl<R: Rt> BuiltIn<R> for Count {
    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let _ = ctx;
        Ok(Box::new(Count::with(i64::decode(buf)?)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_count::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Count::with(0)))
    }
}

impl<R: Rt> Apply<R> for Count {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.count.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let x = from[crate::sig::core_count::index::x].update(ctx);
        if let Some(bottom) = bottom_of([x.tag()]) {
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

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.count = 0;
        self.out = TagValue::phantom();
    }
}

#[builtin]
fn core_mean(v: &Value, args: &[Value]) -> Value {
    static TAG: ArcStr = literal!("MeanError");
    let mut total = 0.;
    let mut samples = 0;
    for v in spread(std::slice::from_ref(v)).chain(spread(args)) {
        match v.clone().cast_to::<f64>() {
            Err(e) => return errf!(TAG, "{e:#}"),
            Ok(v) => {
                total += v;
                samples += 1;
            }
        }
    }
    match samples {
        0 => err!(TAG, "mean requires at least one argument"),
        n => Value::F64(total / n as f64),
    }
}

/// The last value, as compared; the output; the argument type when it
/// holds a reference, which compares by what it names.
#[derive(Debug)]
struct Uniq(Option<Value>, TagValue, Option<Type>);

impl Uniq {
    fn new<R: Rt>(ctx: &CompileCtx<R>, last: Option<Value>, from: &[Node<R>]) -> Self {
        let refs = from
            .get(crate::sig::core_uniq::index::v)
            .map(|n| n.typ())
            .filter(|t| t.compares_refs(&ctx.env));
        Self(last, TagValue::phantom(), refs.cloned())
    }
}

impl<R: Rt> BuiltIn<R> for Uniq {
    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Uniq::new(ctx, Pack::decode(buf)?, from)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_uniq::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Uniq::new(ctx, None, from)))
    }
}

impl<R: Rt> Apply<R> for Uniq {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.0.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let (last, out) = (&mut self.0, &mut self.1);
        let tv = from[crate::sig::core_uniq::index::v].update(ctx);
        // a bottom input is a bottom output, and what comes back from it
        // is new
        if tv.tag().is_bottom() {
            *last = None;
            return out.set_bottom(tv.tag().triggers());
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
            Some(l) if !coretraits::hooks_live(&ctx.env) => !structural_eq(l, &cmp),
            _ => coretraits::with_hooks(ctx, || Some(&cmp) != last.as_ref()),
        };
        if changed {
            *last = Some(cmp);
            out.set(TagValue::fired(v))
        } else {
            out.ride()
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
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

    fn emit<R: Rt>(
        self,
        ctx: &mut ExecCtx<'_, R>,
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
    fn perform<R: Rt>(
        self,
        ctx: &mut ExecCtx<'_, R>,
        site: &IoSite,
        dest: &Value,
        msg: &Value,
    ) {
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

impl<R: Rt, const DEST: usize, const MSG: usize> Apply<R> for PrintCall<DEST, MSG> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.dest.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let dest = from[DEST].update(ctx);
        let dest_bottom = dest.is_bottom();
        if let Some(d) =
            seam_value(dest).and_then(|tv| tv.value_cloned().cast_to::<LogDest>().ok())
        {
            self.dest = d;
        }
        let msg = from[MSG].update(ctx);
        let tag = msg.tag();
        let v = match seam_value(msg) {
            Some(tv) if !dest_bottom => tv.value_cloned(),
            _ => return self.out.set_bottom_as(tag),
        };
        if tag.is_fired() {
            self.printer.emit(ctx, self.dest, from[MSG].spec(), from[MSG].typ(), &v);
        }
        self.out.set(TagValue::tagged(self.printer.result(&v), tag))
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {}
}

/// Where a print builtin's output goes this cycle, and the line it
/// writes there.
fn emit_line<R: Rt>(ctx: &mut ExecCtx<'_, R>, dest: LogDest, line: &str, suffix: &str) {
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
        // CR claude for claude: [bug/medium] Rust's stdout is line-buffered and nothing
        // here flushes it. `println`, `log` and `dbg` end in a newline, but `print`
        // does not, so its text waits for some later newline or the exit. `print("name?
        // ")` followed by a read of stdin shows the prompt only together with the
        // reply. Flush the locked handle after the write when the text does not end in
        // '\n' (Stderr is unbuffered). probe:
        // design/review-2026-11-16/repro/core-lib-print-unflushed-prompt.sh
        // (core-lib-02)
        (LogDest::Stdout, None) => {
            let _ = write!(std::io::stdout().lock(), "{line}{suffix}");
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

        impl<R: Rt> BuiltIn<R> for $type {
            const EFFECT: Effect = Effect::Io(Some(IoCall {
                result: $result,
                trigger: Self::MSG,
                diagnostic: $diagnostic,
            }));
            const NAME: &str = crate::sig::$sig::NAME;

            fn init<'a, 'b, 'c, 'd>(
                _ctx: &'a mut CompileCtx<R>,
                _typ: &'a graphix_compiler::typ::FnType,
                _resolved: Option<&'d FnType>,
                _scope: &'b Scope,
                _from: &'c [Node<R>],
                _top_id: ExprId,
            ) -> Result<Box<dyn Apply<R>>> {
                let printer = $printer;
                let dest = printer.default_dest();
                Ok(Box::new(PrintCall::<{ $type::DEST }, { $type::MSG }>::with(
                    printer, dest,
                )))
            }

            fn image_decode(
                _ctx: &mut ExecCtx<'_, R>,
                _from: &[Node<R>],
                buf: &mut &[u8],
            ) -> Result<Box<dyn Apply<R>>, PackError> {
                let dest = LogDest::decode(buf)?;
                Ok(Box::new(PrintCall::<{ $type::DEST }, { $type::MSG }>::with(
                    $printer, dest,
                )))
            }

            fn perform(ctx: &mut ExecCtx<'_, R>, site: &IoSite, args: &[Value]) {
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
        Filter as Filter<GXRt<X>>,
        Queue,
        queuefn::QueueFn as queuefn::QueueFn<GXRt<X>>,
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
/// within the timeout is dropped; None (the default) waits.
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
    use graphix_compiler::{BindId, expr::parser::parse_fn_type, reference};
    use graphix_rt::{GXRt, NoExt};

    #[tokio::test]
    async fn ordered_builtin_checks_only_unknown_types() -> Result<()> {
        let mut state = GXRt::<NoExt>::new_state()?;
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
}
