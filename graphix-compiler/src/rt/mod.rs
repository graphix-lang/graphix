//! A general purpose graphix runtime
//!
//! This module implements a generic graphix runtime suitable for most
//! applications, including applications that implement custom graphix
//! builtins. On a current-thread tokio runtime the graphix interpreter runs
//! as a task on the caller's thread; on a multi-thread tokio runtime it runs
//! on a thread of its own driven through `Handle::block_on`, and can be
//! interacted with via a handle. All features of the standard library are
//! supported by this runtime.
use crate::{
    BindId, CFlag, Control, ExecState, FusionStats, LambdaId, ParMode, Scope, StopCause,
    WORKER_STACK, cost,
    env::Env,
    expr::{BufferOverrides, ExprId, Load, ModPath, Probe, ResolverFactory, ResolverRef},
    ide::Ide,
    image::ProgramRoot,
    node::lambda::LambdaDef,
    typ::{FnType, Type},
};
use anyhow::{Context, Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::Bytes;
use derive_builder::Builder;
use enumflags2::BitFlags;
use futures::FutureExt;
use log::error;
use netidx_core::atomic_id;
use netidx_value::FromValue;
use netidx_value::{ValArray, Value};
use parking_lot::Mutex;
use poolshark::global::GPooled;
use serde_derive::{Deserialize, Serialize};
use smallvec::{SmallVec, smallvec};
use std::{fmt, panic::AssertUnwindSafe, path::PathBuf, sync::Arc};
use tokio::{
    runtime::RuntimeFlavor,
    select,
    sync::{
        Notify,
        mpsc::{self as tmpsc},
        oneshot,
    },
    task::{self, JoinHandle},
};

mod admit;
pub mod debug;
mod gx;
mod gxrt;
mod park;
mod reconcile;
use gx::GX;
pub use gxrt::GXRt;
pub use reconcile::{ReconcilePlan, keep_equal, reconcile, reconcile_sync};

/// Why a program image was not written: fusion is on and the JIT cannot
/// be built, so the program has no kernels to image. The program runs
/// unfused.
#[derive(Debug, Clone, Copy)]
pub struct JitUnavailable;

impl fmt::Display for JitUnavailable {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("the JIT is unavailable, so the program has no kernels")
    }
}

impl std::error::Error for JitUnavailable {}

#[derive(Debug)]
pub struct CompExp {
    pub id: ExprId,
    pub typ: Type,
    pub output: bool,
    rt: GXHandle,
}

impl Drop for CompExp {
    fn drop(&mut self) {
        let _ = self.rt.0.tx.send(ToGX::Delete { id: self.id });
    }
}

#[derive(Debug)]
pub struct CompRes {
    pub exprs: SmallVec<[CompExp; 1]>,
    pub env: Env,
    /// The regions the runtime had fused when the compile ended, before a
    /// cycle ran what it compiled: a run-time bind fuses later.
    pub fused: usize,
}

/// Result of a typecheck-only compile pass: the env as it would be after
/// the source compiled, plus the IDE side-channels ([`Ide`]) seen during
/// compilation (empty for non-LSP compiles).
#[derive(Debug)]
pub struct CheckResult {
    pub env: Env,
    pub ide: Ide,
}

/// Refusal from a typecheck-only pass, carrying any partial env and IDE
/// records accumulated before the first error under `lsp_mode`.
#[derive(Debug)]
pub struct CheckFailure {
    pub error: anyhow::Error,
    pub partial: Option<CheckResult>,
}

impl From<anyhow::Error> for CheckFailure {
    fn from(error: anyhow::Error) -> Self {
        Self { error, partial: None }
    }
}

pub struct Ref {
    pub id: ExprId,
    // the most recent value of the variable
    pub last: Option<Value>,
    pub bid: BindId,
    pub typ: Type,
    rt: GXHandle,
}

impl Drop for Ref {
    fn drop(&mut self) {
        let _ = self.rt.0.tx.send(ToGX::Delete { id: self.id });
    }
}

impl Ref {
    /// set the value of the ref `r <-`
    ///
    /// This will cause all nodes dependent on this id to update. This is the
    /// same thing as the `<-` operator in Graphix. This does the same thing as
    /// `GXHandle::set`
    pub fn set<T: Into<Value>>(&mut self, v: T) -> Result<()> {
        self.rt.set(self.bid, v)
    }

    /// set the value pointed to by ref `*r <-`
    ///
    /// This will cause all nodes dependent on *id to update. This is the same
    /// as the `*r <-` operator in Graphix. This does the same thing as
    /// `GXHandle::set` using the target id.
    pub fn set_deref<T: Into<Value>>(&mut self, v: T) -> Result<()> {
        self.rt.set_deref(self.bid, v)
    }

    /// Process an update
    ///
    /// If the expr id refers to this ref, then set `last` to `v` and return a
    /// mutable reference to `last`, otherwise return None. This will also
    /// update `last` if the id matches.
    pub fn update(&mut self, id: ExprId, v: &Value) -> Option<&mut Value> {
        if self.id == id {
            self.last = Some(v.clone());
            self.last.as_mut()
        } else {
            None
        }
    }
}

/// The sorted field slice of a struct value.
#[doc(hidden)]
pub fn struct_fields(v: &Value) -> Result<&[Value]> {
    crate::rep::struct_fields(v).ok_or_else(|| anyhow!("expected a struct, got {v}"))
}

/// The bind id held by field `name` in an already-unwrapped struct field slice.
#[doc(hidden)]
pub fn field_id_in(fields: &[Value], name: &str) -> Result<BindId> {
    crate::rep::field_named(fields, name)
        .and_then(|(_, v)| v.clone().cast_to::<BindId>().ok())
        .ok_or_else(|| anyhow!("no field {name}"))
}

/// The bind id a widget value's struct holds in the field `name`.
#[doc(hidden)]
pub fn field_id(v: &Value, name: &str) -> Result<BindId> {
    use crate::rep;
    match rep::struct_fields(v) {
        Some(fields) => field_id_in(fields, name),
        None => bail!("expected a struct with the field {name}, got {v}"),
    }
}

/// A widget's reactive properties, each named once with its type: the
/// struct of `TRef`s, `compile` from a widget value whose fields are the
/// properties' bind ids (it may hold other fields), compiling every ref
/// at once, `update` (true when one of them took the update), and
/// `update_changed` (same, skipping deliveries equal to the last value).
///
/// ```ignore
/// props! { pub(crate) struct GaugeProps { label: Option<SpanV>, ratio: f64 } }
/// ```
#[macro_export]
macro_rules! props {
    ($vis:vis struct $name:ident { $($field:ident: $ty:ty),* $(,)? }) => {
        $vis struct $name {
            $(pub $field: $crate::rt::TRef<$ty>,)*
        }

        impl $name {
            pub async fn compile(
                gx: &$crate::rt::GXHandle,
                v: &$crate::rt::__private::Value,
            ) -> $crate::rt::__private::anyhow::Result<Self> {
                use $crate::rt::__private::anyhow::Context as _;
                let names = [$(stringify!($field)),*];
                let mut refs = gx.compile_fields(v, &names).await?;
                let mut refs = refs.drain(..);
                Ok(Self {
                    $($field: $crate::rt::TRef::new(refs.next().expect("one ref a field"))
                        .context(stringify!($field))?,)*
                })
            }

            #[allow(unused)]
            pub fn compile_in(
                b: &mut $crate::rt::GXBatch<'_>,
                v: &$crate::rt::__private::Value,
            ) -> $crate::rt::__private::anyhow::Result<Self> {
                use $crate::rt::__private::anyhow::Context as _;
                let fields = $crate::rt::struct_fields(v)?;
                let _ = (&*b, fields);
                Ok(Self {
                    $($field: {
                        let id = $crate::rt::field_id_in(fields, stringify!($field))?;
                        let r = b.compile_ref(id).context(stringify!($field))?;
                        $crate::rt::TRef::new(r).context(stringify!($field))?
                    },)*
                })
            }

            #[allow(unused)]
            pub fn update(
                &mut self,
                id: $crate::rt::__private::ExprId,
                v: &$crate::rt::__private::Value,
            ) -> $crate::rt::__private::anyhow::Result<bool> {
                use $crate::rt::__private::anyhow::Context as _;
                let mut changed = false;
                $(changed |= self.$field.update(id, v).context(stringify!($field))?.is_some();)*
                Ok(changed)
            }

            #[allow(unused)]
            pub fn update_changed(
                &mut self,
                id: $crate::rt::__private::ExprId,
                v: &$crate::rt::__private::Value,
            ) -> $crate::rt::__private::anyhow::Result<bool> {
                use $crate::rt::__private::anyhow::Context as _;
                let mut changed = false;
                $(changed |= self.$field.update_changed(id, v).context(stringify!($field))?.is_some();)*
                Ok(changed)
            }
        }
    };
}

pub use crate::props;

/// What `props!` expands to names, so a caller needs none of it.
#[doc(hidden)]
pub mod __private {
    pub use crate::expr::ExprId;
    pub use anyhow;
    pub use futures::future::try_join_all;
    pub use netidx_value::Value;
}

pub struct TRef<T: FromValue> {
    pub r: Ref,
    pub t: Option<T>,
}

impl<T: FromValue> TRef<T> {
    /// Create a new typed reference from `r`
    ///
    /// If conversion of `r` fails, return an error.
    pub fn new(r: Ref) -> Result<Self> {
        let t = r.last.clone().map(|v| v.cast_to()).transpose()?;
        Ok(TRef { r, t })
    }

    /// Process an update
    ///
    /// If the expr id refers to this tref, then convert the value into a `T`
    /// update `t` and return a mutable reference to the new `T`, otherwise
    /// return None. Return an Error if the conversion failed.
    pub fn update(&mut self, id: ExprId, v: &Value) -> Result<Option<&mut T>> {
        if self.r.id == id {
            self.t = Some(v.clone().cast_to()?);
            self.r.last = Some(v.clone());
            Ok(self.t.as_mut())
        } else {
            Ok(None)
        }
    }

    /// As [`TRef::update`], except that a value equal to the last one taken
    /// is no update: a reference delivers whenever its cell is written, so
    /// `&app.size` delivers an unchanged size at every write of `app`.
    pub fn update_changed(&mut self, id: ExprId, v: &Value) -> Result<Option<&mut T>> {
        if self.r.id == id && self.r.last.as_ref() == Some(v) {
            Ok(None)
        } else {
            self.update(id, v)
        }
    }
}

impl<T: Into<Value> + FromValue + Clone> TRef<T> {
    /// set the value of the tref `r <-`
    ///
    /// This will cause all nodes dependent on this id to update. This is the
    /// same thing as the `<-` operator in Graphix. This does the same thing as
    /// `GXHandle::set`
    pub fn set(&mut self, t: T) -> Result<()> {
        self.r.set(t)
    }

    /// Set the value the reference names, as `*r <- t` does.
    pub fn set_deref(&mut self, t: T) -> Result<()> {
        self.t = Some(t.clone());
        self.r.set_deref(t)
    }
}

atomic_id!(CallableId);

/// Whether `args` fit the signature `typ`: its arity, and each argument
/// a value of its type.
fn check_args(typ: &FnType, env: &Env, args: &ValArray) -> Result<()> {
    if typ.args.len() != args.len() {
        bail!("expected {} args", typ.args.len())
    }
    for (i, (a, v)) in typ.args.iter().zip(args.iter()).enumerate() {
        if !admit::admits_type(env, &a.typ, v, None) {
            bail!("type mismatch arg {i} expected {}", a.typ)
        }
    }
    Ok(())
}

pub struct Callable {
    rt: GXHandle,
    id: CallableId,
    lambda: LambdaId,
    env: Env,
    pub typ: FnType,
    pub expr: ExprId,
    /// The id a `call_answered` call's answer arrives under.
    pub answer: ExprId,
}

impl Drop for Callable {
    fn drop(&mut self) {
        let _ = self.rt.0.tx.send(ToGX::DeleteCallable { id: self.id });
    }
}

impl Callable {
    /// Get the id of this callable
    pub fn id(&self) -> CallableId {
        self.id
    }

    /// Whether this call site was compiled for the lambda `v`
    pub fn is_for(&self, v: &Value) -> bool {
        v.downcast_ref::<LambdaDef>().is_some_and(|l| l.id == self.lambda)
    }

    /// Call the lambda with args
    ///
    /// Argument types and arity will be checked and an error will be returned
    /// if they are wrong. If you call the function more than once before it
    /// returns there is no guarantee that the returns will arrive in the order
    /// of the calls. There is no guarantee that a function must return.
    pub async fn call(&self, args: ValArray) -> Result<()> {
        check_args(&self.typ, &self.env, &args)?;
        self.send(args, false)
    }

    /// Call the lambda and have it answer: an update under `self.answer`
    /// carries what the call site produced in the cycle that writes
    /// `args`, null when it produced nothing. It arrives at the end of that
    /// cycle, or, when that cycle queued writes (a handler's `<-`), at the
    /// end of the next, so their updates come first. A later output of
    /// the call site answers nothing.
    pub fn call_answered(&self, args: ValArray) -> Result<()> {
        check_args(&self.typ, &self.env, &args)?;
        self.send(args, true)
    }

    fn send(&self, args: ValArray, answered: bool) -> Result<()> {
        self.rt
            .0
            .tx
            .send(ToGX::Call { id: self.id, args, answered })
            .map_err(|_| self.rt.stopped("runtime is dead"))
    }

    /// Call the lambda with args, unchecked here: the runtime refuses,
    /// and logs, a call whose arguments do not fit.
    pub fn call_unchecked(&self, args: ValArray) -> Result<()> {
        self.send(args, false)
    }

    /// Return Some(v) if this update is the return value of the callable
    pub fn update<'a>(&self, id: ExprId, v: &'a Value) -> Option<&'a Value> {
        if self.expr == id { Some(v) } else { None }
    }
}

/// What a settle waiter waits out besides new input.
#[derive(Debug, Clone, Copy)]
enum Settle {
    /// Every reply: no spawned or custom task in flight.
    Replies,
    /// Everything outstanding: replies, armed timers and live watches.
    Sources,
}

#[derive(Clone, Debug)]
struct ProgramCompileErr {
    debug: String,
    build_only: bool,
}

impl ProgramCompileErr {
    fn from_error(err: &anyhow::Error) -> Self {
        Self {
            debug: format!("{err:?}"),
            build_only: crate::analysis::is_build_only_refusal(err),
        }
    }

    fn into_anyhow(self) -> anyhow::Error {
        if self.build_only {
            crate::analysis::BuildOnlyRefusal::err(self.debug)
        } else {
            anyhow!("{}", self.debug)
        }
    }
}

enum ToGX {
    GetEnv {
        res: oneshot::Sender<Env>,
    },
    Debug(gx::debug::Op),
    /// Run a closure with the runtime's ExecState; the bridge for
    /// handle-side consumers that need `ctx.libstate`.
    WithCtx {
        f: Box<dyn FnOnce(&mut ExecState) + Send>,
    },
    /// Run a synchronous compilation batch on the runtime's thread.
    WithBatch {
        rt: GXHandle,
        f: Box<dyn FnOnce(&mut GXBatch<'_>) + Send>,
    },
    Delete {
        id: ExprId,
    },
    Load {
        path: Load,
        /// Extra resolvers appended after the runtime's configured resolvers
        /// for this load only.
        resolvers: Option<Vec<ResolverRef>>,
        rt: GXHandle,
        res: oneshot::Sender<Result<CompRes>>,
    },
    Check {
        path: Load,
        /// Override the runtime's resolver chain for this check only.
        resolvers: Option<Vec<ResolverRef>>,
        /// Compile the source under this module scope rather than at the
        /// root; pre-existing registrations under that scope are scrubbed
        /// from the working env first.
        initial_scope: Option<ArcStr>,
        /// Record every checked node's type (`Ide::expr_types`).
        expr_types: bool,
        res: oneshot::Sender<std::result::Result<CheckResult, CheckFailure>>,
    },
    Compile {
        text: ArcStr,
        rt: GXHandle,
        res: oneshot::Sender<Result<CompRes>>,
    },
    CompileCallable {
        id: Value,
        rt: GXHandle,
        res: oneshot::Sender<Result<Callable>>,
    },
    CompileRef {
        id: BindId,
        rt: GXHandle,
        res: oneshot::Sender<Result<Ref>>,
    },
    CompileRefs {
        ids: GPooled<Vec<BindId>>,
        rt: GXHandle,
        res: oneshot::Sender<GPooled<Vec<Ref>>>,
    },
    Set {
        id: BindId,
        v: Value,
    },
    SetDeref {
        cell: BindId,
        v: Value,
    },
    /// Set several variables atomically, all delivered in the same cycle.
    /// See [`GXHandle::set_many`].
    SetMany {
        sets: GPooled<Vec<(BindId, Value)>>,
    },
    Call {
        id: CallableId,
        args: ValArray,
        answered: bool,
    },
    DeleteCallable {
        id: CallableId,
    },
    /// Check the compiled root node for `id` against a `NodeShape` spec.
    /// `None` if no node is registered for `id`.
    MatchShape {
        id: ExprId,
        spec: crate::node_shape::NodeShape,
        res: oneshot::Sender<Option<Result<()>>>,
    },
    /// Render the compiled root node for `id` as an indented text tree.
    /// `None` if no node is registered for `id`.
    DescribeShape {
        id: ExprId,
        res: oneshot::Sender<Option<String>>,
    },
    /// Hand out the program compiled at construction, once. See
    /// [`GXHandle::program`].
    Program {
        res:
            oneshot::Sender<(Option<Result<ProgramRoot, ProgramCompileErr>>, Env, usize)>,
    },
    /// Snapshot the compiler-env and runtime-ref registry sizes.
    EnvStats {
        res: oneshot::Sender<EnvStats>,
    },
    /// Snapshot the fusion outcome counters. See
    /// [`crate::FusionStats`].
    FusionStats {
        res: oneshot::Sender<FusionStats>,
    },
    /// Answer when the runtime next goes idle. See [`GXHandle::wait_idle`].
    WaitIdle {
        res: oneshot::Sender<()>,
    },
    /// Send [`GXEvent::Idle`] when the runtime next goes idle. See
    /// [`GXHandle::notify_idle`].
    NotifyIdle,
    /// Answer when the runtime is idle with nothing `until` names
    /// outstanding. See [`GXHandle::wait_settled`].
    WaitSettled {
        until: Settle,
        res: oneshot::Sender<()>,
    },
    /// Start (or restart) runtime-side tracing. See
    /// [`GXHandle::trace_start`].
    TraceStart {
        max_events: usize,
        max_cycles: u64,
    },
    /// Stop runtime-side tracing and discard any recorded events.
    TraceStop,
    /// Wait for the runtime to go idle (or a trace cap to trip), then
    /// take the recorded segment. `None` = no trace is active. See
    /// [`GXHandle::trace_wait_idle`].
    TraceWaitIdle {
        res: oneshot::Sender<Option<TraceSegment>>,
    },
}

#[derive(Debug, Clone)]
pub enum GXEvent {
    Updated(ExprId, Value),
    Env(Box<Env>),
    /// The runtime went idle after a [`GXHandle::notify_idle`]: every
    /// update of the cycles before it came before it.
    Idle,
}

/// One entry in a runtime-side trace (see [`GXHandle::trace_start`]).
/// `cycle` numbers are not deterministic across runs; compare them
/// relative to an anchor (the `Compiled` marker, or an input ref's own
/// `Updated`), never absolutely.
#[derive(Debug, Clone)]
pub enum TraceEvent {
    /// A `compile`/`load` completed for the expression `id`; `cycle` is
    /// the program's init cycle, so an `Updated` produced during init has
    /// the same cycle number. Recorded when the nodes are registered.
    Compiled { cycle: u64, id: ExprId },
    /// The node registered for `id` emitted `value` during `cycle`.
    Updated { cycle: u64, id: ExprId, value: Value },
}

/// The events recorded since tracing started (or since the previous
/// segment was taken), returned by [`GXHandle::trace_wait_idle`].
#[derive(Debug)]
pub struct TraceSegment {
    pub events: GPooled<Vec<TraceEvent>>,
    /// The last runtime cycle the segment covers; relative use only.
    pub end_cycle: u64,
    /// The trace hit its worked-cycle budget and is permanently quiet.
    pub capped_cycles: bool,
    /// The trace hit its total event budget. Permanently quiet, as above.
    pub capped_events: bool,
}

/// A snapshot of the compiler-env binding registry and the runtime
/// ref-var registry sizes, for tests that grow and shrink a reactive
/// structure and assert the counts return to baseline. See
/// [`GXHandle::env_stats`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EnvStats {
    /// number of bindings registered in the compiler env (`env.by_id`)
    pub by_id_len: usize,
    /// number of distinct BindIds with at least one live runtime ref
    pub ref_var_keys: usize,
    /// total runtime ref edges (sum of all ref counts across `by_ref`)
    pub ref_var_total: usize,
    /// number of variables with a delivery in the runtime store
    pub store_len: usize,
    /// number of bindings that are another's variable, and of those with
    /// a reader registered through them
    pub aliases_len: usize,
    /// number of lambda definitions the context holds (`lambda_defs`)
    pub lambda_defs_len: usize,
    /// number of lowerings the live definitions keep
    pub lowerings_len: usize,
    /// number of live top-level root nodes in the runtime
    pub nodes_len: usize,
    /// number of live background tasks, timers, and watch streams in the runtime
    pub outstanding: usize,
    /// the registration was restored from an image (a bad image compiles
    /// cold instead)
    pub restored: bool,
}

struct GXHandleInner {
    tx: tmpsc::UnboundedSender<ToGX>,
    /// The task that ends when the runtime has; `None` once a waiter has
    /// taken it. See [`GXHandle::ended`].
    task: Mutex<Option<JoinHandle<()>>>,
    /// Shared (cloned from `ctx.control`) interrupt/abort control. See
    /// [`GXHandle::interrupt`] / [`GXHandle::abort`].
    control: triomphe::Arc<Control>,
    /// Wakes the run loop to see an abort.
    aborted: triomphe::Arc<Notify>,
    /// Dropped with the last handle: the run loop is dropped at its next
    /// await.
    _gone: oneshot::Sender<()>,
}

impl Drop for GXHandleInner {
    fn drop(&mut self) {
        // a pass still running stops at the flag, not at an await
        self.control.abort();
    }
}

/// The thread a runtime runs on under a multi-thread tokio runtime,
/// driven through `Handle::block_on`: every pass runs there, and a wedged
/// one holds no tokio worker. A task of the tokio runtime keeps it, and
/// that task's drop at the tokio runtime's shutdown, which comes before
/// the timer driver stops, ends the run loop and waits for the thread,
/// so the loop never polls a timer whose driver has stopped.
struct RuntimeThread {
    control: triomphe::Arc<Control>,
    /// Dropped to drop the run loop at its next await.
    stop: Option<oneshot::Sender<()>>,
    thread: Option<std::thread::JoinHandle<()>>,
}

impl RuntimeThread {
    /// Run `run` on a thread of its own; the task returned ends with it.
    fn spawn(
        run: impl Future<Output = ()> + Send + 'static,
        control: triomphe::Arc<Control>,
    ) -> Result<JoinHandle<()>> {
        let handle = tokio::runtime::Handle::current();
        let (stop, stopped) = oneshot::channel::<()>();
        let (finished, done) = oneshot::channel::<()>();
        let thread = std::thread::Builder::new()
            .name("graphix-runtime".into())
            .stack_size(WORKER_STACK)
            .spawn(move || {
                // a pass's panic ends the loop here, and the loop is
                // dropped once the unwind is over, as a tokio task's is
                let _ = handle.block_on(
                    AssertUnwindSafe(async move {
                        select! {
                            biased;
                            _ = stopped => (),
                            () = run => (),
                        }
                    })
                    .catch_unwind(),
                );
                drop(finished)
            })
            .context("starting the runtime's thread")?;
        let mut keep = RuntimeThread { control, stop: Some(stop), thread: Some(thread) };
        Ok(task::spawn(async move {
            let _ = done.await;
            keep.join()
        }))
    }

    fn join(&mut self) {
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

impl Drop for RuntimeThread {
    fn drop(&mut self) {
        if self.thread.is_some() {
            self.control.abort();
            self.stop.take();
            self.join()
        }
    }
}

/// Synchronous batch handle passed to [`GXHandle::with_batch`], running on the
/// runtime's thread so an embedder can compile an entire tree of refs and
/// callables in a single round trip.
pub struct GXBatch<'a> {
    gx: &'a mut GX,
    rt: GXHandle,
    compiled_refs: bool,
}

impl<'a> GXBatch<'a> {
    fn new(gx: &'a mut GX, rt: GXHandle) -> Self {
        gx.sync_var_aliases();
        Self { gx, rt, compiled_refs: false }
    }

    /// Handle to the runtime for storing in compiled embedder objects or
    /// sending writes.
    pub fn handle(&self) -> &GXHandle {
        &self.rt
    }

    /// Direct mutable access to the runtime's [`ExecState`] (e.g. `libstate`).
    pub fn ctx(&mut self) -> &mut ExecState {
        self.gx.exec_state_mut()
    }

    /// Compile a ref to `id` synchronously without a channel round trip.
    pub fn compile_ref(&mut self, id: impl Into<BindId>) -> Result<Ref> {
        self.compiled_refs = true;
        Ok(self.gx.compile_ref_direct(self.rt.clone(), id.into()))
    }

    /// Compile a ref to the bind id held by struct field `name` of `v`.
    pub fn compile_field(&mut self, v: &Value, name: &str) -> Result<Ref> {
        self.compile_ref(field_id(v, name)?).with_context(|| format!("field {name}"))
    }

    /// Compile a ref to `name` in `scope`.
    pub fn compile_ref_by_name(
        &mut self,
        env: &Env,
        scope: &Scope,
        name: &ModPath,
    ) -> Result<Ref> {
        let id = env
            .lookup_bind(&scope.lexical, name)?
            .ok_or_else(|| anyhow!("no such value {name} in scope {}", scope.lexical))?
            .1
            .id;
        self.compile_ref(id)
    }

    /// Compile (or revive if parked) a callable for the lambda value `id`.
    pub fn compile_callable(&mut self, id: Value) -> Result<Callable> {
        self.gx.compile_callable(id, self.rt.clone())
    }

    /// Synchronous counterpart to [`GXHandle::update_callable`].
    pub fn update_callable(
        &mut self,
        current: &mut Option<Callable>,
        v: &Value,
    ) -> Result<Option<Callable>> {
        match v {
            Value::Null => Ok(current.take()),
            v if current.as_ref().is_some_and(|c| c.is_for(v)) => Ok(None),
            v => Ok(current.replace(self.compile_callable(v.clone())?)),
        }
    }

    /// Count the batch in [`crate::Control::rebuilds`]. Runs before the reply
    /// is sent, so whoever has the reply reads the new count.
    fn finish(&mut self) {
        if self.compiled_refs {
            self.gx.mark_rebuilt();
        }
    }
}

/// A handle to a running GX instance.
///
/// Dropping the last handle shuts the runtime down.
pub struct GXHandle(Arc<GXHandleInner>);

impl fmt::Debug for GXHandle {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "GXHandle")
    }
}

impl Clone for GXHandle {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl GXHandle {
    /// Run `f` with the runtime's `ExecState` on the runtime's thread and
    /// return its result; the accessor for handle-side consumers of
    /// `ctx.libstate`.
    pub async fn with_ctx<T, F>(&self, f: F) -> Result<T>
    where
        T: Send + 'static,
        F: FnOnce(&mut ExecState) -> T + Send + 'static,
    {
        let (tx, rx) = oneshot::channel();
        self.0
            .tx
            .send(ToGX::WithCtx {
                f: Box::new(move |ctx| {
                    let _ = tx.send(f(ctx));
                }),
            })
            .map_err(|_| self.stopped("runtime is shut down"))?;
        rx.await.map_err(|_| self.stopped("runtime did not respond"))
    }

    /// Run `f` synchronously on the runtime's thread with a [`GXBatch`],
    /// collapsing arbitrarily deep trees of ref/callable compilations and
    /// `ExecState` access into a single round trip. Do not block on async
    /// [`GXHandle`] methods from inside `f`.
    pub async fn with_batch<T, F>(&self, f: F) -> Result<T>
    where
        T: Send + 'static,
        F: FnOnce(&mut GXBatch<'_>) -> T + Send + 'static,
    {
        let (tx, rx) = oneshot::channel();
        self.0
            .tx
            .send(ToGX::WithBatch {
                rt: self.clone(),
                f: Box::new(move |batch| {
                    let r = f(batch);
                    batch.finish();
                    let _ = tx.send(r);
                }),
            })
            .map_err(|_| self.stopped("runtime is shut down"))?;
        rx.await.map_err(|_| self.stopped("runtime did not respond"))
    }

    /// Stop the runtime for good, busy or idle: in-flight loops abort
    /// and the runtime ends, as when a budget stops it. Every call on its
    /// handles fails after it ([`Self::stopped`]); an embedder that wants
    /// to go on starts a new runtime. This is the only containment for a
    /// program that spins forever inside one cycle, which the language
    /// permits. Nothing arms it but a human or an embedder: the shell
    /// arms it on Ctrl-\ (and a script's Ctrl-C), and an embedder that
    /// wants a watchdog builds one:
    ///
    /// ```ignore
    /// let gx = handle.clone();
    /// tokio::spawn(async move {
    ///     loop {
    ///         tokio::time::sleep(Duration::from_secs(5)).await;
    ///         // a round trip the runtime cannot answer within the budget
    ///         let budget = Duration::from_secs(5);
    ///         if tokio::time::timeout(budget, gx.get_env()).await.is_err() {
    ///             log::error!("graphix program exceeded its budget; stopping it");
    ///             gx.interrupt();
    ///             break;
    ///         }
    ///     }
    /// });
    /// ```
    ///
    /// Set a watchdog's budget well above the longest legitimate cycle.
    pub fn interrupt(&self) {
        self.0.control.interrupt();
        self.0.aborted.notify_one()
    }

    /// The runtime's stop, budget and parallel control.
    pub fn control(&self) -> &Control {
        &self.0.control
    }

    /// True if a budget, the stack's (`crate::set_stack_budget`)
    /// or the activations' (`Control::set_activation_budget`), stopped this
    /// runtime; `Control::stopped_by` says which.
    pub fn budget_aborted(&self) -> bool {
        self.0.control.budget_aborted()
    }

    /// Shut the runtime down, breaking any wedged loop first. Borrows
    /// `&self`, so it can be called while commands are in flight; pending
    /// commands resolve to errors. Dropping the last handle also does this.
    pub fn abort(&self) {
        self.0.control.abort();
        self.0.aborted.notify_one()
    }

    /// Wait for the runtime to end, which the caller must have asked for
    /// with [`GXHandle::abort`] or by dropping the last handle. The session
    /// gives up what it holds as the runtime ends, so work a last drop
    /// starts belongs to the caller's tokio runtime and it must still be up
    /// to run it. The wait is unbounded: a runtime that cannot end holds it
    /// forever. One waiter at a time; a call while another waits returns at
    /// once.
    pub async fn ended(&self) {
        if let Some(task) = self.0.task.lock().take() {
            let _ = task.await;
        }
    }

    /// Stop the runtime, drop this handle, and wait for its thread to finish.
    pub async fn shutdown(self) {
        self.abort();
        let task = self.0.task.lock().take();
        drop(self);
        if let Some(task) = task {
            let _ = task.await;
        }
    }

    // CR claude for claude: [bug/medium] A caller waiting here is not freed when the
    // runtime is interrupted or aborted during a compile. `exec` awaits only the reply,
    // and the check never polls the control's flag, so the reply comes only when the
    // check ends by itself. `interrupt`'s doc says it stops the runtime busy or idle,
    // and the book says Ctrl-\ stops the runtime whether something is running or not.
    // In a debug build the reset takes 0.03 s when a cycle spins, 6 s when the REPL is
    // checking an unannotated 10-field state machine, and 31 s with 11 fields. The root
    // fix is for the check to poll the control and end with an error when it is
    // stopped. Racing the reply with the stop here frees an embedder's caller at once,
    // but not the REPL: `Session::finish` in graphix-shell/src/lib.rs then waits up to
    // `TEARDOWN_BOUND` (5 s) for the old runtime's thread, which is still checking.
    // Such a race also needs a signal of its own: `aborted` wakes one waiter, and that
    // is the run loop. probe:
    // design/review-2026-12-26/repro/x-repl-interrupt-waits-for-check.py (x-repl-02)
    async fn exec<R, F: FnOnce(oneshot::Sender<R>) -> ToGX>(&self, f: F) -> Result<R> {
        let (tx, rx) = oneshot::channel();
        self.0.tx.send(f(tx)).map_err(|_| self.stopped("runtime is dead"))?;
        Ok(rx.await.map_err(|_| self.stopped("runtime did not respond"))?)
    }

    /// Why the runtime stopped, when a budget or an interrupt stopped it,
    /// else `what`.
    pub fn stopped(&self, what: &'static str) -> anyhow::Error {
        match self.0.control.stopped_by() {
            Some(StopCause::Stack) => anyhow!(
                "call stack depth exceeded the runtime's budget \
                 (GRAPHIX_STACK_BUDGET) and it stopped"
            ),
            Some(StopCause::Activations) => anyhow!(
                "live calls and collection slots exceeded the runtime's budget \
                 (GRAPHIX_ACTIVATION_BUDGET) and it stopped"
            ),
            Some(StopCause::Interrupt) => {
                anyhow!("the runtime was interrupted and stopped")
            }
            None => anyhow!(what),
        }
    }

    /// Get a copy of the current graphix environment
    pub async fn get_env(&self) -> Result<Env> {
        self.exec(|res| ToGX::GetEnv { res }).await
    }

    /// Check that a graphix module compiles and type-checks without
    /// altering the runtime's live environment. A `netidx:` path loads
    /// from netidx; otherwise from the filesystem (or the text itself for
    /// `Source::Program`).
    ///
    /// Compile and parse failures carry structured context on the
    /// `anyhow::Error`: `downcast_ref` to
    /// [`crate::expr::ErrorContext`] (compile-time failures,
    /// carrying the failing `Expr`) or
    /// [`crate::expr::ParserContext`] (`Origin` +
    /// `SourcePosition`) rather than scraping messages.
    ///
    /// The `CheckResult` IDE side-channels are populated only when
    /// the runtime is built with `lsp_mode`. To check unsaved editor buffers, layer a
    /// buffer-override resolver into the resolver chain.
    pub async fn check(
        &self,
        path: Load,
        initial_scope: Option<ArcStr>,
    ) -> Result<CheckResult> {
        self.exec(|tx| ToGX::Check {
            path,
            resolvers: None,
            initial_scope,
            expr_types: false,
            res: tx,
        })
        .await?
        .map_err(|f| f.error)
    }

    /// Like `check` but overrides the runtime's resolver chain for this
    /// call only. `initial_scope`, when set, compiles the source as the
    /// body of `mod <scope> { ... }`.
    pub async fn check_with_resolvers(
        &self,
        path: Load,
        resolvers: Vec<ResolverRef>,
        initial_scope: Option<ArcStr>,
    ) -> Result<CheckResult> {
        self.check_with_resolvers_partial(path, resolvers, initial_scope)
            .await
            .map_err(|f| f.error)
    }

    /// Like `check_with_resolvers`, retaining any partial `CheckResult`
    /// accumulated up to the first error under `lsp_mode`.
    pub async fn check_with_resolvers_partial(
        &self,
        path: Load,
        resolvers: Vec<ResolverRef>,
        initial_scope: Option<ArcStr>,
    ) -> std::result::Result<CheckResult, CheckFailure> {
        self.exec(|tx| ToGX::Check {
            path,
            resolvers: Some(resolvers),
            initial_scope,
            expr_types: false,
            res: tx,
        })
        .await
        .map_err(CheckFailure::from)?
    }

    /// Like `check_with_resolvers`, and the result's `ide.expr_types`
    /// holds every checked node's type outside lambda bodies. A fused
    /// region is opaque to it, so check on a runtime with fusion off.
    pub async fn check_with_types(
        &self,
        path: Load,
        resolvers: Vec<ResolverRef>,
        initial_scope: Option<ArcStr>,
    ) -> Result<CheckResult> {
        self.exec(|tx| ToGX::Check {
            path,
            resolvers: Some(resolvers),
            initial_scope,
            expr_types: true,
            res: tx,
        })
        .await?
        .map_err(|f| f.error)
    }

    /// Compile and execute a graphix expression
    ///
    /// If it generates results, they will be sent to all the channels that are
    /// subscribed. When the `CompExp` objects contained in the `CompRes` are
    /// dropped their corresponding expressions will be deleted. Therefore, you
    /// can stop execution of the whole expression by dropping the returned
    /// `CompRes`.
    pub async fn compile(&self, text: ArcStr) -> Result<CompRes> {
        Ok(self.exec(|tx| ToGX::Compile { text, res: tx, rt: self.clone() }).await??)
    }

    /// Load and execute a file or netidx value
    ///
    /// When the `CompExp` objects contained in the `CompRes` are
    /// dropped their corresponding expressions will be
    /// deleted. Therefore, you can stop execution of the whole file
    /// by dropping the returned `CompRes`.
    pub async fn load(&self, path: Load) -> Result<CompRes> {
        Ok(self
            .exec(|tx| ToGX::Load { path, resolvers: None, res: tx, rt: self.clone() })
            .await??)
    }

    /// Like [`Self::load`], appending `resolvers` after the runtime's
    /// configured resolvers for this load only.
    pub async fn load_with_resolvers(
        &self,
        path: Load,
        resolvers: Vec<ResolverRef>,
    ) -> Result<CompRes> {
        Ok(self
            .exec(|tx| ToGX::Load {
                path,
                resolvers: Some(resolvers),
                res: tx,
                rt: self.clone(),
            })
            .await??)
    }

    /// Check the root node registered for `id` against a
    /// [`NodeShape`](crate::node_shape::NodeShape) spec, on the
    /// live post-fusion graph. Errors with the mismatch reason or
    /// "no node registered".
    pub async fn match_shape(
        &self,
        id: ExprId,
        spec: crate::node_shape::NodeShape,
    ) -> Result<()> {
        match self.exec(|res| ToGX::MatchShape { id, spec, res }).await? {
            None => bail!("no node registered for {id:?}"),
            Some(Ok(())) => Ok(()),
            Some(Err(e)) => Err(e.context("graph shape mismatch")),
        }
    }

    /// Render the compiled graph for `id` as an indented text tree.
    /// Errors if no node is registered for `id`.
    pub async fn describe_shape(&self, id: ExprId) -> Result<String> {
        self.exec(|res| ToGX::DescribeShape { id, res })
            .await?
            .ok_or_else(|| anyhow!("no node registered for {id:?}"))
    }

    /// Snapshot the compiler-env binding registry and the runtime ref-var
    /// registry sizes. See [`EnvStats`].
    pub async fn env_stats(&self) -> Result<EnvStats> {
        self.exec(|res| ToGX::EnvStats { res }).await
    }

    /// The program the runtime compiled or restored at construction
    /// (`GXConfig::program`), as `load` would have returned it; its
    /// compile error when it failed, `None` when none was configured.
    pub async fn program(&self) -> Result<Option<CompRes>> {
        let (root, env, fused) = self.exec(|res| ToGX::Program { res }).await?;
        match root {
            None => Ok(None),
            Some(Err(e)) => Err(e.into_anyhow()),
            Some(Ok(r)) => Ok(Some(CompRes {
                exprs: smallvec![CompExp {
                    id: r.id,
                    typ: r.typ,
                    output: r.output,
                    rt: self.clone()
                }],
                env,
                fused,
            })),
        }
    }

    /// Snapshot the fusion outcome counters accumulated by every
    /// `compile()` this runtime has dispatched, and every run-time bind
    /// its cycles fused since ([`CompRes::fused`] is a compile's own). See
    /// [`crate::FusionStats`].
    pub async fn fusion_stats(&self) -> Result<FusionStats> {
        self.exec(|res| ToGX::FusionStats { res }).await
    }

    /// Wait until the runtime has no cycle ready, confirmed on a second
    /// pass. Every update of the cycles before it, and the
    /// [`GXEvent::Idle`] a pending [`GXHandle::notify_idle`] sends at the
    /// same verdict, is already in the event stream. A pending timer, IO or spawned task reads as idle: what it
    /// brings later is not waited for.
    pub async fn wait_idle(&self) -> Result<()> {
        self.exec(|res| ToGX::WaitIdle { res }).await
    }

    /// Send [`GXEvent::Idle`] in the event stream when the runtime next goes
    /// idle, as [`Self::wait_idle`] decides it: unlike that answer, it comes
    /// after every update before it. Requests made before it is sent are
    /// one.
    pub fn notify_idle(&self) -> Result<()> {
        self.0.tx.send(ToGX::NotifyIdle).map_err(|_| self.stopped("runtime is dead"))
    }

    /// Wait until the runtime is idle, as [`Self::wait_idle`], with
    /// nothing outstanding: no spawned or custom task, armed timer or
    /// live watch, so nothing but new input can start another cycle.
    /// Every update is already in the event stream. A program with a
    /// standing source (a subscription, a server) never settles.
    pub async fn wait_settled(&self) -> Result<()> {
        self.exec(|res| ToGX::WaitSettled { until: Settle::Sources, res }).await
    }

    /// Wait until the runtime is idle, as [`Self::wait_idle`], with no
    /// spawned or custom task in flight: every async call made so far
    /// has replied. Timers and watches may still start cycles.
    pub async fn wait_replies(&self) -> Result<()> {
        self.exec(|res| ToGX::WaitSettled { until: Settle::Replies, res }).await
    }

    /// Start (or restart) runtime-side tracing: every value a registered
    /// node emits is recorded as a [`TraceEvent::Updated`] and every
    /// `compile`/`load` records a [`TraceEvent::Compiled`] anchor.
    /// Segments are taken with [`trace_wait_idle`](Self::trace_wait_idle).
    /// Restarting discards recorded events and cancels a pending waiter.
    ///
    /// `max_events` bounds the events recorded per segment, compile anchors
    /// included; `max_cycles` bounds the worked cycles per segment, so a
    /// wait resolves even for a
    /// program that never quiesces. Once either budget is exhausted the
    /// trace is permanently quiet (the segment reports `capped_*`).
    pub fn trace_start(&self, max_events: usize, max_cycles: u64) -> Result<()> {
        self.0
            .tx
            .send(ToGX::TraceStart { max_events, max_cycles })
            .map_err(|_| self.stopped("runtime is dead"))
    }

    /// Stop runtime-side tracing and discard any recorded events.
    pub fn trace_stop(&self) -> Result<()> {
        self.0.tx.send(ToGX::TraceStop).map_err(|_| self.stopped("runtime is dead"))
    }

    /// Wait until the runtime goes idle or a trace cap trips, then take
    /// everything recorded since the previous segment. There is no
    /// already-emitted race. A second concurrent call supersedes the
    /// first (which resolves as an error). Errors if no trace is active.
    pub async fn trace_wait_idle(&self) -> Result<TraceSegment> {
        match self.exec(|res| ToGX::TraceWaitIdle { res }).await? {
            Some(seg) => Ok(seg),
            None => bail!("no trace is active (call trace_start first)"),
        }
    }

    /// Compile a callable interface to a lambda id
    ///
    /// This is how you call a lambda directly from rust. When the returned
    /// `Callable` is dropped the associated callsite will be delete.
    pub async fn compile_callable(&self, id: Value) -> Result<Callable> {
        Ok(self
            .exec(|tx| ToGX::CompileCallable { id, rt: self.clone(), res: tx })
            .await??)
    }

    /// Point `current` at the lambda `v`, or at nothing for null, keeping
    /// the call site it already has when `v` is the lambda it was compiled
    /// for; returns the callable it replaced. A reference to a struct field
    /// fires with every update of the struct, so a handler read out of a
    /// widget record arrives again and again unchanged.
    pub async fn update_callable(
        &self,
        current: &mut Option<Callable>,
        v: &Value,
    ) -> Result<Option<Callable>> {
        match v {
            Value::Null => Ok(current.take()),
            v if current.as_ref().is_some_and(|c| c.is_for(v)) => Ok(None),
            v => Ok(current.replace(self.compile_callable(v.clone()).await?)),
        }
    }

    /// Compile a ref to a bind id
    ///
    /// This will NOT return an error if the id isn't in the environment.
    pub async fn compile_ref(&self, id: impl Into<BindId>) -> Result<Ref> {
        Ok(self
            .exec(|tx| ToGX::CompileRef { id: id.into(), res: tx, rt: self.clone() })
            .await??)
    }

    /// Compile a ref to the bind id a widget value's struct holds in its
    /// field `name`.
    pub async fn compile_field(&self, v: &Value, name: &str) -> Result<Ref> {
        self.compile_ref(field_id(v, name)?)
            .await
            .with_context(|| format!("field {name}"))
    }

    /// Compile refs to all bind ids in `ids` in a single runtime round trip.
    pub async fn compile_refs(
        &self,
        ids: impl IntoIterator<Item = BindId>,
    ) -> Result<GPooled<Vec<Ref>>> {
        let mut batch = gx::REF_IDS.take();
        batch.extend(ids);
        self.exec(|res| ToGX::CompileRefs { ids: batch, rt: self.clone(), res }).await
    }

    /// Compile refs to the named struct fields of `v` in a single runtime round trip.
    pub async fn compile_fields(
        &self,
        v: &Value,
        names: &[&str],
    ) -> Result<GPooled<Vec<Ref>>> {
        let fields = struct_fields(v)?;
        let mut ids = gx::REF_IDS.take();
        ids.reserve(names.len());
        for &name in names {
            ids.push(field_id_in(fields, name)?);
        }
        self.exec(|res| ToGX::CompileRefs { ids, rt: self.clone(), res }).await
    }

    /// Compile a ref to a name
    ///
    /// Return an error if the name does not exist in the environment
    pub async fn compile_ref_by_name(
        &self,
        env: &Env,
        scope: &Scope,
        name: &ModPath,
    ) -> Result<Ref> {
        let id = env
            .lookup_bind(&scope.lexical, name)?
            .ok_or_else(|| anyhow!("no such value {name} in scope {}", scope.lexical))?
            .1
            .id;
        self.compile_ref(id).await
    }

    /// Set the variable idenfified by `id` to `v`
    ///
    /// triggering updates of all dependent node trees. This does the same thing
    /// as`Ref::set` and `TRef::set`
    pub fn set<T: Into<Value>>(&self, id: BindId, v: T) -> Result<()> {
        let v = v.into();
        self.0.tx.send(ToGX::Set { id, v }).map_err(|_| self.stopped("runtime is dead"))
    }

    /// Write `v` through the reference `cell` (`*r <- v`): a place patches
    /// its root, a chained reference sets its binding, a chainless one sets
    /// the cell.
    pub fn set_deref<T: Into<Value>>(&self, cell: BindId, v: T) -> Result<()> {
        let v = v.into();
        self.0
            .tx
            .send(ToGX::SetDeref { cell, v })
            .map_err(|_| self.stopped("runtime is dead"))
    }

    /// Set several variables atomically: every update is delivered to
    /// the graph in the same cycle. Separate [`set`](Self::set) calls
    /// give no such guarantee.
    pub fn set_many(
        &self,
        sets: impl IntoIterator<Item = (BindId, Value)>,
    ) -> Result<()> {
        let mut batch = gx::SETS.take();
        batch.extend(sets);
        self.0
            .tx
            .send(ToGX::SetMany { sets: batch })
            .map_err(|_| self.stopped("runtime is dead"))
    }

    /// Call a callable by id with the given arguments
    ///
    /// This is a fire-and-forget call that does not wait for the result.
    /// The runtime checks the arity and the argument types, logging a call
    /// it refuses.
    pub fn call(&self, id: CallableId, args: ValArray) -> Result<()> {
        self.0
            .tx
            .send(ToGX::Call { id, args, answered: false })
            .map_err(|_| self.stopped("runtime is dead"))
    }
}

/// The module search after a program's own directory: the entries of
/// `GRAPHIX_MODPATH`, then the user's data directory, every directory
/// read through `overrides`.
pub fn search_path(
    factories: &ahash::AHashMap<ArcStr, ResolverFactory>,
    libstate: &mut crate::LibState,
    overrides: Option<&BufferOverrides>,
) -> Result<Vec<ResolverRef>> {
    let mut res = match std::env::var("GRAPHIX_MODPATH") {
        Ok(mp) => crate::expr::parse_modpath(factories, libstate, overrides, &mp)
            .map_err(|e| e.context("GRAPHIX_MODPATH"))?,
        Err(_) => vec![],
    };
    if let Some(dd) = data_dir() {
        let dd = dunce::canonicalize(&dd).unwrap_or(dd);
        res.push(crate::expr::FilesResolver::new(dd, overrides.cloned()));
    }
    Ok(res)
}

/// Graphix's directory for the user's modules (`init`) and the package
/// manager's files: the platform's local data directory.
pub fn data_dir() -> Option<PathBuf> {
    #[cfg(not(target_os = "linux"))]
    if let Some(d) = std::env::var_os("XDG_DATA_HOME").filter(|v| !v.is_empty()) {
        return Some(PathBuf::from(d).join("graphix"));
    }
    #[cfg(windows)]
    if let Some(d) = std::env::var_os("LOCALAPPDATA").filter(|v| !v.is_empty()) {
        return Some(PathBuf::from(d).join("graphix"));
    }
    dirs::data_local_dir().map(|d| d.join("graphix"))
}

/// The directories [`search_path`] searches, in order, for its file
/// entries, with relative entries resolved against the current working
/// directory.
pub fn search_dirs() -> Vec<PathBuf> {
    let mp = std::env::var("GRAPHIX_MODPATH").unwrap_or_default();
    let mut res: Vec<PathBuf> = crate::expr::modpath_dirs(&mp).collect();
    res.extend(data_dir().map(|d| dunce::canonicalize(&d).unwrap_or(d)));
    res
}

/// What a runtime does about its session image: restore the first of
/// `restore` that reads instead of compiling the root, and when none
/// does, send the image of the root it compiled, taken before any
/// cycle, to `save`, so a later start can restore it.
#[derive(Default)]
pub struct RegistrationImage {
    /// each image with what it is, for the warning when it does not read
    pub restore: SmallVec<[(ArcStr, Bytes); 2]>,
    pub save: Option<oneshot::Sender<Result<Bytes>>>,
}

impl RegistrationImage {
    pub fn load(image: Bytes) -> Self {
        Self { restore: smallvec![(arcstr::literal!("the image"), image)], save: None }
    }

    pub fn save(tx: oneshot::Sender<Result<Bytes>>) -> Self {
        Self { restore: SmallVec::new(), save: Some(tx) }
    }
}

/// The session image taken after a program compiled, and every place
/// its module resolution looked: each file it read, each it found
/// absent, each netidx path.
pub struct ProgramImage {
    pub image: Bytes,
    pub sources: Vec<Probe>,
}

#[derive(Builder)]
#[builder(pattern = "owned")]
pub struct GXConfig {
    /// See [`RegistrationImage`].
    #[builder(setter(strip_option), default)]
    registration: Option<RegistrationImage>,
    /// A program compiled right after the root, before any cycle, so
    /// the image can carry it; a restored image that holds a program
    /// leaves this one alone. [`GXHandle::program`] hands it back.
    #[builder(setter(strip_option), default)]
    program: Option<Load>,
    /// Receives the image taken after `program` compiled, taken before
    /// any cycle, when the registration was not restored with one.
    #[builder(setter(strip_option), default)]
    program_image: Option<oneshot::Sender<Result<ProgramImage>>>,
    /// Arm a trace (`max_events`, `max_cycles`, as [`GXHandle::trace_start`])
    /// before the program's init cycle, anchored at the program root.
    #[builder(setter(strip_option), default)]
    trace: Option<(usize, u64)>,
    /// The execution context with any builtins already registered
    #[builder(setter(into))]
    ctx: Box<ExecState>,
    /// The text of the root module
    #[builder(setter(strip_option), default)]
    root: Option<ArcStr>,
    /// Additional pure-Graphix packages loaded from disk (`--package`) after
    /// the compiled-package registration (or its restored image) and before
    /// `program`: `(package_names, root_mod_source)`. Their file probes go
    /// into `program_image` alongside `program`'s.
    #[builder(setter(strip_option), default)]
    extra_packages: Option<(Vec<ArcStr>, ArcStr)>,
    /// The set of module resolvers to use when resolving loaded modules
    #[builder(default)]
    resolvers: Vec<ResolverRef>,
    /// GRAPHIX_MODPATH scheme -> resolver factories. `file:` is built in.
    #[builder(default)]
    resolver_factories: ahash::AHashMap<arcstr::ArcStr, ResolverFactory>,
    /// The channel that will receive events from the runtime
    sub: tmpsc::Sender<GPooled<Vec<GXEvent>>>,
    /// The set of compiler flags. Default empty.
    #[builder(default)]
    flags: BitFlags<CFlag>,
    /// Populate IDE side-channels on every compile and check. Carries a
    /// per-compile cost; only the LSP backend should set it.
    #[builder(default)]
    lsp_mode: bool,
    /// Start held: the program is compiled and runs no cycle until a
    /// debugger session continues or steps it ([`debug::Debugger`]).
    #[builder(default)]
    paused: bool,
}

impl GXConfig {
    /// Create a new config
    pub fn builder(
        ctx: ExecState,
        sub: tmpsc::Sender<GPooled<Vec<GXEvent>>>,
    ) -> GXConfigBuilder {
        GXConfigBuilder::default().ctx(ctx).sub(sub)
    }

    /// Do what [`start`](Self::start) does before the first cycle, compile
    /// the root and the program and send their images, and run nothing:
    /// an error when the program did not compile.
    pub async fn compile(self) -> Result<()> {
        self.compile_counted().await?.0
    }

    /// [`compile`](Self::compile)'s verdict on the program beside the
    /// fusion counters of everything it compiled, a refused program's
    /// included: what [`GXHandle::fusion_stats`] reads before the first
    /// cycle. An error when the runtime could not be built.
    pub async fn compile_counted(self) -> Result<(Result<()>, FusionStats)> {
        let gx = GX::new(self).await?;
        Ok((gx.program_compiled(), gx.fusion_stats()))
    }

    /// Start the runtime and return a handle to it. It compiles `root`,
    /// the module every later compile sees (the package root
    /// `graphix_package::register_packages` returns, its builtins
    /// registered in `ctx`), or restores it from the registration image,
    /// then compiles `program` when one is given. With no root the
    /// runtime holds the language alone.
    pub async fn start(self) -> Result<GXHandle> {
        // The handle and the running `ExecState` share the control.
        let control = self.ctx.control.clone();
        if control.par_mode() == ParMode::Auto {
            cost::start_calibration();
        }
        let aborted = triomphe::Arc::new(Notify::new());
        let (init_tx, init_rx) = oneshot::channel();
        let (tx, rx) = tmpsc::unbounded_channel();
        let (gone_tx, gone) = oneshot::channel::<()>();
        let run = {
            let aborted = aborted.clone();
            async move {
                let mut rx = rx;
                let run = async {
                    match GX::new(self).await {
                        Ok(bs) => {
                            let _ = init_tx.send(Ok(()));
                            if let Err(e) = bs.run(&mut rx, &aborted).await {
                                error!("run loop exited with error {e:?}")
                            }
                        }
                        Err(e) => {
                            let _ = init_tx.send(Err(e));
                        }
                    };
                    // every request sent before the close is received and
                    // dropped, which answers its caller: dropping the
                    // receiver can miss one
                    rx.close();
                    while rx.recv().await.is_some() {}
                };
                select! {
                    biased;
                    _ = gone => (),
                    () = run => (),
                }
            }
        };
        let task = match tokio::runtime::Handle::current().runtime_flavor() {
            RuntimeFlavor::CurrentThread => task::spawn(run),
            _ => RuntimeThread::spawn(run, control.clone())?,
        };
        let st = std::time::Instant::now();
        init_rx.await??;
        log::info!("runtime start wait: {:?}", st.elapsed());
        Ok(GXHandle(Arc::new(GXHandleInner {
            tx,
            task: Mutex::new(Some(task)),
            control,
            aborted,
            _gone: gone_tx,
        })))
    }
}

#[cfg(test)]
mod test;
