use super::{VarRead, read_var, wake::FreshFrame};
use crate::{
    BindId, CFlag, CompileCtx, ErrorHandler, ExecCtx, Gc, GcSlice, HandlerKind, Node,
    NodeView, Notify, PollerState, PrintFlag, Refs, Scope, SourcePosition, Tag, TagValue,
    Update, View, bailat,
    compiler::{compile, compile_sink},
    defetyp,
    env::{Bind, Env},
    explain::{self, Because, Explain, Note},
    expr::{self, At, CatchRole, Expr, ExprId, ExprKind, ModPath, Origin},
    format_with_flags,
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr, KernelType, QopSink, emit_qop_node},
        fuse,
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, opt_node_decode, opt_node_encode, put_tag},
    },
    prune::{BoundaryRef, ReadStamp},
    rep,
    typ::{Type, bounds},
    wrap,
};
use ahash::AHashSet;
use anyhow::{Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use std::{
    fmt,
    sync::{
        OnceLock,
        atomic::{AtomicU8, Ordering},
    },
};
use triomphe::Arc;

/// The `error` field of a raised chain link.
fn chain_error(e: &Value) -> Option<Value> {
    chain_fields(e).map(|(error, _, _)| error)
}

fn chain_fields(e: &Value) -> Option<(Value, &Value, &Value)> {
    const NAMES: [&str; 4] = ["cause", "error", "ori", "pos"];
    let fields = rep::struct_fields(e)?;
    if fields.len() != NAMES.len() {
        return None;
    }
    let mut error = None;
    let mut ori = None;
    let mut pos = None;
    for (f, name) in fields.iter().zip(NAMES) {
        match rep::field(f) {
            Some((n, v)) if n == name => match name {
                "error" => error = Some(v.clone()),
                "ori" => ori = Some(v),
                "pos" => pos = Some(v),
                _ => (),
            },
            _ => return None,
        }
    }
    Some((error?, ori?, pos?))
}

fn decode_origin_value(v: &Value, depth: usize) -> Option<Origin> {
    if depth == 0 {
        return None;
    }
    let fields = rep::struct_fields(v)?;
    let mut parent = None;
    let mut source = None;
    let mut text = None;
    for f in fields {
        let (name, val) = rep::field(f)?;
        match name.as_str() {
            "parent" => {
                parent = Some(if matches!(val, Value::Null) {
                    None
                } else {
                    Some(Arc::new(decode_origin_value(val, depth - 1)?))
                });
            }
            "source" => {
                let (tag, payload) = rep::variant(val)?;
                source = Some(match (tag.as_str(), payload) {
                    ("File", [Value::String(s)]) => expr::Source::File(s.as_str().into()),
                    ("Netidx", [Value::String(s)]) => {
                        expr::Source::Netidx(netidx_core::path::Path::from(s.clone()))
                    }
                    ("Vfs", [Value::String(s)]) => expr::Source::Vfs(s.clone()),
                    ("Program", []) => expr::Source::Program,
                    ("Unspecified", []) => expr::Source::Unspecified,
                    _ => return None,
                });
            }
            "text" => match val {
                Value::String(s) => text = Some(s.clone()),
                _ => return None,
            },
            _ => return None,
        }
    }
    Some(Origin::new(parent?, source?, text?))
}

fn decode_pos_value(v: &Value) -> Option<SourcePosition> {
    let fields = rep::struct_fields(v)?;
    let mut line = None;
    let mut column = None;
    for f in fields {
        let (name, val) = rep::field(f)?;
        match (name.as_str(), val) {
            ("line", Value::I32(n)) => line = Some(*n),
            ("column", Value::I32(n)) => column = Some(*n),
            _ => return None,
        }
    }
    Some(SourcePosition { line: line?, column: column? })
}

/// The site and error payload of a raised chain link, formatted as
/// [`diagnostic_site`].
fn chain_site_and_error(e: &Value) -> Option<(CompactString, Value)> {
    let (error, ori, pos) = chain_fields(e)?;
    let ori = decode_origin_value(ori, 32)?;
    let pos = decode_pos_value(pos)?;
    Some((format_compact!("{ori} at {pos}"), error))
}

/// What every raise at one `?` site writes alike, built at its first
/// raise: the chain link's `ori` and `pos`, the site's `NullError`, and
/// whether what it raises is a chain the raise extends.
#[derive(Debug, Default)]
pub(crate) struct SiteValues {
    values: OnceLock<[Value; 3]>,
    extends: OnceLock<bool>,
}

impl SiteValues {
    fn get(&self, spec: &Expr) -> &[Value; 3] {
        self.values.get_or_init(|| {
            let pos = rep::structure([
                (literal!("column"), Value::from(spec.pos.column)),
                (literal!("line"), Value::from(spec.pos.line)),
            ]);
            [spec.ori.to_value(), pos, null_error(spec)]
        })
    }

    pub(crate) fn null_error(&self, spec: &Expr) -> Value {
        self.get(spec)[2].clone()
    }

    /// `e`, a value of `raised`, raised at `spec`: the next link of its
    /// chain when `raised` is chains, else the first link of a new one.
    fn wrap_error(&self, env: &Env, raised: &Type, spec: &Expr, e: Value) -> Value {
        let [ori, pos, _] = self.get(spec);
        let extends = *self.extends.get_or_init(|| match raised_chain(env, raised) {
            Ok(chain) => chain.is_some(),
            Err(err) => {
                report_failure!(&format_compact!("{}: {err}", diagnostic_site(spec)));
                false
            }
        });
        let (cause, error) = match extends.then(|| chain_error(&e)).flatten() {
            Some(error) => (e, error),
            None => (Value::Null, e),
        };
        rep::structure([
            (literal!("cause"), cause),
            (literal!("error"), error),
            (literal!("ori"), ori.clone()),
            (literal!("pos"), pos.clone()),
        ])
    }
}

#[derive(Debug)]
pub struct Catch {
    pub(crate) spec: Arc<Expr>,
    pub handler: Node,
    pub(crate) action: Option<CatchAction>,
    own_handler: ErrorHandler,
    receipts: Receipts,
    unused_warning: Option<BitFlags<CFlag>>,
    pub(crate) bind_id: BindId,
    top_id: ExprId,
    /// The boundary this catch polls its handler from.
    polled: Option<BoundaryRef>,
    /// The lexically-resolved written annotation on the catch binder, if any.
    written: Option<Type>,
}

/// A seq machine's handler, or a `try` body arm's jump: the action run
/// once every error of a failure has arrived.
#[derive(Debug)]
pub(crate) struct CatchAction {
    pub(crate) node: Node,
    role: AbortRole,
    /// A failure is being collected: the abort stamp of the covering
    /// seq machine when it began ([`ErrorHandler::abort_stamp`]).
    pending: Option<u64>,
}

#[derive(Debug)]
enum AbortRole {
    Machine {
        /// The `abort(..)` event, which a [`SeqAbort`] counted into
        /// the handler's generation before the machine updated: a fired
        /// production runs `node` with no error in flight.
        manual: Option<Node>,
        /// The step variable, written idle when the machine sleeps.
        pc: BindId,
        /// A `seqq`'s queue clock, and whether a sleep aborted a run
        /// whose credit it owes at the wake.
        clock: Option<(BindId, bool)>,
        /// The machine's abort stamp sampled on run entry (`None` until first update).
        run_stamp: Option<u64>,
        /// True once `SeqAbort` aborts the current run until `abort.node` returns `pc` to `IDLE`.
        aborting: bool,
    },
    /// A `try`'s capture cell (§7.3): receives the first error of each
    /// failure and the union of this handler's inferred throws.
    Try {
        capture: BindId,
        /// The covering machine's abort stamp sampled on `try` run entry.
        run_stamp: Option<u64>,
        /// True once the covering machine aborts this run.
        aborted: bool,
    },
}

impl CatchAction {
    fn with(node: Node, role: AbortRole) -> Self {
        Self { node, role, pending: None }
    }

    pub(crate) fn manual(&self) -> Option<&Node> {
        match &self.role {
            AbortRole::Machine { manual, .. } => manual.as_ref(),
            AbortRole::Try { .. } => None,
        }
    }

    fn manual_mut(&mut self) -> Option<&mut Node> {
        match &mut self.role {
            AbortRole::Machine { manual, .. } => manual.as_mut(),
            AbortRole::Try { .. } => None,
        }
    }

    fn capture(&self) -> Option<BindId> {
        match self.role {
            AbortRole::Try { capture, .. } => Some(capture),
            AbortRole::Machine { .. } => None,
        }
    }
}

impl AbortRole {
    fn machine(manual: Option<Node>, pc: BindId, clock: Option<BindId>) -> Self {
        AbortRole::Machine {
            manual,
            pc,
            clock: clock.map(|c| (c, false)),
            run_stamp: None,
            aborting: false,
        }
    }

    fn try_role(capture: BindId) -> Self {
        AbortRole::Try { capture, run_stamp: None, aborted: false }
    }
}

/// A catch nothing reads, installed over a compile to collect what it
/// raises: each raise joins the type its bind infers.
pub(crate) struct RaiseProbe(BindId);

impl RaiseProbe {
    /// The probe, and `scope` with it installed as the innermost handler.
    pub(crate) fn open(ctx: &mut CompileCtx, scope: &Scope) -> (Self, Scope) {
        let id = BindId::new();
        ctx.env.by_id.insert(
            id,
            Arc::new(Bind {
                doc: None,
                id,
                name: "#faux".into(),
                scope: scope.lexical.clone(),
                typ: Type::empty_tvar(),
                pos: SourcePosition::default(),
                ori: Arc::new(Origin::default()),
                binder: None,
            }),
        );
        (Self(id), scope.with_catch((id, ExprId::new()), HandlerKind::Catch))
    }

    /// What was raised: the cell the raises joined into.
    pub(crate) fn raised(&self, ctx: &CompileCtx) -> Type {
        ctx.env.by_id.get(&self.0).map_or(Type::Bottom, |b| b.typ.clone())
    }

    pub(crate) fn close(&self, ctx: &mut CompileCtx) {
        ctx.env.by_id.remove(&self.0);
    }
}

/// The type a raise to `handler` targets: the sealed written constraint when
/// `handler.sealed()` is set, else the catch binder's cell.
pub(crate) fn handler_target_type(env: &Env, handler: &ErrorHandler) -> Option<Type> {
    let (catch, _) = handler.id();
    let bind_typ = &env.by_id.get(&catch)?.typ;
    let Type::TVar(tv) = bind_typ else {
        return Some(bind_typ.clone());
    };
    let written = handler
        .sealed()
        .then(|| {
            tv.cell_above()
                .into_iter()
                .find(|u| !matches!(u, Type::TVar(_) | Type::Bound(_)))
        })
        .flatten();
    Some(written.unwrap_or_else(|| Type::TVar(tv.clone())))
}

/// `etyp`, an error type raised to `handler`'s catch, flows into the
/// type its bind infers.
pub(crate) fn join_raised(env: &Env, handler: &ErrorHandler, etyp: &Type) -> Result<()> {
    // a raise of nothing joins nothing
    if etyp.with_deref(|t| matches!(t, Some(Type::Bottom))) {
        return Ok(());
    }
    let (catch, _) = handler.id();
    let Some(target) = handler_target_type(env, handler) else {
        bail!("BUG: catch {catch:?} has no inferred bind")
    };
    target.check_contains(env, etyp)
}

impl Catch {
    fn with(
        spec: Arc<Expr>,
        handler: Node,
        action: Option<CatchAction>,
        own_handler: ErrorHandler,
        unused_warning: Option<BitFlags<CFlag>>,
        bind_id: BindId,
        top_id: ExprId,
        polled: Option<BoundaryRef>,
        written: Option<Type>,
    ) -> Node {
        Node::new(Self {
            spec,
            handler,
            action,
            own_handler,
            receipts: Receipts::default(),
            unused_warning,
            bind_id,
            top_id,
            polled,
            written,
        })
    }

    /// The covering seq machine's abort stamp, 0 outside one.
    fn run_stamp(&self) -> u64 {
        self.own_handler.machine().map_or(0, |m| m.abort_stamp())
    }

    /// The errors raised under the catch flow into its binding, which is
    /// the type written of it, whatever is raised. A block holds this
    /// before the region the catch covers, which is checked ahead of the
    /// catch, so its raises meet what is written; the catch's own check
    /// holds it where no block did (an input that is one catch).
    pub(crate) fn hold_written(&self, ctx: &mut CompileCtx) -> Result<()> {
        match self.written() {
            Some(written) => {
                crate::defer_written_names(ctx, written, &self.spec)?;
                let binder = self.binder(ctx)?;
                written.check_contains(&ctx.env, &binder)?;
                binder.check_contains(&ctx.env, written)
            }
            None => Ok(()),
        }
    }

    /// The type the catch's binding is written with.
    fn written(&self) -> Option<&Type> {
        self.written.as_ref()
    }

    /// The type of the catch's binding.
    fn binder(&self, ctx: &CompileCtx) -> Result<Type> {
        match ctx.env.by_id.get(&self.bind_id) {
            Some(b) => Ok(b.typ.clone()),
            None => bail!("BUG: catch bind vanished"),
        }
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let handler = decode_node(ctx, buf)?;
        let action = match opt_node_decode(ctx, buf)? {
            None => None,
            Some(node) => {
                let role = if bool::decode(buf)? {
                    AbortRole::machine(
                        opt_node_decode(ctx, buf)?,
                        BindId::decode(buf)?,
                        Option::<BindId>::decode(buf)?,
                    )
                } else {
                    AbortRole::try_role(BindId::decode(buf)?)
                };
                Some(CatchAction::with(node, role))
            }
        };
        let own_handler = image::handler_decode(buf)?;
        let bind_id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let written = Option::<Type>::decode(buf)?;
        ctx.record_ref(bind_id, top_id);
        let polled = ctx.boundary.clone();
        own_handler.polled_by(&polled);
        Ok(Self::with(
            spec,
            handler,
            action,
            own_handler,
            None,
            bind_id,
            top_id,
            polled,
            written,
        ))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        c: &Arc<expr::CatchExpr>,
    ) -> Result<(Node, Scope)> {
        // XCR claude for gemini: [bug/high] `Catch::compile` runs only
        // `refuse_quantified_fns` on the raw unscoped AST `c.constraint`, and
        // `Catch::written` reads `c.constraint` straight off `self.spec.kind` without
        // scoping it via `body_annotation`, checking `warn_later_block_names` or
        // `trait_as_type`, or calling `defer_written_names`. Consequently, `catch(e:
        // T)` and a seq's `with(e: T)` resolve `T` at the root scope (refusing block-
        // and module-local typedefs as undefined, silently taking shadowed root types,
        // and failing on enclosing generic type variables), a trait used as a type in a
        // catch annotation passes `--check` and fails elaboration in `--expand`, and
        // undefined or ill-applied types pass unchecked when unused. Resolve
        // `c.constraint` in `Catch::compile` via `super::lambda::body_annotation`, run
        // `warn_later_block_names`, `refuse_quantified_fns`, and `trait_as_type`, store
        // the resolved `Option<Type>` on `Catch` (with `image_encode`/`image_decode`),
        // read it from `Catch::written`, and call `defer_written_names` in
        // `Catch::hold_written`. probe:
        // design/review-2026-12-12/repro/x-typecheck-bounds-catch-type-root-scope.gx
        // (x-typecheck-bounds-02)
        // 2026-12-14 gemini: Catch resolves block-local typedefs and refuses traits
        // used as types; pins lang::cr_w2b::x_typecheck_bounds_02_*
        let written = match &c.constraint {
            Some(t) => {
                let t = super::lambda::body_annotation(ctx, t, &scope.lexical);
                crate::warn_later_block_names(ctx, flags, &t)?;
                t.refuse_quantified_fns(&ctx.env).at(&spec)?;
                if let Some(name) = t.trait_as_type(&ctx.env) {
                    bailat!(
                        spec,
                        "trait {name} used as a type: a trait is a bound — write it as \
                         a parameter's type (`fn(x: {name})`) or a quantifier's \
                         (`fn<'a: {name}>`)"
                    )
                }
                Some(t)
            }
            None => None,
        };
        let catch_scope = scope.append_place("ca", &spec, None);
        let typ = Type::empty_tvar();
        let bind_id = ctx
            .env
            .bind_variable(
                &catch_scope.lexical,
                &c.bind,
                typ,
                c.bind.pos_or(spec.pos),
                spec.ori.clone(),
            )
            .id;
        // the handler compiles before this catch registers, so a
        // rethrowing `?` inside it never resolves to itself
        let handler =
            compile_sink(ctx, flags, (*c.handler).clone(), &catch_scope, top_id)?;
        let covered = scope.with_catch(
            (bind_id, top_id),
            match &c.role {
                CatchRole::User => HandlerKind::Catch,
                CatchRole::Try { .. } => HandlerKind::Try,
                CatchRole::Machine { .. } => HandlerKind::Machine,
            },
        );
        let lookup = |ctx: &CompileCtx, name: &ArcStr| {
            let path = ModPath::from([name.as_str()]);
            match ctx.env.lookup_bind(&scope.lexical, &path)? {
                Some((_, b)) => Ok(b.id),
                None => bail!("BUG: seq cell {name} is not bound"),
            }
        };
        let action = match &c.role {
            CatchRole::User => None,
            CatchRole::Machine { action, manual, pc, clock } => {
                let node =
                    compile_sink(ctx, flags, (**action).clone(), &catch_scope, top_id)?;
                let manual = manual
                    .as_ref()
                    .map(|e| compile(ctx, flags, (**e).clone(), scope, top_id))
                    .transpose()?;
                let pc = lookup(ctx, pc)?;
                let clock = clock.as_ref().map(|c| lookup(ctx, c)).transpose()?;
                Some(CatchAction::with(node, AbortRole::machine(manual, pc, clock)))
            }
            CatchRole::Try { action, capture } => {
                let node =
                    compile_sink(ctx, flags, (**action).clone(), &catch_scope, top_id)?;
                let role = AbortRole::try_role(lookup(ctx, capture)?);
                Some(CatchAction::with(node, role))
            }
        };
        ctx.record_ref(bind_id, top_id);
        let own_handler = covered.dynamic.handler().unwrap();
        if written.is_some() {
            own_handler.seal();
        }
        let polled = ctx.boundary.clone();
        own_handler.polled_by(&polled);
        let node = Self::with(
            spec,
            handler,
            action,
            own_handler,
            matches!(c.role, CatchRole::User).then_some(flags),
            bind_id,
            top_id,
            polled,
            written,
        );
        Ok((node, covered))
    }

    fn give_up_in_flight(&mut self, ctx: &mut ExecCtx<'_>) {
        self.receipts.give_up(ctx, &self.own_handler)
    }
}

impl Update for Catch {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.handler);
        if let Some(abort) = &self.action {
            f(&abort.node);
            abort.manual().into_iter().for_each(f)
        }
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.handler);
        if let Some(abort) = &mut self.action {
            f(&mut abort.node);
            abort.manual_mut().into_iter().for_each(f)
        }
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Catch, buf);
        self.spec.encode(buf)?;
        self.handler.image_encode(buf)?;
        opt_node_encode(self.action.as_ref().map(|a| &a.node), buf)?;
        match self.action.as_ref().map(|a| &a.role) {
            None => (),
            Some(AbortRole::Machine { manual, pc, clock, .. }) => {
                true.encode(buf)?;
                opt_node_encode(manual.as_ref(), buf)?;
                pc.encode(buf)?;
                clock.map(|(c, _)| c).encode(buf)?;
            }
            Some(AbortRole::Try { capture, .. }) => {
                false.encode(buf)?;
                capture.encode(buf)?;
            }
        }
        image::handler_encode(&self.own_handler, buf)?;
        self.bind_id.encode(buf)?;
        self.top_id.encode(buf)?;
        self.written.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let cycle = ctx.rt.cycle();
        let current_stamp = self.run_stamp();
        let (suppress_rethrow, try_aborted) =
            match self.action.as_mut().map(|a| &mut a.role) {
                Some(AbortRole::Try { run_stamp, aborted, .. }) => {
                    if ctx.event.born() {
                        *run_stamp = None;
                        *aborted = false;
                    }
                    if run_stamp.is_none() {
                        *aborted = self
                            .own_handler
                            .machine()
                            .is_some_and(|m| m.aborted_in(cycle));
                        *run_stamp = Some(current_stamp);
                    }
                    if self.own_handler.machine().is_some_and(|m| {
                        m.aborted_in(cycle) || Some(m.abort_stamp()) != *run_stamp
                    }) {
                        *aborted = true;
                    }
                    (*aborted, *aborted)
                }
                Some(AbortRole::Machine { run_stamp, aborting, .. }) => {
                    if ctx.event.born() {
                        *run_stamp = None;
                        *aborting = false;
                    }
                    if run_stamp.is_none() {
                        *aborting = self.own_handler.aborted_in(cycle);
                        *run_stamp = Some(self.own_handler.abort_stamp());
                    }
                    if self.own_handler.aborted_in(cycle)
                        || Some(self.own_handler.abort_stamp()) != *run_stamp
                    {
                        *aborting = true;
                    }
                    (*aborting, false)
                }
                None => (false, false),
            };
        let mut taken = match self.receipts.take(ctx, &self.own_handler) {
            Receipt::Passed(standing) => {
                let prior = ctx.event.variables.put(self.bind_id, standing);
                let _ = self.handler.update(ctx);
                ctx.event.variables.put_back(self.bind_id, prior);
                None
            }
            Receipt::Nothing => {
                let _ = self.handler.update(ctx);
                None
            }
            Receipt::Taken(v) if suppress_rethrow => {
                let prior = ctx
                    .event
                    .variables
                    .put(self.bind_id, TagValue::tagged(v.clone(), Tag::MOVED));
                let _ = self.handler.update(ctx);
                ctx.event.variables.put_back(self.bind_id, prior);
                Some(v)
            }
            Receipt::Taken(v) => {
                let _ = self.handler.update(ctx);
                Some(v)
            }
        };
        if try_aborted {
            taken = None;
            if let Some(abort) = &mut self.action {
                abort.pending = None;
            }
        }
        let capture = self
            .action
            .as_ref()
            .and_then(|a| a.capture().filter(|_| a.pending.is_none()));
        if let Some(v) = taken {
            if let Some(cap) = capture {
                ctx.rt.set_var(cap, v);
            }
            // XCR gemini for gemini: [bug/high] `Catch::update` samples
            // `self.run_stamp()` only when an error arrives rather than when the `try`
            // step starts, so if `SeqAbort` aborts the `seq` on or before the cycle a
            // nested `catch` drains and rethrows to `try`'s `Catch`, `abort.pending`
            // records the already-incremented post-abort stamp and `m.abort_stamp() !=
            // stamp` evaluates to `false`. `try`'s `Catch` then writes `capture` and
            // jumps to `with(e)` ahead of `IDLE`, resurrecting the aborted `seq` past
            // `IDLE` to emit a value (and a plain `seq`'s `AbortRole::Machine` catch
            // similarly leaks a draining rethrow to an outer `catch`). Record the
            // machine's `abort_stamp` when the `Try`/`Machine` catch starts a run
            // (reset on `sleep`), reject jumps if `m.aborted_in(ctx.rt.cycle())` on
            // first entry, and suppress `capture` writes, `Try` jumps, and `Machine`
            // rethrows once the run's abort stamp changes. probe:
            // design/review-2026-12-12/repro/c-error-op-seq-abort-try-jump.gx
            // (c-error-op-06)
            // 2026-12-14 gemini: Catch::update suppresses draining try jump when
            // enclosing seq aborts; pin
            // lang::cr_w2b::c_error_op_06_seq_abort_suppresses_draining_try_jump
            if let Some(abort) = &mut self.action {
                let stamp = match abort.role {
                    AbortRole::Try { run_stamp: Some(s), .. } => s,
                    _ => current_stamp,
                };
                abort.pending.get_or_insert(stamp);
            }
        }
        if let Some(abort) = &mut self.action {
            if let AbortRole::Machine { clock: Some((clock, owed)), .. } = &mut abort.role
                && std::mem::take(owed)
                && !ctx.event.born()
            {
                ctx.rt.set_var(*clock, Value::Bool(true));
            }
            if let Some(manual) = abort.manual_mut()
                && manual.update(ctx).is_fired()
            {
                abort.pending.get_or_insert(0);
            }
            if let Some(stamp) = abort.pending
                && self.receipts.settled(&self.own_handler)
                && !self.own_handler.has_nested_errors()
            {
                abort.pending = None;
                let aborted = match abort.role {
                    AbortRole::Try { aborted, .. } => {
                        aborted
                            || self
                                .own_handler
                                .machine()
                                .is_some_and(|m| m.abort_stamp() != stamp)
                    }
                    AbortRole::Machine { .. } => false,
                };
                if !aborted {
                    if let AbortRole::Machine { run_stamp, aborting, .. } =
                        &mut abort.role
                    {
                        *aborting = false;
                        *run_stamp = Some(self.own_handler.abort_stamp());
                    }
                    ctx.under(View::Birth, |ctx| {
                        let _ = abort.node.update(ctx);
                    });
                }
            }
        }
        TagValue::phantom_ref()
    }

    // XCR gemini for gemini: [bug/high] `Catch::delete` unconditionally calls
    // `ctx.release_var` and `ctx.env.unbind_variable` on `self.bind_id` instead of
    // `ctx.forget_binding` and `ctx.delete_binding`. Any closure capturing a catch
    // binder that escapes a deleted scope (such as an `array::map` slot or `fresh`
    // block) then fails at run time with `e not defined` on bind, an escaped `&e`
    // reference silently loses its value and stays permanently bottom, and
    // `self.bind_id` leaks without bound in `CompileCtx::bind_reads` and
    // `connect_targets` under steady `catch` churn (parallel to
    // `StructPatternNode::delete`). Replace the direct `release_var`/`unbind_variable`
    // calls with `ctx.forget_binding`, `ctx.rt.cancel_timer`, `ctx.unref_var`, and
    // `ctx.delete_binding` so `Lives::orphan_if_pinned` preserves `env.by_id` and
    // `rt.store` while closures or references pin the binder. probe:
    // design/review-2026-12-12/repro/x-leaks-catch-escape.gx (x-leaks-01)
    // 2026-12-14 gemini: Catch::delete routes through delete_binding so escaped
    // closures capturing catch binder survive; pin
    // lang::cr_w2b::x_leaks_01_escaped_closure_capturing_catch_binder_survives_delete
    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.give_up_in_flight(ctx);
        self.own_handler.unpolled_by(&self.polled);
        ctx.rt.cancel_timer(self.bind_id);
        ctx.unref_var(self.bind_id, self.top_id);
        self.handler.delete(ctx);
        if let Some(abort) = &mut self.action {
            abort.node.delete(ctx);
            abort.manual_mut().into_iter().for_each(|n| n.delete(ctx));
        }
        ctx.delete_binding(self.bind_id);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.give_up_in_flight(ctx);
        self.handler.sleep(ctx);
        if let Some(abort) = &mut self.action {
            abort.node.sleep(ctx);
            abort.manual_mut().into_iter().for_each(|n| n.sleep(ctx));
            abort.pending = None;
            match &mut abort.role {
                AbortRole::Machine { pc, clock, run_stamp, aborting, .. } => {
                    *run_stamp = None;
                    *aborting = false;
                    let idle = Value::I64(crate::expr::seq::IDLE);
                    let running = ctx
                        .rt
                        .store_get(pc)
                        .is_some_and(|(tv, _)| tv.with_value(|v| *v != idle));
                    if let Some((_, owed)) = clock {
                        *owed |= running;
                    }
                    ctx.rt.set_var(*pc, idle);
                }
                AbortRole::Try { run_stamp, aborted, .. } => {
                    *run_stamp = None;
                    *aborted = false;
                }
            }
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self, self.hold_written(ctx))?;
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx), true)
    }

    /// The error bind and the capture take the types their definition's
    /// check left them ([`Catch::aux_types`]); whether `T` covers the
    /// region's throws was judged there. With no row the binder holds what
    /// is written of it, or nothing.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut super::lambda::InstanceTypes,
    ) -> Result<()> {
        self.unused_warning = None;
        match types.aux(self.spec.id) {
            None => {
                if let Type::TVar(tv) = &self.binder(ctx)? {
                    tv.bind(self.written().cloned().unwrap_or(Type::Bottom))
                }
                self.typecheck0_with(
                    ctx,
                    &mut |n, ctx| n.typecheck0_instance(ctx, types),
                    false,
                )
            }
            Some(rows) => {
                for (id, row) in self.bind_ids().zip(rows.iter()) {
                    if (id == self.bind_id || self.written().is_none())
                        && let Some(Type::TVar(tv)) =
                            ctx.env.by_id.get(&id).map(|b| &b.typ)
                    {
                        tv.bind(row.clone());
                    }
                }
                wrap!(self.handler, self.handler.typecheck0_instance(ctx, types))?;
                let Some(abort) = &mut self.action else { return Ok(()) };
                wrap!(abort.node, abort.node.typecheck0_instance(ctx, types))?;
                match abort.manual_mut() {
                    Some(manual) => wrap!(manual, manual.typecheck0_instance(ctx, types)),
                    None => Ok(()),
                }
            }
        }
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn refs(&self, refs: &mut Refs) {
        refs.bound.insert(self.bind_id);
        self.handler.refs(refs);
        if let Some(abort) = &self.action {
            abort.node.refs(refs);
            abort.manual().into_iter().for_each(|n| n.refs(refs));
        }
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Catch(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // a catch is a fusion boundary; the handler's own subtrees fuse
        fuse(&mut self.handler, ctx)?;
        if let Some(abort) = &mut self.action {
            fuse(&mut abort.node, ctx)?;
            if let Some(manual) = abort.manual_mut() {
                fuse(manual, ctx)?;
            }
        }
        Ok(None)
    }
}

defetyp!(NULL_ERR, NULL_ERR_TAG, "NullError", "Error<`{}(string)>");

/// What a `?`/`$` takes out of its operand: the errors when the operand
/// has any, otherwise the null.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Strip {
    Error,
    Null,
}

impl Strip {
    fn of(ctx: &CompileCtx, op: char, typ: &Type) -> Result<Self> {
        // an open operand would take the strip here before what it holds
        // is decided: its type must be known. An open member beside one
        // that holds an error leaves the strip decided (errors come off
        // first); beside none it would pick the null form or the error form
        // on what it later holds
        let err = Type::Error(Gc::new(Type::empty_tvar()));
        let members = Type::dispatch_members(&ctx.env, typ)?;
        let open_member = |m: &Type| m.with_deref(|t| t.is_none()) && m.has_free();
        let open = match typ.with_deref(|t| t.is_none()) {
            true => Some(typ),
            false => match members.iter().find(|m| open_member(m)) {
                None => None,
                Some(open) => {
                    let mut held = false;
                    for m in members.iter().filter(|m| !open_member(m)) {
                        held |= m.decided_holds(&ctx.env, &err)?
                    }
                    (!held).then_some(open)
                }
            },
        };
        if let Some(open) = open {
            let below = open.open_lower();
            format_with_flags(PrintFlag::DerefTVars, || match &below[..] {
                [] => bail!(
                    "the operand of {op} has type {typ}, not known here: annotate it \
                     with a type that holds an error or null"
                ),
                [l, ls @ ..] => {
                    use std::fmt::Write;
                    let mut at_least = format_compact!("{l}");
                    for l in ls {
                        write!(at_least, " | {l}")?
                    }
                    bail!(
                        "the operand of {op} has a type not decided here (at least \
                         {at_least}): annotate it"
                    )
                }
            })?
        }
        let members = Type::dispatch_members(&ctx.env, typ)?;
        // what `?` raises is the operand's error part, which Any does not say
        if op == '?' && members.iter().any(|t| matches!(t, Type::Any)) {
            format_with_flags(PrintFlag::DerefTVars, || {
                bail!(
                    "the operand of ? has type {typ}, so the error it raises is not \
                     known: cast it to a type whose error is (a Result), or use $"
                )
            })?
        }
        let null = Type::Primitive(Typ::Null.into());
        let holds = |t: &Type| typ.decided_holds(&ctx.env, t);
        // an open member holds both: the strip is the one that takes a
        // member out, the error form when neither does (`Any`)
        let takes = |strip: Self| members.iter().any(|m| strip.takes_member(m));
        if holds(&err)? && holds(&null)? && !takes(Self::Error) && takes(Self::Null) {
            Ok(Self::Null)
        } else if holds(&err)? {
            if op == '?' {
                bounds::check_open_member_no_error(&ctx.env, typ)?;
            }
            Ok(Self::Error)
        } else if holds(&null)? {
            Ok(Self::Null)
        } else {
            Err(bounds::strips_nothing(op, &typ.resolve_tvars()))
        }
    }

    /// What a check by bounds says goes from an operand of the type `t`,
    /// where `t` is decided enough to say.
    fn by_bounds(env: &Env, t: &Type, raises: bool) -> Result<Option<Self>> {
        Ok(match (bounds::strippable(env, t, raises)?, bounds::strips_errors(env, t)?) {
            (false, _) => None,
            (true, true) => Some(Self::Error),
            (true, false) => Some(Self::Null),
        })
    }

    pub(crate) fn removed(self) -> Type {
        match self {
            Self::Error => Type::Primitive(Typ::Error.into()),
            Self::Null => Type::Primitive(Typ::Null.into()),
        }
    }

    fn takes_member(self, m: &Type) -> bool {
        match self {
            Self::Error => {
                matches!(m, Type::Error(_)) || *m == Type::Primitive(Typ::Error.into())
            }
            Self::Null => *m == Type::Primitive(Typ::Null.into()),
        }
    }

    /// What this strip leaves of `typ`.
    fn left(self, env: &Env, typ: &Type) -> Result<Type> {
        match typ.diff_exact(env, &self.removed())? {
            Some(rest) => Ok(rest),
            None => self.members(env, typ, false),
        }
    }

    /// The members of `typ`, read through names and cells, that this strip
    /// takes (or leaves): where the pair budget left a difference wider,
    /// which says neither.
    fn members(self, env: &Env, typ: &Type, taken: bool) -> Result<Type> {
        let ms = Type::dispatch_members(env, typ)?
            .into_iter()
            .filter(|m| self.takes_member(m) == taken);
        Ok(Type::Set(GcSlice::from_iter(ms)).normalize())
    }

    fn strips(self, v: &Value) -> bool {
        match self {
            Self::Error => matches!(v, Value::Error(_)),
            Self::Null => matches!(v, Value::Null),
        }
    }

    fn decode(buf: &mut &[u8]) -> Result<Self, PackError> {
        Ok(if bool::decode(buf)? { Self::Null } else { Self::Error })
    }

    fn encode(self, buf: &mut ImageBuf) -> Result<(), PackError> {
        (self == Self::Null).encode(buf)
    }
}

/// The typing `?` and `$` share: what `op` strips from `operand`, and
/// the result type, `operand` less it. With no member left the result
/// never produces: bottom, which a select absorbs, not an empty union
/// no pattern could match. An instance strips what its definition
/// decided, whatever its operand became.
fn strip_typ(
    ctx: &CompileCtx,
    op: char,
    operand: &Type,
    decided: Option<Strip>,
) -> Result<(Strip, Type)> {
    let strip = match decided {
        Some(strip) => {
            if op == '?' && matches!(strip, Strip::Error) {
                bounds::check_open_member_no_error(&ctx.env, operand)?;
            }
            strip
        }
        None => Strip::of(ctx, op, operand)?,
    };
    let rtyp = strip.left(&ctx.env, operand)?;
    Ok((strip, if rtyp.is_uninhabited() { Type::Bottom } else { rtyp }))
}

/// The production `?` and `$` share: a bottom or a kept value passes
/// through; a stripped one is a bottom, and a fresh one goes to `sink`.
fn strip_production<'a>(
    strip: Strip,
    tv: &'a TagValue,
    resident: &'a mut TagValue,
    sink: impl FnOnce(&Value),
) -> &'a TagValue {
    if tv.tag().is_bottom() || !tv.with_value(|v| strip.strips(v)) {
        return tv;
    }
    if tv.tag().is_fired() {
        tv.with_value(sink)
    }
    // the bottom keeps the input's tag
    resident.set_bottom_as(tv.tag())
}

/// The payload a `?` raises for a null operand: `NullError` naming the
/// operand.
pub(crate) fn null_error(spec: &Expr) -> Value {
    let operand = match &spec.kind {
        ExprKind::Qop { arg, written } => {
            format_compact!("{}", written.as_ref().unwrap_or(arg))
        }
        _ => format_compact!("{spec}"),
    };
    rep::make_variant(NULL_ERR_TAG.clone(), [Value::from(operand)])
}

/// Where a swallowed error or a failed operator reports itself, in both
/// engines: the origin (`in file ..`), then the position.
pub fn diagnostic_site(spec: &Expr) -> ArcStr {
    format_compact!("{} at {}", spec.ori, spec.pos).as_str().into()
}

/// What a handler-less `?` at `site` reports for the error payload `e`.
/// When `e` is already an error chain link, report its own site and
/// unwrapped error payload rather than the outer chain struct.
pub(crate) fn unhandled_msg(site: &str, e: &Value) -> ArcStr {
    match chain_site_and_error(e) {
        Some((chain_site, payload)) => format_compact!(
            "unhandled error {chain_site} {}",
            crate::typ::Naked(&payload)
        )
        .as_str()
        .into(),
        None => format_compact!("unhandled error {site} {}", crate::typ::Naked(e))
            .as_str()
            .into(),
    }
}

/// An error nothing handles, or a hot operator's failure: logged from
/// the calling module, so the log tells the engines apart, under
/// [`crate::FAILURE_TARGET`], which an embedder routes (the shell shows
/// it on stderr).
macro_rules! report_failure {
    ($msg:expr) => {{
        let msg: &str = $msg;
        log::error!(target: $crate::FAILURE_TARGET, "{msg}");
    }};
}
pub(crate) use report_failure;

/// A select no arm matched, which exhaustiveness makes a hole in the
/// check: reported as a failure, and under GRAPHIX_ABORT_ON_NO_MATCH (the
/// fuzzer's children) the process aborts, so the hole is a finding.
pub(crate) fn report_coverage_hole(what: &dyn fmt::Display) {
    report_failure!(&format_compact!("{what}: a coverage hole in the check"));
    if crate::dbgenv::graphix_abort_on_no_match() {
        std::process::abort()
    }
}

/// A `$` at `site` dropping the error payload `e`, logged from the
/// calling module under [`crate::DROPPED_TARGET`].
macro_rules! report_ignored {
    ($site:expr, $e:expr) => {
        log::warn!(
            target: $crate::DROPPED_TARGET,
            "ignored error {} {}",
            $site,
            $crate::typ::Naked($e)
        )
    };
}
pub(crate) use report_ignored;

/// Deliver a `?`'s raw error payload `e`, a value of `raised`, to
/// `handler` on behalf of the `?` at `spec` under `own_top`. The one handler path, shared by
/// `Qop::update` and the fused kernel's delivery drain. The error is
/// stored as any write is: a same-top delivery lands in this cycle's
/// event, a cross-top one or a second one this cycle goes through
/// `rt.set_var`.
pub(crate) fn deliver_error(
    ctx: &mut ExecCtx<'_>,
    handler: &ErrorHandler,
    own_top: ExprId,
    spec: &Expr,
    raised: &Type,
    values: &SiteValues,
    e: Value,
) {
    let (id, handler_top) = handler.id();
    let e = values.wrap_error(&ctx.env, raised, spec, e);
    let v = Value::Error(e.into());
    if handler_top != own_top || ctx.event.variables.contains_key(&id) {
        ctx.rt.set_var(id, v)
    } else {
        ctx.deliver(id, TagValue::fired(v), Notify::Walk)
    }
}

/// What the errors of `t` carry, the union of their payloads, or `None`
/// when `t` holds no error.
fn raised_payload(env: &Env, t: &Type) -> Result<Option<Type>> {
    fn walk(
        env: &Env,
        t: &Type,
        payloads: &mut Vec<Type>,
        seen: &mut AHashSet<Type>,
    ) -> Result<()> {
        crate::stack::ensure_sufficient(|| {
            t.with_deref(|t| match t {
                None => Ok(()),
                Some(t @ Type::Ref(_)) => {
                    if !seen.insert(t.clone()) {
                        return Ok(());
                    }
                    walk(env, &t.lookup_ref_peek(env)?, payloads, seen)
                }
                Some(Type::App(c, x)) => {
                    let filled = c.with_deref(|c| match c {
                        None | Some(Type::TVar(_)) => None,
                        Some(c) => c.fill_hole(x),
                    });
                    match filled {
                        Some(body) => walk(env, &body, payloads, seen),
                        None => Ok(()),
                    }
                }
                Some(Type::Set(ts)) => {
                    ts.iter().try_for_each(|t| walk(env, t, payloads, seen))
                }
                Some(Type::Error(payload)) => Ok(payloads.push(
                    payload
                        .with_deref(|t| t.cloned())
                        .unwrap_or_else(|| (**payload).clone()),
                )),
                Some(Type::Primitive(p)) if p.contains(Typ::Error) => {
                    Ok(payloads.push(Type::Any))
                }
                Some(_) => Ok(()),
            })
        })
    }
    let mut payloads: LPooled<Vec<Type>> = LPooled::take();
    let mut seen: LPooled<AHashSet<Type>> = LPooled::take();
    walk(env, t, &mut payloads, &mut seen)?;
    Ok(match payloads.len() {
        0 => None,
        1 => payloads.pop(),
        _ => Some(Type::Set(GcSlice::from_iter(payloads.drain(..)))),
    })
}

/// The error type of the chains `raised` raises when it raises nothing
/// else.
fn raised_chain(env: &Env, raised: &Type) -> Result<Option<Type>> {
    match raised_payload(env, raised)? {
        Some(payload) => payload.chain_error_type(env),
        None => Ok(None),
    }
}

/// A fused handler-ful `?` site: what the kernel's delivery drain needs
/// to run [`deliver_error`] for an error raised there.
#[derive(Debug)]
pub struct QopSite {
    pub(crate) handler: ErrorHandler,
    pub own_top: ExprId,
    pub spec: Arc<Expr>,
    /// What the site raises: the operand's type, or `NullError`'s.
    pub raised: KernelType,
    pub(crate) values: SiteValues,
}

/// Where a `?` or `$` sends what it strips.
#[derive(Debug)]
pub(crate) enum QopMode {
    /// `?`: to the handler covering it, else logged as unhandled.
    Raise {
        handler: Option<ErrorHandler>,
        top_id: ExprId,
        flags: BitFlags<CFlag>,
        values: SiteValues,
    },
    /// `$`: an error logged as ignored, a null dropped.
    Ignore,
}

impl QopMode {
    fn raise(
        handler: Option<ErrorHandler>,
        top_id: ExprId,
        flags: BitFlags<CFlag>,
    ) -> Self {
        Self::Raise { handler, top_id, flags, values: SiteValues::default() }
    }

    fn decode(buf: &mut &[u8]) -> Result<Self, PackError> {
        if !bool::decode(buf)? {
            return Ok(Self::Ignore);
        }
        let handler = match bool::decode(buf)? {
            true => Some(image::handler_decode(buf)?),
            false => None,
        };
        let top_id = ExprId::decode(buf)?;
        let flags = image::flags_decode(buf)?;
        Ok(Self::raise(handler, top_id, flags))
    }

    fn encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        let Self::Raise { handler, top_id, flags, .. } = self else {
            return false.encode(buf);
        };
        true.encode(buf)?;
        handler.is_some().encode(buf)?;
        if let Some(h) = handler {
            image::handler_encode(h, buf)?;
        }
        top_id.encode(buf)?;
        image::flags_encode(*flags, buf)
    }
}

/// `?` and `$`: the operand less what `strip` takes, which goes where
/// `mode` says.
#[derive(Debug)]
pub struct Qop {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub n: Node,
    pub(crate) strip: Strip,
    pub(crate) mode: QopMode,
    /// What a raise carries ([`Self::raised_typ`]).
    raised: Type,
    /// An instance whose strip its definition decided.
    of_definition: bool,
    resident: TagValue,
}

impl Qop {
    fn with(spec: Arc<Expr>, typ: Type, n: Node, strip: Strip, mode: QopMode) -> Node {
        let raised = Self::raised_typ(strip, &n);
        Node::new(Self {
            spec,
            typ,
            n,
            strip,
            mode,
            raised,
            of_definition: false,
            resident: TagValue::phantom(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = decode_node(ctx, buf)?;
        let strip = Strip::decode(buf)?;
        let mode = QopMode::decode(buf)?;
        Ok(Self::with(spec, typ, n, strip, mode))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        e: &Expr,
    ) -> Result<Node> {
        let n = compile(ctx, flags, e.clone(), scope, top_id)?;
        let mode = match spec.kind {
            ExprKind::OrNever(_) => QopMode::Ignore,
            _ => QopMode::raise(scope.dynamic.handler(), top_id, flags),
        };
        let typ = Type::empty_tvar();
        let strip = Strip::Error;
        Ok(Self::with(spec, typ, n, strip, mode))
    }

    pub(crate) fn check_unhandled(
        env: &Env,
        flags: BitFlags<CFlag>,
        spec: &Expr,
        raised: impl fmt::Display,
    ) -> Result<()> {
        if flags.contains(CFlag::WarnUnhandled) {
            match spec.kind {
                ExprKind::Rethrow(_) => env.warn(
                    flags,
                    spec,
                    spec.pos,
                    spec.end.0,
                    format_args!("error raised inside seq will not be caught"),
                )?,
                _ => env.warn(
                    flags,
                    spec,
                    spec.pos,
                    spec.end.0,
                    format_args!("{raised} will not be caught"),
                )?,
            }
        }
        Ok(())
    }

    /// Whether a stripped value is raised (`?`), not ignored (`$`).
    pub(crate) fn raises(&self) -> bool {
        matches!(self.mode, QopMode::Raise { .. })
    }

    /// The handler a raise here goes to, an event, not the log.
    pub(crate) fn handler(&self) -> Option<&ErrorHandler> {
        match &self.mode {
            QopMode::Raise { handler, .. } => handler.as_ref(),
            QopMode::Ignore => None,
        }
    }

    /// Take off what a check by bounds says goes from an operand of the
    /// type `t`, where `t` is decided enough to say.
    fn strip_of(&mut self, env: &Env, t: &Type) -> Result<()> {
        if let Some(strip) = Strip::by_bounds(env, t, self.raises())? {
            self.strip = strip;
            self.raised = Self::raised_typ(self.strip, &self.n)
        }
        Ok(())
    }

    /// The type of what a raise here carries.
    fn raised_typ(strip: Strip, n: &Node) -> Type {
        match strip {
            Strip::Error => n.typ().clone(),
            Strip::Null => NULL_ERR.clone(),
        }
    }

    /// The handler a raise here goes to and the top this node lives under.
    pub(crate) fn raise_site(&self) -> Option<(&ErrorHandler, ExprId)> {
        match &self.mode {
            QopMode::Raise { handler: Some(h), top_id, .. } => Some((h, *top_id)),
            _ => None,
        }
    }
}

impl Qop {
    /// Why the `$` or `?` has no value: its operand is an error, or a
    /// null it strips, or has none itself.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        if explain::valued(&self.resident) {
            return;
        }
        let operand = self.n.standing().filter(|tv| explain::valued(tv));
        let stripped = operand.map(|tv| tv.value_cloned()).filter(|v| match self.strip {
            Strip::Error => matches!(v, Value::Error(_)),
            Strip::Null => matches!(v, Value::Null),
        });
        match stripped {
            None => cx.explain(&self.n, out),
            Some(value) => {
                let raised = matches!(self.mode, QopMode::Raise { .. });
                let note = Note::Dropped { value, raised };
                out.push(Because::Of { spec: self.spec.clone(), note, parts: Vec::new() })
            }
        }
    }
}

impl Update for Qop {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.n)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.n)
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.n, self.n.typecheck1(ctx))?;
        // an operand the check decided after this node was checked says
        // what goes only now
        if !self.of_definition && !matches!(self.spec.kind, ExprKind::Rethrow(_)) {
            let t = self.n.typ().clone();
            wrap!(self, self.strip_of(&ctx.env, &t))?
        }
        Ok(())
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Qop, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.n.image_encode(buf)?;
        self.strip.encode(buf)?;
        self.mode.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.n.update(ctx);
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        let (spec, mode, raised) = (&self.spec, &self.mode, &self.raised);
        strip_production(self.strip, tv, &mut self.resident, |v| match mode {
            QopMode::Raise { handler, top_id, values, .. } => {
                let e = match v {
                    Value::Error(e) => (**e).clone(),
                    _ => values.null_error(spec),
                };
                match handler {
                    Some(handler) => {
                        handler.raise(ctx);
                        deliver_error(ctx, handler, *top_id, spec, raised, values, e);
                    }
                    None => report_failure!(&unhandled_msg(&diagnostic_site(spec), &e)),
                }
            }
            QopMode::Ignore => {
                // a null is not a failure
                if let Value::Error(e) = v {
                    report_ignored!(&diagnostic_site(spec), e)
                }
            }
        })
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.n], ctx)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.n, self.n.typecheck0(ctx))?;
        // warned once, at the definition's check: an instance compiles
        // under its call site's handlers, which raise_throws judges
        if let QopMode::Raise { handler: None, flags, .. } = &self.mode {
            match self.spec.kind {
                // a seq's rethrow raises only what its run raised, which
                // is known once the check ends
                ExprKind::Rethrow(_) => ctx.pending_names.push(crate::Pending::Raise {
                    raised: self.n.typ().clone(),
                    at: (*self.spec).clone(),
                    callee: None,
                    flags: *flags,
                }),
                _ => Self::check_unhandled(
                    &ctx.env,
                    *flags,
                    &self.spec,
                    "error raised by ?",
                )?,
            }
        }
        wrap!(self, self.check_by_bounds(ctx))
    }

    /// The strip is the definition's, over the operand as the definition
    /// sees it: an instance that gives a variable an error takes off what
    /// every instance does. The raise joined into the handler's bind is
    /// state: an instance computes it too.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut super::lambda::InstanceTypes,
    ) -> Result<()> {
        let row = types.settle(ctx, &self.spec, &self.typ)?;
        let seen = types.definitions(self.n.spec().id).cloned();
        let decided = match &seen {
            Some(t) => Strip::by_bounds(&ctx.env, t, self.raises())?,
            None => None,
        };
        self.of_definition = decided.is_some();
        wrap!(self.n, self.n.typecheck0_instance(ctx, types))?;
        // a handler nothing raises to takes its type from what it is used
        // as, which need hold no error: there is none to pass on
        if matches!(self.spec.kind, ExprKind::Rethrow(_))
            && !bounds::strips_errors(&ctx.env, self.n.typ())?
        {
            return Ok(());
        }
        let op = if self.raises() { '?' } else { '$' };
        if op == '?'
            && matches!(decided, Some(Strip::Error))
            && let Some(t) = &seen
        {
            wrap!(self, bounds::check_open_member_no_error(&ctx.env, t))?;
        }
        let (strip, left) = wrap!(self, strip_typ(ctx, op, self.n.typ(), decided))?;
        self.strip = strip;
        self.raised = Self::raised_typ(strip, &self.n);
        // where the definition's check left this node no row, its type is
        // what the strip leaves of the operand
        if !row && !bounds::take(&self.typ, &left) {
            bailat!(self.spec, "BUG: a strip's result took no row")
        }
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Qop(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        let sink = match (&self.mode, self.strip) {
            (QopMode::Ignore, Strip::Error) => QopSink::Log {
                site: cx.interned_str(&diagnostic_site(&self.spec))?,
                unhandled: false,
            },
            (QopMode::Ignore, Strip::Null) => QopSink::DropNull,
            (QopMode::Raise { handler: None, .. }, Strip::Error) => QopSink::Log {
                site: cx.interned_str(&diagnostic_site(&self.spec))?,
                unhandled: true,
            },
            (QopMode::Raise { handler: None, .. }, Strip::Null) => {
                let e = null_error(&self.spec);
                let msg = unhandled_msg(&diagnostic_site(&self.spec), &e);
                QopSink::UnhandledNull(cx.interned_str(&msg)?)
            }
            (QopMode::Raise { handler: Some(handler), top_id, .. }, strip) => {
                let site = cx.interned_qop_site(QopSite {
                    handler: handler.clone(),
                    own_top: *top_id,
                    spec: self.spec.clone(),
                    raised: KernelType::new(&self.raised),
                    values: SiteValues::default(),
                })?;
                match strip {
                    Strip::Error => QopSink::Deliver(site),
                    Strip::Null => QopSink::DeliverNull(site),
                }
            }
        };
        emit_qop_node(cx, &self.n, &self.typ, sink)
    }
}

#[derive(Debug)]
enum GuardState {
    Sleeping,
    /// Entered under this handler generation; before a fired production
    /// has passed, a standing value is the previous run's answer. `owed`:
    /// a fire arrived while nested catches drained, passed once they have.
    Running {
        generation: (u64, u64),
        passed: bool,
        owed: bool,
    },
    Failed,
}

#[derive(Debug)]
pub struct SeqGuard {
    spec: Arc<Expr>,
    pub(crate) n: Node,
    handler: ErrorHandler,
    /// The machine's handler: an `abort(..)` fails the run there, and a
    /// try-body arm's nearest handler is its jump.
    machine: ErrorHandler,
    state: GuardState,
    /// It guards a call, not a nested seq: the call is issued as a fresh
    /// frame, everything it reads delivered.
    call: bool,
    resident: TagValue,
    /// The top-level expression owning this guard.
    top_id: ExprId,
    /// The boundary this guard polls its handlers from.
    polled: Option<BoundaryRef>,
    /// Shared poller activity state for passed-poller wakeups.
    poller_state: Arc<AtomicU8>,
    /// Last cycle this guard finished updating.
    read: ReadStamp,
}

impl SeqGuard {
    fn set_poller_state(&self, state: PollerState) {
        self.poller_state.store(state as u8, Ordering::Relaxed);
    }

    fn with(
        spec: Arc<Expr>,
        n: Node,
        handler: ErrorHandler,
        machine: ErrorHandler,
        top_id: ExprId,
        polled: Option<BoundaryRef>,
    ) -> Node {
        let poller_state = Arc::new(AtomicU8::new(PollerState::Idle as u8));
        let read = ReadStamp::default();
        handler.polled_by_guard_at(top_id, &polled, &poller_state, Some(&read));
        let call = matches!(&spec.kind, ExprKind::SeqGuard(e)
            if matches!(e.kind, ExprKind::Apply(_)));
        Node::new(Self {
            spec,
            n,
            handler,
            machine,
            state: GuardState::Sleeping,
            call,
            resident: TagValue::phantom(),
            top_id,
            polled,
            poller_state,
            read,
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let n = decode_node(ctx, buf)?;
        let handler = image::handler_decode(buf)?;
        let machine = image::handler_decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let polled = ctx.boundary.clone();
        Ok(Self::with(spec, n, handler, machine, top_id, polled))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        e: &Expr,
    ) -> Result<Node> {
        let handler =
            scope.dynamic.handler().ok_or_else(|| anyhow!("BUG: seq handler"))?;
        let machine = handler.machine().ok_or_else(|| anyhow!("BUG: seq machine"))?;
        let n = compile(ctx, flags, e.clone(), scope, top_id)?;
        let polled = ctx.boundary.clone();
        Ok(Self::with(spec, n, handler, machine, top_id, polled))
    }

    fn update_inner(&mut self, ctx: &mut ExecCtx<'_>) {
        let current = (self.handler.generation(), self.machine.generation());
        let (generation, passed, owed, issue) = match self.state {
            GuardState::Sleeping if self.machine.aborted_in(ctx.rt.cycle()) => {
                self.state = GuardState::Failed;
                self.set_poller_state(PollerState::Idle);
                let _ = self.resident.set_bottom(true);
                return;
            }
            GuardState::Sleeping => {
                self.state = GuardState::Running {
                    generation: current,
                    passed: false,
                    owed: false,
                };
                self.set_poller_state(PollerState::Running);
                (current, false, false, self.call)
            }
            GuardState::Running { generation, passed, owed } => {
                (generation, passed, owed, false)
            }
            GuardState::Failed => {
                if self.handler.has_nested_errors() {
                    let _ = self.n.update(ctx);
                }
                let _ = self.resident.ride();
                return;
            }
        };
        if generation == current || self.handler.has_nested_errors() {
            let n = &mut self.n;
            let frame = issue.then(|| FreshFrame::open(ctx, |r| n.refs(r)));
            let value = n.update(ctx);
            if let Some(frame) = frame {
                frame.close(ctx)
            }
            if generation == (self.handler.generation(), self.machine.generation()) {
                if self.handler.has_nested_errors() {
                    if value.tag().is_bottom() {
                        self.state =
                            GuardState::Running { generation, passed, owed: false };
                        self.poller_state
                            .store(PollerState::Running as u8, Ordering::Relaxed);
                        if passed {
                            let _ = self.resident.set(value.clone());
                        } else {
                            let _ = self.resident.ride();
                        }
                        return;
                    } else if value.is_fired() {
                        self.state =
                            GuardState::Running { generation, passed, owed: true };
                        self.poller_state
                            .store(PollerState::Owed as u8, Ordering::Relaxed);
                        let _ = self.resident.ride();
                        return;
                    } else if passed && !owed {
                        let _ = self.resident.set(value.clone());
                        return;
                    } else {
                        let _ = self.resident.ride();
                        return;
                    }
                } else if value.tag().is_bottom() {
                    self.state = GuardState::Running { generation, passed, owed: false };
                    self.poller_state
                        .store(PollerState::Running as u8, Ordering::Relaxed);
                    let _ = self.resident.set(value.clone());
                    return;
                } else if value.is_fired() || owed {
                    self.state =
                        GuardState::Running { generation, passed: true, owed: false };
                    self.poller_state
                        .store(PollerState::Running as u8, Ordering::Relaxed);
                    let tag = if value.is_fired() { value.tag() } else { Tag::FIRED };
                    let _ =
                        self.resident.set(TagValue::tagged(value.value_cloned(), tag));
                    return;
                } else if passed {
                    let _ = self.resident.set(value.clone());
                    return;
                } else {
                    let _ = self.resident.set_bottom(false);
                    return;
                }
            }
        }
        if generation != (self.handler.generation(), self.machine.generation()) {
            self.state = GuardState::Failed;
            self.set_poller_state(PollerState::Idle);
        }
        let _ = self.resident.set_bottom(true);
    }
}

impl Update for SeqGuard {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.n)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.n)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.set_poller_state(PollerState::Idle);
        self.handler.unpolled_by_guard(&self.polled, &self.poller_state);
        self.n.delete(ctx)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::SeqGuard, buf);
        self.spec.encode(buf)?;
        self.n.image_encode(buf)?;
        image::handler_encode(&self.handler, buf)?;
        image::handler_encode(&self.machine, buf)?;
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let cycle = ctx.rt.cycle();
        self.update_inner(ctx);
        self.read.read(cycle);
        &self.resident
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.state = GuardState::Sleeping;
        self.resident = TagValue::phantom();
        self.set_poller_state(PollerState::Idle);
        self.n.sleep(ctx);
    }

    super::typed_by_row!(children);

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        self.n.typ()
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::SeqGuard(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fuse(&mut self.n, ctx)?;
        Ok(None)
    }
}

/// A seq's `abort(..)` event, placed before the machine's select: a
/// fired production fails the run in the cycle it fires, so no guard
/// under the machine passes a completion that cycle. A block updates its
/// catches after their covered children, which is too late for that.
#[derive(Debug)]
pub struct SeqAbort {
    spec: Arc<Expr>,
    pub(crate) n: Node,
    machine: ErrorHandler,
}

impl SeqAbort {
    fn with(spec: Arc<Expr>, n: Node, machine: ErrorHandler) -> Node {
        Node::new(Self { spec, n, machine })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let n = decode_node(ctx, buf)?;
        let machine = image::handler_decode(buf)?;
        Ok(Self::with(spec, n, machine))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        e: &Expr,
    ) -> Result<Node> {
        let machine = scope
            .dynamic
            .handler()
            .and_then(|h| h.machine())
            .ok_or_else(|| anyhow!("BUG: seq machine"))?;
        let n = compile(ctx, flags, e.clone(), scope, top_id)?;
        Ok(Self::with(spec, n, machine))
    }
}

impl Update for SeqAbort {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.n)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.n)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::SeqAbort, buf);
        self.spec.encode(buf)?;
        self.n.image_encode(buf)?;
        image::handler_encode(&self.machine, buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if self.n.update(ctx).is_fired() {
            self.machine.abort(ctx);
        }
        TagValue::phantom_ref()
    }

    super::typed_by_row!(children);

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::SeqAbort(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fuse(&mut self.n, ctx)?;
        Ok(None)
    }
}

impl Catch {
    /// The error bind, then a `try` arm's capture cell.
    fn bind_ids(&self) -> impl Iterator<Item = BindId> + use<> {
        let capture = self.action.as_ref().and_then(|a| a.capture());
        std::iter::once(self.bind_id).chain(capture)
    }

    /// What the check left the error binds ([`super::lambda::DefTable`]),
    /// in [`Self::bind_ids`] order.
    pub(crate) fn aux_types(&self, env: &Env) -> Box<[Type]> {
        self.bind_ids()
            .map(|id| env.by_id.get(&id).map_or(Type::Bottom, |b| b.typ.clone()))
            .collect()
    }

    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.handler, child(&mut self.handler, ctx))?;
        // a handler that reads the error was checked at the bind's type; a
        // handler that ignores it (the REPL's tail catch) takes any raise
        let mut refs = Refs::default();
        self.handler.refs(&mut refs);
        if refs.is_refed(self.bind_id) {
            self.own_handler.seal();
        }
        if check && let Some(flags) = self.unused_warning.take() {
            let reads = refs.is_refed(self.bind_id) || {
                // One registration is the catch's delivery slot. Further registrations
                // read its binder, including those in checked definition bodies.
                let mut registrations = 0;
                ctx.pending_refs.iter().any(|((id, _), count)| {
                    if *id == self.bind_id {
                        registrations += count;
                    }
                    registrations > 1
                })
            };
            if !reads {
                let ExprKind::Catch(c) = &self.spec.kind else { unreachable!() };
                ctx.env.warn(
                    flags,
                    &self.spec,
                    c.bind.pos_or(self.spec.pos),
                    self.spec.end.0,
                    format_args!(
                        "catch handler never reads its error; sample the error binder (`e ~ value`)"
                    ),
                )?;
            } else if flags.contains(CFlag::WarnUnhandled)
                && self.written().is_none()
                && let Ok(binder) = self.binder(ctx)
            {
                if let Type::TVar(tv) = &binder {
                    bounds::with(|s| s.track(tv));
                }
                crate::defer_silent_catch(ctx, binder, self.spec.clone(), flags);
            }
        }
        let Some(abort) = &mut self.action else { return Ok(()) };
        wrap!(abort.node, child(&mut abort.node, ctx))?;
        if let Some(manual) = abort.manual_mut() {
            wrap!(manual, child(manual, ctx))?;
        }
        // the capture cell's type is the union of every covering
        // handler's throws
        if let Some(cap) = abort.capture() {
            let etyp = self.binder(ctx)?;
            let bind = ctx
                .env
                .by_id
                .get(&cap)
                .ok_or_else(|| anyhow!("BUG: seq capture cell vanished"))?;
            if self.written().is_none() && !matches!(&bind.typ, Type::TVar(_)) {
                bail!("BUG: seq capture cell is not a cell")
            }
            return bind.typ.check_contains(&ctx.env, &etyp);
        }
        Ok(())
    }
}

impl Qop {
    /// The refusal of a raise that a sealed catch, whose handler was
    /// checked before it, cannot take: one naming the annotation where the
    /// catch saw no error.
    fn unfit(&self, env: &Env, handler: &Type, e: anyhow::Error) -> anyhow::Error {
        if !self.handler().is_some_and(|h| h.sealed()) {
            return e;
        }
        let raised = || {
            let t = self.n.typ().with_deref(|t| t.cloned())?;
            if matches!(self.spec.kind, ExprKind::Rethrow(_)) {
                return Some(t);
            }
            let payloads = bounds::strip_payloads(env, &t).ok()?;
            let chain = Type::err_chain(bounds::union_of(payloads));
            Some(Type::Error(Gc::new(chain)))
        };
        let nothing = handler.with_deref(|t| matches!(t, Some(Type::Bottom)));
        format_with_flags(PrintFlag::DerefTVars, || match raised() {
            Some(etyp) if nothing => anyhow!(
                "this error reaches a catch that saw no error when it was checked: \
                 annotate the catch with the errors it takes, `catch(e: {etyp})`"
            ),
            _ => anyhow!(
                "this error reaches a catch whose handler was checked to take {handler}: {e}"
            ),
        })
    }

    /// The check by bounds: the operand less its errors, or its null,
    /// where its type is decided enough to say which; else the strip
    /// waits for it. What a `?` raises reaches the handler as a chain over
    /// the payloads of the errors taken off.
    fn check_by_bounds(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let env = &ctx.env;
        let handler = self.handler().and_then(|h| handler_target_type(env, h));
        let sealed = self.handler().is_some_and(|h| h.sealed());
        if matches!(self.spec.kind, ExprKind::Rethrow(_)) {
            return match handler {
                Some(h) => h
                    .check_contains(env, self.n.typ())
                    .map_err(|e| self.unfit(env, &h, e)),
                None => Ok(()),
            };
        }
        if let Type::TVar(tv) = &self.typ {
            bounds::with(|s| s.track(tv));
        }
        let payload = match self.raises() {
            false => None,
            // XCR gemini for gemini: [bug/high] `Qop::check_by_bounds` calls
            // `bounds::raised_payload` to reuse an earlier `?` site's payload cell even
            // when the enclosing `catch` is annotated (sealed). Inside `catch(e:
            // [Error<ErrChain<`A>>, Error<ErrChain<`B>>])`, the first `?` puts
            // `Error<ErrChain<'_p>>` into `e`'s lower bounds and the second `?` reuses
            // `'_p`, unifying both raises into `Error<ErrChain<[`A, `B]>>`, which fails
            // against the written union even though the same two raises through helper
            // calls (`join_raised`) pass as `design/catch.md` specifies. Skip
            // `bounds::raised_payload` when `self.handler()` is sealed so each `?`
            // under an annotated `catch` gets its own payload cell checked
            // independently against the written catch type. probe:
            // design/review-2026-12-12/repro/c-error-op-union-catch-qop.gx
            // (c-error-op-07)
            // 2026-12-14 gemini: Qop::check_by_bounds handles union-annotated catch
            // across multiple ? sites; pin
            // lang::cr_w2b::c_error_op_07_union_annotated_catch_two_qop_sites
            true => match (!sealed)
                .then(|| handler.as_ref().and_then(|h| bounds::raised_payload(env, h)))
                .flatten()
            {
                Some(payload) => Some(payload),
                None => {
                    let payload = Type::empty_tvar();
                    if let Some(h) = &handler {
                        let chain =
                            Type::Error(Gc::new(Type::err_chain(payload.clone())));
                        h.check_contains(env, &chain)
                            .map_err(|e| self.unfit(env, h, e))?
                    }
                    Some(payload)
                }
            },
        };
        match self.n.typ().with_deref(|t| t.cloned()) {
            Some(t) if bounds::strippable(env, &t, payload.is_some())? => {
                self.strip_of(env, &t)?;
                let (left, payloads) = bounds::strip(env, &t, payload.is_some())?;
                for (p, to) in
                    payloads.iter().flat_map(|p| payload.iter().map(move |to| (p, to)))
                {
                    to.check_contains(env, p).map_err(|e| match &handler {
                        Some(h) => self.unfit(env, h, e),
                        None => e,
                    })?
                }
                self.typ.check_contains(env, &left)
            }
            _ => {
                let (operand, out) = (self.n.typ().clone(), self.typ.clone());
                super::solving(|s| s.hold_strip(operand, out, payload));
                Ok(())
            }
        }
    }
}

impl SeqGuard {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
    ) -> Result<()> {
        child(&mut self.n, ctx)
    }
}

impl SeqAbort {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
    ) -> Result<()> {
        child(&mut self.n, ctx)
    }
}

/// A catch a builtin puts over a function it calls (a request handler):
/// it tells the builtin when the function raised, and passes each error
/// on to the handler covering the builtin, or logs it where none does.
#[derive(Debug)]
pub struct ErrorRelay {
    handler: ErrorHandler,
    receipts: Receipts,
}

/// The receipt of a handler's raises by the catch that reads them: each
/// raise's error arrives in raise order, one a cycle, and is taken once;
/// one whose raise was given up (the catch asleep or gone) is passed over
/// when it arrives. Aborts are not raises.
#[derive(Debug, Default)]
struct Receipts {
    /// Deliveries arrived, taken or passed over.
    arrived: u64,
    /// Raises were given up at a sleep and the catch has not woken since.
    gave_up: bool,
    /// Raises acknowledged to the enclosing handlers: taken, or given up.
    acked: u64,
    /// The cycle a delivery arrived in: a later raise that cycle arrives
    /// the next.
    last_cycle: Option<u64>,
}

/// What a catch makes of the delivery to its variable this cycle.
enum Receipt {
    Nothing,
    /// The error of a raise not given up.
    Taken(Value),
    /// A delivery no raise left to take (its raise was given up), as the
    /// handler sees it: standing, moved ([`Tag::moved`]).
    Passed(TagValue),
}

impl Receipts {
    /// This cycle's delivery of `handler`'s raises.
    fn take(&mut self, ctx: &mut ExecCtx<'_>, handler: &ErrorHandler) -> Receipt {
        let (bind_id, _) = handler.id();
        let cycle = ctx.rt.cycle();
        if std::mem::take(&mut self.gave_up) {
            self.landed_asleep(ctx, handler, &bind_id);
        }
        // a catch updated twice in one cycle would read its delivery twice
        let tv = match read_var(ctx, &bind_id) {
            Some(VarRead::Delivered(tv))
                if self.last_cycle != Some(cycle) && tv.tag().is_fired() =>
            {
                tv
            }
            _ => return Receipt::Nothing,
        };
        let passed = || {
            let mut standing = tv.clone();
            standing.retag(Tag::MOVED);
            Receipt::Passed(standing)
        };
        if self.arrived >= handler.raised() {
            return passed();
        }
        self.last_cycle = Some(cycle);
        self.arrived += 1;
        if self.arrived <= self.acked {
            return passed();
        }
        self.acked += 1;
        let v = tv.value_cloned();
        handler.handled(ctx);
        Receipt::Taken(v)
    }

    /// At the wake, count as arrived the given-up deliveries that landed
    /// while the catch slept, unread: those owed less those still on their
    /// way (queued, or delivered this cycle), ahead of the deliveries of the
    /// raises made since.
    fn landed_asleep(&mut self, ctx: &ExecCtx<'_>, handler: &ErrorHandler, id: &BindId) {
        let owed = self.acked - self.arrived;
        let now = matches!(read_var(ctx, id), Some(VarRead::Delivered(tv)) if tv.tag().is_fired());
        let coming = ctx.rt.waiting_writes(id) as u64 + now as u64;
        let since = handler.raised() - self.acked;
        self.arrived += owed - owed.min(coming.saturating_sub(since));
    }

    /// Acknowledge every raise not taken yet, so no enclosing handler
    /// waits on them; their deliveries are passed over.
    fn give_up(&mut self, ctx: &mut ExecCtx<'_>, handler: &ErrorHandler) {
        self.gave_up = true;
        while self.acked < handler.raised() {
            self.acked += 1;
            handler.handled(ctx);
        }
    }

    /// Every raise to `handler` is acknowledged.
    fn settled(&self, handler: &ErrorHandler) -> bool {
        self.acked == handler.raised()
    }
}

impl ErrorRelay {
    fn with(handler: ErrorHandler) -> Self {
        Self { handler, receipts: Receipts::default() }
    }

    fn make(
        ctx: &mut CompileCtx,
        scope: &Scope,
        top_id: ExprId,
        runtime: bool,
    ) -> (Self, Scope) {
        let typ = if runtime { Type::Any } else { Type::empty_tvar() };
        let lexical = scope.append_block("ca", top_id.inner()).lexical;
        let bind_id = ctx
            .env
            .bind_variable(
                &lexical,
                "e",
                typ,
                Default::default(),
                crate::node::genn::SYNTHETIC.clone(),
            )
            .id;
        ctx.record_ref(bind_id, top_id);
        let covered = scope.with_catch((bind_id, top_id), HandlerKind::Catch);
        let handler = covered.dynamic.handler().unwrap();
        if runtime {
            handler.seal();
        }
        (Self::with(handler), covered)
    }

    /// The relay, and the scope the function it covers compiles under.
    pub fn new(ctx: &mut CompileCtx, scope: &Scope, top_id: ExprId) -> (Self, Scope) {
        Self::make(ctx, scope, top_id, false)
    }

    /// Like [`Self::new`], for a request relay built at runtime outside any
    /// compile task: its catch bind is sealed to `Any` so later compile tasks
    /// checking raises against it never mutate a foreign type cell.
    pub fn new_runtime(
        ctx: &mut CompileCtx,
        scope: &Scope,
        top_id: ExprId,
    ) -> (Self, Scope) {
        Self::make(ctx, scope, top_id, true)
    }

    /// The error the function raised this cycle, which also goes on.
    pub fn update(&mut self, ctx: &mut ExecCtx<'_>) -> Option<Value> {
        let Receipt::Taken(e) = self.receipts.take(ctx, &self.handler) else {
            return None;
        };
        if let Some(parent) = self.handler.parent().handler() {
            parent.raise(ctx);
            let (id, _) = parent.id();
            ctx.rt.set_var(id, e.clone())
        }
        Some(e)
    }

    /// Raises in flight when the function sleeps or is deleted are
    /// acknowledged, so no enclosing handler waits on them.
    pub fn give_up_in_flight(&mut self, ctx: &mut ExecCtx<'_>) {
        self.receipts.give_up(ctx, &self.handler)
    }

    pub fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.give_up_in_flight(ctx);
        let (bind_id, top_id) = self.handler.id();
        ctx.release_var(bind_id, top_id);
        ctx.env.unbind_variable(bind_id);
    }

    pub fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        image::handler_encode(&self.handler, buf)
    }

    pub fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let handler = image::handler_decode(buf)?;
        let (bind_id, top_id) = handler.id();
        ctx.record_ref(bind_id, top_id);
        Ok(Self::with(handler))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn unhandled_msg_unwraps_chain_link_to_origin_site_and_payload() {
        let ori = Origin::new(None, expr::Source::File("inner.gx".into()), ArcStr::new());
        let pos = rep::structure([
            (literal!("column"), Value::from(9i32)),
            (literal!("line"), Value::from(4i32)),
        ]);
        let payload = rep::make_variant(literal!("Boom"), [Value::from(literal!("bad"))]);
        let chain = rep::structure([
            (literal!("cause"), Value::Null),
            (literal!("error"), payload.clone()),
            (literal!("ori"), ori.to_value()),
            (literal!("pos"), pos),
        ]);
        let msg = unhandled_msg("in file outer.gx at line: 99, column: 1", &chain);
        assert!(msg.contains("in file inner.gx"), "expected chain origin, got: {msg}");
        assert!(
            msg.contains("line: 4, column: 9"),
            "expected chain position, got: {msg}"
        );
        assert!(
            msg.contains("`Boom(\"bad\")") || msg.contains("Boom"),
            "expected unwrapped payload, got: {msg}"
        );
        assert!(
            !msg.contains("cause:"),
            "chain wrapper struct should be unwrapped, got: {msg}"
        );

        let plain = unhandled_msg("in file outer.gx at line: 99, column: 1", &payload);
        assert!(
            plain.contains("in file outer.gx at line: 99, column: 1"),
            "plain payload should keep outer site, got: {plain}"
        );

        // A struct whose ori.text is not a string is not a valid chain link.
        let bad_ori = rep::structure([
            (literal!("parent"), Value::Null),
            (literal!("source"), expr::Source::Program.to_value()),
            (literal!("text"), Value::from(42i64)),
        ]);
        let bad_chain = rep::structure([
            (literal!("cause"), Value::Null),
            (literal!("error"), payload),
            (literal!("ori"), bad_ori),
            (
                literal!("pos"),
                rep::structure([
                    (literal!("column"), Value::from(1i32)),
                    (literal!("line"), Value::from(1i32)),
                ]),
            ),
        ]);
        let fallback =
            unhandled_msg("in file outer.gx at line: 99, column: 1", &bad_chain);
        assert!(
            fallback.contains("in file outer.gx at line: 99, column: 1"),
            "malformed chain ori should fall back to outer site, got: {fallback}"
        );
    }

    #[test]
    fn strippable_defers_open_non_rigid_tvar_in_error_union() -> Result<()> {
        let _level = crate::typ::tvar::AtLevel::enter(crate::typ::tvar::Level::TOP);
        let env = Env::default();
        let open = Type::empty_tvar();
        let err_a = Type::Error(Gc::new(Type::Variant(
            literal!("A"),
            GcSlice::from_iter([]),
            Default::default(),
        )));
        let union = Type::Set(GcSlice::from_iter([open, err_a.clone()]));
        assert!(
            !bounds::strippable(&env, &union, true)?,
            "union with open non-rigid TVar lacking NoError must not be strippable eagerly for ?"
        );
        assert!(
            bounds::strippable(&env, &union, false)?,
            "union with open non-rigid TVar must remain strippable eagerly for $"
        );
        let written = {
            let _w = crate::typ::tvar::AtLevel::enter(crate::typ::tvar::Level::Written);
            crate::typ::TVar::empty_named(literal!("w"))
        };
        let written_union =
            Type::Set(GcSlice::from_iter([Type::TVar(written), err_a.clone()]));
        assert!(
            !bounds::strippable(&env, &written_union, true)?,
            "union with Level::Written TVar lacking NoError must not be strippable eagerly for ?"
        );
        // An open TVar carrying NoError (as in `Result<'r, 'e>`) stays strippable.
        let safe = crate::typ::TVar::empty_named(literal!("r"));
        safe.add_cell_constraint(Type::Bound(crate::typ::Bound::NoError));
        let safe_union = Type::Set(GcSlice::from_iter([Type::TVar(safe), err_a.clone()]));
        assert!(
            bounds::strippable(&env, &safe_union, true)?,
            "union with open TVar carrying NoError must remain strippable"
        );
        // Deferred `bounds::strip` with `raises = true` must refuse rigid/open members
        // lacking `NoError`, while `$` (`raises = false`) accepts them.
        let rigid = crate::typ::TVar::empty_named(literal!("a"));
        let _gate = rigid.open_rigid();
        let rigid_union = Type::Set(GcSlice::from_iter([Type::TVar(rigid), err_a]));
        let err = bounds::strip(&env, &rigid_union, true).expect_err(
            "bounds::strip must refuse rigid TVar without NoError when raising",
        );
        assert!(
            format!("{err:#}").contains("declare 'a: NoError"),
            "unexpected error: {err:#}"
        );
        assert!(bounds::strip(&env, &rigid_union, false).is_ok());
        Ok(())
    }

    #[test]
    fn raised_payload_expands_filled_type_app() -> Result<()> {
        let env = Env::default();
        let err_ctor = Type::Error(Gc::new(Type::Hole));
        let tag =
            Type::Variant(literal!("Boom"), GcSlice::from_iter([]), Default::default());
        let app = Type::App(Gc::new(err_ctor), Gc::new(tag.clone()));
        let payload = super::raised_payload(&env, &app)?;
        assert_eq!(payload, Some(tag));
        Ok(())
    }

    #[test]
    fn catch_image_roundtrips_scoped_written_type() -> Result<()> {
        use crate::image::{
            EncodeImage, ImageBuf, ImageDecoder, ImageEncoder, nodes::decode_node,
        };
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let top_id = ExprId::new();
        let written_ty = Type::Error(Gc::new(Type::Variant(
            literal!("E"),
            GcSlice::from_iter([]),
            Default::default(),
        )));
        let spec = Arc::new(Expr::new(
            ExprKind::Catch(Arc::new(expr::CatchExpr {
                bind: expr::Name { name: literal!("e"), at: Default::default() },
                constraint: Some(written_ty.clone()),
                handler: Arc::new(Expr::new(
                    ExprKind::Constant(Value::Null),
                    Default::default(),
                )),
                role: CatchRole::User,
            })),
            Default::default(),
        ));
        let ExprKind::Catch(c) = &spec.kind else { unreachable!() };
        let (node, _covered) = {
            let mut ctx = state.view();
            super::Catch::compile(
                &mut ctx,
                BitFlags::empty(),
                spec.clone(),
                &scope,
                top_id,
                c,
            )?
        };
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || node.image_encode(&mut buf))?;
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
        let mut slice: &[u8] = &bytes;
        let decoded = crate::image::DecodeImage::with(&mut shared.lock(), || {
            let mut ctx = state.view();
            decode_node(&mut ctx, &mut slice)
        })?;
        let catch = decoded.downcast_ref::<super::Catch>().expect("decoded Catch");
        assert_eq!(catch.written(), Some(&written_ty));
        Ok(())
    }

    #[test]
    fn seq_guard_records_read_stamp_and_roundtrips_top_id() -> Result<()> {
        use crate::image::{
            EncodeImage, ImageBuf, ImageDecoder, ImageEncoder, nodes::decode_node,
        };
        let mut state = crate::rt::GXRt::new_state()?;
        let machine_top = ExprId::new();
        let top_id = ExprId::new();
        let machine_scope =
            Scope::root().with_catch((BindId::new(), machine_top), HandlerKind::Machine);
        let inner = Expr::new(ExprKind::Constant(Value::from(7i64)), Default::default());
        let spec = Arc::new(Expr::new(
            ExprKind::SeqGuard(Arc::new(inner.clone())),
            Default::default(),
        ));
        let mut guard = {
            let mut ctx = state.view();
            super::SeqGuard::compile(
                &mut ctx,
                BitFlags::empty(),
                spec,
                &machine_scope,
                top_id,
                &inner,
            )?
        };
        {
            let mut ctx = state.view();
            let cycle = ctx.rt.cycle();
            let _ = guard.update(&mut ctx);
            let sg = guard.downcast_ref::<super::SeqGuard>().expect("SeqGuard");
            assert!(sg.read.read_in(cycle), "SeqGuard::update must stamp ReadStamp");
            assert_eq!(sg.top_id, top_id);
        }
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            guard.image_encode(&mut buf)?;
            top_id.encode(&mut buf)
        })?;
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
        let mut slice: &[u8] = &bytes;
        let (decoded, expected_top) =
            crate::image::DecodeImage::with(&mut shared.lock(), || {
                let mut ctx = state.view();
                let node = decode_node(&mut ctx, &mut slice)?;
                let expected = ExprId::decode(&mut slice)?;
                Ok::<_, PackError>((node, expected))
            })?;
        let sg = decoded.downcast_ref::<super::SeqGuard>().expect("decoded SeqGuard");
        assert_eq!(sg.top_id, expected_top);
        assert_ne!(sg.top_id, sg.handler.id().1);
        assert_ne!(sg.top_id, sg.spec.id);
        Ok(())
    }
}
