use crate::{
    BindId, CAST_ERR, CAST_ERR_TAG, CFlag, CompileCtx, Event, ExecCtx, GcSlice, Node,
    NodeView, ParMode, PrintFlag, Refs, Restore, Scope, Tag, TagValue, Update, View,
    branch::{Live, Stamp, as_part, fork_point, on_pool, timed},
    cost::{ForkSite, Meter},
    defer_unresolved_names, env, errf,
    explain::{self, Because, Explain, Note},
    expr::{
        At, ErrorContext, ErrorSite, Expr, ExprId, ExprKind, ModPath, ModuleKind, Name,
        ParserContext, Source, TypeDefBody,
    },
    format_with_flags,
    fusion::{
        self,
        emit::{
            BodyCx, CompiledExpr, emit_block_node, emit_cast_node, emit_const_node,
            emit_never_node, emit_string_interpolate_node,
        },
        fuse,
    },
    ide::ReferenceSite,
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, decode_nodes, encode_nodes, put_tag},
    },
    prune::ReadStamp,
    typ::{
        AmbiguousMember, CastInput, TVal, TVar, Type, TypeMismatch, TypeRef, Unnamed,
        bounds::{self, Keeps, Solving},
        tvar::{
            AtLevel, AtStatement, BoundAt, InTask, Level, TaskContext, TaskId,
            current_level, current_task, new_task,
        },
    },
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::CompactString;
use compiler::{compile, compile_module};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack, PackError},
    path::Path,
};
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::Cell,
    collections::VecDeque,
    iter,
    sync::{
        OnceLock,
        atomic::{AtomicBool, Ordering},
    },
};
use triomphe::{Arc, ThinArc};
use write_mismatch::write_mismatch;
use writes::written_ahead;

pub(crate) mod array;
pub use collection::MAX_ARRAY_INIT_LEN;
pub use error::ErrorRelay;
pub(crate) mod bind;
pub mod callsite;
pub mod collection;
pub(crate) mod compiler;
pub mod coretraits;
pub(crate) mod data;
pub(crate) mod error;
pub(crate) mod fork_control;
pub mod genn;
pub mod lambda;
pub use graphix_types::list;
pub(crate) mod map;
pub(crate) mod module;
pub(crate) mod op;
pub(crate) mod pattern;
pub mod place;
pub(crate) mod prune;
pub(crate) mod select;
pub(crate) mod seq_machine;
pub mod traits;
pub(crate) mod wake;
mod write_mismatch;
mod writes;

pub(crate) use {
    write_mismatch::{Holders, generic_target},
    writes::BlockWrites,
};

/// A variable read's provenance under dense delivery — see [`read_var`].
pub(crate) enum VarRead<'a> {
    /// Found in the overlay (this cycle's transient deliveries) or
    /// store-stamped THIS cycle: the entry's own tag applies
    /// ([`delivered_view`]).
    Delivered(&'a TagValue),
    /// Last cycle's delivery, made after the walk passed this reader and
    /// handed to it alone now: its own tag applies.
    Late(&'a TagValue),
    /// A standing store entry, stamped in an earlier cycle: the value
    /// channel. Readers view it Stale, or Fired at a birth.
    Standing(&'a (TagValue, Stamp)),
}

impl<'a> VarRead<'a> {
    /// The entry and its stamp, where the reader of `id` reads one that
    /// stands: stamped in an earlier cycle, or, to a resume or a step,
    /// stood again quietly in this one ([`wake::stands_since`]).
    #[inline(always)]
    pub(crate) fn standing(
        &self,
        ctx: &ExecCtx<'_>,
        id: &BindId,
    ) -> Option<(&'a TagValue, Stamp)> {
        match *self {
            VarRead::Standing((tv, stamp)) => Some((tv, *stamp)),
            VarRead::Delivered(tv) => wake::stands_since(ctx, id, tv).map(|s| (tv, s)),
            VarRead::Late(_) => None,
        }
    }

    /// The production a reader of `id` under `ctx`'s view takes from the
    /// read.
    #[inline(always)]
    pub(crate) fn production(&self, ctx: &ExecCtx<'_>, id: &BindId) -> TagValue {
        match *self {
            VarRead::Late(tv) => tv.clone(),
            VarRead::Delivered(tv) | VarRead::Standing((tv, _)) => {
                match self.standing(ctx, id) {
                    Some((tv, _)) => {
                        let mut tv = standing_view(ctx.event, tv);
                        if wake::resumes(ctx) {
                            let tag = tv.tag().moved_if(true);
                            tv.retag(tag);
                        }
                        tv
                    }
                    None => delivered_view(ctx.event, tv),
                }
            }
        }
    }
}

/// Read a variable: the overlay, then the persistent store. `None`
/// means the bind has never delivered.
pub(crate) fn read_var<'a>(ctx: &'a ExecCtx<'_>, id: &BindId) -> Option<VarRead<'a>> {
    if let crate::branch::RtView::Fork(f) = &ctx.rt {
        f.note_read(*id);
    }
    if let Some(tv) = ctx.event.variables.get(id) {
        return Some(VarRead::Delivered(tv));
    }
    match ctx.rt.store_get_var(ctx.rt.var_of(*id)) {
        Some((tv, stamp)) if stamp.delivered_in(ctx.rt.cycle()) => {
            Some(VarRead::Delivered(tv))
        }
        Some(standing) => Some(VarRead::Standing(standing)),
        None => None,
    }
}

/// [`read_var`] by a reader at the root `root`, inside the walk's
/// boundary, keeping the read stamp `read`: a fire made last cycle after
/// the walk passed it is delivered to it now ([`crate::Event::late`]).
#[inline]
pub(crate) fn read_var_by<'a>(
    ctx: &'a ExecCtx<'_>,
    id: &BindId,
    root: ExprId,
    read: Option<&ReadStamp>,
) -> Option<VarRead<'a>> {
    if ctx.event.late.is_some()
        && let Some(tv) = late_fire(ctx, id, root, read)
    {
        return Some(VarRead::Late(tv));
    }
    read_var(ctx, id)
}

/// The fire of `id` made last cycle after the walk passed a reader at the
/// root `root`, inside the walk's boundary, keeping the read stamp `read`,
/// delivered to it now ([`crate::Event::late`]).
fn late_fire<'a>(
    ctx: &'a ExecCtx<'_>,
    id: &BindId,
    root: ExprId,
    read: Option<&ReadStamp>,
) -> Option<&'a TagValue> {
    let late = ctx.event.late.as_ref()?;
    let var = ctx.event.variables.var_of(*id);
    let fires = late.get(&var.id())?;
    if ctx.event.variables.get_var(var).is_some() {
        return None;
    }
    let tv = fires.get(root, ctx.boundary.as_ref(), read)?;
    if let crate::branch::RtView::Fork(f) = &ctx.rt {
        f.note_read(*id);
    }
    Some(tv)
}

/// `GRAPHIX_QUIET=audit`: a reader in an ordinary cycle took the quiet
/// production `standing`, which no wake stood again ([`Tag::moved`]), over
/// its last production `resident`. The two agree, or a value changed under
/// the reader with nothing telling it to recompute. A seq machine's own
/// names are read by steps it runs one at a time, which is no sleep.
#[inline]
pub(crate) fn audit_quiet(
    ctx: &ExecCtx<'_>,
    id: &BindId,
    resident: &TagValue,
    standing: &TagValue,
    spec: &Expr,
) {
    if crate::dbgenv::graphix_quiet_audit() {
        audit_standing(ctx, id, resident, standing, spec)
    }
}

#[cold]
fn audit_standing(
    ctx: &ExecCtx<'_>,
    id: &BindId,
    resident: &TagValue,
    standing: &TagValue,
    spec: &Expr,
) {
    let lowered = || ctx.env.by_id.get(id).is_some_and(|b| crate::is_lowered(&b.name));
    if ctx.event.view != View::Cycle
        || standing.tag().moved()
        || resident.tag().is_bottom()
        || lowered()
    {
        return;
    }
    let same = !standing.tag().is_bottom()
        && resident.with_value(|a| standing.with_value(|b| a == b));
    if !same {
        panic!(
            "GRAPHIX_QUIET=audit: a value changed under a reader nothing told to recompute: \
             {resident:?} -> {standing:?}, at {} `{spec}`",
            spec.pos
        )
    }
}

/// An entry delivered this cycle as a reader sees it: its own tag, except
/// under `View::Birth`, where non-bottom quiet or moved entries promote to
/// fresh and `Tag::MOVED` is cleared. Under `View::Step`, `Tag::MOVED` is
/// preserved so re-entering step arms propagate quiet transitions to awake
/// readers.
#[inline(always)]
pub(crate) fn delivered_view(event: &Event, tv: &TagValue) -> TagValue {
    let tag = tv.tag();
    let mut tv = tv.clone();
    // XCR gemini for gemini: [bug/high] `delivered_view` only retags entries when
    // `tag.moved()` is set, leaving plain `Tag::STALE` entries in `ctx.event.variables`
    // as `Tag::STALE` even under `View::Birth`. In a late-entered or woken select arm,
    // a local binding such as `let a = 10` publishes `TagValue::stale(10)` into
    // `ctx.event.variables`; a subsequent `fresh` block runs under `View::Birth`, reads
    // `a` as `VarRead::Delivered(Tag::STALE)`, and never sees it fire, leaving `fresh k
    // { a ~ 42 }` stuck at bottom forever while an outer `let outer = 10` (read via
    // `standing_view`) produces `42`. Promote any non-triggering, non-bottom delivered
    // entry under `View::Birth` to `tag.fresh()` (matching `standing_view`), while
    // still clearing `MOVED` on `View::Birth | View::Step`. probe:
    // design/review-2026-12-12/repro/x-sleep-wake-fresh-reads-stale-arm-let.gx
    // (x-sleep-wake-03)
    // 2026-12-13 gemini: Promoted non-bottom quiet/moved delivered entries to
    // tag.fresh() under View::Birth in delivered_view while preserving MOVED under
    // View::Step; unit-tested in
    // node::tests::delivered_view_birth_promotes_stale_and_step_preserves_moved and
    // pinned in lang::cr_w2c::x_sleep_wake_03_fresh_reads_stale_arm_let.
    if event.view == View::Birth && (!tag.triggers() || tag.moved()) {
        let next = match (tag.is_bottom(), tag.triggers()) {
            (false, _) => tag.fresh(),
            (true, true) => Tag::FRESH_BOTTOM,
            (true, false) => Tag::STALE_BOTTOM,
        };
        tv.retag(next);
    }
    tv
}

/// A standing entry as a reader sees it: fresh at a birth only (standing
/// bottoms stay stale, as an absent phantom does). A wake or a step reads
/// it stale: its value is a past event the graph already consumed.
pub(crate) fn standing_view(event: &Event, tv: &TagValue) -> TagValue {
    let tag = if event.view == View::Birth && !tv.tag().is_bottom() {
        tv.tag().fresh()
    } else {
        tv.tag().quiet()
    };
    let mut tv = tv.clone();
    tv.retag(tag);
    tv
}

#[macro_export]
macro_rules! wrap {
    ($n:expr, $e:expr) => {
        $crate::expr::At::at($e, $n.spec())
    };
}

/// Compile-time `bail!` of an error that arose at the expression
/// `$spec`.
#[macro_export]
macro_rules! bailat {
    ($spec:expr, $($arg:tt)*) => {
        return ::std::result::Result::Err(
            $crate::expr::At::at(::anyhow::anyhow!($($arg)*), &$spec)
        )
    };
}

/// Read `$typ` through the first of the patterns that matches. A union with
/// an open member, whose other members the patterns read, is refused as one
/// open cell is: its type is needed here ([`crate::node::needs_member_type`]).
/// Another union no pattern reads is refused with the error
/// `$union(env, union)` (optional, after `;`) gives for it, or else as
/// "expected `$name` not" the union.
#[macro_export]
macro_rules! deref_typ {
    ($name:literal, $ctx:expr, $typ:expr, $($pat:pat => $body:expr),+) => {
        $crate::deref_typ!(
            $name, $ctx, $typ;
            |_: &$crate::env::Env, _: &$crate::typ::Type| -> Option<anyhow::Error> { None };
            $($pat => $body),+
        )
    };
    ($name:literal, $ctx:expr, $typ:expr; $union:expr; $($pat:pat => $body:expr),+) => {{
        let mut bound = $crate::node::one_bound(&$typ);
        $typ.with_deref(|typ| {
            let mut typ = typ.cloned();
            loop {
                #[allow(unreachable_patterns)]
                match &typ {
                    $($pat => break $body),+,
                    // an alias chain ends: Env::deftype refuses a cycle
                    Some(rt @ $crate::typ::Type::Ref(_)) => {
                        typ = Some(rt.lookup_ref(&$ctx.env)?);
                    }
                    // a Set built while a member still held unbound TVars
                    // never re-collapses on its own; normalize may collapse it
                    Some(t @ $crate::typ::Type::Set(_)) => {
                        let nt = t.normalize();
                        if let $crate::typ::Type::Set(ms) = &nt {
                            #[allow(unused_variables, unreachable_patterns)]
                            let reads = |m: &$crate::typ::Type| match &Some(m.clone()) {
                                $($pat => true),+,
                                _ => false,
                            };
                            if $crate::node::needs_member_type(&$ctx.env, ms, reads) {
                                return Err($crate::node::unknown_read($name, &nt));
                            }
                            $crate::format_with_flags($crate::PrintFlag::DerefTVars, || {
                                match ($union)(&$ctx.env, &nt) {
                                    Some(e) => Err(e),
                                    None => anyhow::bail!("expected {} not {nt}", $name),
                                }
                            })?
                        }
                        typ = Some(nt);
                    }
                    Some(t) => $crate::format_with_flags($crate::PrintFlag::DerefTVars, || {
                        anyhow::bail!("expected {} not {t}", $name)
                    })?,
                    None => match $crate::node::read_bound(&$ctx.env, bound.take())? {
                        Some(b) => typ = Some(b),
                        None => return Err($crate::node::unknown_read($name, &$typ)),
                    },
                }
            }
        })
    }};
}

/// The one bound of the cell `t` is, when it has exactly one.
#[doc(hidden)]
pub fn one_bound(t: &Type) -> Option<Type> {
    let Type::TVar(tv) = t else { return None };
    let mut c = tv.cell_above();
    match c.len() {
        1 => c.pop(),
        _ => None,
    }
}

/// What a read takes an open cell's one `bound` as: the structure or
/// abstract type it is or a typedef names, which every type the cell
/// admits has.
#[doc(hidden)]
pub fn read_bound(env: &env::Env, mut bound: Option<Type>) -> Result<Option<Type>> {
    while let Some(rt @ Type::Ref(_)) = &bound
        && !rt.is_trait_ref(env)
    {
        bound = Some(rt.lookup_ref(env)?);
    }
    Ok(bound.filter(|b| {
        matches!(
            b,
            Type::Struct(_) | Type::Tuple(_) | Type::Fn(_) | Type::Abstract { .. }
        )
    }))
}

/// Whether a read through the union `ms` needs a member's type: one is an
/// open cell no bound reads, and the read `reads` each other one, through
/// its typedefs and its bound.
#[doc(hidden)]
pub fn needs_member_type(
    env: &env::Env,
    ms: &[Type],
    reads: impl Fn(&Type) -> bool,
) -> bool {
    let mut open = false;
    for m in ms {
        let mut t = match m.deref_cloned() {
            Some(t) => t,
            None => match read_bound(env, one_bound(m)) {
                Ok(Some(b)) => b,
                Ok(None) => {
                    open = true;
                    continue;
                }
                Err(_) => return false,
            },
        };
        while let Type::Ref(_) = &t
            && !t.is_trait_ref(env)
        {
            match t.lookup_ref(env).ok().and_then(|t| t.deref_cloned()) {
                Some(next) => t = next,
                None => return false,
            }
        }
        if !reads(&t) {
            return false;
        }
    }
    open
}

/// The refusal of a read of a `name` (a fn, a struct, a tuple) through
/// `typ`, a type not yet known. Where `typ` holds a variable the definition
/// being checked declares, that variable is rigid and no annotation of a
/// binding gives it a type: the remedy is in its declaration.
#[doc(hidden)]
pub fn unknown_read(name: &str, typ: &Type) -> anyhow::Error {
    match declared_open(typ) {
        Some(var) => {
            let bound = match name {
                "fn" => "fn(..) -> ..",
                "struct" => "{..}",
                _ => "(..)",
            };
            anyhow!(
                "reading a {name} needs the type of `'{var}` known here: the definition \
                 declares `'{var}`, so declare a bound it reads as a {name}, `'{var}: \
                 {bound}`, or write its type there"
            )
        }
        None => {
            anyhow!("reading a {name} needs its type known here: annotate the binding")
        }
    }
}

/// The name of a variable the definition being checked declares that `typ`
/// is or holds as a member of a union.
fn declared_open(typ: &Type) -> Option<ArcStr> {
    match typ {
        Type::TVar(tv) => tv.declared_name(),
        Type::Set(ms) => ms.iter().find_map(declared_open),
        _ => None,
    }
}

pub(crate) use crate::expr::NOP;

/// Set by a node's `sleep()`, taken by its next update: the first update
/// after a sleep recomputes from the present world.
#[derive(Debug, Default, Clone, Copy)]
pub struct WakeBit(bool);

impl WakeBit {
    pub fn set(&mut self) {
        self.0 = true
    }

    pub fn take(&mut self) -> bool {
        std::mem::take(&mut self.0)
    }

    pub fn is_set(&self) -> bool {
        self.0
    }
}

thread_local! {
    static DESELECTING_ARM: Cell<bool> = const { Cell::new(false) };
    static RUNTIME_BIND: Cell<bool> = const { Cell::new(false) };
}

/// Run `f` inside (`true`) or outside (`false`) the sleep of an arm a
/// select or a seq machine is deselecting: under it a recursive-edge
/// `CallSite::sleep` deletes its callee (shrink = delete). A callee body
/// is outside, so a whole-recursion pause retains.
pub(crate) fn deselecting_arm(inside: bool, f: impl FnOnce()) {
    let _restore = Restore::replace(&DESELECTING_ARM, inside);
    f()
}

pub(crate) fn in_deselected_arm() -> bool {
    DESELECTING_ARM.get()
}

pub(crate) fn in_runtime_bind() -> bool {
    RUNTIME_BIND.get()
}

#[derive(Debug)]
pub struct Nop {
    pub typ: Type,
}

impl Nop {
    pub(crate) fn new(typ: Type) -> Node {
        Node::new(Nop { typ })
    }
}

impl Nop {
    pub(crate) fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        Ok(Self::new(Type::decode(buf)?))
    }
}

impl Update for Nop {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        let _ = f;
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        let _ = f;
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Nop, buf);
        self.typ.encode(buf)
    }

    fn update(&mut self, _ctx: &mut ExecCtx<'_>) -> &TagValue {
        TagValue::phantom_ref()
    }

    fn spec(&self) -> &Expr {
        &NOP
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Nop(self)
    }
}

#[derive(Debug)]
pub struct ExplicitParens {
    pub(crate) spec: Arc<Expr>,
    pub n: Node,
}

impl ExplicitParens {
    fn with(spec: Arc<Expr>, n: Node) -> Node {
        Node::new(Self { spec, n })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let n = decode_node(ctx, buf)?;
        Ok(Self::with(spec, n))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        inner: Expr,
        scope: &Scope,
        top_id: ExprId,
        sink: bool,
    ) -> Result<Node> {
        // `spec` is the outer parens expression: it carries the position
        // and any `#[..]` decorations, so the node must own it
        let n = match sink {
            true => compiler::compile_sink(ctx, flags, inner, scope, top_id)?,
            false => compile(ctx, flags, inner, scope, top_id)?,
        };
        Ok(Self::with(spec, n))
    }
}

impl Update for ExplicitParens {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.n)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.n)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::ExplicitParens, buf);
        self.spec.encode(buf)?;
        self.n.image_encode(buf)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // parens mean nothing to fusion, unless an attribute they carry
        // names the expression a region (`#[native] (e)`)
        match self.spec.dec.as_ref().is_some_and(|d| !d.attrs.is_empty()) {
            true => fuse(&mut self.n, ctx).map(|()| None),
            false => fusion::fuse_parts([&mut self.n], ctx),
        }
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.n.update(ctx)
    }

    typed_by_row!(children);

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.n.typ()
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::ExplicitParens(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        // `(x)` — grouping only; transparent recurse.
        self.n.emit_clif(cx)
    }
}

/// A child `Node` plus its last value, kept under a poisoned tag, for
/// the readers that must read history a production cannot carry: the
/// select scrutinee, a pattern guard's truth, and `~`'s held arg.
/// Everything else reads its children's productions directly.
#[derive(Debug)]
pub struct Held {
    /// The last value-bearing production (`Some` = there was once a
    /// real value; a bottom's placeholder never lands here).
    pub value: Option<Value>,
    /// The tag of the child's last production. Only the TAINT bit is
    /// meaningful at rest; firedness belongs to a production, not to
    /// held memory.
    pub tag: Tag,
    pub node: Node,
}

impl Held {
    pub(crate) fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.node.image_encode(buf)
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        Ok(Self::new(decode_node(ctx, buf)?))
    }

    pub fn new(node: Node) -> Self {
        Self { value: None, tag: Tag::FIRED, node }
    }

    /// Update the node, returning the production's tag. A bottom
    /// production poisons the tag but never overwrites the value.
    pub fn update(&mut self, ctx: &mut ExecCtx<'_>) -> Tag {
        let tv = self.node.update(ctx);
        let tag = tv.tag();
        if !tag.is_bottom() {
            self.value = Some(tv.value_cloned());
        }
        self.tag = tag;
        tag
    }

    /// Sleep is pause, not reset: the held value and its at-rest taint
    /// survive.
    pub fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.node.sleep(ctx)
    }
}

/// Update every child of a composite and join their tags
/// ([`Tag::join`]): the join triggers when a child did and is bottom
/// when a child is; past the caller's [`dense_gate!`] it is the
/// composite's own tag. The productions stay borrowed, so a value is
/// cloned only once the gate let it through.
pub(crate) fn gather<'a>(
    ctx: &mut ExecCtx<'_>,
    nodes: &'a mut [Node],
    site: &mut ForkSite,
) -> (Tag, SmallVec<[&'a TagValue; 32]>) {
    let n = nodes.len();
    site.decide_siblings(ctx, n, nodes.iter());
    fork_point(ctx, nodes, site, gather_in_order, |(t0, mut p0), (t1, p1)| {
        p0.extend(p1);
        (t0.join(t1), p0)
    })
}

fn gather_in_order<'a>(
    ctx: &mut ExecCtx<'_>,
    nodes: &'a mut [Node],
    mut meter: Option<&mut Meter<'_>>,
) -> (Tag, SmallVec<[&'a TagValue; 32]>) {
    let mut tag = Tag::STALE;
    let prods = nodes
        .iter_mut()
        .enumerate()
        .map(|(i, c)| {
            let tv = timed(&mut meter, i, || c.update(ctx));
            tag = tag.join(tv.tag());
            tv
        })
        .collect();
    (tag, prods)
}

/// A strict computation propagates consumed bottom before considering
/// its cached result. Quiet recomputation cannot manufacture an event.
/// `$tag` is the join of the consumed productions.
macro_rules! dense_gate {
    ($self:ident, $tag:expr, $bottom:expr) => {{
        let woke = $self.slept.take();
        $crate::node::dense_gate!($self.resident, $tag, $bottom, woke);
    }};
    ($resident:expr, $tag:expr, $bottom:expr, $woke:expr) => {{
        let tag: $crate::Tag = $tag;
        if $bottom {
            return $resident.set_bottom_as(tag);
        }
        if !(tag.triggers() || tag.moved() || $resident.tag().is_bottom() || $woke) {
            return $resident.ride();
        }
    }};
}
pub(crate) use dense_gate;

/// `typecheck0` and `typecheck0_instance` for a node whose
/// `typecheck0_with(ctx, child, check)` visits its children with `child`
/// and judges its own type only when `check`: an instance takes the type
/// from its row and judges it only where its definition's check recorded
/// none (an id two nodes share).
/// An `Update`'s `typecheck0`/`typecheck0_instance` pair over its
/// `typecheck0_with`: by the instance's row (no argument), with the
/// instance judging nothing (`source`: its types come from its source),
/// or over its children alone (`children`).
macro_rules! typed_by_row {
    () => {
        fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
            self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx), true)
        }

        fn typecheck0_instance(
            &mut self,
            ctx: &mut CompileCtx,
            types: &mut $crate::node::lambda::InstanceTypes,
        ) -> Result<()> {
            let row = types.settle(ctx, &self.spec, &self.typ)?;
            self.typecheck0_with(
                ctx,
                &mut |n, ctx| n.typecheck0_instance(ctx, types),
                !row,
            )
        }
    };
    (source) => {
        fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
            self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx), true)
        }

        fn typecheck0_instance(
            &mut self,
            ctx: &mut CompileCtx,
            types: &mut $crate::node::lambda::InstanceTypes,
        ) -> Result<()> {
            self.typecheck0_with(
                ctx,
                &mut |n, ctx| n.typecheck0_instance(ctx, types),
                false,
            )
        }
    };
    (children) => {
        fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
            self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx))
        }

        fn typecheck0_instance(
            &mut self,
            ctx: &mut CompileCtx,
            types: &mut $crate::node::lambda::InstanceTypes,
        ) -> Result<()> {
            self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0_instance(ctx, types))
        }
    };
}
pub(crate) use typed_by_row;

#[derive(Debug)]
pub struct TypeDef {
    spec: Arc<Expr>,
    scope: ModPath,
    name: ArcStr,
    /// The registered representation this abstract one must be, compared
    /// at the check, once the typedefs it names are declared.
    unchanged_from: Option<Arc<env::AbstractRep>>,
    /// The definition, kept while the node lives: a block compiled in an
    /// environment it does not outlive still names it.
    definition: Option<std::sync::Arc<crate::typ::ResolvedRef>>,
}

impl TypeDef {
    fn with(
        spec: Arc<Expr>,
        scope: ModPath,
        name: ArcStr,
        unchanged_from: Option<Arc<env::AbstractRep>>,
        definition: Option<std::sync::Arc<crate::typ::ResolvedRef>>,
    ) -> Node {
        Node::new(Self { spec, scope, name, unchanged_from, definition })
    }

    /// A registration this definition made owns what its representation
    /// names; one another made is compared with this definition's.
    fn check_unchanged(&self, ctx: &CompileCtx) -> Result<()> {
        match &self.unchanged_from {
            None => Ok(ctx.env.own_abstract_rep(&self.scope, &self.name)),
            Some(old) => ctx.env.check_abstract_rep(&self.scope, &self.name, old),
        }
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        spec: Arc<Expr>,
        scope: &Scope,
        name: &Name,
        params: &Arc<[(TVar, Option<Type>)]>,
        body: &TypeDefBody,
    ) -> Result<Node> {
        let (params, body) = Type::reset_typedef_tvars(params, body);
        let parametric = !params.is_empty();
        let (verdict, unchanged_from) = ctx
            .env
            .deftype_in_block(
                &scope.lexical,
                name,
                params,
                &body,
                name.pos_or(spec.pos),
                spec.pos,
                spec.ori.clone(),
            )
            .at(&spec)?;
        let name = name.name.clone();
        let definition = ctx.env.typedef_definition(&scope.lexical, &name);
        if parametric {
            // A cycle a definition completes runs through it: without
            // parameters through its body, which deftype walked; with them also
            // through an argument (`type T = G<[i64, T]>`), which only T's walk sees.
            crate::recheck_pending_typedefs(ctx, crate::Completed::Typedef)?;
        }
        if verdict == crate::typ::Unguarded::Unknown {
            ctx.pending_names.push(crate::Pending::Typedef(
                scope.lexical.clone(),
                name.clone(),
                (*spec).clone(),
                crate::Undecided::Shape,
            ));
        }
        Ok(Self::with(spec, scope.lexical.clone(), name, unchanged_from, definition))
    }
}

impl TypeDef {
    pub(crate) fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let scope = ModPath::decode(buf)?;
        let name = ArcStr::decode(buf)?;
        let definition = match bool::decode(buf)? {
            false => None,
            true => Some(crate::image::resolved_decode(buf)?),
        };
        Ok(Self::with(spec, scope, name, None, definition))
    }
}

impl Update for TypeDef {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        let _ = f;
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        let _ = f;
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.check_unchanged(ctx)
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        _types: &mut lambda::InstanceTypes,
    ) -> Result<()> {
        self.check_unchanged(ctx)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::TypeDef, buf);
        self.spec.encode(buf)?;
        self.scope.encode(buf)?;
        self.name.encode(buf)?;
        self.definition.is_some().encode(buf)?;
        match &self.definition {
            None => Ok(()),
            Some(def) => crate::image::resolved_encode(def, buf),
        }
    }

    fn update(&mut self, _ctx: &mut ExecCtx<'_>) -> &TagValue {
        TagValue::phantom_ref()
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        ctx.env.undeftype(&self.scope, &self.name)
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::TypeDef(self)
    }
}

#[derive(Debug)]
pub struct Constant {
    pub(super) spec: Arc<Expr>,
    pub value: Value,
    pub typ: Type,
    resident: TagValue,
}

impl Constant {
    /// Construct a `Constant` node from its final components.
    pub fn new(value: Value, typ: Type, spec: Arc<Expr>) -> Node {
        // the resident starts Stale so an instance bound outside a birth
        // still computes; it fires only where it is born
        let resident = TagValue::stale(value.clone());
        Node::new(Self { spec, value, typ, resident })
    }
}

impl Constant {
    pub(crate) fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let value = Value::decode(buf)?;
        let typ = Type::decode(buf)?;
        Ok(Self::new(value, typ, spec))
    }
}

/// A constant's production: fired where it is born, standing otherwise.
/// Every argument-less literal is a constant.
pub(crate) fn produce_constant<'a>(
    event: &Event,
    resident: &'a mut TagValue,
    value: impl FnOnce() -> Value,
) -> &'a TagValue {
    // a constant fires where it is born; off a birth, a resume included,
    // it stands stale with its value, as a kernel's does
    if event.born() {
        resident.set(TagValue::fired(value()))
    } else if resident.is_bottom() {
        resident.set(TagValue::stale(value()))
    } else {
        resident.ride()
    }
}

impl Update for Constant {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        let _ = f;
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        let _ = f;
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Constant, buf);
        self.spec.encode(buf)?;
        self.value.encode(buf)?;
        self.typ.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        produce_constant(ctx.event, &mut self.resident, || self.value.clone())
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Constant(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_const_node(cx, &self.value, &self.typ)
    }
}

#[derive(Debug)]
pub struct Block {
    pub(crate) module: bool,
    /// A file module's path, which its delete unbinds from the lexical
    /// maps.
    declared: Option<ModPath>,
    /// A module's: a `let` among its children re-raised at a wake in the
    /// last update that walked it, and the block around it has not taken
    /// that back yet.
    reraised: bool,
    /// A module's: the lets of the block around it, which it marks when it
    /// notes a re-raise.
    around: Option<Lets>,
    pub(crate) spec: image::LazySpec,
    pub(crate) children: Box<[Node]>,
    /// Indices of `catch(e) expr` children, in syntactic order.
    /// update/typecheck run the covered children first, then catches in
    /// reverse syntactic order: an inner handler's rethrow delivers to
    /// its predecessor, which only sees it if it updates after.
    pub(crate) catches: Box<[usize]>,
    /// The children that are `let`s or modules, whose wake re-raises a
    /// non-module block takes back at its end and a module notes for the
    /// block around it (`Bind::take_back_reraised`).
    lets: Option<Lets>,
    /// The block's production when it cannot hand back its last
    /// child's borrow: after a catch pass or a forked run.
    resident: TagValue,
    pub(crate) runs: Runs,
}

/// A statement list's runs for forking: as the analysis planned them
/// (`analysis::plan_forks`), which an image carries, and their fork
/// points, made at the first update that may fork (planned there for a
/// body no analysis reached).
#[derive(Debug, Default)]
pub(crate) struct Runs {
    pub(crate) planned: OnceLock<Box<[(u32, u32)]>>,
    sites: Option<Box<[(u32, u32, ForkSite)]>>,
}

/// Decode ascending catch indices bounded by `len`.
pub(crate) fn decode_catches(
    buf: &mut &[u8],
    len: usize,
) -> Result<Box<[usize]>, PackError> {
    let n = image::decode_count(buf, 1)?;
    let mut catches = Vec::with_capacity(n.min(image::PREALLOC_CAP));
    let mut prev: Option<usize> = None;
    for _ in 0..n {
        let c = usize::decode(buf)?;
        if c >= len || prev.is_some_and(|p| c <= p) {
            return Err(PackError::InvalidFormat);
        }
        prev = Some(c);
        catches.push(c);
    }
    Ok(catches.into_boxed_slice())
}

impl Runs {
    pub(crate) fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.planned.get().map(|p| p.to_vec()).encode(buf)
    }

    pub(crate) fn image_decode(buf: &mut &[u8], len: usize) -> Result<Self, PackError> {
        let runs = Self::default();
        if bool::decode(buf)? {
            let n = image::decode_count(buf, 2)?;
            let mut p = Vec::with_capacity(n.min(image::PREALLOC_CAP));
            for _ in 0..n {
                let a = u32::decode(buf)?;
                let b = u32::decode(buf)?;
                if a > b || (b as usize) > len {
                    return Err(PackError::InvalidFormat);
                }
                p.push((a, b));
            }
            let _ = runs.planned.set(p.into_boxed_slice());
        }
        Ok(runs)
    }

    /// Whether a block of `len` statements updates run by run.
    fn forks(ctx: &ExecCtx<'_>, len: usize) -> bool {
        len > 1 && ctx.fork_mode() != ParMode::Off
    }

    /// Update a block's `children`: run by run, each forked where its
    /// site says, when the runtime forks, else in order; the catches last,
    /// in reverse syntactic order. The last child's production (a block
    /// never ends in a catch); `None` when there are no children.
    pub(crate) fn update(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        children: &mut [Node],
        catches: &[usize],
        module: bool,
    ) -> Option<TagValue> {
        let last = children.len();
        if !Self::forks(ctx, last) {
            let mut res = None;
            for i in evaluation_order(last, catches) {
                if ctx.control.interrupted() {
                    return None;
                }
                let tv = children[i].update(ctx);
                if i + 1 == last {
                    res = Some(tv.clone());
                }
            }
            return res;
        }
        let Self { planned, sites } = self;
        let sites = sites.get_or_insert_with(|| {
            planned
                .get_or_init(|| {
                    crate::analysis::plan_block(children, catches, module, ctx)
                })
                .iter()
                .map(|&(a, b)| (a, b, ForkSite::planned()))
                .collect()
        });
        let mut res: Option<TagValue> = None;
        for (a, b, site) in sites.iter_mut() {
            if ctx.control.interrupted() {
                return None;
            }
            let (a, b) = (*a, *b);
            let tv = update_run(ctx, &mut children[a as usize..b as usize], site);
            if b as usize == last {
                res = Some(tv.clone());
            }
        }
        for &c in catches.iter().rev() {
            if ctx.control.interrupted() {
                return None;
            }
            children[c].update(ctx);
        }
        res
    }
}

/// Whether the `let` or module `n` holds what a wake re-raised and its
/// block has not taken back: a module notes it as its update ends.
pub(crate) fn holds_reraised(n: &Node) -> bool {
    match n.view() {
        NodeView::Bind(b) => b.holds_reraised(),
        NodeView::Block(b) => b.reraised,
        NodeView::Module(m) => m.reraised(),
        _ => false,
    }
}

/// Take back what a wake re-raised to the `let` `n`, or to the `let`s of
/// the module `n`, whose names the block around it reads.
pub(crate) fn take_back_reraised(n: &mut Node, ctx: &mut ExecCtx<'_>) {
    if !holds_reraised(n) {
        return;
    }
    if let Some(b) = n.downcast_mut::<bind::Bind>() {
        return b.take_back_reraised(ctx);
    }
    crate::stack::ensure_sufficient(|| {
        if let Some(b) = n.downcast_mut::<Block>() {
            b.take_back_reraised(ctx)
        } else if let Some(m) = n.downcast_mut::<module::Module>() {
            m.take_back_reraised(ctx)
        }
    })
}

/// The `let` and module children of a block or a module, by index, and
/// the mark one of them sets when a wake re-raised to it, which the block
/// reads and clears as its update ends: only an update after a re-raise
/// visits them.
#[derive(Debug, Clone)]
pub(crate) struct Lets(ThinArc<AtomicBool, u32>);

impl Lets {
    /// The `let`s and modules among `children`, each handed these to
    /// mark; `None` when there are none. A module's names are the block
    /// around it to read, so that block takes back what its `let`s
    /// re-raise.
    pub(crate) fn wire(children: &mut [Node]) -> Option<Self> {
        let mut at: SmallVec<[u32; 8]> = SmallVec::new();
        for (i, n) in children.iter().enumerate() {
            match n.view() {
                NodeView::Bind(_) | NodeView::Module(_) => at.push(i as u32),
                NodeView::Block(b) if b.module => at.push(i as u32),
                _ => (),
            }
        }
        if at.is_empty() {
            return None;
        }
        let lets = Self(ThinArc::from_header_and_iter(
            AtomicBool::new(false),
            at.iter().copied(),
        ));
        for i in lets.iter() {
            let n = &mut children[i];
            let around = Some(lets.clone());
            if let Some(b) = n.downcast_mut::<bind::Bind>() {
                b.around = around
            } else if let Some(b) = n.downcast_mut::<Block>() {
                b.around = around
            } else if let Some(m) = n.downcast_mut::<module::Module>() {
                m.around = around
            }
        }
        Some(lets)
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = usize> + '_ {
        self.0.slice.iter().map(|i| *i as usize)
    }

    /// One of the lets holds a re-raise this update.
    pub(crate) fn mark(&self) {
        self.0.header.header.store(true, Ordering::Relaxed)
    }

    /// Whether one of the lets marked since the last take.
    pub(crate) fn take_mark(lets: &Option<Self>) -> bool {
        lets.as_ref().is_some_and(|l| l.0.header.header.swap(false, Ordering::Relaxed))
    }
}

impl Block {
    /// Take back what a wake re-raised to the `let`s among the children,
    /// those of the modules among them included.
    fn take_back_reraised(&mut self, ctx: &mut ExecCtx<'_>) {
        self.reraised = false;
        let Self { lets: Some(lets), children, .. } = self else { return };
        for i in lets.iter() {
            take_back_reraised(&mut children[i], ctx)
        }
    }

    /// Build a `Block` from compiled children. A module produces no
    /// value; a non-module block's value is its last child's.
    pub fn new(module: bool, children: Box<[Node]>, spec: Arc<Expr>) -> Node {
        Self::with(module, None, spec, children, Box::default(), Runs::default())
    }

    fn with(
        module: bool,
        declared: Option<ModPath>,
        spec: impl Into<image::LazySpec>,
        mut children: Box<[Node]>,
        catches: Box<[usize]>,
        runs: Runs,
    ) -> Node {
        Node::new(Self {
            module,
            declared,
            reraised: false,
            around: None,
            spec: spec.into(),
            lets: Lets::wire(&mut children),
            children,
            catches,
            resident: TagValue::phantom(),
            runs,
        })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        module: bool,
        declared: Option<ModPath>,
        exprs: &Arc<[Expr]>,
    ) -> Result<Node> {
        let (children, catches) = compile_block_children(
            ctx,
            flags,
            scope,
            top_id,
            module,
            exprs.iter(),
            true,
        )?;
        Ok(Self::with(module, declared, spec, children, catches, Runs::default()))
    }
}

/// A module's top block's path below its package root, which its
/// statements' `self::` writes name; `None` for any other block.
pub(crate) fn block_top(ctx: &CompileCtx, scope: &Scope) -> Option<CompactString> {
    let lexical: &str = &scope.lexical;
    (crate::mod_root(lexical) == lexical).then(|| {
        let below = &lexical[ctx.env.package_root(lexical).len()..];
        CompactString::from(below.trim_start_matches('/'))
    })
}

/// Compile a statement list: each `catch(e) expr` child compiles
/// through [`error::Catch::compile`], which advances the dynamic scope
/// for all subsequent siblings. Returns the children in syntactic order
/// plus the catch indices. The lets something writes are found among the
/// list's own statements where `own_writers`, else the caller entered the
/// statements its lets are visible to ([`BlockWrites::enter`]).
pub(crate) fn compile_block_children<'a>(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    module: bool,
    exprs: impl Iterator<Item = &'a Expr>,
    own_writers: bool,
) -> Result<(Box<[Node]>, Box<[usize]>)> {
    let exprs: SmallVec<[&'a Expr; 32]> = exprs.collect();
    // pre-register the block's `mod` names so resolution is independent
    // of declaration order; the `Module` arm is told, so its own
    // duplicate guard does not trip
    let mut dup = None;
    for e in exprs.iter() {
        module::declared_modules(e, &mut |name| {
            let p = ModPath(scope.lexical.append(name));
            if ctx.env.lexical.modules.contains(&p) {
                dup.get_or_insert_with(|| {
                    anyhow!("duplicate module definition {p}").at(&(*e))
                });
            }
            ctx.env.lexical.modules.insert_cow(p);
        });
    }
    if let Some(e) = dup {
        return Err(e);
    }
    let n = exprs.len();
    let typedefs: SmallVec<[ArcStr; 4]> = exprs
        .iter()
        .enumerate()
        .filter_map(|(i, e)| match &e.kind {
            ExprKind::TypeDef(td) if module || i + 1 < n => Some(td.name.name.clone()),
            _ => None,
        })
        .collect();
    let declares_types = !typedefs.is_empty();
    if declares_types {
        ctx.block_typedefs.push((scope.lexical.clone(), typedefs));
    }
    let list = &scope.lexical;
    ctx.env.open_block(
        list,
        exprs.iter().filter_map(|e| match &e.kind {
            ExprKind::TypeDef(td) => Some(td.name.name.as_str()),
            _ => None,
        }),
    );
    let pending = ctx.pending_imports.len();
    let mut waiting_uses = match module::install_uses(ctx, flags, scope, &exprs) {
        Ok(wu) => wu,
        Err(e) => {
            if declares_types {
                ctx.block_typedefs.pop();
            }
            ctx.env.close_block(list);
            return Err(e);
        }
    };
    let mut later = env::Unsettled::default();
    for (i, e) in exprs.iter().enumerate() {
        module::declared_modules(e, &mut |name| {
            later.modules.push((i, name.name.as_str().into()))
        })
    }
    waiting_uses.record_unsettled(&mut later);
    let brings = !later.is_empty();
    let reopened = ctx.env.open_list(list, later);
    let mut scope = scope.clone();
    let mut children: LPooled<Vec<Node>> = LPooled::take();
    let mut catches: LPooled<Vec<usize>> = LPooled::take();
    if own_writers {
        let top = block_top(ctx, &scope);
        ctx.written.enter(&exprs, top);
    }
    let statement = |ctx: &mut CompileCtx, scope: &Scope, i: usize, e: &Expr| {
        let at = StmtAt::Block { value: !module && i + 1 == n, last: i + 1 == n };
        let boundary = prune::Prune::boundary(ctx);
        let (node, next) = ctx.in_boundary(Some(&boundary), |ctx| {
            compile_statement(ctx, flags, e, scope, top_id, at)
        })?;
        Ok::<_, anyhow::Error>((prune::Prune::wrap(boundary, node), next))
    };
    // a list's types are in force throughout it: each is declared before
    // any other statement compiles, and stands where it is written. One
    // that applies an alias the list defines below it waits for the alias;
    // one whose alias a module of the list defines is left to its statement
    let declares = |(i, e): &(usize, &Expr)| {
        matches!(e.kind, ExprKind::TypeDef(_)) && (module || i + 1 < n)
    };
    let mut types: SmallVec<[(usize, Node); 4]> = SmallVec::new();
    let mut waiting: SmallVec<[(usize, &Expr); 4]> =
        exprs.iter().copied().enumerate().filter(declares).collect();
    let declared = (|| -> Result<()> {
        loop {
            let before = waiting.len();
            let mut k = 0;
            while k < waiting.len() {
                let (i, e) = waiting[k];
                match statement(ctx, &scope, i, e) {
                    Ok((node, _)) => {
                        types.push((i, node));
                        waiting.remove(k);
                    }
                    Err(e)
                        if e.downcast_ref::<env::AppliedLate>().is_some()
                            || e.downcast_ref::<env::ChangesLater>().is_some() =>
                    {
                        k += 1
                    }
                    Err(e) => return Err(e),
                }
            }
            if waiting.is_empty() || waiting.len() == before {
                return Ok(());
            }
        }
    })();
    types.sort_unstable_by_key(|(i, _)| *i);
    let mut types = types.into_iter().peekable();
    let compiled = declared.and_then(|()| {
        exprs.iter().copied().enumerate().try_for_each(|(i, e)| {
            if matches!(e.kind, ExprKind::Catch(_)) {
                catches.push(i);
            }
            let declares_scope =
                module::declares_module(e) || matches!(e.kind, ExprKind::Trait(_));
            if brings && declares_scope {
                ctx.env.settle_statement(list, i)
            }
            match types.next_if(|(at, _)| *at == i) {
                Some((_, node)) => children.push(node),
                None => {
                    let (node, next) = statement(ctx, &scope, i, e)?;
                    scope = next;
                    children.push(node);
                    if declares_scope {
                        waiting_uses.retry(ctx, flags, &scope)?;
                    }
                }
            }
            Ok::<_, anyhow::Error>(())
        })
    });
    if own_writers {
        ctx.written.exit();
    }
    if declares_types {
        ctx.block_typedefs.pop();
    }
    if compiled.is_ok() {
        module::settle_list_imports(ctx, pending)
    }
    ctx.env.close_block(list);
    ctx.env.close_list(list, reopened);
    compiled?;
    for n in children.iter() {
        defer_typedef_names(ctx, n)?;
    }
    Ok((Box::from_iter(children.drain(..)), Box::from_iter(catches.drain(..))))
}

/// Whether the name `tr` writes means, by the end of the compile, a type
/// a later statement of a block being compiled declares: the block declares
/// it and has not yet, and no scope between declares it either. What the
/// name means now is not what it will mean.
pub(crate) fn later_typedef(ctx: &CompileCtx, tr: &TypeRef) -> bool {
    let (1, Some(name)) = (Path::levels(&*tr.name), Path::basename(&*tr.name)) else {
        return false;
    };
    let key = CompactString::from(name);
    let declared = |scope: &str| {
        let scope = ModPath(Path::from(ArcStr::from(scope)));
        ctx.env.lexical.typedefs.get(&scope).is_some_and(|m| m.get(&key).is_some())
    };
    ctx.block_typedefs.iter().any(|(block, names)| {
        names.iter().any(|n| n.as_str() == name)
            && Path::is_parent(&**block, &*tr.scope)
            && !Path::dirnames(&*tr.scope)
                .rev()
                .filter(|s| Path::is_parent(&**block, s))
                .any(declared)
    })
}

/// Defer the names a type definition's body writes (`defer_unresolved_names`),
/// once every name its statement list declares is registered.
pub(crate) fn defer_typedef_names(ctx: &mut CompileCtx, n: &Node) -> Result<()> {
    let NodeView::TypeDef(td) = n.view() else { return Ok(()) };
    let Some(def) = ctx
        .env
        .lexical
        .typedefs
        .get(&td.scope)
        .and_then(|m| m.get(&CompactString::from(td.name.as_str())))
    else {
        return Ok(());
    };
    let bodies: LPooled<Vec<Type>> =
        iter::once(def.typ().clone()).chain(def.rep.clone()).collect();
    let bounds: LPooled<Vec<Type>> =
        def.params().iter().filter_map(|(_, c)| c.clone()).collect();
    for t in bodies.iter() {
        let before = ctx.pending_names.len();
        if defer_unresolved_names(ctx, t, &td.spec)? {
            t.rewrite_trait_args(&ctx.env).at(&td.spec)?;
        }
        if ctx.pending_names.len() > before {
            ctx.pending_names.push(crate::Pending::Body(t.clone(), (*td.spec).clone()));
        }
    }
    for t in bounds.iter() {
        defer_unresolved_names(ctx, t, &td.spec)?;
    }
    Ok(())
}

/// Where a statement stands: a top-level statement, or one of a block's,
/// `value` when it is the block's value (not a module block's).
#[derive(Clone, Copy)]
pub(crate) enum StmtAt {
    TopLevel,
    /// `value`: the statement is the block's value, its last statement
    /// unless the block is a module's body.
    Block {
        value: bool,
        last: bool,
    },
}

/// Compile one statement of a block or a top level: a declaration
/// (`let`, `catch`, `use`, `mod`, `type`, `trait`, `impl`) or an
/// expression. Returns the scope the statements after it compile in,
/// which a `catch` covers. In a block's value slot a declaration other
/// than a `let` compiles as an expression, which refuses it; a dynamic
/// module is an expression.
pub(crate) fn compile_statement(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    e: &Expr,
    scope: &Scope,
    top_id: ExprId,
    at: StmtAt,
) -> Result<(Node, Scope)> {
    let predeclared = matches!(at, StmtAt::Block { .. });
    // an attribute decorates a computation; a declaration has none
    let declaration = match &e.kind {
        ExprKind::Catch(_)
        | ExprKind::Use { .. }
        | ExprKind::TypeDef(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_) => true,
        ExprKind::Module { value, .. } => !matches!(&**value, ModuleKind::Dynamic { .. }),
        _ => false,
    };
    if declaration && let Some(attr) = e.dec.as_ref().and_then(|d| d.attrs.first()) {
        bailat!(
            e,
            "#[{}] on a declaration: an attribute decorates a computation",
            attr.name
        )
    }
    let node = match &e.kind {
        ExprKind::Catch(_) if matches!(at, StmtAt::Block { last: true, .. }) => {
            bailat!(
                e,
                "a catch covers the statements after it, and the last statement of a \
                 block has none: it would cover nothing"
            )
        }
        ExprKind::Catch(c) => {
            let spec = ctx.shared_spec(e.clone());
            return error::Catch::compile(ctx, flags, spec, scope, top_id, c);
        }
        ExprKind::Module { name, value }
            if matches!(&**value, ModuleKind::Dynamic { .. }) =>
        {
            let spec = ctx.shared_spec(e.clone());
            compile_module(ctx, flags, spec, scope, top_id, name, value, predeclared)
        }
        ExprKind::Bind(_) => {
            compiler::compile_statement_expr(ctx, flags, e.clone(), scope, top_id)
        }
        _ if matches!(at, StmtAt::Block { value: true, .. }) => {
            compiler::compile_sink(ctx, flags, e.clone(), scope, top_id)
        }
        ExprKind::Use { reexport, names } => {
            let spec = ctx.shared_spec(e.clone());
            module::compile_use(ctx, flags, spec, scope, *reexport, names)
        }
        ExprKind::Module { name, value } => {
            let spec = ctx.shared_spec(e.clone());
            compile_module(ctx, flags, spec, scope, top_id, name, value, predeclared)
        }
        ExprKind::TypeDef(td) => {
            let spec = ctx.shared_spec(e.clone());
            TypeDef::compile(ctx, spec, scope, &td.name, &td.params, &td.body)
        }
        ExprKind::Trait(t) => {
            let spec = ctx.shared_spec(e.clone());
            traits::Trait::compile(ctx, flags, spec, scope, t, top_id)
        }
        ExprKind::Impl(im) => {
            let spec = ctx.shared_spec(e.clone());
            traits::Impl::compile(ctx, flags, spec, scope, im, top_id)
        }
        _ => compiler::compile_sink(ctx, flags, e.clone(), scope, top_id),
    }?;
    Ok((node, scope.clone()))
}

/// Update a run of independent statements in order, or forked where
/// its site's plan says: the last statement's production.
fn update_run<'a>(
    ctx: &mut ExecCtx<'_>,
    nodes: &'a mut [Node],
    site: &mut ForkSite,
) -> &'a TagValue {
    fork_point(ctx, nodes, site, update_in_order, |_, last| last)
}

fn update_in_order<'a>(
    ctx: &mut ExecCtx<'_>,
    nodes: &'a mut [Node],
    mut meter: Option<&mut Meter<'_>>,
) -> &'a TagValue {
    nodes
        .iter_mut()
        .enumerate()
        .fold(TagValue::phantom_ref(), |_, (i, n)| timed(&mut meter, i, || n.update(ctx)))
}

/// A block's children in evaluation order: those a `catch` covers in
/// order, then the catches innermost first, so a handler sees every error
/// its covered statements raise. `catches` is ascending.
pub(crate) fn evaluation_order(
    len: usize,
    catches: &[usize],
) -> impl Iterator<Item = usize> + '_ {
    let mut next = catches.iter().copied().peekable();
    (0..len)
        .filter(move |i| next.next_if_eq(i).is_none())
        .chain(catches.iter().rev().copied())
}

/// How a node's check visits a child: `typecheck0`, or an instance's
/// `typecheck0_instance`. A node whose check is the same either way
/// writes it once over this.
pub(crate) type Child<'a> = dyn FnMut(&mut Node, &mut CompileCtx) -> Result<()> + 'a;

/// The solver of the check by bounds this thread is running.
pub(crate) fn solving<T>(f: impl FnOnce(&mut Solving) -> T) -> T {
    bounds::with(f).expect("a check by bounds is running")
}

/// A statement's check result: its errors carry the statement, and in a
/// module's body the module's origin.
fn statement_result(r: Result<()>, n: &Node, module: bool) -> Result<()> {
    let r = wrap!(n, r);
    match module {
        true => r.map_err(|e| {
            let ori = &n.spec().ori;
            let frame_ori = e
                .downcast_ref::<ErrorContext>()
                .map(|c| &c.expr().ori)
                .or_else(|| e.downcast_ref::<ErrorSite>().map(|s| &s.expr().ori))
                .or_else(|| e.downcast_ref::<ParserContext>().map(|p| &p.ori));
            let same_origin = frame_ori.is_some_and(|o| {
                o.source == ori.source
                    && (!matches!(ori.source, Source::Unspecified) || o.text == ori.text)
            });
            if same_origin { e } else { e.context(ori.clone()) }
        }),
        false => r,
    }
}

/// Run `check` over each statement of `work` in its compile task, in
/// parallel, and join the tasks in order: the first error in order is
/// the body's.
fn check_in_tasks(
    ctx: &mut CompileCtx,
    mut work: LPooled<Vec<(&mut Node, CompileCtx, TaskId)>>,
    module: bool,
    check: impl Fn(&mut Node, &mut CompileCtx) -> Result<()> + Sync,
) -> Result<()> {
    let cx = TaskContext::current();
    let by_bounds = bounds::checking();
    let control = ctx.control.clone();
    let control = &*control;
    let tokio = tokio::runtime::Handle::try_current().ok();
    let live = Live::start(control, work.len());
    let mut results: LPooled<Vec<(Result<()>, Option<bounds::Tasked>)>> = LPooled::take();
    let check_task = |(n, task, id): &mut (&mut Node, CompileCtx, TaskId)| {
        as_part(control, tokio.as_ref(), &live, || {
            let _cx = cx.clone().with_task(*id).enter();
            let (r, solved) = bounds::in_task(by_bounds, Keeps::All, || {
                task.run_task(|task| check(n, task))
            });
            (statement_result(r, n, module), solved)
        })
    };
    match control.eval_pool() {
        Some(_) => on_pool(control, |pool| pool.map(&mut work, &mut results, check_task)),
        None => results.extend(work.iter_mut().map(check_task)),
    }
    for ((_, task, _), (_, solved)) in work.drain(..).zip(results.iter_mut()) {
        ctx.join(task);
        if let Some(solved) = solved.take() {
            bounds::absorb(solved)
        }
    }
    results.drain(..).map(|(r, _)| r).find(|r| r.is_err()).unwrap_or(Ok(()))
}

/// Run a typecheck `pass` over `nodes` in [`evaluation_order`]. A module
/// body's errors also carry each statement's origin, the file it is in.
pub(crate) fn typecheck_in_order(
    ctx: &mut CompileCtx,
    nodes: &mut [Node],
    catches: &[usize],
    module: bool,
    mut pass: impl FnMut(&mut Node, &mut CompileCtx) -> Result<()>,
) -> Result<()> {
    for i in evaluation_order(nodes.len(), catches) {
        let n = &mut nodes[i];
        let r = pass(n, ctx);
        statement_result(r, n, module)?
    }
    Ok(())
}

/// Check a block's statements (`typecheck0`) in [`evaluation_order`]. A
/// run of static modules checks in compile tasks, after the statements
/// before it: a body reaches its siblings only through their
/// interfaces (an impl a sibling's body adds undeclared is hidden from
/// it, `Env::hidden_impls`), so no module's check reads another's. The
/// tasks join in order; the first error in order is the block's.
pub(crate) fn typecheck0_statements(
    ctx: &mut CompileCtx,
    nodes: &mut [Node],
    catches: &[usize],
    module: bool,
) -> Result<()> {
    for n in catches.iter().map(|i| &nodes[*i]) {
        if let NodeView::Catch(c) = n.view() {
            statement_result(c.hold_written(ctx), n, module)?
        }
    }
    let order: LPooled<Vec<usize>> = evaluation_order(nodes.len(), catches).collect();
    let mut slots: LPooled<Vec<Option<&mut Node>>> = nodes.iter_mut().map(Some).collect();
    let is_static_module = |n: &Option<&mut Node>| {
        n.as_deref().is_some_and(|n| match n.view() {
            NodeView::Module(m) => m.static_task().is_some(),
            _ => false,
        })
    };
    // a module's check sees no static sibling's undeclared impl, whether
    // it checks in a run or alone
    let siblings: LPooled<Vec<ModPath>> = slots
        .iter()
        .filter(|n| is_static_module(n))
        .filter_map(|n| module_path(n.as_deref()?))
        .collect();
    let mut at = 0;
    while at < order.len() {
        let run =
            order[at..].iter().take_while(|i| is_static_module(&slots[**i])).count();
        if run >= 2 && !RUNTIME_BIND.get() {
            let run_nodes = order[at..at + run]
                .iter()
                .map(|i| slots[*i].take().expect("an order visits each once"));
            typecheck0_modules(ctx, run_nodes, &siblings, module)?;
            at += run;
        } else {
            let n = slots[order[at]].take().expect("an order visits each once");
            let prev = ctx.env.hidden_impls.clone();
            if let NodeView::Module(m) = n.view()
                && m.static_task().is_some()
            {
                let own = m.scope.lexical.clone();
                ctx.env.hidden_impls = Arc::new(hide_siblings(&prev, &siblings, &own));
            }
            let r = {
                let _at = AtStatement::enter(order[at]);
                n.typecheck0(ctx)
            };
            ctx.env.hidden_impls = prev;
            statement_result(r, n, module)?;
            at += 1;
        }
    }
    Ok(())
}

/// The scope of a module statement.
fn module_path(n: &Node) -> Option<ModPath> {
    match n.view() {
        NodeView::Module(m) => Some(m.scope.lexical.clone()),
        _ => None,
    }
}

/// `hidden` and every sibling but `own`.
fn hide_siblings(
    hidden: &[ModPath],
    siblings: &[ModPath],
    own: &ModPath,
) -> Vec<ModPath> {
    hidden.iter().chain(siblings.iter().filter(|p| *p != own)).cloned().collect()
}

/// Check each module of a run in a compile task forked before any runs.
fn typecheck0_modules<'a>(
    ctx: &mut CompileCtx,
    run: impl Iterator<Item = &'a mut Node>,
    siblings: &[ModPath],
    module: bool,
) -> Result<()> {
    let mut run: LPooled<Vec<&mut Node>> = run.collect();
    let mut work: LPooled<Vec<(&mut Node, CompileCtx, TaskId)>> =
        run.iter_mut().map(|n| (&mut **n, ctx.fork(), current_task())).collect();
    for (n, task, _) in work.iter_mut() {
        let own = module_path(n).expect("a run is of modules");
        task.env.hidden_impls =
            Arc::new(hide_siblings(&task.env.hidden_impls, siblings, &own));
    }
    check_in_tasks(ctx, work, module, |n, task| n.typecheck0(task))?;
    // an interface binding takes a sibling's definition only once the
    // run's tasks joined: each task was forked before the others checked
    for n in run.iter() {
        if let NodeView::Module(m) = n.view() {
            m.proxy_lambda_defs(ctx)
        }
    }
    Ok(())
}

/// Run a runtime bind `f` as a compile task of its own. Its cells are top
/// level, as a static bind's are. Binds in parallel branches run
/// concurrently: one that changes a cell the program's compile created is
/// a race.
pub(crate) fn as_runtime_bind<T>(
    ctx: &mut CompileCtx,
    f: impl FnOnce(&mut CompileCtx) -> Result<T>,
) -> Result<T> {
    let names = ctx.pending_names.len();
    let _task = InTask::enter(new_task());
    let _level = AtLevel::enter(Level::TOP);
    let res = {
        let _restore = Restore::replace(&RUNTIME_BIND, true);
        f(ctx)
    };
    // a runtime bind elaborates: what it defers is no check's
    ctx.pending_names.truncate(names);
    res
}

/// A statement's `typecheck1`.
fn typecheck1_statement(n: &mut Node, ctx: &mut CompileCtx) -> Result<()> {
    n.typecheck1(ctx)
}

/// Elaborate a body's statements (`typecheck1`) in [`evaluation_order`],
/// each in a compile task forked from
/// the body's state before any runs: no statement's elaboration reads
/// another's. The tasks join in order; the first error in order is the
/// body's. A bind at run time elaborates them in order on its own
/// thread: an activation's body is small, and waking the pool for it
/// costs more than its work.
pub(crate) fn typecheck1_statements(
    ctx: &mut CompileCtx,
    nodes: &mut [Node],
    catches: &[usize],
    module: bool,
) -> Result<()> {
    let order: LPooled<Vec<usize>> = evaluation_order(nodes.len(), catches).collect();
    if order.len() < 2 || RUNTIME_BIND.get() {
        return typecheck_in_order(ctx, nodes, catches, module, typecheck1_statement);
    }
    let mut slots: LPooled<Vec<Option<&mut Node>>> = nodes.iter_mut().map(Some).collect();
    let work: LPooled<Vec<(&mut Node, CompileCtx, TaskId)>> = order
        .iter()
        .map(|i| {
            let n = slots[*i].take().expect("an order visits each once");
            (n, ctx.fork(), new_task())
        })
        .collect();
    check_in_tasks(ctx, work, module, typecheck1_statement)
}

impl Block {
    /// Whether a `catch` covers the block's value, its last child.
    pub(crate) fn value_is_caught(&self) -> bool {
        !self.catches.is_empty()
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let module = bool::decode(buf)?;
        let declared = Option::<ModPath>::decode(buf)?;
        let spec = image::LazySpec::decode(buf)?;
        let children = decode_nodes(ctx, buf)?.into_boxed_slice();
        let catches = decode_catches(buf, children.len())?;
        let runs = Runs::image_decode(buf, children.len())?;
        Ok(Self::with(module, declared, spec, children, catches, runs))
    }
}

impl Block {
    /// Why the block has no value: its last statement's account, or,
    /// where it is what a seq lowered to, its machine's.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        cx.lets(self.children.iter());
        let machine = self.children.iter().find_map(|c| match c.view() {
            NodeView::SeqMachine(m) => Some(m),
            _ => None,
        });
        match (machine, self.children.last()) {
            (Some(m), _) => m.explain(cx, self.children.iter(), out),
            (None, Some(last)) => cx.explain(last, out),
            (None, None) => (),
        }
    }
}

impl Update for Block {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.children.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.children.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Block, buf);
        self.module.encode(buf)?;
        self.declared.encode(buf)?;
        self.spec.encode(buf)?;
        encode_nodes(&self.children, buf)?;
        image::slice_encode(&self.catches, buf)?;
        self.runs.image_encode(buf)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.for_each_child_mut(&mut |c| c.delete(ctx));
        if let Some(scope) = &self.declared {
            // XCR gemini for gemini: [bug/high] Plain static modules without a `.gxi`
            // (`ModuleKind::Resolved { sig: None }`) compile to `Block` with `declared:
            // Some(scope)` rather than `Module`, and `Block::delete` still calls
            // `unbind_lexical_under(scope)` without `clear_names_under` (omitted by
            // `nc-09`). Deleting such a module leaves its `ScopeNames` in global
            // `ctx.env.names` whenever `input` is `None` or another binding from the
            // same compile input keeps its `InputHold` alive across `Env::sweep_names`.
            // If a sandboxed `mod m dynamic` with no `use` in `sig` is later compiled
            // at the same path, `bind_sig` never displaces that entry and
            // `Module::compile_dynamic` passes the leaked `ScopeNames` into
            // `Env::imported_view`, granting the untrusted dynamic body every import
            // the deleted module had (and recompiling a plain static module inherits
            // stale imports or hits redeclaration conflicts). Call
            // `ctx.env.clear_names_under(scope,
            // Some(&crate::env::InputHold::default()))` before
            // `unbind_lexical_under(scope)` in `Block::delete`, matching
            // `Module::delete`'s `Body::Static` path. Found by reading; not run.
            // (x-xcr-calls-traits-09)
            // 2026-12-13 gemini: Called ctx.env.clear_names_under(scope,
            // Some(&InputHold::default())) before unbind_lexical_under in
            // Block::delete; unit-tested in
            // node::tests::block_delete_clears_scope_names.
            ctx.env.clear_names_under(scope, Some(&crate::env::InputHold::default()));
            ctx.env.unbind_lexical_under(scope);
        }
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if self.catches.is_empty()
            && self.lets.is_none()
            && !Runs::forks(ctx, self.children.len())
        {
            let mut res = TagValue::phantom_ref();
            for n in &mut self.children {
                if ctx.control.interrupted() {
                    return TagValue::phantom_ref();
                }
                res = n.update(ctx);
            }
            return if self.module { TagValue::phantom_ref() } else { res };
        }
        let res = self.runs.update(ctx, &mut self.children, &self.catches, self.module);
        if Lets::take_mark(&self.lets) {
            match self.module {
                true => {
                    self.reraised = true;
                    self.around.iter().for_each(Lets::mark)
                }
                false => self.take_back_reraised(ctx),
            }
        }
        match res {
            Some(tv) if !self.module => self.resident.set(tv),
            _ => TagValue::phantom_ref(),
        }
    }

    fn typ(&self) -> &Type {
        self.children.last().map(|n| n.typ()).unwrap_or(Type::BOTTOM)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        typecheck0_statements(ctx, &mut self.children, &self.catches, self.module)
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut lambda::InstanceTypes,
    ) -> Result<()> {
        typecheck_in_order(
            ctx,
            &mut self.children,
            &self.catches,
            self.module,
            |n, ctx| n.typecheck0_instance(ctx, types),
        )
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        typecheck1_statements(ctx, &mut self.children, &self.catches, self.module)
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Block(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        if self.module {
            // a module's binds must publish to the persistent env; fused
            // into a parent region they would become SSA locals
            bail!("emit_clif: module statement is structure, not computation")
        }
        emit_block_node(cx, &self.children)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_each(ctx, self.children.iter_mut(), |n, _, ctx| fuse(n, ctx))?;
        Ok(None)
    }
}

#[derive(Debug)]
pub struct StringInterpolate {
    /// set by `sleep()`, taken by the next update
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub(crate) typs: Box<[Type]>,
    pub args: Box<[Node]>,
    resident: TagValue,
    pub(crate) fork: ForkSite,
}

impl StringInterpolate {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        typs: Box<[Type]>,
        args: Box<[Node]>,
        fork: ForkSite,
    ) -> Node {
        Node::new(Self {
            spec,
            typ,
            typs,
            args,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
            fork,
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let typs = Vec::<Type>::decode(buf)?.into_boxed_slice();
        let args = decode_nodes(ctx, buf)?.into_boxed_slice();
        let fork = ForkSite::image_decode(buf)?;
        Ok(Self::with(spec, typ, typs, args, fork))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &[Expr],
    ) -> Result<Node> {
        let args: Box<[Node]> = args
            .iter()
            .map(|e| compile(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<_>>()?;
        let typs = args.iter().map(|n| n.typ().clone()).collect();
        let typ = Type::Primitive(Typ::String.into());
        Ok(Self::with(spec, typ, typs, args, Default::default()))
    }
}

impl Update for StringInterpolate {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.args.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.args.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::StringInterpolate, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        image::slice_encode(&self.typs, buf)?;
        encode_nodes(&self.args, buf)?;
        self.fork.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        use std::fmt::Write;
        // rendered under the value-hook loan so a core `Display` impl on
        // an abstract part applies (`coretraits::with_value_display_hooks`)
        let (tag, prods) = gather(ctx, &mut self.args, &mut self.fork);
        dense_gate!(self, tag, tag.is_bottom());
        let mut buf: LPooled<String> = LPooled::take();
        coretraits::with_value_display_hooks(ctx, |env| {
            for (typ, tv) in self.typs.iter().zip(prods.iter()) {
                tv.with_value(|v| match v {
                    Value::String(s) => write!(buf, "{s}"),
                    v => write!(buf, "{}", TVal { env, typ, v }),
                })
                .unwrap()
            }
        });
        self.resident.set(TagValue::tagged(Value::String(buf.as_str().into()), tag))
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        for n in &mut self.args {
            n.sleep(ctx);
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts(self.args.iter_mut(), ctx)
    }

    typed_by_row!(children);

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        for (i, a) in self.args.iter_mut().enumerate() {
            wrap!(a, a.typecheck1(ctx))?;
            // a cell still open at tc0 is bound by now
            self.typs[i] = part_type(a.typ());
        }
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::StringInterpolate(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_string_interpolate_node(cx, &self.args, &self.typs)
    }
}

/// A part's type for the typed printer: dereferenced at the top, `Any`
/// for an open cell.
fn part_type(t: &Type) -> Type {
    t.with_deref(|t| match t {
        None => Type::Any,
        Some(t) => t.clone(),
    })
}

#[derive(Debug)]
pub struct Connect {
    pub(crate) spec: Arc<Expr>,
    pub(super) node: Node,
    pub(crate) id: BindId,
}

/// Where a connect's target name is written, past a `*`.
fn target_pos(spec: &Expr) -> crate::SourcePosition {
    match &spec.kind {
        ExprKind::Connect { at, .. } => at.get().unwrap_or(spec.pos),
        _ => spec.pos,
    }
}

/// Whether a binding declared in `bind.scope` may be written directly
/// (via `<-` or `&mut`) from `scope`: only within the same module.
pub(crate) fn check_same_module_write(
    bind: &env::Bind,
    scope: &Scope,
    by_ref: bool,
) -> Result<()> {
    let owner = crate::mod_root(&bind.scope);
    let here = crate::mod_root(&scope.lexical);
    if owner == here {
        return Ok(());
    }
    let what = match by_ref {
        true => "take a writable reference (&mut) to",
        false => "write",
    };
    let owner_name = graphix_types::written_scope(owner);
    let owner_desc = match owner_name.as_str() {
        "/" => CompactString::const_new("the root module"),
        path => {
            let mut s = CompactString::const_new("module ");
            for (i, part) in netidx_core::path::Path::parts(path).enumerate() {
                if i > 0 {
                    s.push_str("::");
                }
                s.push_str(part);
            }
            s
        }
    };
    bail!(
        "cannot {what} `{}`: it belongs to {owner_desc}, not this module; \
         export a `&mut` reference or a setter function to allow writes from outside",
        bind.name
    )
}

impl Connect {
    fn with(spec: Arc<Expr>, node: Node, id: BindId) -> Node {
        Node::new(Self { spec, node, id })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let node = decode_node(ctx, buf)?;
        let id = BindId::decode(buf)?;
        Ok(Self::with(spec, node, id))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
        value: &Expr,
    ) -> Result<Node> {
        let id =
            match ctx.env.lookup_bind(&scope.lexical, name).map_err(|e| e.at(&spec))? {
                None => bailat!(spec, "{name} is undefined"),
                Some((_, b)) => b.id,
            };
        if ctx.env.ide.is_lsp() {
            ctx.env.push_reference(ReferenceSite {
                pos: target_pos(&spec),
                ori: spec.ori.clone(),
                scope: scope.lexical.clone(),
                name: name.clone(),
                bind_id: id,
            });
        }
        if let Some(bind) = ctx.env.by_id.get(&id) {
            check_same_module_write(bind, scope, false).map_err(|e| e.at(&spec))?;
        }
        // a `<-` target is never a static call target
        ctx.mark_connect_target(id).map_err(|e| e.at(&spec))?;
        let mut node = compile(ctx, flags, value.clone(), scope, top_id)?;
        // a generalized binding names what is written to it
        if ctx.env.poly_binds.contains(&id) {
            bind::name_value(&mut node, true);
        }
        Ok(Self::with(spec, node, id))
    }
}

impl Update for Connect {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.node)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.node)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Connect, buf);
        self.spec.encode(buf)?;
        self.node.image_encode(buf)?;
        self.id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // only a fired RHS writes
        let tv = self.node.update(ctx);
        if ctx.control.interrupted() {
            return TagValue::phantom_ref();
        }
        if tv.is_fired() {
            ctx.rt.set_var(self.id, tv.value_cloned())
        }
        TagValue::phantom_ref()
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.node], ctx)
    }

    // The target's type is its binding's row: the write was judged in
    // the check.
    typed_by_row!(source);

    fn view(&self) -> NodeView<'_> {
        NodeView::Connect(self)
    }

    fn emit_clif(&self, _cx: &mut BodyCx) -> Result<CompiledExpr> {
        Err(anyhow!("emit_clif: connect is an effect — node-walks"))
    }
}

/// Where a write through a reference lands: a bound variable, or a
/// place inside one (`design/place_references.md`).
#[derive(Debug, Clone, PartialEq)]
pub enum WriteTarget {
    Bind(BindId),
    Place(BindId, place::Path),
}

#[derive(Debug)]
pub struct ConnectDeref {
    pub(crate) spec: Arc<Expr>,
    pub(super) rhs: Node,
    pub(crate) src_id: BindId,
    /// The reference's cell; where it writes is resolved at each write,
    /// so a moving place writes where its key names then.
    pub(super) cell: Option<BindId>,
    pub(super) top_id: ExprId,
    /// Whether the reference has resolved to a real cell since birth.
    arrived: bool,
    /// The value the RHS wrote before the reference arrived: its first
    /// target lands it. A reference that goes bottom after having arrived
    /// drops the write, as does sleeping before arrival.
    pending: Option<Value>,
    slept: WakeBit,
}

impl ConnectDeref {
    fn with(spec: Arc<Expr>, rhs: Node, src_id: BindId, top_id: ExprId) -> Node {
        Node::new(Self {
            spec,
            rhs,
            src_id,
            cell: None,
            top_id,
            arrived: false,
            pending: None,
            slept: WakeBit::default(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let rhs = decode_node(ctx, buf)?;
        let src_id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let reader = ctx.late_reader(top_id);
        ctx.record_reader(src_id, reader);
        Ok(Self::with(spec, rhs, src_id, top_id))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        name: &ModPath,
        value: &Expr,
    ) -> Result<Node> {
        let src_id =
            match ctx.env.lookup_bind(&scope.lexical, name).map_err(|e| e.at(&spec))? {
                None => bailat!(spec, "{name} is undefined"),
                Some((_, b)) => b.id,
            };
        if ctx.env.ide.is_lsp() {
            ctx.env.push_reference(ReferenceSite {
                pos: target_pos(&spec),
                ori: spec.ori.clone(),
                scope: scope.lexical.clone(),
                name: name.clone(),
                bind_id: src_id,
            });
        }
        let reader = ctx.late_reader(top_id);
        ctx.record_reader(src_id, reader);
        let rhs = compile(ctx, flags, value.clone(), scope, top_id)?;
        Ok(Self::with(spec, rhs, src_id, top_id))
    }

    /// The cell a delivered reference value names; where a write lands
    /// is resolved from it at the write (`ExecCtx::write_target`).
    fn cell(tv: &TagValue) -> Option<BindId> {
        if tv.tag().is_bottom() {
            return None;
        }
        tv.with_value(bind::ref_cell)
    }
}

impl Update for ConnectDeref {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.rhs)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.rhs)
    }

    /// `target` is resolved at update: a resolved one is runtime state.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.cell.is_some() || self.arrived || self.pending.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::ConnectDeref, buf);
        self.spec.encode(buf)?;
        self.rhs.image_encode(buf)?;
        self.src_id.encode(buf)?;
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // a fired RHS writes; a write before the reference first arrives
        // lands when the reference fires its first target; a reference that
        // goes bottom after arrival drops writes, and sleep drops pending
        let woke = self.slept.take();
        if woke && ctx.event.born() {
            self.cell = None;
            self.arrived = false;
            self.pending = None;
        }
        let written = {
            let tv = self.rhs.update(ctx);
            if ctx.control.interrupted() {
                return TagValue::phantom_ref();
            }
            let t = tv.tag();
            (t.is_fired() && !t.is_bottom()).then(|| tv.value_cloned())
        };
        let mut r_fired = false;
        // XCR gemini for gemini: [bug/high] `ConnectDeref::update` reads
        // `ctx.event.variables` and `late_fire` directly and falls back to `read_var`
        // only when `self.cell.is_none() || woke`, bypassing same-cycle `rt.store`
        // updates written via `ExecCtx::stand` (such as quiet `Tag::MOVED` or
        // `STALE_BOTTOM | MOVED` formal arguments from `publish_production` in
        // `CallSite` and `WrapperApply` in `queuefn`). In addition,
        // `ConnectDeref::cell` does not reject bottom `TagValue`s and `update` does not
        // clear `self.cell` when waking to an absent variable. Once `self.cell` is
        // populated, a quiet `Tag::MOVED` retarget of a formal `&mut` reference leaves
        // `*r <- v` silently writing to the stale (or bottomed) variable while `*r`
        // reads the new target. Read `self.src_id` through `read_var_by`, refresh
        // `self.cell` and `r_fired` on `VarRead::Delivered` and `VarRead::Late` (and on
        // `Standing`/`None` when `self.cell.is_none() || woke`), guard
        // `ConnectDeref::cell` with `!tv.tag().is_bottom()`, and drop the duplicate
        // fork `note_read`. probe:
        // design/review-2026-12-12/repro/c-node-mod-connect-deref-misses-stand.gx
        // (c-node-mod-05)
        // 2026-12-13 gemini: Read ConnectDeref::src_id via read_var_by, guarded cell
        // extraction with !tv.tag().is_bottom(), cleared stale cell on bottom/absent,
        // and dropped duplicate fork note_read; pinned in
        // lang::cr_w2c::c_node_mod_05_connect_deref_tracks_stand_move.
        match read_var_by(ctx, &self.src_id, self.top_id, None) {
            Some(VarRead::Delivered(tv) | VarRead::Late(tv)) => {
                r_fired = tv.tag().triggers();
                self.cell = Self::cell(tv);
            }
            Some(VarRead::Standing((tv, _))) if self.cell.is_none() || woke => {
                self.cell = Self::cell(tv);
            }
            None if woke => {
                self.cell = None;
            }
            Some(VarRead::Standing(_)) | None => (),
        }
        if self.cell.is_some() {
            self.arrived = true;
        }
        let addressless = self.arrived && self.cell.is_none();
        let rhs_fired = written.is_some();
        if addressless {
            self.pending = None;
        } else if rhs_fired {
            self.pending = written;
        }
        if let Some(cell) = self.cell
            && (rhs_fired || r_fired)
            && let Some(v) = self.pending.take()
        {
            match ctx.write_target(cell) {
                Some(WriteTarget::Bind(id)) => ctx.rt.set_var(id, v),
                Some(WriteTarget::Place(root, path)) => {
                    ctx.rt.patch_var(root, path, v, Some(self.spec.clone()))
                }
                None => (),
            }
        }
        TagValue::phantom_ref()
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        Type::BOTTOM
    }

    fn refs(&self, refs: &mut Refs) {
        refs.read(self.src_id);
        self.rhs.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let reader = ctx.late_reader(self.top_id);
        ctx.unref_reader(self.src_id, reader);
        self.rhs.delete(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.pending = None;
        self.rhs.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.rhs], ctx)
    }

    // The target's type is its binding's row: the write was judged in
    // the check.
    typed_by_row!(source);

    fn view(&self) -> NodeView<'_> {
        NodeView::ConnectDeref(self)
    }
}

#[derive(Debug)]
pub struct TypeCast {
    slept: WakeBit,
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub target: Type,
    pub n: Node,
    /// The source can hold a reference: every value casts to the cast
    /// error. Known only once the source's type is, so the check refuses
    /// what it can see and an instance of a generic body fails here.
    src_ref: bool,
    pub(crate) check_keys: bool,
    resident: TagValue,
}

impl TypeCast {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        target: Type,
        n: Node,
        src_ref: bool,
        check_keys: bool,
    ) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            spec,
            typ,
            target,
            n,
            src_ref,
            check_keys,
            resident: TagValue::phantom(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let target = Type::decode(buf)?;
        let n = decode_node(ctx, buf)?;
        let src_ref = n.typ().holds_ref(&ctx.env);
        let check_keys = target.holds_abstract(&ctx.env);
        Ok(Self::with(spec, typ, target, n, src_ref, check_keys))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        expr: &Expr,
        typ: &Type,
    ) -> Result<Node> {
        let n = compile(ctx, flags, expr.clone(), scope, top_id)?;
        let target = typ.scope_refs(&scope.lexical);
        crate::warn_later_block_names(ctx, flags, &target)?;
        target.refuse_quantified_fns(&ctx.env).at(&spec)?;
        if let Some(name) = target.trait_as_type(&ctx.env) {
            bailat!(
                spec,
                "trait {name} used as a type: a trait is a bound — write it as a \
                 parameter's type (`fn(x: {name})`) or a quantifier's (`fn<'a: {name}>`)"
            )
        }
        target.check_cast(&ctx.env).at(&spec)?;
        let typ = Type::union(&ctx.env, &[&target, &CAST_ERR])?;
        Ok(Self::with(spec, typ, target, n, false, true))
    }
}

impl Update for TypeCast {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.n)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.n)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::TypeCast, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.target.encode(buf)?;
        self.n.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.n.update(ctx);
        let tag = tv.tag();
        dense_gate!(self, tag, tag.is_bottom());
        let v = tv.value_cloned();
        let v = if self.src_ref {
            errf!(CAST_ERR_TAG, "can't cast a reference")
        } else {
            let (target, src) = (&self.target, self.n.typ());
            let v = coretraits::with_display_hooks(ctx, |env| {
                target
                    .cast_with(
                        env,
                        Some(src),
                        v,
                        CastInput::Data,
                        self.check_keys,
                        Unnamed::Refused,
                    )
                    .unwrap_or_else(|e| e)
            });
            if ctx.control.interrupted() {
                return self.resident.ride();
            }
            v
        };
        self.resident.set(TagValue::tagged(v, tag))
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.n.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.n], ctx)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        crate::defer_written_names(ctx, &self.target, &self.spec)?;
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx))?;
        if self.n.typ().holds_ref(&ctx.env) {
            bailat!(self.spec, "can't cast a reference")
        }
        if self.target.holds_uncastable(&ctx.env) {
            bailat!(
                self.spec,
                "can't cast to {}: it holds an abstract type with no Cast implementation",
                self.target
            )
        }
        self.target.check_cast_from(&ctx.env, self.n.typ()).at(&self.spec)?;
        Ok(())
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0_instance(ctx, types))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        wrap!(self.n, self.n.typecheck1(ctx))?;
        self.src_ref = self.n.typ().holds_ref(&ctx.env);
        self.check_keys = self.target.holds_abstract(&ctx.env);
        Ok(())
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::TypeCast(self)
    }

    fn standing(&self) -> Option<&TagValue> {
        Some(&self.resident)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        if self.src_ref {
            bail!("a cast of a reference does not emit CLIF")
        }
        emit_cast_node(cx, &self.n, &self.target, self.spec.id)
    }
}

/// `never<T>(args…)`: produces nothing, ever; its arguments stay live
/// and are consumed. Typed `T` where given, bottom otherwise — known at
/// compile time, so a select unions it away and a field or argument
/// carries the declared shape.
#[derive(Debug)]
pub struct Never {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub n: Box<[Node]>,
}

impl Never {
    fn with(spec: Arc<Expr>, typ: Type, n: Box<[Node]>) -> Node {
        Node::new(Self { spec, typ, n })
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &Option<Arc<Type>>,
        args: &[Expr],
    ) -> Result<Node> {
        let n = args
            .iter()
            .map(|e| compiler::compile_sink(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<Box<[_]>>>()?;
        let typ = match typ {
            Some(t) => {
                let t = lambda::body_annotation(ctx, t, &scope.lexical);
                crate::warn_later_block_names(ctx, flags, &t)?;
                t.rewrite_trait_args(&ctx.env)?
            }
            None => Type::Bottom,
        };
        Ok(Self::with(spec, typ, n))
    }
}

impl Never {
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = decode_nodes(ctx, buf)?.into_boxed_slice();
        Ok(Self::with(spec, typ, n))
    }
}

impl Update for Never {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.n.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.n.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Never, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        encode_nodes(&self.n, buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        for n in self.n.iter_mut() {
            n.update(ctx);
        }
        TagValue::phantom_ref()
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts(self.n.iter_mut(), ctx)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        crate::defer_written_names(ctx, &self.typ, &self.spec)?;
        // each application of a definition T names holds its parameter
        // bounds, as where a contains expands it
        fn applications(t: &Type, env: &env::Env, r: &mut Result<()>) {
            if r.is_err() {
                return;
            }
            if let Type::Ref(tr) = t
                && tr.resolve_in(env).is_some()
            {
                *r = t.lookup_ref(env).map(|_| ());
            }
            crate::stack::ensure_sufficient(|| {
                t.for_each_child(&mut |c| applications(c, env, r))
            })
        }
        let mut r = Ok(());
        applications(&self.typ, &ctx.env, &mut r);
        wrap!(self, r)?;
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0(ctx))
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut lambda::InstanceTypes,
    ) -> Result<()> {
        self.typecheck0_with(ctx, &mut |n, ctx| n.typecheck0_instance(ctx, types))
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Never(self)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        emit_never_node(cx, &self.n, &self.typ)
    }
}

#[derive(Debug)]
pub struct Any {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub n: Box<[Node]>,
    resident: TagValue,
    /// The child whose production the resident is.
    from: Option<usize>,
    slept: WakeBit,
}

impl Any {
    fn with(spec: Arc<Expr>, typ: Type, n: Box<[Node]>) -> Node {
        Node::new(Self {
            spec,
            typ,
            n,
            resident: TagValue::phantom(),
            from: None,
            slept: WakeBit::default(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let n = decode_nodes(ctx, buf)?.into_boxed_slice();
        Ok(Self::with(spec, typ, n))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        args: &[Expr],
    ) -> Result<Node> {
        let n = args
            .iter()
            .map(|e| compile(ctx, flags, e.clone(), scope, top_id))
            .collect::<Result<Box<[_]>>>()?;
        Ok(Self::with(spec, Type::empty_tvar(), n))
    }
}

impl Update for Any {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.n.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.n.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Any, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        encode_nodes(&self.n, buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // the first triggering value-bearing production wins; a
        // triggering bottom never beats one (`any(risky?, default)`); at a
        // wake, or when the child the resident came from moves to bottom,
        // the resident stands bottom, moved

        // XCR gemini for gemini: [bug/high] `Any::update` consumes `self.slept.take()`
        // without resetting `self.resident` and `self.from` when `woke &&
        // ctx.event.born()`, unlike `Sample::update`, `ConnectDeref::update`,
        // `Select::update`, and `CallSite::update_call`. Across `seq` step rebirth
        // (`View::Step`), when a previously winning `live(...)` input stands non-bottom
        // and quiet on Run 2, `Any::update` rides Run 1's stale resident instead of
        // starting bottom and waiting, causing the `seq` step to complete Run 2
        // immediately with Run 1's stale answer and drop Run 2's actual event. Reset
        // `self.resident = TagValue::phantom()` and `self.from = None` immediately
        // after `let woke = self.slept.take()` when `woke && ctx.event.born()`. probe:
        // design/review-2026-12-12/repro/x-engine-firing-any-seq-rebirth.gx
        // (x-engine-firing-05)
        // 2026-12-13 gemini: Reset Any::resident and Any::from when woke &&
        // ctx.event.born() after self.slept.take(); pinned in
        // lang::cr_w2c::x_engine_firing_05_any_resets_on_seq_rebirth.
        let woke = self.slept.take();
        if woke && ctx.event.born() {
            self.resident = TagValue::phantom();
            self.from = None;
        }
        let mut winner: Option<(usize, TagValue)> = None;
        let mut bottomed = false;
        let mut lost = false;
        for (i, s) in self.n.iter_mut().enumerate() {
            let tv = s.update(ctx);
            let tag = tv.tag();
            if tag.triggers() {
                if tag.is_bottom() {
                    bottomed = true;
                } else if winner.is_none() {
                    winner = Some((i, tv.clone()));
                }
            } else if (woke || tag.moved()) && tag.is_bottom() && self.from == Some(i) {
                lost = true;
            }
        }
        match winner {
            Some((i, tv)) => {
                self.from = Some(i);
                self.resident.set(tv)
            }
            None if bottomed => {
                self.from = None;
                self.resident.set_bottom(true)
            }
            None if lost => {
                self.from = None;
                self.resident.set_bottom_as(Tag::MOVED)
            }
            None => self.resident.ride(),
        }
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.n.iter_mut().for_each(|n| n.sleep(ctx))
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts(self.n.iter_mut(), ctx)
    }

    typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::Any(self)
    }
}

/// How `~` answers a trigger that finds its RHS absent.
#[derive(Debug)]
enum Banking {
    /// `~!`: the trigger produces bottom and banks nothing.
    Strict,
    /// `~`: one answer is owed however many triggers found the RHS
    /// absent, given from the held RHS in the cycle it arrives.
    One { owed: bool },
    /// `BinOp::BankedSample` (the `seqq` request queue): an answer per
    /// trigger, paired with its captured RHS.
    Each(Payments),
}

/// The private variable a [`Banking::Each`] sample pays through.
#[derive(Debug)]
struct Payments {
    id: BindId,
    /// Paid through `id` and not yet received.
    sent: usize,
    /// The first `sent` entries have been mailed but not received.
    pending: LPooled<VecDeque<Payment>>,
}

#[derive(Debug)]
enum Payment {
    Waiting(Value),
    Ready(Value),
}

impl Payments {
    fn new(id: BindId) -> Self {
        Self { id, sent: 0, pending: LPooled::take() }
    }

    fn update(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        trigger: &TagValue,
        arg: Option<&Value>,
    ) -> Option<TagValue> {
        if trigger.is_fired() {
            self.pending.push_back(Payment::Waiting(trigger.value_cloned()));
        }
        let mut answer = ctx.event.variables.get(&self.id).cloned();
        if answer.is_some() {
            self.sent -= 1;
            self.pending.pop_front().expect("a sent payment is pending");
        }
        for payment in self.pending.iter_mut().skip(self.sent) {
            if let Payment::Waiting(request) = payment {
                let Some(arg) = arg else { break };
                *payment =
                    Payment::Ready(crate::rep::tuple([request.clone(), arg.clone()]));
            }
        }
        if answer.is_none()
            && self.sent == 0
            && matches!(self.pending.front(), Some(Payment::Ready(_)))
            && let Some(Payment::Ready(value)) = self.pending.pop_front()
        {
            answer = Some(TagValue::fired(value));
        }
        for payment in self.pending.iter().skip(self.sent) {
            let Payment::Ready(value) = payment else { break };
            ctx.rt.set_var(self.id, value.clone());
            self.sent += 1;
        }
        answer
    }
}

impl Banking {
    /// A sample's banking: strict (`None`), one answer owed, or each paid
    /// through the variable `pay`, which the sample at `top_id` reads.
    fn new(ctx: &mut CompileCtx, owed: Option<Option<BindId>>, top_id: ExprId) -> Self {
        match owed {
            None => Banking::Strict,
            Some(None) => Banking::One { owed: false },
            Some(Some(pay)) => {
                ctx.record_ref(pay, top_id);
                Banking::Each(Payments::new(pay))
            }
        }
    }
    fn result_type(&self, trigger: &Type, arg: &Type) -> Type {
        match self {
            Self::Each(_) => {
                Type::Tuple(GcSlice::from_iter([trigger.clone(), arg.clone()]))
            }
            Self::Strict | Self::One { .. } => arg.clone(),
        }
    }
}

/// What a banking sample owes the triggers that found its argument absent.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Owed {
    /// One payment however many fired: `~`.
    One,
    /// A payment per trigger: the `seqq` request queue's
    /// (`BinOp::BankedSample`).
    Each,
}

#[derive(Debug)]
pub struct Sample {
    pub(crate) spec: Arc<Expr>,
    banking: Banking,
    pub typ: Type,
    top_id: ExprId,
    pub trigger: Node,
    pub arg: Held,
    resident: TagValue,
    slept: WakeBit,
}

impl Sample {
    fn with(
        spec: Arc<Expr>,
        banking: Banking,
        typ: Type,
        top_id: ExprId,
        trigger: Node,
        arg: Held,
    ) -> Node {
        Node::new(Self {
            spec,
            banking,
            typ,
            top_id,
            trigger,
            arg,
            resident: TagValue::phantom(),
            slept: WakeBit::default(),
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let banking = Banking::new(ctx, Option::<Option<BindId>>::decode(buf)?, top_id);
        let trigger = decode_node(ctx, buf)?;
        let arg = Held::image_decode(ctx, buf)?;
        Ok(Self::with(spec, banking, typ, top_id, trigger, arg))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        lhs: &Arc<Expr>,
        rhs: &Arc<Expr>,
        owed: Option<Owed>,
    ) -> Result<Node> {
        let pay = owed.map(|owed| match owed {
            Owed::One => None,
            Owed::Each => Some(BindId::new()),
        });
        let banking = Banking::new(ctx, pay, top_id);
        let trigger = compile(ctx, flags, (**lhs).clone(), scope, top_id)?;
        let arg = Held::new(compile(ctx, flags, (**rhs).clone(), scope, top_id)?);
        let typ = banking.result_type(trigger.typ(), arg.node.typ());
        Ok(Self::with(spec, banking, typ, top_id, trigger, arg))
    }

    /// The payment variable of a [`Banking::Each`] sample.
    fn pay_id(&self) -> Option<BindId> {
        match &self.banking {
            Banking::Strict | Banking::One { .. } => None,
            Banking::Each(pay) => Some(pay.id),
        }
    }
}

impl Sample {
    /// Why the sample has no value: its trigger has not fired, or what
    /// it samples has none. One a lowering wrote says nothing of itself.
    pub(crate) fn explain<'a>(&'a self, cx: &mut Explain<'a>, out: &mut Vec<Because>) {
        if explain::valued(&self.resident) {
            return;
        }
        let held = self.arg.value.is_some();
        let mut parts = Vec::new();
        cx.explain(&self.trigger, &mut parts);
        if !held {
            cx.explain(&self.arg.node, &mut parts)
        }
        match self.spec.reads_lowered() {
            true => out.append(&mut parts),
            false => {
                let spec = self.spec.clone();
                out.push(Because::Of { spec, note: Note::Sample { held }, parts })
            }
        }
    }
}

impl Update for Sample {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.trigger);
        f(&self.arg.node)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.trigger);
        f(&mut self.arg.node)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::Sample, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.top_id.encode(buf)?;
        let banking = match &self.banking {
            Banking::Strict => None,
            Banking::One { owed: false } => Some(None),
            Banking::Each(pay) if pay.pending.is_empty() && pay.sent == 0 => {
                Some(Some(pay.id))
            }
            Banking::One { .. } | Banking::Each(_) => {
                return Err(PackError::Application(image::NOT_QUIESCENT));
            }
        };
        banking.encode(buf)?;
        self.trigger.image_encode(buf)?;
        self.arg.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if self.slept.take() && ctx.event.born() {
            self.resident = TagValue::phantom();
            match &mut self.banking {
                Banking::Strict => (),
                Banking::One { owed } => *owed = false,
                Banking::Each(pay) => pay.pending.clear(),
            }
        }
        let trigger = self.trigger.update(ctx);
        let fired = trigger.is_fired();
        let arg_tag = self.arg.update(ctx);
        let owed = match &mut self.banking {
            Banking::Strict => {
                return match (fired, self.arg.value.as_ref(), self.arg.tag.is_bottom()) {
                    (true, Some(v), false) => {
                        self.resident.set(TagValue::fired(v.clone()))
                    }
                    (true, _, _) => self.resident.set_bottom(true),
                    (false, _, _) => self.resident.ride(),
                };
            }
            Banking::One { owed } => {
                *owed |= fired;
                owed
            }
            Banking::Each(pay) => {
                let arg = self.arg.value.as_ref().filter(|_| !self.arg.tag.is_bottom());
                return match pay.update(ctx, trigger, arg) {
                    Some(tv) => self.resident.set(tv),
                    None => self.resident.ride(),
                };
            }
        };

        let live = self.arg.value.as_ref().filter(|_| !self.arg.tag.is_bottom());
        match live {
            Some(value) if *owed && (fired || arg_tag.triggers()) => {
                *owed = false;
                self.resident.set(TagValue::fired(value.clone()))
            }
            _ => self.resident.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(id) = self.pay_id() {
            ctx.release_var(id, self.top_id);
        }
        self.arg.node.delete(ctx);
        self.trigger.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        match &mut self.banking {
            Banking::Strict => (),
            Banking::One { owed } => *owed = false,
            Banking::Each(pay) if pay.sent > 0 => {
                ctx.release_var(pay.id, self.top_id);
                pay.id = BindId::new();
                ctx.ref_var(pay.id, self.top_id);
                pay.sent = 0;
            }
            Banking::Each(_) => (),
        }
        self.arg.sleep(ctx);
        self.trigger.sleep(ctx);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse_parts([&mut self.trigger, &mut self.arg.node], ctx)
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn refs(&self, refs: &mut Refs) {
        if let Some(id) = self.pay_id() {
            refs.read(id);
        }
        refs.banked += 1;
        self.arg.node.refs(refs);
        refs.banked -= 1;
        self.trigger.refs(refs);
    }

    typed_by_row!(children);

    fn view(&self) -> NodeView<'_> {
        NodeView::Sample(self)
    }
}

impl ExplicitParens {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        wrap!(self.n, child(&mut self.n, ctx))
    }
}

impl StringInterpolate {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        for (i, a) in self.args.iter_mut().enumerate() {
            wrap!(a, child(a, ctx))?;
            self.typs[i] = part_type(a.typ());
        }
        Ok(())
    }
}

impl Connect {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.node, child(&mut self.node, ctx))?;
        if !check {
            return Ok(());
        }
        let bind = match ctx.env.by_id.get(&self.id) {
            None => bail!("BUG missing bind {:?}", self.id),
            Some(bind) => bind,
        };
        // a binding generalized before the write holds what is written
        // as its every instance: a copy of its type, the variables rigid
        let generic = ctx.env.poly_binds.contains(&self.id);
        // a read of a generic name writes the scheme it names: a copy of
        // the scheme is held to the binding, as a lambda's is, never the
        // read's own instance
        let scheme = generic.then(|| bind::read_scheme(&ctx.env, &self.node)).flatten();
        let mut copies: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let written = &bounds::instantiate_through(
            scheme.as_ref().unwrap_or(self.node.typ()),
            current_level(),
            &mut copies,
        );
        let held = match generic {
            true => {
                let mut own: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                let held =
                    bounds::instantiate_through(&bind.typ, current_level(), &mut own);
                copies.extend(own.drain());
                held
            }
            false => bind.typ.clone(),
        };
        let mut rigid: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        if generic {
            bounds::drain_outer_replay(&ctx.env)?;
            held_cells(&held, &mut rigid);
        }
        let _gates: LPooled<Vec<_>> = rigid.values().map(|tv| tv.open_rigid()).collect();
        let contain = |t: &Type| {
            t.check_contains(&ctx.env, written).map_err(|e| {
                match e.downcast_ref::<TypeMismatch>() {
                    Some(_) if generic => format_with_flags(
                        PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                        || {
                            let (name, hint) = generic_target(&ctx.env, bind);
                            anyhow!(
                                "{name} is {}, a generic binding, so what is written to \
                                 it must be as general, and {written} is not{hint}",
                                bind.typ
                            )
                        },
                    ),
                    None => match e.downcast_ref::<AmbiguousMember>() {
                        Some(a) if !crate::is_lowered(&bind.name) => format_with_flags(
                            PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                            || {
                                anyhow!(
                                    "{} is {held}: {}; declare {}'s type where it \
                                         is bound ({})",
                                    bind.name,
                                    a.fact(),
                                    bind.name,
                                    BoundAt(bind, Some(&self.spec.ori))
                                )
                            },
                        ),
                        _ => e,
                    },
                    // a write a lowering built has no declaration to point
                    // at, and a refusal of parts of the two is told as it is,
                    // unless it is of what an earlier input settled
                    Some(m)
                        if !crate::is_lowered(&bind.name)
                            && (m.refuses(t, written)
                                || bind.typ.fill_settled(written).is_some()) =>
                    {
                        let mut refs = Refs::without_callees();
                        self.node.refs(&mut refs);
                        let mut reads = false;
                        refs.with_refs(|id| reads |= id == self.id);
                        write_mismatch(&ctx.env, bind, written, reads, &self.spec.ori)
                    }
                    _ => e,
                }
            })
        };
        wrap!(self, contain(&held))?;
        // as general as the binding: the written value may not carry one of
        // its variables into the environment, as a function's parameter would
        let quantified: LPooled<Vec<(ArcStr, usize)>> =
            rigid.iter().map(|(addr, tv)| (tv.name.clone(), *addr)).collect();
        if generic && callsite::carried_out(&quantified, self.node.typ()).is_some() {
            return format_with_flags(PrintFlag::DerefTVars | PrintFlag::ReplacePrims, || {
                let (name, hint) = generic_target(&ctx.env, bind);
                Err(anyhow!(
                    "{name} is {}, a generic binding, so what is written to it must be as \
                     general, and {written} is not: it holds a type variable of the code \
                     around the write{hint}",
                    bind.typ,
                ))
            })
            .map_err(|e| e.at(&self.spec));
        }
        let scope = Scope::root();
        wrap!(
            self,
            callsite::check_hidden_defaults(
                ctx,
                BitFlags::empty(),
                &scope,
                self.spec.id,
                &held,
                written,
                match generic {
                    true => callsite::Narrowing::Copy,
                    false => callsite::Narrowing::Written,
                }
            )
        )?;
        // the two copies of a generic comparison are its own, and nothing
        // outside reaches them once it holds: no value is of their types
        if generic {
            solving(|s| copies.values().for_each(|v| s.own(v)))
        }
        Ok(())
    }
}

/// The open cells `held`, a generic binding's copy, reaches, a bound's and
/// a function type's own quantifiers included, by address: two of one name
/// are two cells where the copy took each function type apart.
fn held_cells(held: &Type, out: &mut AHashMap<usize, TVar>) {
    held.reached_cells(out);
    out.retain(|_, tv| !tv.is_bound());
}

impl ConnectDeref {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.rhs, child(&mut self.rhs, ctx))?;
        if !check {
            return Ok(());
        }
        let rhs = &bounds::instantiate(self.rhs.typ(), current_level());
        let btyp = match ctx.env.by_id.get(&self.src_id) {
            None => bail!("BUG missing bind {:?}", self.src_id),
            Some(bind) => bind.typ.clone(),
        };
        let write = bounds::Use::Write { value: rhs.clone() };
        wrap!(self, solving(|s| s.watch(&ctx.env, &btyp, write)))
    }
}

impl TypeCast {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        Ok(wrap!(self.n, child(&mut self.n, ctx))?)
    }
}

impl Never {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        for n in self.n.iter_mut() {
            wrap!(n, child(n, ctx))?
        }
        Ok(())
    }
}

impl Any {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
        check: bool,
    ) -> Result<()> {
        for n in self.n.iter_mut() {
            wrap!(n, child(n, ctx))?
        }
        if !check {
            return Ok(());
        }
        // whichever fires is the value: each flows into a cell that
        // may join them
        for n in self.n.iter() {
            wrap!(n, self.typ.check_contains(&ctx.env, n.typ()))?
        }
        Ok(())
    }
}

impl Sample {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut Child<'_>,
    ) -> Result<()> {
        wrap!(self.trigger, child(&mut self.trigger, ctx))?;
        wrap!(self.arg.node, child(&mut self.arg.node, ctx))?;
        self.typ = self.banking.result_type(self.trigger.typ(), self.arg.node.typ());
        Ok(())
    }
}

#[cfg(test)]
mod decode_validation_tests {
    use super::*;
    use crate::{
        image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
        rt::GXRt,
    };

    #[test]
    fn block_and_runs_decode_reject_oob_catches_and_ranges() {
        let decode_block = |catches: &[usize], planned: Option<&[(u32, u32)]>| {
            let mut enc = ImageEncoder::new();
            let mut buf = ImageBuf::default();
            let child = Nop::new(Type::Bottom);
            EncodeImage::with(&mut enc, || -> Result<(), PackError> {
                false.encode(&mut buf)?;
                Option::<ModPath>::None.encode(&mut buf)?;
                NOP.encode(&mut buf)?;
                encode_nodes(&[child], &mut buf)?;
                image::slice_encode(catches, &mut buf)?;
                planned.map(|p| p.to_vec()).encode(&mut buf)
            })
            .expect("encode block");
            let body_len = buf.len();
            let counts = enc.counts();
            let offsets = enc.finish(&mut buf);
            let bytes = buf.freeze();
            let shared = ImageDecoder::new(counts, bytes.clone(), offsets)
                .expect("decoder")
                .share();
            let mut state = GXRt::new_state().expect("state");
            let mut dec = shared.lock();
            DecodeImage::with(&mut dec, || {
                let mut slice = &bytes[..body_len];
                Block::image_decode(&mut state.view(), &mut slice)
            })
        };

        assert!(decode_block(&[0], Some(&[(0, 1)])).is_ok());
        assert!(matches!(decode_block(&[1], None), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_block(&[0, 0], None), Err(PackError::InvalidFormat)));
        assert!(matches!(
            decode_block(&[], Some(&[(0, 2)])),
            Err(PackError::InvalidFormat)
        ));
        assert!(matches!(
            decode_block(&[], Some(&[(1, 0)])),
            Err(PackError::InvalidFormat)
        ));
    }

    #[test]
    fn delivered_view_birth_promotes_stale_and_step_preserves_moved() {
        let stale = TagValue::stale(Value::I64(10));
        let moved = TagValue::tagged(Value::I64(10), Tag::MOVED);
        let stale_bot = TagValue::phantom();
        let moved_bot = TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true));
        let ev = |view| {
            let mut e = crate::Event::new();
            e.view = view;
            e
        };

        let birth = ev(View::Birth);
        assert_eq!(delivered_view(&birth, &stale).tag(), Tag::FIRED);
        assert_eq!(delivered_view(&birth, &moved).tag(), Tag::FIRED);
        assert_eq!(delivered_view(&birth, &stale_bot).tag(), Tag::STALE_BOTTOM);
        assert_eq!(delivered_view(&birth, &moved_bot).tag(), Tag::STALE_BOTTOM);

        let step = ev(View::Step);
        assert_eq!(delivered_view(&step, &stale).tag(), Tag::STALE);
        assert_eq!(delivered_view(&step, &moved).tag(), Tag::MOVED);
        assert_eq!(
            delivered_view(&step, &moved_bot).tag(),
            Tag::STALE_BOTTOM.moved_if(true)
        );
        assert_eq!(delivered_view(&ev(View::Wake), &moved).tag(), Tag::MOVED);
        assert_eq!(delivered_view(&ev(View::Cycle), &moved).tag(), Tag::MOVED);
    }

    #[test]
    fn block_delete_clears_scope_names() {
        let mut state = GXRt::new_state().expect("new_state");
        let block_scope = ModPath(ModPath::root().append("$b1"));
        let sub_scope = ModPath(block_scope.0.append("inner"));
        state
            .cx
            .env
            .import(
                &sub_scope,
                "x",
                crate::env::ImportEntry {
                    scope: ModPath::root(),
                    name: CompactString::from("x"),
                    keyword_anchored: false,
                    pos: Default::default(),
                    ori: Default::default(),
                    name_at: Default::default(),
                    used: Default::default(),
                },
                false,
            )
            .expect("import");
        assert!(state.cx.env.names.contains_key(&sub_scope));
        let mut block = Block::with(
            false,
            Some(block_scope),
            NOP.clone(),
            Box::default(),
            Box::default(),
            Runs::default(),
        );
        let mut ctx = state.view();
        block.delete(&mut ctx);
        assert!(!ctx.env.names.contains_key(&sub_scope));
    }
}
