use crate::{
    BindId, CFlag, CompileCtx, Event, ExecCtx, Node, NodeView, Restore, Scope, Tag,
    TagValue, Update, View,
    branch::{Stamp, fork_point, timed},
    cost::{ForkSite, Meter},
    env,
    expr::{At, Expr, ExprId, ModPath, Name, TypeDefBody},
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr, emit_const_node},
        fuse,
    },
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    prune::ReadStamp,
    typ::{
        Type,
        bounds::{self, Solving},
        tvar::{AtLevel, Level},
    },
};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compiler::compile;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use smallvec::SmallVec;
use std::cell::Cell;
use triomphe::Arc;

pub(crate) mod array;
pub(crate) mod bind;
mod block;
pub mod callsite;
pub mod collection;
pub(crate) mod compiler;
pub mod coretraits;
pub(crate) mod data;
pub(crate) mod error;
mod exprs;
pub(crate) mod fork_control;
pub mod genn;
pub mod lambda;
pub(crate) mod map;
pub(crate) mod module;
pub(crate) mod op;
pub(crate) mod pattern;
pub mod place;
pub(crate) mod prune;
pub(crate) mod select;
pub(crate) mod seq_machine;
#[cfg(test)]
mod test;
pub mod traits;
pub(crate) mod wake;
mod write_mismatch;
mod writes;

pub use block::Block;
pub(crate) use block::{
    Lets, Runs, StmtAt, compile_block_children, compile_statement, decode_catches,
    defer_typedef_names, evaluation_order, later_typedef, take_back_reraised,
    typecheck_in_order, typecheck0_statements, typecheck1_statements,
};
pub use collection::MAX_ARRAY_INIT_LEN;
pub use error::ErrorRelay;
pub use exprs::{
    Any, Connect, ConnectDeref, Never, Sample, StringInterpolate, TypeCast, WriteTarget,
};
pub(crate) use exprs::{Owed, check_mutable_write};
pub use graphix_types::list;
pub(crate) use write_mismatch::Holders;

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
    if event.view == View::Birth && (!tag.triggers() || tag.moved()) {
        let next = match (tag.is_bottom(), tag.triggers()) {
            (false, _) => tag.fresh().caught_up_if(event.caught_up_birth()),
            (true, true) => Tag::FRESH_BOTTOM,
            (true, false) => Tag::STALE_BOTTOM,
        };
        tv.retag(next);
    }
    tv
}

/// A standing entry as a reader sees it: fresh (caught-up) at a birth only
/// (standing bottoms stay stale, as an absent phantom does). A wake or a
/// step reads it stale: its value is a past event the graph already consumed.
pub(crate) fn standing_view(event: &Event, tv: &TagValue) -> TagValue {
    let tag = if event.view == View::Birth && !tv.tag().is_bottom() {
        Tag::FIRED.caught_up_if(event.caught_up_birth())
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
        Type::Rigid(r) if r.declared_here() => Some(r.name().clone()),
        Type::TVar(tv) => tv.binding().and_then(|b| declared_open(&b)),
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

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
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

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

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
    let mut tag = Tag::IDENTITY;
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
            let row = types.settle(ctx, &self.spec, &mut self.typ)?;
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
    pub(crate) scope: ModPath,
    pub(crate) name: ArcStr,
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
        params: &Arc<[(ArcStr, Option<Type>)]>,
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

    fn zonk_types(&mut self, _memo: &mut crate::typ::ZonkMemo) {}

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

// XCR claude for claude: [bug/high] `await` of a value the called function makes when it
// is born now hangs, with no message, if a seq step or a `fresh` block made the call.
// `let connect = |#host = "db0", n| seq n { let h = await(host); .. }`, called as
// `connect(go)` from a step, never answers, and `connect(#host: "db0", go)` does; `let
// c = open("db0"); seq { let h = await(c); .. }` and a list of literals hang the same
// way, and so does `await` of `sys::args()`. 02006be5a answers in every run. A constant
// born under a step carries the same mark as an old event brought to a late reader
// ((rev1227-31)), and `await` ignores a value made only of marked inputs.
// design/seq_blocks.md counts the cycle of the run's trigger as the run, and a `fresh`
// start is a birth. Give a born constant a neutral mark: caught-up when joined with a
// caught-up input, genuine alone. No test awaits a value made only of constants. probe:
// design/review-2026-12-26/repro/rev1228-26-await-birth-value-hangs.gx (rev1228-26)
// 2026-12-28 claude: A constant now fires as Tag::BORN, which has a bit of its own
// (CONSTANT_BIT) that every other tag lacks. The join is still one OR and one AND: made
// of constants alone a value stays BORN and await takes it, beside a genuine event it
// is genuine, and beside an old event or a value that stands it is caught up. A join
// starts from Tag::IDENTITY (abi::FIRING in a kernel), not STALE. What fails without
// it, in lang::seq_await: await_takes_a_value_made_of_constants,
// await_takes_a_constant_of_a_fresh_block and an_arm_in_a_step_awaits_its_constants;
// a_constant_beside_an_event_is_as_old_as_the_event fails if a standing value keeps the
// bit. The repro answers as 02006be5a does in both engines, and both rev1227-31 repros
// as before. A second way to the stale answer, not made of constants, is (fix27-c-01).
/// A constant's production: fired where it is born, standing otherwise.
/// Every argument-less literal is a constant.
pub(crate) fn produce_constant<'a>(
    event: &Event,
    resident: &'a mut TagValue,
    value: impl FnOnce() -> Value,
) -> &'a TagValue {
    // off a birth, a resume included, it stands stale with its value, as a
    // kernel's does
    if event.born() {
        resident.set(TagValue::tagged(value(), event.constant_tag()))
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

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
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

/// How a node's check visits a child: `typecheck0`, or an instance's
/// `typecheck0_instance`. A node whose check is the same either way
/// writes it once over this.
pub(crate) type Child<'a> = dyn FnMut(&mut Node, &mut CompileCtx) -> Result<()> + 'a;

/// The solver of the check by bounds this thread is running.
pub(crate) fn solving<T>(f: impl FnOnce(&mut Solving) -> T) -> T {
    bounds::with(f).expect("a check by bounds is running")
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
    let _level = AtLevel::enter(Level::TOP);
    let _restore = Restore::replace(&RUNTIME_BIND, true);
    let res = f(ctx);
    // a runtime bind elaborates: what it defers is no check's
    ctx.pending_names.truncate(names);
    res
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
