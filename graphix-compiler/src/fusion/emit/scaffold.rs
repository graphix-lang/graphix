//! HOF loop scaffolds for the cranelift JIT backend.
//!
//! Each `emit_*_loop` owns the mechanics of one loop shape (length and
//! buf calls, the counter, block creation and sealing, per-iteration
//! element binding and dropping, pending-cleanup registration); the
//! caller supplies the body as a closure over the [`BodyCx`].

use crate::{
    ApplyView, BindId, Node, NodeView, Refs,
    fusion::{
        self,
        emit_helpers::ROW_NEW,
        kernel_abi::{self, AbiKind, PrimType},
    },
    node::pattern::StructPatternNode,
    tval::TAG_MASK,
    typ::Type,
};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use cranelift_codegen::ir::{
    Block, InstBuilder, MemFlagsData, Value as ClifValue, condcodes::IntCC, types,
};
use cranelift_frontend::Variable;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;

pub(crate) use super::abi::LocalKind;
use super::{
    abi::{
        CompiledExpr, FIRE_TEST, MOVED, STALE, SlotView, TAGS, TAINT, ValueVar,
        bind_local, bind_scalar_var_with_disc, clean_disc, is_fresh, is_tainted,
        owned_words, prim_to_value_disc, scalar_disc, value_disc,
    },
    body::{
        BodyCx, emit_interrupt_check_every, ensure_owned_composite_src,
        ensure_owned_value_src,
    },
    call::{
        BufKind, CompositeSource, close_buf, emit_drop_local, finalize_valarray,
        open_buf, open_value_buf,
    },
    lower::{Keyed, StateSite},
    outline,
    scalar::{
        cursor_get_helper, prim_to_clif, scalar_to_payload_i64, valarray_get_helper,
        widen_to_i64,
    },
};

/// What a HOF loop reads its slots from: an array, by index, or a list
/// or a map walked in place (`graphix_walk`), which the loop owns and
/// reads through a cursor ([`Parts::Walked`]). The scaffold drops an
/// `Owned` array after the loop; an input bound as an env local is
/// `Borrowed` or it double-drops on the normal path.
pub struct ArraySrc {
    pub ptr: ClifValue,
    /// The source's full disc: its STALE bit is inherited by the bound
    /// elements and its TAINT bit rides into the result.
    pub disc: ClifValue,
    pub ownership: CompositeSource,
    pub parts: Parts,
}

impl ArraySrc {
    /// Hold an owned source while what reads it emits, so a pending exit
    /// there frees it; pair with [`Self::drop_held`].
    pub(super) fn hold(&self, cx: &mut BodyCx) {
        match self.parts {
            Parts::Walked | Parts::Keyed => open_buf(cx, BufKind::Walked, self.ptr),
            Parts::Array => {
                if self.ownership == CompositeSource::Owned {
                    cx.hold(LocalKind::Composite, CompiledExpr::new(self.disc, self.ptr));
                }
            }
        }
    }

    /// Drop an owned source [`Self::hold`] held, and end the hold.
    pub(super) fn drop_held(&self, cx: &mut BodyCx) -> Result<()> {
        match self.parts {
            Parts::Walked | Parts::Keyed => {
                close_buf(cx);
                cx.call_helper("graphix_walk_drop", &[self.ptr])?;
            }
            Parts::Array => {
                self.drop(cx)?;
                if self.ownership == CompositeSource::Owned {
                    cx.release();
                }
            }
        }
        Ok(())
    }

    /// Drop an owned array once its readers are done.
    pub(super) fn drop(&self, cx: &mut BodyCx) -> Result<()> {
        if self.ownership == CompositeSource::Owned {
            cx.call_helper("graphix_valarray_drop", &[self.ptr])?;
        }
        Ok(())
    }

    /// The source's slot count.
    fn len(&self, cx: &mut BodyCx) -> Result<ClifValue> {
        let helper = match self.parts {
            Parts::Walked | Parts::Keyed => "graphix_walk_len",
            Parts::Array => "graphix_valarray_len",
        };
        Ok(cx.call_helper(helper, &[self.ptr])?[0])
    }
}

/// Open the cursor a loop in the function being emitted reads a walked
/// source through, its first step standing on slot `lo`; `None` for an
/// array. Every exit drops it until [`close_cursor`] does.
pub(super) fn open_cursor(
    cx: &mut BodyCx,
    parts: Parts,
    src: ClifValue,
    lo: ClifValue,
) -> Result<Option<ClifValue>> {
    match parts {
        Parts::Array => Ok(None),
        Parts::Walked | Parts::Keyed => {
            let cursor = cx.call_helper("graphix_walk_cursor", &[src, lo])?[0];
            open_buf(cx, BufKind::Cursor, cursor);
            Ok(Some(cursor))
        }
    }
}

/// Drop the cursor [`open_cursor`] opened, once its loop has ended.
pub(super) fn close_cursor(cx: &mut BodyCx, cursor: Option<ClifValue>) -> Result<()> {
    if let Some(cursor) = cursor {
        close_buf(cx);
        cx.call_helper("graphix_cursor_drop", &[cursor])?;
    }
    Ok(())
}

/// Bind what a slot's callback takes of its source: an array's element
/// at index `i`, or, the cursor stepped to the slot, a list's head or a
/// map's key and value. A walked part the callback does not name is not
/// read: a loop that keeps or takes a walked slot reads it off the
/// cursor.
fn bind_slot(
    cx: &mut BodyCx,
    (parts, src, cursor): (Parts, ClifValue, Option<ClifValue>),
    src_disc: ClifValue,
    i: ClifValue,
    elems: &[HofElem],
) -> Result<SlotBound> {
    let mut bound = SlotBound::default();
    match (parts, cursor, elems) {
        (Parts::Array, _, [elem]) => {
            bound.0.push(bind_elem(cx, Parts::Array, src_disc, src, i, elem)?)
        }
        (Parts::Walked | Parts::Keyed, Some(cursor), elems) => {
            cx.call_helper("graphix_cursor_next", &[cursor])?;
            for (part, elem) in elems.iter().enumerate() {
                if elem.names_nothing() {
                    continue;
                }
                let part = cx.b.ins().iconst(types::I64, part as i64);
                bound.0.push(bind_elem(cx, Parts::Walked, src_disc, cursor, part, elem)?)
            }
        }
        _ => {
            return Err(anyhow!(
                "a slot's callback takes its source's element, or a map's key and value"
            ));
        }
    }
    Ok(bound)
}

/// A fold's source: one a loop reads by slot ([`ArraySrc`]), or a list
/// the fold alone walks with no count.
pub enum FoldSrc {
    Slots(ArraySrc),
    /// A list, `ptr` its first cell: a cell a slot. It has no length
    /// until its loop ends.
    Cells(ArraySrc),
}

/// Where an open fold's slot finds its element.
enum At {
    /// In the source's slot, through its cursor where it is walked.
    Slot { src: ArraySrc, cursor: Option<ClifValue> },
    /// The head of `cell`'s cell of `list`; `next` is the cell after it.
    Cell { list: ArraySrc, cell: Variable, next: ClifValue },
}

/// A fold's open loop over its [`FoldSrc`].
struct FoldLoop {
    lp: LoopFrame,
    at: At,
    /// In a keyed loop, whether a kept key stands at another slot than
    /// it did, 1 or 0: the accumulator each kept slot reads moved.
    reseated: Option<ClifValue>,
}

impl FoldSrc {
    fn src(&self) -> &ArraySrc {
        match self {
            FoldSrc::Slots(src) | FoldSrc::Cells(src) => src,
        }
    }

    /// The source's disc, which its elements and the result inherit.
    pub(super) fn disc(&self) -> ClifValue {
        self.src().disc
    }

    /// The slot count the source knows before its loop, and 0 for a
    /// list's cells, whose [`FoldLoop::close`] counts.
    fn len(&self, cx: &mut BodyCx) -> Result<ClifValue> {
        match self {
            FoldSrc::Slots(src) => src.len(cx),
            FoldSrc::Cells(_) => Ok(cx.b.ins().iconst(types::I64, 0)),
        }
    }

    /// Open the loop over the source's slots; the builder ends in its
    /// body. A list walked by its cells keeps no per-slot state (`sites`
    /// is empty), so its tables are never sized.
    fn open(
        self,
        cx: &mut BodyCx,
        len: ClifValue,
        sites: &[StateSite],
        entered: ClifValue,
    ) -> Result<FoldLoop> {
        let list = match self {
            FoldSrc::Slots(src) => {
                let zero = cx.b.ins().iconst(types::I64, 0);
                let cursor = open_cursor(cx, src.parts, src.ptr, zero)?;
                // a map's fold tells a new slot and a moved accumulator
                // by its keys, whatever its body keeps
                let keyed = match src.parts {
                    Parts::Keyed => Some(cx.claim_keyed(src.ptr, src.disc)?),
                    Parts::Array | Parts::Walked => None,
                };
                let reseated = match keyed {
                    Some(k) => {
                        Some(cx.call_helper("graphix_walk_reseated", &[k.walked])?[0])
                    }
                    None => None,
                };
                let lp = open_loop(cx, len, src.disc, sites, entered, keyed)?;
                return Ok(FoldLoop { lp, at: At::Slot { src, cursor }, reseated });
            }
            FoldSrc::Cells(list) => list,
        };
        debug_assert!(sites.is_empty(), "a list walked by its cells keeps no slot state");
        let i_var = cx.b.declare_var(types::I64);
        let zero = cx.b.ins().iconst(types::I64, 0);
        cx.b.def_var(i_var, zero);
        cx.open_slot_tables(sites, len, list.disc, i_var, None)?;
        let cell = cx.b.declare_var(types::I64);
        cx.b.def_var(cell, list.ptr);
        let header = cx.b.create_block();
        let body = cx.b.create_block();
        let exit = cx.b.create_block();
        cx.b.ins().jump(header, &[]);
        cx.b.switch_to_block(header);
        let cur = cx.b.use_var(cell);
        // the cell after this slot's, or 0 past the last
        let next = cx.call_helper("graphix_list_next", &[cur])?[0];
        cx.b.ins().brif(next, body, &[], exit, &[]);
        cx.b.switch_to_block(body);
        let i = cx.b.use_var(i_var);
        let mark = cx.env.mark();
        let lp = LoopFrame { i_var, i, header, body, exit, mark, entered, rows: None };
        Ok(FoldLoop { lp, at: At::Cell { list, cell, next }, reseated: None })
    }
}

impl FoldLoop {
    /// Bind what the callback takes of this slot ([`bind_slot`]), or the
    /// head of a list's cell.
    fn bind(
        &self,
        cx: &mut BodyCx,
        i: ClifValue,
        elems: &[HofElem],
    ) -> Result<SlotBound> {
        match (&self.at, elems) {
            (At::Slot { src, cursor }, elems) => {
                bind_slot(cx, (src.parts, src.ptr, *cursor), src.disc, i, elems)
            }
            (At::Cell { list, cell, .. }, [elem]) => {
                let cur = cx.b.use_var(*cell);
                let head = cx.b.ins().iconst(types::I64, crate::node::list::HEAD as i64);
                let bound = bind_elem(cx, Parts::Array, list.disc, cur, head, elem)?;
                Ok(SlotBound(smallvec::smallvec![bound]))
            }
            (At::Cell { .. }, _) => Err(anyhow!("a list's fold takes one element")),
        }
    }

    /// End the loop and release the source; a walked list's count is its
    /// length, which `flags` takes.
    fn close(self, cx: &mut BodyCx, flags: &mut SlotFlags) -> Result<()> {
        let FoldLoop { lp, at, .. } = self;
        let i_var = lp.i_var;
        if let At::Cell { cell, next, .. } = &at {
            cx.b.def_var(*cell, *next);
        }
        lp.close(cx)?;
        match at {
            At::Slot { src, cursor } => {
                close_cursor(cx, cursor)?;
                src.drop_held(cx)
            }
            At::Cell { list, .. } => {
                flags.len = cx.b.use_var(i_var);
                list.drop_held(cx)
            }
        }
    }
}

/// One `|(k, v)|` destructure leaf: its pattern `BindId`, tuple
/// position and local kind (see [`elem_leaves`]).
pub(crate) type Leaf = (BindId, usize, LocalKind);

/// The leaves of one destructure pattern.
pub(crate) type Leaves = SmallVec<[Leaf; 4]>;

/// Loop element binding: bound under `name` (and `id`, when the
/// callback's element arg has a `BindId`) for each iteration, with
/// shape dispatch from `typ`.
pub(crate) struct HofElem<'a> {
    pub name: &'a ArcStr,
    pub id: Option<BindId>,
    pub typ: &'a Type,
    /// Destructure leaves for a `|(k, v)|` callback. Empty for
    /// single-name callbacks; only valid on a composite element
    /// ([`bind_elem`] Errs otherwise).
    pub leaves: &'a [Leaf],
    /// A destructure past a flat tuple, bound as a `let` binds it; only
    /// on a composite element.
    pub pattern: Option<&'a StructPatternNode>,
}

impl HofElem<'_> {
    /// Whether the callback gives the element no name at all (`_`), so
    /// nothing reads it.
    fn names_nothing(&self) -> bool {
        self.id.is_none() && self.leaves.is_empty() && self.pattern.is_none()
    }
}

/// The owned locals one iteration bound; each is an env local, so a
/// mid-body pending exit drops it.
type OwnedLocals = SmallVec<[(LocalKind, ValueVar); 4]>;

/// A bound per-iteration element and its destructure leaves. The
/// element must be moved into the output or dropped, and the leaves
/// dropped, before the iteration ends.
struct Bound {
    elem: (LocalKind, ValueVar),
    leaves: OwnedLocals,
}

impl Bound {
    /// Drop the leaves once the body or predicate has consumed them (a
    /// body result may borrow a leaf until the push copies it); leaves
    /// never move into the output.
    fn drop_leaves(&self, cx: &mut BodyCx) -> Result<()> {
        drop_locals(cx, &self.leaves)
    }

    fn drop_elem(&self, cx: &mut BodyCx) -> Result<()> {
        let (kind, vv) = self.elem;
        emit_drop_local(cx.b, cx.ctx, kind, vv)
    }
}

/// What a slot bound of its source: its element, or a map's key and
/// value, less any part the callback does not name.
#[derive(Default)]
struct SlotBound(SmallVec<[Bound; 2]>);

impl SlotBound {
    /// [`Bound::drop_leaves`] of each.
    fn drop_leaves(&self, cx: &mut BodyCx) -> Result<()> {
        self.0.iter().try_for_each(|bound| bound.drop_leaves(cx))
    }

    /// Drop the parts themselves, where they did not move into a result.
    fn drop_elems(&self, cx: &mut BodyCx) -> Result<()> {
        self.0.iter().try_for_each(|bound| bound.drop_elem(cx))
    }

    /// Drop what the slot bound, once the body has consumed it.
    fn drop(&self, cx: &mut BodyCx) -> Result<()> {
        self.drop_leaves(cx)?;
        self.drop_elems(cx)
    }
}

fn drop_locals(cx: &mut BodyCx, locals: &[(LocalKind, ValueVar)]) -> Result<()> {
    for (kind, vv) in locals {
        emit_drop_local(cx.b, cx.ctx, *kind, *vv)?;
    }
    Ok(())
}

/// An element's disc: `base` plus the source's tag bits (an element has
/// its source collection's freshness).
fn elem_disc(cx: &mut BodyCx, base: ClifValue, src_disc: ClifValue) -> ClifValue {
    carry_disc(cx, base, src_disc, TAGS)
}

/// Fold the caller-selected tag bits from `src_disc` onto `base`.
fn carry_disc(
    cx: &mut BodyCx,
    base: ClifValue,
    src_disc: ClifValue,
    mask: i64,
) -> ClifValue {
    let sb = cx.b.ins().band_imm_u(src_disc, mask);
    cx.b.ins().bor(base, sb)
}

/// What a read's base is and what its index counts: a composite's array
/// and its elements, or a cursor into a walked collection and the parts
/// of the slot it stands on (a list's head or a map's key, 0; a map's
/// value, 1). A `Keyed` source is a walked map: where its loop keeps
/// state a slot, a slot's state follows its key ([`Keyed`]).
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Parts {
    Array,
    Walked,
    Keyed,
}

/// Where each slot of a keyed loop finds its row, in the function being
/// emitted ([`Keyed`]).
#[derive(Clone, Copy)]
pub(super) struct Rows {
    /// A word a slot: its row, with `ROW_NEW` where its key is new.
    ptr: ClifValue,
    /// The iteration's row.
    pub(super) row: Variable,
}

impl Rows {
    pub(super) fn of(cx: &mut BodyCx, walked: ClifValue) -> Result<Self> {
        let ptr = cx.call_helper("graphix_walk_rows", &[walked])?[0];
        let row = cx.b.declare_var(types::I64);
        let zero = cx.b.ins().iconst(types::I64, 0);
        cx.b.def_var(row, zero);
        Ok(Self { ptr, row })
    }

    /// Set the iteration's row for slot `i` and answer whether its key
    /// is new, 1 or 0.
    fn enter(self, cx: &mut BodyCx, i: ClifValue) -> ClifValue {
        let at = cx.b.ins().ishl_imm_u(i, 3);
        let at = cx.b.ins().iadd(self.ptr, at);
        let packed = cx.b.ins().load(types::I64, MemFlagsData::trusted(), at, 0);
        let row = cx.b.ins().band_imm_u(packed, (!ROW_NEW) as i64);
        cx.b.def_var(self.row, row);
        cx.b.ins().ushr_imm_u(packed, 63)
    }
}

/// Read part `idx` of `base` as a local of `kind`: its clean disc and
/// owned payload.
fn read_elem(
    cx: &mut BodyCx,
    parts: Parts,
    base: ClifValue,
    idx: ClifValue,
    kind: LocalKind,
) -> Result<(ClifValue, ClifValue)> {
    let helper = match (parts, kind) {
        (Parts::Array, LocalKind::Scalar(p)) => valarray_get_helper(p),
        (Parts::Array, LocalKind::Composite) => "graphix_valarray_get_array",
        (Parts::Array, LocalKind::String) => "graphix_valarray_get_arcstr",
        (Parts::Array, LocalKind::Value) => "graphix_valarray_get_value",
        (Parts::Walked | Parts::Keyed, LocalKind::Scalar(p)) => cursor_get_helper(p),
        (Parts::Walked | Parts::Keyed, LocalKind::Composite) => {
            "graphix_cursor_get_array"
        }
        (Parts::Walked | Parts::Keyed, LocalKind::String) => "graphix_cursor_get_arcstr",
        (Parts::Walked | Parts::Keyed, LocalKind::Value) => "graphix_cursor_get_value",
    };
    let call = cx.call_helper(helper, &[base, idx])?;
    Ok(owned_words(cx.b, kind, &call))
}

/// Read and bind the `|(k, v)|` destructure leaves of a composite
/// `base_ptr`, each under its pattern `BindId`. Each leaf disc carries
/// `src_disc & mask`; the owned ones are returned for dropping.
fn bind_leaves(
    cx: &mut BodyCx,
    base_ptr: ClifValue,
    src_disc: ClifValue,
    mask: i64,
    leaves: &[Leaf],
) -> Result<OwnedLocals> {
    let mut owned = OwnedLocals::new();
    for (id, idx, kind) in leaves {
        let idx_c = cx.b.ins().iconst(types::I64, *idx as i64);
        let (d, p) = read_elem(cx, Parts::Array, base_ptr, idx_c, *kind)?;
        let d = carry_disc(cx, d, src_disc, mask);
        let vv = bind_local(cx, ArcStr::new(), d, p, *kind, Some(*id));
        if !matches!(kind, LocalKind::Scalar(_)) {
            owned.push((*kind, vv));
        }
    }
    Ok(owned)
}

/// Fetch element `i_now` of `arr_ptr` and bind it under `elem`, plus
/// its destructure leaves.
fn bind_elem(
    cx: &mut BodyCx,
    parts: Parts,
    src_disc: ClifValue,
    src: ClifValue,
    i_now: ClifValue,
    elem: &HofElem,
) -> Result<Bound> {
    let kind = elem_kind(elem)?;
    let read = read_elem(cx, parts, src, i_now, kind)?;
    bind_read(cx, src_disc, kind, read, elem)
}

/// The local kind a loop binds `elem` as.
fn elem_kind(elem: &HofElem) -> Result<LocalKind> {
    let kind =
        kernel_abi::abi_kind(elem.typ).and_then(LocalKind::of).ok_or_else(|| {
            anyhow!("HOF element shape not supported by the JIT loop scaffolds")
        })?;
    if (!elem.leaves.is_empty() || elem.pattern.is_some()) && kind != LocalKind::Composite
    {
        return Err(anyhow!(
            "destructure leaves on a non-composite HOF element — caller bug"
        ));
    }
    Ok(kind)
}

/// Bind the element read as `(d, p)`, a `kind` local this slot owns,
/// under `elem`, plus its destructure leaves.
fn bind_read(
    cx: &mut BodyCx,
    src_disc: ClifValue,
    kind: LocalKind,
    (d, p): (ClifValue, ClifValue),
    elem: &HofElem,
) -> Result<Bound> {
    let d = elem_disc(cx, d, src_disc);
    let vv = bind_local(cx, elem.name.clone(), d, p, kind, elem.id);
    let mut leaves = match kind {
        LocalKind::Composite => bind_leaves(cx, p, src_disc, TAGS, elem.leaves)?,
        _ => OwnedLocals::new(),
    };
    if let Some(pattern) = elem.pattern {
        bind_pattern(cx, pattern, elem.typ, d, p, &mut leaves)?;
    }
    Ok(Bound { elem: (kind, vv), leaves })
}

/// Bind `pattern`'s names over the composite `(disc, ptr)` of type
/// `typ`, as a `let` destructure binds them, adding the owned ones to
/// `owned` for dropping.
fn bind_pattern(
    cx: &mut BodyCx,
    pattern: &StructPatternNode,
    typ: &Type,
    disc: ClifValue,
    ptr: ClifValue,
    owned: &mut OwnedLocals,
) -> Result<()> {
    let mark = cx.env.mark();
    super::select::emit_composite_binds(cx, pattern, typ, disc, ptr)?;
    for (kind, vv) in cx.env.locals_above(mark) {
        if !matches!(kind, LocalKind::Scalar(_)) {
            owned.push((kind, vv));
        }
    }
    Ok(())
}

/// An open scaffold loop over a range of slots: the counter, the
/// header, body and exit blocks and the slot-table frame.
/// [`LoopFrame::run`] emits one iteration's binds and body in the body
/// block; [`LoopFrame::close`] ends the loop in the exit block.
pub(super) struct LoopFrame {
    i_var: Variable,
    /// The iteration's slot ordinal.
    i: ClifValue,
    header: Block,
    body: Block,
    exit: Block,
    /// The env mark the iteration's binds truncate back to.
    mark: usize,
    /// The slots the loop instance entered before this run
    /// ([`SlotFlags`]): a slot at or past it is new.
    entered: ClifValue,
    /// A keyed loop's rows: a slot is new when its key is.
    rows: Option<Rows>,
}

/// Open a loop over `len` slots of a source with disc `src_disc`, of an
/// instance that `entered` slots before; the builder ends in the loop
/// body.
fn open_loop(
    cx: &mut BodyCx,
    len: ClifValue,
    src_disc: ClifValue,
    state_sites: &[StateSite],
    entered: ClifValue,
    keyed: Option<Keyed>,
) -> Result<LoopFrame> {
    let i_var = cx.b.declare_var(types::I64);
    let zero = cx.b.ins().iconst(types::I64, 0);
    cx.b.def_var(i_var, zero);
    let rows = match keyed {
        None => {
            cx.open_slot_tables(state_sites, len, src_disc, i_var, None)?;
            None
        }
        Some(k) => {
            let rows = Rows::of(cx, k.walked)?;
            cx.open_slot_tables(state_sites, k.cap, src_disc, rows.row, Some(k.k_word))?;
            Some(rows)
        }
    };
    let run = slots_run(cx, len, src_disc);
    Ok(LoopFrame::blocks(cx, i_var, run, entered, rows))
}

/// The slots a loop runs: none under a bottom source, whose slots pause
/// until it returns (their tables are kept, sized by `len`).
pub(super) fn slots_run(
    cx: &mut BodyCx,
    len: ClifValue,
    src_disc: ClifValue,
) -> ClifValue {
    let zero = cx.b.ins().iconst(types::I64, 0);
    let tainted = is_tainted(cx.b, src_disc);
    cx.b.ins().select(tainted, zero, len)
}

impl LoopFrame {
    /// The loop's blocks over slots `i_var..hi`, its slot-table frame
    /// already open; the builder ends in the loop body.
    pub(super) fn blocks(
        cx: &mut BodyCx,
        i_var: Variable,
        hi: ClifValue,
        entered: ClifValue,
        rows: Option<Rows>,
    ) -> Self {
        let header = cx.b.create_block();
        let body = cx.b.create_block();
        let exit = cx.b.create_block();
        cx.b.ins().jump(header, &[]);
        cx.b.switch_to_block(header);
        let i_cur = cx.b.use_var(i_var);
        let cond = cx.b.ins().icmp(IntCC::SignedLessThan, i_cur, hi);
        cx.b.ins().brif(cond, body, &[], exit, &[]);
        cx.b.switch_to_block(body);
        let i = cx.b.use_var(i_var);
        LoopFrame { i_var, i, header, body, exit, mark: cx.env.mark(), entered, rows }
    }
}

impl LoopFrame {
    /// Bind the iteration's names, poll the interrupt (its abort drops
    /// them) and emit the body, all in the loop's scope, under the run's
    /// view (a new slot is an entry, not a birth); the scope and the
    /// slot-table frame close before an error propagates.
    fn run<'a, 'f, 'c, B, T>(
        &self,
        cx: &mut BodyCx<'a, 'f, 'c>,
        bind: impl FnOnce(&mut BodyCx<'a, 'f, 'c>, ClifValue) -> Result<B>,
        body: impl FnOnce(&mut BodyCx<'a, 'f, 'c>) -> Result<T>,
    ) -> Result<(B, T)> {
        cx.enter_loop();
        let outer = cx.env.slot;
        let new = match self.rows {
            Some(rows) => rows.enter(cx, self.i),
            None => {
                let new = cx.b.ins().icmp(
                    IntCC::UnsignedGreaterThanOrEqual,
                    self.i,
                    self.entered,
                );
                cx.b.ins().uextend(types::I64, new)
            }
        };
        let born = cx.born_flag();
        let standing = {
            let born = cx.b.ins().icmp_imm_s(IntCC::NotEqual, born, 0);
            let no_wake = cx.b.ins().icmp_imm_s(IntCC::Equal, cx.ctx.wake_flag, 0);
            let genuine = cx.b.ins().band(born, no_wake);
            let clear = cx.b.ins().iconst(types::I64, !STALE);
            let keep = cx.b.ins().iconst(types::I64, -1);
            cx.b.ins().select(genuine, clear, keep)
        };
        cx.env.slot = Some(SlotView { new, standing, mark: cx.env.mark() });
        let r = bind(cx, self.i).and_then(|bound| {
            emit_interrupt_check_every(cx.b, cx.env, cx.ctx, self.i)?;
            Ok((bound, body(cx)?))
        });
        cx.env.slot = outer;
        cx.exit_loop();
        cx.close_slot_tables();
        r
    }

    /// End the loop, then run the slot truncates in its exit block.
    fn close(self, cx: &mut BodyCx) -> Result<()> {
        self.end(cx);
        cx.emit_slot_truncates()
    }

    /// `i += 1` back to the header from the current block, then end the
    /// loop in its exit block.
    pub(super) fn end(self, cx: &mut BodyCx) {
        let one = cx.b.ins().iconst(types::I64, 1);
        let next = cx.b.ins().iadd(self.i, one);
        cx.b.def_var(self.i_var, next);
        cx.b.ins().jump(self.header, &[]);
        cx.b.seal_block(self.body);
        cx.b.seal_block(self.header);
        cx.b.switch_to_block(self.exit);
        cx.b.seal_block(self.exit);
    }
}

/// Push a compiled field into a `graphix_value_buf`, choosing the
/// helper by shape and `src`. Strings ignore `src`: string SSA is
/// always owned and `_push_string` consumes it. A tainted field does
/// not abort; the caller folds its taint into the result.
pub fn push_field(
    cx: &mut BodyCx,
    buf: ClifValue,
    cv: CompiledExpr,
    typ: &Type,
    src: CompositeSource,
) -> Result<()> {
    let helper_name: &str = match kernel_abi::abi_kind(typ) {
        Some(AbiKind::Scalar(p)) => super::scalar::value_buf_push_helper(p),
        Some(AbiKind::Array | AbiKind::Tuple | AbiKind::Struct) => match src {
            CompositeSource::Owned => "graphix_value_buf_push_array",
            CompositeSource::Borrowed => "graphix_value_buf_push_array_borrowed",
        },
        Some(AbiKind::Variant | AbiKind::Nullable | AbiKind::Value | AbiKind::Null) => {
            match src {
                CompositeSource::Owned => "graphix_value_buf_push_value",
                CompositeSource::Borrowed => "graphix_value_buf_push_value_borrowed",
            }
        }
        Some(AbiKind::String) => "graphix_value_buf_push_string",
        Some(AbiKind::Unit) => {
            return Err(anyhow!(
                "producer-op field has Unit type — emit_*_new should reject"
            ));
        }
        None => {
            return Err(anyhow!("producer-op field has a non-fusable type {typ}"));
        }
    };
    // Pushing a tainted field is safe: every push helper masks the tag
    // byte before cloning the value.
    if kernel_abi::is_value_shape(typ) {
        cx.call_helper(helper_name, &[buf, cv.disc, cv.payload])?;
    } else {
        cx.call_helper(helper_name, &[buf, cv.payload])?;
    }
    Ok(())
}

/// How a loop's result fires beyond a resize or a fired slot.
#[derive(Clone, Copy, PartialEq, Eq)]
enum LoopKind {
    /// map, filter_map, flat_map, find_map, init: the slots alone.
    Slots,
    /// filter, find: the result reads the source's elements, so a
    /// same-length source refresh with quiet slots still fires.
    PassThrough,
    /// fold: the result's own STALE, the acc carry, is a firing source
    /// beside the slots word; it alone covers zero iterations.
    Fold,
}

/// Loop-carried slot-flags accumulators: per-slot TAINT and MOVED are
/// OR-reduced and per-slot STALE is AND-reduced across the loop's slots.
#[derive(Clone, Copy)]
pub(super) struct Accs {
    pub(super) taint: Variable,
    pub(super) stale: Variable,
}

impl Accs {
    pub(super) fn new(cx: &mut BodyCx) -> Self {
        let taint = cx.b.declare_var(types::I64);
        let z = cx.b.ins().iconst(types::I64, 0);
        cx.b.def_var(taint, z);
        let stale = cx.b.declare_var(types::I64);
        let st = cx.b.ins().iconst(types::I64, STALE);
        cx.b.def_var(stale, st);
        Accs { taint, stale }
    }

    /// Fold one slot's disc into the accumulators.
    fn fold(&self, cx: &mut BodyCx, disc: ClifValue) {
        let cur = cx.b.use_var(self.taint);
        let t = cx.b.ins().band_imm_u(disc, TAINT | MOVED);
        let n = cx.b.ins().bor(cur, t);
        cx.b.def_var(self.taint, n);
        self.fold_stale(cx, disc);
    }

    /// Fold one slot's STALE bit alone: in a fold TAINT rides only the
    /// acc carry, so an acc-ignoring callback recovers.
    fn fold_stale(&self, cx: &mut BodyCx, disc: ClifValue) {
        let cur = cx.b.use_var(self.stale);
        let sb = cx.b.ins().band_imm_u(disc, STALE);
        let n = cx.b.ins().band(cur, sb);
        cx.b.def_var(self.stale, n);
    }
}

/// A loop's slot flags ([`Accs`]). A tainted slot taints the whole HOF
/// result but never the kernel. The loop fires iff a loop input fired
/// and the evaluation produced an event ([`Self::apply`]).
pub struct SlotFlags {
    accs: Accs,
    /// The source's element count, for the resize and empty-source terms.
    len: ClifValue,
    kind: LoopKind,
    /// The loop instance's prev-length word: `len + 1` after a run over
    /// a source, 0 before any; a bottom source sets [`FORGOT`] over it,
    /// forgetting the length (its return is a resize) but not the slots.
    word: ClifValue,
    /// The slots the instance entered before this run: a slot at or past it is new.
    entered: ClifValue,
}

/// A prev-length word's mark of a bottom source.
const FORGOT: i64 = i64::MIN;

impl SlotFlags {
    /// Emit in the loop's preheader: the instance's word is claimed
    /// (its state, its call-site block, or in a loop the enclosing
    /// slot's chain word) and read.
    fn new(cx: &mut BodyCx, len: ClifValue, kind: LoopKind) -> Self {
        let accs = Accs::new(cx);
        let word = if cx.env.loop_depth == 0 {
            cx.claim_word()
        } else {
            let site = cx.collection_site().expect("a loop has a collection site");
            cx.slot_word(site).expect("every collection site has a slot word")
        };
        let word = word.0;
        let entered = |cx: &mut BodyCx, addr: ClifValue| {
            let stored = cx.b.ins().load(types::I64, MemFlagsData::trusted(), addr, 0);
            let lenp1 = cx.b.ins().band_imm_u(stored, !FORGOT);
            let none = cx.b.ins().icmp_imm_s(IntCC::Equal, lenp1, 0);
            let len = cx.b.ins().iadd_imm_s(lenp1, -1);
            let zero = cx.b.ins().iconst(types::I64, 0);
            cx.b.ins().select(none, zero, len)
        };
        let entered = entered(cx, word);
        SlotFlags { accs, len, kind, word, entered }
    }

    /// Fold the accumulated flags and the source disc `src` into `r`'s
    /// disc, using the instance's previous length for the exact firing rule.
    pub fn apply(
        self,
        cx: &mut BodyCx,
        mut r: CompiledExpr,
        src: ClifValue,
    ) -> CompiledExpr {
        let t = cx.b.use_var(self.accs.taint);
        r.disc = cx.b.ins().bor(r.disc, t);
        // the slots' fold says whether a slot fired
        let slots_acc = cx.b.use_var(self.accs.stale);
        let src_word = cx.b.ins().band_imm_u(src, FIRE_TEST);
        let src_taint = cx.b.ins().band_imm_u(src, TAINT);
        r.disc = cx.b.ins().bor(r.disc, src_taint);
        // a result moved with the source where it reads the source's
        // elements, or where it is the source's bottom
        let src_moved = cx.b.ins().band_imm_u(src, MOVED);
        let src_moved = if self.kind == LoopKind::PassThrough {
            src_moved
        } else {
            const _: () = assert!(MOVED == TAINT >> 2);
            let bottom = cx.b.ins().ushr_imm_u(src_taint, 2);
            cx.b.ins().band(src_moved, bottom)
        };
        r.disc = cx.b.ins().bor(r.disc, src_moved);
        let acc = if self.kind == LoopKind::Fold {
            let rs = cx.b.ins().band_imm_u(r.disc, STALE);
            cx.b.ins().band(rs, slots_acc)
        } else {
            slots_acc
        };
        let fired_word = cx.b.ins().band_imm_u(acc, FIRE_TEST);
        r.disc = cx.b.ins().band_imm_u(r.disc, !STALE);
        let stale = self.exact_stale(cx, fired_word, src_word, src_taint);
        // A fresh-tainted source is an event none of the firing terms
        // can see (no resize, quiet slots, not empty): fire it here.
        let tainted = cx.b.ins().icmp_imm_s(IntCC::NotEqual, src_taint, 0);
        let src_fired = cx.b.ins().icmp_imm_s(IntCC::Equal, src_word, 0);
        let fresh_taint = cx.b.ins().band(tainted, src_fired);
        let zero = cx.b.ins().iconst(types::I64, 0);
        let stale = cx.b.ins().select(fresh_taint, zero, stale);
        r.disc = cx.b.ins().bor(r.disc, stale);
        r
    }

    /// The exact firing rule's STALE and MOVED contribution: fires iff a
    /// slot fired, or the source fired and resized or is empty (a
    /// pass-through loop, filter or find: the source fired at all),
    /// against the prev-length word (stored `len + 1`; 0 = no previous
    /// observation). A resize under a quiet source is a quiet result that
    /// moved.
    fn exact_stale(
        &self,
        cx: &mut BodyCx,
        fired_word: ClifValue,
        src_word: ClifValue,
        src_taint: ClifValue,
    ) -> ClifValue {
        let (len, addr) = (self.len, self.word);
        let stored = cx.b.ins().load(types::I64, MemFlagsData::trusted(), addr, 0);
        let lenp1 = cx.b.ins().iadd_imm_s(len, 1);
        let valid = cx.b.ins().icmp_imm_s(IntCC::Equal, src_taint, 0);
        // A tainted source is never a resize and forgets the length: the
        // source's return is one, whether or not a slot fires. Its slots
        // stay entered.
        let resized = cx.b.ins().icmp(IntCC::NotEqual, stored, lenp1);
        let resized = cx.b.ins().band(resized, valid);
        let forgot = cx.b.ins().bor_imm_u(stored, FORGOT);
        let recorded = cx.b.ins().select(valid, lenp1, forgot);
        cx.b.ins().store(MemFlagsData::trusted(), recorded, addr, 0);
        let slot_fired = cx.b.ins().icmp_imm_s(IntCC::Equal, fired_word, 0);
        let src_fired = cx.b.ins().icmp_imm_s(IntCC::Equal, src_word, 0);
        let empty = cx.b.ins().icmp_imm_s(IntCC::Equal, len, 0);
        let src_empty = cx.b.ins().band(src_fired, empty);
        let src_resized = cx.b.ins().band(resized, src_fired);
        let src_counts = cx.b.ins().bor(src_resized, src_empty);
        let src_counts = if self.kind == LoopKind::PassThrough {
            cx.b.ins().bor(src_counts, src_fired)
        } else {
            src_counts
        };
        let fires = cx.b.ins().bor(src_counts, slot_fired);
        let quiet = cx.b.ins().iconst(types::I64, STALE);
        let moved = cx.b.ins().iconst(types::I64, STALE | MOVED);
        let quiet = cx.b.ins().select(resized, moved, quiet);
        let zero = cx.b.ins().iconst(types::I64, 0);
        cx.b.ins().select(fires, zero, quiet)
    }
}

/// Where a loop's slots put their results.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum SinkKind {
    /// A value buf, in slot order.
    Buf,
    /// A find's first taken value.
    Find,
}

/// The sink of a loop open in the function being emitted.
#[derive(Clone, Copy)]
pub(super) enum Sink {
    Buf(ClifValue),
    /// The taken flag and value, bound as an env local above `mark`.
    Find {
        found: Variable,
        taken: ValueVar,
        mark: usize,
    },
}

/// What one iteration of a loop works with, in the function it is
/// emitted in: the source, the sink and the slot flags' accumulators.
pub(super) struct Slots {
    pub(super) src: ClifValue,
    pub(super) parts: Parts,
    /// The cursor this function's loop reads a walked source through.
    pub(super) cursor: Option<ClifValue>,
    pub(super) src_disc: ClifValue,
    pub(super) sink: Sink,
    pub(super) accs: Accs,
}

impl Slots {
    /// Bind what the callback takes of this slot ([`bind_slot`]).
    fn bind(
        &self,
        cx: &mut BodyCx,
        i: ClifValue,
        elems: &[HofElem],
    ) -> Result<SlotBound> {
        let src = (self.parts, self.src, self.cursor);
        bind_slot(cx, src, self.src_disc, i, elems)
    }

    fn buf(&self) -> ClifValue {
        match self.sink {
            Sink::Buf(buf) => buf,
            Sink::Find { .. } => unreachable!("a buf loop's sink"),
        }
    }

    fn found(&self) -> (Variable, ValueVar) {
        match self.sink {
            Sink::Find { found, taken, .. } => (found, taken),
            Sink::Buf(_) => unreachable!("a find loop's sink"),
        }
    }
}

/// A finished loop's result: owned ValArray bits, or a find's
/// `(disc, payload)`.
pub(super) enum Sunk {
    Buf(ClifValue),
    Find(ClifValue, ClifValue),
}

impl Sunk {
    fn array(self) -> ClifValue {
        match self {
            Sunk::Buf(ptr) => ptr,
            Sunk::Find(..) => unreachable!("a buf loop's result"),
        }
    }

    fn taken(self) -> (ClifValue, ClifValue) {
        match self {
            Sunk::Find(disc, payload) => (disc, payload),
            Sunk::Buf(_) => unreachable!("a find loop's result"),
        }
    }
}

/// Open a sink for `cap` slots: a registered value buf, or a find's
/// result bound so an abort in a later slot drops a taken value.
pub(super) fn open_sink(cx: &mut BodyCx, kind: SinkKind, cap: ClifValue) -> Result<Sink> {
    Ok(match kind {
        SinkKind::Buf => Sink::Buf(open_value_buf(cx, cap)?),
        SinkKind::Find => {
            let (found, taken) = found_vars(cx);
            let mark = bind_taken(cx, taken);
            Sink::Find { found, taken, mark }
        }
    })
}

/// One iteration of a loop, emitted in whichever function runs it.
pub(super) trait Iteration:
    for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>, &LoopFrame, &Slots) -> Result<()>
{
}

impl<I> Iteration for I where
    I: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>, &LoopFrame, &Slots) -> Result<()>
{
}

/// Run `iteration` over `len` slots of a source with disc `src_disc`,
/// folding them into `accs` and `kind`'s sink: inline, or outlined into
/// a chunk at a body's top level, where its slots may fork.
fn emit_slots(
    cx: &mut BodyCx,
    flags: &SlotFlags,
    kind: SinkKind,
    (src, parts, src_disc, len): (ClifValue, Parts, ClifValue, ClifValue),
    facts: &LoopBody,
    iteration: impl Iteration,
) -> Result<Sunk> {
    let (accs, entered) = (flags.accs, flags.entered);
    let keyed = match parts {
        Parts::Keyed if cx.keeps_slot_state(&facts.sites) => {
            Some(cx.claim_keyed(src, src_disc)?)
        }
        Parts::Array | Parts::Walked | Parts::Keyed => None,
    };
    if cx.env.loop_depth == 0 && !crate::dbgenv::graphix_no_outline() {
        let lp = outline::Loop { kind, src, parts, src_disc, len, entered, facts, keyed };
        return outline::emit_outlined(cx, lp, accs, iteration);
    }
    let sink = open_sink(cx, kind, len)?;
    let zero = cx.b.ins().iconst(types::I64, 0);
    let cursor = open_cursor(cx, parts, src, zero)?;
    let lp = open_loop(cx, len, src_disc, &facts.sites, entered, keyed)?;
    iteration(cx, &lp, &Slots { src, parts, cursor, src_disc, sink, accs })?;
    lp.close(cx)?;
    close_cursor(cx, cursor)?;
    Ok(match sink {
        Sink::Buf(buf) => Sunk::Buf(finalize_valarray(cx, buf)?),
        Sink::Find { taken, mark, .. } => {
            cx.env.truncate(mark);
            let taken = taken.read(cx.b);
            Sunk::Find(taken.disc, taken.payload)
        }
    })
}

/// One iteration of an array loop that pushes into a value buf, given it.
trait BufStep:
    for<'x, 'y, 'z> FnOnce(
    &mut BodyCx<'x, 'y, 'z>,
    &LoopFrame,
    &Slots,
    ClifValue,
) -> Result<()>
{
}

impl<I> BufStep for I where
    I: for<'x, 'y, 'z> FnOnce(
        &mut BodyCx<'x, 'y, 'z>,
        &LoopFrame,
        &Slots,
        ClifValue,
    ) -> Result<()>
{
}

/// One iteration of an array loop that takes its first match, given the
/// taken flag, disc and payload.
trait FindStep:
    for<'x, 'y, 'z> FnOnce(
    &mut BodyCx<'x, 'y, 'z>,
    &LoopFrame,
    &Slots,
    (Variable, ValueVar),
) -> Result<()>
{
}

impl<I> FindStep for I where
    I: for<'x, 'y, 'z> FnOnce(
        &mut BodyCx<'x, 'y, 'z>,
        &LoopFrame,
        &Slots,
        (Variable, ValueVar),
    ) -> Result<()>
{
}

/// The frame every array loop shares: the source held, its length, the
/// slot flags, the slots run into a sink of `sink`, the source released.
fn array_loop(
    cx: &mut BodyCx,
    arr: ArraySrc,
    kind: LoopKind,
    sink: SinkKind,
    facts: &LoopBody,
    iteration: impl Iteration,
) -> Result<(Sunk, SlotFlags)> {
    arr.hold(cx);
    let len = arr.len(cx)?;
    let flags = SlotFlags::new(cx, len, kind);
    let src = (arr.ptr, arr.parts, arr.disc, len);
    let sunk = emit_slots(cx, &flags, sink, src, facts, iteration)?;
    arr.drop_held(cx)?;
    Ok((sunk, flags))
}

/// [`array_loop`] into a value buf: the result array.
fn array_buf_loop(
    cx: &mut BodyCx,
    arr: ArraySrc,
    kind: LoopKind,
    facts: &LoopBody,
    step: impl BufStep,
) -> Result<(ClifValue, SlotFlags)> {
    let iteration = |cx: &mut BodyCx, lp: &LoopFrame, s: &Slots| step(cx, lp, s, s.buf());
    let (sunk, flags) = array_loop(cx, arr, kind, SinkKind::Buf, facts, iteration)?;
    Ok((sunk.array(), flags))
}

/// [`array_loop`] taking the first match: its `(disc, payload)`.
fn array_find_loop(
    cx: &mut BodyCx,
    arr: ArraySrc,
    kind: LoopKind,
    facts: &LoopBody,
    step: impl FindStep,
) -> Result<((ClifValue, ClifValue), SlotFlags)> {
    let iteration =
        |cx: &mut BodyCx, lp: &LoopFrame, s: &Slots| step(cx, lp, s, s.found());
    let (sunk, flags) = array_loop(cx, arr, kind, SinkKind::Find, facts, iteration)?;
    Ok((sunk.taken(), flags))
}

pub(crate) fn emit_init_loop<F>(
    cx: &mut BodyCx,
    n_raw: ClifValue,
    n_disc: ClifValue,
    n_prim: PrimType,
    idx_name: &ArcStr,
    idx_id: Option<BindId>,
    out_typ: &Type,
    out_src: CompositeSource,
    facts: &LoopBody,
    body: F,
) -> Result<(ClifValue, SlotFlags, ClifValue)>
where
    F: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>) -> Result<CompiledExpr>,
{
    let n_widened = widen_to_i64(cx.b, n_raw, n_prim)?;
    let zero = cx.b.ins().iconst(types::I64, 0);
    let is_negative = cx.b.ins().icmp(IntCC::SignedLessThan, n_widened, zero);
    let n = cx.b.ins().select(is_negative, zero, n_widened);
    let max = cx.b.ins().iconst(types::I64, crate::node::MAX_ARRAY_INIT_LEN);
    let oversize = cx.b.ins().icmp(IntCC::SignedGreaterThan, n, max);
    {
        let fired = is_fresh(cx.b, n_disc);
        let report = cx.b.ins().band(oversize, fired);
        let report_bl = cx.b.create_block();
        let cont_bl = cx.b.create_block();
        cx.b.ins().brif(report, report_bl, &[], cont_bl, &[]);
        cx.b.switch_to_block(report_bl);
        cx.b.seal_block(report_bl);
        cx.call_helper("graphix_init_oversize", &[n])?;
        cx.b.ins().jump(cont_bl, &[]);
        cx.b.switch_to_block(cont_bl);
        cx.b.seal_block(cont_bl);
    }
    // An over-limit count is bottom: taint the count's disc (so the
    // stored length and slot tables are kept, not reset to 0) but keep
    // its STALE bit, since a count that fired over the limit is a fresh
    // bottom. The loop bound clamps to 0.
    let forced_bits = cx.b.ins().iconst(types::I64, TAINT);
    let forced_disc = cx.b.ins().bor(n_disc, forced_bits);
    let n_disc = cx.b.ins().select(oversize, forced_disc, n_disc);
    let n = cx.b.ins().select(oversize, zero, n);
    let flags = SlotFlags::new(cx, n, LoopKind::Slots);
    let src = (zero, Parts::Array, n_disc, n);
    let sunk = emit_slots(cx, &flags, SinkKind::Buf, src, facts, {
        |cx, lp, s| {
            let ((), value) = lp.run(
                cx,
                |cx, _| {
                    let idx_disc = scalar_disc(cx.b, PrimType::I64);
                    let idx_disc = elem_disc(cx, idx_disc, s.src_disc);
                    let idx_disc_var = cx.b.declare_var(types::I64);
                    cx.b.def_var(idx_disc_var, idx_disc);
                    let (name, i_var) = (idx_name.clone(), lp.i_var);
                    bind_scalar_var_with_disc(
                        cx,
                        name,
                        PrimType::I64,
                        i_var,
                        idx_disc_var,
                        idx_id,
                    );
                    Ok(())
                },
                body,
            )?;
            s.accs.fold(cx, value.disc);
            push_field(cx, s.buf(), value, out_typ, out_src)?;
            cx.env.truncate(lp.mark);
            Ok(())
        }
    })?;
    Ok((sunk.array(), flags, n_disc))
}

pub(crate) fn emit_map_loop<F>(
    cx: &mut BodyCx,
    arr: ArraySrc,
    elems: &[HofElem],
    out_typ: &Type,
    out_src: CompositeSource,
    facts: &LoopBody,
    body: F,
) -> Result<(ClifValue, SlotFlags)>
where
    F: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>) -> Result<CompiledExpr>,
{
    array_buf_loop(cx, arr, LoopKind::Slots, facts, {
        |cx: &mut BodyCx, lp: &LoopFrame, s: &Slots, buf: ClifValue| {
            let (bound, value) = lp.run(cx, |cx, i| s.bind(cx, i, elems), body)?;
            s.accs.fold(cx, value.disc);
            push_field(cx, buf, value, out_typ, out_src)?;
            bound.drop(cx)?;
            cx.env.truncate(lp.mark);
            Ok(())
        }
    })
}

/// The filter loop: the result is what `predicate` keeps of the source,
/// an array's element moved from its bind, a walked collection's parts
/// (a list's head, a map's key then value) pushed from where they stand.
pub(crate) fn emit_filter_loop<F>(
    cx: &mut BodyCx,
    arr: ArraySrc,
    elems: &[HofElem],
    facts: &LoopBody,
    predicate: F,
) -> Result<(ClifValue, SlotFlags)>
where
    F: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>) -> Result<CompiledExpr>,
{
    array_buf_loop(cx, arr, LoopKind::PassThrough, facts, {
        |cx: &mut BodyCx, lp: &LoopFrame, s: &Slots, buf: ClifValue| {
            let (bound, keep) = lp.run(cx, |cx, i| s.bind(cx, i, elems), predicate)?;
            s.accs.fold(cx, keep.disc);
            bound.drop_leaves(cx)?;
            cx.env.truncate(lp.mark);
            let push_block = cx.b.create_block();
            let drop_block = cx.b.create_block();
            let advance = cx.b.create_block();
            cx.b.ins().brif(keep.payload, push_block, &[], drop_block, &[]);
            cx.b.switch_to_block(push_block);
            cx.b.seal_block(push_block);
            match s.cursor {
                Some(cursor) => {
                    bound.drop_elems(cx)?;
                    cx.call_helper("graphix_cursor_keep", &[cursor, buf])?;
                }
                None => {
                    for (bound, elem) in bound.0.iter().zip(elems) {
                        let (_, vv) = bound.elem;
                        let (disc, payload) = (vv.disc, vv.payload);
                        let cv =
                            CompiledExpr::new(cx.b.use_var(disc), cx.b.use_var(payload));
                        push_field(cx, buf, cv, elem.typ, CompositeSource::Owned)?;
                    }
                }
            }
            cx.b.ins().jump(advance, &[]);
            cx.b.switch_to_block(drop_block);
            cx.b.seal_block(drop_block);
            bound.drop_elems(cx)?;
            cx.b.ins().jump(advance, &[]);
            cx.b.switch_to_block(advance);
            cx.b.seal_block(advance);
            Ok(())
        }
    })
}

pub(crate) fn emit_filter_map_loop<F>(
    cx: &mut BodyCx,
    arr: ArraySrc,
    elems: &[HofElem],
    out_src: CompositeSource,
    facts: &LoopBody,
    body: F,
) -> Result<(ClifValue, SlotFlags)>
where
    F: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>) -> Result<CompiledExpr>,
{
    array_buf_loop(cx, arr, LoopKind::Slots, facts, {
        |cx: &mut BodyCx, lp: &LoopFrame, s: &Slots, buf: ClifValue| {
            let (bound, value) = lp.run(cx, |cx, i| s.bind(cx, i, elems), body)?;
            cx.env.truncate(lp.mark);
            s.accs.fold(cx, value.disc);
            let disc = clean_disc(cx.b, value.disc);
            let is_null = cx.b.ins().icmp_imm_s(IntCC::Equal, disc, value_disc::NULL);
            let push_block = cx.b.create_block();
            let advance = cx.b.create_block();
            cx.b.ins().brif(is_null, advance, &[], push_block, &[]);
            cx.b.switch_to_block(push_block);
            cx.b.seal_block(push_block);
            // A non-null result is a two-word `Keep(v)` Value; the helper
            // pushes its `v`.
            let helper = match out_src {
                CompositeSource::Owned => "graphix_value_buf_push_kept",
                CompositeSource::Borrowed => "graphix_value_buf_push_kept_borrowed",
            };
            cx.call_helper(helper, &[buf, value.disc, value.payload])?;
            cx.b.ins().jump(advance, &[]);
            cx.b.switch_to_block(advance);
            cx.b.seal_block(advance);
            bound.drop(cx)?;
            Ok(())
        }
    })
}

/// How a flat_map body result splices into the output buf: an array
/// result extends via its owned ValArray ptr; a list result walks the
/// cons chain (a non-list value pushes as a single element); a map
/// result adds its entries, key then value.
#[derive(Clone, Copy)]
pub enum FlatMapExtend {
    Array,
    List,
    Map,
}

pub(crate) fn emit_flat_map_loop<F>(
    cx: &mut BodyCx,
    arr: ArraySrc,
    elems: &[HofElem],
    extend_kind: FlatMapExtend,
    facts: &LoopBody,
    body: F,
) -> Result<(ClifValue, SlotFlags)>
where
    F: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>) -> Result<CompiledExpr>,
{
    array_buf_loop(cx, arr, LoopKind::Slots, facts, {
        |cx: &mut BodyCx, lp: &LoopFrame, s: &Slots, buf: ClifValue| {
            let (bound, value) = lp.run(cx, |cx, i| s.bind(cx, i, elems), body)?;
            s.accs.fold(cx, value.disc);
            bound.drop(cx)?;
            cx.env.truncate(lp.mark);
            match extend_kind {
                FlatMapExtend::Array => cx.call_helper(
                    "graphix_value_buf_extend_from_array",
                    &[buf, value.payload],
                )?,
                FlatMapExtend::List => cx.call_helper(
                    "graphix_value_buf_extend_from_list",
                    &[buf, value.disc, value.payload],
                )?,
                FlatMapExtend::Map => cx.call_helper(
                    "graphix_value_buf_extend_from_map",
                    &[buf, value.disc, value.payload],
                )?,
            };
            Ok(())
        }
    })
}

/// Destructure leaves for a `|(k, v)|`-style pattern over a tuple-typed
/// value: per bound leaf its pattern `BindId`, tuple position and
/// [`LocalKind`]. `None` when the type isn't a tuple or a bound position
/// has no kernel shape (the caller node-walks); empty binds give
/// `Some(empty)`.
pub(crate) fn elem_leaves(
    in_elem: &Type,
    elem_binds: &[(BindId, usize)],
) -> Option<Leaves> {
    if elem_binds.is_empty() {
        return Some(Leaves::new());
    }
    let Type::Tuple(ts) = in_elem else { return None };
    elem_binds
        .iter()
        .map(|(id, i)| {
            let kind = kernel_abi::abi_kind(ts.get(*i)?).and_then(LocalKind::of)?;
            Some((*id, crate::rep::TUPLE_BASE + *i, kind))
        })
        .collect()
}

/// The fold accumulator's shape: how the loop-carried value is held,
/// made owned, and dropped when replaced.
pub(crate) enum FoldAcc<'a> {
    /// A register scalar. Owns nothing.
    Scalar(PrimType),
    /// Owned ValArray bits. The loop owns the current acc: each
    /// iteration the body's result is made owned and the old acc
    /// dropped. `leaves` are the acc pattern's destructure leaves,
    /// re-read off the current acc each iteration.
    Composite {
        leaves: &'a [Leaf],
        /// The acc parameter's destructure past a flat tuple, over the
        /// acc's frozen type.
        pattern: Option<(&'a StructPatternNode, &'a Type)>,
    },
    /// An owned `ArcStr`. String reads always clone, so results are
    /// already owned; the old acc still drops when replaced.
    Str,
    /// An owned two-word Value. Its real value disc varies per
    /// iteration (a nullable acc alternates Null and its value), so the
    /// disc Variable carries the whole disc, never a re-based constant.
    Value,
}

impl FoldAcc<'_> {
    pub(super) fn local_kind(&self) -> LocalKind {
        match self {
            FoldAcc::Scalar(p) => LocalKind::Scalar(*p),
            FoldAcc::Composite { .. } => LocalKind::Composite,
            FoldAcc::Str => LocalKind::String,
            FoldAcc::Value => LocalKind::Value,
        }
    }

    /// `(payload, disc)` of a new acc made owned from `cv`, which came
    /// from `src`.
    fn owned(
        &self,
        cx: &mut BodyCx,
        cv: CompiledExpr,
        src: CompositeSource,
    ) -> Result<(ClifValue, ClifValue)> {
        Ok(match self {
            FoldAcc::Composite { .. } => {
                (ensure_owned_composite_src(cx, src, cv.payload)?, cv.disc)
            }
            FoldAcc::Scalar(_) | FoldAcc::Str => (cv.payload, cv.disc),
            FoldAcc::Value => {
                let (d, p) = ensure_owned_value_src(cx, src, cv.disc, cv.payload)?;
                (p, d)
            }
        })
    }

    /// The next carried disc: the whole disc minus the other tag bits for
    /// [`FoldAcc::Value`], re-based on the shape's clean disc otherwise so
    /// only the tag bits ride.
    fn carry_disc(&self, cx: &mut BodyCx, from_disc: ClifValue) -> ClifValue {
        let base = match self {
            FoldAcc::Value => {
                const KEEP: i64 = !TAG_MASK as i64 | TAGS;
                return cx.b.ins().band_imm_u(from_disc, KEEP);
            }
            FoldAcc::Scalar(p) => scalar_disc(cx.b, *p),
            FoldAcc::Composite { .. } => cx.b.ins().iconst(types::I64, value_disc::ARRAY),
            FoldAcc::Str => cx.b.ins().iconst(types::I64, value_disc::STRING),
        };
        let t = cx.b.ins().band_imm_u(from_disc, TAGS);
        cx.b.ins().bor(base, t)
    }
}

/// `array::fold(arr, init, |acc, x| body)`. Each iteration binds the
/// acc first, then the element (the order is load-bearing); the body's
/// result becomes the next acc. `init` and `body` return their result
/// with where it comes from, which decides whether owning it clones.
pub(crate) fn emit_fold_loop<'a, 'f, 'c, I, F>(
    cx: &mut BodyCx<'a, 'f, 'c>,
    src: FoldSrc,
    acc: FoldAcc,
    acc_name: &ArcStr,
    acc_id: Option<BindId>,
    elems: &[HofElem],
    facts: &LoopBody,
    init: I,
    body: F,
) -> Result<(CompiledExpr, SlotFlags)>
where
    I: FnOnce(&mut BodyCx<'a, 'f, 'c>) -> Result<(CompiledExpr, CompositeSource)>,
    F: FnOnce(&mut BodyCx<'a, 'f, 'c>) -> Result<(CompiledExpr, CompositeSource)>,
{
    src.src().hold(cx);
    let len = src.len(cx)?;
    let kind = acc.local_kind();
    // The acc's TAINT and STALE are loop-carried in its own disc; STALE
    // must ride or an acc-consuming body reads FIRED on every run.
    let acc_vv = ValueVar::owned(cx.b, kind);
    let mut flags = SlotFlags::new(cx, len, LoopKind::Fold);
    let (init_cv, init_src) = init(cx)?;
    // A pointer-shaped acc is loop-owned from the start: a borrowed init
    // clones here.
    let (init_pay, init_disc) = acc.owned(cx, init_cv, init_src)?;
    let d0 = acc.carry_disc(cx, init_disc);
    acc_vv.define(cx.b, d0, init_pay);
    let fl = src.open(cx, len, &facts.sites, flags.entered)?;
    // The acc binds before the interrupt poll so the poll's abort cleanup
    // drops an owned acc. Acc leaves carry the acc's loop-carried
    // TAINT|STALE; unlike an element, the acc can be tainted.
    let ((bound, acc_leaves), (new_acc, new_src)) = fl.lp.run(
        cx,
        |cx, i| {
            if let Some(d) = deliver_acc_to_new_slot(cx, acc_vv.disc, fl.reseated) {
                acc_vv.define_disc(cx.b, d);
            }
            cx.env.bind(acc_name.clone(), acc_vv, kind, acc_id);
            let bound = fl.bind(cx, i, elems)?;
            let acc_leaves = match &acc {
                FoldAcc::Composite { leaves, pattern, .. } => {
                    let CompiledExpr { disc: acc_disc, payload: acc_ptr } =
                        acc_vv.read(cx.b);
                    let mut owned = bind_leaves(cx, acc_ptr, acc_disc, TAGS, leaves)?;
                    if let Some((pattern, typ)) = pattern {
                        bind_pattern(cx, pattern, typ, acc_disc, acc_ptr, &mut owned)?;
                    }
                    owned
                }
                _ => OwnedLocals::new(),
            };
            Ok((bound, acc_leaves))
        },
        body,
    )?;
    // Make the new acc owned before anything drops: a borrowed body
    // result (`|acc, x| acc`) may alias the old acc, an element, or a leaf.
    let (new_pay, new_disc) = acc.owned(cx, new_acc, new_src)?;
    emit_drop_local(cx.b, cx.ctx, kind, acc_vv)?;
    drop_locals(cx, &acc_leaves)?;
    bound.drop(cx)?;
    cx.env.truncate(fl.lp.mark);
    // Each body evaluation's STALE folds into the firing flags (a
    // mid-chain body that consumed a fired acc fires the fold even if
    // the final carry is stale); TAINT travels only the acc carry.
    flags.accs.fold_stale(cx, new_disc);
    let d = acc.carry_disc(cx, new_disc);
    acc_vv.define(cx.b, d, new_pay);
    fl.close(cx, &mut flags)?;
    Ok((acc_vv.read(cx.b), flags))
}

/// A new slot's acc is delivered: the chain as it stands, fired. `disc`
/// is the acc's carried disc; in a slot, its value delivered.
// CR claude for claude: [bug/medium] A fold's new slot takes its accumulator fired
// whether or not what feeds it fired. This function does it in kernels and
// FoldQ::update's fresh-slot seed does it in the node-walk. So entering a body after
// the program's birth, or waking one whose fold source grew while it slept, fires a
// fold whose source and init both stand. A map over the same source stays quiet.
// CLAUDE.md says entering a slot is not an event and a wake fires nothing for anyone.
// design/bind_driven_bodies.md says a fold's accumulator fires when what feeds it fires
// (the init for slot 0, the slot before it) and that a slot born at an outer wake is
// quiet. design/kernel_instance_state.md says the opposite ("a fold's new slot takes
// its accumulator as delivered"), and
// graphix-fuzz/findings/review-fusion-oct2026/02_slot_birth_reads_standing.gx counts on
// it. Rule which is intended. If bind-driven, seed the acc with the feeder's own tag in
// both engines, delete this function and re-judge that pin. If delivered, write the
// exception into bind_driven_bodies.md. probe:
// design/review-2026-11-16/repro/f-scaffold-body-fold-new-slot-acc-fires.gx
// (f-scaffold-body-01)
// 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q2a): bind-driven; seed a fresh fold
// slot's `acc` with its feeder's tag (`init` for slot 0, previous slot for rest) in
// both engines, update `kernel_instance_state.md`, and re-judge
// `02_slot_birth_reads_standing.gx`.
fn deliver_acc_to_new_slot(
    cx: &mut BodyCx,
    disc: Variable,
    reseated: Option<ClifValue>,
) -> Option<ClifValue> {
    let s = cx.env.slot?;
    let d = cx.b.use_var(disc);
    let fired = cx.b.ins().band_imm_u(d, !STALE);
    let new = cx.b.ins().icmp_imm_s(IntCC::NotEqual, s.new, 0);
    // a kept slot of a keyed loop may follow another slot than it did:
    // the accumulator it reads moved, whatever fed it
    let kept = match reseated {
        None => d,
        Some(reseated) => {
            let quiet = cx.b.ins().band_imm_u(d, STALE | TAINT);
            let quiet = cx.b.ins().icmp_imm_s(IntCC::Equal, quiet, STALE);
            let reseated = cx.b.ins().icmp_imm_s(IntCC::NotEqual, reseated, 0);
            let moves = cx.b.ins().band(quiet, reseated);
            let moved = cx.b.ins().bor_imm_u(d, MOVED);
            cx.b.ins().select(moves, moved, d)
        }
    };
    Some(cx.b.ins().select(new, fired, kept))
}

/// How a fold's callback names an acc it carries field by field.
pub(crate) enum AccNames {
    /// One name, read field by field (`p.0`).
    Whole(BindId),
    /// A tuple pattern's names, each with its field.
    Fields(Vec<(BindId, usize)>),
}

/// [`emit_fold_loop`] for an acc that is a tuple of scalars, carried as
/// one register per field: each iteration binds the fields as locals the
/// acc's field reads take (`JitEnv::unpack`), `fields` emits the body's
/// fields, and the tuple is built once, after the loop.
pub(crate) fn emit_fold_fields_loop<'a, 'f, 'c, I, F>(
    cx: &mut BodyCx<'a, 'f, 'c>,
    src: FoldSrc,
    prims: &[PrimType],
    acc_name: &ArcStr,
    acc_names: &AccNames,
    elems: &[HofElem],
    facts: &LoopBody,
    init_src: CompositeSource,
    init: I,
    fields: F,
) -> Result<(CompiledExpr, SlotFlags)>
where
    I: FnOnce(&mut BodyCx<'a, 'f, 'c>) -> Result<CompiledExpr>,
    F: FnOnce(&mut BodyCx<'a, 'f, 'c>) -> Result<SmallVec<[CompiledExpr; 4]>>,
{
    src.src().hold(cx);
    let len = src.len(cx)?;
    let vars: SmallVec<[Variable; 4]> =
        prims.iter().map(|p| cx.b.declare_var(prim_to_clif(*p))).collect();
    // the acc's TAINT and STALE, which every field's disc carries
    let carry = cx.b.declare_var(types::I64);
    let mut flags = SlotFlags::new(cx, len, LoopKind::Fold);
    let init_cv = init(cx)?;
    let read = |cx: &mut BodyCx, k: usize, p: PrimType| {
        let typ = Type::Primitive(p.to_typ().into());
        let idx = cx.b.ins().iconst(types::I64, (crate::rep::TUPLE_BASE + k) as i64);
        super::nodes::emit_taint_guarded_read(cx, init_cv.disc, &typ, |cx| {
            super::scalar::compile_element_read(
                cx.b,
                init_cv.payload,
                idx,
                &typ,
                super::scalar::ElementRead::ArrayIndex,
                cx.ctx,
            )
        })
    };
    for (k, (p, v)) in prims.iter().zip(vars.iter()).enumerate() {
        let cv = read(cx, k, *p)?;
        cx.b.def_var(*v, cv.payload);
    }
    if init_src == CompositeSource::Owned {
        cx.call_helper("graphix_valarray_drop", &[init_cv.payload])?;
    }
    let c0 = cx.b.ins().band_imm_u(init_cv.disc, TAGS);
    cx.b.def_var(carry, c0);
    let fl = src.open(cx, len, &facts.sites, flags.entered)?;
    let (bound, new_fields) = fl.lp.run(
        cx,
        |cx, i| {
            if let Some(d) = deliver_acc_to_new_slot(cx, carry, fl.reseated) {
                cx.b.def_var(carry, d);
            }
            let mut ids: SmallVec<[BindId; 4]> = SmallVec::new();
            for (k, (p, v)) in prims.iter().zip(vars.iter()).enumerate() {
                let id = match acc_names {
                    AccNames::Whole(_) => BindId::new(),
                    AccNames::Fields(leaves) => {
                        match leaves.iter().find(|(_, i)| *i == k) {
                            Some((id, _)) => *id,
                            None => continue,
                        }
                    }
                };
                let c = cx.b.use_var(carry);
                let base = scalar_disc(cx.b, *p);
                let d = cx.b.ins().bor(base, c);
                let dv = cx.b.declare_var(types::I64);
                cx.b.def_var(dv, d);
                bind_scalar_var_with_disc(cx, acc_name.clone(), *p, *v, dv, Some(id));
                ids.push(id);
            }
            if let AccNames::Whole(acc_id) = acc_names {
                cx.env.unpack(*acc_id, ids);
            }
            fl.bind(cx, i, elems)
        },
        fields,
    )?;
    bound.drop(cx)?;
    cx.env.truncate(fl.lp.mark);
    let discs: SmallVec<[ClifValue; 4]> = new_fields.iter().map(|f| f.disc).collect();
    let zero = cx.b.ins().iconst(types::I64, 0);
    let new_disc = super::abi::propagate_flags(cx.b, zero, &discs);
    // each field's STALE folds into the firing flags, as a body's does
    for d in discs.iter() {
        flags.accs.fold_stale(cx, *d);
    }
    let c = cx.b.ins().band_imm_u(new_disc, TAGS);
    cx.b.def_var(carry, c);
    for (f, v) in new_fields.iter().zip(vars.iter()) {
        cx.b.def_var(*v, f.payload);
    }
    fl.close(cx, &mut flags)?;
    let cap = cx.b.ins().iconst(types::I64, prims.len() as i64 + 1);
    let buf = open_value_buf(cx, cap)?;
    super::nodes::push_marker(cx, buf, crate::rep::Kind::Tuple)?;
    for (p, v) in prims.iter().zip(vars.iter()) {
        let payload = cx.b.use_var(*v);
        let disc = scalar_disc(cx.b, *p);
        let typ = Type::Primitive(p.to_typ().into());
        push_field(
            cx,
            buf,
            CompiledExpr::new(disc, payload),
            &typ,
            CompositeSource::Owned,
        )?;
    }
    let payload = finalize_valarray(cx, buf)?;
    let base = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
    let c = cx.b.use_var(carry);
    let disc = cx.b.ins().bor(base, c);
    Ok((CompiledExpr::new(disc, payload), flags))
}

/// Bind a find loop's result pair as an owned Value local, so an abort
/// in a later iteration drops a taken value; returns the mark that
/// unbinds it once the loop hands the result over.
fn bind_taken(cx: &mut BodyCx, taken: ValueVar) -> usize {
    let mark = cx.env.mark();
    cx.env.bind(ArcStr::new(), taken, LocalKind::Value, None);
    mark
}

/// A find loop's result pair: `Value::Null` until an iteration takes
/// its value.
fn found_vars(cx: &mut BodyCx) -> (Variable, ValueVar) {
    let found = cx.b.declare_var(types::I8);
    let zero8 = cx.b.ins().iconst(types::I8, 0);
    cx.b.def_var(found, zero8);
    let taken = ValueVar::owned(cx.b, LocalKind::Value);
    let null_disc = cx.b.ins().iconst(types::I64, value_disc::NULL);
    let zero64 = cx.b.ins().iconst(types::I64, 0);
    taken.define(cx.b, null_disc, zero64);
    (found, taken)
}

/// Branch to a take block when `cond` holds and nothing was taken yet;
/// the builder ends in the take block and the discard block is returned.
fn branch_take(cx: &mut BodyCx, cond: ClifValue, found: Variable) -> (Block, Block) {
    let not_found = {
        let found = cx.b.use_var(found);
        cx.b.ins().icmp_imm_s(IntCC::Equal, found, 0)
    };
    let take = cx.b.ins().band(cond, not_found);
    let take_block = cx.b.create_block();
    let discard = cx.b.create_block();
    let advance = cx.b.create_block();
    cx.b.ins().brif(take, take_block, &[], discard, &[]);
    cx.b.switch_to_block(take_block);
    cx.b.seal_block(take_block);
    (discard, advance)
}

/// The find loop: the result is the first slot `predicate` takes, an
/// array's element moved from its bind, a walked collection's read off
/// the cursor (a list's head, a map's entry as a pair).
pub(crate) fn emit_find_loop<F>(
    cx: &mut BodyCx,
    arr: ArraySrc,
    elems: &[HofElem],
    facts: &LoopBody,
    predicate: F,
) -> Result<((ClifValue, ClifValue), SlotFlags)>
where
    F: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>) -> Result<CompiledExpr>,
{
    array_find_loop(cx, arr, LoopKind::PassThrough, facts, {
        |cx: &mut BodyCx,
         lp: &LoopFrame,
         s: &Slots,
         (found_var, result): (Variable, ValueVar)| {
            let (bound, keep) = lp.run(cx, |cx, i| s.bind(cx, i, elems), predicate)?;
            s.accs.fold(cx, keep.disc);
            bound.drop_leaves(cx)?;
            cx.env.truncate(lp.mark);
            if s.cursor.is_some() {
                bound.drop_elems(cx)?;
            }
            let (discard, advance) = branch_take(cx, keep.payload, found_var);
            // the taken slot, in its Value encoding
            let (disc, payload) = match (s.cursor, &bound.0[..]) {
                (Some(cursor), _) => {
                    let taken = cx.call_helper("graphix_cursor_taken", &[cursor])?;
                    (clean_disc(cx.b, taken[0]), taken[1])
                }
                (None, [bound]) => match bound.elem {
                    (LocalKind::Scalar(p), vv) => {
                        let value = cx.b.use_var(vv.payload);
                        let disc = cx.b.ins().iconst(types::I64, prim_to_value_disc(p));
                        (disc, scalar_to_payload_i64(cx.b, p, value))
                    }
                    (LocalKind::Composite, vv) => (
                        cx.b.ins().iconst(types::I64, value_disc::ARRAY),
                        cx.b.use_var(vv.payload),
                    ),
                    (LocalKind::String, vv) => (
                        cx.b.ins().iconst(types::I64, value_disc::STRING),
                        cx.b.use_var(vv.payload),
                    ),
                    (LocalKind::Value, vv) => {
                        (cx.b.use_var(vv.disc), cx.b.use_var(vv.payload))
                    }
                },
                (None, _) => return Err(anyhow!("an array's find takes its element")),
            };
            result.define(cx.b, disc, payload);
            let one = cx.b.ins().iconst(types::I8, 1);
            cx.b.def_var(found_var, one);
            cx.b.ins().jump(advance, &[]);
            cx.b.switch_to_block(discard);
            cx.b.seal_block(discard);
            if s.cursor.is_none() {
                bound.drop_elems(cx)?;
            }
            cx.b.ins().jump(advance, &[]);
            cx.b.switch_to_block(advance);
            cx.b.seal_block(advance);
            Ok(())
        }
    })
}

pub(crate) fn emit_find_map_loop<F>(
    cx: &mut BodyCx,
    arr: ArraySrc,
    elems: &[HofElem],
    facts: &LoopBody,
    body: F,
) -> Result<((ClifValue, ClifValue), SlotFlags)>
where
    F: for<'x, 'y, 'z> FnOnce(&mut BodyCx<'x, 'y, 'z>) -> Result<(ClifValue, ClifValue)>,
{
    array_find_loop(cx, arr, LoopKind::Slots, facts, {
        |cx: &mut BodyCx,
         lp: &LoopFrame,
         s: &Slots,
         (found_var, result): (Variable, ValueVar)| {
            let (bound, (disc, payload)) =
                lp.run(cx, |cx, i| s.bind(cx, i, elems), body)?;
            bound.drop(cx)?;
            cx.env.truncate(lp.mark);
            s.accs.fold(cx, disc);
            let clean = clean_disc(cx.b, disc);
            let non_null =
                cx.b.ins().icmp_imm_s(IntCC::NotEqual, clean, value_disc::NULL);
            let (discard, advance) = branch_take(cx, non_null, found_var);
            result.define(cx.b, clean, payload);
            let one = cx.b.ins().iconst(types::I8, 1);
            cx.b.def_var(found_var, one);
            cx.b.ins().jump(advance, &[]);
            cx.b.switch_to_block(discard);
            cx.b.seal_block(discard);
            cx.call_helper("graphix_value_drop", &[disc, payload])?;
            cx.b.ins().jump(advance, &[]);
            cx.b.switch_to_block(advance);
            cx.b.seal_block(advance);
            Ok(())
        }
    })
}

/// What a scaffold-loop body needs of its loop: its per-slot state
/// sites, every nested collection HOF call (a [`StateSite::Loop`]) and
/// every cross-kernel lambda call (a [`StateSite::Call`]), whose tables
/// [`BodyCx::open_slot_tables`] claims; and the bindings it reads from
/// outside, the captures of every kernel it calls included, a nested
/// loop's slots' too (a self-call's callee has no node to read them
/// from), which an outlined loop's chunk is handed. A nested callback
/// body lives behind its own lambda def and anchors its sites in the
/// chain its own loop opens.
pub(crate) struct LoopBody {
    pub(super) sites: LPooled<Vec<StateSite>>,
    pub(super) reads: LPooled<IntSet<BindId>>,
}

impl LoopBody {
    /// Whether no site of the body keeps state a slot at a time: its
    /// loop sizes no table.
    pub(super) fn stateless(&self) -> bool {
        self.sites.is_empty()
    }
}

pub(crate) fn loop_body(cx: &BodyCx, node: &Node) -> LoopBody {
    let mut sites: LPooled<Vec<StateSite>> = LPooled::take();
    fusion::for_each_node(node, &mut |n| match n.view() {
        NodeView::CallSite(cs) => {
            let id = n.spec().id;
            let collection = matches!(
                cs.resolved_apply(),
                Some(ApplyView::Lambda(l)) if l.inline_callback().is_some()
            ) || cs.recursion_callback().is_some()
                || cx.shared_loop(cs).is_some();
            if collection {
                sites.push(StateSite::Loop(id));
            }
            if cx.lambda_site(id).is_some() {
                sites.push(StateSite::Call(id));
            }
        }
        _ => {}
    });
    let mut refs = Refs::default();
    node.refs(&mut refs);
    let mut reads: LPooled<IntSet<BindId>> = LPooled::take();
    refs.with_external_refs(|id| {
        reads.insert(id);
    });
    fusion::for_each_emitted_node(node, &mut |n| {
        if let NodeView::CallSite(cs) = n.view()
            && let Some(callee) = cx.called_kernel(cs)
        {
            reads.extend(callee.captures.iter().map(|c| c.bind_id));
        }
    });
    LoopBody { sites, reads }
}
