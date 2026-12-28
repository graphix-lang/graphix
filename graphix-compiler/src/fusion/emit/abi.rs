//! The value-shape ABI inside a kernel: [`CompiledExpr`], the
//! disc-tag algebra, and [`JitEnv`] (name → local
//! binding, ownership kinds, scope truncation).

use crate::{
    BindId, Tag,
    fusion::kernel_abi::{self, AbiKind, PrimType},
};
use arcstr::ArcStr;
use cranelift_codegen::ir::{
    InstBuilder, MemFlagsData, StackSlot, StackSlotData, StackSlotKind, Type as ClifType,
    Value as ClifValue, condcodes::IntCC, types,
};
use cranelift_frontend::{FunctionBuilder, Variable};
use smallvec::SmallVec;

use super::{
    body::BodyCx,
    scalar::{prim_to_clif, scalar_to_payload_i64},
};

/// `Value` discriminants: netidx gives each `Typ` the bits of the
/// matching `Value` tag (pinned by `value_disc_matches_value_layout`).
/// A Value-shaped expression is a `(disc, payload)` pair of `I64`s.
pub(super) mod value_disc {
    use netidx_value::Typ;

    pub const U8: i64 = Typ::U8 as i64;
    pub const I8: i64 = Typ::I8 as i64;
    pub const U16: i64 = Typ::U16 as i64;
    pub const I16: i64 = Typ::I16 as i64;
    pub const U32: i64 = Typ::U32 as i64;
    pub const I32: i64 = Typ::I32 as i64;
    pub const U64: i64 = Typ::U64 as i64;
    pub const I64: i64 = Typ::I64 as i64;
    pub const F32: i64 = Typ::F32 as i64;
    pub const F64: i64 = Typ::F64 as i64;
    pub const BOOL: i64 = Typ::Bool as i64;
    pub const NULL: i64 = Typ::Null as i64;
    pub const STRING: i64 = Typ::String as i64;
    pub const ERROR: i64 = Typ::Error as i64;
    pub const ARRAY: i64 = Typ::Array as i64;
}

/// The `Value` discriminant for a scalar of `p`.
pub(crate) fn prim_to_value_disc(p: PrimType) -> i64 {
    match p {
        PrimType::I8 => value_disc::I8,
        PrimType::I16 => value_disc::I16,
        PrimType::I32 => value_disc::I32,
        PrimType::I64 => value_disc::I64,
        PrimType::U8 => value_disc::U8,
        PrimType::U16 => value_disc::U16,
        PrimType::U32 => value_disc::U32,
        PrimType::U64 => value_disc::U64,
        PrimType::F32 => value_disc::F32,
        PrimType::F64 => value_disc::F64,
        PrimType::Bool => value_disc::BOOL,
    }
}

/// The two `Variable`s holding a local's `(disc, payload)` words. An
/// owned value's are also kept in a stack slot every definition writes,
/// which its drops read: a read of the variables at a drop would carry the
/// local as a block parameter through every join since its definition,
/// and every abort exit's ladder of drops through all of them.
#[derive(Debug, Clone, Copy)]
pub(super) struct ValueVar {
    pub(super) disc: Variable,
    pub(super) payload: Variable,
    spill: Option<StackSlot>,
}

impl ValueVar {
    /// The variables of a value of `kind` this body owns.
    pub(super) fn owned(b: &mut FunctionBuilder, kind: LocalKind) -> Self {
        let spill = (!matches!(kind, LocalKind::Scalar(_))).then(|| {
            b.create_sized_stack_slot(StackSlotData::new(
                StackSlotKind::ExplicitSlot,
                16,
                3,
            ))
        });
        Self::with_spill(b, kind, spill)
    }

    /// The variables of a value of `kind` another body owns and drops.
    pub(super) fn borrowed(b: &mut FunctionBuilder, kind: LocalKind) -> Self {
        Self::with_spill(b, kind, None)
    }

    /// Whether this local owns a non-scalar value that must be dropped on exit.
    pub(super) fn is_owned(&self) -> bool {
        self.spill.is_some()
    }

    /// Scalar words: nothing to drop.
    pub(super) fn scalar(disc: Variable, payload: Variable) -> Self {
        Self { disc, payload, spill: None }
    }

    fn with_spill(
        b: &mut FunctionBuilder,
        kind: LocalKind,
        spill: Option<StackSlot>,
    ) -> Self {
        let disc = b.declare_var(types::I64);
        let payload = b.declare_var(local_payload_ty(kind));
        Self { disc, payload, spill }
    }

    /// Define both words.
    pub(super) fn define(
        self,
        b: &mut FunctionBuilder,
        disc: ClifValue,
        payload: ClifValue,
    ) {
        self.define_disc(b, disc);
        b.def_var(self.payload, payload);
        if let Some(s) = self.spill {
            b.ins().stack_store(types::I64, payload, s, 8);
        }
    }

    /// Define the disc alone.
    pub(super) fn define_disc(self, b: &mut FunctionBuilder, disc: ClifValue) {
        b.def_var(self.disc, disc);
        if let Some(s) = self.spill {
            b.ins().stack_store(types::I64, disc, s, 0);
        }
    }

    pub(super) fn read(self, b: &mut FunctionBuilder) -> CompiledExpr {
        CompiledExpr::new(b.use_var(self.disc), b.use_var(self.payload))
    }

    /// The words as a drop reads them.
    pub(super) fn read_spilled(self, b: &mut FunctionBuilder) -> CompiledExpr {
        match self.spill {
            Some(s) => CompiledExpr::new(
                b.ins().stack_load(types::I64, types::I64, s, 0),
                b.ins().stack_load(types::I64, types::I64, s, 8),
            ),
            None => self.read(b),
        }
    }
}

/// One emitted expression: a `(disc, payload)` register pair. `disc`
/// is the `I64` discriminant and carries the tag bits ([`TAGS`]);
/// `payload` keeps its natural CLIF type. Taint is forced only
/// at the kernel output and at destructuring consumers, so a bottom an
/// untaken arm never consumes cannot abort the kernel.
#[derive(Debug, Clone, Copy)]
pub struct CompiledExpr {
    pub disc: ClifValue,
    pub payload: ClifValue,
}

/// The bits of `tag` in a disc.
const fn in_disc(tag: Tag) -> i64 {
    (tag.bits() as i64) << 56
}

/// Disc bit 62: the value is a bottom; the payload under it is a
/// placeholder (an owned empty one for a composite kind), never read.
/// The runtime dispatch also sets it for a missing input. Independent
/// of the firing bits ([`QUIET`]): a fresh bottom is an event.
pub(crate) const TAINT: i64 = in_disc(Tag::FRESH_BOTTOM);

/// The firing bits of a value that did not fire this cycle: all of them,
/// so it is their mask and an AND's identity too. When it is not
/// tainted the payload is the standing value. Ops AND the firing bits of
/// their operands while [`TAINT`] ORs ([`propagate_flags`]). They are
/// written whole, never one alone: `Tag`'s four firings are the only
/// patterns a disc holds.
pub(crate) const QUIET: i64 = in_disc(Tag::STALE);

/// The firing bits of a quiet value recomputed at a wake from an input
/// that fired while its region slept (`Tag::MOVED`). A kernel's result
/// carries it to the node that stands the value.
pub(crate) const MOVED: i64 = in_disc(Tag::MOVED);

/// The firing bits of a catch-up delivery or step-birth fire, not a
/// genuine event of this cycle (`Tag::CAUGHT_UP`).
pub(crate) const CAUGHT_UP: i64 = in_disc(Tag::CAUGHT_UP);

/// Disc bit 61, clear where a value fired this cycle: a test, never
/// written alone.
pub(crate) const FIRE_TEST: i64 = (Tag::STALE_BIT as i64) << 56;

/// Disc bit 60, clear in a quiet value that moved: a test, never written
/// alone.
pub(crate) const UNMOVED: i64 = (Tag::UNMOVED_BIT as i64) << 56;

/// The tag bits of a disc.
pub(crate) const TAGS: i64 = TAINT | QUIET;

impl CompiledExpr {
    pub fn new(disc: ClifValue, payload: ClifValue) -> Self {
        Self { disc, payload }
    }
}

/// An `I64` discriminant constant for a scalar of `prim` (taint clear).
pub(super) fn scalar_disc(b: &mut FunctionBuilder, prim: PrimType) -> ClifValue {
    b.ins().iconst(types::I64, prim_to_value_disc(prim))
}

// XCR claude for claude: [perf/high] Native loops cost 1.5 to 2.1 times what they did on
// 02006be5a. A tail loop of 3 million steps goes from 21.3G to 39.5G instructions and
// from 1.02 s to 2.15 s of CPU, a tail call in a fold from 0.50 to 0.86 s, an i64 fold
// from 0.41 to 0.66 s, an f64 one from 0.28 to 0.45 s; `map` and plain recursion are
// unchanged. Every operator now encodes, joins and decodes the caught-up bit, and the
// tail loop's kernel grew from 137 to 215 instructions, all of it tag arithmetic. Store
// the bit as "not genuine", set whenever STALE is: the join of the two planes is then a
// single AND with nothing to encode or decode, about what it cost before, and
// `Tag::join` gets simpler too. `twin_mode_fuses_nested_pure_shapes` saw the kernels
// grow, and 664aae6d8 raised its depth from 25 to 30 so that it passes; put it back.
// probe: design/review-2026-12-26/repro/rev1228-28-fused-loop-cost.gx,
// rev1228-28-native-arith-cost.gx (rev1228-28)
// 2026-12-27 claude: The four firings of a tag are now a chain in which each has the
// bits of the one before it and one more (genuine, caught up, moved, stale), so a join
// of two tags is one OR (TAINT) and one AND (the three firing bits), in Tag::join and
// in propagate_flags; MOVED went the same way, stored inverted. Instructions: the fused
// loop 39.6G to 21.1G (02006be5a 21.4G), native arith 49.3G to 27.3G (31.8G).
// Correction to the text above: twin_mode_fuses_nested_pure_shapes failed at depth 25
// on its array case, whose kernel had become smaller a level, not larger (5895 bytes at
// 5, 11772 at 25, against 7269 and 15779 on 02006be5a), so its fixed prologue
// outweighed the growth. The context word's flags are no longer shifted down and up,
// the prologue is shorter, and the test passes at 25 again. abi_test's
// an_operand_costs_a_join_one_or_and_one_and fails with an encode put back,
// a_kernel_joins_tags_as_the_node_walk_does with a wrong join, tval_test's
// join_is_the_strongest_firing pins the node-walk's.
/// Join the tags of `operands` into `base`, whose firing bits are clear,
/// as [`Tag::join`] does.
pub(super) fn propagate_flags(
    b: &mut FunctionBuilder,
    base: ClifValue,
    operands: &[ClifValue],
) -> ClifValue {
    let Some((first, rest)) = operands.split_first() else { return base };
    if rest.is_empty() {
        let tags = b.ins().band_imm_u(*first, TAGS);
        return b.ins().bor(base, tags);
    }
    let (mut any, mut all) = (*first, *first);
    for op in rest {
        any = b.ins().bor(any, *op);
        all = b.ins().band(all, *op);
    }
    let taint = b.ins().band_imm_u(any, TAINT);
    let firing = b.ins().band_imm_u(all, QUIET);
    let d = b.ins().bor(base, taint);
    b.ins().bor(d, firing)
}

/// OR [`TAINT`] into `base` when `cond` (I8 0/1) is true.
pub(super) fn taint_if(
    b: &mut FunctionBuilder,
    base: ClifValue,
    cond: ClifValue,
) -> ClifValue {
    let tainted = b.ins().bor_imm_u(base, TAINT);
    b.ins().select(cond, tainted, base)
}

/// True (I8 bool) iff the disc's [`TAINT`] bit is set.
pub(super) fn is_tainted(b: &mut FunctionBuilder, disc: ClifValue) -> ClifValue {
    let t = b.ins().band_imm_u(disc, TAINT);
    b.ins().icmp_imm_s(IntCC::NotEqual, t, 0)
}

/// True (I8 bool) iff the disc's [`TAINT`] bit is clear.
pub(super) fn is_untainted(b: &mut FunctionBuilder, disc: ClifValue) -> ClifValue {
    let t = b.ins().band_imm_u(disc, TAINT);
    b.ins().icmp_imm_s(IntCC::Equal, t, 0)
}

/// [`is_untainted`] widened to `I64` for a helper argument.
pub(super) fn emit_untainted_i64(b: &mut FunctionBuilder, disc: ClifValue) -> ClifValue {
    let v = is_untainted(b, disc);
    b.ins().uextend(types::I64, v)
}

/// True (I8 bool) iff neither [`TAINT`] nor [`FIRE_TEST`] is set: the
/// value fired this cycle.
pub(super) fn is_fresh(b: &mut FunctionBuilder, disc: ClifValue) -> ClifValue {
    let m = b.ins().band_imm_u(disc, TAINT | FIRE_TEST);
    b.ins().icmp_imm_s(IntCC::Equal, m, 0)
}

/// A constant's `disc`, whose firing bits are clear, as it fires: only
/// where it is born, caught up in a step's or a frame's birth. The flags
/// are the context word's (`lower::CtxWord`).
pub(super) fn const_stale_gate(
    b: &mut FunctionBuilder,
    born_flag: ClifValue,
    caught_up_birth_flag: ClifValue,
    disc: ClifValue,
) -> ClifValue {
    const _: () = assert!(kernel_abi::CTX_BORN == 1);
    let unborn = b.ins().iadd_imm_s(born_flag, -1);
    let quiet = b.ins().band_imm_u(unborn, QUIET);
    let caught_up = caught_up_bits(b, caught_up_birth_flag);
    let firing = b.ins().bor(quiet, caught_up);
    b.ins().bor(disc, firing)
}

/// The firing bits of a birth's fire: [`CAUGHT_UP`] where the context
/// word's `caught_up_birth_flag` is set, none where it is not.
pub(super) fn caught_up_bits(
    b: &mut FunctionBuilder,
    caught_up_birth_flag: ClifValue,
) -> ClifValue {
    const FLAG: i64 = kernel_abi::CTX_CAUGHT_UP_BIRTH;
    const SHIFT: u32 = CAUGHT_UP.trailing_zeros() - FLAG.trailing_zeros();
    const _: () = assert!(FLAG << SHIFT == CAUGHT_UP);
    b.ins().ishl_imm_u(caught_up_birth_flag, SHIFT as i64)
}

/// Strip the tag bits ([`TAGS`]), leaving the netidx discriminant: a
/// flagged disc is an invalid tag to a `Value` helper or a tag compare.
pub(super) fn clean_disc(b: &mut FunctionBuilder, disc: ClifValue) -> ClifValue {
    b.ins().band_imm_u(disc, !TAGS)
}

/// The kind of an owned non-scalar local.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum OwnedKind {
    Composite,
    String,
    Value,
}

impl From<OwnedKind> for LocalKind {
    fn from(k: OwnedKind) -> Self {
        match k {
            OwnedKind::Composite => LocalKind::Composite,
            OwnedKind::String => LocalKind::String,
            OwnedKind::Value => LocalKind::Value,
        }
    }
}

/// The results `rs` of a read helper as the (disc, payload) of a local
/// of `kind`: a composite or string read returns its bits alone, a value
/// read its pair, a scalar read the scalar.
pub(super) fn owned_words(
    b: &mut FunctionBuilder,
    kind: LocalKind,
    rs: &[ClifValue],
) -> (ClifValue, ClifValue) {
    let (r0, r1) = (rs[0], rs.get(1).copied());
    match (kind, r1) {
        (LocalKind::Scalar(p), _) => (scalar_disc(b, p), r0),
        (LocalKind::Composite, _) => (b.ins().iconst(types::I64, value_disc::ARRAY), r0),
        (LocalKind::String, _) => (b.ins().iconst(types::I64, value_disc::STRING), r0),
        (LocalKind::Value, Some(payload)) => (r0, payload),
        (LocalKind::Value, None) => unreachable!("a value read returns a pair"),
    }
}

/// What a [`Local`]'s `payload` word holds and how it is dropped at
/// scope exit.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum LocalKind {
    /// The scalar at its natural CLIF type; nothing to drop.
    Scalar(PrimType),
    /// Owned ValArray bits, dropped via `graphix_valarray_drop`; reads
    /// borrow.
    Composite,
    /// An owned `ArcStr` pointer, dropped via `graphix_arcstr_drop`; a
    /// read typed a string clones.
    String,
    /// The value word of a two-word Value (a variant, a nullable or any
    /// other value shape), dropped via `graphix_value_drop`; reads borrow.
    Value,
}

impl LocalKind {
    /// The kind of a local holding a value of ABI shape `k`: a bare null
    /// is a two-word value (disc NULL, payload 0); `None` for `Unit`, which
    /// binds no local.
    pub(super) fn of(k: AbiKind) -> Option<Self> {
        Some(match k {
            AbiKind::Scalar(p) => Self::Scalar(p),
            AbiKind::Array | AbiKind::Tuple | AbiKind::Struct => Self::Composite,
            AbiKind::String => Self::String,
            AbiKind::Variant | AbiKind::Nullable | AbiKind::Value => Self::Value,
            AbiKind::Null => Self::Value,
            AbiKind::Unit => return None,
        })
    }

    /// The local a kernel parameter of kind `k` binds as. Every kind is a
    /// two-word `(disc, payload)` pair on the wire; they differ in entry
    /// binding and body emission.
    pub(super) fn of_param(k: &kernel_abi::ParamKind) -> Self {
        use kernel_abi::ParamKind as P;
        match k {
            P::Scalar(p) => LocalKind::Scalar(*p),
            P::Array { .. } | P::Tuple { .. } | P::Struct { .. } => LocalKind::Composite,
            P::String => LocalKind::String,
            P::Variant { .. } | P::Nullable { .. } | P::Value { .. } => LocalKind::Value,
        }
    }

    /// The owned kind of a non-scalar local.
    pub(crate) fn owned(self) -> anyhow::Result<OwnedKind> {
        Ok(match self {
            LocalKind::Scalar(p) => {
                anyhow::bail!("emit_clif: a scalar {p:?} is no owned local")
            }
            LocalKind::Composite => OwnedKind::Composite,
            LocalKind::String => OwnedKind::String,
            LocalKind::Value => OwnedKind::Value,
        })
    }
}

/// One in-scope kernel local: a two-register Value tagged by `kind`.
/// The payload Variable's CLIF type follows `kind`.
#[derive(Clone)]
pub(super) struct Local {
    pub(super) name: ArcStr,
    pub(super) words: ValueVar,
    pub(super) kind: LocalKind,
    /// `Some` for params, lets and every bind a pattern, element or leaf
    /// names; a `Ref` resolves BindId-first, which is exact under
    /// shadowing. `None` for a local no BindId names (an adopted select
    /// scrutinee, a find loop's result): a read finds it by `name`.
    pub(super) bind_id: Option<BindId>,
}

pub(crate) struct JitEnv {
    /// In binding order; lookups walk back to front so an inner binding
    /// shadows an outer one.
    pub(super) locals: Vec<Local>,
    /// Current scaffold-loop depth. State claims are refused inside
    /// loops: one static word cannot hold per-slot memory.
    pub(super) loop_depth: u32,
    /// In a loop body, the innermost slot's views.
    pub(super) slot: Option<SlotView>,
    /// A tuple bound as one local per field: its BindId, its fields'
    /// BindIds, and the locals' length when it was bound.
    pub(super) unpacked: SmallVec<[(BindId, SmallVec<[BindId; 4]>, usize); 1]>,
}

/// How a loop slot's body reads what stands. A slot runs under the
/// enclosing view.
#[derive(Clone, Copy)]
pub(super) struct SlotView {
    /// ANDed into the disc of a read of a quiet value bound before the
    /// loop: in a genuine birth (an init view, no wake) it reads as the
    /// birth's fire ([`caught_up_bits`]), elsewhere as it stands.
    pub(super) standing: ClifValue,
    /// The locals below this index were bound before the loop.
    pub(super) mark: usize,
}

impl JitEnv {
    pub(super) fn new() -> Self {
        Self {
            locals: Vec::with_capacity(8),
            loop_depth: 0,
            slot: None,
            unpacked: SmallVec::new(),
        }
    }

    pub(super) fn bind(
        &mut self,
        name: ArcStr,
        vv: ValueVar,
        kind: LocalKind,
        bind_id: Option<BindId>,
    ) {
        self.locals.push(Local { name, words: vv, kind, bind_id });
    }

    /// The kind and words of every local bound above `mark`, for dropping.
    pub(super) fn locals_above(
        &self,
        mark: usize,
    ) -> impl Iterator<Item = (LocalKind, ValueVar)> + '_ {
        self.locals[mark..].iter().map(|l| (l.kind, l.words))
    }

    /// The index of a read's local: BindId first, then by `name` but only
    /// to id-less synthetic locals (a same-named local with a different id
    /// is a distinct binding and must miss here, so the region de-fuses,
    /// rather than be read); by BindId alone for a synthetic `Ref` that
    /// names nothing.
    pub(super) fn position(&self, id: BindId, name: Option<&str>) -> Option<usize> {
        let by_id = self.locals.iter().rposition(|l| l.bind_id == Some(id));
        by_id.or_else(|| {
            let name = name?;
            self.locals
                .iter()
                .rposition(|l| l.bind_id.is_none() && l.name.as_str() == name)
        })
    }

    /// By BindId alone.
    pub(super) fn lookup_id(&self, id: BindId) -> Option<&Local> {
        self.locals.iter().rev().find(|l| l.bind_id == Some(id))
    }

    /// Pair with [`Self::truncate`] to pop the bindings introduced since
    /// the mark. Compile-time only: runtime drops are `emit_scope_drops`'
    /// and the return path's job.
    pub(super) fn mark(&self) -> usize {
        self.locals.len()
    }

    pub(super) fn truncate(&mut self, mark: usize) {
        self.locals.truncate(mark);
        self.unpacked.retain(|(_, _, at)| *at <= mark);
    }

    /// Bind the tuple `id` as its fields, already bound as `fields`.
    pub(super) fn unpack(&mut self, id: BindId, fields: SmallVec<[BindId; 4]>) {
        self.unpacked.push((id, fields, self.locals.len()));
    }

    /// The local standing for field `idx` of the tuple `id`, when the
    /// tuple is bound as its fields.
    pub(super) fn unpacked_field(&self, id: BindId, idx: usize) -> Option<BindId> {
        let (_, fields, _) = self.unpacked.iter().rev().find(|(t, _, _)| *t == id)?;
        fields.get(idx).copied()
    }
}

/// The CLIF payload type for a local of `kind`.
pub(super) fn local_payload_ty(kind: LocalKind) -> ClifType {
    match kind {
        LocalKind::Scalar(p) => prim_to_clif(p),
        _ => types::I64,
    }
}

/// Declare disc and payload Variables holding `disc`/`payload` and bind
/// them as a [`Local`] of `kind`.
pub(super) fn bind_local(
    cx: &mut BodyCx,
    name: ArcStr,
    disc: ClifValue,
    payload: ClifValue,
    kind: LocalKind,
    bind_id: Option<BindId>,
) -> ValueVar {
    let vv = ValueVar::owned(cx.b, kind);
    vv.define(cx.b, disc, payload);
    if let Some(id) = bind_id
        && let Some(slot_idx) = cx.ctx.parent_let_slot(id)
    {
        let base = cx.region_inputs_ptr();
        let off = (16 * slot_idx as usize) as i32;
        let payload_w = match kind {
            LocalKind::Scalar(p) => scalar_to_payload_i64(cx.b, p, payload),
            LocalKind::Composite | LocalKind::String | LocalKind::Value => payload,
        };
        cx.b.ins().store(MemFlagsData::trusted(), disc, base, off);
        cx.b.ins().store(MemFlagsData::trusted(), payload_w, base, off + 8);
    }
    cx.env.bind(name, vv, kind, bind_id);
    vv
}

pub(crate) fn bind_scalar_var_with_disc(
    cx: &mut BodyCx,
    name: ArcStr,
    prim: PrimType,
    payload: Variable,
    disc: Variable,
    bind_id: Option<BindId>,
) {
    cx.env.bind(name, ValueVar::scalar(disc, payload), LocalKind::Scalar(prim), bind_id);
}

/// Wrap owned ValArray bits as a composite [`CompiledExpr`].
pub fn array_result(cx: &mut BodyCx, ptr: ClifValue) -> CompiledExpr {
    let disc = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
    CompiledExpr::new(disc, ptr)
}

#[cfg(test)]
#[path = "abi_test.rs"]
mod test;
