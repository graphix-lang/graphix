//! The region kernels a collection's slots share with its prototype.
//! A slot binds its callback at run time, after fusion; the prototype
//! is an instance of the same definition at the same type, fused at
//! compile time. The slot's instance mirrors the prototype's fusion walk
//! and takes each kernel the walk's attempt at the same ordinal built,
//! with fresh state, where the region bakes nothing that differs.

use crate::{
    ApplyView, CompileCtx, ErrorHandler, ExecCtx, Node, NodeView,
    analysis::RegionFacts,
    expr::ExprId,
    fusion::{
        FusedKernel, FusionAttempt, RegionInputs, collect_region_inputs,
        emit::WrappedKernel, for_each_reachable_node, kernel_abi::KernelSig, lowering,
    },
    image::{self, ImageBuf},
    typ::{DefFnType, FnType, Type},
};
use anyhow::Result;
use bytes::BufMut;
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use poolshark::local::LPooled;
use std::sync::OnceLock;
use triomphe::Arc;

#[derive(Debug, Clone, PartialEq, Eq)]
struct CalleePrint {
    body: ExprId,
    enclosing: Box<[DefFnType]>,
    typ: DefFnType,
}

/// What a region's code bakes beyond its inputs: the callee bodies it
/// calls statically (with each callee's enclosing instance signatures
/// and resolved type), per `?` that raises to a handler the handler,
/// the raise's top and its expression, and the canonical input slot of
/// each external `Ref` occurrence, all in walk order.
struct RegionPrint {
    callees: Vec<CalleePrint>,
    raises: Vec<(ErrorHandler, ExprId, ExprId)>,
    ref_slots: Box<[u32]>,
    all_mapped: bool,
}

impl RegionPrint {
    fn of(
        node: &Node,
        ctx: &CompileCtx,
        ref_slots: Box<[u32]>,
        all_mapped: bool,
    ) -> Self {
        let mut print =
            Self { callees: Vec::new(), raises: Vec::new(), ref_slots, all_mapped };
        for_each_reachable_node(node, &mut |n| match n.view() {
            NodeView::CallSite(cs) => {
                if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
                    print.callees.push(CalleePrint {
                        body: g.body().spec().id,
                        enclosing: lowering::callee_enclosing(g.id(), ctx),
                        typ: DefFnType::resolve(
                            cs.resolved_ftype().unwrap_or_else(|| g.typ()),
                            &ctx.env,
                        ),
                    })
                }
            }
            NodeView::Qop(q) => {
                if let Some((h, top_id)) = q.raise_site() {
                    print.raises.push((h.clone(), top_id, q.spec.id))
                }
            }
            _ => (),
        });
        print
    }

    /// Where a slot's region, printed `slot`, delivers the raises this
    /// print's code queues: the handlers that differ, or `None` when the
    /// code is not the slot's (another callee, another raise, another
    /// capture wiring, or one prototype handler standing for two of the
    /// slot's).
    fn redirects(&self, slot: &Self) -> Option<Redirects> {
        if !self.all_mapped
            || !slot.all_mapped
            || self.ref_slots != slot.ref_slots
            || self.callees != slot.callees
            || self.raises.len() != slot.raises.len()
        {
            return None;
        }
        let mut all: Vec<Redirect> = Vec::new();
        for ((h0, t0, s0), (h1, t1, s1)) in self.raises.iter().zip(slot.raises.iter()) {
            if s0 != s1 {
                return None;
            }
            match all.iter().find(|((h, t), _)| h.same(h0) && t == t0) {
                Some((_, (h, t))) if h.same(h1) && t == t1 => (),
                Some(_) => return None,
                None => all.push(((h0.clone(), *t0), (h1.clone(), *t1))),
            }
        }
        all.retain(|((h0, t0), (h1, t1))| !(h0.same(h1) && t0 == t1));
        Some(all.into_boxed_slice())
    }
}

/// A prototype handler and the top its raise delivers under, and the
/// slot's in its place.
pub(crate) type Redirect = ((ErrorHandler, ExprId), (ErrorHandler, ExprId));
pub(crate) type Redirects = Box<[Redirect]>;

pub(crate) struct SharedRegion {
    root: ExprId,
    kernel: Arc<KernelSig>,
    jit: WrappedKernel,
    facts: RegionFacts,
    print: RegionPrint,
}

impl SharedRegion {
    fn with(
        root: ExprId,
        kernel: Arc<KernelSig>,
        jit: WrappedKernel,
        facts: RegionFacts,
        print: RegionPrint,
    ) -> Self {
        SharedRegion { root, kernel, jit, facts, print }
    }
}

pub(crate) enum SharedAttempt {
    Fused(SharedRegion),
    Refused {
        root: ExprId,
        blocker: Option<ExprId>,
    },
    /// Marks a nested `fuse_prototype` span occupying `(this_idx + 1)..end`
    /// for the collection call site `root`.
    Prototype {
        root: Option<ExprId>,
        end: usize,
    },
}

impl SharedAttempt {
    fn fused(&self) -> bool {
        matches!(self, Self::Fused(_))
    }

    fn root(&self) -> Option<ExprId> {
        match self {
            Self::Fused(r) => Some(r.root),
            Self::Refused { root, .. } => Some(*root),
            Self::Prototype { .. } => None,
        }
    }

    fn refused(root: ExprId, blocker: Option<ExprId>) -> Self {
        SharedAttempt::Refused { root, blocker }
    }
}

/// The attempt table of a prototype walk, filled when the outermost
/// prototype finishes so nested collections share its slices directly.
type Table = Arc<OnceLock<Vec<SharedAttempt>>>;

/// What the fusion walk does with a region attempt beside building it.
pub(crate) enum Share {
    /// A prototype walk: record every attempt into `attempts`, then publish
    /// them into `cell` when the outermost prototype ends.
    Collect { attempts: Vec<SharedAttempt>, cell: Table, current_node: Option<ExprId> },
    /// A slot walk: answer attempt `next` from the table, never build.
    Reuse { table: Table, next: usize, current_node: Option<ExprId> },
}

pub(crate) fn enter_node(ctx: &mut CompileCtx, id: ExprId) -> Option<ExprId> {
    match &mut ctx.fusion.share {
        Some(Share::Collect { current_node, .. } | Share::Reuse { current_node, .. }) => {
            current_node.replace(id)
        }
        None => None,
    }
}

pub(crate) fn leave_node(ctx: &mut CompileCtx, prev: Option<ExprId>) {
    if let Some(Share::Collect { current_node, .. } | Share::Reuse { current_node, .. }) =
        &mut ctx.fusion.share
    {
        *current_node = prev;
    }
}

// XCR gemini for gemini: [bug/high] `Share::Reuse` tracks skipped deferred nested
// collections with a single `skipped` boolean and forward-scans by root `ExprId` in
// `resolve_index`, causing two ordinal desynchronizations: if outer code after a
// skipped collection shares a root `ExprId` with the skipped collection's callback
// (such as a polymorphic helper called both inside and around the deferred map),
// `resolve_index` matches inside the skipped collection's entries at the wrong
// monomorphization; and when a skipped deferred collection sits in argument position of
// an enclosing collection, `share::fuse_prototype` captures the stale pre-skip `next`
// as `base`, returning a `SlotShare` pointing into the skipped slice so later slots
// miss every entry. In addition, `share::reuse` advances `*next` and clears `*skipped`
// unconditionally even when `entries[at].root != node.spec().id`, corrupting subsequent
// siblings. Record explicit prototype span lengths in the share table so `note_skipped`
// jumps `next` directly past the skipped collection's slice without rescanning, and
// advance `*next` in `share::reuse` only when the entry root matches. probe:
// design/review-2026-12-12/repro/f-kernel-share-skipped-collection.gx (f-kernel-03)
// 2026-12-13 gemini: SlotShare records explicit SharedAttempt::Prototype { root, end }
// spans for collection prototypes and collection-bodied lambda callees
// (in_collection_callee), note_skipped jumps directly to end, and reuse advances only
// on matching root; pins
// fusion::share::tests::{slot_share_prototype_span_roundtrip_and_validation,note_skipped_jumps_only_matching_prototype_span}
// and lang::cr_w2d::f_kernel_03_share_skipped_collection_and_warm_image
pub(crate) fn note_skipped(ctx: &mut CompileCtx) {
    if let Some(Share::Reuse { table, next, current_node }) = &mut ctx.fusion.share {
        let entries =
            table.get().expect("prototype walk fills its share table before reuse");
        if let Some(SharedAttempt::Prototype { root, end }) = entries.get(*next)
            && *root == *current_node
        {
            *next = *end;
        }
    }
}

pub(crate) fn next_is_fused(ctx: &CompileCtx, root: ExprId) -> bool {
    let Some(Share::Reuse { table, next, .. }) = &ctx.fusion.share else {
        return false;
    };
    let entries = table.get().expect("prototype walk fills its share table before reuse");
    matches!(entries.get(*next), Some(SharedAttempt::Fused(e)) if e.root == root)
}

pub(crate) fn has_fused_for_root(ctx: &CompileCtx, root: ExprId) -> bool {
    let Some(Share::Reuse { table, next, .. }) = &ctx.fusion.share else {
        return false;
    };
    let entries = table.get().expect("prototype walk fills its share table before reuse");
    entries.get(*next..).is_some_and(|s| {
        s.iter().take_while(|e| e.root() == Some(root)).any(SharedAttempt::fused)
    })
}

/// A collection's part of a table: its prototype's attempts start at
/// `base`.
#[derive(Clone)]
pub(crate) struct SlotShare {
    table: Table,
    base: usize,
}

impl std::fmt::Debug for SlotShare {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SlotShare")
            .field("base", &self.base)
            .field("attempts", &self.table.get().map(Vec::len))
            .finish()
    }
}

/// Record a prototype walk's outcome at `node`.
pub(crate) fn record(
    ctx: &mut CompileCtx,
    node: &Node,
    attempt: &mut FusionAttempt,
    print_refs: Option<(Box<[u32]>, bool)>,
) {
    if !ctx.fusion.collecting() {
        return;
    }
    let entry = match attempt {
        FusionAttempt::Fused(n) => {
            let k =
                n.downcast_mut::<FusedKernel>().expect("a fused attempt builds a kernel");
            let (ref_slots, all_mapped) =
                print_refs.expect("collecting walk supplies ref slots");
            SharedAttempt::Fused(SharedRegion::with(
                node.spec().id,
                k.kernel().clone(),
                k.jit().clone(),
                k.facts(),
                RegionPrint::of(node, ctx, ref_slots, all_mapped),
            ))
        }
        FusionAttempt::Refused(blocker) => {
            SharedAttempt::refused(node.spec().id, *blocker)
        }
    };
    if let Some(Share::Collect { attempts, .. }) = &mut ctx.fusion.share {
        attempts.push(entry)
    }
}

/// A slot walk's attempt at `node`: the prototype's kernel for it over
/// the slot's own inputs, when the region is the one the prototype
/// fused: the same root, inputs of the same names and kinds in the same
/// structural order, the same return and the same print.
pub(crate) fn reuse(
    ctx: &mut CompileCtx,
    node: &Node,
    return_type: &Type,
) -> Result<FusionAttempt> {
    let Some(Share::Reuse { table, next, .. }) = &mut ctx.fusion.share else {
        return Ok(FusionAttempt::Refused(None));
    };
    let table = table.clone();
    let at = *next;
    let entries = table.get().expect("prototype walk fills its share table before reuse");
    let entry = match entries.get(at) {
        Some(SharedAttempt::Fused(entry)) if entry.root == node.spec().id => {
            *next = at + 1;
            entry
        }
        Some(SharedAttempt::Refused { root, blocker }) if *root == node.spec().id => {
            *next = at + 1;
            return Ok(FusionAttempt::Refused(*blocker));
        }
        other => {
            log::debug!(
                "fusion::share: attempt {at} is {:?}, not {:?}",
                other.and_then(SharedAttempt::root),
                node.spec().id
            );
            return Ok(FusionAttempt::Refused(None));
        }
    };
    if entry.kernel.return_type != *return_type {
        log::debug!("fusion::share: slot region {:?} returns another type", entry.root);
        return Ok(FusionAttempt::Refused(None));
    }
    let RegionInputs { inputs, mut ref_slots, all_mapped } =
        collect_region_inputs(node, ctx);
    let params = &entry.kernel.params;
    let refused = |why: &str| {
        log::debug!(
            "fusion::share: slot region {:?} keeps its node-walk: {why}",
            entry.root
        );
        Ok(FusionAttempt::Refused(None))
    };
    if !all_mapped
        || !entry.print.all_mapped
        || inputs.len() != params.len()
        || !inputs
            .iter()
            .zip(params.iter())
            .all(|(i, p)| i.name == p.name && i.kind == p.kind)
    {
        return refused("its inputs differ");
    }
    let slot_print =
        RegionPrint::of(node, ctx, ref_slots.drain(..).collect(), all_mapped);
    let Some(redirects) = entry.print.redirects(&slot_print) else {
        return refused("its callees, captures or raises differ");
    };
    let mut decorated: LPooled<Vec<&Node>> = LPooled::take();
    if !ctx.attr_census.lock().is_empty() {
        for_each_reachable_node(node, &mut |n| {
            if n.spec().dec.as_ref().is_some_and(|dec| !dec.attrs.is_empty()) {
                decorated.push(n);
            }
        });
        for n in decorated.iter() {
            super::check_attribute_targets(n, ctx)?;
        }
    }
    let mut fused = super::kernel_node(
        ctx,
        node,
        entry.facts,
        &inputs,
        entry.kernel.clone(),
        entry.jit.clone(),
    );
    if !redirects.is_empty() {
        let k = fused.downcast_mut::<FusedKernel>().expect("a kernel");
        k.redirect(redirects);
    }
    if !decorated.is_empty() {
        ctx.attr_absorbed.lock().extend(decorated.iter().map(|n| n.spec().id));
    }
    ctx.fusion.stats.reused += 1;
    Ok(FusionAttempt::Fused(fused))
}

/// Run `f` inside a nested `Prototype { root, end }` span of an active
/// `Collect` or `Reuse` share walk, returning the child `SlotShare` (if any).
fn in_nested_span(
    ctx: &mut CompileCtx,
    share: Share,
    f: impl FnOnce(&mut CompileCtx) -> Result<()>,
) -> Result<Option<SlotShare>> {
    match share {
        Share::Collect { mut attempts, cell, current_node } => {
            let marker = attempts.len();
            attempts
                .push(SharedAttempt::Prototype { root: current_node, end: marker + 1 });
            let base = marker + 1;
            let shared_cell = cell.clone();
            ctx.fusion.share =
                Some(Share::Collect { attempts, cell, current_node: None });
            let r = f(ctx);
            let any = match &mut ctx.fusion.share {
                Some(Share::Collect { attempts, current_node: cur, .. }) => {
                    *cur = current_node;
                    let end = attempts.len();
                    attempts[marker] =
                        SharedAttempt::Prototype { root: current_node, end };
                    attempts[base.min(end)..end].iter().any(SharedAttempt::fused)
                }
                _ => false,
            };
            r?;
            Ok(any.then(|| SlotShare::with(shared_cell, base)))
        }
        Share::Reuse { table, next, current_node } => {
            let entries =
                table.get().expect("prototype walk fills its share table before reuse");
            if let Some(SharedAttempt::Prototype { root, end }) = entries.get(next)
                && *root == current_node
            {
                let base = next + 1;
                let end = (*end).min(entries.len());
                ctx.fusion.share = Some(Share::Reuse {
                    table: table.clone(),
                    next: base,
                    current_node: None,
                });
                let r = f(ctx);
                if let Some(Share::Reuse { next: cur, current_node: cur_node, .. }) =
                    &mut ctx.fusion.share
                {
                    *cur = end;
                    *cur_node = current_node;
                }
                r?;
                let any = entries[base.min(end)..end].iter().any(SharedAttempt::fused);
                Ok(any.then(|| SlotShare::with(table, base)))
            } else {
                // Keep Reuse active past the table end so a mismatched nested
                // span node-walks cleanly instead of compiling unlinked kernels
                // outside `in_runtime_emission`.
                ctx.fusion.share = Some(Share::Reuse {
                    table: table.clone(),
                    next: entries.len(),
                    current_node: None,
                });
                let r = f(ctx);
                ctx.fusion.share = Some(Share::Reuse { table, next, current_node });
                r?;
                Ok(None)
            }
        }
    }
}

/// Bracket a collection-bodied lambda callee's fusion walk inside an active
/// `Collect`/`Reuse` walk so `note_skipped` on an unresolved deferred
/// collection call site jumps past the entire callee span in one step.
pub(crate) fn in_collection_callee(
    ctx: &mut CompileCtx,
    f: impl FnOnce(&mut CompileCtx) -> Result<()>,
) -> Result<()> {
    match ctx.fusion.share.take() {
        None => f(ctx),
        Some(share) => {
            let _ = in_nested_span(ctx, share, f)?;
            Ok(())
        }
    }
}

/// Fuse a collection's prototype through `f`: the table its slots
/// share, or `None` when no slot would find a kernel in it.
pub(crate) fn fuse_prototype(
    ctx: &mut CompileCtx,
    f: impl FnOnce(&mut CompileCtx) -> Result<()>,
) -> Result<Option<SlotShare>> {
    match ctx.fusion.share.take() {
        None => {
            let cell: Table = Arc::new(OnceLock::new());
            ctx.fusion.share =
                Some(Share::Collect { attempts: Vec::new(), cell, current_node: None });
            let r = f(ctx);
            let Some(Share::Collect { attempts, cell, .. }) = ctx.fusion.share.take()
            else {
                unreachable!("the walk restores its share")
            };
            r?;
            let any = attempts.iter().any(SharedAttempt::fused);
            let _ = cell.set(attempts);
            Ok(any.then(|| SlotShare::with(cell, 0)))
        }
        Some(share) => in_nested_span(ctx, share, f),
    }
}

/// Fuse a slot's freshly bound instance through `f` from its
/// collection's table. A region the table does not answer node-walks.
pub(crate) fn fuse_slot(
    ctx: &mut CompileCtx,
    share: &SlotShare,
    top_id: ExprId,
    f: impl FnOnce(&mut CompileCtx) -> Result<()>,
) -> Result<()> {
    let reuse =
        Share::Reuse { table: share.table.clone(), next: share.base, current_node: None };
    let saved = ctx.fusion.share.replace(reuse);
    let saved_top = ctx.fusion.top_id.replace(top_id);
    let result = f(ctx);
    ctx.fusion.share = saved;
    ctx.fusion.top_id = saved_top;
    result
}

impl SlotShare {
    fn with(table: Table, base: usize) -> Self {
        SlotShare { table, base }
    }

    pub(crate) fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        let entries =
            self.table.get().expect("prototype walk fills its share table before encode");
        encode_varint(self.base as u64, buf);
        encode_varint(entries.len() as u64, buf);
        for e in entries.iter() {
            let e = match e {
                SharedAttempt::Fused(e) => e,
                SharedAttempt::Refused { root, blocker } => {
                    buf.put_u8(0);
                    root.encode(buf)?;
                    blocker.encode(buf)?;
                    continue;
                }
                SharedAttempt::Prototype { root, end } => {
                    buf.put_u8(2);
                    root.encode(buf)?;
                    encode_varint(*end as u64, buf);
                    continue;
                }
            };
            buf.put_u8(1);
            e.root.encode(buf)?;
            e.facts.encode(buf)?;
            e.jit.image_encode(buf)?;
            encode_varint(e.print.callees.len() as u64, buf);
            for c in e.print.callees.iter() {
                c.body.encode(buf)?;
                encode_varint(c.enclosing.len() as u64, buf);
                for ft in c.enclosing.iter() {
                    ft.encode(buf)?;
                }
                c.typ.encode(buf)?;
            }
            encode_varint(e.print.raises.len() as u64, buf);
            for (h, t, s) in e.print.raises.iter() {
                image::handler_encode(h, buf)?;
                t.encode(buf)?;
                s.encode(buf)?;
            }
            e.print.all_mapped.encode(buf)?;
            encode_varint(e.print.ref_slots.len() as u64, buf);
            for &slot in e.print.ref_slots.iter() {
                encode_varint(slot as u64, buf);
            }
        }
        Ok(())
    }

    /// Each kernel installs into the context's module from its record.
    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let base = decode_varint(buf)? as usize;
        let n = decode_varint(buf)? as usize;
        let mut table = Vec::with_capacity(image::prealloc(n));
        for _ in 0..n {
            match u8::decode(buf)? {
                0 => {
                    table.push(SharedAttempt::refused(
                        ExprId::decode(buf)?,
                        Option::<ExprId>::decode(buf)?,
                    ));
                    continue;
                }
                1 => (),
                2 => {
                    let root = Option::<ExprId>::decode(buf)?;
                    let end = decode_varint(buf)? as usize;
                    table.push(SharedAttempt::Prototype { root, end });
                    continue;
                }
                _ => return Err(PackError::InvalidFormat),
            }
            let root = ExprId::decode(buf)?;
            let facts = RegionFacts::decode(buf)?;
            let (jit, kernel) = WrappedKernel::image_decode(&ctx.fusion, buf)?;
            let ncallees = decode_varint(buf)? as usize;
            let mut callees = Vec::with_capacity(image::prealloc(ncallees));
            for _ in 0..ncallees {
                let body = ExprId::decode(buf)?;
                let nenclosing = decode_varint(buf)? as usize;
                let mut enclosing = Vec::with_capacity(image::prealloc(nenclosing));
                for _ in 0..nenclosing {
                    enclosing.push(DefFnType::from_filled(FnType::decode(buf)?));
                }
                let typ = DefFnType::from_filled(FnType::decode(buf)?);
                callees.push(CalleePrint {
                    body,
                    enclosing: enclosing.into_boxed_slice(),
                    typ,
                });
            }
            let nraises = decode_varint(buf)? as usize;
            let mut raises = Vec::with_capacity(image::prealloc(nraises));
            for _ in 0..nraises {
                let h = image::handler_decode(buf)?;
                raises.push((h, ExprId::decode(buf)?, ExprId::decode(buf)?));
            }
            let all_mapped = bool::decode(buf)?;
            let nslots = decode_varint(buf)? as usize;
            let mut ref_slots = Vec::with_capacity(image::prealloc(nslots));
            for _ in 0..nslots {
                let s = decode_varint(buf)?;
                ref_slots.push(u32::try_from(s).map_err(|_| PackError::InvalidFormat)?);
            }
            let print = RegionPrint {
                callees,
                raises,
                ref_slots: ref_slots.into_boxed_slice(),
                all_mapped,
            };
            table.push(SharedAttempt::Fused(SharedRegion::with(
                root, kernel, jit, facts, print,
            )));
        }
        if base > table.len() {
            return Err(PackError::InvalidFormat);
        }
        for (idx, entry) in table.iter().enumerate() {
            if let SharedAttempt::Prototype { end, .. } = entry
                && (*end <= idx || *end > table.len())
            {
                return Err(PackError::InvalidFormat);
            }
        }
        Ok(Self::with(Arc::new(OnceLock::from(table)), base))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn slot_share_prototype_span_roundtrip_and_validation() {
        let mut state = crate::rt::GXRt::new_state().unwrap();
        let outer = ExprId::new();
        let inner = ExprId::new();
        let sibling = ExprId::new();
        let valid = SlotShare::with(
            Arc::new(OnceLock::from(vec![
                SharedAttempt::refused(outer, None),
                SharedAttempt::Prototype { root: Some(inner), end: 3 },
                SharedAttempt::refused(sibling, None),
                SharedAttempt::Prototype { root: Some(outer), end: 4 },
            ])),
            0,
        );
        let mut buf = ImageBuf::default();
        valid.image_encode(&mut buf).unwrap();
        let bytes = buf.freeze();
        let mut slice: &[u8] = &bytes;
        let decoded = SlotShare::image_decode(&mut state.view(), &mut slice).unwrap();
        assert!(slice.is_empty());
        let entries = decoded.table.get().unwrap();
        assert_eq!(entries.len(), 4);
        assert!(matches!(
            entries[1],
            SharedAttempt::Prototype { root: Some(r), end: 3 } if r == inner
        ));
        assert!(matches!(
            entries[3],
            SharedAttempt::Prototype { root: Some(r), end: 4 } if r == outer
        ));

        // Corrupt prototype spans (end <= idx, end > len) and base > len must fail decode.
        for bad in [
            SlotShare::with(
                Arc::new(OnceLock::from(vec![SharedAttempt::Prototype {
                    root: Some(inner),
                    end: 0,
                }])),
                0,
            ),
            SlotShare::with(
                Arc::new(OnceLock::from(vec![SharedAttempt::Prototype {
                    root: Some(inner),
                    end: 5,
                }])),
                0,
            ),
            SlotShare::with(Arc::new(OnceLock::from(vec![])), 1),
        ] {
            let mut buf = ImageBuf::default();
            bad.image_encode(&mut buf).unwrap();
            let bytes = buf.freeze();
            let mut slice: &[u8] = &bytes;
            assert!(matches!(
                SlotShare::image_decode(&mut state.view(), &mut slice),
                Err(PackError::InvalidFormat)
            ));
        }
    }

    #[test]
    fn note_skipped_jumps_only_matching_prototype_span() {
        let mut state = crate::rt::GXRt::new_state().unwrap();
        let inner = ExprId::new();
        let outer = ExprId::new();
        let shared = ExprId::new();
        let table: Table = Arc::new(OnceLock::from(vec![
            SharedAttempt::Prototype { root: Some(inner), end: 2 },
            SharedAttempt::refused(shared, None),
            SharedAttempt::Prototype { root: Some(outer), end: 4 },
            SharedAttempt::refused(shared, None),
        ]));
        state.cx.fusion.share = Some(Share::Reuse {
            table: table.clone(),
            next: 0,
            current_node: Some(outer),
        });
        // Mismatched node id must not skip `inner`'s prototype span.
        note_skipped(&mut state.cx);
        assert!(matches!(state.cx.fusion.share, Some(Share::Reuse { next: 0, .. })));

        // Matching node id jumps directly past `inner`'s span (0 -> 2).
        let prev = enter_node(&mut state.cx, inner);
        note_skipped(&mut state.cx);
        leave_node(&mut state.cx, prev);
        assert!(matches!(state.cx.fusion.share, Some(Share::Reuse { next: 2, .. })));
    }
}
