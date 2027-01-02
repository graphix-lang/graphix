//! Callable parking allowlist and bounded LRU pool (`design/callable_reuse.md`).

use super::GXRt;
use crate::{
    ApplyView, CompileCtx, LambdaId, LambdaInstanceId, Node, NodeView,
    node::{
        callsite::{ArgStage, Callee},
        op::compared_refs,
    },
};
use nohash::{IntMap, IntSet};
use poolshark::local::LPooled;
use std::collections::{BTreeMap, VecDeque};

pub(super) const MAX_PARKED_PER_LAMBDA: usize = 64;
pub(super) const MAX_PARKED_GLOBAL: usize = 1024;

/// Whether a compiled callable root `node` may be parked on drop and revived
/// in place under `View::Birth` without observable difference from a fresh
/// compile. Matches exhaustively over every [`NodeView`] variant so any new
/// node kind must explicitly opt in.
pub(crate) fn can_park_callable(node: &Node, ctx: &CompileCtx, rt: &GXRt) -> bool {
    let mut visited: LPooled<IntSet<LambdaInstanceId>> = LPooled::take();
    can_park_node(node, ctx, rt, &mut visited)
}

fn walk_children(
    node: &Node,
    ctx: &CompileCtx,
    rt: &GXRt,
    visited: &mut IntSet<LambdaInstanceId>,
) -> bool {
    let mut ok = true;
    node.for_each_child(&mut |child| {
        if ok && !can_park_node(child, ctx, rt, visited) {
            ok = false;
        }
    });
    ok
}

fn prototype_static_live(prototype: &Node, ctx: &CompileCtx) -> bool {
    matches!(
        prototype.view(),
        NodeView::CallSite(cs)
            if cs
                .static_target
                .as_ref()
                .is_some_and(|st| ctx.lambda_defs.contains_key(&st.definition))
    )
}

fn can_park_node(
    node: &Node,
    ctx: &CompileCtx,
    rt: &GXRt,
    visited: &mut IntSet<LambdaInstanceId>,
) -> bool {
    crate::stack::ensure_sufficient(|| match node.view() {
        NodeView::Constant(_)
        | NodeView::Nop(_)
        | NodeView::ExplicitParens(_)
        | NodeView::Never(_)
        | NodeView::Ref(_)
        | NodeView::StringInterpolate(_)
        | NodeView::TypeCast(_)
        | NodeView::Struct(_)
        | NodeView::StructWith(_)
        | NodeView::Tuple(_)
        | NodeView::Variant(_)
        | NodeView::Construct(_)
        | NodeView::Array(_)
        | NodeView::ListLit(_)
        | NodeView::Map(_)
        | NodeView::StructRef(_)
        | NodeView::TupleRef(_)
        | NodeView::ArrayRef(_)
        | NodeView::ArraySlice(_)
        | NodeView::MapRef(_)
        | NodeView::Not(_)
        | NodeView::Neg(_)
        | NodeView::Add(_)
        | NodeView::Sub(_)
        | NodeView::Mul(_)
        | NodeView::Div(_)
        | NodeView::Mod(_)
        | NodeView::CheckedAdd(_)
        | NodeView::CheckedSub(_)
        | NodeView::CheckedMul(_)
        | NodeView::CheckedDiv(_)
        | NodeView::CheckedMod(_)
        | NodeView::Lt(_)
        | NodeView::Gt(_)
        | NodeView::Lte(_)
        | NodeView::Gte(_)
        | NodeView::Cmp(_)
        | NodeView::And(_)
        | NodeView::Or(_)
        | NodeView::Connect(_)
        | NodeView::ConnectDeref(_)
        | NodeView::Any(_)
        | NodeView::ForkControl(_) => walk_children(node, ctx, rt, visited),

        NodeView::Eq(o) => {
            !compared_refs(&ctx.env, o.lhs.typ(), o.rhs.typ())
                && walk_children(node, ctx, rt, visited)
        }
        NodeView::Ne(o) => {
            !compared_refs(&ctx.env, o.lhs.typ(), o.rhs.typ())
                && walk_children(node, ctx, rt, visited)
        }
        NodeView::Block(b) => {
            !b.module
                && b.catches.is_empty()
                && b.children.iter().all(|c| can_park_node(c, ctx, rt, visited))
        }
        NodeView::Bind(b) => {
            !b.is_machine_state() && can_park_node(&b.node, ctx, rt, visited)
        }
        NodeView::Sample(s) => {
            s.is_pass_through() && walk_children(node, ctx, rt, visited)
        }
        NodeView::Qop(q) => {
            (!q.raises() || q.handler().is_none())
                && walk_children(node, ctx, rt, visited)
        }
        NodeView::Select(s) => !s.is_seq_world() && walk_children(node, ctx, rt, visited),
        NodeView::FusedKernel(k) => {
            let facts = k.facts();
            !facts.io
                && !facts.raises
                && k.feeders().iter().all(|f| can_park_node(f, ctx, rt, visited))
        }
        NodeView::CallSite(cs) => {
            if cs.is_fresh()
                || cs.is_await()
                || cs.is_recursive_edge()
                || cs.is_runtime_recursive()
                || cs.is_retired()
                || cs.is_absent()
                || cs.is_step_due()
                || cs.has_load_watch()
            {
                return false;
            }
            for arg in cs.args.values() {
                if arg.clocked_default || arg.stage == ArgStage::Compiled {
                    return false;
                }
                if let Some(n) = &arg.node
                    && !can_park_node(n, ctx, rt, visited)
                {
                    return false;
                }
            }
            if !can_park_node(&cs.fnode, ctx, rt, visited) {
                return false;
            }
            match &cs.callee {
                Callee::Static { apply, .. } => match apply.view() {
                    ApplyView::Lambda(g) => {
                        ctx.lambda_defs.contains_key(&g.id())
                            && (!visited.insert(g.instance_id())
                                || can_park_node(g.body(), ctx, rt, visited))
                    }
                    ApplyView::BuiltIn(_) | ApplyView::Opaque => apply.can_park(),
                },
                Callee::DynamicUnbound => {
                    !cs.is_capped()
                        && cs.static_target.is_none()
                        && cs.resolved_callees_empty()
                        && cs.arg_refs.is_empty()
                        && cs.resident_is_phantom()
                        && cs.share.is_none()
                        && !cs.has_kept_view()
                        && !matches!(cs.fnode.view(), NodeView::Constant(_))
                        && cs.args.values().all(|a| {
                            matches!(a.stage, ArgStage::Given | ArgStage::Placeholder)
                                && rt.store_get(rt.var_of(a.id)).is_none()
                        })
                }
                Callee::DynamicBound { .. }
                | Callee::Prebound { .. }
                | Callee::Failed(_)
                | Callee::Imaged { .. } => false,
            }
        }
        NodeView::MapQ(m) => {
            prototype_static_live(&m.prototype, ctx)
                && can_park_node(&m.source, ctx, rt, visited)
                && can_park_node(&m.prototype, ctx, rt, visited)
        }
        NodeView::FoldQ(f) => {
            prototype_static_live(&f.prototype, ctx)
                && can_park_node(&f.source, ctx, rt, visited)
                && can_park_node(&f.init, ctx, rt, visited)
                && can_park_node(&f.prototype, ctx, rt, visited)
        }

        NodeView::Catch(_)
        | NodeView::SeqMachine(_)
        | NodeView::SeqGuard(_)
        | NodeView::SeqAbort(_)
        | NodeView::SeqCapture(_)
        | NodeView::ByRef(_)
        | NodeView::Deref(_)
        | NodeView::Lambda(_)
        | NodeView::Module(_)
        | NodeView::TypeDef(_)
        | NodeView::Impl(_) => false,
    })
}

struct ParkedEntry<C> {
    seq: u64,
    callable: C,
    node: Node,
}

/// Bounded LIFO-revive / FIFO-LRU-evict pool of parked callables.
///
/// Entries in each per-lambda `VecDeque` stay strictly sorted by ascending
/// `seq` (pushed at back, popped at back, evicted from front), so the oldest
/// global entry in `lru` is always the front of its lambda's deque.
pub(super) struct ParkedCallables<C> {
    per_lambda: IntMap<LambdaId, VecDeque<ParkedEntry<C>>>,
    lru: BTreeMap<u64, LambdaId>,
    total: usize,
    next_seq: u64,
    max_per_lambda: usize,
    max_global: usize,
}

impl<C> Default for ParkedCallables<C> {
    fn default() -> Self {
        Self::with_limits(MAX_PARKED_PER_LAMBDA, MAX_PARKED_GLOBAL)
    }
}

impl<C> ParkedCallables<C> {
    pub(super) fn with_limits(max_per_lambda: usize, max_global: usize) -> Self {
        Self {
            per_lambda: IntMap::default(),
            lru: BTreeMap::new(),
            total: 0,
            next_seq: 0,
            max_per_lambda,
            max_global,
        }
    }

    #[inline]
    pub(super) fn is_empty(&self) -> bool {
        self.total == 0
    }

    #[cfg(test)]
    pub(super) fn len(&self) -> usize {
        self.total
    }

    #[cfg(test)]
    pub(super) fn len_for(&self, id: LambdaId) -> usize {
        self.per_lambda.get(&id).map_or(0, VecDeque::len)
    }

    /// Pop the most recently parked entry for `id` (LIFO for cache warmth).
    pub(super) fn pop(&mut self, id: LambdaId) -> Option<(C, Node)> {
        let q = self.per_lambda.get_mut(&id)?;
        let entry = q.pop_back()?;
        if q.is_empty() {
            self.per_lambda.remove(&id);
        }
        let removed = self.lru.remove(&entry.seq);
        debug_assert_eq!(removed, Some(id));
        self.total -= 1;
        Some((entry.callable, entry.node))
    }

    /// Park `(callable, node)` under `id`, evicting the oldest entries when
    /// per-lambda or global caps would be exceeded.
    pub(super) fn push(
        &mut self,
        id: LambdaId,
        callable: C,
        node: Node,
        mut evicted: impl FnMut(C, Node),
    ) {
        if self.max_per_lambda == 0 || self.max_global == 0 {
            evicted(callable, node);
            return;
        }
        if let Some(q) = self.per_lambda.get_mut(&id) {
            while q.len() >= self.max_per_lambda {
                let old = q.pop_front().expect("non-empty queue");
                let removed = self.lru.remove(&old.seq);
                debug_assert_eq!(removed, Some(id));
                self.total -= 1;
                evicted(old.callable, old.node);
            }
            if q.is_empty() {
                self.per_lambda.remove(&id);
            }
        }
        while self.total >= self.max_global {
            let Some((seq, lid)) = self.lru.pop_first() else {
                break;
            };
            let q =
                self.per_lambda.get_mut(&lid).expect("lru points to live lambda queue");
            let old = q.pop_front().expect("lru points to non-empty queue");
            debug_assert_eq!(old.seq, seq);
            if q.is_empty() {
                self.per_lambda.remove(&lid);
            }
            self.total -= 1;
            evicted(old.callable, old.node);
        }
        let seq = self.next_seq;
        self.next_seq += 1;
        self.per_lambda.entry(id).or_default().push_back(ParkedEntry {
            seq,
            callable,
            node,
        });
        self.lru.insert(seq, id);
        self.total += 1;
    }

    /// Evict every parked entry for `id`.
    pub(super) fn evict_lambda(
        &mut self,
        id: LambdaId,
        mut evicted: impl FnMut(C, Node),
    ) {
        let Some(mut q) = self.per_lambda.remove(&id) else {
            return;
        };
        for entry in q.drain(..) {
            let removed = self.lru.remove(&entry.seq);
            debug_assert_eq!(removed, Some(id));
            self.total -= 1;
            evicted(entry.callable, entry.node);
        }
    }

    /// Retain entries for which `keep(lambda_id, &node)` is true, evicting the
    /// rest while preserving ascending `seq` order.
    pub(super) fn retain(
        &mut self,
        mut keep: impl FnMut(LambdaId, &Node) -> bool,
        mut evicted: impl FnMut(C, Node),
    ) {
        let mut empty: LPooled<Vec<LambdaId>> = LPooled::take();
        for (&lid, q) in self.per_lambda.iter_mut() {
            let n = q.len();
            for _ in 0..n {
                let entry = q.pop_front().expect("len checked");
                if keep(lid, &entry.node) {
                    q.push_back(entry);
                } else {
                    let removed = self.lru.remove(&entry.seq);
                    debug_assert_eq!(removed, Some(lid));
                    self.total -= 1;
                    evicted(entry.callable, entry.node);
                }
            }
            if q.is_empty() {
                empty.push(lid);
            }
        }
        for lid in empty.drain(..) {
            self.per_lambda.remove(&lid);
        }
    }

    /// Evict every parked entry.
    pub(super) fn clear(&mut self, mut evicted: impl FnMut(C, Node)) {
        self.lru.clear();
        self.total = 0;
        for (_, mut q) in self.per_lambda.drain() {
            for entry in q.drain(..) {
                evicted(entry.callable, entry.node);
            }
        }
    }
}

#[cfg(test)]
#[path = "park_test.rs"]
mod test;
