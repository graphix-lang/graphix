//! Why an expression has no value, as far as its nodes can tell
//! (`design/debugger.md`, §6): a tree over the parts the nothing can come
//! through. A node that has a value says nothing; one a part of which has
//! none passes that part's account up; a select, a seq, a call, a sample
//! and a `$` add what they know of themselves. The leaves are the
//! bindings read, which a debugger looks up and follows in turn.

use crate::{BindId, Node, NodeView, TagValue, stack, typ::Type};
use graphix_types::expr::Expr;
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use triomphe::Arc;

/// The calls one account follows into before it stops.
// CR claude for claude: [bug/medium] This bounds the calls an account follows, but a
// select, seq, sample or `$` between them nests the answer too and is not counted. Each
// part is two JSON levels in proto::Reason, and the client's serde_json refuses a line
// nested past 128, so `why` on a binding computed by `let rec f = |n| select uniq(n) {
// 0 => never(), n => 1 + f(n - 1) }` works at f(29), and at f(30) the client ends with
// "recursion limit exceeded at line 1 column 4451", leaving the commands after it
// unanswered. The reads of a proto::Why nest in the same line (WHY_DEPTH in
// rt/gx/debug.rs), so 20 bindings that each read the one before, the first of them
// f(20), fail as well. Bound the nesting of the whole answer, reads and accounts
// together, rather than the calls of one account, and pin a `why` over a recursion a
// few hundred calls deep and one over a chain of bindings that ends in one. probe:
// design/review-2026-12-26/repro/x-stack-why-recursion.sh Also reported as (c-debug-04)
// with c-debug-why-json-depth.sh. (x-stack-05)
const CALLS: usize = 32;

#[derive(Debug, Clone)]
pub enum Because {
    /// It reads this binding.
    Reads(BindId),
    /// What the node of `spec` says of itself, over the parts it waits
    /// on in turn.
    Of { spec: Arc<Expr>, note: Note, parts: Vec<Because> },
}

#[derive(Debug, Clone)]
pub enum Note {
    /// A select: the last value its argument had with its type, a
    /// snapshot ([`crate::seek::BindSource::fused`]), and the arm it
    /// holds.
    Select {
        arg: Option<(Value, Type)>,
        arm: Option<usize>,
        arms: usize,
    },
    /// A seq: the step it is at, or none where it is not running.
    Seq {
        step: Option<usize>,
        steps: usize,
    },
    /// A sample: `held` where what it samples has had a value, so it is
    /// the trigger it waits on.
    Sample {
        held: bool,
    },
    /// A `$` (or a `?` where `raised`) whose operand is this error, or
    /// this null.
    Dropped {
        value: Value,
        raised: bool,
    },
    Call {
        called: Reached,
        fresh: bool,
        awaits: bool,
    },
    /// Computed in fused code, which reads `parts`.
    Fused,
    /// `never()`.
    Never,
}

/// What a call has reached.
#[derive(Debug, Clone)]
pub enum Reached {
    /// Nothing yet: the call has not been made.
    Nothing,
    /// A function, whose body `parts` follows into.
    Function,
    BuiltIn,
}

/// Whether a node's last production is a value.
pub(crate) fn valued(tv: &TagValue) -> bool {
    !tv.tag().is_bottom() && !tv.is_sentinel()
}

/// One account in the making.
pub struct Explain<'a> {
    /// The lets a lowering wrote inside the expression, by what they
    /// bind: a read of one is accounted for by its value.
    lowered: IntMap<BindId, &'a Node>,
    /// The lowered lets accounted for: each says its piece once.
    told: IntSet<BindId>,
    /// The parameters of the calls the walk is inside: each call accounts
    /// for its arguments.
    params: IntSet<BindId>,
    calls: usize,
}

impl<'a> Explain<'a> {
    /// Why `node` has no value.
    pub fn of(node: &'a Node) -> Vec<Because> {
        let mut cx = Self {
            lowered: IntMap::default(),
            told: IntSet::default(),
            params: IntSet::default(),
            calls: 0,
        };
        let mut out = Vec::new();
        cx.explain(node, &mut out);
        out
    }

    /// Note the lets a lowering wrote among `nodes`.
    pub(crate) fn lets(&mut self, nodes: impl Iterator<Item = &'a Node>) {
        for n in nodes {
            if let NodeView::Bind(b) = n.view()
                && b.spec.is_lowered()
            {
                b.pattern.ids(&mut |id| {
                    self.lowered.insert(id, &b.node);
                })
            }
        }
    }

    pub(crate) fn param(&mut self, id: BindId) {
        self.params.insert(id);
    }

    /// Enter a call's body; false where the account has followed enough.
    pub(crate) fn enter_call(&mut self) -> bool {
        self.calls += 1;
        self.calls <= CALLS
    }

    fn read(&mut self, id: BindId, out: &mut Vec<Because>) {
        if self.params.contains(&id) {
            return;
        }
        match self.lowered.get(&id).copied() {
            None => out.push(Because::Reads(id)),
            Some(n) => {
                if self.told.insert(id) {
                    self.explain(n, out)
                }
            }
        }
    }

    pub(crate) fn explain(&mut self, n: &'a Node, out: &mut Vec<Because>) {
        stack::ensure_sufficient(|| match n.view() {
            NodeView::Ref(r) => self.read(r.id, out),
            NodeView::Bind(b) => self.explain(&b.node, out),
            NodeView::Block(b) => b.explain(self, out),
            NodeView::Select(s) => s.explain(self, out),
            NodeView::SeqMachine(m) => m.explain(self, [].iter(), out),
            NodeView::Sample(s) => s.explain(self, out),
            NodeView::Qop(q) => q.explain(self, out),
            NodeView::CallSite(c) => c.explain(self, out),
            NodeView::FusedKernel(k) => k.explain(self, out),
            NodeView::Never(v) => {
                let spec = v.spec.clone();
                out.push(Because::Of { spec, note: Note::Never, parts: Vec::new() })
            }
            // always a value, or a statement that has none
            NodeView::Lambda(_)
            | NodeView::Constant(_)
            | NodeView::Nop(_)
            | NodeView::TypeDef(_)
            | NodeView::Impl(_)
            | NodeView::Module(_)
            | NodeView::Connect(_)
            | NodeView::ConnectDeref(_) => (),
            // a value when its parts are
            // CR claude for claude: [bug/medium] `why` over a collection call explains
            // the wrong call. `for_each_child` of `MapQ` and `FoldQ` yields the source,
            // the fold's init and the prototype, never the slots, and the prototype
            // never runs. When an element's body has no value and the callback did not
            // fuse whole, the account follows the prototype, whose bindings were never
            // written, and blames the callback's parameter or a select's argument that
            // in fact has a value. After a warm start the prototype's callee is not
            // decoded yet, so the same question gets "the call has not been made", and
            // a captured binding that is the real cause is not named. The default
            // engine does it too: `array::map([1, 2, 3], |i| pick(i))`, where `pick`
            // waits on an async call for some elements. The same call made outside the
            // collection is explained correctly. Fix: account for the source (and
            // init), then for an element that has no value, never the prototype.
            // `NodeView::MapQ`/`FoldQ` carry only the base, so the slots have to be
            // made reachable from the view. Slots with a call each can answer through
            // `CallSite::explain`. A pure callback has no call per element: one
            // `PureRunner` is reused, holds the state of the last element it ran, and
            // has its locals cleared after the pass, so that case needs an answer of
            // its own (at least which element has no value). Pin both kinds of slot,
            // cold and warm. probe:
            // design/review-2026-12-26/repro/x-image-why-collection-prototype.gx (run
            // twice with one XDG_CACHE_HOME) Also reported as (c-debug-02) with
            // c-debug-why-collection-prototype.sh, (x-debugger-08) with
            // x-debugger-why-false-leads.sh. (x-image-01)
            NodeView::MapQ(_)
            | NodeView::FoldQ(_)
            | NodeView::Catch(_)
            | NodeView::SeqGuard(_)
            | NodeView::SeqAbort(_)
            | NodeView::SeqCapture(_)
            | NodeView::ExplicitParens(_)
            | NodeView::ForkControl(_)
            | NodeView::TypeCast(_)
            | NodeView::StringInterpolate(_)
            | NodeView::Any(_)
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
            | NodeView::ByRef(_)
            // CR claude for claude: [bug/medium] A dereference is not a value when its
            // parts are: the reference has a value even when the variable it refers to
            // has none. So `why v` for `let v = *r + 1` shows `r = &ref` and says
            // "everything it reads has a value: the nothing starts in this expression",
            // and the blank variable behind `r` is never named. Give `Deref` an arm of
            // its own that also reads the binding its target is rooted at. probe:
            // design/review-2026-12-26/repro/x-debugger-why-false-leads.sh (deref) Also
            // reported as (x-node-contract-04) with
            // x-node-contract-why-deref-target.sh, (c-debug-06) with
            // c-debug-why-through-reference.sh. (x-debugger-09)
            | NodeView::Deref(_)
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
            | NodeView::Eq(_)
            | NodeView::Ne(_)
            | NodeView::Lt(_)
            | NodeView::Gt(_)
            | NodeView::Lte(_)
            | NodeView::Gte(_)
            | NodeView::Cmp(_)
            | NodeView::And(_)
            | NodeView::Or(_)
            | NodeView::Not(_)
            | NodeView::Neg(_) => n.for_each_child(&mut |c| self.explain(c, out)),
        })
    }
}

/// The bindings `parts` read, each once, in order.
pub fn reads(parts: &[Because], out: &mut Vec<BindId>) {
    for p in parts {
        match p {
            Because::Reads(id) if !out.contains(id) => out.push(*id),
            Because::Reads(_) => (),
            Because::Of { parts, .. } => reads(parts, out),
        }
    }
}
