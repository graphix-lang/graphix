//! Where the calls between two activations of one function got the functions
//! they run, which tells a recursion from a nested use of a higher-order
//! function.

use super::{ExecCtx, FramePtr};
use crate::{
    BindId, LambdaId, Node, NodeView, abstract_value,
    branch::Stamp,
    env::{Bind, Binder, scope_is_under},
    expr::ModPath,
    fusion::for_each_node,
    is_block_component,
    node::{
        callsite::{ArgKey, ArgMap},
        lambda::LambdaDef,
        place::RefPath,
    },
    reference,
};
use netidx_core::path::Path;
use netidx_value::{Value, trace::Edge};
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// The function whose call by a site was found to be no recursion, and what
/// that rests on. The activations around a site and their text are the same at
/// each of its calls, so only the values read can change it.
#[derive(Debug, Default)]
pub(crate) struct NotRecursion(Option<Box<(LambdaId, Reads)>>);

impl NotRecursion {
    pub(super) fn holds(&self, ctx: &ExecCtx<'_>, lambda: LambdaId) -> bool {
        self.0.as_ref().is_some_and(|s| s.0 == lambda && s.1.stand(ctx))
    }

    pub(super) fn found(&mut self, lambda: LambdaId, reads: Reads) {
        self.0 = (!reads.references).then(|| Box::new((lambda, reads)))
    }
}

/// The values an answer rests on.
#[derive(Debug, Default)]
pub(super) struct Reads {
    values: SmallVec<[(BindId, ReadAs); 2]>,
    /// Whether one of them holds a reference, so that what it leads to
    /// changes with no change of the value.
    references: bool,
}

/// A binding's value at a read, by when it was last delivered and the
/// allocation it is in.
type ReadAs = (Option<Stamp>, Option<usize>);

impl Reads {
    fn stand(&self, ctx: &ExecCtx<'_>) -> bool {
        self.values.iter().all(|(id, read)| {
            ctx.read_as(*id, ctx.current_bind_value(*id).as_ref()) == *read
        })
    }
}

/// The function a call runs is one of these.
#[derive(Default)]
struct Sources {
    /// One the root's own text makes or names.
    own: bool,
    /// The bindings outside the calls traced that the root's text names, whose
    /// values are what `own` may be.
    own_ids: SmallVec<[BindId; 4]>,
    /// One written or named in a function the root was handed.
    handed: bool,
    /// One the root was handed itself.
    argument: bool,
}

impl Sources {
    fn named_by(&mut self, call: &Call<'_>, id: Option<BindId>) {
        if call.handed {
            self.handed = true
        } else {
            self.own = true;
            self.own_ids.extend(id);
        }
    }
}

struct Call<'a> {
    frame: FramePtr,
    def: Option<&'a LambdaDef>,
    body: Option<&'a ModPath>,
    /// Whether the root was handed the function this runs, or was handed one
    /// that made or named it.
    handed: bool,
}

/// The calls active from an activation, the root, down to a call inside it.
struct Calls<'a> {
    ctx: &'a ExecCtx<'a>,
    calls: SmallVec<[Call<'a>; 8]>,
    reads: &'a mut Reads,
}

impl<'a> Calls<'a> {
    fn between(
        ctx: &'a ExecCtx<'_>,
        root: FramePtr,
        head: FramePtr,
        reads: &'a mut Reads,
    ) -> Self {
        let mut calls: SmallVec<[Call<'a>; 8]> = SmallVec::new();
        let mut cur = Some(head);
        while let Some(ptr) = cur {
            let frame = unsafe { &*ptr.0 };
            let def = ctx
                .cx
                .lambda_defs
                .get(&frame.lambda)
                .and_then(|v| v.downcast_ref::<LambdaDef>());
            let body = def.and_then(|d| d.body_lexical());
            calls.push(Call { frame: ptr, def, body, handed: false });
            cur = frame.parent.filter(|_| ptr.0 != root.0);
        }
        calls.reverse();
        let mut this = Self { ctx, calls, reads };
        for i in 1..this.calls.len() {
            let frame = unsafe { &*this.calls[i].frame.0 };
            let mut from = this.sources(unsafe { &*frame.fnode }, i - 1);
            from.handed |= from.argument;
            this.calls[i].handed = this.is_handed(&from, frame.lambda);
        }
        this
    }

    /// Whether `lambda`, which came from one of `from`, was handed to the root:
    /// where its own text could have named it as well, its values say.
    fn is_handed(&mut self, from: &Sources, lambda: LambdaId) -> bool {
        if !from.own || !from.handed {
            return from.handed;
        }
        let root_args = unsafe { &*(*self.calls[0].frame.0).args };
        let Self { ctx, reads, .. } = self;
        !from.own_ids.iter().any(|id| ctx.binding_reaches_lambda(*id, lambda, reads))
            && ctx.args_contain_lambda(root_args, lambda, reads)
    }

    /// Where the function `node`, in the body of call `at`, came from.
    fn sources(&self, node: &Node, at: usize) -> Sources {
        let mut from = Sources::default();
        let mut seen: LPooled<IntSet<BindId>> = LPooled::take();
        let mut names: LPooled<Vec<(BindId, usize)>> = LPooled::take();
        self.names(node, at, &mut from, &mut names);
        while let Some((id, at)) = names.pop() {
            if !seen.insert(id) {
                continue;
            }
            let bind = self.ctx.cx.env.by_id.get(&id);
            if bind.is_some_and(|b| !b.typ.may_hold_fn(&self.ctx.cx.env)) {
                continue;
            }
            let Some(bind) = bind else {
                self.unnamed(at, &mut from, &mut names);
                continue;
            };
            let made_in = (0..=at).rev().find(|i| {
                self.calls[*i].body.is_some_and(|b| scope_is_under(&bind.scope, b))
            });
            match made_in {
                None => from.named_by(&self.calls[at], Some(id)),
                Some(at) if matches!(bind.binder, Some(Binder::Formal)) => {
                    self.formal(bind, at, &mut from, &mut names)
                }
                Some(at) => {
                    let mut read = false;
                    let made = self.ctx.each_value_read(id, &mut |id| {
                        if self.is_visible(id, &bind.scope) {
                            read = true;
                            names.push((id, at))
                        }
                    });
                    if made || !read {
                        from.named_by(&self.calls[at], (!read).then_some(id))
                    }
                }
            }
        }
        from
    }

    /// Whether text in `scope` can name `id`: what a binding reads includes
    /// what the bodies its initializer calls read.
    fn is_visible(&self, id: BindId, scope: &ModPath) -> bool {
        self.ctx.cx.env.by_id.get(&id).is_none_or(|b| {
            scope_is_under(scope, &b.scope)
                || !Path::basename(&**b.scope).is_some_and(is_block_component)
        })
    }

    /// The bindings `node` reads, in the body of call `at`, and the lambdas
    /// it makes.
    fn names(
        &self,
        node: &Node,
        at: usize,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize)>,
    ) {
        for_each_node(node, &mut |n| match n.view() {
            NodeView::Ref(r) => names.push((r.id, at)),
            NodeView::Lambda(_) => from.named_by(&self.calls[at], None),
            NodeView::Constant(c) if is_function(&c.value) => {
                self.unnamed(at, from, names)
            }
            _ => (),
        })
    }

    /// The function a builtin calls in the body of call `at`, which no name
    /// there leads to: a collection's is an argument.
    fn unnamed(&self, at: usize, from: &mut Sources, names: &mut Vec<(BindId, usize)>) {
        if self.calls[at].def.is_some_and(LambdaDef::is_collection) {
            self.arguments(at, None, from, names)
        } else {
            from.named_by(&self.calls[at], None);
            from.handed = true
        }
    }

    /// What call `at` passes for `formal`.
    fn formal(
        &self,
        formal: &Bind,
        at: usize,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize)>,
    ) {
        let key = self.calls[at].def.and_then(|def| {
            let specs = def.argspec.iter();
            ArgKey::of_formals(&def.sig().args).zip(specs).find_map(|(key, spec)| {
                let mut binds = false;
                spec.pattern.with_names(&mut |n| binds |= **n == *formal.name);
                binds.then_some(key)
            })
        });
        self.arguments(at, key, from, names)
    }

    /// What call `at` passes for `key`, or for any of its formals.
    fn arguments(
        &self,
        at: usize,
        key: Option<ArgKey>,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize)>,
    ) {
        if at == 0 {
            from.argument = true;
            return;
        }
        for (k, arg) in unsafe { &*(*self.calls[at].frame.0).args }.iter() {
            if key.as_ref().is_none_or(|key| key == k) {
                match &arg.node {
                    Some(n) if arg.stage.is_default() => self.names(n, at, from, names),
                    Some(n) => self.names(n, at - 1, from, names),
                    None => names.push((arg.id, at - 1)),
                }
            }
        }
    }
}

fn is_function(v: &Value) -> bool {
    v.downcast_ref::<LambdaDef>().is_some()
}

impl ExecCtx<'_> {
    /// Whether the call of `lambda` by `fnode` in the body of `head`, inside
    /// the activation `root` of `lambda`, is a nested use of it and not a
    /// recursion: it is written in a function `root` was handed.
    pub(super) fn is_nested_use(
        &self,
        root: FramePtr,
        head: FramePtr,
        lambda: LambdaId,
        fnode: &Node,
        reads: &mut Reads,
    ) -> bool {
        let mut calls = Calls::between(self, root, head, reads);
        let mut from = calls.sources(fnode, calls.calls.len() - 1);
        from.own |= from.argument;
        calls.is_handed(&from, lambda)
    }

    fn read_as(&self, id: BindId, v: Option<&Value>) -> ReadAs {
        let mut alloc = None;
        if let Some(v) = v {
            v.edges(|e| alloc = Some(e.id()))
        }
        (self.rt.store_get(&id).map(|(_, stamp)| *stamp), alloc)
    }

    /// Whether the value of `id` is or holds `target`.
    fn binding_reaches_lambda(
        &self,
        id: BindId,
        target: LambdaId,
        reads: &mut Reads,
    ) -> bool {
        if self.lambda_of(id).is_some_and(|d| d.id == target) {
            return true;
        }
        let v = self.current_bind_value(id);
        reads.values.push((id, self.read_as(id, v.as_ref())));
        v.is_some_and(|v| {
            let mut allocs: LPooled<IntSet<usize>> = LPooled::take();
            let mut binds: LPooled<IntSet<BindId>> = LPooled::take();
            self.value_reaches_lambda(&v, target, &mut allocs, &mut binds, reads)
        })
    }

    fn value_reaches_lambda(
        &self,
        root: &Value,
        target: LambdaId,
        seen_allocs: &mut IntSet<usize>,
        seen_binds: &mut IntSet<BindId>,
        reads: &mut Reads,
    ) -> bool {
        let mut vals: LPooled<Vec<Value>> = LPooled::take();
        vals.push(root.clone());
        while let Some(v) = vals.pop() {
            let mut edges: LPooled<Vec<Edge<'_>>> = LPooled::take();
            v.edges(|e| edges.push(e));
            while let Some(e) = edges.pop() {
                if !seen_allocs.insert(e.id()) {
                    continue;
                }
                #[cfg(test)]
                SEARCHED.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                match e.as_abstract() {
                    None => e.children(|c| edges.push(c)),
                    Some(abs) => {
                        if let Some(d) = abs.downcast_ref::<LambdaDef>() {
                            if d.id == target {
                                return true;
                            }
                        } else if let Some(x) =
                            abs.downcast_ref::<abstract_value::GxAbstract>()
                        {
                            vals.push(x.payload.clone());
                        } else if let Some(cell) =
                            reference::cell(&Value::Abstract(abs.clone()))
                        {
                            let env = &self.cx.env;
                            let root = match self.rt.ref_path(&cell) {
                                Some(RefPath::At(root, _)) => Some(*root),
                                Some(RefPath::Nowhere) => None,
                                None => {
                                    let id = env.byref_chain.get(&cell).unwrap_or(&cell);
                                    let bind = env.by_id.get(id);
                                    if bind.is_some_and(|b| !b.typ.may_hold_fn(env)) {
                                        continue;
                                    }
                                    Some(*id)
                                }
                            };
                            reads.references = true;
                            if let Some(root) = root
                                && seen_binds.insert(root)
                                && let Some(val) = self.current_bind_value(root)
                            {
                                vals.push(val);
                            }
                        }
                    }
                }
            }
        }
        false
    }

    // XCR claude for claude: [perf/medium] A nested higher-order call searches its whole
    // argument at every event. 2,000 events over a table of 10,000 rows take 5.0 s,
    // against 0.2 s on 02006be5a, with --no-fusion as well. A nested use is never
    // marked recursive, so `value_reaches_lambda` walks every value of the arguments
    // again on each call. Decide it from the arguments' types where they can hold no
    // function, and otherwise keep the answer at the site until an argument that can
    // hold one changes. probe:
    // design/review-2026-12-26/repro/rev1228-32-nested-hof-argument-walk.gx
    // (rev1228-32)
    // 2026-12-28 claude: The fix of (rev1228-33) asks where a call's function came from
    // before it looks at values, so a nested use no longer walks its arguments: the
    // probe takes 5.1 G instructions for 128.7 G on this round's base and 3.0 G on
    // 02006be5a (a near-release build; the other two are debug builds).
    // args_contain_lambda is reached only for a callee that may be either the text's
    // own or an argument, such as a select between the two; that shape still walks the
    // arguments at every event.
    // 2026-12-28 claude: A call site keeps that a call was found to be no recursion
    // (NotRecursion in ctx/reentry.rs) and asks again only when it calls another
    // function or a value it was decided by is delivered again, so a callee that may be
    // the text's own or a row of an argument no longer searches the table at every
    // event: 6.3 G instructions for the shapes that took 59 to 113 G, and 6.1 G on
    // 02006be5a. A row's reference to a binding whose type can hold no function is not
    // followed; a reference to one that may, or to a place, is still searched at every
    // event. type_may_hold_fn is gone for Type::may_hold_fn, which walks each
    // definition once, so (fix27-e-04), written in another lane, is closed too: 0.93 G
    // for 80 G. Fail without the fix:
    // ctx::reentry::test::an_event_does_not_search_the_arguments_again (values
    // searched), lang::functions::rec_or_handed_is_judged_again_when_a_value_changes
    // (if the answer is kept past a changed value),
    // typ::cast::test::a_type_may_hold_a_function_it_names_or_carries.
    fn args_contain_lambda(
        &self,
        args: &ArgMap,
        target: LambdaId,
        reads: &mut Reads,
    ) -> bool {
        let mut composites: LPooled<Vec<(BindId, Value)>> = LPooled::take();
        for arg in args.values() {
            if arg.node.as_ref().is_some_and(|n| !n.typ().may_hold_fn(&self.cx.env)) {
                continue;
            }
            match self.current_bind_value(arg.id) {
                Some(v)
                    if v.downcast_ref::<LambdaDef>().is_some_and(|d| d.id == target) =>
                {
                    reads.values.push((arg.id, self.read_as(arg.id, Some(&v))));
                    return true;
                }
                Some(
                    v @ (Value::Array(_)
                    | Value::Map(_)
                    | Value::Abstract(_)
                    | Value::Error(_)),
                ) => composites.push((arg.id, v)),
                Some(_) => (),
                None => {
                    if let Some(n) = arg.node.as_ref()
                        && let NodeView::Lambda(l) = n.view()
                        && l.lambda_id() == Some(target)
                    {
                        return true;
                    }
                }
            }
        }
        let mut allocs: LPooled<IntSet<usize>> = LPooled::take();
        let mut binds: LPooled<IntSet<BindId>> = LPooled::take();
        composites.iter().any(|(id, v)| {
            let held =
                self.value_reaches_lambda(v, target, &mut allocs, &mut binds, reads);
            if held {
                reads.values.push((*id, self.read_as(*id, Some(v))))
            }
            held
        })
    }
}

#[cfg(test)]
static SEARCHED: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

#[cfg(test)]
#[path = "reentry_test.rs"]
mod test;
