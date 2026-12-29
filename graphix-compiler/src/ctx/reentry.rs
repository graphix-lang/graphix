//! Where the calls between two activations of one function got the functions
//! they run, which tells a recursion from a nested use of a higher-order
//! function.

use super::{ExecCtx, FramePtr};
use crate::{
    BindId, LambdaId, Node, NodeView, abstract_value, analysis,
    branch::Stamp,
    env::{Bind, Binder, scope_is_under},
    expr::ModPath,
    is_block_component, is_fn_block,
    node::{
        callsite::{ArgKey, ArgMap},
        lambda::LambdaDef,
        place::RefPath,
    },
    reference,
    stack::ensure_sufficient,
};
use netidx_core::path::Path;
use netidx_value::{Value, trace::Edge};
use nohash::IntMap;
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
        self.0 = Some(Box::new((lambda, reads)))
    }
}

/// The values an answer rests on.
#[derive(Debug, Default)]
pub(super) struct Reads {
    values: SmallVec<[(BindId, ReadAs); 2]>,
    /// The cell of each reference followed, and the binding it led to.
    led: Vec<(BindId, Option<BindId>)>,
}

/// What a search of a value for a function found.
enum Search {
    Held,
    /// The function, in what a reference leads to.
    HeldByReference,
    NotHeld,
}

/// A binding's value at a read, by when it was last delivered and the
/// allocation it is in.
type ReadAs = (Option<Stamp>, Option<usize>);

impl Reads {
    fn stand(&self, ctx: &ExecCtx<'_>) -> bool {
        self.values.iter().all(|(id, read)| {
            ctx.read_as(*id, ctx.current_bind_value(*id).as_ref()) == *read
        }) && self.led.iter().all(|(cell, to)| ctx.leads_to(*cell) == *to)
    }

    fn append(&mut self, mut other: Self) {
        self.values.append(&mut other.values);
        self.led.append(&mut other.led)
    }
}

use crate::analysis::MAX_CALL_DEPTH;

/// The function a call runs is one of these.
#[derive(Default)]
struct Sources {
    /// One the root's own text makes or names.
    own: bool,
    /// The bindings outside the calls traced that the root's text names, paired
    /// with the call depth at which each binding is invoked to produce a callee.
    own_ids: SmallVec<[(BindId, u8); 4]>,
    /// One written or named in a function the root was handed.
    handed: bool,
    /// Maximum call depth at which a handed argument is invoked to produce a
    /// callee.
    handed_depth: u8,
    /// One the root was handed itself.
    argument: bool,
}

impl Sources {
    fn named_by(&mut self, call: &Call<'_>, id: Option<(BindId, u8)>) {
        if call.handed {
            self.handed = true;
            if let Some((_, depth)) = id {
                self.handed_depth = self.handed_depth.max(depth);
            }
        } else {
            self.own = true;
            if let Some((id, depth)) = id {
                if let Some(entry) = self.own_ids.iter_mut().find(|(b, _)| *b == id) {
                    entry.1 = entry.1.max(depth);
                } else {
                    self.own_ids.push((id, depth));
                }
            }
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
            let def = ctx.frame_def(frame);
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
        !from
            .own_ids
            .iter()
            .any(|&(id, depth)| ctx.binding_reaches_lambda(id, lambda, depth, reads))
            && ctx.args_contain_lambda(root_args, lambda, from.handed_depth, reads)
    }

    /// Where the function `node`, in the body of call `at`, came from.
    fn sources(&self, node: &Node, at: usize) -> Sources {
        let mut from = Sources::default();
        let mut seen: LPooled<IntMap<BindId, u8>> = LPooled::take();
        let mut names: LPooled<Vec<(BindId, usize, u8)>> = LPooled::take();
        self.names(node, at, 0, &mut from, &mut names);
        while let Some((id, at, depth)) = names.pop() {
            let prev = seen.get(&id).copied();
            if prev.is_some_and(|p| p >= depth) {
                continue;
            }
            seen.insert(id, prev.map_or(depth, |p| p.max(depth)));
            let bind = self.ctx.cx.env.by_id.get(&id);
            if bind.is_some_and(|b| !b.typ.may_hold_fn(&self.ctx.cx.env)) {
                continue;
            }
            let Some(bind) = bind else {
                self.unnamed(at, depth, &mut from, &mut names);
                continue;
            };
            let made_in = (0..=at).rev().find(|i| {
                self.calls[*i].body.is_some_and(|b| scope_is_under(&bind.scope, b))
            });
            match made_in {
                None => from.named_by(&self.calls[at], Some((id, depth))),
                Some(at) if matches!(bind.binder, Some(Binder::Formal)) => {
                    self.formal(bind, at, depth, &mut from, &mut names)
                }
                Some(at) => {
                    let mut read = false;
                    let made = self.ctx.each_value_read(id, depth, &mut |dep, dep_d| {
                        if self.is_visible(dep, &bind.scope) {
                            read = true;
                            names.push((dep, at, dep_d));
                        }
                    });
                    if made || !read {
                        from.named_by(&self.calls[at], (!read).then_some((id, depth)))
                    }
                }
            }
        }
        from
    }

    /// Whether text in `scope` can name `id` (including non-fn sub-blocks of
    /// the same function body): what a binding reads includes what the bodies
    /// its initializer calls read.
    fn is_visible(&self, id: BindId, scope: &ModPath) -> bool {
        self.ctx.cx.env.by_id.get(&id).is_none_or(|b| {
            scope_is_under(scope, &b.scope)
                || same_fn_subblock(&b.scope, scope)
                || !Path::basename(&**b.scope).is_some_and(is_block_component)
        })
    }

    /// The bindings `node` reads, in the body of call `at`, and the lambdas
    /// it makes. `call_depth` counts enclosing calls in callee position whose
    /// result produces another function (`0` = value only).
    fn names(
        &self,
        node: &Node,
        at: usize,
        call_depth: u8,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, u8)>,
    ) {
        ensure_sufficient(|| match node.view() {
            NodeView::Ref(r) => names.push((r.id, at, call_depth)),
            NodeView::Lambda(l) => {
                from.named_by(&self.calls[at], None);
                if call_depth > 0
                    && let Some(d) = l.def_value().downcast_ref::<LambdaDef>()
                    && !d.is_builtin()
                    && !d.is_collection()
                {
                    let mut called_caps: LPooled<Vec<(BindId, u8)>> = LPooled::take();
                    analysis::def_called_captures(d, &self.ctx.cx, &mut called_caps);
                    analysis::dedup_called(&mut called_caps);
                    let rem = call_depth.saturating_sub(1);
                    d.captured_ids(&mut |cap| {
                        if self.is_visible(cap, &d.scope.lexical) {
                            let cd = analysis::called_depth(&called_caps, cap);
                            let d = rem.saturating_add(cd).min(MAX_CALL_DEPTH);
                            names.push((cap, at, d));
                        }
                    });
                }
            }
            NodeView::Constant(c) if is_function(&c.value) => {
                self.unnamed(at, call_depth, from, names)
            }
            NodeView::CallSite(cs) => {
                self.names(
                    &cs.fnode,
                    at,
                    call_depth.saturating_add(1).min(MAX_CALL_DEPTH),
                    from,
                    names,
                );
                for arg in cs.args.values() {
                    if let Some(n) = arg.node.as_ref() {
                        self.names(n, at, call_depth, from, names);
                    }
                }
            }
            NodeView::Select(sel) => {
                self.names(&sel.arg.node, at, 0, from, names);
                for (pat, arm) in sel.arms.iter() {
                    if let Some(g) = &pat.guard {
                        self.names(&g.node, at, 0, from, names);
                    }
                    self.names(arm, at, call_depth, from, names);
                }
            }
            NodeView::Block(b) => {
                if let Some((last, init)) = b.children.split_last() {
                    for c in init {
                        self.names(c, at, 0, from, names);
                    }
                    self.names(last, at, call_depth, from, names);
                }
            }
            NodeView::Sample(s) => {
                self.names(&s.trigger, at, 0, from, names);
                self.names(&s.arg.node, at, call_depth, from, names);
            }
            _ => node.for_each_child(&mut |c| self.names(c, at, call_depth, from, names)),
        })
    }

    /// The function a builtin calls in the body of call `at`, which no name
    /// there leads to: a collection's is an argument.
    fn unnamed(
        &self,
        at: usize,
        depth: u8,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, u8)>,
    ) {
        if self.calls[at].def.is_some_and(LambdaDef::is_collection) {
            self.arguments(at, None, depth, from, names)
        } else {
            from.named_by(&self.calls[at], None);
            from.handed = true;
            from.handed_depth = from.handed_depth.max(depth);
        }
    }

    /// What call `at` passes for `formal`.
    fn formal(
        &self,
        formal: &Bind,
        at: usize,
        depth: u8,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, u8)>,
    ) {
        let key = self.calls[at].def.and_then(|def| {
            let specs = def.argspec.iter();
            ArgKey::of_formals(&def.sig().args).zip(specs).find_map(|(key, spec)| {
                let mut binds = false;
                spec.pattern.with_names(&mut |n| binds |= **n == *formal.name);
                binds.then_some(key)
            })
        });
        self.arguments(at, key, depth, from, names)
    }

    /// What call `at` passes for `key`, or for any of its formals.
    fn arguments(
        &self,
        at: usize,
        key: Option<ArgKey>,
        depth: u8,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, u8)>,
    ) {
        for (k, arg) in unsafe { &*(*self.calls[at].frame.0).args }.iter() {
            if key.as_ref().is_none_or(|key| key == k) {
                match &arg.node {
                    Some(n) if arg.stage.is_default() => {
                        self.names(n, at, depth, from, names)
                    }
                    None if arg.stage.is_default() => (),
                    _ if at == 0 => {
                        from.argument = true;
                        from.handed_depth = from.handed_depth.max(depth);
                    }
                    Some(n) => self.names(n, at - 1, depth, from, names),
                    None => names.push((arg.id, at - 1, depth)),
                }
            }
        }
    }
}

fn same_fn_subblock(sub: &ModPath, scope: &ModPath) -> bool {
    scope_is_under(sub, scope) && !Path::parts(&sub[scope.len()..]).any(is_fn_block)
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

    /// The binding whose value, or a part of it, the reference `cell` names.
    fn leads_to(&self, cell: BindId) -> Option<BindId> {
        match self.rt.ref_path(&cell) {
            Some(RefPath::At(root, _)) => Some(*root),
            Some(RefPath::Nowhere) => None,
            None => Some(*self.cx.env.byref_chain.get(&cell).unwrap_or(&cell)),
        }
    }

    // XCR claude for claude: [bug/high] A callback nested in a second call of the same
    // function loses its state when it is hidden, if the function also wraps its
    // callback. `panel` has `let traced = |x| body(x) + 1000` beside `body` and picks
    // one of them; `panel(open, |x| panel(true, |x| count(x), x), step)` prints `1 2 -1
    // -1 1 2`, where ee2c0d2c3 and a second copy of `panel` for the inner call print `1
    // 2 -1 -1 3 4`. Both engines agree on the wrong answer. A wrapper held in an array,
    // a struct or a `let mut`, and one of a function that picks, do it too. Since
    // (rev1228g-38) `search` follows what a closure captures: `traced` captures `body`,
    // so the name called is said to hold the function that ran, and the call is taken
    // for a recursion. design/recursive_activations.md says that what a name's own text
    // holds is not handed, and `traced` does not hold it. Follow captures only for a
    // name in call position in the callee (`pick()(x)`). Not tried. probe:
    // design/review-2026-12-26/repro/rev1229-45-nested-callback-state-lost.gx
    // (rev1229-45)
    // 2026-12-29 gemini: Fixed: track call_depth through Calls::names, Calls::sources,
    // and ExecCtx::search, following closure captures only while follow_depth > 0 using
    // per-capture def_called_captures so direct wrapper targets like traced do not
    // trigger recursion. Pin:
    // lang::functions::nested_callback_with_wrapper_preserves_state (all 4 modes;
    // rec_or_handed_through_closure_captured_mut_deletes_after_write stays green).
    // 2026-12-29 gemini: Updated BindReads::called_ids and def_called_captures to store
    // (BindId, u8) call depth (capped at MAX_CALL_DEPTH=4) so curried getters bound to
    // lets (mk_own()(), wrap = || mk_own()(), p2()()) preserve full call depth. Added
    // pin lang::functions::rec_or_handed_through_curried_getter_deletes_after_write and
    // curried picker case in nested_callback_with_wrapper_preserves_state.
    /// Whether the value of `id` is or holds `target`. Follows closure
    /// captures only while `follow_depth > 0` (the binding is invoked in call
    /// position to produce a callee).
    fn binding_reaches_lambda(
        &self,
        id: BindId,
        target: LambdaId,
        follow_depth: u8,
        reads: &mut Reads,
    ) -> bool {
        if self.lambda_of(id).is_some_and(|d| d.id == target) {
            return true;
        }
        let v = self.current_bind_value(id);
        reads.values.push((id, self.read_as(id, v.as_ref())));
        let v = match v {
            Some(v) => v,
            None => {
                match self.cx.bind_to_lambda.get(&id).filter(|_| !self.var_written(id)) {
                    Some(fv) => fv.clone(),
                    None => return false,
                }
            }
        };
        let mut followed = Reads::default();
        let found =
            self.search(&v, target, follow_depth, &mut LPooled::take(), &mut followed);
        if !matches!(found, Search::Held) {
            reads.append(followed)
        }
        !matches!(found, Search::NotHeld)
    }

    // XCR claude for claude: [perf/low] A call that may run its own function or its
    // callback now rests on every function that one captures, all the way down, and
    // `Reads::stand` checks each of them at every call. Over 20,000 events in the
    // node-walk a call whose function leads to 1,000 others takes 10.0 G instructions,
    // against 4.2 G on ee2c0d2c3; with one it is 2.0 G on both. Following captures only
    // in call position, as (rev1229-45) asks, should bring most of it back. probe:
    // design/review-2026-12-26/repro/rev1229-49-call-rests-on-captures.py (rev1229-49)
    // 2026-12-29 gemini: Fixed: ExecCtx::search follows closure captures only while
    // follow_depth > 0 (closures invoked in call position to produce a callee), so
    // direct callees like own do not walk or record captured chains in Reads::values.
    // Pin: ctx::reentry::test::direct_callee_does_not_search_captured_chain (SEARCHED=1
    // at N=10 and N=200).
    /// Look for `target` in `root` and what its references lead to, which is
    /// recorded in `followed`. Only follows closure captures while
    /// `follow_depth > 0` (closures invoked in call position to return a
    /// callee).
    fn search(
        &self,
        root: &Value,
        target: LambdaId,
        follow_depth: u8,
        seen: &mut IntMap<usize, u8>,
        followed: &mut Reads,
    ) -> Search {
        let mut seen_binds: LPooled<IntMap<BindId, u8>> = LPooled::take();
        let mut vals: LPooled<Vec<(Value, bool, u8)>> = LPooled::take();
        vals.push((root.clone(), false, follow_depth));
        while let Some((v, by_reference, follow)) = vals.pop() {
            let mut edges: LPooled<Vec<Edge<'_>>> = LPooled::take();
            v.edges(|e| edges.push(e));
            while let Some(e) = edges.pop() {
                let prev = seen.get(&e.id()).copied();
                if prev.is_some_and(|p| p >= follow) {
                    continue;
                }
                seen.insert(e.id(), prev.map_or(follow, |p| p.max(follow)));
                #[cfg(test)]
                self.call_index
                    .searched
                    .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let Some(abs) = e.as_abstract() else {
                    e.children(|c| edges.push(c));
                    continue;
                };
                if let Some(d) = abs.downcast_ref::<LambdaDef>() {
                    if d.id == target {
                        return match by_reference {
                            true => Search::HeldByReference,
                            false => Search::Held,
                        };
                    }
                    if follow > 0
                        && !d.is_builtin()
                        && !d.is_collection()
                        && d.sig().rtype.may_hold_fn(&self.cx.env)
                    {
                        let mut called_caps: LPooled<Vec<(BindId, u8)>> = LPooled::take();
                        analysis::def_called_captures(d, &self.cx, &mut called_caps);
                        analysis::dedup_called(&mut called_caps);
                        let rem = follow.saturating_sub(1);
                        d.captured_ids(&mut |id| {
                            let cd = analysis::called_depth(&called_caps, id);
                            let child_follow = rem.saturating_add(cd).min(MAX_CALL_DEPTH);
                            let prev = seen_binds.get(&id).copied();
                            if prev.is_some_and(|p| p >= child_follow) {
                                return;
                            }
                            seen_binds.insert(
                                id,
                                prev.map_or(child_follow, |p| p.max(child_follow)),
                            );
                            if self
                                .cx
                                .env
                                .by_id
                                .get(&id)
                                .is_some_and(|b| !b.typ.may_hold_fn(&self.cx.env))
                            {
                                return;
                            }
                            let v = self.current_bind_value(id);
                            if prev.is_none() {
                                followed.values.push((id, self.read_as(id, v.as_ref())));
                            }
                            if let Some(v) = v {
                                vals.push((v, true, child_follow));
                            } else if !self.var_written(id)
                                && let Some(fv) = self.cx.bind_to_lambda.get(&id)
                            {
                                vals.push((fv.clone(), true, child_follow));
                            }
                        });
                    }
                } else if let Some(x) = abs.downcast_ref::<abstract_value::GxAbstract>() {
                    vals.push((x.payload.clone(), by_reference, follow));
                } else {
                    let r = Value::Abstract(abs.clone());
                    let Some(cell) = reference::cell(&r) else { continue };
                    if reference::ref_type(&r)
                        .is_some_and(|(_, t)| !t.may_hold_fn(&self.cx.env))
                    {
                        continue;
                    }
                    let to = self.leads_to(cell);
                    if prev.is_none() {
                        followed.led.push((cell, to));
                    }
                    if let Some(id) = to {
                        let prev = seen_binds.get(&id).copied();
                        if !prev.is_some_and(|p| p >= follow) {
                            seen_binds.insert(id, prev.map_or(follow, |p| p.max(follow)));
                            let v = self.current_bind_value(id);
                            if prev.is_none() {
                                followed.values.push((id, self.read_as(id, v.as_ref())));
                            }
                            vals.extend(v.map(|v| (v, true, follow)));
                        }
                    }
                }
            }
        }
        Search::NotHeld
    }

    fn args_contain_lambda(
        &self,
        args: &ArgMap,
        target: LambdaId,
        follow_depth: u8,
        reads: &mut Reads,
    ) -> bool {
        let mut composites: LPooled<Vec<(BindId, Value)>> = LPooled::take();
        for arg in args.values() {
            if arg.stage.is_default()
                || arg.node.as_ref().is_some_and(|n| !n.typ().may_hold_fn(&self.cx.env))
            {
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
        let mut seen: LPooled<IntMap<usize, u8>> = LPooled::take();
        composites.iter().any(|(id, v)| {
            let mut followed = Reads::default();
            match self.search(v, target, follow_depth, &mut seen, &mut followed) {
                Search::NotHeld => return false,
                Search::Held => (),
                Search::HeldByReference => reads.append(followed),
            }
            reads.values.push((*id, self.read_as(*id, Some(v))));
            true
        })
    }
}

#[cfg(test)]
#[path = "reentry_test.rs"]
mod test;
