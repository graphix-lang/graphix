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

/// The function a call runs is one of these.
#[derive(Default)]
struct Sources {
    /// One the root's own text makes or names.
    own: bool,
    /// The bindings outside the calls traced that the root's text names, paired
    /// with whether each binding may be invoked to produce a callee.
    own_ids: SmallVec<[(BindId, bool); 4]>,
    /// One written or named in a function the root was handed.
    handed: bool,
    /// Whether a handed argument may be invoked to produce a callee.
    handed_called: bool,
    /// One the root was handed itself.
    argument: bool,
}

impl Sources {
    fn named_by(&mut self, call: &Call<'_>, id: Option<(BindId, bool)>) {
        if call.handed {
            self.handed = true;
            if let Some((_, called)) = id {
                self.handed_called |= called;
            }
        } else {
            self.own = true;
            if let Some((id, called)) = id {
                if let Some(entry) = self.own_ids.iter_mut().find(|(b, _)| *b == id) {
                    entry.1 |= called;
                } else {
                    self.own_ids.push((id, called));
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
            .any(|&(id, called)| ctx.binding_reaches_lambda(id, lambda, called, reads))
            && ctx.args_contain_lambda(root_args, lambda, from.handed_called, reads)
    }

    /// Where the function `node`, in the body of call `at`, came from.
    fn sources(&self, node: &Node, at: usize) -> Sources {
        let mut from = Sources::default();
        let mut seen: LPooled<IntMap<BindId, bool>> = LPooled::take();
        let mut names: LPooled<Vec<(BindId, usize, bool)>> = LPooled::take();
        self.names(node, at, false, &mut from, &mut names);
        while let Some((id, at, called)) = names.pop() {
            let prev = seen.get(&id).copied();
            if prev.is_some_and(|p| p >= called) {
                continue;
            }
            seen.insert(id, prev.is_some_and(|p| p) || called);
            let bind = self.ctx.cx.env.by_id.get(&id);
            if bind.is_some_and(|b| !b.typ.may_hold_fn(&self.ctx.cx.env)) {
                continue;
            }
            let Some(bind) = bind else {
                self.unnamed(at, called, &mut from, &mut names);
                continue;
            };
            let made_in = (0..=at).rev().find(|i| {
                self.calls[*i].body.is_some_and(|b| scope_is_under(&bind.scope, b))
            });
            match made_in {
                None => from.named_by(&self.calls[at], Some((id, called))),
                Some(at) if matches!(bind.binder, Some(Binder::Formal)) => {
                    self.formal(bind, at, called, &mut from, &mut names)
                }
                Some(at) => {
                    let mut read = false;
                    let made =
                        self.ctx.each_value_read(id, called, &mut |dep, dep_called| {
                            if self.is_visible(dep, &bind.scope) {
                                read = true;
                                names.push((dep, at, dep_called));
                            }
                        });
                    if made || !read {
                        from.named_by(&self.calls[at], (!read).then_some((id, called)))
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
    /// it makes. `called` is true when `node`'s result may be invoked to
    /// produce another function.
    fn names(
        &self,
        node: &Node,
        at: usize,
        called: bool,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, bool)>,
    ) {
        ensure_sufficient(|| match node.view() {
            NodeView::Ref(r) => names.push((r.id, at, called)),
            NodeView::Lambda(l) => {
                from.named_by(&self.calls[at], None);
                if called
                    && let Some(d) = l.def_value().downcast_ref::<LambdaDef>()
                    && !d.is_builtin()
                    && !d.is_collection()
                    && d.sig().rtype.may_hold_fn(&self.ctx.cx.env)
                {
                    d.captured_ids(&mut |cap| {
                        if self.is_visible(cap, &d.scope.lexical) {
                            let cap_called = self.ctx.cx.bind_may_produce_fn(cap);
                            names.push((cap, at, cap_called));
                        }
                    });
                }
            }
            NodeView::Constant(c) if is_function(&c.value) => {
                self.unnamed(at, called, from, names)
            }
            NodeView::CallSite(cs) => {
                let produces_fn = called || cs.typ().may_hold_fn(&self.ctx.cx.env);
                self.names(&cs.fnode, at, produces_fn, from, names);
                for arg in cs.args.values() {
                    if let Some(n) = arg.node.as_ref() {
                        let arg_called = produces_fn
                            && analysis::may_hold_fn_producer(n.typ(), &self.ctx.cx.env);
                        self.names(n, at, arg_called, from, names);
                    }
                }
            }
            NodeView::Select(sel) => {
                self.names(&sel.arg.node, at, false, from, names);
                for (pat, arm) in sel.arms.iter() {
                    if let Some(g) = &pat.guard {
                        self.names(&g.node, at, false, from, names);
                    }
                    self.names(arm, at, called, from, names);
                }
            }
            NodeView::Block(b) => {
                if let Some((last, init)) = b.children.split_last() {
                    for c in init {
                        self.names(c, at, false, from, names);
                    }
                    self.names(last, at, called, from, names);
                }
            }
            NodeView::Sample(s) => {
                self.names(&s.trigger, at, false, from, names);
                self.names(&s.arg.node, at, called, from, names);
            }
            _ => node.for_each_child(&mut |c| self.names(c, at, called, from, names)),
        })
    }

    /// The function a builtin calls in the body of call `at`, which no name
    /// there leads to: a collection's is an argument.
    fn unnamed(
        &self,
        at: usize,
        called: bool,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, bool)>,
    ) {
        if self.calls[at].def.is_some_and(LambdaDef::is_collection) {
            self.arguments(at, None, called, from, names)
        } else {
            from.named_by(&self.calls[at], None);
            from.handed = true;
            from.handed_called |= called;
        }
    }

    /// What call `at` passes for `formal`.
    fn formal(
        &self,
        formal: &Bind,
        at: usize,
        called: bool,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, bool)>,
    ) {
        let key = self.calls[at].def.and_then(|def| {
            let specs = def.argspec.iter();
            ArgKey::of_formals(&def.sig().args).zip(specs).find_map(|(key, spec)| {
                let mut binds = false;
                spec.pattern.with_names(&mut |n| binds |= **n == *formal.name);
                binds.then_some(key)
            })
        });
        self.arguments(at, key, called, from, names)
    }

    /// What call `at` passes for `key`, or for any of its formals.
    fn arguments(
        &self,
        at: usize,
        key: Option<ArgKey>,
        called: bool,
        from: &mut Sources,
        names: &mut Vec<(BindId, usize, bool)>,
    ) {
        for (k, arg) in unsafe { &*(*self.calls[at].frame.0).args }.iter() {
            if key.as_ref().is_none_or(|key| key == k) {
                match &arg.node {
                    Some(n) if arg.stage.is_default() => {
                        self.names(n, at, called, from, names)
                    }
                    None if arg.stage.is_default() => (),
                    _ if at == 0 => {
                        from.argument = true;
                        from.handed_called |= called;
                    }
                    Some(n) => self.names(n, at - 1, called, from, names),
                    None => names.push((arg.id, at - 1, called)),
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

    /// Whether the value of `id` is or holds `target`. Follows closure
    /// captures only when `follow` is true (the binding may be invoked to
    /// produce a callee).
    fn binding_reaches_lambda(
        &self,
        id: BindId,
        target: LambdaId,
        follow: bool,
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
        let found = self.search(&v, target, follow, &mut LPooled::take(), &mut followed);
        if !matches!(found, Search::Held) {
            reads.append(followed)
        }
        !matches!(found, Search::NotHeld)
    }

    /// Look for `target` in `root` and what its references lead to, which is
    /// recorded in `followed`. Follows closure captures only when `follow` is
    /// true and the closure's return type may hold a function.
    fn search(
        &self,
        root: &Value,
        target: LambdaId,
        follow: bool,
        seen: &mut IntMap<usize, bool>,
        followed: &mut Reads,
    ) -> Search {
        let mut seen_binds: LPooled<IntMap<BindId, bool>> = LPooled::take();
        let mut vals: LPooled<Vec<(Value, bool, bool)>> = LPooled::take();
        vals.push((root.clone(), false, follow));
        while let Some((v, by_reference, follow)) = vals.pop() {
            let mut edges: LPooled<Vec<Edge<'_>>> = LPooled::take();
            v.edges(|e| edges.push(e));
            while let Some(e) = edges.pop() {
                let prev = seen.get(&e.id()).copied();
                if prev.is_some_and(|p| p >= follow) {
                    continue;
                }
                seen.insert(e.id(), prev.is_some_and(|p| p) || follow);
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
                    if follow
                        && !d.is_builtin()
                        && !d.is_collection()
                        && d.sig().rtype.may_hold_fn(&self.cx.env)
                    {
                        d.captured_ids(&mut |id| {
                            if self
                                .cx
                                .env
                                .by_id
                                .get(&id)
                                .is_some_and(|b| !b.typ.may_hold_fn(&self.cx.env))
                            {
                                return;
                            }
                            let child_follow = self.cx.bind_may_produce_fn(id);
                            let prev = seen_binds.get(&id).copied();
                            if prev.is_some_and(|p| p >= child_follow) {
                                return;
                            }
                            seen_binds
                                .insert(id, prev.is_some_and(|p| p) || child_follow);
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
                            seen_binds.insert(id, prev.is_some_and(|p| p) || follow);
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
        follow: bool,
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
        let mut seen: LPooled<IntMap<usize, bool>> = LPooled::take();
        composites.iter().any(|(id, v)| {
            let mut followed = Reads::default();
            match self.search(v, target, follow, &mut seen, &mut followed) {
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
