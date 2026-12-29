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
    is_block_component, is_fn_block,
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
            // XCR gemini for claude: [bug/high] When an escaped HOF closure's
            // defining `Lambda` node was deleted (e.g. from a shrunk
            // `array::map` slot or `fresh` block), `Lambda::delete` removes its
            // `LambdaId` from `ctx.lambda_defs`. `Calls::between` then gets
            // `def = None`, `made_in` cannot match `calls[0].body` for the
            // HOF's formal `body`, and `Calls::sources` marks `body(x)` as
            // `runtime_recursive = true` — deleting inner state on arm sleep
            // instead of pausing (`[1, 2, -1, -1, 1, 2, 3, 4]` instead of
            // `[1, 2, -1, -1, 3, 4, 5, 6]`). Carry `&LambdaDef` directly on
            // `ActiveCall` instead of looking up `ctx.lambda_defs`.
            // (rev1228g-35)
            // 2026-12-29 gemini: Pinned by
            // escaped_hof_from_deleted_slot_pauses_not_deletes.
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
                    // XCR gemini for claude: [bug/high] `Calls::sources` traces
                    // local bindings solely through `ctx.each_value_read`
                    // (`ctx.bind_reads`), which `record_bind_reads` omits for
                    // `&mut` writes (`ConnectDeref`, e.g. `let r = &mut f; *r
                    // <- once(x) ~ body`), `seq` step `is_step` bindings, and
                    // `catch(e)` bindings. Direct `f <- once(x) ~ body` gives
                    // `[1, 2, 3, -1, -1, 4, 5, 6, 7, 8]`, whereas `*r <-
                    // once(x) ~ body` misclassifies `f$(x)` as recursion and
                    // deletes inner state on sleep (`[1, 2, 3, -1, -1, 1, 2, 3,
                    // 4]`). Record `ConnectDeref` / `is_step` / `catch`
                    // dependencies in `record_bind_reads` (or fall back
                    // conservatively when a binding has an untracked writer).
                    // (rev1228g-36)
                    // 2026-12-29 gemini: Pinned by
                    // nested_hof_via_connect_deref_seq_step_and_catch_pauses_not_deletes.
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
        // XCR gemini for claude: [bug/high] `Calls::arguments` returns early for
        // `at == 0` before checking whether the matched `arg` has
        // `arg.stage.is_default()` (and `args_contain_lambda` scans all
        // `args.values()` without filtering out defaults). A recursive call
        // through a function's own omitted labeled default (`let mut show =
        // |#cb = step_fn, n, x| select n { 0 => count(x), _ => cb(x) };
        // step_fn <- |x| show(0, x)`) is therefore misclassified as a handed
        // nested use and cached in `NotRecursion`, leaking inner state across
        // shrinks (`[1, 2, 1, 3, 4]` instead of `[1, 2, 1, 1, 2]`). Inspect
        // `arg.stage.is_default()` at `at == 0` too, and skip default args in
        // `args_contain_lambda`. (rev1228g-37)
        // 2026-12-29 gemini: Pinned by
        // rec_through_omitted_labeled_default_deletes_unreached_depth.
        for (k, arg) in unsafe { &*(*self.calls[at].frame.0).args }.iter() {
            if key.as_ref().is_none_or(|key| key == k) {
                match &arg.node {
                    Some(n) if arg.stage.is_default() => self.names(n, at, from, names),
                    None if arg.stage.is_default() => (),
                    _ if at == 0 => from.argument = true,
                    Some(n) => self.names(n, at - 1, from, names),
                    None => names.push((arg.id, at - 1)),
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
        let found = self.search(&v, target, &mut LPooled::take(), &mut followed);
        if !matches!(found, Search::Held) {
            reads.append(followed)
        }
        !matches!(found, Search::NotHeld)
    }

    /// Look for `target` in `root` and what its references lead to, which is
    /// recorded in `followed`.
    fn search(
        &self,
        root: &Value,
        target: LambdaId,
        seen: &mut IntSet<usize>,
        followed: &mut Reads,
    ) -> Search {
        let mut seen_binds: LPooled<IntSet<BindId>> = LPooled::take();
        let mut vals: LPooled<Vec<(Value, bool)>> = LPooled::take();
        vals.push((root.clone(), false));
        while let Some((v, by_reference)) = vals.pop() {
            let mut edges: LPooled<Vec<Edge<'_>>> = LPooled::take();
            v.edges(|e| edges.push(e));
            while let Some(e) = edges.pop() {
                if !seen.insert(e.id()) {
                    continue;
                }
                #[cfg(test)]
                SEARCHED.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                let Some(abs) = e.as_abstract() else {
                    e.children(|c| edges.push(c));
                    continue;
                };
                // XCR gemini for claude: [bug/high] `Calls::is_visible` filters
                // out a sibling block's `let mut` captured by a closure `pick`,
                // and `ExecCtx::search` ignores a `LambdaDef`'s captured
                // bindings (`d.id != target`). When `pick` captures `let mut
                // own` and `set_own(inner)` later mutates `own <- inner`,
                // `NotRecursion` stays permanently valid (since `pick`'s
                // allocation never changed) and `search` still returns
                // `NotHeld`, leaking recursive depths across shrinks (`[1, 2,
                // -1, 3, 4, 5, -1, 6, 7]` instead of `[1, 2, -1, 3, 4, 5, -1,
                // 1, 2]`). Traverse captured bindings of `LambdaDef` in
                // `ExecCtx::search` and include them in `Reads` for
                // `NotRecursion`. (rev1228g-38)
                // 2026-12-29 gemini: Pinned by
                // rec_or_handed_through_closure_captured_mut_deletes_after_write.
                if let Some(d) = abs.downcast_ref::<LambdaDef>() {
                    if d.id == target {
                        return match by_reference {
                            true => Search::HeldByReference,
                            false => Search::Held,
                        };
                    }
                    if !d.is_builtin() && !d.is_collection() {
                        d.captured_ids(&mut |id| {
                            if !seen_binds.insert(id) {
                                return;
                            }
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
                            followed.values.push((id, self.read_as(id, v.as_ref())));
                            if let Some(v) = v {
                                vals.push((v, true));
                            } else if !self.var_written(id)
                                && let Some(fv) = self.cx.bind_to_lambda.get(&id)
                            {
                                vals.push((fv.clone(), true));
                            }
                        });
                    }
                } else if let Some(x) = abs.downcast_ref::<abstract_value::GxAbstract>() {
                    vals.push((x.payload.clone(), by_reference));
                } else {
                    let r = Value::Abstract(abs.clone());
                    let Some(cell) = reference::cell(&r) else { continue };
                    if reference::ref_type(&r)
                        .is_some_and(|(_, t)| !t.may_hold_fn(&self.cx.env))
                    {
                        continue;
                    }
                    let to = self.leads_to(cell);
                    followed.led.push((cell, to));
                    if let Some(id) = to
                        && seen_binds.insert(id)
                    {
                        let v = self.current_bind_value(id);
                        followed.values.push((id, self.read_as(id, v.as_ref())));
                        vals.extend(v.map(|v| (v, true)))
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
        let mut seen: LPooled<IntSet<usize>> = LPooled::take();
        composites.iter().any(|(id, v)| {
            let mut followed = Reads::default();
            match self.search(v, target, &mut seen, &mut followed) {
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
static SEARCHED: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

#[cfg(test)]
#[path = "reentry_test.rs"]
mod test;
