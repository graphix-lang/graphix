//! Where the calls between two activations of one function got the functions
//! they run, which tells a recursion from a nested use of a higher-order
//! function.

use super::{ExecCtx, FramePtr, type_may_hold_fn};
use crate::{
    BindId, LambdaId, Node, NodeView,
    env::{Bind, Binder, scope_is_under},
    expr::ModPath,
    fusion::for_each_node,
    is_block_component,
    node::{callsite::ArgKey, lambda::LambdaDef},
};
use netidx_core::path::Path;
use netidx_value::Value;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::SmallVec;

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
}

impl<'a> Calls<'a> {
    fn between(ctx: &'a ExecCtx<'_>, root: FramePtr, head: FramePtr) -> Self {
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
        let mut this = Self { ctx, calls };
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
    fn is_handed(&self, from: &Sources, lambda: LambdaId) -> bool {
        if !from.own || !from.handed {
            return from.handed;
        }
        let root_args = unsafe { &*(*self.calls[0].frame.0).args };
        !from.own_ids.iter().any(|id| self.ctx.binding_reaches_lambda(*id, lambda))
            && self.ctx.args_contain_lambda(root_args, lambda)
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
            if bind.is_some_and(|b| !type_may_hold_fn(&self.ctx.cx.env, &b.typ)) {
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
    // XCR claude for claude: [bug/medium] (rev1227-37) is still open when the function
    // is called by a local name. With `f: Any` holding `b`, `{ let h = b; h(n - 1, f)
    // }` gives 2 0 4 over depths 2, 0, 2, where `b(n - 1, f)` gives 2 0 3, as b30e3195f
    // does in both. Any name the caller does not capture is taken for a possible
    // argument, and a local alias is one. Follow the binding to what it reads. An older
    // neighbour, in `check_active_call_reentry`: the first rule never asks
    // `entered_via_arg`, so a nested higher-order function called through a function
    // variable starts its state over (the second probe's column `c` ends 1, 2 where 3,
    // 4 is right). probe:
    // design/review-2026-12-26/repro/rev1228-33-mutual-recursion-alias.gx,
    // rev1228-33-nested-hof-dynamic-wrapper.gx (rev1228-33)
    // 2026-12-28 claude: A re-entry is judged by where the function making the call
    // came from (ctx/reentry.rs): each callee expression between the two activations is
    // followed through lets, pattern bindings, writes, formals and their arguments, and
    // the call is a nested use only where it is written in a function the outer
    // activation was handed. Both rules of check_active_call_reentry ask it, and a
    // repeated edge marks one cycle, not the calls that led to it. Fail without it, in
    // all four modes:
    // lang::functions::rec_mutual_dynamic_by_another_name_deletes_unreached_depth,
    // nested_hof_over_a_function_variable_pauses_not_deletes,
    // rec_under_its_own_callback_leaves_the_caller_paused. A cycle not yet closed is
    // (fix27-d-03).
    /// Whether the call of `lambda` by `fnode` in the body of `head`, inside
    /// the activation `root` of `lambda`, is a nested use of it and not a
    /// recursion: it is written in a function `root` was handed.
    pub(super) fn is_nested_use(
        &self,
        root: FramePtr,
        head: FramePtr,
        lambda: LambdaId,
        fnode: &Node,
    ) -> bool {
        let calls = Calls::between(self, root, head);
        let mut from = calls.sources(fnode, calls.calls.len() - 1);
        from.own |= from.argument;
        calls.is_handed(&from, lambda)
    }
}
