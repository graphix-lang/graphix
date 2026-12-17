use super::{Arg, ArgKey};
use crate::{
    Apply, ApplyView, BindId, ExecCtx, Node, Notify, Refs, TagValue, View,
    branch::timed,
    cost::{ForkSite, Meter},
    node::{
        pattern::StructPatternNode,
        wake::{FreshFrame, TrackedFires},
    },
    prune::BoundaryRef,
};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// The bind ids a production feeds: one call argument's id, or a
/// formal's pattern ids.
pub(crate) enum Feeds<'a> {
    Id(BindId),
    Pattern(&'a StructPatternNode),
}

/// What updating a call's arguments left: whether one fired, whether
/// one moved ([`crate::Tag::moved`]), the productions a fresh bind
/// replays, and the argument ids published this cycle.
#[derive(Default)]
pub(super) struct ArgsOut {
    pub(super) fired: bool,
    pub(super) moved: bool,
    pub(super) prods: SmallVec<[(BindId, TagValue); 4]>,
    pub(super) set: Published,
}

/// The walk-pruning boundary around the body of the instance `f`.
pub(super) fn instance_boundary(f: &dyn Apply) -> Option<&BoundaryRef> {
    match f.view() {
        ApplyView::Lambda(l) => l.body_boundary(),
        ApplyView::BuiltIn(_) | ApplyView::Opaque => None,
    }
}

/// A bound instance asleep while its function is bottom. It resumes when
/// the same function returns, as a body does; a call a seq step issued is
/// caught up then, or makes up the birth it was due meanwhile.
#[derive(Debug)]
pub(super) struct Absent {
    /// For a call a seq step issued: the arguments that fired meanwhile,
    /// and the tracker of the inputs the instance captures.
    pub(super) step: Option<(SmallVec<[BindId; 2]>, TrackedFires)>,
    pub(super) unborn: Option<Unborn>,
}

/// A birth an instance was due while its function was bottom: the view
/// it was due (`Birth` or `Step`), and whether a seq step issued it as a
/// fresh frame ([`FreshFrame`]).
#[derive(Debug, Clone, Copy)]
pub(super) struct Unborn {
    pub(super) view: View,
    pub(super) frame: bool,
}

impl Absent {
    /// Dispatch `f` as the same function returns: the birth it was due,
    /// else a resume caught up.
    #[cold]
    #[inline(never)]
    pub(super) fn dispatch(
        self,
        ctx: &mut ExecCtx<'_>,
        f: &mut dyn Apply,
        from: &mut [Node],
    ) -> TagValue {
        match self.unborn {
            Some(Unborn { view, frame: true }) => {
                let frame = FreshFrame::open(ctx, |r| {
                    f.refs(r);
                    from.iter().for_each(|n| n.refs(r))
                });
                let tv = ctx.under(view, |ctx| f.update(ctx, from).clone());
                frame.close(ctx);
                tv
            }
            unborn => {
                let view = unborn.map_or(View::Wake, |u| u.view);
                self.wake(ctx, view, |ctx| f.update(ctx, from).clone())
            }
        }
    }

    /// Record this cycle's fires, for a call a seq step issued: the
    /// arguments published in `set`, and the captured inputs.
    pub(super) fn observe(
        &mut self,
        ctx: &ExecCtx<'_>,
        set: &Published,
        body: Option<&BoundaryRef>,
    ) {
        let Some((missed, captured)) = &mut self.step else { return };
        for id in set.iter() {
            let fired = ctx.event.variables.get(id).is_some_and(|tv| tv.tag().triggers());
            if fired && !missed.contains(id) {
                missed.push(*id);
            }
        }
        captured.observe(ctx);
        captured.observe_late(ctx, |_, b| BoundaryRef::held_by(body, b));
    }

    /// Run `update` under `view`: a body's resume, or, for a call a seq
    /// step issued, with one catch-up fire for each argument and captured
    /// input that fired unseen and is not delivered live this cycle, at
    /// its current value.
    fn wake<T>(
        self,
        ctx: &mut ExecCtx<'_>,
        view: View,
        update: impl FnOnce(&mut ExecCtx<'_>) -> T,
    ) -> T {
        let Some((missed, mut captured)) = self.step else {
            return ctx.under(view, |ctx| crate::node::wake::in_body(ctx, update));
        };
        let mut injected = crate::node::wake::Injected::new();
        for id in missed {
            crate::node::wake::inject(ctx, id, &mut injected);
        }
        let r = ctx.under(view, |ctx| captured.run(ctx, 0, update).0);
        TrackedFires::restore(ctx.event, injected);
        r
    }
}

/// Collect `fun`'s sorted free external (`refed - bound`) refs, reusing
/// inner `CallSite`s' cached sets via [`crate::node::wake::with_external_refs`].
pub(super) fn collect_callee_refs(fun: &dyn Apply) -> Box<[BindId]> {
    crate::node::wake::with_external_refs(|| {
        let mut inner = Refs::default();
        fun.refs(&mut inner);
        let mut ids: LPooled<Vec<BindId>> =
            inner.refed.difference(&inner.bound).copied().collect();
        ids.sort_unstable();
        ids.as_slice().into()
    })
}

/// Which quiet productions an update pass keeps for a bind to read.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Keep {
    Every,
    /// None: a rebind reads the given arguments from the store, and its
    /// defaults compile afresh.
    Stored,
    Nothing,
}

/// The argument ids a dispatch published on the overlay.
pub(super) type Published = SmallVec<[BindId; 4]>;

/// How an update pass treats its arguments.
#[derive(Clone, Copy)]
pub(super) struct Pass {
    pub(super) keep: Keep,
    pub(super) root: QuietAtRoot,
    pub(super) latch: bool,
}

/// Update `args` and publish each production on its argument's id into
/// `out`, in order or forked where the site's plan says.
#[inline(never)]
pub(super) fn update_args(
    ctx: &mut ExecCtx<'_>,
    args: &mut indexmap::map::Slice<ArgKey, Arg>,
    site: &mut ForkSite,
    pass: Pass,
) -> ArgsOut {
    let n = args.len();
    site.decide_siblings(ctx, n, args.values().filter_map(|a| a.node.as_ref()));
    let in_order = |c: &mut ExecCtx<'_>, p, m: Option<&mut Meter<'_>>| {
        update_args_in_order(c, p, m, pass)
    };
    crate::branch::fork_point(ctx, args, site, in_order, |mut a, b| {
        a.fired |= b.fired;
        a.moved |= b.moved;
        a.prods.extend(b.prods);
        a.set.extend(b.set);
        a
    })
}

pub(super) fn update_args_in_order(
    ctx: &mut ExecCtx<'_>,
    args: &mut indexmap::map::Slice<ArgKey, Arg>,
    mut meter: Option<&mut Meter<'_>>,
    pass: Pass,
) -> ArgsOut {
    let mut out = ArgsOut::default();
    let Pass { keep, root, latch } = pass;
    for (i, arg) in args.values_mut().enumerate() {
        let Some(node) = &mut arg.node else { continue };
        if !arg.stage.runs() {
            continue;
        }
        let tv = timed(&mut meter, i, || node.update(ctx));
        if latch {
            if tv.is_fired() {
                out.fired = true;
                if publish_production(ctx, Feeds::Id(arg.id), tv, QuietAtRoot::Skip) {
                    out.set.push(arg.id);
                }
            }
            continue;
        }
        let fired = tv.tag().triggers();
        out.fired |= fired;
        out.moved |= tv.tag().moved();
        let kept = match keep {
            Keep::Every => true,
            Keep::Stored | Keep::Nothing => false,
        };
        if kept && !fired {
            out.prods.push((arg.id, tv.clone()));
        }
        if publish_production(ctx, Feeds::Id(arg.id), tv, root) {
            out.set.push(arg.id);
        }
    }
    out
}

/// What a quiet production does; the store serves the value channel.
#[derive(Clone, Copy)]
pub(crate) enum QuietAtRoot {
    /// Nothing: the store already holds it.
    Skip,
    /// Stand it in the store: a wake refresh, a fresh formal's seed.
    Stand,
}

/// Publish `tv`, a production feeding `feeds`, to the readers of this
/// dispatch. A fire (a value or a fresh bottom) is delivered
/// ([`ExecCtx::deliver`]); a quiet one per `root`. Returns whether the
/// overlay was written.
pub(crate) fn publish_production(
    ctx: &mut ExecCtx<'_>,
    feeds: Feeds<'_>,
    tv: &TagValue,
    root: QuietAtRoot,
) -> bool {
    let tag = tv.tag();
    let bottom = tag.is_bottom();
    let fired = tag.triggers();
    // what a wake recomputed moved stands whatever the pass keeps
    let root = match root {
        QuietAtRoot::Skip if tag.moved() => QuietAtRoot::Stand,
        root => root,
    };
    if !fired && matches!(root, QuietAtRoot::Skip) {
        return false;
    }
    let born = ctx.event.born();
    let mut delivered = fired;
    let mut put = |id: BindId, v: Value| match (fired, root) {
        (true, _) => ctx.deliver(id, TagValue::tagged(v, tag), Notify::Walk),
        (false, QuietAtRoot::Skip) => (),
        (false, QuietAtRoot::Stand) => {
            if !born
                && ctx.var_written(id)
                && (ctx.event.variables.contains_key(&id)
                    || bottom
                    || ctx
                        .rt
                        .store_get(&id)
                        .is_some_and(|(old, _)| !old.tag().is_bottom()))
            {
                return;
            }
            if born && ctx.var_written(id) {
                let differs = ctx.rt.store_get(&id).is_some_and(|(old, _)| {
                    if bottom {
                        !old.tag().is_bottom()
                    } else {
                        old.tag().is_bottom() || old.with_value(|ov| ov != &v)
                    }
                });
                if differs {
                    delivered = true;
                    ctx.deliver(
                        id,
                        TagValue::tagged(v, tag.moved_if(true)),
                        Notify::Walk,
                    );
                    return;
                }
            }
            ctx.stand(id, TagValue::tagged(v, tag));
        }
    };
    match (feeds, bottom) {
        (Feeds::Id(id), true) => put(id, Value::Null),
        (Feeds::Id(id), false) => put(id, tv.value_cloned()),
        (Feeds::Pattern(pat), true) => pat.ids(&mut |id| put(id, Value::Null)),
        (Feeds::Pattern(pat), false) => {
            let v = tv.value_cloned();
            pat.bind(&v, &mut |id, v| put(id, v))
        }
    }
    delivered
}
