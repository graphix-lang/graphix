#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use ahash::AHashSet;
use anyhow::{Result, bail};
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, ExecCtx, LambdaId, Node, Refs, Rt, Scope, TagValue,
    effects::Effect,
    expr::ExprId,
    image::{self, ImageBuf},
    node::genn,
    rep,
    typ::{FnType, Type},
};
use graphix_derive::builtin;
use graphix_package_core::{bottom_of, seam_tick, seam_value, sort_by_key};
use graphix_rt::GXRt;
use netidx::subscriber::Value;
use netidx_core::pack::PackError;
use netidx_derive::IntoValue;
use netidx_value::ValArray;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{collections::VecDeque, fmt::Debug};

/// The array of the `len` values `it` yields; `it` yields exactly `len`.
fn array_of(len: usize, it: impl Iterator<Item = Value>) -> ValArray {
    graphix_compiler::valarray_of(len, it)
}

/// The values of `vs` with every array spread into its elements, and how
/// many that is.
fn spread<'a>(
    vs: impl Iterator<Item = &'a Value> + Clone,
) -> (usize, impl Iterator<Item = Value>) {
    fn elems(v: &Value) -> &[Value] {
        match v {
            Value::Array(a) => &a[..],
            v => std::slice::from_ref(v),
        }
    }
    let len = vs.clone().map(|v| elems(v).len()).sum();
    (len, vs.flat_map(move |v| elems(v).iter().cloned()))
}

#[builtin]
fn array_concat(x: &Value, args: &[Value]) -> ValArray {
    let (len, it) = spread(std::iter::once(x).chain(args));
    array_of(len, it)
}

#[builtin]
fn array_push_back(a: &ValArray, args: &[Value]) -> ValArray {
    array_of(a.len() + args.len(), a.iter().chain(args).cloned())
}

#[builtin]
fn array_push_front(a: &ValArray, args: &[Value]) -> ValArray {
    array_of(a.len() + args.len(), args.iter().chain(a.iter()).cloned())
}

/// The last `#n` of the array's elements and the pushed values; a
/// negative size keeps none.
#[builtin]
fn array_window(n: i64, a: &ValArray, args: &[Value]) -> ValArray {
    let n = usize::try_from(n).unwrap_or(0);
    let total = a.len() + args.len();
    let skip = total.saturating_sub(n);
    array_of(total - skip, a.iter().chain(args).skip(skip).cloned())
}

#[builtin]
fn array_flatten(a: &[Value]) -> ValArray {
    let (len, it) = spread(a.iter());
    array_of(len, it)
}

#[builtin(cached, ordered(a))]
fn array_sort(dir: &Value, numeric: bool, a: &ValArray) -> Option<Value> {
    let mut sorted = sort_by_key(dir, numeric, a.iter().cloned(), |v| v)?;
    Some(Value::Array(ValArray::from_iter_exact(sorted.drain(..))))
}

/// `a` in the order of `keys`, the key of each at its index.
#[builtin(cached, ordered(keys))]
fn array_sort_keyed(
    dir: &Value,
    numeric: bool,
    keys: &ValArray,
    a: &ValArray,
) -> Option<Value> {
    if keys.len() != a.len() {
        return None;
    }
    let keyed = keys.iter().cloned().zip(a.iter().cloned());
    let mut sorted = sort_by_key(dir, numeric, keyed, |(k, _)| k)?;
    Some(Value::Array(array_of(sorted.len(), sorted.drain(..).map(|(_, row)| row))))
}

#[builtin(cached, ordered(a))]
fn array_dedup(a: &ValArray) -> ValArray {
    let mut seen: LPooled<AHashSet<Value>> = LPooled::take();
    let mut kept: LPooled<Vec<Value>> = LPooled::take();
    for v in a.iter() {
        if seen.insert(v.clone()) {
            kept.push(v.clone());
        }
    }
    ValArray::from_iter_exact(kept.drain(..))
}

#[builtin]
fn array_enumerate(a: &ValArray) -> ValArray {
    ValArray::from_iter_exact(
        a.iter().enumerate().map(|(i, v)| rep::tuple([Value::I64(i as i64), v.clone()])),
    )
}

#[builtin]
fn array_zip(a0: &ValArray, a1: &ValArray) -> ValArray {
    ValArray::from_iter_exact(
        a0.iter().zip(a1.iter()).map(|(v0, v1)| rep::tuple([v0.clone(), v1.clone()])),
    )
}

#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct Unzip(ValArray, ValArray);

#[builtin]
fn array_unzip(a: &ValArray) -> Unzip {
    let mut t0: LPooled<Vec<Value>> = LPooled::take();
    let mut t1: LPooled<Vec<Value>> = LPooled::take();
    for v in a {
        if let Some([v0, v1]) = rep::tuple_elems(v) {
            t0.push(v0.clone());
            t1.push(v1.clone());
        }
    }
    Unzip(
        ValArray::from_iter_exact(t0.drain(..)),
        ValArray::from_iter_exact(t1.drain(..)),
    )
}

#[derive(Debug)]
struct Group<R: Rt> {
    queue: VecDeque<Value>,
    buf: SmallVec<[Value; 16]>,
    pred: genn::Callback<R>,
    ready: bool,
    out: TagValue,
}

impl<R: Rt> Group<R> {
    fn with(pred: genn::Callback<R>) -> Self {
        Self {
            queue: VecDeque::new(),
            buf: smallvec![],
            pred,
            ready: true,
            out: TagValue::phantom(),
        }
    }
}

impl<R: Rt> BuiltIn<R> for Group<R> {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::array_group::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        use crate::sig::array_group::{ARITY, index as a};
        match from.len() {
            ARITY => {
                let scope = scope.append_block("fn", LambdaId::new().inner());
                let mftyp = match &resolved.unwrap_or(typ).args[a::f].typ {
                    Type::Fn(ft) => ft.clone(),
                    t => bail!("expected function not {t}"),
                };
                let pred = genn::Callback::new(ctx, &scope, &mftyp, &["n", "x"], top_id)?;
                Ok(Box::new(Self::with(pred)))
            }
            _ => bail!("expected two arguments"),
        }
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let pred = genn::Callback::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(pred)))
    }
}

impl<R: Rt> Apply<R> for Group<R> {
    /// The queue, the group being built and the wait for an answer
    /// exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.queue.is_empty() || !self.buf.is_empty() || !self.ready {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.pred.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        use crate::sig::array_group::index as a;
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        if let Some(tv) = seam_tick(x) {
            self.queue.push_back(tv.value_cloned());
        }
        if let Some(tv) = seam_value(from[a::f].update(ctx)) {
            self.pred.feed_fn(ctx, tv.clone());
        }
        if self.ready
            && let Some(v) = self.queue.pop_front()
        {
            self.ready = false;
            self.buf.push(v.clone());
            let len = Value::I64(self.buf.len() as i64);
            self.pred.feed_arg(ctx, 0, TagValue::fired(len));
            self.pred.feed_arg(ctx, 1, TagValue::fired(v));
        }
        let res = match seam_tick(self.pred.update(ctx)).map(|tv| tv.value_cloned()) {
            // only an element waiting is answered: f re-fired by what
            // else it reads answers nothing
            None => None,
            Some(_) if self.ready => None,
            Some(answer) => {
                self.ready = true;
                let group = match answer {
                    Value::Bool(true) => {
                        Some(Value::Array(ValArray::from_iter_exact(self.buf.drain(..))))
                    }
                    _ => None,
                };
                // what queued while f answered starts next cycle: what fired f
                // now would fire it again, and that is no answer for the next
                // element
                if let Some(v) = self.queue.pop_front() {
                    self.ready = false;
                    self.buf.push(v.clone());
                    ctx.rt
                        .set_var(self.pred.args()[0], Value::I64(self.buf.len() as i64));
                    ctx.rt.set_var(self.pred.args()[1], v);
                }
                group
            }
        };
        // a group of earlier elements delivers; a bottom input stands in
        // place of a ride
        match res {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => match bottom_of([x_tag]) {
                Some(bottom) => bottom,
                None => self.out.ride(),
            },
        }
    }

    fn typecheck0(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
    ) -> anyhow::Result<()> {
        self.pred.typecheck0(ctx)
    }

    fn refs(&self, refs: &mut Refs) {
        self.pred.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.pred.delete(ctx);
    }

    // CR claude for claude: [bug/medium] A sleep loses the element `update` sent to the
    // predicate through `set_var` for the next cycle. The delivery lands while the arm
    // sleeps and `ready` stays false. The woken predicate recomputes without firing, so
    // the group stalls until something else fires `f`, and that fire is then taken as
    // the answer for the lost element. Keep the sent `(len, x)` until the predicate's
    // argument ids are seen in the event, and send it again from the wake, as `Queue`
    // and `IterQ` do with `InFlight`. List `group` beside them in
    // design/sleep_and_wake.md. `queuefn`'s release has the same loss. probe:
    // design/review-2026-11-16/repro/x-node-contract-group-element-lost-at-sleep.gx
    // (x-node-contract-02)
    // CR claude for claude: [bug/high] Group never answers again when its arm sleeps
    // while it drains a backlog. The answer path feeds the next queued element to f
    // through ctx.rt.set_var on pred.args() for the next cycle. If the arm sleeps in
    // that cycle, the write lands on a sleeping call and the wake fires nothing, so
    // `ready` stays false forever and every later v piles into `queue` without bound.
    // Queue and IterQ take back what they sent at sleep and send it again from the wake
    // (design/async_sleep_outputs.md, State); Group should too. When !ready at sleep,
    // re-send buf's (len, last) through set_var at the first update after the wake, and
    // add group to that doc's audit table with a pin. probe:
    // design/review-2026-11-16/repro/collections-str-group-sleep-stuck.gx
    // (collections-str-01)
    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.pred.sleep(ctx);
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.queue.clear();
        self.buf.clear();
        self.ready = true;
        self.out = TagValue::phantom();
    }
}

/// An array's elements, in order.
#[derive(Debug)]
struct ArrayElems;

impl graphix_package_core::Elements for ArrayElems {
    const ITER: &str = crate::sig::array_iter::NAME;
    const ITERQ: &str = crate::sig::array_iterq::NAME;
    const ITER_SOURCE: usize = crate::sig::array_iter::index::a;
    const ITERQ_CLOCK: usize = crate::sig::array_iterq::index::clock;
    const ITERQ_SOURCE: usize = crate::sig::array_iterq::index::a;
    type Cursor = (usize, ValArray);

    fn cursor(v: Value) -> Option<Self::Cursor> {
        match v {
            Value::Array(a) if !a.is_empty() => Some((0, a)),
            _ => None,
        }
    }

    fn next((i, a): &mut Self::Cursor) -> Option<Value> {
        let v = a.get(*i)?.clone();
        *i += 1;
        Some(v)
    }
}

type Iter = graphix_package_core::Iter<ArrayElems>;
type IterQ = graphix_package_core::IterQ<ArrayElems>;

#[builtin]
fn array_rotate(n: i64, a: &ValArray) -> ValArray {
    let r = if a.is_empty() { 0 } else { n.rem_euclid(a.len() as i64) as usize };
    if r == 0 {
        return a.clone();
    }
    let p = a.len() - r;
    array_of(a.len(), a[p..].iter().chain(&a[..p]).cloned())
}

#[builtin]
fn array_reverse(a: &[Value]) -> ValArray {
    array_of(a.len(), a.iter().rev().cloned())
}

graphix_derive::defpackage! {
    builtins => [
        array_concat,
        array_dedup,
        array_enumerate,
        array_zip,
        array_unzip,
        array_flatten,
        Group as Group<GXRt<X>>,
        Iter,
        IterQ,
        array_push_back,
        array_push_front,
        array_sort,
        array_sort_keyed,
        array_window,
        array_rotate,
        array_reverse,
    ],
}
