#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use ahash::AHashSet;
use anyhow::{Result, bail};
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, ExecCtx, LambdaId, Node, Refs, Scope, TagValue,
    effects::Effect,
    expr::ExprId,
    image::{self, ImageBuf},
    node::genn,
    rep,
    typ::{FnType, Type},
};
use graphix_derive::builtin;
use graphix_package_core::{Resident, bottom_of, seam_tick, seam_value, sort_by_key};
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

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum GroupInFlight {
    None,
    Sent,
    Resend,
}

#[derive(Debug)]
struct Group {
    queue: VecDeque<Value>,
    buf: SmallVec<[Value; 16]>,
    pred: genn::Callback,
    ready: bool,
    in_flight: GroupInFlight,
    out: Resident,
}

impl Group {
    fn with(pred: genn::Callback) -> Self {
        Self {
            queue: VecDeque::new(),
            buf: smallvec![],
            pred,
            ready: true,
            in_flight: GroupInFlight::None,
            out: Resident::phantom(),
        }
    }
}

impl BuiltIn for Group {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::array_group::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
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
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::array_group::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let pred = genn::Callback::image_decode(ctx, buf)?;
        if pred.args().len() != 2 {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::with(pred)))
    }
}

impl Apply for Group {
    /// The queue, the group being built and the wait for an answer
    /// exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.queue.is_empty()
            || !self.buf.is_empty()
            || !self.ready
            || self.in_flight != GroupInFlight::None
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.pred.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::array_group::index as a;
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        let x_tick = seam_tick(x).map(|tv| tv.value_cloned());
        let f = from[a::f].update(ctx);
        let f_tag = f.tag();
        if f_tag.is_bottom() {
            if self.in_flight == GroupInFlight::Sent {
                self.in_flight = GroupInFlight::Resend;
            }
            return self.out.ride_or(bottom_of([f_tag, x_tag]));
        }
        if let Some(v) = x_tick {
            self.queue.push_back(v);
        }
        if let Some(tv) = seam_value(f) {
            self.pred.feed_fn(ctx, tv.clone());
        }
        let landed =
            self.pred.args().iter().any(|id| ctx.event.variables.contains_key(id));
        match self.in_flight {
            GroupInFlight::None => (),
            GroupInFlight::Sent => {
                if landed {
                    self.in_flight = GroupInFlight::None;
                }
            }
            GroupInFlight::Resend => {
                self.in_flight = GroupInFlight::None;
                if !landed && let Some(v) = self.buf.last().cloned() {
                    let len = Value::I64(self.buf.len() as i64);
                    self.pred.feed_arg(ctx, 0, TagValue::fired(len));
                    self.pred.feed_arg(ctx, 1, TagValue::fired(v));
                }
            }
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
                    self.in_flight = GroupInFlight::Sent;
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
            None => self.out.ride_or(bottom_of([f_tag, x_tag])),
        }
    }

    fn typecheck0(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
    ) -> anyhow::Result<()> {
        self.pred.typecheck0(ctx)
    }

    fn refs(&self, refs: &mut Refs) {
        self.pred.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pred.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pred.sleep(ctx);
        if self.in_flight == GroupInFlight::Sent {
            self.in_flight = GroupInFlight::Resend;
        }
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.buf.clear();
        self.ready = true;
        self.in_flight = GroupInFlight::None;
        self.out.clear();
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

#[cfg(test)]
mod test {
    use anyhow::Result;
    use graphix_package_core::run;
    use netidx_value::Value;

    fn i64_groups(v: &Value) -> Option<Vec<Vec<i64>>> {
        let Value::Array(outer) = v else { return None };
        outer
            .iter()
            .map(|row| {
                let Value::Array(inner) = row else { return None };
                inner
                    .iter()
                    .map(|x| match x {
                        Value::I64(n) => Some(*n),
                        _ => None,
                    })
                    .collect()
            })
            .collect()
    }

    run!(
        group_sleep_keeps_in_flight_element,
        r#"{
            let ev = array::iter([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12]);
            let g = never();
            g <- select ev { 4 => true, _ => never() };
            let x = select ev { 1 => 1, 2 => 2, 3 => 3, _ => never() };
            let is_on = true;
            is_on <- select ev { 5 => false, 7 => true, _ => never() };
            let r = select is_on {
                true => array::group(x, |n, v| v ~ g),
                false => never()
            };
            array::group(r, |n, _| n == 3)
        }"#,
        |v: Result<&Value>| matches!(
            v.ok().and_then(i64_groups),
            Some(ref gs) if gs == &vec![vec![1], vec![2], vec![3]]
        )
    );

    run!(
        group_sleep_draining_backlog,
        r#"{
            let n = 0;
            n <- select n { x if x < 14 => x + 1, _ => never() };
            let gate: bool = never();
            gate <- select n { 3 => true, _ => never() };
            let awake = true;
            awake <- select n { 6 => false, _ => never() };
            awake <- select n { 8 => true, _ => never() };
            let r = select awake {
                true => array::group(n, |len, x| gate && (len == 2)),
                false => never()
            };
            array::group(r, |k, _| k == 6)
        }"#,
        |v: Result<&Value>| matches!(
            v.ok().and_then(i64_groups),
            Some(ref gs)
                if gs == &vec![
                    vec![0, 1],
                    vec![2, 3],
                    vec![4, 5],
                    vec![6, 9],
                    vec![10, 11],
                    vec![12, 13],
                ]
        )
    );

    run!(
        group_sleep_no_double_feed_already_delivered,
        r#"{
            let ev = array::iter([1, 2, 3, 4, 5, 6, 7, 8]);
            let g = never();
            g <- select ev { 5 => true, _ => never() };
            let x = select ev { 1 => 10, _ => never() };
            let is_on = true;
            is_on <- select ev { 2 => false, 4 => true, _ => never() };
            let seen = 0;
            let r = select is_on {
                true => array::group(x, |n, v| {
                    seen <- v ~ seen + 1;
                    g
                }),
                false => never()
            };
            (r, r ~ seen)
        }"#,
        |v: Result<&Value>| match v {
            Ok(Value::Array(tup)) => match &tup[..] {
                [Value::Array(a), Value::I64(1)] => {
                    a.len() == 1 && a[0] == Value::I64(10)
                }
                _ => false,
            },
            _ => false,
        }
    );

    #[test]
    fn group_image_decode_rejects_bad_arity() -> Result<()> {
        use super::Group;
        use graphix_compiler::{
            BuiltIn, Gc, Node, Scope,
            expr::{ExprId, parser::parse_fn_type},
            image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
            node::genn,
            rt::GXRt,
            typ::Type,
        };
        use netidx_core::pack::PackError;

        let mut src = GXRt::new_state()?;
        let fn1 = Gc::new(parse_fn_type("fn(n: i64) -> bool")?);
        let fn2 = Gc::new(parse_fn_type("fn(n: i64, x: i64) -> bool")?);
        let cb1 = genn::Callback::new(
            &mut src.cx,
            &Scope::root(),
            &fn1,
            &["n"],
            ExprId::new(),
        )?;
        let cb2 = genn::Callback::new(
            &mut src.cx,
            &Scope::root(),
            &fn2,
            &["n", "x"],
            ExprId::new(),
        )?;
        let decode_group =
            |cb: &genn::Callback, from_len: usize| -> Result<_, PackError> {
                let mut enc = ImageEncoder::new();
                let mut buf = ImageBuf::default();
                EncodeImage::with(&mut enc, || cb.image_encode(&mut buf))?;
                let body_len = buf.len();
                let counts = enc.counts();
                let offsets = enc.finish(&mut buf);
                let bytes = buf.freeze();
                let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
                let mut dst = GXRt::new_state().expect("state");
                let from: Vec<Node> = (0..from_len)
                    .map(|_| genn::constant(Value::Null, Type::Bottom))
                    .collect();
                let mut dec = shared.lock();
                DecodeImage::with(&mut dec, || {
                    let mut slice = &bytes[..body_len];
                    Group::image_decode(&mut dst.view(), &from, &mut slice)
                })
            };
        assert!(decode_group(&cb2, 2).is_ok());
        assert!(matches!(decode_group(&cb2, 1), Err(PackError::InvalidFormat)));
        assert!(matches!(decode_group(&cb1, 2), Err(PackError::InvalidFormat)));
        Ok(())
    }
}

graphix_derive::defpackage! {
    builtins => [
        array_concat,
        array_dedup,
        array_enumerate,
        array_zip,
        array_unzip,
        array_flatten,
        Group,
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
