use anyhow::Result;
use arcstr::{ArcStr, literal};

use chrono::{
    DateTime, Datelike, NaiveTime, Timelike, Utc,
    format::{Parsed, StrftimeItems, parse},
};
use compact_str::format_compact;
use graphix_compiler::{
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, Node, Rt, Scope, TagValue,
    effects::Effect,
    err,
    expr::ExprId,
    image::{self, ImageBuf},
    node::WakeBit,
    typ::FnType,
};
use graphix_derive::builtin;
use graphix_package_core::{seam_arg, seam_tick, seam_value};
use netidx::subscriber::Value;
use netidx_core::pack::{Pack, PackError};
use netidx_derive::IntoValue;
use poolshark::local::LPooled;
use std::{fmt::Write, time::Duration};

/// Emit the latest value after the inputs have been idle for the timeout.
#[derive(Debug)]
pub(crate) struct AfterIdle {
    /// The latest raw timeout value — re-cast when a delivery
    /// (re)arms the idle timer.
    timeout_v: Option<Value>,
    /// The latest value of the watched arg — the emission source when
    /// the timer fires, after the arg's delivery is gone.
    last_v: Option<Value>,
    id: Option<BindId>,
    /// A wait a sleep paused, which the next update resumes.
    slept: WakeBit,
    eid: ExprId,
    out: TagValue,
}

impl AfterIdle {
    fn with(timeout_v: Option<Value>, last_v: Option<Value>, eid: ExprId) -> Self {
        Self {
            timeout_v,
            last_v,
            id: None,
            slept: WakeBit::default(),
            eid,
            out: TagValue::phantom(),
        }
    }
}

impl<R: Rt> BuiltIn<R> for AfterIdle {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::sys_time_after_idle::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::with(None, None, top_id)))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let timeout_v = Pack::decode(buf)?;
        let last_v = Pack::decode(buf)?;
        let eid = ExprId::decode(buf)?;
        Ok(Box::new(Self::with(timeout_v, last_v, eid)))
    }
}

impl<R: Rt> Apply<R> for AfterIdle {
    /// `id` is an armed runtime timer.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.id.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.timeout_v.encode(buf)?;
        self.last_v.encode(buf)?;
        self.eid.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        use crate::sig::sys_time_after_idle::index as a;
        let resume = self.slept.take();
        let mut timeout_up = false;
        if let Some(tv) = seam_value(from[a::timeout].update(ctx)) {
            timeout_up = tv.is_fired();
            self.timeout_v = Some(tv.value_cloned());
        }
        let mut val_up = false;
        if let Some(tv) = seam_value(from[a::v].update(ctx)) {
            val_up = tv.is_fired();
            self.last_v = Some(tv.value_cloned());
        }
        if let Some(Value::Duration(dur)) = &self.timeout_v
            && (timeout_up || val_up || resume)
        {
            if let Some(old) = self.id.take() {
                ctx.release_var(old, self.eid);
            }
            let id = BindId::new();
            self.id = Some(id);
            ctx.ref_var(id, self.eid);
            ctx.rt.set_timer(id, **dur);
            return self.out.ride();
        }
        let res = self.id.and_then(|id| {
            if ctx.event.variables.contains_key(&id) {
                self.id = None;
                ctx.release_var(id, self.eid);
                self.last_v.clone()
            } else {
                None
            }
        });
        match res {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        if let Some(id) = self.id.take() {
            ctx.release_var(id, self.eid)
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.out = TagValue::phantom();
        if let Some(id) = self.id.take() {
            ctx.release_var(id, self.eid);
            self.slept.set();
        }
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.slept = WakeBit::default();
        self.timeout_v = None;
        self.last_v = None;
        self.out = TagValue::phantom();
    }
}

/// How many fires a timer's `repeat` asks for: `None` forever.
// CR claude for claude: [bug/low] fires refuses a negative repeat only for the integer
// variants. A negative or NaN f32, f64 or decimal goes to cast_to::<u64>, which yields
// 0, a run with no fires. So timer(d, -1.0) and a NaN repeat silently never fire,
// instead of returning the TimerError that time.gxi promises for an invalid repeat
// (timer(d, -1) does return it). Fix: refuse a float or decimal repeat that is negative
// or NaN here, before the cast. probe:
// design/review-2026-11-16/repro/sys-io-timer-float-repeat.gx (sys-io-06)
fn fires(repeat: &Value) -> Option<Option<u64>> {
    match repeat {
        Value::Bool(true) => Some(None),
        Value::Bool(false) => Some(Some(1)),
        Value::I8(n) if *n < 0 => None,
        Value::I16(n) if *n < 0 => None,
        Value::I32(n) | Value::Z32(n) if *n < 0 => None,
        Value::I64(n) | Value::Z64(n) if *n < 0 => None,
        v => v.clone().cast_to::<u64>().ok().map(Some),
    }
}

/// `timer(timeout, repeat)`: a run of fires starts whenever either
/// argument fires; a sleep pauses it and the wake resumes it.
#[derive(Debug)]
pub(crate) struct Timer {
    timeout: Option<Duration>,
    /// Fires left in this run, `None` forever.
    left: Option<u64>,
    id: Option<BindId>,
    /// A run a sleep paused, which the next update resumes.
    slept: WakeBit,
    eid: ExprId,
    out: TagValue,
}

impl<R: Rt> BuiltIn<R> for Timer {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::sys_time_timer::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::new(top_id)))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Self::new(ExprId::decode(buf)?)))
    }
}

impl Timer {
    fn new(eid: ExprId) -> Self {
        Self {
            timeout: None,
            left: None,
            id: None,
            slept: WakeBit::default(),
            eid,
            out: TagValue::phantom(),
        }
    }

    fn stop<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
        if let Some(id) = self.id.take() {
            ctx.release_var(id, self.eid);
        }
    }

    /// Arm the next fire of the run, if it has one.
    fn arm<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.stop(ctx);
        if let Some(dur) = self.timeout
            && self.left != Some(0)
        {
            let id = BindId::new();
            self.id = Some(id);
            ctx.ref_var(id, self.eid);
            ctx.rt.set_timer(id, dur);
        }
    }
}

impl<R: Rt> Apply<R> for Timer {
    /// A run exists only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.timeout.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.eid.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        if self.slept.take() {
            self.arm(ctx);
        }
        use crate::sig::sys_time_timer::index as a;
        let (timeout, timeout_fired) = seam_arg(ctx, &mut from[a::timeout]);
        let (repeat, repeat_fired) = seam_arg(ctx, &mut from[a::repeat]);
        if (timeout_fired || repeat_fired)
            && let (Some(Value::Duration(dur)), Some(repeat)) = (timeout, repeat)
        {
            match fires(&repeat) {
                Some(left) => {
                    self.timeout = Some(*dur);
                    self.left = left;
                    self.arm(ctx);
                }
                None => {
                    self.stop(ctx);
                    self.timeout = None;
                    return self.out.set(TagValue::fired(err!(
                        literal!("TimerError"),
                        "timer: repeat must be a bool or a number that is not negative"
                    )));
                }
            }
        }
        let fired =
            self.id.and_then(|id| ctx.event.variables.get(&id)).map(|t| t.value_cloned());
        match fired {
            Some(now) => {
                self.left = self.left.map(|n| n.saturating_sub(1));
                self.arm(ctx);
                self.out.set(TagValue::fired(now))
            }
            None => self.out.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.stop(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.out = TagValue::phantom();
        self.slept.set();
        self.stop(ctx)
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.slept = WakeBit::default();
        self.timeout = None;
        self.out = TagValue::phantom();
    }
}

#[derive(Debug)]
pub(crate) struct Now {
    out: TagValue,
}

impl Now {
    fn new() -> Self {
        Self { out: TagValue::phantom() }
    }
}

impl<R: Rt> BuiltIn<R> for Now {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::sys_time_now::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::new()))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Self::new()))
    }
}

impl<R: Rt> Apply<R> for Now {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        // CR claude for claude: [bug/medium] `now` keeps re-delivering its last reading
        // while its trigger is bottom: `seam_tick` gives `None` for a bottom and the
        // update falls to `self.out.ride()`. Every other builtin bottoms on a bottomed
        // argument (design/dense_delivery.md R3 and ruled delta 13; `count`,
        // `rand::pick`, every `CachedArgs` builtin). So `(n, now(10 / (n % 2)))` shows
        // a stale datetime at each even `n` where it should be bottom. `args::parse`'s
        // `Parse::update` has the same shape. Fix: check for bottom first, as
        // `Pick::update` does: `if tv.tag().is_bottom() { return
        // self.out.set_bottom(tv.tag().triggers()) }`. probe:
        // design/review-2026-11-16/repro/x-builtin-effects-now-rides-bottom.gx Also
        // reported as (x-node-contract-03). (x-builtin-effects-03)
        if seam_tick(from[crate::sig::sys_time_now::index::trigger].update(ctx)).is_some()
        {
            self.out.set(TagValue::fired(Value::from(Utc::now())))
        } else {
            self.out.ride()
        }
    }

    fn delete(&mut self, _ctx: &mut ExecCtx<'_, R>) {}

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {}
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum DurationError {
    DurationError(ArcStr),
}

// datetime ± duration saturates at the datetime range limits; duration −
// duration saturates at zero; duration + duration and scaling return
// catchable errors on overflow / negative / NaN.
#[builtin]
pub(crate) fn sys_time_add(t: DateTime<Utc>, d: Duration) -> DateTime<Utc> {
    match chrono::Duration::from_std(d).ok().and_then(|d| t.checked_add_signed(d)) {
        Some(t) => t,
        None => DateTime::<Utc>::MAX_UTC,
    }
}

#[builtin]
pub(crate) fn sys_time_sub(t: DateTime<Utc>, d: Duration) -> DateTime<Utc> {
    match chrono::Duration::from_std(d).ok().and_then(|d| t.checked_sub_signed(d)) {
        Some(t) => t,
        None => DateTime::<Utc>::MIN_UTC,
    }
}

#[builtin]
pub(crate) fn sys_time_add_dur(
    a: Duration,
    b: Duration,
) -> Result<Duration, DurationError> {
    a.checked_add(b)
        .ok_or_else(|| DurationError::DurationError(literal!("duration overflow")))
}

#[builtin]
pub(crate) fn sys_time_sub_dur(a: Duration, b: Duration) -> Duration {
    a.saturating_sub(b)
}

#[builtin]
pub(crate) fn sys_time_diff(later: DateTime<Utc>, earlier: DateTime<Utc>) -> Duration {
    (later - earlier).to_std().unwrap_or(Duration::ZERO)
}

#[builtin]
pub(crate) fn sys_time_scale(d: Duration, by: f64) -> Result<Duration, DurationError> {
    Duration::try_from_secs_f64(d.as_secs_f64() * by).map_err(|_| {
        DurationError::DurationError(literal!(
            "invalid duration scale (negative, NaN, or overflow)"
        ))
    })
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum TimeError {
    TimeError(ArcStr),
}

#[builtin]
pub(crate) fn sys_time_format(
    t: DateTime<Utc>,
    fmt: &ArcStr,
) -> Result<ArcStr, TimeError> {
    let mut out: LPooled<String> = LPooled::take();
    // an invalid format fails the write, and would panic `to_string`
    write!(out, "{}", t.format(fmt)).map_err(|_| {
        TimeError::TimeError(format_compact!("{fmt:?} is not a format").as_str().into())
    })?;
    Ok(out.as_str().into())
}

#[builtin]
pub(crate) fn sys_time_parse(
    fmt: &ArcStr,
    s: &ArcStr,
) -> Result<DateTime<Utc>, TimeError> {
    let mut parsed = Parsed::new();
    let read = parse(&mut parsed, s, StrftimeItems::new(fmt)).and_then(|()| {
        parsed
            .to_datetime()
            .map(|t| t.with_timezone(&Utc))
            .or_else(|_| parsed.to_naive_datetime_with_offset(0).map(|t| t.and_utc()))
            .or_else(|_| {
                parsed.to_naive_date().map(|d| d.and_time(NaiveTime::MIN).and_utc())
            })
    });
    read.map_err(|e| {
        TimeError::TimeError(
            format_compact!("could not read {s:?} as {fmt:?}: {e}").as_str().into(),
        )
    })
}

#[derive(Debug, Clone, Copy, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum Weekday {
    Mon,
    Tue,
    Wed,
    Thu,
    Fri,
    Sat,
    Sun,
}

impl From<chrono::Weekday> for Weekday {
    fn from(w: chrono::Weekday) -> Self {
        match w {
            chrono::Weekday::Mon => Self::Mon,
            chrono::Weekday::Tue => Self::Tue,
            chrono::Weekday::Wed => Self::Wed,
            chrono::Weekday::Thu => Self::Thu,
            chrono::Weekday::Fri => Self::Fri,
            chrono::Weekday::Sat => Self::Sat,
            chrono::Weekday::Sun => Self::Sun,
        }
    }
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct Parts {
    day: i64,
    hour: i64,
    minute: i64,
    month: i64,
    nanosecond: i64,
    second: i64,
    weekday: Weekday,
    year: i64,
}

#[builtin]
pub(crate) fn sys_time_parts(t: DateTime<Utc>) -> Parts {
    Parts {
        day: t.day() as i64,
        hour: t.hour() as i64,
        minute: t.minute() as i64,
        month: t.month() as i64,
        nanosecond: t.nanosecond() as i64,
        second: t.second() as i64,
        weekday: t.weekday().into(),
        year: t.year() as i64,
    }
}
