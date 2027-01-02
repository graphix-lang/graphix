#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use anyhow::{Context, Result, anyhow, bail};
use async_trait::async_trait;
use barchart::BarChartW;
use block::BlockW;
use calendar::CalendarW;
use chart::ChartW;
use crossterm::{
    ExecutableCommand,
    event::{
        DisableBracketedPaste, DisableFocusChange, DisableMouseCapture,
        EnableBracketedPaste, EnableFocusChange, EnableMouseCapture, Event, KeyCode,
        KeyModifiers,
    },
    terminal::{self, EnterAlternateScreen},
};
use futures::{SinkExt, StreamExt, channel::mpsc};
use gauge::GaugeW;
use graphix_compiler::{
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, Node, Scope, TagValue,
    effects::Effect,
    env::Env,
    errf,
    expr::{ExprId, ModPath},
    image::{self, ImageBuf},
    rep,
    rt::{CompExp, GXBatch, GXHandle, Ref, TRef, keep_equal},
    typ::FnType,
};
use graphix_package::{CustomDisplay, Ended, Stop};
use graphix_package_core::{
    CachedArgsAsync, CachedVals, EvalCachedAsync, ImageState, seam_tick,
};
use graphix_types::stack::{StackGuarded, ensure_sufficient};
use input_handler::{InputHandlerW, event_to_value};
use layout::LayoutW;
use line_gauge::LineGaugeW;
use list::ListW;
use log::error;
use netidx::publisher::{FromValue, Value};
use netidx_core::pack::{Pack, PackError};
use netidx_derive::{FromValue, IntoValue};
use paragraph::ParagraphW;
use parking_lot::Mutex;
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use ratatui::{
    DefaultTerminal, Frame,
    layout::{Alignment, Direction, Flex, Rect},
    style::{Color, Modifier, Style},
    symbols::Marker,
    text::{Line, Span, Text},
    widgets::{HighlightSpacing, TitlePosition},
};
use scrollbar::ScrollbarW;
use sparkline::SparklineW;
use std::{
    borrow::Cow,
    collections::VecDeque,
    fmt,
    future::Future,
    io,
    ops::ControlFlow,
    pin::{Pin, pin},
    sync::{
        LazyLock,
        atomic::{AtomicBool, Ordering},
        mpsc as std_mpsc,
    },
    thread,
    time::Duration,
};
use text::TextW;
use tokio::{
    select,
    sync::oneshot,
    task,
    time::{Interval, MissedTickBehavior, interval},
};
use triomphe::Arc;
use unicode_truncate::UnicodeTruncateStr;
use validate::{Byte, Index, Offset};

mod barchart;
mod block;
mod calendar;
mod canvas;
mod chart;
mod clip;
mod gauge;
mod input_handler;
mod layout;
mod line_gauge;
mod list;
mod overlay;
mod paragraph;
mod scrollbar;
mod sparkline;
mod table;
mod tabs;
mod text;
mod validate;

#[cfg(any(test, feature = "testing"))]
pub mod testing;

#[cfg(test)]
mod test;

/// A newtype over a ratatui enum, read from the bare variant tags in its
/// table.
macro_rules! tag_newtype {
    ($(#[$m:meta])* $name:ident($ty:ty), $what:literal, {
        $($tag:literal => $val:expr),+ $(,)?
    }) => {
        $(#[$m])*
        struct $name($ty);

        impl ::netidx::publisher::FromValue for $name {
            fn from_value(v: ::netidx::publisher::Value) -> ::anyhow::Result<Self> {
                Ok(Self(match ::graphix_compiler::rep::bare_tag(&v)? {
                    $($tag => $val,)+
                    s => ::anyhow::bail!(concat!("invalid ", $what, " {}"), s),
                }))
            }
        }
    };
}
use tag_newtype;

tag_newtype!(#[derive(Clone, Copy)] AlignmentV(Alignment), "alignment", {
    "Left" => Alignment::Left,
    "Right" => Alignment::Right,
    "Center" => Alignment::Center,
});

#[derive(Clone, Copy)]
struct ColorV(Color);

impl FromValue for ColorV {
    fn from_value(v: Value) -> Result<Self> {
        match rep::variant(&v) {
            Some((s, [])) => match s.as_str() {
                "Reset" => Ok(Self(Color::Reset)),
                "Black" => Ok(Self(Color::Black)),
                "Red" => Ok(Self(Color::Red)),
                "Green" => Ok(Self(Color::Green)),
                "Yellow" => Ok(Self(Color::Yellow)),
                "Blue" => Ok(Self(Color::Blue)),
                "Magenta" => Ok(Self(Color::Magenta)),
                "Cyan" => Ok(Self(Color::Cyan)),
                "Gray" => Ok(Self(Color::Gray)),
                "DarkGray" => Ok(Self(Color::DarkGray)),
                "LightRed" => Ok(Self(Color::LightRed)),
                "LightGreen" => Ok(Self(Color::LightGreen)),
                "LightYellow" => Ok(Self(Color::LightYellow)),
                "LightBlue" => Ok(Self(Color::LightBlue)),
                "LightMagenta" => Ok(Self(Color::LightMagenta)),
                "LightCyan" => Ok(Self(Color::LightCyan)),
                "White" => Ok(Self(Color::White)),
                s => bail!("invalid color name {s}"),
            },
            Some((s, [v])) => match s.as_str() {
                "Rgb" => {
                    #[derive(FromValue)]
                    #[value(shape = "graphix_compiler::rep::GraphixShape")]
                    struct Rgb {
                        b: Byte,
                        g: Byte,
                        r: Byte,
                    }
                    let Rgb { b, g, r } = v.clone().cast_to()?;
                    Ok(Self(Color::Rgb(r.0, g.0, b.0)))
                }
                "Indexed" => Ok(Self(Color::Indexed(v.clone().cast_to::<Byte>()?.0))),
                s => bail!("invalid color ({s} {})", graphix_compiler::typ::Naked(&v)),
            },
            _ => bail!("invalid color {}", graphix_compiler::typ::Naked(&v)),
        }
    }
}

#[derive(Clone, Copy)]
struct ModifierV(Modifier);

impl FromValue for ModifierV {
    fn from_value(v: Value) -> Result<Self> {
        let mut m = Modifier::empty();
        let modifiers = match &v {
            Value::Null => &[][..],
            v => &rep::array_elems(v).ok_or_else(|| {
                anyhow!("invalid modifiers {}", graphix_compiler::typ::Naked(v))
            })?[..],
        };
        for s in modifiers {
            match rep::bare_tag(s)? {
                "Bold" => m |= Modifier::BOLD,
                "Dim" => m |= Modifier::DIM,
                "Italic" => m |= Modifier::ITALIC,
                "Underlined" => m |= Modifier::UNDERLINED,
                "SlowBlink" => m |= Modifier::SLOW_BLINK,
                "RapidBlink" => m |= Modifier::RAPID_BLINK,
                "Reversed" => m |= Modifier::REVERSED,
                "Hidden" => m |= Modifier::HIDDEN,
                "CrossedOut" => m |= Modifier::CROSSED_OUT,
                s => bail!("invalid modifier {s}"),
            }
        }
        Ok(Self(m))
    }
}

#[derive(Debug, Clone, Copy)]
struct StyleV(Style);

impl FromValue for StyleV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            add_modifier: ModifierV,
            bg: Option<ColorV>,
            fg: Option<ColorV>,
            sub_modifier: ModifierV,
            underline_color: Option<ColorV>,
        }
        let Fields { add_modifier, bg, fg, sub_modifier, underline_color } =
            v.cast_to()?;
        Ok(Self(Style {
            fg: fg.map(|c| c.0),
            bg: bg.map(|c| c.0),
            underline_color: underline_color.map(|c| c.0),
            add_modifier: add_modifier.0,
            sub_modifier: sub_modifier.0,
        }))
    }
}

struct SpanV(Span<'static>);

impl FromValue for SpanV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            content: String,
            style: StyleV,
        }
        let Fields { content, style } = v.cast_to()?;
        Ok(Self(Span { content: Cow::Owned(content), style: style.0 }))
    }
}

#[derive(Debug, Clone)]
struct LineV(Line<'static>);

impl FromValue for LineV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            alignment: Option<AlignmentV>,
            spans: Value,
            style: StyleV,
        }
        let Fields { alignment, spans, style } = v.cast_to()?;
        let spans = match spans {
            Value::String(s) => vec![Span::raw(String::from(&*s))],
            v => v
                .clone()
                .cast_to::<Vec<SpanV>>()?
                .into_iter()
                .map(|s| s.0)
                .collect::<Vec<_>>(),
        };
        Ok(Self(Line { style: style.0, alignment: alignment.map(|a| a.0), spans }))
    }
}

struct LinesV(Vec<Line<'static>>);

impl FromValue for LinesV {
    fn from_value(v: Value) -> Result<Self> {
        match v {
            Value::String(s) => Ok(Self(Text::raw(String::from(s.as_str())).lines)),
            v => Ok(Self(v.cast_to::<Vec<LineV>>()?.into_iter().map(|l| l.0).collect())),
        }
    }
}

tag_newtype!(#[derive(Clone, Copy)] FlexV(Flex), "flex", {
    "Legacy" => Flex::Legacy,
    "Start" => Flex::Start,
    "End" => Flex::End,
    "Center" => Flex::Center,
    "SpaceBetween" => Flex::SpaceBetween,
    "SpaceEvenly" => Flex::SpaceEvenly,
    "SpaceAround" => Flex::SpaceAround,
});

/// A scroll in content lines (y) and chars (x).
#[derive(Debug, Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct ScrollV {
    x: Offset,
    y: Index,
}

/// A point, the Graphix tuple `(f64, f64)`.
#[derive(Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct PointV(f64, f64);

/// An axis range; one ratatui cannot scale onto the screen (a bound
/// that is not a number, or a span that overflows times the dots of the
/// widest screen) is read as the empty range, which draws nothing.
#[derive(Clone, Copy)]
struct BoundsV {
    max: f64,
    min: f64,
}

/// The most dots an axis can have: `u16::MAX` cells times four.
const MAX_AXIS_DOTS: f64 = 262144.;

impl FromValue for BoundsV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            max: f64,
            min: f64,
        }
        let Fields { max, min } = v.cast_to()?;
        if ((max - min) * MAX_AXIS_DOTS).is_finite() {
            Ok(Self { max, min })
        } else {
            log::warn!("bounds [{min}, {max}] cannot be scaled; drawing nothing");
            Ok(Self { max: 0., min: 0. })
        }
    }
}

tag_newtype!(#[derive(Clone, Copy)] TitlePositionV(TitlePosition), "position", {
    "Top" => TitlePosition::Top,
    "Bottom" => TitlePosition::Bottom,
});

tag_newtype!(#[derive(Clone, Copy)] DirectionV(Direction), "direction", {
    "Horizontal" => Direction::Horizontal,
    "Vertical" => Direction::Vertical,
});

tag_newtype!(#[derive(Clone)] HighlightSpacingV(HighlightSpacing), "highlight spacing", {
    "Always" => HighlightSpacing::Always,
    "Never" => HighlightSpacing::Never,
    "WhenSelected" => HighlightSpacing::WhenSelected,
});

#[derive(Clone, Copy, PartialEq, Eq, Default, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct SizeV {
    width: i64,
    height: i64,
}

impl From<Rect> for SizeV {
    fn from(r: Rect) -> Self {
        let s = r.as_size();
        Self::new(s.width, s.height)
    }
}

impl SizeV {
    fn new(width: u16, height: u16) -> Self {
        Self { width: width.into(), height: height.into() }
    }

    fn from_terminal() -> Result<Self> {
        let (width, height) = terminal::size()?;
        Ok(Self::new(width, height))
    }
}

tag_newtype!(#[derive(Clone, Copy)] MarkerV(Marker), "marker", {
    "Dot" => Marker::Dot,
    "Block" => Marker::Block,
    "Bar" => Marker::Bar,
    "Braille" => Marker::Braille,
    "HalfBlock" => Marker::HalfBlock,
    "Quadrant" => Marker::Quadrant,
    "Sextant" => Marker::Sextant,
    "Octant" => Marker::Octant,
});

fn into_borrowed_line<'a>(line: &'a Line<'static>) -> Line<'a> {
    let spans = line
        .spans
        .iter()
        .map(|s| {
            let content = match &s.content {
                Cow::Owned(s) => Cow::Borrowed(s.as_str()),
                Cow::Borrowed(s) => Cow::Borrowed(*s),
            };
            Span { content, style: s.style }
        })
        .collect();
    Line { alignment: line.alignment, style: line.style, spans }
}

/// `line` borrowed and cut to at most `width` columns: ratatui adds the
/// widths of some text (an axis title, a legend entry, a bar label) to
/// coordinates in u16, so text it measures that way is cut to its area.
fn into_borrowed_line_within<'a>(line: &'a Line<'static>, width: u16) -> Line<'a> {
    let mut room = usize::from(width);
    let spans = line
        .spans
        .iter()
        .map(|s| {
            let (content, w) = s.content.unicode_truncate(room);
            room -= w;
            Span { content: Cow::Borrowed(content), style: s.style }
        })
        .collect();
    Line { alignment: line.alignment, style: line.style, spans }
}

fn into_borrowed_lines<'a>(lines: &'a [Line<'static>]) -> Vec<Line<'a>> {
    lines.iter().map(|l| into_borrowed_line(l)).collect::<Vec<_>>()
}

#[async_trait]
trait TuiWidget {
    /// A terminal event, as the `tui::event` value; only routing widgets
    /// and input handlers take it.
    async fn handle_event(&mut self, _v: Value) -> Result<()> {
        Ok(())
    }
    /// Whether this widget or a descendant currently has an input event
    /// awaiting a handler answer.
    fn event_in_flight(&self) -> bool {
        false
    }
    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<PendingUpdate<'a>>;
    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()>;
}

type PendingUpdate<'a> = Option<Pin<Box<dyn Future<Output = Result<()>> + Send + 'a>>>;

async fn finish_update(pending: PendingUpdate<'_>) -> Result<()> {
    match pending {
        Some(future) => future.await,
        None => Ok(()),
    }
}

fn update_children<'a>(
    mut children: impl Iterator<Item = &'a mut TuiW> + Send + 'a,
    id: ExprId,
    v: &'a Value,
) -> Result<PendingUpdate<'a>> {
    while let Some(child) = children.next() {
        if let Some(pending) = child.handle_update(id, v)? {
            return Ok(Some(Box::pin(StackGuarded(async move {
                pending.await?;
                for child in children {
                    finish_update(child.handle_update(id, v)?).await?;
                }
                Ok(())
            }))));
        }
    }
    Ok(None)
}

/// A widget in a tree as deep as the program builds it: every walk into
/// one runs with a guaranteed stack.
struct TuiW(Box<dyn TuiWidget + Send + Sync + 'static>);

impl TuiW {
    fn new(w: impl TuiWidget + Send + Sync + 'static) -> Self {
        Self(Box::new(w))
    }

    async fn handle_event(&mut self, v: Value) -> Result<()> {
        StackGuarded(self.0.handle_event(v)).await
    }

    fn event_in_flight(&self) -> bool {
        ensure_sufficient(|| self.0.event_in_flight())
    }

    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<PendingUpdate<'a>> {
        ensure_sufficient(|| self.0.handle_update(id, v))
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        ensure_sufficient(|| self.0.draw(frame, rect))
    }
}

static BATCH_VALUES: LazyLock<Pool<Vec<Value>>> = LazyLock::new(|| Pool::new(32, 4096));

fn compile_list_in<T>(
    b: &mut GXBatch<'_>,
    v: Value,
    out: &mut Vec<(Value, T)>,
    mut compile: impl FnMut(&mut GXBatch<'_>, Value) -> Result<T>,
) -> Result<()> {
    let mut items: LPooled<Vec<Value>> = v.cast_to()?;
    out.reserve(items.len());
    for item in items.drain(..) {
        let compiled = compile(b, item.clone())?;
        out.push((item, compiled));
    }
    Ok(())
}

async fn reconcile_batch<T, F>(
    gx: &GXHandle,
    old: &mut Vec<(Value, T)>,
    mut items: LPooled<Vec<Value>>,
    mut compile: F,
) -> Result<()>
where
    T: Send + 'static,
    F: FnMut(&mut GXBatch<'_>, Value) -> Result<T> + Send + 'static,
{
    let mut kept =
        keep_equal(old.iter().enumerate().map(|(i, (v, _))| (v.clone(), i)), &items);
    let mut to_compile = BATCH_VALUES.take();
    for (v, k) in items.iter().zip(kept.iter()) {
        if k.is_none() {
            to_compile.push(v.clone());
        }
    }
    let mut fresh: Option<GPooled<Vec<T>>> = if to_compile.is_empty() {
        None
    } else {
        Some(
            gx.with_batch(move |b| {
                let mut out: GPooled<Vec<T>> = GPooled::take();
                out.reserve(to_compile.len());
                for v in to_compile.drain(..) {
                    out.push(compile(b, v)?);
                }
                Ok::<_, anyhow::Error>(out)
            })
            .await??,
        )
    };
    let mut fresh = fresh.iter_mut().flat_map(|v| v.drain(..));
    let mut slots: LPooled<Vec<Option<T>>> =
        old.drain(..).map(|(_, t)| Some(t)).collect();
    old.extend(items.drain(..).zip(kept.drain(..)).map(|(v, at)| {
        let t = match at {
            Some(i) => slots[i].take().expect("each kept item is used once"),
            None => fresh.next().expect("each fresh item has a result"),
        };
        (v, t)
    }));
    Ok(())
}

fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<TuiW> {
    ensure_sufficient(|| {
        let Some((s, [v])) = rep::variant(&source) else {
            bail!("invalid widget {source}")
        };
        let v = v.clone();
        match s.as_str() {
            "Text" => TextW::compile_in(b, v),
            "Paragraph" => ParagraphW::compile_in(b, v),
            "Block" => BlockW::compile_in(b, v),
            "Scrollbar" => ScrollbarW::compile_in(b, v),
            "Layout" => LayoutW::compile_in(b, v),
            "BarChart" => BarChartW::compile_in(b, v),
            "Chart" => ChartW::compile_in(b, v),
            "Sparkline" => SparklineW::compile_in(b, v),
            "LineGauge" => LineGaugeW::compile_in(b, v),
            "Calendar" => CalendarW::compile_in(b, v),
            "Table" => table::TableW::compile_in(b, v),
            "Gauge" => GaugeW::compile_in(b, v),
            "List" => ListW::compile_in(b, v),
            "Tabs" => tabs::TabsW::compile_in(b, v),
            "Canvas" => canvas::CanvasW::compile_in(b, v),
            "Overlay" => overlay::OverlayW::compile_in(b, v),
            "InputHandler" => InputHandlerW::compile_in(b, v),
            s => bail!("invalid widget type `{s}({})", graphix_compiler::typ::Naked(&v)),
        }
    })
}

async fn compile(gx: GXHandle, source: Value) -> Result<TuiW> {
    gx.with_batch(move |b| compile_in(b, source)).await?
}

struct EmptyW;

#[async_trait]
impl TuiWidget for EmptyW {
    fn handle_update<'a>(
        &'a mut self,
        _id: ExprId,
        _v: &'a Value,
    ) -> Result<PendingUpdate<'a>> {
        Ok(None)
    }

    fn draw(&mut self, _frame: &mut Frame, _rect: Rect) -> Result<()> {
        Ok(())
    }
}

/// A widget the struct field `name` refers to, rebuilt when the
/// reference changes.
struct ChildW {
    r: Ref,
    w: TuiW,
}

impl ChildW {
    fn compile_in(b: &mut GXBatch<'_>, v: &Value, name: &str) -> Result<Self> {
        let r = b.compile_field(v, name)?;
        let w = match r.last.clone() {
            Some(v) => compile_in(b, v).context("child")?,
            None => TuiW::new(EmptyW),
        };
        Ok(Self { r, w })
    }

    fn update<'a>(
        &'a mut self,
        gx: &'a GXHandle,
        id: ExprId,
        v: &'a Value,
    ) -> Result<PendingUpdate<'a>> {
        if id == self.r.id {
            if self.r.last.as_ref() != Some(v) {
                return Ok(Some(Box::pin(async move {
                    self.w = compile(gx.clone(), v.clone()).await.context("child")?;
                    self.r.last = Some(v.clone());
                    Ok(())
                })));
            }
            Ok(None)
        } else {
            self.w.handle_update(id, v)
        }
    }
}

/// Where a widget tells the program the size its content draws in: the
/// struct field `size`, written when the size changes.
struct SizeReport {
    r: Option<Ref>,
    last: Option<SizeV>,
}

impl SizeReport {
    fn compile_in(b: &mut GXBatch<'_>, v: &Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            size: Option<BindId>,
        }
        let Fields { size } = v.clone().cast_to().context("size output")?;
        let mut report = Self::none();
        report.retarget_in(b, size)?;
        Ok(report)
    }

    fn none() -> Self {
        Self { r: None, last: None }
    }

    fn bid(&self) -> Option<BindId> {
        self.r.as_ref().map(|r| r.bid)
    }

    /// Report to `size` from now on.
    fn retarget_in(&mut self, b: &mut GXBatch<'_>, size: Option<BindId>) -> Result<()> {
        if self.bid() != size {
            self.r = match size {
                Some(id) => Some(b.compile_ref(id)?),
                None => None,
            };
            self.last = None;
        }
        Ok(())
    }

    fn set_ref(&mut self, r: Option<Ref>) {
        self.r = r;
        self.last = None;
    }

    fn report(&mut self, rect: Rect) -> Result<()> {
        let size = SizeV::from(rect);
        if self.last != Some(size) {
            self.last = Some(size);
            if let Some(r) = &mut self.r {
                r.set_deref(size)?;
            }
        }
        Ok(())
    }
}

enum ToTui {
    Update(ExprId, Value),
    /// A cycle's updates are all in.
    Draw,
    Stop(oneshot::Sender<()>),
}

/// A request to suspend the display: it leaves the alternate screen and
/// raw mode and releases stdin, then answers with the resume signal the
/// requesting site holds while the terminal is its child's.
struct Suspend {
    ack: oneshot::Sender<Result<oneshot::Sender<()>>>,
}

enum StopState {
    /// Before any display has run or been declined: a startup `tui::exit`
    /// is held for the initial display.
    Initial,
    /// A `tui::exit` fired before the first display installed its stop.
    PendingInitial,
    /// A display is running.
    Running(Stop),
    /// No display is running (a display ended, or a non-TUI output was
    /// chosen). Exits from expressions created at or before `ended_at` are
    /// dropped; a newly compiled expression's own `top_id` is matched only
    /// against its own display's `root_id`.
    Inactive { ended_at: ExprId, pending: Option<ExprId> },
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SuspendGate {
    /// Startup before `output_chosen`, or a display is starting and has not
    /// taken `rx` yet: requests wait in the channel.
    Pending,
    /// A display holds `rx`.
    Active,
    /// No display is running: queued and new suspends are refused.
    Refused,
}

struct SuspendState {
    gate: SuspendGate,
    rx: Option<mpsc::UnboundedReceiver<Suspend>>,
}

impl SuspendState {
    fn drain_refused(&mut self) {
        if let Some(rx) = self.rx.as_mut() {
            while let Ok(Suspend { ack }) = rx.try_recv() {
                let _ = ack.send(Err(anyhow!("no terminal display is running")));
            }
        }
    }
}

/// What a program can ask of the running display, shared through
/// libstate: the stop signal (`tui::exit`, the stop keys), and the
/// suspend channel (`tui::suspend`). The receiver is parked here until
/// a display takes it, and handed back when that display ends.
struct TuiControlInner {
    stop: Mutex<StopState>,
    suspend_tx: mpsc::UnboundedSender<Suspend>,
    suspend: Mutex<SuspendState>,
}

#[derive(Clone)]
struct TuiControl(Arc<TuiControlInner>);

impl Default for TuiControl {
    fn default() -> Self {
        let (suspend_tx, suspend_rx) = mpsc::unbounded();
        TuiControl(Arc::new(TuiControlInner {
            stop: Mutex::new(StopState::Initial),
            suspend_tx,
            suspend: Mutex::new(SuspendState {
                gate: SuspendGate::Pending,
                rx: Some(suspend_rx),
            }),
        }))
    }
}

impl TuiControl {
    /// Refuse queued and future suspends without touching `stop`
    /// (used by headless test harnesses).
    fn refuse_suspends(&self) {
        let mut s = self.0.suspend.lock();
        s.gate = SuspendGate::Refused;
        s.drain_refused();
    }

    /// Whether a display will run: when none will, queued and later
    /// suspends are refused and any initial pending exit is dropped.
    fn displayed(&self, display: bool) {
        if display {
            let running = matches!(*self.0.stop.lock(), StopState::Running(_));
            if running {
                let mut s = self.0.suspend.lock();
                if s.gate == SuspendGate::Refused {
                    s.gate = SuspendGate::Pending;
                }
            }
            return;
        }
        self.refuse_suspends();
        let mut stop = self.0.stop.lock();
        if matches!(*stop, StopState::Initial | StopState::PendingInitial) {
            *stop = StopState::Inactive { ended_at: ExprId::new(), pending: None };
        }
    }

    fn request_exit(&self, top_id: ExprId) {
        let mut state = self.0.stop.lock();
        match std::mem::replace(
            &mut *state,
            StopState::Inactive { ended_at: ExprId::new(), pending: None },
        ) {
            StopState::Initial | StopState::PendingInitial => {
                *state = StopState::PendingInitial;
            }
            StopState::Running(stop) => {
                drop(state);
                self.refuse_suspends();
                let _ = stop.send(Ok(Ended::Requested));
            }
            StopState::Inactive { ended_at, mut pending } => {
                if top_id > ended_at {
                    pending = Some(top_id);
                }
                *state = StopState::Inactive { ended_at, pending };
            }
        }
    }

    fn install_stop(&self, root_id: Option<ExprId>, stop: Stop) {
        let mut state = self.0.stop.lock();
        let exit_now = match &*state {
            StopState::PendingInitial => true,
            StopState::Inactive { pending: Some(id), .. } => root_id == Some(*id),
            StopState::Initial | StopState::Running(_) | StopState::Inactive { .. } => {
                false
            }
        };
        if exit_now {
            *state = StopState::Inactive { ended_at: ExprId::new(), pending: None };
            drop(state);
            self.refuse_suspends();
            let _ = stop.send(Ok(Ended::Requested));
        } else {
            *state = StopState::Running(stop);
            drop(state);
            let mut s = self.0.suspend.lock();
            if s.gate == SuspendGate::Refused {
                s.gate = SuspendGate::Pending;
            }
        }
    }

    fn finish(&self, result: Result<Ended>) {
        let running = {
            let mut state = self.0.stop.lock();
            match std::mem::replace(
                &mut *state,
                StopState::Inactive { ended_at: ExprId::new(), pending: None },
            ) {
                StopState::Running(stop) => Some(stop),
                other => {
                    *state = other;
                    None
                }
            }
        };
        if let Some(stop) = running {
            self.refuse_suspends();
            let _ = stop.send(result);
        }
    }

    /// Enqueue a suspend request if a display is starting or running;
    /// otherwise return `Err` immediately so no request sits parked for a
    /// future display.
    fn request_suspend(&self, suspend: Suspend) -> Result<(), &'static str> {
        let s = self.0.suspend.lock();
        if s.gate == SuspendGate::Refused {
            return Err("no terminal display is running");
        }
        self.0
            .suspend_tx
            .unbounded_send(suspend)
            .map_err(|_| "the terminal display has ended")
    }

    fn display_ended(&self, rx: Option<mpsc::UnboundedReceiver<Suspend>>) {
        {
            let mut s = self.0.suspend.lock();
            s.rx = rx;
            s.gate = SuspendGate::Refused;
            s.drain_refused();
        }
        *self.0.stop.lock() =
            StopState::Inactive { ended_at: ExprId::new(), pending: None };
    }
}

impl fmt::Debug for TuiControl {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "TuiControl")
    }
}

fn fire<T>(slot: &Mutex<Option<oneshot::Sender<T>>>, v: T) {
    if let Some(tx) = slot.lock().take() {
        let _ = tx.send(v);
    }
}

/// `tui::suspend`: the display is suspended while the input is true.
/// The site holds the resume signal between the rising edge and the
/// falling one — or its own drop, so a program that goes away mid-child
/// still hands the display back.
#[derive(Debug, Default)]
struct SuspendEv {
    control: Option<TuiControl>,
    held: Arc<Mutex<Option<oneshot::Sender<()>>>>,
}

impl Drop for SuspendEv {
    fn drop(&mut self) {
        fire(&self.held, ())
    }
}

impl EvalCachedAsync for SuspendEv {
    type Args = (TuiControl, Arc<Mutex<Option<oneshot::Sender<()>>>>, bool);

    const NAME: &str = crate::sig::tui_suspend::NAME;

    fn attach(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.control.is_none() {
            self.control = Some(ctx.libstate.get_or_default::<TuiControl>().clone());
        }
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let suspended = cached.get::<bool>(crate::sig::tui_suspend::index::suspended)?;
        Some((self.control.clone()?, self.held.clone(), suspended))
    }

    fn eval(
        (control, held, suspended): Self::Args,
    ) -> impl Future<Output = Value> + Send {
        async move {
            if !suspended {
                fire(&held, ());
                return Value::Bool(false);
            }
            if held.lock().is_some() {
                return Value::Bool(true);
            }
            let (ack, done) = oneshot::channel();
            if let Err(msg) = control.request_suspend(Suspend { ack }) {
                return errf!("TerminalError", "{msg}");
            }
            match done.await {
                Ok(Ok(resume)) => {
                    *held.lock() = Some(resume);
                    Value::Bool(true)
                }
                Ok(Err(e)) => errf!("TerminalError", "{e:#}"),
                Err(_) => {
                    errf!("TerminalError", "the terminal display ended before suspending")
                }
            }
        }
    }
}

impl ImageState for SuspendEv {
    /// A held resume signal is a suspended display, which only a cycle
    /// can produce.
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.held.lock().is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        Ok(())
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, _buf: &mut &[u8]) -> Result<Self, PackError> {
        let mut this = Self::default();
        this.attach(ctx);
        Ok(this)
    }
}

type SuspendB = CachedArgsAsync<SuspendEv>;

#[derive(Debug)]
struct Exit {
    top_id: ExprId,
}

impl BuiltIn for Exit {
    const EFFECT: Effect = Effect::Io(None);
    const NAME: &str = crate::sig::tui_exit::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self { top_id }))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        _from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        Ok(Box::new(Self { top_id: ExprId::decode(buf)? }))
    }
}

impl Apply for Exit {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        if let Some(n) = from.get_mut(crate::sig::tui_exit::index::trigger)
            && seam_tick(n.update(ctx)).is_some()
        {
            ctx.libstate.get_or_default::<TuiControl>().request_exit(self.top_id);
        }
        TagValue::phantom_ref()
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}
}

struct Tui {
    to: mpsc::Sender<ToTui>,
}

impl Tui {
    fn start(gx: &GXHandle, env: Env, root: CompExp, stop: Stop) -> Self {
        let gx = gx.clone();
        let (to_tx, to_rx) = mpsc::channel(3);
        let root_id = root.id;
        task::spawn(async move {
            let control = gx
                .with_ctx(move |ctx| {
                    let control = ctx.libstate.get_or_default::<TuiControl>().clone();
                    control.install_stop(Some(root_id), stop);
                    control
                })
                .await;
            let control = match control {
                Ok(control) => control,
                Err(e) => return error!("tui: no runtime to display for {e:?}"),
            };
            let display = task::spawn({
                let control = control.clone();
                async move { run(gx, env, root, to_rx, &control).await }
            });
            let r = match display.await {
                Ok(r) => r,
                Err(e) => Err(anyhow!("the display failed: {e}")),
            };
            if let Err(e) = r {
                control.finish(Err(e))
            }
        });
        Self { to: to_tx }
    }

    async fn clear(&mut self) {
        let (tx, rx) = oneshot::channel();
        let _ = self.to.send(ToTui::Stop(tx)).await;
        let _ = rx.await;
    }

    async fn send(&mut self, m: ToTui) {
        if let Err(_) = self.to.send(m).await {
            error!("could not send to the display because its task died")
        }
    }
}

/// The keys that stop the display instead of reaching the program:
/// Ctrl-C leaves it, Ctrl-\ interrupts the runtime. A terminal sends
/// Ctrl-\ as its control code, which reads as Ctrl-4.
fn stop_key(e: &Event) -> Option<Ended> {
    let e = e.as_key_press_event()?;
    if e.modifiers != KeyModifiers::CONTROL {
        return None;
    }
    match e.code {
        KeyCode::Char('c') => Some(Ended::Left),
        KeyCode::Char('\\' | '4') => Some(Ended::Interrupted),
        _ => None,
    }
}

fn get_id(env: &Env, name: &ModPath) -> Result<BindId> {
    Ok(env
        .lookup_bind(&ModPath::root(), name)?
        .ok_or_else(|| anyhow!("could not find {name}"))?
        .1
        .id)
}

fn set_mouse(enable: bool) {
    set_mouse_to(&mut io::stdout(), enable)
}

fn set_mouse_to(stdout: &mut impl io::Write, enable: bool) {
    if enable {
        if let Err(e) = stdout.execute(EnableMouseCapture) {
            error!("could not enable mouse capture {e:?}")
        }
    } else {
        if let Err(e) = stdout.execute(DisableMouseCapture) {
            error!("could not disable mouse capture {e:?}")
        }
    }
}

/// The terminal events [`Screen`] may hold waiting while an input handler
/// has one in flight: past this a new event is dropped, so a handler that
/// falls behind loses input, not memory.
const MAX_QUEUED: usize = 256;

/// The widget tree a display shows and the way the program's input
/// reaches it; the display and the test harness drive it alike.
pub(crate) struct Screen {
    gx: GXHandle,
    root_id: ExprId,
    root: TuiW,
    source: Option<Value>,
    size: BindId,
    event: BindId,
    /// Undelivered terminal events held above the widget tree so a tree
    /// rebuild does not lose type-ahead; the next event is dispatched once
    /// no handler in the tree has one in flight.
    queued: VecDeque<Value>,
}

impl Screen {
    pub(crate) fn new(gx: GXHandle, env: &Env, root_id: ExprId) -> Result<Self> {
        Ok(Self {
            gx,
            root_id,
            root: TuiW::new(EmptyW),
            source: None,
            size: get_id(env, &["tui", "size"].into())?,
            event: get_id(env, &["tui", "event"].into())?,
            queued: VecDeque::new(),
        })
    }

    /// Dispatch queued events one at a time whenever no handler in the
    /// tree has one in flight.
    async fn dispatch_next(&mut self) -> Result<()> {
        while !self.root.event_in_flight()
            && let Some(v) = self.queued.pop_front()
        {
            self.gx.set(self.event, v.clone())?;
            self.root.handle_event(v).await?;
        }
        Ok(())
    }

    /// A value of the program: the root rebuilds the tree, anything else
    /// goes to the widgets. Rebuilding a tree drops any in-flight event in
    /// the replaced subtree and dispatches the next queued event.
    pub(crate) async fn update(&mut self, id: ExprId, v: Value) -> Result<()> {
        if id == self.root_id {
            if self.source.as_ref() != Some(&v) {
                self.root = compile(self.gx.clone(), v.clone())
                    .await
                    .context("invalid widget specification")?;
                self.source = Some(v);
            }
        } else {
            finish_update(self.root.handle_update(id, &v)?).await?;
        }
        self.dispatch_next().await
    }

    pub(crate) fn resize(&self, size: SizeV) -> Result<()> {
        self.gx.set(self.size, size)
    }

    /// A terminal event, queued above the widget tree and dispatched through
    /// `tui::event` and the widgets once no handler has one in flight; a
    /// stop key stops the display instead.
    pub(crate) async fn event(&mut self, e: &Event) -> Result<ControlFlow<Ended>> {
        if let Some(stop) = stop_key(e) {
            return Ok(ControlFlow::Break(stop));
        }
        if let Event::Resize(width, height) = e {
            self.resize(SizeV::new(*width, *height))?
        }
        let v = event_to_value(e);
        if self.queued.len() < MAX_QUEUED {
            self.queued.push_back(v);
        } else {
            log::debug!("the input queue is full; dropped {v}")
        }
        self.dispatch_next().await?;
        Ok(ControlFlow::Continue(()))
    }

    pub(crate) fn draw(&mut self, frame: &mut Frame) -> Result<()> {
        self.root.draw(frame, frame.area())
    }
}

fn take_terminal_modes(out: &mut impl io::Write) -> Result<()> {
    out.execute(EnterAlternateScreen)?
        .execute(EnableBracketedPaste)?
        .execute(EnableFocusChange)?;
    Ok(())
}

/// Give the terminal back: what `Live` took, whatever was enabled.
fn give_back_terminal() {
    let mut out = io::stdout();
    let _ = out.execute(DisableBracketedPaste);
    set_mouse(false);
    let _ = out.execute(DisableFocusChange);
    let _ = out.execute(crossterm::cursor::Show);
    ratatui::restore();
}

static TERMINAL_ACTIVE: AtomicBool = AtomicBool::new(false);
static TERMINAL_INTERRUPTED: AtomicBool = AtomicBool::new(false);

struct GiveBack;

impl Drop for GiveBack {
    fn drop(&mut self) {
        TERMINAL_ACTIVE.store(false, Ordering::Release);
        give_back_terminal();
        TERMINAL_INTERRUPTED.store(false, Ordering::Release);
    }
}

/// The terminal's events while a display holds it, read on a thread of
/// their own. Every poll of crossterm's event reader is bounded, so the
/// thread sees its stop within `POLL`, and dropping this waits for it: no
/// reader of the display's is left to take what the next reader of the
/// terminal (the line editor) is owed. Never crossterm's `EventStream`
/// (UPSTREAM.md).
struct Events {
    rx: mpsc::UnboundedReceiver<io::Result<Event>>,
    stop: Arc<AtomicBool>,
    stopped: std_mpsc::Receiver<()>,
}

impl Events {
    /// How long one poll holds crossterm's event reader.
    const POLL: Duration = Duration::from_millis(50);
    /// How long a drop waits for the thread, which only a terminal crossterm
    /// cannot read (one that went away) keeps longer than `POLL`.
    const STOP_WAIT: Duration = Duration::from_secs(1);

    fn start() -> Result<Self> {
        let (tx, rx) = mpsc::unbounded();
        let stop = Arc::new(AtomicBool::new(false));
        let (done, stopped) = std_mpsc::channel::<()>();
        let stopping = stop.clone();
        thread::Builder::new()
            .name("tui-events".into())
            .spawn(move || {
                let _done = done;
                while !stopping.load(Ordering::Acquire) {
                    let event = match crossterm::event::poll(Self::POLL) {
                        Ok(false) => continue,
                        // an event found after the stop is the next reader's
                        Ok(true) if stopping.load(Ordering::Acquire) => break,
                        Ok(true) => crossterm::event::read(),
                        Err(e) => Err(e),
                    };
                    let failed = event.is_err();
                    if tx.unbounded_send(event).is_err() || failed {
                        break;
                    }
                }
            })
            .context("start the terminal's event reader")?;
        Ok(Self { rx, stop, stopped })
    }

    async fn next(&mut self) -> io::Result<Event> {
        match self.rx.next().await {
            Some(event) => event,
            None => Err(io::Error::other("the terminal's event reader stopped")),
        }
    }
}

impl Drop for Events {
    fn drop(&mut self) {
        self.stop.store(true, Ordering::Release);
        let _ = self.stopped.recv_timeout(Self::STOP_WAIT);
    }
}

/// The terminal while the display holds it: raw mode, the alternate
/// screen, bracketed paste and its events. Dropping it gives all of that
/// back, the event reader first.
struct Live {
    events: Events,
    terminal: DefaultTerminal,
    _give_back: GiveBack,
}

impl Live {
    fn take(mouse: bool) -> Result<Self> {
        static HOOK: std::sync::Once = std::sync::Once::new();
        HOOK.call_once(|| {
            let prev = std::panic::take_hook();
            std::panic::set_hook(Box::new(move |info| {
                if TERMINAL_ACTIVE.load(Ordering::Acquire) {
                    give_back_terminal();
                    TERMINAL_INTERRUPTED.store(true, Ordering::Release);
                }
                prev(info)
            }))
        });
        terminal::enable_raw_mode().context("raw mode")?;
        let give_back = GiveBack;
        TERMINAL_INTERRUPTED.store(false, Ordering::Release);
        TERMINAL_ACTIVE.store(true, Ordering::Release);
        let mut out = io::stdout();
        take_terminal_modes(&mut out)?;
        if mouse {
            set_mouse(true)
        }
        let terminal = ratatui::Terminal::new(ratatui::backend::CrosstermBackend::new(
            io::stdout(),
        ))?;
        Ok(Self { events: Events::start()?, terminal, _give_back: give_back })
    }

    fn recover(&mut self, mouse: bool) -> Result<bool> {
        if !TERMINAL_INTERRUPTED.swap(false, Ordering::AcqRel) {
            return Ok(false);
        }
        terminal::enable_raw_mode().context("recover raw mode")?;
        take_terminal_modes(&mut io::stdout())?;
        set_mouse(mouse);
        self.terminal.resize(self.terminal.size()?.into())?;
        Ok(true)
    }
}

enum Term {
    Live(Live),
    /// Given to a child until the signal resumes it.
    Suspended(oneshot::Receiver<()>),
}

impl Term {
    /// The next terminal event, or `None` when a suspension ends.
    async fn next(&mut self) -> Option<io::Result<Event>> {
        match self {
            Term::Live(live) => Some(live.events.next().await),
            Term::Suspended(rx) => {
                let _ = rx.await;
                None
            }
        }
    }

    /// Run `work` to its end while reading the terminal, so a stop key is
    /// read even while the work waits on a busy runtime; when one was,
    /// the work is dropped. Other events wait in `pending`.
    async fn reading<T>(
        &mut self,
        work: impl Future<Output = T>,
        liveness: &mut Interval,
        pending: &mut VecDeque<Event>,
    ) -> Result<ControlFlow<Ended, T>> {
        let Term::Live(live) = self else { return Ok(ControlFlow::Continue(work.await)) };
        let mut work = pin!(work);
        loop {
            select! {
                r = &mut work => break Ok(ControlFlow::Continue(r)),
                _ = liveness.tick() => terminal_connected()?,
                e = live.events.next() => match e {
                    Ok(e) => match stop_key(&e) {
                        Some(stop) => break Ok(ControlFlow::Break(stop)),
                        None => pending.push_back(e),
                    },
                    Err(e) => bail!("reading the terminal: {e}"),
                },
            }
        }
    }
}

struct SuspendReceiver<'a> {
    control: &'a TuiControl,
    rx: Option<mpsc::UnboundedReceiver<Suspend>>,
}

impl<'a> SuspendReceiver<'a> {
    fn take(control: &'a TuiControl) -> Result<Self> {
        let mut s = control.0.suspend.lock();
        let rx = s.rx.take().context("a display is already running")?;
        s.gate = SuspendGate::Active;
        Ok(Self { control, rx: Some(rx) })
    }
}

impl Drop for SuspendReceiver<'_> {
    fn drop(&mut self) {
        self.control.display_ended(self.rx.take());
    }
}

async fn run(
    gx: GXHandle,
    env: Env,
    root_exp: CompExp,
    to_rx: mpsc::Receiver<ToTui>,
    control: &TuiControl,
) -> Result<()> {
    let mut receiver = SuspendReceiver::take(control)?;
    let notify =
        display(gx, env, root_exp, to_rx, control, receiver.rx.as_mut().unwrap()).await;
    drop(receiver);
    let _ = notify?.send(());
    Ok(())
}

/// Whether the terminal is still there. Crossterm's event reader retries
/// a dead terminal's error forever and reports nothing, so a PTY that
/// went away (ssh, tmux) is seen only by asking. `terminal::size` cannot
/// ask on unix: it falls back to `tput`, which answers without a terminal.
fn terminal_connected() -> Result<()> {
    #[cfg(unix)]
    let r = terminal::window_size().map(|_| ());
    #[cfg(not(unix))]
    let r = terminal::size().map(|_| ());
    r.context("the terminal went away")
}

/// Draw and serve events until told to stop, leaving the terminal
/// restored; the value is who to tell that it is. A frame is drawn once
/// a cycle's updates are all in, never in the middle of one.
async fn display(
    gx: GXHandle,
    env: Env,
    root_exp: CompExp,
    mut to_rx: mpsc::Receiver<ToTui>,
    control: &TuiControl,
    suspend_rx: &mut mpsc::UnboundedReceiver<Suspend>,
) -> Result<oneshot::Sender<()>> {
    let mut screen = Screen::new(gx.clone(), &env, root_exp.id)?;
    let mouse_id = get_id(&env, &["tui", "mouse"].into())?;
    let (mut mouse_ref, mut mouse) = gx
        .with_batch(move |b| {
            let mouse_ref: TRef<BindId> = TRef::new(b.compile_ref(mouse_id)?)?;
            let mouse: Option<TRef<bool>> = match mouse_ref.t {
                Some(id) => Some(TRef::new(b.compile_ref(id)?)?),
                None => None,
            };
            Ok::<_, anyhow::Error>((mouse_ref, mouse))
        })
        .await??;
    let mouse_on = |m: &Option<TRef<bool>>| m.as_ref().is_some_and(|m| m.t == Some(true));
    let mut term = Term::Live(Live::take(mouse_on(&mouse))?);
    screen.resize(SizeV::from_terminal()?)?;
    let mut dirty = true;
    // an update arrived since the last batch ended
    let mut updated = false;
    let mut liveness = interval(Duration::from_secs(1));
    liveness.set_missed_tick_behavior(MissedTickBehavior::Skip);
    let mut pending = VecDeque::new();
    loop {
        if let Term::Live(live) = &mut term {
            dirty |= live.recover(mouse_on(&mouse))?;
        }
        if let Term::Live(live) = &mut term
            && std::mem::take(&mut dirty)
        {
            live.terminal.draw(|f| {
                if let Err(e) = screen.draw(f) {
                    error!(
                        target: graphix_compiler::FAILURE_TARGET,
                        "error drawing {e:?}"
                    )
                }
            })?;
        }
        if let Some(e) = pending.pop_front() {
            dirty |= matches!(e, Event::Resize(..));
            match term.reading(screen.event(&e), &mut liveness, &mut pending).await? {
                ControlFlow::Continue(Ok(ControlFlow::Continue(()))) => (),
                ControlFlow::Continue(Ok(ControlFlow::Break(stop)))
                | ControlFlow::Break(stop) => control.finish(Ok(stop)),
                ControlFlow::Continue(Err(e)) => error!(
                    target: graphix_compiler::FAILURE_TARGET,
                    "error handling event {e:?}"
                ),
            }
            continue;
        }
        select! {
            _ = liveness.tick() => terminal_connected()?,
            m = to_rx.next() => match m {
                None => break Ok(oneshot::channel().0),
                Some(ToTui::Stop(tx)) => break Ok(tx),
                Some(ToTui::Draw) => dirty |= std::mem::take(&mut updated),
                Some(ToTui::Update(id, v)) => {
                    updated = true;
                    if let Ok(Some(target)) = mouse_ref.update_changed(id, &v) {
                        let next = TRef::new(gx.compile_ref(*target).await?)?;
                        if let Term::Live(_) = term
                            && let Some(v) = next.t
                        {
                            set_mouse(v)
                        }
                        mouse = Some(next);
                    } else if let Some(m) = &mut mouse
                        && let Ok(Some(v)) = m.update_changed(id, &v)
                        && let Term::Live(_) = term
                    {
                        set_mouse(*v)
                    }
                    match term.reading(screen.update(id, v), &mut liveness, &mut pending).await? {
                        ControlFlow::Continue(Ok(())) => (),
                        ControlFlow::Continue(Err(e)) => {
                            error!(
                                target: graphix_compiler::FAILURE_TARGET,
                                "error handling update {e:?}"
                            );
                            if screen.source.is_none() {
                                control.finish(Err(e));
                            }
                        }
                        ControlFlow::Break(stop) => control.finish(Ok(stop)),
                    }
                },
            },
            s = suspend_rx.next() => if let Some(Suspend { ack }) = s {
                if let Term::Suspended(_) = term {
                    let _ = ack.send(Err(anyhow!("the display is already suspended")));
                } else {
                    let (resume_tx, resume_rx) = oneshot::channel();
                    term = Term::Suspended(resume_rx);
                    let _ = ack.send(Ok(resume_tx));
                }
            },
            t = term.next() => match t {
                None => {
                    term = Term::Live(Live::take(mouse_on(&mouse))?);
                    screen.resize(SizeV::from_terminal()?)?;
                    dirty = true;
                },
                Some(Ok(e)) => pending.push_back(e),
                Some(Err(e)) => bail!("reading the terminal: {e}"),
            }
        }
    }
}

#[async_trait]
impl CustomDisplay for Tui {
    async fn clear(&mut self) {
        self.clear().await;
    }

    async fn process_update(&mut self, _env: &Env, id: ExprId, v: Value) {
        self.send(ToTui::Update(id, v)).await;
    }

    async fn batch_done(&mut self) {
        self.send(ToTui::Draw).await;
    }

    async fn idle(&mut self) {}
}

graphix_derive::defpackage! {
    builtins => [Exit, SuspendB],
    is_custom => |gx, env, e| graphix_package::shows_as(env, e, &["tui", "Tui"], |t| t),
    init_custom => |gx, env, stop, e, _run_on_main| {
        Ok(Box::new(Tui::start(gx, env.clone(), e, stop)))
    },
    output_chosen => |gx, mine| {
        let tell = gx.with_ctx(move |ctx| {
            ctx.libstate.get_or_default::<TuiControl>().displayed(mine)
        });
        if let Err(e) = tell.await {
            log::debug!("tui: no runtime to tell of its display: {e:?}")
        }
    },
}
