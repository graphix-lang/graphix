use anyhow::{Context, Result, bail};
use arcstr::ArcStr;
use compact_str::CompactString;
use graphix_compiler::{
    expr::ExprId,
    rep,
    rt::{Callable, CallableId, GXBatch, GXHandle, Ref, keep_equal, reconcile_sync},
};
use graphix_types::stack::ensure_sufficient;
use netidx::{protocol::valarray::ValArray, publisher::Value};
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use serde_derive::{Deserialize, Serialize};
use std::{
    future::Future,
    mem::ManuallyDrop,
    ops::{Deref, DerefMut},
    pin::Pin,
    sync::LazyLock,
};

use crate::types::{HAlignV, LengthV, PaddingV, VAlignV};

pub mod button;
pub mod canvas;
pub mod chart;
pub mod combo_box;
pub mod container;
pub mod context_menu;
pub mod context_menu_widget;
pub mod data_table;
pub mod grid;
pub mod iced_keyboard_area;
pub mod image;
pub mod keyboard_area;
pub mod markdown;
pub mod menu_bar;
pub mod menu_bar_widget;
pub mod mouse_area;
pub mod pick_list;
pub mod progress_bar;
pub mod qr_code;
pub mod radio;
pub mod rule;
pub mod scrollable;
pub mod slider;
pub mod space;
pub mod stack;
pub mod table;
pub mod text;
pub mod text_editor;
pub mod text_input;
pub mod toggle;
pub mod tooltip;

/// Concrete iced renderer type used throughout the GUI package.
/// Must match iced_widget's default Renderer parameter.
pub type Renderer = iced_renderer::Renderer;

/// Concrete iced Element type with our Message/Theme/Renderer.
pub type IcedElement<'a> =
    iced_core::Element<'a, Message, crate::theme::GraphixTheme, Renderer>;

/// Message type for iced widget interactions.
#[derive(Debug, Clone)]
pub enum Message {
    Nop,
    Call(CallableId, ValArray),
    EditorAction(ExprId, iced_widget::text_editor::Action),
    /// A data table's own input, addressed to that table alone.
    Table(TableId, TableMsg),
    /// The text now typed into the combo box keyed by its options' ref;
    /// empty after a choice.
    ComboText(ExprId, String),
}

netidx_core::atomic_id!(TableId);
netidx_core::atomic_id!(ChartId);

/// A data table's input.
#[derive(Debug, Clone)]
pub enum TableMsg {
    /// Virtual scroll position changed: (offset_x, offset_y, viewport_w, viewport_h)
    /// All values in logical pixels.
    Scroll(f32, f32, f32, f32),
    /// A cell was clicked (row index, column name).
    CellClick(usize, ArcStr),
    /// A cell was clicked to begin editing (row index, column name).
    CellEdit(usize, ArcStr),
    /// Cell edit text changed (new text).
    CellEditInput(CompactString),
    /// Cell edit submitted (Enter pressed).
    CellEditSubmit,
    /// Column resize drag started (column name).
    ColumnResizeStart(ArcStr),
    /// Cursor moved while a column resize drag might be active
    /// (cursor x in widget-local coordinates); only a dragging table consumes it.
    ColumnResizeMove(f32),
    /// Column resize drag ended.
    ColumnResizeEnd,
    /// Keyboard navigation.
    Key(TableKeyAction),
}

/// Keyboard actions for data table navigation.
#[derive(Debug, Clone)]
pub enum TableKeyAction {
    Up,
    Down,
    Left,
    Right,
    /// Enter: drill down (fire on_activate)
    Enter,
    /// Space: start editing selected cell
    Space,
    /// Escape: cancel editing
    Escape,
}

/// The queue `GuiWidget::on_message` publishes follow-up messages to.
#[derive(Default)]
pub struct MessageShell {
    pub out: LPooled<Vec<Message>>,
    pub call_handled: bool,
}

impl MessageShell {
    pub fn publish(&mut self, msg: Message) {
        self.out.push(msg);
    }
}

/// Trait for GUI widgets. `handle_update` is synchronous; `view`
/// builds an iced Element tree.
pub trait GuiWidget: Send + 'static {
    /// Process a value update from graphix. Widgets that own child
    /// refs use `rt` to `block_on` recompilation of their subtree.
    /// Returns `true` if the widget changed and the window should redraw.
    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool>;

    /// Build the iced Element tree for rendering.
    fn view(&self) -> IcedElement<'_>;

    /// Visit each child widget, every group of them; `on_message`,
    /// `before_view` and the other defaults forward through it. Leaves
    /// have none (the default); containers override.
    fn for_each_child_mut(&mut self, _f: &mut dyn FnMut(&mut GuiW)) {}

    /// Dispatch a message to the widget. Returns `true` if a redraw
    /// is needed. Follow-up messages go through `shell`. The default
    /// forwards to children.
    fn on_message(&mut self, msg: &Message, shell: &mut MessageShell) -> bool {
        let mut changed = false;
        self.for_each_child_mut(&mut |c| changed |= c.on_message(msg, shell));
        changed
    }

    /// Return a DataTableSnapshot if this widget is a data table.
    #[cfg(test)]
    fn data_table_snapshot(&self) -> Option<DataTableSnapshot> {
        None
    }

    /// Downcast escape hatch for tests. The default panics; only
    /// widgets with test-inspected state override it.
    #[cfg(test)]
    fn as_any(&self) -> &dyn std::any::Any {
        unimplemented!("as_any not implemented for this widget")
    }

    #[cfg(test)]
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        unimplemented!("as_any_mut not implemented for this widget")
    }

    /// What this widget asks of its iced widgets (a scroll it made itself,
    /// a focus), for the frame to apply before the next events.
    fn take_ops(&mut self, out: &mut Vec<WidgetOp>) {
        self.for_each_child_mut(&mut |c| c.take_ops(out));
    }

    /// Called immediately before `view()` to flush state that arrived
    /// from background tasks. Returns `true` if the window should
    /// redraw. The default forwards to children.
    fn before_view(&mut self) -> bool {
        let mut changed = false;
        self.for_each_child_mut(&mut |c| changed |= c.before_view());
        changed
    }

    /// The runtime is idle after a widget asked ([`ask_idle`]): a send it
    /// saw answered and not echoed was rejected. Returns `true` if the
    /// window should redraw. The default forwards to children.
    fn idle(&mut self) -> bool {
        let mut changed = false;
        self.for_each_child_mut(&mut |c| changed |= c.idle());
        changed
    }
}

/// Ask the runtime to say when it is next idle, which judges a send
/// [`Echoes::answered`] left waiting.
pub(crate) fn ask_idle(gx: &GXHandle) {
    if let Err(e) = gx.notify_idle() {
        log::error!("could not ask for idle: {e:?}")
    }
}

/// A widget in a tree as deep as the program builds it: every walk into
/// one runs with a guaranteed stack.
pub struct GuiW(ManuallyDrop<Box<dyn GuiWidget>>);

impl GuiW {
    pub(crate) fn new(w: impl GuiWidget) -> Self {
        Self(ManuallyDrop::new(Box::new(w)))
    }

    pub(crate) fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        ensure_sufficient(|| self.0.handle_update(rt, id, v))
    }

    pub(crate) fn view(&self) -> IcedElement<'_> {
        ensure_sufficient(|| self.0.view())
    }

    pub(crate) fn on_message(&mut self, msg: &Message, shell: &mut MessageShell) -> bool {
        ensure_sufficient(|| self.0.on_message(msg, shell))
    }

    pub(crate) fn take_ops(&mut self, out: &mut Vec<WidgetOp>) {
        ensure_sufficient(|| self.0.take_ops(out))
    }

    pub(crate) fn before_view(&mut self) -> bool {
        ensure_sufficient(|| self.0.before_view())
    }

    pub(crate) fn idle(&mut self) -> bool {
        ensure_sufficient(|| self.0.idle())
    }
}

impl Drop for GuiW {
    fn drop(&mut self) {
        // SAFETY: `self.0` is dropped once, here, and never read again.
        ensure_sufficient(|| unsafe { ManuallyDrop::drop(&mut self.0) });
    }
}

impl Deref for GuiW {
    type Target = dyn GuiWidget;

    fn deref(&self) -> &Self::Target {
        &**self.0
    }
}

impl DerefMut for GuiW {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut **self.0
    }
}

/// What a widget asks of its iced widgets between frames.
pub enum WidgetOp {
    /// Put a scrollable at an offset.
    ScrollTo(
        iced_core::widget::Id,
        iced_core::widget::operation::scrollable::AbsoluteOffset<Option<f32>>,
    ),
    /// Give a widget the keyboard focus.
    Focus(iced_core::widget::Id),
}

/// A child widget property: its ref and the widget its value compiled
/// to.
pub struct Child {
    pub(crate) r: Ref,
    pub(crate) w: GuiW,
}

impl Child {
    /// The child the widget value `v`'s field `name` refers to.
    pub(crate) fn field_in(b: &mut GXBatch<'_>, v: &Value, name: &str) -> Result<Self> {
        let r = b.compile_field(v, name)?;
        Self::compile_in(b, r).with_context(|| format!("child {name}"))
    }

    pub(crate) fn compile_in(b: &mut GXBatch<'_>, r: Ref) -> Result<Self> {
        let w = match r.last.as_ref() {
            None => GuiW::new(EmptyW),
            Some(v) => compile_in(b, v.clone())?,
        };
        Ok(Self { r, w })
    }

    #[cfg(test)]
    pub(crate) async fn compile(gx: &GXHandle, r: Ref) -> Result<Self> {
        gx.with_batch(move |b| Self::compile_in(b, r)).await?
    }

    /// Take an update for the ref, recompiling only a changed value, or for
    /// a descendant. Returns whether the window should redraw.
    pub(crate) fn update(
        &mut self,
        rt: &tokio::runtime::Handle,
        gx: &GXHandle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = false;
        if id == self.r.id && self.r.last.as_ref() != Some(v) {
            let next = v.clone();
            self.w = rt.block_on(gx.with_batch(move |b| compile_in(b, next)))??;
            self.r.last = Some(v.clone());
            changed = true;
        }
        Ok(self.w.handle_update(rt, id, v)? || changed)
    }
}

/// What a `Children` list holds: compiled from an element of the list's
/// value, and taking each update for what it compiled.
pub(crate) trait Item: Sized + Send + 'static {
    fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<Self>;

    /// Take an update for this item or its descendants. Returns whether
    /// the window should redraw.
    fn update(
        &mut self,
        rt: &tokio::runtime::Handle,
        gx: &GXHandle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool>;
}

impl Item for GuiW {
    fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<Self> {
        compile_in(b, v)
    }

    fn update(
        &mut self,
        rt: &tokio::runtime::Handle,
        _gx: &GXHandle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        self.handle_update(rt, id, v)
    }
}

/// How a list property's value lays out its items, and what of that
/// layout a `Children` keeps beside them.
pub(crate) trait Shape: Default + Send + Sized + 'static {
    /// The items `v` holds, in order, and its layout.
    fn items(v: Value) -> Result<(LPooled<Vec<Value>>, Self)>;
}

/// A list whose elements are its items.
#[derive(Default)]
pub(crate) struct Flat;

impl Shape for Flat {
    fn items(v: Value) -> Result<(LPooled<Vec<Value>>, Self)> {
        Ok((v.cast_to::<LPooled<Vec<Value>>>()?, Flat))
    }
}

/// Pooled fresh child values passed to `with_batch` on `Children::update`.
static FRESH_VALS: LazyLock<Pool<Vec<Value>>> = LazyLock::new(|| Pool::new(64, 4096));

/// A list property: its ref, and each item beside the value it compiled
/// from, so a new list keeps the items it still holds.
pub(crate) struct Children<T = GuiW, S = Flat> {
    pub(crate) r: Ref,
    pub(crate) ws: Vec<(Value, T)>,
    pub(crate) shape: S,
}

impl<T: Item, S: Shape> Children<T, S> {
    /// The list the widget value `v`'s field `name` refers to.
    pub(crate) fn field_in(b: &mut GXBatch<'_>, v: &Value, name: &str) -> Result<Self> {
        let r = b.compile_field(v, name)?;
        Self::compile_in(b, r).with_context(|| format!("children {name}"))
    }

    pub(crate) fn compile_in(b: &mut GXBatch<'_>, r: Ref) -> Result<Self> {
        let (vals, shape) = match r.last.as_ref() {
            None => (LPooled::take(), S::default()),
            Some(v) => S::items(v.clone())?,
        };
        let mut ws = Vec::new();
        reconcile_sync(&mut ws, vals, |v| T::compile_in(b, v))?;
        Ok(Self { r, ws, shape })
    }

    #[cfg(test)]
    pub(crate) async fn compile(gx: &GXHandle, r: Ref) -> Result<Self> {
        gx.with_batch(move |b| Self::compile_in(b, r)).await?
    }

    /// Take an update for the ref or for an item. A new list keeps every
    /// item whose value it still holds, wherever it moved, and compiles
    /// only the values it did not. Returns whether the window should
    /// redraw.
    pub(crate) fn update(
        &mut self,
        rt: &tokio::runtime::Handle,
        gx: &GXHandle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = false;
        if id == self.r.id && self.r.last.as_ref() != Some(v) {
            let (mut vals, shape) = S::items(v.clone())?;
            let mut kept = keep_equal(
                self.ws.iter().enumerate().map(|(i, (v, _))| (v.clone(), i)),
                &vals,
            );
            let mut fresh_vals = FRESH_VALS.take();
            for (val, at) in vals.iter().zip(kept.iter()) {
                if at.is_none() {
                    fresh_vals.push(val.clone());
                }
            }
            let mut fresh: Option<GPooled<Vec<T>>> = if fresh_vals.is_empty() {
                None
            } else {
                Some(rt.block_on(gx.with_batch(move |b| {
                    let mut out: GPooled<Vec<T>> = GPooled::take();
                    out.reserve(fresh_vals.len());
                    for val in fresh_vals.drain(..) {
                        out.push(T::compile_in(b, val)?);
                    }
                    Ok::<_, anyhow::Error>(out)
                }))??)
            };
            let mut fresh = fresh.as_mut().map(|v| v.drain(..));
            let mut slots: LPooled<Vec<Option<T>>> =
                self.ws.drain(..).map(|(_, t)| Some(t)).collect();
            self.ws.extend(vals.drain(..).zip(kept.drain(..)).map(|(val, at)| {
                let t = match at {
                    Some(i) => slots[i].take().expect("each kept item is used once"),
                    None => fresh
                        .as_mut()
                        .and_then(|it| it.next())
                        .expect("each fresh item has a result"),
                };
                (val, t)
            }));
            self.shape = shape;
            self.r.last = Some(v.clone());
            changed = true;
        }
        for (_, w) in &mut self.ws {
            changed |= w.update(rt, gx, id, v)?;
        }
        Ok(changed)
    }
}

const MEASURED: usize = 8192;
type WidthMap =
    indexmap::IndexMap<(ArcStr, u32, iced_core::Font), f32, ahash::RandomState>;

#[derive(Hash)]
struct WidthKey<'a>(&'a str, u32, iced_core::Font);

impl indexmap::Equivalent<(ArcStr, u32, iced_core::Font)> for WidthKey<'_> {
    fn equivalent(&self, key: &(ArcStr, u32, iced_core::Font)) -> bool {
        self.0 == key.0.as_str() && self.1 == key.1 && self.2 == key.2
    }
}

#[derive(Default)]
struct WidthCache {
    current: WidthMap,
    old: WidthMap,
}

impl WidthCache {
    fn measure(&mut self, key: WidthKey<'_>, shape: impl FnOnce() -> f32) -> f32 {
        if let Some(w) = self.current.get(&key) {
            return *w;
        }
        let (key, w) = self
            .old
            .swap_remove_entry(&key)
            .unwrap_or_else(|| ((key.0.into(), key.1, key.2), shape()));
        if self.current.len() >= MEASURED {
            self.old.clear();
            std::mem::swap(&mut self.current, &mut self.old);
        }
        self.current.insert(key, w);
        w
    }
}

/// The unwrapped width of `text`, cached per thread in two bounded generations.
pub(crate) fn measure_text(text: &str, size: f32, font: iced_core::Font) -> f32 {
    thread_local! {
        static WIDTHS: std::cell::RefCell<WidthCache> = std::cell::RefCell::default();
    }
    WIDTHS.with(|m| {
        m.borrow_mut().measure(WidthKey(text, size.to_bits(), font), || {
            shape_width(text, size, font)
        })
    })
}

fn shape_width(text: &str, size: f32, font: iced_core::Font) -> f32 {
    use iced_core::text::Paragraph as _;
    type Paragraph = <Renderer as iced_core::text::Renderer>::Paragraph;
    Paragraph::with_text(iced_core::Text {
        content: text,
        bounds: iced_core::Size::new(f32::INFINITY, f32::INFINITY),
        size: iced_core::Pixels(size),
        line_height: iced_core::text::LineHeight::default(),
        font,
        align_x: iced_core::alignment::Horizontal::Left.into(),
        align_y: iced_core::alignment::Vertical::Top,
        shaping: iced_core::text::Shaping::Advanced,
        wrapping: iced_core::text::Wrapping::None,
    })
    .min_bounds()
    .width
}

/// What a control sent through its handler and the runtime has not echoed
/// yet, each beside its call's answer id and whether that answer came. The
/// control shows its newest send, so input that comes before an echo builds
/// on what the user did, not on the stale value; a send answered and not
/// echoed by the time the runtime is idle was rejected.
pub(crate) struct Echoes<T>(std::collections::VecDeque<(ExprId, Option<T>, bool)>);

impl<T: PartialEq> Echoes<T> {
    pub(crate) fn new() -> Self {
        Self(std::collections::VecDeque::new())
    }

    /// Send the call `msg` makes to `handler`, when it makes one whose
    /// argument `extract` reads, and hold what it sent until its echo.
    pub(crate) fn on_call(
        &mut self,
        msg: &Message,
        handler: &Handler,
        shell: &mut MessageShell,
        extract: impl FnOnce(&Value) -> Option<T>,
    ) -> bool {
        let (Some(f), Message::Call(id, args)) = (handler.f.as_ref(), msg) else {
            return false;
        };
        if f.id() != *id {
            return false;
        }
        let Some(value) = args.first().and_then(extract) else {
            return false;
        };
        shell.call_handled = true;
        match f.call_answered(args.clone()) {
            Ok(()) => {
                self.0.push_back((f.answer, Some(value), false));
                true
            }
            Err(e) => {
                log::error!("failed to call: {e:?}");
                false
            }
        }
    }

    /// A value echo retires itself and earlier values; a program value
    /// retires them all.
    pub(crate) fn delivered(&mut self, v: &T) -> bool {
        let at = self.0.iter().position(|(_, p, _)| p.as_ref() == Some(v));
        let n = at.map_or(self.0.len(), |i| i + 1);
        for (_, p, _) in self.0.iter_mut().take(n) {
            *p = None;
        }
        at.is_some()
    }

    /// Take an update after `handler`'s: an answer to a send not echoed
    /// yet asks for the runtime's idle, which judges it, and a changed
    /// handler retires the old one's sends. Returns whether what the
    /// control shows changed.
    pub(crate) fn update(
        &mut self,
        gx: &GXHandle,
        id: ExprId,
        handler: &Handler,
    ) -> bool {
        if self.answered(id) {
            ask_idle(gx);
        }
        self.retain_handler(handler)
    }

    /// The answer `id` came for the oldest send it answers: one echoed
    /// already retires, one not waits for the runtime's idle to judge it,
    /// and this says so.
    fn answered(&mut self, id: ExprId) -> bool {
        let Some(i) = self.0.iter().position(|(a, _, done)| *a == id && !done) else {
            return false;
        };
        match self.0[i].1 {
            None => {
                self.0.remove(i);
                false
            }
            Some(_) => {
                self.0[i].2 = true;
                true
            }
        }
    }

    /// The runtime is idle: the sends answered and not echoed were
    /// rejected and retire, and this says whether there were any.
    pub(crate) fn idle(&mut self) -> bool {
        let mut rejected = false;
        self.0.retain(|(_, p, done)| {
            rejected |= *done && p.is_some();
            !done
        });
        rejected
    }

    fn retain_handler(&mut self, handler: &Handler) -> bool {
        let answer = handler.f.as_ref().map(|f| f.answer);
        let mut changed = false;
        self.0.retain(|(id, v, _)| {
            let keep = Some(*id) == answer;
            changed |= !keep && v.is_some();
            keep
        });
        changed
    }

    /// What the control shows: its newest send, else the runtime's value.
    pub(crate) fn shown<'a>(&'a self, runtime: Option<&'a T>) -> Option<&'a T> {
        self.0.iter().rev().find_map(|(_, p, _)| p.as_ref()).or(runtime)
    }
}

/// A disabled choice widget: its selection in a text input that takes
/// no input, which iced draws as disabled.
pub(crate) fn disabled_choice<'a>(
    placeholder: &'a str,
    selected: &'a str,
    width: Option<&crate::types::LengthV>,
) -> IcedElement<'a> {
    let mut ti = iced_widget::TextInput::new(placeholder, selected);
    if let Some(w) = width {
        ti = ti.width(w.0);
    }
    ti.into()
}

/// The first argument of a call `msg` makes to `id`, if it makes one.
pub(crate) fn call_arg(msg: &Message, id: Option<CallableId>) -> Option<&Value> {
    match msg {
        Message::Call(cid, args) if Some(*cid) == id => args.first(),
        _ => None,
    }
}

/// A callback property: its ref and what it compiled to; null is no
/// handler.
pub(crate) struct Handler {
    pub(crate) r: Ref,
    pub(crate) f: Option<Callable>,
}

impl Handler {
    /// The handler the widget value `v`'s field `name` refers to.
    pub(crate) fn field_in(b: &mut GXBatch<'_>, v: &Value, name: &str) -> Result<Self> {
        let r = b.compile_field(v, name)?;
        Self::compile_in(b, r).with_context(|| format!("handler {name}"))
    }

    pub(crate) fn compile_in(b: &mut GXBatch<'_>, r: Ref) -> Result<Self> {
        let mut f = None;
        if let Some(v) = r.last.as_ref() {
            b.update_callable(&mut f, v)?;
        }
        Ok(Self { r, f })
    }

    /// Mark a changed handler and return the callable it replaced, for a
    /// caller that must keep it alive until its shared callback id is updated.
    pub(crate) fn update(
        &mut self,
        rt: &tokio::runtime::Handle,
        gx: &GXHandle,
        id: ExprId,
        v: &Value,
        changed: &mut bool,
    ) -> Result<Option<Callable>> {
        if id != self.r.id {
            return Ok(None);
        }
        let previous = self.id();
        let retired = rt.block_on(gx.update_callable(&mut self.f, v))?;
        self.r.last = Some(v.clone());
        *changed |= previous != self.id();
        Ok(retired)
    }

    pub(crate) fn id(&self) -> Option<CallableId> {
        self.f.as_ref().map(|c| c.id())
    }
}

/// Snapshot of data table state for test assertions.
#[cfg(test)]
#[derive(Debug, Clone, PartialEq)]
pub struct DataTableSnapshot {
    pub col_names: Vec<String>,
    pub row_basenames: Vec<String>,
    pub grid: Vec<Vec<String>>,
    pub is_value_mode: bool,
    pub selection: Vec<String>,
}

/// Future type for widget compilation (avoids infinite-size async fn).
pub type CompileFut = Pin<Box<dyn Future<Output = Result<GuiW>> + Send + 'static>>;

/// Empty widget placeholder.
pub struct EmptyW;

impl GuiWidget for EmptyW {
    fn handle_update(
        &mut self,
        _rt: &tokio::runtime::Handle,
        _id: ExprId,
        _v: &Value,
    ) -> Result<bool> {
        Ok(false)
    }

    fn view(&self) -> IcedElement<'_> {
        iced_widget::Space::new().into()
    }
}

/// Generate a flex layout widget (Row or Column).
macro_rules! flex_widget {
    ($name:ident, $props:ident, $label:literal, $align_ty:ty, $align:ident, $Widget:ident,
     $align_set:ident) => {
        graphix_compiler::rt::props! {
            struct $props {
                height: LengthV,
                padding: PaddingV,
                spacing: f64,
                width: LengthV,
                $align: $align_ty,
            }
        }

        pub(crate) struct $name {
            gx: GXHandle,
            p: $props,
            children: Children,
        }

        impl $name {
            pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
                let p = $props::compile_in(b, &source).context($label)?;
                let children =
                    Children::field_in(b, &source, "children").context($label)?;
                Ok(GuiW::new(Self { gx: b.handle().clone(), p, children }))
            }
        }

        impl GuiWidget for $name {
            fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut GuiW)) {
                self.children.ws.iter_mut().for_each(|(_, w)| f(w))
            }

            fn handle_update(
                &mut self,
                rt: &tokio::runtime::Handle,
                id: ExprId,
                v: &Value,
            ) -> Result<bool> {
                let changed = self.p.update(id, v).context($label)?;
                Ok(self
                    .children
                    .update(rt, &self.gx, id, v)
                    .context(concat!($label, " children"))?
                    || changed)
            }

            fn view(&self) -> IcedElement<'_> {
                let mut w = iced_widget::$Widget::new();
                if let Some(sp) = self.p.spacing.t {
                    w = w.spacing(sp as f32);
                }
                if let Some(p) = self.p.padding.t.as_ref() {
                    w = w.padding(p.0);
                }
                if let Some(wi) = self.p.width.t.as_ref() {
                    w = w.width(wi.0);
                }
                if let Some(h) = self.p.height.t.as_ref() {
                    w = w.height(h.0);
                }
                if let Some(a) = self.p.$align.t.as_ref() {
                    w = w.$align_set(a.0);
                }
                for (_, child) in &self.children.ws {
                    w = w.push(child.view());
                }
                w.into()
            }
        }
    };
}

flex_widget!(RowW, RowProps, "row", VAlignV, valign, Row, align_y);

flex_widget!(ColumnW, ColumnProps, "column", HAlignV, halign, Column, align_x);

/// Compile a widget value synchronously inside a runtime batch, with
/// stack growth for deep widget trees.
pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
    ensure_sufficient(|| {
        let Some((s, [v])) = rep::variant(&source) else {
            bail!("invalid gui widget {source}")
        };
        let v = v.clone();
        match s.as_str() {
            "Text" => text::TextW::compile_in(b, v),
            "Column" => ColumnW::compile_in(b, v),
            "Row" => RowW::compile_in(b, v),
            "Container" => container::ContainerW::compile_in(b, v),
            "Grid" => grid::GridW::compile_in(b, v),
            "Button" => button::ButtonW::compile_in(b, v),
            "Space" => space::SpaceW::compile_in(b, v),
            "TextInput" => text_input::TextInputW::compile_in(b, v),
            "Checkbox" => toggle::CheckboxW::compile_in(b, v),
            "Toggler" => toggle::TogglerW::compile_in(b, v),
            "Slider" => slider::SliderW::compile_in(b, v),
            "ProgressBar" => progress_bar::ProgressBarW::compile_in(b, v),
            "Scrollable" => scrollable::ScrollableW::compile_in(b, v),
            "HorizontalRule" => rule::HorizontalRuleW::compile_in(b, v),
            "VerticalRule" => rule::VerticalRuleW::compile_in(b, v),
            "Tooltip" => tooltip::TooltipW::compile_in(b, v),
            "PickList" => pick_list::PickListW::compile_in(b, v),
            "Stack" => stack::StackW::compile_in(b, v),
            "Radio" => radio::RadioW::compile_in(b, v),
            "VerticalSlider" => slider::VerticalSliderW::compile_in(b, v),
            "ComboBox" => combo_box::ComboBoxW::compile_in(b, v),
            "TextEditor" => text_editor::TextEditorW::compile_in(b, v),
            "KeyboardArea" => keyboard_area::KeyboardAreaW::compile_in(b, v),
            "MouseArea" => mouse_area::MouseAreaW::compile_in(b, v),
            "Image" => image::ImageW::compile_in(b, v),
            "Canvas" => canvas::CanvasW::compile_in(b, v),
            "ContextMenu" => context_menu::ContextMenuW::compile_in(b, v),
            "Chart" => chart::ChartW::compile_in(b, v),
            "Markdown" => markdown::MarkdownW::compile_in(b, v),
            "MenuBar" => menu_bar::MenuBarW::compile_in(b, v),
            "QrCode" => qr_code::QrCodeW::compile_in(b, v),
            "Table" => table::TableW::compile_in(b, v),
            "DataTable" => data_table::DataTableW::compile_in(b, v),
            _ => bail!(
                "invalid gui widget type `{s}({})",
                graphix_compiler::typ::Naked(&v)
            ),
        }
    })
}

/// Compile a widget value into a GuiW in a single runtime batch.
pub fn compile(gx: GXHandle, source: Value) -> CompileFut {
    Box::pin(async move { gx.with_batch(move |b| compile_in(b, source)).await? })
}

#[cfg(test)]
mod test;
