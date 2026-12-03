//! The book's GUI examples run headlessly: every standalone example draws
//! a first frame, and representative interactive examples are driven
//! through their callbacks.

use super::{Frame, char_key, left_click, update_widget};
use crate::{
    theme::GraphixTheme,
    widgets::{DataTableSnapshot, GuiW, Message, MessageShell, data_table::DataTableW},
    window::ResolvedWindow,
};
use ahash::AHashSet;
use anyhow::{Context, Result, bail};
use bytes::Bytes;
use compact_str::{CompactString, format_compact};
use futures::{StreamExt, stream};
use graphix_compiler::{
    BindId,
    expr::{FilesResolver, Load},
    rt::{CompRes, GXEvent, Ref, RegistrationImage},
};
use graphix_package_core::testing::{self, TestCtx, Watches};
use iced_core::{Event, Point, Size, mouse};
use netidx::publisher::Value;
use poolshark::global::GPooled;
use std::{
    fs,
    ops::{Deref, DerefMut},
    path::PathBuf,
    time::Duration,
};
use tokio::sync::{OnceCell, mpsc, oneshot};

const EXAMPLES_REGISTER: &[&dyn graphix_package::Package] = &[
    &graphix_package_core::P,
    &graphix_package_array::P,
    &graphix_package_map::P,
    &graphix_package_str::P,
    &graphix_package_sys::P,
    &graphix_package_rand::P,
    &graphix_package_re::P,
    &crate::P,
];

fn qualify_name(name: &str) -> CompactString {
    if name.contains("::") {
        CompactString::from(name)
    } else {
        format_compact!("::{name}")
    }
}

fn examples_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../book/src/examples/gui")
}

/// Every standalone `.gx` example under `book/src/examples/gui`, skipping
/// helper modules declared with `mod <stem>;` (such as `icon.gx`).
fn example_names() -> Result<Vec<String>> {
    let dir = examples_dir();
    let mut submodules: AHashSet<String> = AHashSet::default();
    let mut all = Vec::new();
    for entry in fs::read_dir(&dir).with_context(|| dir.display().to_string())? {
        let p = entry?.path();
        if p.extension().is_some_and(|x| x == "gx") {
            let src = fs::read_to_string(&p)?;
            for line in src.lines() {
                if let Some(m) = line.trim().strip_prefix("mod ")
                    && let Some(name) = m.strip_suffix(';')
                {
                    submodules.insert(name.trim().to_string());
                }
            }
            if let Some(stem) = p.file_stem().and_then(|s| s.to_str()) {
                all.push(stem.to_string());
            }
        }
    }
    all.retain(|name| !submodules.contains(name));
    all.sort();
    Ok(all)
}

async fn examples_image() -> Result<Bytes> {
    static IMAGE: OnceCell<Bytes> = OnceCell::const_new();
    let img = IMAGE
        .get_or_try_init(|| async {
            let (tx, _rx) = mpsc::channel(1);
            let (img_tx, img_rx) = oneshot::channel();
            let cfg = testing::config(tx, EXAMPLES_REGISTER, vec![], |_| {})?;
            cfg.registration(RegistrationImage::save(img_tx)).build()?.compile().await?;
            img_rx.await.context("examples root compile sent no image")?
        })
        .await?;
    Ok(img.clone())
}

struct ExampleWindow {
    _window_ref: Ref,
    resolved: ResolvedWindow,
}

impl ExampleWindow {
    fn size(&self) -> Size {
        self.resolved
            .size
            .t
            .as_ref()
            .map(|sz| sz.size())
            .unwrap_or(Size::new(800.0, 600.0))
    }

    fn theme(&self) -> GraphixTheme {
        self.resolved
            .theme
            .t
            .as_ref()
            .map(|t| t.0.clone())
            .unwrap_or(GraphixTheme { inner: iced_core::Theme::Dark, overrides: None })
    }

    fn frame(&mut self, fr: &mut Frame, events: &[Event]) -> Vec<Message> {
        let size = self.size();
        let theme = self.theme();
        for ev in events {
            crate::window::track_cursor(&mut fr.cursor, ev);
        }
        let mut messages = Vec::new();
        crate::frame::frame(
            &mut self.resolved.content.w,
            size,
            &mut fr.cache,
            &mut fr.renderer,
            events,
            fr.cursor,
            &mut fr.clipboard,
            &mut messages,
            &theme,
        );
        messages
    }
}

struct ExampleApp {
    windows: Vec<ExampleWindow>,
    watches: Watches,
    compiled: CompRes,
    ctx: TestCtx,
    rx: mpsc::Receiver<GPooled<Vec<GXEvent>>>,
    rt_handle: tokio::runtime::Handle,
}

impl ExampleApp {
    async fn load(name: &str) -> Result<Self> {
        let path = examples_dir().join(format_compact!("{name}.gx").as_str());
        let (tx, mut rx) = mpsc::channel(100);
        let resolvers = vec![FilesResolver::new(examples_dir(), None)];
        let image = examples_image().await?;
        let cfg = testing::config(tx, EXAMPLES_REGISTER, resolvers, |_| {})?
            .registration(RegistrationImage::load(image));
        let ctx = TestCtx::start(cfg).await?;
        let compiled = ctx
            .rt
            .load(Load::File(path))
            .await
            .with_context(|| format!("load {name}"))?;
        let root_id = compiled.exprs.last().context("no root expr")?.id;
        let initial = testing::next_update_raw(&ctx.rt, &mut rx, root_id)
            .await
            .with_context(|| format!("{name}: initial root value"))?;
        let Value::Array(arr) = initial else {
            bail!("{name}: expected Array<&Window>, got {initial}");
        };
        if arr.is_empty() {
            bail!("{name}: returned empty window array");
        }
        let mut windows = Vec::with_capacity(arr.len());
        for entry in arr.iter() {
            let bid: BindId =
                entry.clone().cast_to().with_context(|| format!("{name}: window ref"))?;
            let mut wref = ctx.rt.compile_ref(bid).await?;
            let wval = match wref.last.clone() {
                Some(v) => v,
                None => {
                    let v = testing::next_update_raw(&ctx.rt, &mut rx, wref.id).await?;
                    wref.last = Some(v.clone());
                    v
                }
            };
            let resolved = ResolvedWindow::compile(ctx.rt.clone(), wval).await?;
            windows.push(ExampleWindow { _window_ref: wref, resolved });
        }
        Ok(Self {
            windows,
            watches: Watches::default(),
            compiled,
            ctx,
            rx,
            rt_handle: tokio::runtime::Handle::current(),
        })
    }

    fn apply_event(
        gx: &graphix_compiler::rt::GXHandle,
        rt_handle: &tokio::runtime::Handle,
        watches: &mut Watches,
        windows: &mut [ExampleWindow],
        e: GXEvent,
    ) -> Result<bool> {
        match e {
            GXEvent::Updated(id, v) => {
                watches.note(id, &v);
                let mut changed = false;
                for w in windows.iter_mut() {
                    w.resolved.update(id, &v)?;
                    changed |=
                        update_widget(&mut w.resolved.content, gx, rt_handle, id, &v)?;
                }
                Ok(changed)
            }
            GXEvent::Idle => {
                let mut changed = false;
                for w in windows.iter_mut() {
                    changed |= w.resolved.content.w.idle();
                }
                Ok(changed)
            }
            GXEvent::Env(_) => Ok(false),
        }
    }

    /// Deliver events through one `wait_idle` boundary without re-waiting on
    /// repeating timers (used for first-frame checks of live examples).
    async fn drain_once(&mut self) -> Result<()> {
        let Self { ctx, rx, watches, windows, rt_handle, .. } = self;
        let gx = &ctx.rt;
        let idle = gx.wait_idle();
        tokio::pin!(idle);
        loop {
            tokio::select! {
                biased;
                Some(mut batch) = rx.recv() => {
                    for e in batch.drain(..) {
                        Self::apply_event(gx, rt_handle, watches, windows, e)?;
                    }
                }
                r = &mut idle => break r?,
            }
        }
        Ok(())
    }

    async fn drain(&mut self) -> Result<bool> {
        let Self { ctx, rx, watches, windows, rt_handle, .. } = self;
        let gx = &ctx.rt;
        let mut first_error = None;
        let deliver =
            async |e| match Self::apply_event(gx, rt_handle, watches, windows, e) {
                Ok(changed) => Ok(changed),
                Err(e) => {
                    first_error.get_or_insert(e);
                    Ok(false)
                }
            };
        let (changed, _) = testing::drain_events(gx, rx, deliver).await?;
        match first_error {
            Some(e) => Err(e),
            None => Ok(changed),
        }
    }

    fn before_view(&mut self) {
        for w in &mut self.windows {
            w.resolved.content.w.before_view();
        }
    }

    fn render_first_frames(&mut self) {
        for w in &mut self.windows {
            w.resolved.content.w.before_view();
            let mut fr = Frame::new();
            let _ = w.frame(&mut fr, &[]);
        }
    }

    async fn watch(&mut self, name: &str) -> Result<Value> {
        let key = qualify_name(name);
        let init = self.watches.watch(&self.ctx.rt, &self.compiled.env, &key).await?;
        self.drain().await?;
        Ok(init)
    }

    fn get_watched(&self, name: &str) -> Option<&Value> {
        let key = qualify_name(name);
        self.watches.get(&key)
    }

    fn apply(&mut self, win: usize, msgs: &[Message]) {
        let widget = &mut self.windows[win].resolved.content.w;
        crate::frame::apply_messages(
            &self.ctx.rt,
            msgs.iter().cloned(),
            |msg, pending| {
                let mut shell = MessageShell::default();
                widget.on_message(msg, &mut shell);
                pending.extend(shell.out.drain(..));
                shell.call_handled
            },
        );
    }

    async fn wait_until<F>(&mut self, mut pred: F, why: &str) -> Result<()>
    where
        F: FnMut(&mut Self) -> bool,
    {
        let gx = self.ctx.rt.clone();
        let settled = gx.wait_settled();
        tokio::pin!(settled);
        let hang = tokio::time::sleep(testing::HANG_GUARD);
        tokio::pin!(hang);
        let mut iters = 0;
        loop {
            self.drain().await?;
            self.before_view();
            iters += 1;
            if pred(self) {
                return Ok(());
            }
            tokio::select! {
                r = &mut settled => {
                    r.context("the runtime died")?;
                    self.drain().await?;
                    self.before_view();
                    if pred(self) {
                        return Ok(());
                    }
                    bail!("the runtime settled after {iters} iterations without: {why}")
                }
                () = &mut hang => {
                    bail!("no {why} after {iters} iterations in {:?}", testing::HANG_GUARD)
                }
                () = tokio::time::sleep(Duration::from_millis(10)) => (),
            }
        }
    }

    fn data_table_snapshot(&mut self, win: usize) -> Option<DataTableSnapshot> {
        find_data_table_snapshot(&mut self.windows[win].resolved.content.w)
    }

    fn with_data_table<R>(
        &mut self,
        win: usize,
        mut f: impl FnMut(&DataTableW) -> R,
    ) -> Option<R> {
        with_data_table(&mut self.windows[win].resolved.content.w, &mut f)
    }
}

struct InteractiveApp {
    app: ExampleApp,
    frames: Vec<Frame>,
}

impl Deref for InteractiveApp {
    type Target = ExampleApp;
    fn deref(&self) -> &Self::Target {
        &self.app
    }
}

impl DerefMut for InteractiveApp {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.app
    }
}

impl InteractiveApp {
    async fn load(name: &str) -> Result<Self> {
        let app = ExampleApp::load(name).await?;
        let frames = (0..app.windows.len()).map(|_| Frame::new()).collect();
        Ok(Self { app, frames })
    }

    fn render_all(&mut self) {
        for (w, fr) in self.app.windows.iter_mut().zip(self.frames.iter_mut()) {
            w.resolved.content.w.before_view();
            let _ = w.frame(fr, &[]);
        }
    }

    async fn live(&mut self, win: usize, events: &[Event]) -> Result<()> {
        for ev in events {
            self.app.windows[win].resolved.content.w.before_view();
            let msgs = self.app.windows[win]
                .frame(&mut self.frames[win], std::slice::from_ref(ev));
            self.app.apply(win, &msgs);
            self.app.drain().await?;
        }
        Ok(())
    }
}

fn find_data_table_snapshot(w: &mut GuiW) -> Option<DataTableSnapshot> {
    if let Some(snap) = w.data_table_snapshot() {
        return Some(snap);
    }
    let mut found = None;
    w.for_each_child_mut(&mut |c| {
        if found.is_none() {
            found = find_data_table_snapshot(c);
        }
    });
    found
}

fn with_data_table<R>(w: &mut GuiW, f: &mut dyn FnMut(&DataTableW) -> R) -> Option<R> {
    if w.data_table_snapshot().is_some()
        && let Some(dt) = w.as_any().downcast_ref::<DataTableW>()
    {
        return Some(f(dt));
    }
    let mut found = None;
    w.for_each_child_mut(&mut |c| {
        if found.is_none() {
            found = with_data_table(c, f);
        }
    });
    found
}

async fn renders(name: &str) -> Result<()> {
    let mut app = ExampleApp::load(name).await?;
    app.drain_once().await?;
    app.render_first_frames();
    Ok(())
}

/// Every standalone book GUI example compiles, resolves its windows, and
/// draws a first frame headlessly without panicking or erroring.
#[tokio::test(flavor = "multi_thread")]
async fn every_example_renders() -> Result<()> {
    let names = example_names()?;
    assert!(names.len() >= 50, "examples dir looks wrong: {} files", names.len());
    // Warm the shared GPU device and registration image once before fanning out.
    let _ = super::headless_gpu().await;
    let _ = examples_image().await?;
    // Spawn each example on its own worker task so `block_in_place` in
    // widget updates runs on a Tokio worker rather than the test's
    // `block_on` thread.
    let mut failures: Vec<String> = stream::iter(names)
        .map(|name| {
            tokio::spawn(async move {
                renders(&name).await.err().map(|e| format!("{name}: {e:#}"))
            })
        })
        .buffer_unordered(4)
        .filter_map(|joined| async move {
            match joined {
                Ok(failed) => failed,
                Err(e) => Some(format!("task join: {e}")),
            }
        })
        .collect()
        .await;
    failures.sort();
    if !failures.is_empty() {
        bail!("{} GUI example(s) failed:\n{}", failures.len(), failures.join("\n"))
    }
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn mouse_area_tracks_enter_move_press_release_and_exit() -> Result<()> {
    let mut app = InteractiveApp::load("mouse_area").await?;
    app.watch("status").await?;
    app.watch("position").await?;
    app.render_all();
    assert_eq!(
        app.get_watched("status"),
        Some(&Value::from("Move the mouse over the box"))
    );
    assert_eq!(app.get_watched("position"), Some(&Value::from("---")));

    // Column has 30px padding and 3 short text lines above the 300x200 mouse_area.
    let inside = Point::new(150.0, 200.0);
    let moved = Point::new(175.0, 225.0);
    let outside = Point::new(5.0, 5.0);
    app.live(0, &[Event::Mouse(mouse::Event::CursorMoved { position: inside })]).await?;
    assert_eq!(app.get_watched("status"), Some(&Value::from("Mouse entered")));
    app.live(0, &[Event::Mouse(mouse::Event::CursorMoved { position: moved })]).await?;
    assert_ne!(app.get_watched("position"), Some(&Value::from("---")));

    app.live(0, &[Event::Mouse(mouse::Event::ButtonPressed(mouse::Button::Left))])
        .await?;
    assert_eq!(app.get_watched("status"), Some(&Value::from("Left pressed")));
    app.live(0, &[Event::Mouse(mouse::Event::ButtonReleased(mouse::Button::Left))])
        .await?;
    assert_eq!(app.get_watched("status"), Some(&Value::from("Left released")));

    app.live(0, &[Event::Mouse(mouse::Event::ButtonPressed(mouse::Button::Right))])
        .await?;
    assert_eq!(app.get_watched("status"), Some(&Value::from("Right pressed")));

    app.live(0, &[Event::Mouse(mouse::Event::CursorMoved { position: outside })]).await?;
    assert_eq!(app.get_watched("status"), Some(&Value::from("Mouse exited")));
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn data_table_filter_sort_filters_and_sorts() -> Result<()> {
    let mut app = InteractiveApp::load("data_table_filter_sort").await?;
    app.watch("pattern").await?;
    app.watch("sort_by").await?;
    app.wait_until(
        |app| {
            app.data_table_snapshot(0).is_some_and(|s| {
                s.row_basenames.len() == 6
                    && s.col_names
                        .iter()
                        .position(|c| c == "name")
                        .is_some_and(|ni| s.grid.iter().all(|row| !row[ni].is_empty()))
            })
        },
        "all 6 sensor rows populated",
    )
    .await?;

    // Lay out so column widths and viewport metrics are populated, then
    // click the `name` header 3 times:
    // absent -> Ascending ("api-latency" first) -> Descending ("db-latency" first) -> absent.
    app.render_all();
    let win_size = app.windows[0].size();
    let (vp_w, vp_h, cell) = app
        .with_data_table(0, |dt| {
            let (w, h, _) = dt.dt_viewport_metrics();
            (w, h, dt.dt_cell_bounds(0, "name"))
        })
        .context("data_table widget")?;
    let cell = cell.context("name column bounds")?;
    let pad = (win_size.width - vp_w) / 2.0;
    let table_y = win_size.height - pad - vp_h;
    let click_at = Point::new(pad + cell.x + 15.0, table_y + 14.0);

    app.live(0, &left_click(click_at)).await?;
    app.before_view();
    let snap = app.data_table_snapshot(0).context("table snapshot")?;
    let ni = snap.col_names.iter().position(|c| c == "name").unwrap();
    assert_eq!(snap.grid[0][ni], "api-latency", "ascending sort: {:?}", snap.grid);

    app.live(0, &left_click(click_at)).await?;
    app.before_view();
    let snap = app.data_table_snapshot(0).context("table snapshot")?;
    assert_eq!(snap.grid[0][ni], "db-latency", "descending sort: {:?}", snap.grid);

    app.live(0, &left_click(click_at)).await?;
    app.before_view();
    let Some(Value::Array(sort_by)) = app.get_watched("sort_by") else {
        bail!("expected sort_by array, got {:?}", app.get_watched("sort_by"));
    };
    assert!(sort_by.is_empty(), "third click clears sort: {sort_by:?}");

    // Drive the filter text_input (focus it via click, then type "0[12]").
    let input_at = Point::new(200.0, table_y - 35.0);
    app.live(0, &left_click(input_at)).await?;
    for ch in ["0", "[", "1", "2", "]"] {
        app.live(0, &[char_key(ch)]).await?;
    }
    assert_eq!(app.get_watched("pattern"), Some(&Value::from("0[12]")));
    app.before_view();
    let snap = app.data_table_snapshot(0).context("filtered snapshot")?;
    assert_eq!(snap.row_basenames, vec!["sensor-01", "sensor-02"]);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn data_table_calculated_computes_sum_via_on_update() -> Result<()> {
    let mut app = ExampleApp::load("data_table_calculated").await?;
    app.wait_until(
        |app| {
            let Some(s) = app.data_table_snapshot(0) else { return false };
            if s.row_basenames.len() != 3 {
                return false;
            }
            let (Some(ai), Some(bi), Some(si)) = (
                s.col_names.iter().position(|c| c == "A"),
                s.col_names.iter().position(|c| c == "B"),
                s.col_names.iter().position(|c| c == "sum"),
            ) else {
                return false;
            };
            s.grid.iter().all(|row| {
                let (Ok(a), Ok(b), Ok(sum)) = (
                    row[ai].parse::<i64>(),
                    row[bi].parse::<i64>(),
                    row[si].parse::<i64>(),
                ) else {
                    return false;
                };
                a + b == sum
            })
        },
        "all 3 calculated rows to satisfy A + B == sum",
    )
    .await?;
    app.render_first_frames();
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn checkbox_example_toggles_state() -> Result<()> {
    let mut app = InteractiveApp::load("checkbox").await?;
    app.watch("dark_mode").await?;
    app.render_all();
    assert_eq!(app.get_watched("dark_mode"), Some(&Value::Bool(true)));
    // First checkbox sits below 30px padding + 24px title + 15px spacing (~75px y).
    app.live(0, &left_click(Point::new(45.0, 82.0))).await?;
    assert_eq!(app.get_watched("dark_mode"), Some(&Value::Bool(false)));
    Ok(())
}
