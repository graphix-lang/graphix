//! Subscription dispatch for the data table: cell and sort subscriptions,
//! table application, and sorting.
//!
//! `SharedCells` owns every netidx subscription this widget creates.
//! The dispatch task stores raw `Value`s keyed by `SubId`; the render
//! path looks cells up through `(Path, col) → SubId` and formats only
//! what is drawn.

use super::{
    AIndexMap, DataTableW, DisplayMode, Handler, ROW_NAME_KEY, VALUE_COL_KEY,
    types::{
        ColumnState, ColumnType, SortDirection, SourceEntry, cell_path, format_value,
        numeric_key, parse_ref_width, parse_selection, parse_table_columns,
        push_sparkline_point, row_basename, value_to_f64,
    },
};
use ahash::{AHashMap, AHashSet};

use arcstr::ArcStr;
use futures::channel::mpsc;
use graphix_compiler::{
    BindId,
    rt::{Callable, CallableId, GXBatch, GXHandle, Ref},
};
use log::warn;
use netidx::{
    path::Path,
    protocol::valarray::ValArray,
    publisher::Value,
    subscriber::{Dval, Event, SubId, UpdatesFlags},
};
use netidx_derive::FromValue;
use netidx_value::Num;
use nohash::IntMap;
use parking_lot::Mutex;
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use smallvec::SmallVec;
use std::{
    cmp::Ordering as CmpOrdering,
    collections::VecDeque,
    sync::{
        Arc, LazyLock, Weak,
        atomic::{AtomicBool, Ordering},
    },
    time::Instant,
};

fn grid_columns(
    columns: &AIndexMap<ArcStr, ColumnState>,
    visible: (usize, usize),
) -> impl Iterator<Item = (&ArcStr, &ColumnState)> {
    const BUFFER: usize = 2;
    let start = visible.0.saturating_sub(BUFFER);
    let end = visible.1.saturating_add(BUFFER).min(columns.len());
    columns
        .get_range(start..end)
        .into_iter()
        .flat_map(|slice| slice.iter())
        .filter(|(_, c)| c.is_subscribed())
}

#[derive(Default)]
pub(super) struct SubscriptionWindow {
    rows: LPooled<AHashSet<Path>>,
    columns: LPooled<AHashMap<ArcStr, Option<f64>>>,
}

/// One role a subscription plays. netidx dedupes subscriptions by
/// path, so one `SubId` plays several roles when a cell is both
/// displayed and listed in `sort_by`.
#[derive(Clone, PartialEq)]
pub(super) enum SubRole {
    /// A cell shown. `col_name` is `VALUE_COL_KEY` for
    /// `DisplayMode::Value`; `sparkline_history_secs` is set for
    /// sparkline columns.
    Grid { row_path: Path, col_name: ArcStr, sparkline_history_secs: Option<f64> },
    /// A cell sorted by: the dispatch task sets `sort_col_dirty` on its
    /// every update. The key itself is read through the `cells` index.
    SortMarker { row_path: Path, col_name: ArcStr },
}

impl SubRole {
    fn is_grid(&self, row: &Path, col: &str, history: Option<f64>) -> bool {
        matches!(self, SubRole::Grid { row_path, col_name, sparkline_history_secs } if row_path == row && col_name == col && *sparkline_history_secs == history)
    }

    fn is_sort_of(&self, row: &Path, col: &str) -> bool {
        matches!(self, SubRole::SortMarker { row_path, col_name } if row_path == row && col_name == col)
    }
}

/// All roles for a single `SubId`.
pub(super) type SubRoles = SmallVec<[SubRole; 2]>;

/// State of `SharedCells`, locked once per dispatch batch.
pub(super) struct SharedCellsInner {
    /// Owns every subscription; dropping a `Dval` cancels it.
    pub(super) dvals: IntMap<SubId, Dval>,
    /// Most recent raw `Value` from each subscription; formatted only
    /// at draw / sort time.
    pub(super) values: IntMap<SubId, Value>,
    /// Display-string cache, filled at render time and evicted by the
    /// dispatch task when the value changes.
    pub(super) formatted: IntMap<SubId, ArcStr>,
    /// `(row_path, col_name)` → `SubId`, one entry per live
    /// subscription.
    pub(super) cells: AHashMap<(Path, ArcStr), SubId>,
    /// Roles played by each subscription; every update fans out to
    /// each role.
    pub(super) routing: IntMap<SubId, SubRoles>,
    /// Sparkline history per `(row_path, col_name)`; keyed by identity
    /// so it survives row reordering.
    pub(super) sparklines: AHashMap<(Path, ArcStr), GPooled<VecDeque<(Instant, f64)>>>,
    /// Latest `on_update` callable id, read by the dispatch task at
    /// the start of each batch.
    pub(super) on_update: Option<CallableId>,
    #[cfg(test)]
    role_checks: std::cell::Cell<usize>,
}

impl SharedCellsInner {
    fn new() -> Self {
        Self {
            dvals: IntMap::default(),
            values: IntMap::default(),
            formatted: IntMap::default(),
            cells: AHashMap::default(),
            routing: IntMap::default(),
            sparklines: AHashMap::default(),
            on_update: None,
            #[cfg(test)]
            role_checks: std::cell::Cell::new(0),
        }
    }

    /// The display string for `id`, cached; `None` if no value is
    /// known.
    pub(super) fn formatted_for(&mut self, id: SubId) -> Option<ArcStr> {
        if let Some(s) = self.formatted.get(&id) {
            return Some(s.clone());
        }
        let v = self.values.get(&id)?;
        let s = format_value(v);
        self.formatted.insert(id, s.clone());
        Some(s)
    }

    /// Whether the cell `(row, col)` has a role `has`.
    fn has_role(&self, row: &Path, col: &ArcStr, has: impl Fn(&SubRole) -> bool) -> bool {
        #[cfg(test)]
        self.role_checks.set(self.role_checks.get() + 1);
        self.cells
            .get(&(row.clone(), col.clone()))
            .and_then(|id| self.routing.get(id))
            .is_some_and(|roles| roles.iter().any(has))
    }

    /// Take the cell's grid role away: the subscription it leaves playing
    /// no role, which the caller forgets once it has subscribed what it
    /// wants ([`Self::forget_unplayed`]).
    fn remove_grid(&mut self, row: &Path, col: &ArcStr) -> Option<SubId> {
        let key = (row.clone(), col.clone());
        let id = self.cells.get(&key).copied()?;
        let roles = self.routing.get_mut(&id)?;
        roles.retain(|role| !matches!(role, SubRole::Grid { row_path, col_name, .. } if row_path == row && col_name == col));
        let keeps_cell = roles.iter().any(|role| match role {
            SubRole::Grid { row_path, col_name, .. }
            | SubRole::SortMarker { row_path, col_name } => {
                row_path == row && col_name == col
            }
        });
        if !keeps_cell {
            self.cells.remove(&key);
        }
        if roles.is_empty() {
            self.routing.remove(&id);
            return Some(id);
        }
        None
    }

    /// Drop each of `ids` that plays no role any more, with its value.
    fn forget_unplayed(&mut self, ids: &[SubId]) {
        for id in ids.iter().filter(|id| !self.routing.contains_key(id)) {
            self.dvals.remove(id);
            self.values.remove(id);
            self.formatted.remove(id);
        }
    }

    /// Move the roles from `previous` to `next`: drop the roles nothing
    /// wants, subscribe what is missing, then drop the subscriptions left
    /// playing no role. One whose role changes (a cell's history window, a
    /// shown cell becoming a sort key) stays live meanwhile, so its new
    /// role takes the value it holds.
    fn reconcile(
        &mut self,
        previous: &SubscriptionWindow,
        next: &SubscriptionWindow,
        sort: Option<(&AHashMap<Path, usize>, &AHashSet<ArcStr>)>,
        mut subscribe: impl FnMut(&mut Self, &Path, &ArcStr, SubRole),
    ) {
        let full = sort.is_some();
        let mut unplayed: LPooled<Vec<SubId>> = LPooled::take();
        if let Some((rows, sort_cols)) = sort {
            self.routing.retain(|id, roles| {
                roles.retain(|r| match &*r {
                    SubRole::Grid { row_path, col_name, .. } => {
                        next.rows.contains(row_path)
                            && next
                                .columns
                                .get(col_name)
                                .is_some_and(|hs| r.is_grid(row_path, col_name, *hs))
                    }
                    SubRole::SortMarker { row_path, col_name } => {
                        rows.contains_key(row_path) && sort_cols.contains(col_name)
                    }
                });
                if roles.is_empty() {
                    unplayed.push(*id)
                }
                !roles.is_empty()
            });
            let routing = &self.routing;
            self.cells.retain(|_, id| routing.contains_key(id));
        } else {
            for row in previous.rows.iter() {
                for (col, hs) in previous.columns.iter() {
                    if !next.rows.contains(row) || next.columns.get(col) != Some(hs) {
                        unplayed.extend(self.remove_grid(row, col));
                    }
                }
            }
        }
        for row in next.rows.iter().filter(|p| Path::is_absolute(p)) {
            for (col, hs) in next.columns.iter().filter(|(col, hs)| {
                full || !previous.rows.contains(row)
                    || previous.columns.get(*col) != Some(*hs)
            }) {
                if !self.has_role(row, col, |r| r.is_grid(row, col, *hs)) {
                    subscribe(
                        self,
                        row,
                        col,
                        SubRole::Grid {
                            row_path: row.clone(),
                            col_name: col.clone(),
                            sparkline_history_secs: *hs,
                        },
                    );
                }
            }
        }
        if let Some((rows, sort_cols)) = sort {
            for row in rows.keys().filter(|p| Path::is_absolute(p)) {
                for col in sort_cols {
                    if !self.has_role(row, col, |r| r.is_sort_of(row, col)) {
                        subscribe(
                            self,
                            row,
                            col,
                            SubRole::SortMarker {
                                row_path: row.clone(),
                                col_name: col.clone(),
                            },
                        );
                    }
                }
            }
        }
        self.forget_unplayed(&unplayed)
    }

    /// The cell's live value, if it has one.
    pub(super) fn live_value(&self, row: &Path, col: &ArcStr) -> Option<&Value> {
        let id = self.cells.get(&(row.clone(), col.clone()))?;
        self.values.get(id)
    }
}

pub(super) struct SharedCells {
    pub(super) inner: Mutex<SharedCellsInner>,
    /// Set by the dispatch task when a grid cell changes; polled by
    /// `before_view`.
    pub(super) dirty: AtomicBool,
    /// Set by the dispatch task when a sort-column value changes;
    /// polled by `before_view`.
    pub(super) sort_col_dirty: AtomicBool,
    /// Runtime handle for firing `on_update` from the dispatch task.
    pub(super) gx: GXHandle,
}

impl SharedCells {
    pub(super) fn new(gx: GXHandle) -> Self {
        Self {
            inner: Mutex::new(SharedCellsInner::new()),
            dirty: AtomicBool::new(false),
            sort_col_dirty: AtomicBool::new(false),
            gx,
        }
    }
}

/// The one background task processing every subscription update for
/// this widget. Holds the cells weakly and exits when the widget
/// drops. `on_update` is called under the lock, so once the widget
/// swaps the callable no call reaches the one it retires.
pub(super) fn spawn_dispatch_task(
    rt: &tokio::runtime::Handle,
    cells: &Arc<SharedCells>,
    mut rx: mpsc::Receiver<GPooled<Vec<(SubId, Event)>>>,
) {
    let cells: Weak<SharedCells> = Arc::downgrade(cells);
    rt.spawn(async move {
        use futures::StreamExt;
        while let Some(mut batch) = rx.next().await {
            let Some(cells) = cells.upgrade() else { return };
            let now = Instant::now();
            let mut grid_dirty = false;
            let mut sort_dirty = false;
            {
                let mut inner = cells.inner.lock();
                let inner = &mut *inner;
                for (sub_id, event) in batch.drain(..) {
                    if !inner.dvals.contains_key(&sub_id) {
                        continue;
                    }
                    let v = match event {
                        Event::Update(v) => Some(v),
                        Event::Unsubscribed => None,
                    };
                    match &v {
                        Some(v) => inner.values.insert(sub_id, v.clone()),
                        None => inner.values.remove(&sub_id),
                    };
                    inner.formatted.remove(&sub_id);
                    let Some(roles) = inner.routing.get(&sub_id) else { continue };
                    for role in roles.iter() {
                        match role {
                            SubRole::SortMarker { .. } => sort_dirty = true,
                            SubRole::Grid { .. } => {
                                grid_dirty = true;
                                if let Some(v) = &v {
                                    deliver_to_grid(
                                        &cells.gx,
                                        &mut inner.sparklines,
                                        inner.on_update,
                                        role,
                                        v,
                                        now,
                                    )
                                }
                            }
                        }
                    }
                }
            }
            if grid_dirty {
                cells.dirty.store(true, Ordering::Relaxed);
            }
            if sort_dirty {
                cells.sort_col_dirty.store(true, Ordering::Relaxed);
            }
            if (grid_dirty || sort_dirty)
                && let Some(w) = crate::REDRAW_WAKER.get()
            {
                w.wake();
            }
        }
    });
}

/// Deliver `v` to the cell `role` shows in the grid: a point on its
/// sparkline, then `on_update`, whose call refuses a value its `#value:
/// Primitive` does not hold (a map).
fn deliver_to_grid(
    gx: &GXHandle,
    sparklines: &mut AHashMap<(Path, ArcStr), GPooled<VecDeque<(Instant, f64)>>>,
    on_update: Option<CallableId>,
    role: &SubRole,
    v: &Value,
    now: Instant,
) {
    let SubRole::Grid { row_path, col_name, sparkline_history_secs } = role else {
        return;
    };
    if let Some(hs) = sparkline_history_secs
        && let Some(f) = value_to_f64(v)
    {
        let h = sparklines
            .entry((row_path.clone(), col_name.clone()))
            .or_insert_with(GPooled::take);
        push_sparkline_point(h, now, f, *hs);
    }
    if let Some(cid) = on_update {
        let path = Value::String(cell_path(row_path, col_name));
        let _ = gx.call(cid, ValArray::from_iter([path, v.clone()]));
    }
}

/// A row's sort key in one column: numbers before text, numbers
/// exactly ([`Num`]), a duration or a datetime as its nanoseconds,
/// text by its bytes.
#[derive(PartialEq)]
enum SortKey {
    Num(Num),
    Text(ArcStr),
}

impl SortKey {
    fn of_value(v: &Value) -> Self {
        match v {
            Value::Duration(v) => Self::Num(Num::Int(v.as_nanos() as i128)),
            Value::DateTime(v) => Self::Num(Num::Int(
                v.timestamp() as i128 * 1_000_000_000
                    + v.timestamp_subsec_nanos() as i128,
            )),
            Value::String(s) => {
                match Num::parse(s).or_else(|| numeric_key(s).map(Num::Float)) {
                    Some(n) => Self::Num(n),
                    None => Self::Text(s.clone()),
                }
            }
            v => match Num::of(v) {
                Some(n) => Self::Num(n),
                None => Self::Text(format_value(v)),
            },
        }
    }

    fn cmp(&self, other: &Self) -> CmpOrdering {
        match (self, other) {
            (Self::Num(a), Self::Num(b)) => a.cmp(b),
            (Self::Num(_), Self::Text(_)) => CmpOrdering::Less,
            (Self::Text(_), Self::Num(_)) => CmpOrdering::Greater,
            (Self::Text(a), Self::Text(b)) => a.cmp(b),
        }
    }
}

impl DataTableW {
    /// Parse the table ref value and rebuild the rows and columns in
    /// place; the subscriptions are reconciled after, by
    /// `update_subscriptions`. The view, the selection and an edit stay
    /// where they are while their rows and columns do.
    ///
    /// Returns the names of columns whose refs/callables still need
    /// compiling.
    pub(super) fn apply_table_sync(&mut self) -> LPooled<Vec<ArcStr>> {
        let mut pending: LPooled<Vec<ArcStr>> = LPooled::take();
        self.table_rows.clear();
        self.subscriptions_changed = true;
        self.selection =
            self.selection_ref.last.as_ref().map(parse_selection).unwrap_or_default();
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Table {
            columns: Value,
            rows: Value,
        }
        let table = self
            .table_ref
            .last
            .as_ref()
            .filter(|v| **v != Value::Null)
            .and_then(|v| v.clone().cast_to::<Table>().ok());
        let (columns, rows) = match table {
            Some(Table { columns, rows }) => (columns, rows),
            None => {
                if self.table_ref.last.as_ref().is_some_and(|v| *v != Value::Null) {
                    warn!("failed to parse table value");
                }
                (Value::Null, Value::Null)
            }
        };
        let mut new_specs = parse_table_columns(&columns);
        let mut rows_raw: LPooled<Vec<Value>> =
            rows.cast_to::<LPooled<Vec<Value>>>().unwrap_or_default();
        self.table_rows.extend(rows_raw.drain(..).filter_map(|v| match v {
            Value::String(s) => Some(Path::from(s)),
            _ => None,
        }));
        let mut existing: LPooled<AHashMap<ArcStr, ColumnState>> =
            self.columns.drain(..).collect();
        for spec in new_specs.drain(..) {
            let entry = match existing.remove(&spec.name) {
                Some(mut prev) => {
                    let prev_cb = prev.spec.callback_value.as_ref().cloned();
                    if prev_cb != spec.callback_value {
                        prev.callback = None;
                    }
                    if prev.spec.source_bid != spec.source_bid {
                        prev.source = None;
                    }
                    if prev.spec.width_bid != spec.width_bid {
                        prev.width_ref = None;
                        prev.ref_width = None;
                    }
                    if prev.spec.on_resize_bid != spec.on_resize_bid {
                        prev.on_resize = None;
                    }
                    prev.spec = spec;
                    prev
                }
                None => ColumnState::new(spec),
            };
            self.columns.insert(entry.spec.name.clone(), entry);
        }
        self.cached_col_widths.lock().retain(|name, _| {
            name == &ROW_NAME_KEY
                || name == &VALUE_COL_KEY
                || self.columns.contains_key(name)
        });
        for (name, c) in self.columns.iter() {
            let needs = (c.callback.is_none() && c.spec.callback_value.is_some())
                || (c.source.is_none() && c.spec.source_bid.is_some())
                || (c.width_ref.is_none() && c.spec.width_bid.is_some())
                || (c.on_resize.is_none() && c.spec.on_resize_bid.is_some());
            if needs {
                pending.push(name.clone());
            }
        }
        self.mode = if self.columns.is_empty() && !self.table_rows.is_empty() {
            DisplayMode::Value
        } else {
            DisplayMode::Table
        };
        self.sort_rows();
        // an edit stays open while its cell exists
        if let Some((row, col)) = &self.editing
            && (!self.table_rows.contains(row) || !self.columns.contains_key(col))
        {
            self.editing = None;
        }
        self.first_row = self.first_row.min(self.row_paths.len().saturating_sub(1));
        self.first_col = self.first_col.min(self.total_data_cols().saturating_sub(1));
        self.scroll_dirty = true;
        self.cells.sort_col_dirty.store(false, Ordering::Relaxed);
        self.cells.dirty.store(false, Ordering::Relaxed);
        pending
    }
}

struct PendingColumn {
    name: ArcStr,
    callback: Option<Value>,
    source: Option<BindId>,
    width: Option<BindId>,
    on_resize: Option<BindId>,
}

struct CompiledColumnRefs {
    name: ArcStr,
    callback: Option<Callable>,
    source: Option<SourceEntry>,
    width: Option<(Ref, Option<f32>)>,
    on_resize: Option<Handler>,
}

static PENDING_COLS: LazyLock<Pool<Vec<PendingColumn>>> =
    LazyLock::new(|| Pool::new(8, 256));
static COMPILED_COLS: LazyLock<Pool<Vec<CompiledColumnRefs>>> =
    LazyLock::new(|| Pool::new(8, 256));

/// Compile a column's uncompiled refs and callables inside a batch. A part
/// that fails is logged and left out: the column shows without it.
fn compile_column_refs(b: &mut GXBatch<'_>, col: PendingColumn) -> CompiledColumnRefs {
    let PendingColumn { name, callback, source, width, on_resize } = col;
    let fail = |what: &str, e: anyhow::Error| {
        warn!("data_table column {name}: {what}: {e:#}");
    };
    let callback = callback.and_then(|v| match b.compile_callable(v) {
        Ok(f) => Some(f),
        Err(e) => {
            fail("callback", e);
            None
        }
    });
    let source = source.and_then(|bid| match b.compile_ref(bid) {
        Ok(r) => Some(SourceEntry::new(r)),
        Err(e) => {
            fail("source", e);
            None
        }
    });
    let width = width.and_then(|bid| match b.compile_ref(bid) {
        Ok(r) => {
            let w = r.last.as_ref().and_then(parse_ref_width);
            Some((r, w))
        }
        Err(e) => {
            fail("width", e);
            None
        }
    });
    let on_resize = on_resize.and_then(|bid| match b.compile_ref(bid) {
        Ok(r) => match Handler::compile_in(b, r) {
            Ok(h) => Some(h),
            Err(e) => {
                fail("on_resize", e);
                None
            }
        },
        Err(e) => {
            fail("on_resize", e);
            None
        }
    });
    CompiledColumnRefs { name, callback, source, width, on_resize }
}

impl DataTableW {
    fn pending_column(&self, name: &ArcStr) -> Option<PendingColumn> {
        let c = self.columns.get(name)?;
        let spec = &c.spec;
        let bid = |missing: bool, bid: Option<BindId>| bid.filter(|_| missing);
        Some(PendingColumn {
            name: name.clone(),
            callback: spec.callback_value.clone().filter(|_| c.callback.is_none()),
            source: bid(c.source.is_none(), spec.source_bid),
            width: bid(c.width_ref.is_none(), spec.width_bid),
            on_resize: bid(c.on_resize.is_none(), spec.on_resize_bid),
        })
    }

    fn apply_compiled_column(&mut self, compiled: CompiledColumnRefs) {
        let Some(c) = self.columns.get_mut(&compiled.name) else { return };
        if let Some(f) = compiled.callback {
            c.callback = Some(f);
        }
        if let Some(s) = compiled.source {
            c.source = Some(s);
        }
        if let Some((r, w)) = compiled.width {
            c.ref_width = w;
            c.width_ref = Some(r);
        }
        if let Some(h) = compiled.on_resize {
            c.on_resize = Some(h);
        }
    }

    /// Compile every column returned by `apply_table_sync` inside an active
    /// runtime batch.
    pub(super) fn compile_pending_columns_in(
        &mut self,
        b: &mut GXBatch<'_>,
        pending: LPooled<Vec<ArcStr>>,
    ) {
        for name in pending.iter() {
            if let Some(spec) = self.pending_column(name) {
                let compiled = compile_column_refs(b, spec);
                self.apply_compiled_column(compiled);
            }
        }
    }

    /// Compile every column returned by `apply_table_sync` in a single
    /// runtime batch. Callers skip it when `pending` is empty: their
    /// `Handle::block_on` panics inside a runtime context (a test's
    /// runtime), whatever the future.
    pub(super) fn compile_pending_columns(
        &mut self,
        rt: &tokio::runtime::Handle,
        pending: LPooled<Vec<ArcStr>>,
    ) {
        let mut specs = PENDING_COLS.take();
        specs.extend(pending.iter().filter_map(|name| self.pending_column(name)));
        if specs.is_empty() {
            return;
        }
        let gx = self.gx.clone();
        match rt.block_on(gx.with_batch(move |b| {
            let mut out = COMPILED_COLS.take();
            out.reserve(specs.len());
            for spec in specs.drain(..) {
                out.push(compile_column_refs(b, spec));
            }
            out
        })) {
            Ok(mut compiled) => {
                for c in compiled.drain(..) {
                    self.apply_compiled_column(c);
                }
            }
            Err(e) => warn!("data_table columns: {e:#}"),
        }
    }

    /// Whether the column's cells come from netidx: a column the table
    /// lacks, which only `sort_by` can name, is read from netidx too.
    fn subscribes(&self, col: &str) -> bool {
        self.columns.get(col).is_none_or(|c| c.is_subscribed())
    }

    /// Reconcile the subscriptions with what the table shows and sorts
    /// by: drop every role nothing wants (a cell outside the window, a
    /// column gone or no longer from netidx, a sort column dropped),
    /// then subscribe what is missing. Sparkline histories of rows and
    /// columns gone are dropped.
    pub(super) fn update_subscriptions(&mut self) {
        let (s, e) = self.subscription_row_range();
        let mut window: LPooled<AHashSet<Path>> = LPooled::take();
        window.extend(self.row_paths[s.min(e)..e].iter().cloned());
        let columns = self.display_col_range();
        self.subscription_columns = columns;
        let full = std::mem::take(&mut self.subscriptions_changed);
        let mut sort_cols: LPooled<AHashSet<ArcStr>> = LPooled::take();
        if full {
            sort_cols.extend(
                self.sort_by
                    .iter()
                    .map(|s| s.column.clone())
                    .filter(|c| self.subscribes(c)),
            );
        }
        let mut shown: LPooled<AHashMap<ArcStr, Option<f64>>> = LPooled::take();
        match self.mode {
            DisplayMode::Table => {
                for (name, c) in grid_columns(&self.columns, columns) {
                    let hs = match &c.spec.typ {
                        ColumnType::Sparkline { history_seconds, .. } => {
                            Some(*history_seconds)
                        }
                        _ => None,
                    };
                    shown.insert(name.clone(), hs);
                }
            }
            DisplayMode::Value => {
                shown.insert(VALUE_COL_KEY.clone(), None);
            }
        }
        let window = SubscriptionWindow { rows: window, columns: shown };
        let mut inner = self.cells.inner.lock();
        inner.reconcile(
            &self.subscription_window,
            &window,
            full.then_some((&self.row_indices, &sort_cols)),
            |inner, row, col, role| {
                self.subscribe_cell(
                    inner,
                    row,
                    col,
                    Path::from(cell_path(row, col)),
                    role,
                )
            },
        );
        if full {
            inner.sparklines.retain(|(row, col), _| {
                self.row_indices.contains_key(row)
                    && self.columns.get(col).is_some_and(|c| {
                        matches!(c.spec.typ, ColumnType::Sparkline { .. })
                    })
            });
        }
        self.subscription_window = window;
    }

    /// Subscribe `path` for the cell `(row, col)` in `role`; a role the
    /// subscription already plays (a row listed twice) is not added again.
    /// A new subscription delivers its current value when it arrives; a
    /// role new to a standing one is delivered the value it holds.
    fn subscribe_cell(
        &self,
        inner: &mut SharedCellsInner,
        row: &Path,
        col: &ArcStr,
        path: Path,
        role: SubRole,
    ) {
        let dval = self.subscriber.subscribe(path);
        let id = dval.id();
        let roles = inner.routing.entry(id).or_insert_with(SubRoles::new);
        let added = !roles.contains(&role);
        if added {
            roles.push(role.clone());
        }
        inner.cells.insert((row.clone(), col.clone()), id);
        match inner.dvals.entry(id) {
            std::collections::hash_map::Entry::Vacant(e) => {
                dval.updates(UpdatesFlags::BEGIN_WITH_LAST, self.update_tx.clone());
                e.insert(dval);
            }
            std::collections::hash_map::Entry::Occupied(_) => {
                if added && let Some(v) = inner.values.get(&id) {
                    deliver_to_grid(
                        &self.cells.gx,
                        &mut inner.sparklines,
                        inner.on_update,
                        &role,
                        v,
                        Instant::now(),
                    )
                }
            }
        }
    }

    /// Push each sparkline column's fallback as a point into the history
    /// of every cell that never subscribes (a virtual row's, or a stored
    /// source's): every such cell of `fired`, the column whose source just
    /// gave a value, and a first point to any other that has none yet. A
    /// subscribed cell's history holds only its own values.
    pub(super) fn push_defaults_to_sparklines(&self, fired: Option<&ArcStr>) {
        if self.mode != DisplayMode::Table {
            return;
        }
        let now = Instant::now();
        let mut inner = self.cells.inner.lock();
        for (col_name, c) in self.columns.iter() {
            let ColumnType::Sparkline { history_seconds, .. } = c.spec.typ else {
                continue;
            };
            for row_path in self.table_rows.iter() {
                if c.is_subscribed() && Path::is_absolute(row_path) {
                    continue;
                }
                let Some(f) =
                    self.default_value_f64_for(col_name, row_basename(row_path))
                else {
                    continue;
                };
                let key = (row_path.clone(), col_name.clone());
                if fired != Some(col_name) && inner.sparklines.contains_key(&key) {
                    continue;
                }
                let history = inner.sparklines.entry(key).or_insert_with(GPooled::take);
                push_sparkline_point(history, now, f, history_seconds);
            }
        }
    }

    fn index_rows(&mut self) {
        self.row_indices.clear();
        for (i, row) in self.row_paths.iter().enumerate() {
            self.row_indices.entry(row.clone()).or_insert(i);
        }
        self.selection.reindex(&self.row_indices, self.mode, &self.columns);
    }

    /// The rows in display order: the table's own order sorted, stably,
    /// by the sort columns, or the table's order when there are none.
    pub(super) fn sort_rows(&mut self) {
        self.row_paths.clear();
        if self.sort_by.is_empty() {
            self.row_paths.extend(self.table_rows.iter().cloned());
            self.index_rows();
            self.cells.dirty.store(true, Ordering::Relaxed);
            return;
        }
        let n_keys = self.sort_by.len();
        let mut keys: LPooled<Vec<SortKey>> = LPooled::take();
        let inner = self.cells.inner.lock();
        for row in self.table_rows.iter() {
            for sb in self.sort_by.iter() {
                let value =
                    self.raw_cell_value(&inner, row, &sb.column).unwrap_or(&Value::Null);
                keys.push(SortKey::of_value(value));
            }
        }
        drop(inner);
        let mut order: LPooled<Vec<usize>> = (0..self.table_rows.len()).collect();
        order.sort_by(|&a, &b| {
            for (k, sb) in self.sort_by.iter().enumerate() {
                let cmp = keys[a * n_keys + k].cmp(&keys[b * n_keys + k]);
                if cmp != CmpOrdering::Equal {
                    return match sb.direction {
                        SortDirection::Ascending => cmp,
                        SortDirection::Descending => cmp.reverse(),
                    };
                }
            }
            CmpOrdering::Equal
        });
        self.row_paths.extend(order.iter().map(|&i| self.table_rows[i].clone()));
        self.index_rows();
        self.cells.dirty.store(true, Ordering::Relaxed);
    }
}

#[cfg(test)]
#[path = "subscriptions_test.rs"]
mod test;
