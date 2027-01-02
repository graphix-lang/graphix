use graphix_compiler::{
    BindId, ExecCtx, Refs,
    expr::ExprId,
    node::{
        coretraits::with_value_hooks,
        place::{Path, read_path},
    },
    reference,
};
use netidx_value::Value;

/// Subscribes an `Apply` node directly to a Graphix `&T` reference cell so live
/// parameter tuning happens without rebuilding the enclosing effect or send struct.
#[derive(Debug)]
pub(crate) struct RefWatch {
    cell: BindId,
    root: BindId,
    path: Path,
    watch_cell: bool,
    last: Option<Value>,
}

impl RefWatch {
    pub(crate) fn bind(ctx: &mut ExecCtx<'_>, top_id: ExprId, cell: BindId) -> Self {
        let (root, path) = ctx.ref_target(cell);
        let path = path.clone();
        let watch_cell = cell != root && ctx.rt.ref_path(&cell).is_some();
        ctx.ref_var(root, top_id);
        if watch_cell {
            ctx.ref_var(cell, top_id);
        }
        let last = read_current(ctx, root, &path);
        Self { cell, root, path, watch_cell, last }
    }

    /// Re-bind to `cell` (possibly the same cell). Returns `true` if the resolved
    /// value changed relative to the previous observation.
    pub(crate) fn rebind(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        top_id: ExprId,
        cell: BindId,
    ) -> bool {
        if cell == self.cell {
            return self.poll(ctx, top_id);
        }
        let prev = self.last.take();
        self.release(ctx, top_id);
        *self = Self::bind(ctx, top_id, cell);
        self.last.is_some() && self.last != prev
    }

    /// Check whether the watched reference (or its dynamic place address) updated.
    /// Returns `true` iff a new non-bottom value differs from the last observed one.
    pub(crate) fn poll(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) -> bool {
        if self.watch_cell {
            let (new_root, new_path) = ctx.ref_target(self.cell);
            if new_root != self.root || new_path != &self.path {
                let new_path = new_path.clone();
                if new_root != self.root {
                    ctx.unref_var(self.root, top_id);
                    self.root = new_root;
                    ctx.ref_var(self.root, top_id);
                }
                self.path = new_path;
            }
        }
        let cur = read_current(ctx, self.root, &self.path);
        match cur {
            Some(v) if self.last.as_ref() != Some(&v) => {
                self.last = Some(v);
                true
            }
            _ => false,
        }
    }

    pub(crate) fn cell(&self) -> BindId {
        self.cell
    }

    pub(crate) fn value(&self) -> Option<&Value> {
        self.last.as_ref()
    }

    pub(crate) fn release(&mut self, ctx: &mut ExecCtx<'_>, top_id: ExprId) {
        ctx.unref_var(self.root, top_id);
        if self.watch_cell {
            ctx.unref_var(self.cell, top_id);
        }
    }

    pub(crate) fn refs(&self, refs: &mut Refs) {
        refs.read(self.root);
        if self.watch_cell {
            refs.read(self.cell);
        }
    }
}

pub(crate) fn ref_cell(v: &Value) -> Option<BindId> {
    reference::cell(v)
}

fn read_current(ctx: &mut ExecCtx<'_>, root: BindId, path: &Path) -> Option<Value> {
    let base = match ctx.event.variables.get(&root) {
        Some(tv) => {
            if tv.tag().is_bottom() {
                return None;
            }
            tv.value_cloned()
        }
        None => ctx.rt.store_value(&root)?,
    };
    if path.is_empty() {
        Some(base)
    } else {
        with_value_hooks(ctx, || read_path(&base, path.iter())).ok()
    }
}
