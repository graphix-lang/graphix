use super::{
    BATCH_VALUES, DirectionV, FlexV, SizeReport, TuiW, TuiWidget, compile_in,
    update_children,
    validate::{Dim, Index, Offset, Percent},
};
use anyhow::{Context, Result};
use async_trait::async_trait;
use graphix_compiler::{
    BindId,
    expr::ExprId,
    rt::{GXBatch, GXHandle, Ref, keep_equal},
};
use netidx::publisher::{FromValue, Value};
use netidx_derive::FromValue;
use poolshark::{global::Pool, local::LPooled};
use ratatui::{
    Frame,
    layout::{Constraint, Layout, Rect, Spacing},
};
use std::sync::LazyLock;

static FRESH_CHILDREN: LazyLock<Pool<Vec<TuiW>>> = LazyLock::new(|| Pool::new(32, 4096));
static SIZE_IDS: LazyLock<Pool<Vec<BindId>>> = LazyLock::new(|| Pool::new(32, 4096));
static SIZE_REFS: LazyLock<Pool<Vec<Ref>>> = LazyLock::new(|| Pool::new(32, 4096));

#[derive(Clone, Copy)]
pub(super) struct ConstraintV(pub Constraint);

impl FromValue for ConstraintV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        enum Repr {
            Min(Offset),
            Max(Offset),
            Length(Offset),
            Percentage(Percent),
            Ratio(Index, Index),
            Fill(Offset),
        }
        Ok(Self(match v.cast_to()? {
            Repr::Min(p) => Constraint::Min(p.0),
            Repr::Max(p) => Constraint::Max(p.0),
            Repr::Length(p) => Constraint::Length(p.0),
            Repr::Percentage(p) => Constraint::Percentage(p.0),
            Repr::Ratio(n, d) => {
                let n = n.0.min(u32::MAX as usize) as u32;
                let d = d.0.clamp(1, u32::MAX as usize) as u32;
                Constraint::Ratio(n.min(d), d)
            }
            Repr::Fill(p) => Constraint::Fill(p.0),
        }))
    }
}

#[derive(Clone)]
struct SpacingV(Spacing);

impl FromValue for SpacingV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        enum Repr {
            Space(Dim),
            Overlap(Dim),
        }
        Ok(Self(match v.cast_to()? {
            Repr::Space(p) => Spacing::Space(p.0),
            Repr::Overlap(p) => Spacing::Overlap(p.0),
        }))
    }
}

#[derive(FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct ChildV {
    child: Value,
    constraint: ConstraintV,
    size: Option<BindId>,
}

/// A child widget, kept while its `Tui` value is: its constraint and
/// size output are set in place.
struct Slot {
    size: SizeReport,
    constraint: Constraint,
    child: TuiW,
}

graphix_compiler::rt::props! {
    struct Props {
        direction: Option<DirectionV>,
        flex: Option<FlexV>,
        focused: Option<Index>,
        horizontal_margin: Option<Dim>,
        margin: Option<Dim>,
        spacing: Option<SpacingV>,
        vertical_margin: Option<Dim>,
    }
}

pub(super) struct LayoutW {
    gx: GXHandle,
    p: Props,
    /// Keyed on each child's `Tui` value.
    children: Vec<(Value, Slot)>,
    children_ref: Ref,
}

impl LayoutW {
    pub(super) fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<TuiW> {
        let p = Props::compile_in(b, &v).context("layout")?;
        let children_ref = b.compile_field(&v, "children")?;
        let mut t = Self { gx: b.handle().clone(), p, children: vec![], children_ref };
        if let Some(v) = t.children_ref.last.clone() {
            let mut children: LPooled<Vec<ChildV>> = v.cast_to()?;
            t.children.reserve(children.len());
            for c in children.drain(..) {
                let child = compile_in(b, c.child.clone()).context("compiling child")?;
                let mut size = SizeReport::none();
                size.retarget_in(b, c.size)?;
                t.children
                    .push((c.child, Slot { size, constraint: c.constraint.0, child }));
            }
        }
        Ok(TuiW::new(t))
    }

    async fn set_children(&mut self, v: Value) -> Result<()> {
        self.children_ref.last = None;
        let children: LPooled<Vec<ChildV>> = v.clone().cast_to()?;
        let mut tuis: LPooled<Vec<Value>> =
            children.iter().map(|c| c.child.clone()).collect();
        let mut kept = keep_equal(
            self.children.iter().enumerate().map(|(i, (v, _))| (v.clone(), i)),
            &tuis,
        );
        let mut to_compile = BATCH_VALUES.take();
        let mut size_ids = SIZE_IDS.take();
        for (c, k) in children.iter().zip(kept.iter()) {
            let cur_bid = k.and_then(|i| self.children[i].1.size.bid());
            if k.is_none() {
                to_compile.push(c.child.clone());
            }
            if cur_bid != c.size
                && let Some(id) = c.size
            {
                size_ids.push(id);
            }
        }
        let (mut fresh, mut size_refs) = if to_compile.is_empty() && size_ids.is_empty() {
            (None, None)
        } else {
            let (fresh, size_refs) = self
                .gx
                .with_batch(move |b| {
                    let mut fresh = FRESH_CHILDREN.take();
                    fresh.reserve(to_compile.len());
                    for v in to_compile.drain(..) {
                        fresh.push(compile_in(b, v).context("compiling child")?);
                    }
                    let mut size_refs = SIZE_REFS.take();
                    size_refs.reserve(size_ids.len());
                    for id in size_ids.drain(..) {
                        size_refs.push(b.compile_ref(id)?);
                    }
                    Ok::<_, anyhow::Error>((fresh, size_refs))
                })
                .await??;
            (Some(fresh), Some(size_refs))
        };
        let mut fresh = fresh.iter_mut().flat_map(|v| v.drain(..));
        let mut size_refs = size_refs.iter_mut().flat_map(|v| v.drain(..));
        let mut slots: LPooled<Vec<Option<Slot>>> =
            self.children.drain(..).map(|(_, s)| Some(s)).collect();
        self.children.extend(
            tuis.drain(..).zip(kept.drain(..)).zip(children.iter()).map(
                |((v, at), c)| {
                    let mut slot = match at {
                        Some(i) => slots[i].take().expect("each kept item is used once"),
                        None => Slot {
                            size: SizeReport::none(),
                            constraint: Constraint::Min(0),
                            child: fresh.next().expect("each fresh item has a result"),
                        },
                    };
                    slot.constraint = c.constraint.0;
                    if slot.size.bid() != c.size {
                        slot.size.set_ref(
                            c.size.map(|_| {
                                size_refs.next().expect("each new size has a ref")
                            }),
                        );
                    }
                    (v, slot)
                },
            ),
        );
        self.children_ref.last = Some(v);
        Ok(())
    }
}

#[async_trait]
impl TuiWidget for LayoutW {
    async fn handle_event(&mut self, v: Value) -> Result<()> {
        let focused = self.p.focused.t.flatten().map_or(0, |i| i.0);
        let idx = focused.min(self.children.len().saturating_sub(1));
        if let Some((_, c)) = self.children.get_mut(idx) {
            c.child.handle_event(v).await?;
        }
        Ok(())
    }

    fn event_in_flight(&self) -> bool {
        self.children.iter().any(|(_, c)| c.child.event_in_flight())
    }

    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("layout")?;
        if self.children_ref.id == id {
            if self.children_ref.last.as_ref() == Some(v) {
                return Ok(None);
            }
            return Ok(Some(Box::pin(self.set_children(v.clone()))));
        }
        update_children(self.children.iter_mut().map(|(_, c)| &mut c.child), id, v)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let mut layout = Layout::default();
        if let Some(Some(d)) = p.direction.t {
            layout = layout.direction(d.0);
        }
        if let Some(Some(f)) = p.flex.t {
            layout = layout.flex(f.0);
        }
        // margin sets both axes, so the per-axis margins go after it
        if let Some(Some(m)) = p.margin.t {
            layout = layout.margin(m.0);
        }
        if let Some(Some(m)) = p.horizontal_margin.t {
            layout = layout.horizontal_margin(m.0);
        }
        if let Some(Some(s)) = &p.spacing.t {
            layout = layout.spacing(s.0.clone());
        }
        if let Some(Some(m)) = p.vertical_margin.t {
            layout = layout.vertical_margin(m.0);
        }
        layout = layout.constraints(self.children.iter().map(|(_, c)| c.constraint));
        let areas = layout.split(rect);
        for (rect, (_, slot)) in areas.iter().zip(self.children.iter_mut()) {
            slot.size.report(*rect)?;
            slot.child.draw(frame, *rect)?
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;

    #[tokio::test]
    async fn set_children_preserves_existing_slots_on_error_and_recovers() -> Result<()> {
        let (f, value) = Fixture::new(
            r#"
use tui::{layout::{child, layout}, text::text};
let result = layout(&[child(#constraint: `Length(2), text(&"ok"))])
"#,
            DEFAULT_REGISTER,
            |_| {},
        )
        .await?;
        let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
            unreachable!()
        };
        let p = Props::compile(&f.gx, inner).await?;
        let children_ref = f.gx.compile_field(inner, "children").await?;
        let mut w = LayoutW { gx: f.gx.clone(), p, children: vec![], children_ref };
        let good = w.children_ref.last.clone().unwrap();
        w.set_children(good.clone()).await?;
        assert_eq!(w.children.len(), 1);
        assert_eq!(w.children[0].1.constraint, Constraint::Length(2));

        let bad_child = graphix_compiler::rep::structure([
            (arcstr::literal!("child"), Value::String(arcstr::literal!("not-a-widget"))),
            (
                arcstr::literal!("constraint"),
                graphix_compiler::rep::make_variant(
                    arcstr::literal!("Length"),
                    [Value::I64(5)],
                ),
            ),
            (arcstr::literal!("size"), Value::Null),
        ]);
        let bad =
            Value::Array(netidx::protocol::valarray::ValArray::from_iter([bad_child]));
        let err = w.set_children(bad).await.unwrap_err();
        assert!(format!("{err:#}").contains("invalid widget"), "{err:#}");
        assert_eq!(w.children.len(), 1);
        assert_eq!(w.children[0].1.constraint, Constraint::Length(2));
        assert!(w.children_ref.last.is_none());

        w.set_children(good).await?;
        assert_eq!(w.children.len(), 1);
        assert!(w.children_ref.last.is_some());
        Ok(())
    }
}
