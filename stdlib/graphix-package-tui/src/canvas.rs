use super::{
    BoundsV, ColorV, LineV, MarkerV, PointV, TuiW, TuiWidget, clip::clip_line,
    compile_list_in, reconcile_batch,
};
use anyhow::{Context, Result};
use async_trait::async_trait;
use graphix_compiler::{
    BindId,
    expr::ExprId,
    rt::{GXBatch, GXHandle, Ref, TRef},
};
use netidx::publisher::{FromValue, Value};
use netidx_derive::FromValue;
use ratatui::{
    Frame,
    layout::Rect,
    widgets::canvas::{
        Canvas, Circle, Context as CanvasContext, Line, Points, Rectangle,
    },
};

#[derive(Clone)]
struct CanvasLineV(Line);

impl FromValue for CanvasLineV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            color: ColorV,
            x1: f64,
            x2: f64,
            y1: f64,
            y2: f64,
        }
        let Fields { color, x1, x2, y1, y2 } = v.cast_to()?;
        Ok(Self(Line { x1, y1, x2, y2, color: color.0 }))
    }
}

#[derive(Clone)]
struct CanvasCircleV(Circle);

impl FromValue for CanvasCircleV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            color: ColorV,
            radius: f64,
            x: f64,
            y: f64,
        }
        let Fields { color, radius, x, y } = v.cast_to()?;
        Ok(Self(Circle { x, y, radius, color: color.0 }))
    }
}

#[derive(Clone)]
struct CanvasRectangleV(Rectangle);

impl FromValue for CanvasRectangleV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            color: ColorV,
            height: f64,
            width: f64,
            x: f64,
            y: f64,
        }
        let Fields { color, height, width, x, y } = v.cast_to()?;
        Ok(Self(Rectangle { x, y, width, height, color: color.0 }))
    }
}

/// The finite points: ratatui paints a NaN at the canvas edge.
#[derive(Clone)]
struct CanvasPointsV {
    color: ColorV,
    coords: Vec<(f64, f64)>,
}

impl FromValue for CanvasPointsV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            color: ColorV,
            coords: Option<Vec<PointV>>,
        }
        let Fields { color, coords } = v.cast_to()?;
        let coords = coords
            .unwrap_or_default()
            .into_iter()
            .filter_map(|PointV(x, y)| (x.is_finite() && y.is_finite()).then_some((x, y)))
            .collect();
        Ok(Self { color, coords })
    }
}

#[derive(Clone, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct CanvasLabelV {
    line: LineV,
    x: f64,
    y: f64,
}

#[derive(Clone, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum ShapeV {
    Line(CanvasLineV),
    Circle(CanvasCircleV),
    Rectangle(CanvasRectangleV),
    Points(CanvasPointsV),
    Label(CanvasLabelV),
}

impl ShapeV {
    /// Whether the shape's coordinates are numbers ratatui can place.
    fn finite(&self) -> bool {
        let all = |cs: &[f64]| cs.iter().all(|c| c.is_finite());
        match self {
            ShapeV::Line(CanvasLineV(l)) => all(&[l.x1, l.y1, l.x2, l.y2]),
            ShapeV::Circle(CanvasCircleV(c)) => all(&[
                c.x,
                c.y,
                c.radius,
                c.x - c.radius,
                c.x + c.radius,
                c.y - c.radius,
                c.y + c.radius,
                2.0 * c.radius,
            ]),
            ShapeV::Rectangle(CanvasRectangleV(r)) => {
                all(&[r.x, r.y, r.width, r.height, r.x + r.width, r.y + r.height])
            }
            ShapeV::Label(l) => all(&[l.x, l.y]),
            ShapeV::Points(_) => true,
        }
    }

    fn draw(&self, ctx: &mut CanvasContext, x: [f64; 2], y: [f64; 2]) {
        match self {
            _ if !self.finite() => {}
            ShapeV::Line(CanvasLineV(l)) => {
                if let Some([(x1, y1), (x2, y2)]) =
                    clip_line((l.x1, l.y1), (l.x2, l.y2), x, y)
                {
                    ctx.draw(&Line { x1, y1, x2, y2, color: l.color });
                }
            }
            ShapeV::Circle(s) => ctx.draw(&s.0),
            ShapeV::Rectangle(s) => ctx.draw(&s.0),
            ShapeV::Points(s) => {
                ctx.draw(&Points { coords: &s.coords, color: s.color.0 });
            }
            ShapeV::Label(s) => {
                ctx.print(s.x, s.y, s.line.0.clone());
            }
        }
    }
}

graphix_compiler::rt::props! {
    struct Props {
        background_color: Option<ColorV>,
        marker: Option<MarkerV>,
        x_bounds: BoundsV,
        y_bounds: BoundsV,
    }
}

pub(super) struct CanvasW {
    gx: GXHandle,
    p: Props,
    shapes_ref: Ref,
    shapes: Vec<(Value, TRef<ShapeV>)>,
}

impl CanvasW {
    fn compile_shape(b: &mut GXBatch<'_>, id: Value) -> Result<TRef<ShapeV>> {
        TRef::new(b.compile_ref(id.cast_to::<BindId>()?)?)
    }

    pub(super) fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<TuiW> {
        let p = Props::compile_in(b, &v).context("canvas")?;
        let shapes_ref = b.compile_field(&v, "shapes")?;
        let mut t = Self { gx: b.handle().clone(), p, shapes_ref, shapes: Vec::new() };
        if let Some(v) = t.shapes_ref.last.clone() {
            compile_list_in(b, v, &mut t.shapes, Self::compile_shape)?;
        }
        Ok(TuiW::new(t))
    }

    async fn set_shapes(&mut self, v: Value) -> Result<()> {
        self.shapes_ref.last = None;
        reconcile_batch(
            &self.gx,
            &mut self.shapes,
            v.clone().cast_to()?,
            Self::compile_shape,
        )
        .await?;
        self.shapes_ref.last = Some(v);
        Ok(())
    }
}

#[async_trait]
impl TuiWidget for CanvasW {
    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("canvas")?;
        if self.shapes_ref.id == id {
            if self.shapes_ref.last.as_ref() == Some(v) {
                return Ok(None);
            }
            return Ok(Some(Box::pin(self.set_shapes(v.clone()))));
        }
        for (_, s) in &mut self.shapes {
            s.update_changed(id, v).context("canvas shape")?;
        }
        Ok(None)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let bounds = |b: Option<BoundsV>| b.map_or([0.0, 0.0], |b| [b.min, b.max]);
        let mut canvas = Canvas::default()
            .x_bounds(bounds(p.x_bounds.t))
            .y_bounds(bounds(p.y_bounds.t));
        if let Some(Some(c)) = p.background_color.t {
            canvas = canvas.background_color(c.0);
        }
        if let Some(Some(m)) = p.marker.t {
            canvas = canvas.marker(m.0);
        }
        let shapes = &self.shapes;
        canvas = canvas.paint(|ctx| {
            for shape in shapes.iter().filter_map(|(_, s)| s.t.as_ref()) {
                shape.draw(ctx, bounds(p.x_bounds.t), bounds(p.y_bounds.t));
            }
        });
        frame.render_widget(canvas, rect);
        Ok(())
    }
}

#[cfg(test)]
#[path = "canvas_test.rs"]
mod tests;
