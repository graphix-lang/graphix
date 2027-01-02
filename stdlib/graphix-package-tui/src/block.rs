use super::tag_newtype;
use super::{
    AlignmentV, ChildW, LineV, SizeReport, StyleV, TitlePositionV, TuiW, TuiWidget,
    into_borrowed_line, validate::Dim,
};
use anyhow::{Context, Result, anyhow, bail};
use async_trait::async_trait;
use graphix_compiler::{
    expr::ExprId,
    rep,
    rt::{GXBatch, GXHandle},
};
use netidx::publisher::{FromValue, Value};
use netidx_derive::FromValue;
use ratatui::{
    Frame,
    layout::Rect,
    symbols::merge::MergeStrategy,
    widgets::{Block, BorderType, Borders, Padding},
};

tag_newtype!(#[derive(Clone, Copy)] MergeStrategyV(MergeStrategy), "merge strategy", {
    "Replace" => MergeStrategy::Replace,
    "Exact" => MergeStrategy::Exact,
    "Fuzzy" => MergeStrategy::Fuzzy,
});

#[derive(Clone, Copy)]
struct BordersV(Borders);

impl FromValue for BordersV {
    fn from_value(v: Value) -> Result<Self> {
        match rep::variant(&v) {
            Some((s, [])) => match s.as_str() {
                "All" => Ok(Self(Borders::all())),
                "None" => Ok(Self(Borders::empty())),
                s => bail!("invalid borders {s}"),
            },
            _ => {
                let mut res = Borders::empty();
                let borders = rep::array_elems(&v).ok_or_else(|| {
                    anyhow!("invalid borders {}", graphix_compiler::typ::Naked(&v))
                })?;
                for b in borders.iter() {
                    match rep::bare_tag(b)? {
                        "Top" => res.insert(Borders::TOP),
                        "Right" => res.insert(Borders::RIGHT),
                        "Bottom" => res.insert(Borders::BOTTOM),
                        "Left" => res.insert(Borders::LEFT),
                        s => bail!("invalid border {s}"),
                    }
                }
                Ok(Self(res))
            }
        }
    }
}

tag_newtype!(#[derive(Clone, Copy)] BorderTypeV(BorderType), "border type", {
    "Plain" => BorderType::Plain,
    "Rounded" => BorderType::Rounded,
    "Double" => BorderType::Double,
    "Thick" => BorderType::Thick,
    "QuadrantInside" => BorderType::QuadrantInside,
    "QuadrantOutside" => BorderType::QuadrantOutside,
});

#[derive(Clone, Copy)]
struct PaddingV(Padding);

impl FromValue for PaddingV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            bottom: Dim,
            left: Dim,
            right: Dim,
            top: Dim,
        }
        let Fields { bottom, left, right, top } = v.cast_to()?;
        Ok(Self(Padding { bottom: bottom.0, left: left.0, right: right.0, top: top.0 }))
    }
}

graphix_compiler::rt::props! {
    struct Props {
        border: Option<BordersV>,
        border_style: Option<StyleV>,
        border_type: Option<BorderTypeV>,
        merge_borders: Option<MergeStrategyV>,
        padding: Option<PaddingV>,
        style: Option<StyleV>,
        title: Option<LineV>,
        title_alignment: Option<AlignmentV>,
        title_bottom: Option<LineV>,
        title_position: Option<TitlePositionV>,
        title_style: Option<StyleV>,
        title_top: Option<LineV>,
    }
}

pub(super) struct BlockW {
    gx: GXHandle,
    p: Props,
    child: ChildW,
    size: SizeReport,
}

impl BlockW {
    pub(super) fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<TuiW> {
        let p = Props::compile_in(b, &v).context("block")?;
        let child = ChildW::compile_in(b, &v, "child").context("block")?;
        let size = SizeReport::compile_in(b, &v)?;
        Ok(TuiW::new(Self { gx: b.handle().clone(), p, child, size }))
    }
}

#[async_trait]
impl TuiWidget for BlockW {
    async fn handle_event(&mut self, v: Value) -> Result<()> {
        self.child.w.handle_event(v).await
    }

    fn event_in_flight(&self) -> bool {
        self.child.w.event_in_flight()
    }

    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("block")?;
        self.child.update(&self.gx, id, v)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let mut block = Block::new();
        if let Some(Some(b)) = p.border.t {
            block = block.borders(b.0);
        }
        if let Some(Some(s)) = p.border_style.t {
            block = block.border_style(s.0);
        }
        if let Some(Some(t)) = p.border_type.t {
            block = block.border_type(t.0);
        }
        if let Some(Some(t)) = p.merge_borders.t {
            block = block.merge_borders(t.0);
        }
        if let Some(Some(pad)) = p.padding.t {
            block = block.padding(pad.0);
        }
        if let Some(Some(s)) = p.style.t {
            block = block.style(s.0);
        }
        if let Some(Some(LineV(l))) = &p.title.t {
            block = block.title(into_borrowed_line(l));
        }
        if let Some(Some(a)) = p.title_alignment.t {
            block = block.title_alignment(a.0);
        }
        if let Some(Some(LineV(l))) = &p.title_bottom.t {
            block = block.title_bottom(into_borrowed_line(l));
        }
        if let Some(Some(pos)) = p.title_position.t {
            block = block.title_position(pos.0);
        }
        if let Some(Some(s)) = p.title_style.t {
            block = block.title_style(s.0);
        }
        if let Some(Some(LineV(l))) = &p.title_top.t {
            block = block.title_top(into_borrowed_line(l));
        }
        let child_rect = block.inner(rect);
        self.size.report(child_rect)?;
        frame.render_widget(block, rect);
        self.child.w.draw(frame, child_rect)
    }
}
