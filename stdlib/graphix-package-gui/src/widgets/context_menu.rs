use super::{
    Child, GuiW, GuiWidget, IcedElement, context_menu_widget::OwnedContextMenu,
    menu_bar::MenuItems,
};
use anyhow::{Context, Result};
use futures::try_join;
use graphix_compiler::expr::ExprId;
use graphix_compiler::rt::GXHandle;
use netidx::publisher::Value;

pub(crate) struct ContextMenuW {
    gx: GXHandle,
    child: Child,
    items: MenuItems,
}

impl ContextMenuW {
    pub(crate) async fn compile(gx: GXHandle, source: Value) -> Result<GuiW> {
        let (child, items) = try_join!(
            Child::field(&gx, &source, "child"),
            MenuItems::field(&gx, &source, "items"),
        )
        .context("context_menu")?;
        Ok(GuiW::new(Self { gx: gx.clone(), child, items }))
    }
}

impl GuiWidget for ContextMenuW {
    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut GuiW)) {
        f(&mut self.child.w);
    }

    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = false;
        changed |= self
            .child
            .update(rt, &self.gx, id, v)
            .context("context_menu child recompile")?;
        changed |=
            self.items.update(rt, &self.gx, id, v).context("context_menu items")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        OwnedContextMenu::new(self.child.w.view(), self.items.descs()).into()
    }
}
