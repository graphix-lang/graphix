use super::GuiTestHarness;
use crate::widgets::{Child, Children};
use anyhow::Result;
use graphix_compiler::rt::Ref;
use graphix_package_core::testing::find_bind_id;
use netidx::{protocol::valarray::ValArray, publisher::Value};

async fn fixture() -> Result<GuiTestHarness> {
    GuiTestHarness::new(
        r#"
        use gui::text::text;
        let mut size = 0.0;
        let good = text(#size: &16.0, &"good");
        let bad = text(#size: &size, &"bad");
        let source = [good];
        let proposed = [good, bad];
        let single = good;
        let repair = |t: Any| size <- t ~ 16.0;
        let result = text(&"fixture")
    "#,
    )
    .await
}

async fn named_ref(h: &GuiTestHarness, name: &str) -> Result<Ref> {
    h.f.gx.compile_ref(find_bind_id(&h.f.compiled.env, name)?).await
}

#[tokio::test(flavor = "multi_thread")]
async fn children_survive_a_failed_recompile_and_retry() -> Result<()> {
    let mut h = fixture().await?;
    let source = named_ref(&h, "test::source").await?;
    let proposed = named_ref(&h, "test::proposed").await?.last.clone().unwrap();
    let mut children: Children = Children::compile(&h.f.gx, source).await?;
    let (id, original) = (children.r.id, children.r.last.clone());
    let rt = tokio::runtime::Handle::current();
    for _ in 0..2 {
        assert!(
            tokio::task::block_in_place(|| children.update(&rt, &h.f.gx, id, &proposed))
                .is_err()
        );
        assert_eq!(children.ws.len(), 1);
        assert_eq!(children.r.last, original);
    }
    let repair = h.compile_named_callable("test::repair").await?;
    h.call_callback(repair, ValArray::from_iter([Value::Null])).await?;
    assert!(
        tokio::task::block_in_place(|| children.update(&rt, &h.f.gx, id, &proposed))?
    );
    assert_eq!(children.ws.len(), 2);
    assert_eq!(children.r.last, Some(proposed));
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn a_single_child_survives_a_failed_recompile_and_retry() -> Result<()> {
    let mut h = fixture().await?;
    let source = named_ref(&h, "test::single").await?;
    let proposed = named_ref(&h, "test::bad").await?.last.clone().unwrap();
    let mut child = Child::compile(&h.f.gx, source).await?;
    let (id, original) = (child.r.id, child.r.last.clone());
    let rt = tokio::runtime::Handle::current();
    for _ in 0..2 {
        assert!(
            tokio::task::block_in_place(|| child.update(&rt, &h.f.gx, id, &proposed))
                .is_err()
        );
        assert_eq!(child.r.last, original);
    }
    let repair = h.compile_named_callable("test::repair").await?;
    h.call_callback(repair, ValArray::from_iter([Value::Null])).await?;
    assert!(tokio::task::block_in_place(|| child.update(&rt, &h.f.gx, id, &proposed))?);
    assert_eq!(child.r.last, Some(proposed));
    Ok(())
}

/// A result that changes rebuilds the harness's root, as a window's
/// content is rebuilt.
#[tokio::test(flavor = "multi_thread")]
async fn a_changed_result_rebuilds_the_root() -> Result<()> {
    use crate::widgets::canvas::CanvasW;
    let mut h = GuiTestHarness::new(
        r#"
        use gui::{color, canvas::canvas};
        let n = 0;
        let line = `Line({from: {x: 0.0, y: 0.0}, to: {x: 1.0, y: 1.0}, color: color(#r: 1.0)$, width: 1.0});
        let result = select n { 0 => canvas(&[]), _ => canvas(&[line]) }
    "#,
    )
    .await?;
    let shapes = |h: &GuiTestHarness| {
        h.root.w.as_any().downcast_ref::<CanvasW>().expect("a canvas").shape_count()
    };
    assert_eq!(shapes(&h), Some(0));
    h.set_var("test::n", Value::I64(1))?;
    h.drain().await?;
    assert_eq!(shapes(&h), Some(1));
    Ok(())
}

/// A table whose cell changes its widget keeps the cells beside it.
#[tokio::test(flavor = "multi_thread")]
async fn a_changed_cell_keeps_its_row_siblings() -> Result<()> {
    use crate::widgets::{table::TableW, text::TextW};
    let mut h = GuiTestHarness::new(
        r#"
        use gui::{text::text, text_input::text_input, table::{table, table_column}};
        let n = 0;
        let a = text(&"a");
        let b = select n { 0 => text(&"b"), _ => text_input(&"c") };
        let result = table(&[table_column(&text(&"A")), table_column(&text(&"B"))], &[[a, b]])
    "#,
    )
    .await?;
    let first = |h: &GuiTestHarness| {
        let t = h.root.w.as_any().downcast_ref::<TableW>().expect("a table");
        assert_eq!(t.rows.ws.len(), 2);
        let a = t.rows.ws[0].1.as_any().downcast_ref::<TextW>().expect("text");
        a.content_ref()
    };
    let before = first(&h);
    h.set_var("test::n", Value::I64(1))?;
    assert!(h.drain().await?, "the changed cell changes the table");
    assert_eq!(first(&h), before, "the unchanged cell is kept");
    Ok(())
}

/// Nested widget trees compile in one `with_batch` rebuild; a pure reorder
/// compiles nothing; a deep failure inside a batch leaves existing nested
/// children and their live refs intact, and retrying after repair keeps the
/// unchanged subtree and compiles the fresh ones.
#[tokio::test(flavor = "multi_thread")]
async fn nested_tree_batches_compiles_and_survives_partial_failure() -> Result<()> {
    use crate::widgets::{self, GuiW, text::TextW};
    use graphix_compiler::{expr::ExprId, rt::GXEvent};
    use graphix_package_core::testing;
    use poolshark::local::LPooled;

    fn leaf_texts(
        w: &mut GuiW,
        out: &mut LPooled<Vec<(ExprId, Option<String>, Option<f32>)>>,
    ) {
        let mut had_children = false;
        w.for_each_child_mut(&mut |c| {
            had_children = true;
            leaf_texts(c, out);
        });
        if !had_children && let Some(t) = w.as_any().downcast_ref::<TextW>() {
            out.push((t.content_ref(), t.content().map(str::to_string), t.text_size()));
        }
    }

    let mut h = GuiTestHarness::new(
        r#"
        use gui::{
            button::button,
            column::column,
            container::container,
            row::row,
            text::text,
        };
        let mut size = 0.0;
        let label = "before";
        let mut clicks = 0;
        let kept = container(&column(&[text(&label)]));
        let sibling = row(&[text(&"sib")]);
        let fresh_ok = container(&button(#on_press: |c| on c { clicks <- clicks + 1 }, &text(&"btn")));
        let fresh_bad = column(&[row(&[text(&"deep-ok"), text(#size: &size, &"deep-bad")])]);
        let pure_nested = column(&[
            row(&[container(&text(&label)), container(&text(&"a"))]),
            row(&[container(&text(&"b")), container(&text(&"c"))]),
        ]);
        let source = [kept, sibling];
        let reordered = [sibling, kept];
        let proposed = [kept, fresh_ok, fresh_bad];
        let repair = |t: Any| size <- t ~ 16.0;
        let result = text(&"fixture")
    "#,
    )
    .await?;

    // 1. A 4-level nested pure-ref tree compiles in a single runtime rebuild
    //    and cleans up every ref on drop.
    let pure_val = named_ref(&h, "test::pure_nested").await?.last.clone().unwrap();
    h.f.gx.wait_idle().await?;
    let base_stats = h.f.gx.env_stats().await?;
    let rebuilds_before = h.f.gx.control().rebuilds();
    let mut pure_w = widgets::compile(h.f.gx.clone(), pure_val).await?;
    assert_eq!(
        h.f.gx.control().rebuilds() - rebuilds_before,
        1,
        "entire nested widget tree should compile in one batch rebuild"
    );
    let mut pure_leaves = LPooled::take();
    leaf_texts(&mut pure_w, &mut pure_leaves);
    assert_eq!(pure_leaves.len(), 4);
    drop(pure_w);
    h.f.gx.wait_idle().await?;
    assert_eq!(h.f.gx.env_stats().await?, base_stats);

    // 2. Reordering Children keeps every subtree with zero batch rebuilds.
    let source = named_ref(&h, "test::source").await?;
    let reordered = named_ref(&h, "test::reordered").await?.last.clone().unwrap();
    let proposed = named_ref(&h, "test::proposed").await?.last.clone().unwrap();
    let mut children: Children = Children::compile(&h.f.gx, source).await?;
    let id = children.r.id;
    let mut before_kept = LPooled::take();
    leaf_texts(&mut children.ws[0].1, &mut before_kept);
    assert_eq!(before_kept.len(), 1);
    let kept_ref_id = before_kept[0].0;
    let rt = tokio::runtime::Handle::current();

    let rebuilds_before_reorder = h.f.gx.control().rebuilds();
    assert!(tokio::task::block_in_place(|| {
        children.update(&rt, &h.f.gx, id, &reordered)
    })?);
    assert_eq!(
        h.f.gx.control().rebuilds(),
        rebuilds_before_reorder,
        "pure reorder should not round-trip to the runtime"
    );
    let mut after_reorder = LPooled::take();
    leaf_texts(&mut children.ws[1].1, &mut after_reorder);
    assert_eq!(after_reorder[0].0, kept_ref_id);

    // 3. Partial failure deep inside a fresh nested subtree (after an earlier
    //    fresh nested subtree with a callable succeeded) leaves existing
    //    children intact and their live runtime refs delivering updates.
    for _ in 0..2 {
        assert!(
            tokio::task::block_in_place(|| {
                children.update(&rt, &h.f.gx, id, &proposed)
            })
            .is_err()
        );
        assert_eq!(children.ws.len(), 2);
        assert_eq!(children.r.last.as_ref(), Some(&reordered));
    }
    h.f.gx.wait_idle().await?;
    while h.f.rx.try_recv().is_ok() {}
    h.set_var("test::label", Value::from("survived"))?;
    let gx = h.f.gx.clone();
    let (delivered, _) = testing::drain_events(&gx, &mut h.f.rx, async |e| match e {
        GXEvent::Updated(eid, v) => {
            tokio::task::block_in_place(|| children.update(&rt, &gx, eid, &v))
        }
        GXEvent::Idle | GXEvent::Env(_) => Ok(false),
    })
    .await?;
    assert!(delivered, "live ref in kept subtree should still receive runtime updates");
    let mut after_fail = LPooled::take();
    leaf_texts(&mut children.ws[1].1, &mut after_fail);
    assert_eq!(after_fail[0].0, kept_ref_id);
    assert_eq!(after_fail[0].1.as_deref(), Some("survived"));

    // 4. Repairing the failing nested leaf and retrying keeps `kept` and
    //    compiles both fresh nested subtrees in one batch.
    let repair = h.compile_named_callable("test::repair").await?;
    h.call_callback(repair, ValArray::from_iter([Value::Null])).await?;
    assert!(tokio::task::block_in_place(|| {
        children.update(&rt, &h.f.gx, id, &proposed)
    })?);
    assert_eq!(children.ws.len(), 3);
    assert_eq!(children.r.last.as_ref(), Some(&proposed));

    let mut kept_after = LPooled::take();
    leaf_texts(&mut children.ws[0].1, &mut kept_after);
    assert_eq!(kept_after[0].0, kept_ref_id);
    assert_eq!(kept_after[0].1.as_deref(), Some("survived"));

    let mut ok_after = LPooled::take();
    leaf_texts(&mut children.ws[1].1, &mut ok_after);
    assert_eq!(ok_after.len(), 1);
    assert_eq!(ok_after[0].1.as_deref(), Some("btn"));

    let mut bad_after = LPooled::take();
    leaf_texts(&mut children.ws[2].1, &mut bad_after);
    assert_eq!(bad_after.len(), 2);
    assert_eq!(bad_after[0].1.as_deref(), Some("deep-ok"));
    assert_eq!(bad_after[1].1.as_deref(), Some("deep-bad"));
    assert_eq!(bad_after[1].2, Some(16.0));
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn a_thousand_widgets_receive_their_updates() -> Result<()> {
    use crate::widgets::text::TextW;
    use compact_str::format_compact;
    use poolshark::local::LPooled;
    use std::fmt::Write;

    let mut code: LPooled<String> = LPooled::take();
    code.push_str("use gui::{text::text, column::column}; let value = \"before\"; let result = column(&[");
    for i in 0..1000 {
        if i > 0 {
            code.push(',');
        }
        write!(code, "text(&\"[value]-{i}\")")?;
    }
    code.push_str("])");
    let mut h = GuiTestHarness::new(&code).await?;
    let mut ids: LPooled<Vec<_>> = LPooled::take();
    h.root.w.for_each_child_mut(&mut |w| {
        ids.push(w.as_any().downcast_ref::<TextW>().unwrap().content_ref());
    });
    assert_eq!(ids.len(), 1000);
    let rt = tokio::runtime::Handle::current();
    let values: LPooled<Vec<_>> = (0..ids.len())
        .map(|i| Value::String(format_compact!("one-{i}").as_str().into()))
        .collect();
    for (id, value) in ids.iter().zip(values.iter()) {
        assert!(super::update_widget(&mut h.root, &h.f.gx, &rt, *id, value)?);
    }
    let mut expected = values.iter();
    h.root.w.for_each_child_mut(&mut |w| {
        assert_eq!(
            w.as_any().downcast_ref::<TextW>().unwrap().content(),
            match expected.next().unwrap() {
                Value::String(s) => Some(s.as_str()),
                _ => unreachable!(),
            }
        );
    });
    h.set_var("test::value", Value::String(arcstr::literal!("runtime")))?;
    h.drain().await?;
    let mut index = 0;
    h.root.w.for_each_child_mut(&mut |w| {
        assert_eq!(
            w.as_any().downcast_ref::<TextW>().unwrap().content(),
            Some(format_compact!("runtime-{index}").as_str())
        );
        index += 1;
    });
    Ok(())
}
