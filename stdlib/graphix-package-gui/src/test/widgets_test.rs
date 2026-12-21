use super::{GuiTestHarness, IMPORTS, gui_harness as harness};
use anyhow::Result;
use netidx::publisher::Value;

/// The widget built from `decls` and `widget` takes the update when the
/// program writes `value` to `var`, and draws after it.
async fn reacts(decls: &str, widget: &str, var: &str, value: Value) -> Result<()> {
    let code = format!("{IMPORTS};\n{decls};\nlet result = {widget}");
    let mut h = GuiTestHarness::new(&code).await?;
    h.drain().await?;
    h.render();
    h.set_var(var, value)?;
    assert!(h.drain().await?, "writing {var} changes the widget");
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn text_renders() -> Result<()> {
    let mut h = harness(r#"text(&"hello world")"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn text_with_styling() -> Result<()> {
    let mut h = harness(r#"text(#size: &24.0, #width: &`Fill, &"styled")"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn button_renders() -> Result<()> {
    let mut h = harness(r#"button(#on_press: |_| null, &text(&"Click me"))"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn checkbox_renders() -> Result<()> {
    let mut h = harness(r#"checkbox(#label: &"Accept", &false)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn toggler_renders() -> Result<()> {
    let mut h = harness(r#"toggler(#label: &"Dark mode", &true)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn text_input_renders() -> Result<()> {
    let mut h =
        harness(r#"text_input(#placeholder: &"Type here...", &"initial")"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn slider_renders() -> Result<()> {
    let mut h = harness(r#"slider(#min: &0.0, #max: &100.0, &50.0)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn slider_with_step() -> Result<()> {
    let mut h =
        harness(r#"slider(#min: &0.0, #max: &100.0, #step: &5.0, &25.0)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn radio_renders() -> Result<()> {
    let mut h =
        harness(r#"radio(#label: &"Option A", #selected: &"option_a", &"option_a")"#)
            .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn pick_list_renders() -> Result<()> {
    let mut h = harness(
        "pick_list(\
            #selected: &\"Red\",\
            #placeholder: &\"Choose...\",\
            &[\"Red\", \"Green\", \"Blue\"])",
    )
    .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn progress_bar_renders() -> Result<()> {
    let mut h = harness(r#"progress_bar(#min: &0.0, #max: &1.0, &0.5)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn text_editor_renders() -> Result<()> {
    let mut h =
        harness(r#"text_editor(#placeholder: &"Edit...", &"Hello\nWorld")"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn row_with_children() -> Result<()> {
    let mut h =
        harness("row(#spacing: &10.0, &[text(&\"Left\"), text(&\"Right\")])").await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn column_with_children() -> Result<()> {
    let mut h =
        harness("column(#spacing: &10.0, &[text(&\"Top\"), text(&\"Bottom\")])").await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn container_renders() -> Result<()> {
    let mut h =
        harness("container(#halign: &`Center, #valign: &`Center, &text(&\"Centered\"))")
            .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn scrollable_renders() -> Result<()> {
    let mut h = harness(r#"scrollable(&text(&"Scrollable content"))"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn space_renders() -> Result<()> {
    let mut h = harness(r#"space(#width: &`Fill, #height: &`Fixed(20.0))"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn horizontal_rule_renders() -> Result<()> {
    let mut h = harness(r#"horizontal_rule(#height: &2.0)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn vertical_rule_renders() -> Result<()> {
    let mut h = harness(r#"vertical_rule(#width: &2.0)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn stack_renders() -> Result<()> {
    let mut h = harness("stack(&[text(&\"Background\"), text(&\"Foreground\")])").await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn tooltip_renders() -> Result<()> {
    let mut h = harness(
        "tooltip(#tip: &text(&\"Tooltip text\"), #position: &`Top, &text(&\"Hover me\"))",
    )
    .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn vertical_slider_renders() -> Result<()> {
    let mut h = harness(r#"vertical_slider(#min: &0.0, #max: &100.0, &50.0)"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn combo_box_renders() -> Result<()> {
    let mut h = harness(
        "combo_box(\
            #selected: &\"Alpha\",\
            #placeholder: &\"Pick one\",\
            &[\"Alpha\", \"Beta\", \"Gamma\"])",
    )
    .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn mouse_area_renders() -> Result<()> {
    let mut h =
        harness("mouse_area(#on_press: |_| null, &text(&\"Click zone\"))").await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn text_with_reactive_ref() -> Result<()> {
    reacts(
        r#"let msg = "hello""#,
        r#"text(&msg)"#,
        "test::msg",
        Value::String("bye".into()),
    )
    .await
}

#[tokio::test(flavor = "current_thread")]
async fn nested_widget_with_reactive_ref() -> Result<()> {
    reacts(
        r#"let label = "initial""#,
        r#"container(&column(&[text(&label), button(&text(&"btn"))]))"#,
        "test::label",
        Value::String("next".into()),
    )
    .await
}

#[tokio::test(flavor = "current_thread")]
async fn slider_with_reactive_ref() -> Result<()> {
    reacts(
        r#"let val = 25.0"#,
        r#"slider(#min: &0.0, #max: &100.0, &val)"#,
        "test::val",
        Value::F64(75.0),
    )
    .await
}

#[tokio::test(flavor = "current_thread")]
async fn checkbox_with_reactive_value() -> Result<()> {
    reacts(
        r#"let checked = false"#,
        r#"checkbox(#label: &"Check me", &checked)"#,
        "test::checked",
        Value::Bool(true),
    )
    .await
}

#[tokio::test(flavor = "current_thread")]
async fn toggler_with_reactive_value() -> Result<()> {
    reacts(
        r#"let toggled = false"#,
        r#"toggler(#label: &"Toggle me", &toggled)"#,
        "test::toggled",
        Value::Bool(true),
    )
    .await
}

#[tokio::test(flavor = "current_thread")]
async fn text_input_with_reactive_value() -> Result<()> {
    reacts(
        r#"let val = """#,
        r#"text_input(#placeholder: &"Type...", &val)"#,
        "test::val",
        Value::String("typed".into()),
    )
    .await
}

#[tokio::test(flavor = "current_thread")]
async fn pick_list_with_reactive_selection() -> Result<()> {
    reacts(r#"let sel = "Red""#, r#"pick_list(#selected: &sel, #placeholder: &"Choose", &["Red", "Green", "Blue"])"#, "test::sel", Value::String("Blue".into())).await
}

#[tokio::test(flavor = "multi_thread")]
async fn row_with_reactive_children() -> Result<()> {
    reacts(
        r#"let n = 1;
let items = select n { 1 => [text(&"one")], _ => [text(&"one"), text(&"two")] }"#,
        r#"row(&items)"#,
        "test::n",
        Value::I64(2),
    )
    .await
}

fn assert_pixel(px: &[u8], width: u32, x: u32, y: u32, rgb: [u8; 3]) {
    let at = &px[((y * width + x) * 4) as usize..][..3];
    let near = at.iter().zip(rgb).all(|(a, b)| a.abs_diff(b) <= 8);
    assert!(near, "pixel ({x}, {y}) is {at:?}, not {rgb:?}");
}

#[tokio::test(flavor = "current_thread")]
async fn image_renders() -> Result<()> {
    let mut h = harness(
        r#"image(#width: &`Fixed(100.0), #height: &`Fixed(100.0),
                 &`Rgba({ width: u32:1, height: u32:1, pixels: bytes:/wAA/w== }))"#,
    )
    .await?;
    let px = h.screenshot(100, 100);
    assert_pixel(&px, 100, 50, 50, [255, 0, 0]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn svg_renders() -> Result<()> {
    let mut h = harness(
        r##"image(#width: &`Fixed(100.0), #height: &`Fixed(100.0),
                  &`Svg("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><rect width=\"100\" height=\"100\" fill=\"#00ff00\"/></svg>"))"##,
    )
    .await?;
    let px = h.screenshot(100, 100);
    assert_pixel(&px, 100, 50, 50, [0, 255, 0]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn grid_renders() -> Result<()> {
    let mut h = harness(
        r##"grid(
            #columns: &`Fixed(2),
            #width: &200.0,
            #height: &`EvenlyDistribute(`Fixed(100.0)),
            &[
                image(#width: &`Fill, #height: &`Fill,
                      &`Svg("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><rect width=\"100\" height=\"100\" fill=\"#ff0000\"/></svg>")),
                image(#width: &`Fill, #height: &`Fill,
                      &`Svg("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><rect width=\"100\" height=\"100\" fill=\"#0000ff\"/></svg>"))
            ])"##,
    )
    .await?;
    let px = h.screenshot(200, 100);
    assert_pixel(&px, 200, 50, 50, [255, 0, 0]);
    assert_pixel(&px, 200, 150, 50, [0, 0, 255]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn grid_with_params() -> Result<()> {
    let mut h = harness(
        r##"grid(
            #columns: &`Fluid(100.0),
            #spacing: &10.0,
            #width: &200.0,
            #height: &`AspectRatio(1.0),
            &[
                image(#width: &`Fill, #height: &`Fill, #content_fit: &`Fill,
                      &`Svg("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><rect width=\"100\" height=\"100\" fill=\"#ff0000\"/></svg>")),
                image(#width: &`Fill, #height: &`Fill, #content_fit: &`Fill,
                      &`Svg("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><rect width=\"100\" height=\"100\" fill=\"#00ff00\"/></svg>")),
                image(#width: &`Fill, #height: &`Fill, #content_fit: &`Fill,
                      &`Svg("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><rect width=\"100\" height=\"100\" fill=\"#0000ff\"/></svg>"))
            ])"##,
    )
    .await?;
    let px = h.screenshot(220, 220);
    assert_pixel(&px, 220, 40, 40, [255, 0, 0]);
    assert_pixel(&px, 220, 100, 40, [0, 0, 0]);
    assert_pixel(&px, 220, 150, 40, [0, 255, 0]);
    assert_pixel(&px, 220, 40, 150, [0, 0, 255]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn qr_code_renders() -> Result<()> {
    let mut h = harness(r#"qr_code(&"hello")"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn qr_code_with_cell_size() -> Result<()> {
    let mut h = harness(r#"qr_code(#cell_size: &4.0, &"test data")"#).await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn markdown_renders() -> Result<()> {
    let mut h = harness(r##"markdown(&"# Hello\n**bold**")"##).await?;
    let px = h.screenshot(200, 100);
    assert!(
        px.chunks_exact(4).any(|p| p[0] > 16 || p[1] > 16 || p[2] > 16),
        "markdown must draw visible text pixels"
    );
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn markdown_with_params() -> Result<()> {
    use iced_core::{Point, Size};
    let code = format!(
        "{IMPORTS};\n\
         let mut opened = \"\";\n\
         let result = markdown(\
             #on_link: |url| opened <- url,\
             #text_size: &18.0,\
             #spacing: &10.0,\
             &\"\\[Click Here\\](https://example.com)\")"
    );
    let mut h = GuiTestHarness::with_viewport(&code, Size::new(300.0, 80.0)).await?;
    h.watch("test::opened").await?;
    let msgs = h.click(Point::new(20.0, 10.0));
    super::expect_call_with_args(&msgs, |a| {
        a.first() == Some(&Value::from("https://example.com"))
    });
    h.dispatch_calls(&msgs).await?;
    assert_eq!(h.get_watched("test::opened"), Some(&Value::from("https://example.com")));
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn table_renders() -> Result<()> {
    let mut h = harness(
        "table(\
            &[table_column(&text(&\"Name\")), table_column(&text(&\"Value\"))],\
            &[[text(&\"a\"), text(&\"1\")]])",
    )
    .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn table_with_params() -> Result<()> {
    let mut h = harness(
        "table(\
            #padding: &8.0,\
            #separator: &1.0,\
            &[table_column(#halign: &`Right, &text(&\"Col\"))],\
            &[[text(&\"val\")]])",
    )
    .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn menu_bar_renders() -> Result<()> {
    let mut h = harness(
        "menu::bar(&[\
            menu::menu(&\"File\", &[\
                menu::action(#on_click: |_| null, &\"New\"),\
                menu::divider(),\
                menu::action(&\"Quit\")\
            ])\
        ])",
    )
    .await?;
    h.render();
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn context_menu_renders() -> Result<()> {
    let mut h = harness(
        "menu::context_menu(\
            &[menu::action(#on_click: |_| null, &\"Copy\"), menu::divider()],\
            &text(&\"Right-click me\"))",
    )
    .await?;
    h.render();
    Ok(())
}

/// Sizes text cannot be laid out at are refused as updates and the last
/// good ones kept.
#[tokio::test(flavor = "current_thread")]
async fn bad_text_sizes_are_refused() -> Result<()> {
    use crate::widgets::text::TextW;

    let retained_value = |h: &GuiTestHarness| {
        let text = h.root.w.as_any().downcast_ref::<TextW>().expect("text");
        text.text_size().expect("explicit text size")
    };
    for (decls, widget, var, bad) in [
        ("let s = 16.0", r#"text(#size: &s, &"t")"#, "test::s", Value::F64(0.0)),
        ("let s = 16.0", r#"text(#size: &s, &"t")"#, "test::s", Value::F64(-2.0)),
    ] {
        let code = format!("{IMPORTS};\n{decls};\nlet result = {widget}");
        let mut h = GuiTestHarness::new(&code).await?;
        h.drain().await?;
        let good = retained_value(&h);
        h.set_var(var, bad.clone())?;
        assert!(h.drain().await.is_err(), "{widget} takes {bad:?}");
        assert_eq!(retained_value(&h), good, "{widget} retains its last good value");
        h.render();
    }
    Ok(())
}

#[test]
fn image_sources_compare_by_content() {
    use crate::types::ImageSourceV;
    let a = iced_core::Bytes::from_static(b"png bytes");
    let b = iced_core::Bytes::from(b"png bytes".to_vec());
    assert!(ImageSourceV::Bytes(a.clone()).same_as(&ImageSourceV::Bytes(a.clone())));
    assert!(ImageSourceV::Bytes(a.clone()).same_as(&ImageSourceV::Bytes(b)));
    let c = iced_core::Bytes::from_static(b"other");
    assert!(!ImageSourceV::Bytes(a).same_as(&ImageSourceV::Bytes(c)));
    assert!(
        !ImageSourceV::Path("a.png".into()).same_as(&ImageSourceV::Svg("a.png".into()))
    );
}

#[test]
fn an_svg_path_is_known_by_its_extension_in_any_case() {
    use crate::types::ImageSourceV;
    for p in ["a.svg", "Logo.SVG", "x/b.Svgz"] {
        assert!(ImageSourceV::Path(p.into()).is_svg(), "{p} is an svg");
    }
    for p in ["a.png", "svg", "a.svg.png"] {
        assert!(!ImageSourceV::Path(p.into()).is_svg(), "{p} is not an svg");
    }
}

#[test]
fn an_image_source_shares_the_value_text() -> Result<()> {
    use crate::types::ImageSourceV;
    use arcstr::{ArcStr, literal};
    use graphix_compiler::rep;
    use netidx::publisher::FromValue;
    rep::register();
    let text: ArcStr = "<svg></svg>".into();
    let ImageSourceV::Path(p) = ImageSourceV::from_value(Value::String(text.clone()))?
    else {
        panic!("a string is a path")
    };
    assert!(ArcStr::ptr_eq(&p, &text));
    let svg = rep::make_variant(literal!("Svg"), [Value::String(text.clone())]);
    let ImageSourceV::Svg(s) = ImageSourceV::from_value(svg)? else {
        panic!("`Svg is inline svg")
    };
    assert!(ArcStr::ptr_eq(&s, &text));
    Ok(())
}

#[test]
fn integer_payloads_are_range_checked_not_wrapped() -> Result<()> {
    use crate::types::{GridColumnsV, LengthV};
    use arcstr::literal;
    use graphix_compiler::rep;
    use iced_core::Length;
    use netidx::publisher::FromValue;
    rep::register();
    let cols = |n: i64| {
        GridColumnsV::from_value(rep::make_variant(literal!("Fixed"), [Value::I64(n)]))
    };
    let portion = |n: i64| {
        LengthV::from_value(rep::make_variant(literal!("FillPortion"), [Value::I64(n)]))
            .map(|l| l.0)
    };
    assert!(matches!(cols(2)?, GridColumnsV::Fixed(2)));
    for n in [0, -1, i64::MIN] {
        assert!(cols(n).is_err(), "Fixed({n}) columns is refused");
    }
    assert_eq!(portion(1)?, Length::FillPortion(1));
    assert_eq!(portion(255)?, Length::FillPortion(255));
    for n in [0, -1, 256, 65537, (1 << 32) + 1] {
        assert!(portion(n).is_err(), "FillPortion({n}) is refused");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn a_refused_update_does_not_drop_the_rest_of_the_batch() -> Result<()> {
    use crate::widgets::{GuiWidget, IcedElement};
    use anyhow::bail;
    use graphix_compiler::expr::ExprId;
    use graphix_compiler::rt::GXEvent;
    use poolshark::global::GPooled;
    use tokio::sync::mpsc;

    struct Counter(usize);
    impl GuiWidget for Counter {
        fn handle_update(
            &mut self,
            _: &tokio::runtime::Handle,
            _: ExprId,
            value: &Value,
        ) -> Result<bool> {
            self.0 += 1;
            if value == &Value::Bool(false) {
                bail!("refused update");
            }
            Ok(true)
        }

        fn view(&self) -> IcedElement<'_> {
            iced_widget::Space::new().into()
        }

        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
    }

    let mut h = harness(r#"text(&"test")"#).await?;
    h.drain().await?;
    h.root.w = crate::widgets::GuiW::new(Counter(0));
    let (tx, rx) = mpsc::channel(1);
    h.f.rx = rx;
    let mut batch: GPooled<Vec<GXEvent>> = GPooled::take();
    for value in [false, true] {
        batch.push(GXEvent::Updated(ExprId::new(), Value::Bool(value)));
    }
    tx.send(batch).await?;
    assert!(h.drain().await.is_err());
    assert_eq!(h.root.w.as_any().downcast_ref::<Counter>().unwrap().0, 2);
    Ok(())
}

/// A widget tree as deep as the program builds it compiles, and every
/// walk of it runs on a stack of its own, even from a thread with little
/// of one.
#[tokio::test(flavor = "current_thread")]
async fn a_deep_widget_tree_compiles_and_walks() -> Result<()> {
    use crate::widgets::{Message, MessageShell};
    use graphix_compiler::expr::ExprId;
    let code = format!(
        "{IMPORTS};\nlet label = \"x\";\nlet result = array::fold(\
         array::init(1000, |i| i), text(&label), |acc, i| container(&acc))"
    );
    let mut h = GuiTestHarness::new(&code).await?;
    h.set_var("test::label", Value::from("y"))?;
    assert!(h.drain().await?, "the leaf takes the update");
    let (rt, w) = (h.rt_handle.clone(), &mut h.root.w);
    std::thread::scope(|s| {
        std::thread::Builder::new()
            .stack_size(128 << 10)
            .spawn_scoped(s, move || -> Result<()> {
                w.handle_update(&rt, ExprId::new(), &Value::Null)?;
                let message = Message::ComboText(ExprId::new(), String::new());
                w.on_message(&message, &mut MessageShell::default());
                w.idle();
                w.take_ops(&mut Vec::new());
                w.before_view();
                let el = w.view();
                graphix_types::stack::ensure_sufficient(|| drop(el));
                Ok(())
            })?
            .join()
            .expect("the walks ran")
    })
}

/// A window's frame of a 300-deep container chain, iced's layout, update
/// and draw included, runs on a stack the event loop's size.
#[test]
fn a_deep_widget_tree_draws() -> Result<()> {
    let code = format!(
        "{IMPORTS};\nlet result = array::fold(\
         array::init(300, |i| i), text(&\"x\"), |acc, i| container(&acc))"
    );
    std::thread::Builder::new()
        .stack_size(8 << 20)
        .spawn(move || -> Result<()> {
            let rt =
                tokio::runtime::Builder::new_current_thread().enable_all().build()?;
            rt.block_on(async {
                let mut h = GuiTestHarness::new(&code).await?;
                h.render();
                Ok(())
            })
        })?
        .join()
        .expect("the frame ran")
}
