use super::*;

#[test]
fn a_3d_axis_tells_its_ticks_apart() {
    let z = axis_format(Some("z"), tick_format((0.0, 0.01), None));
    let labels: Vec<String> = (0..=10).map(|k| z(&(k as f64 * 0.001))).collect();
    let mut unique = labels.clone();
    unique.dedup();
    assert_eq!(unique, labels);
    assert_eq!(z(&0.005), "z: 0.005");
    let ms = axis_format(None, tick_format((1.7e12, 1.8e12), Some(4)));
    assert!(ms(&1.75e12).len() <= 8, "{}", ms(&1.75e12));
}

mod grouped_tests {
    use super::super::*;
    use graphix_package_core::testing::{Fixture, find_bind_id};
    use plotters_backend::{BackendColor, BackendStyle, BackendTextStyle};
    use poolshark::local::LPooled;
    use std::{cell::RefCell, convert::Infallible};

    type Bar = (BackendCoord, BackendCoord, (u8, u8, u8));
    struct Recording<'a>(&'a RefCell<LPooled<Vec<Bar>>>);

    impl DrawingBackend for Recording<'_> {
        type ErrorType = Infallible;
        fn get_size(&self) -> (u32, u32) {
            (400, 300)
        }
        fn ensure_prepared(&mut self) -> Result<(), DrawingErrorKind<Infallible>> {
            Ok(())
        }
        fn present(&mut self) -> Result<(), DrawingErrorKind<Infallible>> {
            Ok(())
        }
        fn draw_pixel(
            &mut self,
            _: BackendCoord,
            _: BackendColor,
        ) -> Result<(), DrawingErrorKind<Infallible>> {
            Ok(())
        }
        fn draw_rect<S: BackendStyle>(
            &mut self,
            a: BackendCoord,
            b: BackendCoord,
            style: &S,
            fill: bool,
        ) -> Result<(), DrawingErrorKind<Infallible>> {
            if fill {
                self.0.borrow_mut().push((a, b, style.color().rgb));
            }
            Ok(())
        }
        fn draw_text<T: BackendTextStyle>(
            &mut self,
            _: &str,
            _: &T,
            _: BackendCoord,
        ) -> Result<(), DrawingErrorKind<Infallible>> {
            Ok(())
        }
        fn estimate_text_size<T: BackendTextStyle>(
            &self,
            text: &str,
            _: &T,
        ) -> Result<(u32, u32), DrawingErrorKind<Infallible>> {
            Ok((text.len() as u32 * 7, 12))
        }
    }

    #[tokio::test]
    async fn grouped_bar_geometry_and_hover() -> anyhow::Result<()> {
        let (f, _) = Fixture::new(
            r#"
            use gui::chart::{chart, bar};
            let result = chart(&[bar(&[("a", 2.0), ("b", -2.0)]),
                                 bar(&[("a", 4.0)])])
        "#,
            &[&graphix_package_core::P, &graphix_package_str::P, &crate::P],
            |_| (),
        )
        .await?;
        let r = f.gx.compile_ref(find_bind_id(&f.compiled.env, "test::result")?).await?;
        let w = crate::widgets::compile(f.gx.clone(), r.last.clone().unwrap()).await?;
        let w = w.as_any().downcast_ref::<ChartW>().unwrap();
        let rects = RefCell::new(LPooled::take());
        let area = Recording(&rects).into_drawing_area();
        assert!(draw_bar_chart(
            &mut ChartBuilder::on(&area),
            w,
            None,
            &ChartState::default().view_for(w)
        ));
        let rects = rects.borrow();
        let first = rects.iter().find(|r| r.2 == (31, 119, 180)).unwrap();
        let second = rects.iter().find(|r| r.2 == (255, 127, 14)).unwrap();
        assert!(first.1.0 < second.0.0, "overlapping bars: {first:?}, {second:?}");
        let info = w.plot_info.get().unwrap();
        let bounds = iced_core::Rectangle::with_size(iced_core::Size::new(400.0, 300.0));
        for (x, value) in [
            (0.125, Some("a: 2")),
            (0.375, Some("a: 4")),
            (0.625, Some("b: -2")),
            (0.875, None),
        ] {
            let p = iced_core::Point::new(
                info.rect.x + info.rect.width * x,
                info.rect.center_y(),
            );
            let mut state = ChartState::default();
            state.handle_event(
                w,
                &iced_core::Event::Mouse(mouse::Event::CursorMoved { position: p }),
                bounds,
                mouse::Cursor::Available(p),
            );
            let snap = state.tooltip(w, bounds, mouse::Cursor::Available(p));
            assert_eq!(snap.as_ref().map(|s| s.value.as_str()), value);
        }
        Ok(())
    }
}
