use super::*;

#[test]
fn rgba_sizes_past_u64_are_refused() {
    assert!(check_rgba(u32::MAX, u32::MAX, 0).is_err());
    assert!(check_rgba(1 << 31, 1 << 31, 0).is_err());
    assert!(check_rgba(2, 3, 24).is_ok());
}

#[test]
fn window_sizes_fit_the_window_system() {
    let size = |w, h| Value::from(SizeV(Size::new(w, h))).cast_to::<WindowSizeV>();
    for (w, h) in
        [(70000., 10.), (10., 0.), (-5., 10.), (10., 8193.), (0.33, 10.), (10., 0.99)]
    {
        assert!(size(w, h).is_err(), "{w} x {h}");
    }
    assert_eq!(size(1., 1.).unwrap(), WindowSizeV(Size::new(1., 1.)));
    assert_eq!(size(800., 8192.).unwrap(), WindowSizeV(Size::new(800., 8192.)));
}

/// A size the window system reports is echoed to the program only when
/// the program's own type reads it back.
#[test]
fn reported_window_sizes_read_back() {
    use winit::dpi::PhysicalSize;
    let reported = |w, h, scale| WindowSizeV::reported(PhysicalSize::new(w, h), scale);
    for (w, h, scale) in
        [(0, 0, 1.), (800, 0, 1.), (1, 1, 3.), (9000, 600, 1.), (20000, 600, 2.)]
    {
        assert_eq!(reported(w, h, scale), None, "{w} x {h} at {scale}");
    }
    for (w, h, scale) in [(1600, 1200, 2.), (8192, 1, 1.), (1, 1, 1.)] {
        let sz = reported(w, h, scale).expect("a window size");
        assert_eq!(Value::from(sz).cast_to::<WindowSizeV>().unwrap(), sz);
    }
    assert_eq!(
        reported(1600, 1200, 2.).map(WindowSizeV::size),
        Some(Size::new(800., 600.))
    );
}

#[test]
fn icons_shrink_to_fit() {
    let dims = |w, h| fit_icon(::image::RgbaImage::new(w, h)).dimensions();
    assert_eq!(dims(1024, 512), (256, 128));
    assert_eq!(dims(4000, 1), (256, 1));
    assert_eq!(dims(100, 60), (100, 60));
}

#[test]
fn text_sizes_fit_the_rasterizer() {
    for size in [100_000.0, 4096.5, 0.0, -1.0, f64::INFINITY, f64::NAN] {
        assert!(TextSizeV::from_value(Value::F64(size)).is_err(), "{size}");
    }
    for size in [0.5, 16.0, 4096.0] {
        assert_eq!(TextSizeV::from_value(Value::F64(size)).unwrap().0, size as f32);
    }
}
