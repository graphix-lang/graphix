use super::*;
use widget::canvas::path::lyon_path::Event;

fn redraw_at(canvas: &SparklineCanvas, now: Instant) -> Option<widget::Action<()>> {
    use iced_core::{Event, Rectangle, Size, mouse::Cursor, window};
    use widget::canvas::Program;
    <SparklineCanvas as Program<(), GraphixTheme, Renderer>>::update(
        canvas,
        &mut (),
        &Event::Window(window::Event::RedrawRequested(now)),
        Rectangle::with_size(Size::new(100.0, 20.0)),
        Cursor::Unavailable,
    )
}

#[test]
fn expired_sparklines_stop_requesting_redraws() {
    let now = Instant::now();
    let bounds = SparkBounds { min: 0.0, max: 1.0 };
    let mut history = [(now - Duration::from_secs(2), 0.25), (now, 0.75)].into();
    for seconds in [10.0, 0.1234567895, 1.4e-9] {
        let cutoff = now + Duration::from_secs_f64(seconds);
        let built = |at| SparklineCanvas::new(&history, at, seconds, bounds);
        let before = built(cutoff - Duration::from_nanos(1));
        assert!(redraw_at(&before, cutoff - Duration::from_nanos(1)).is_some());
        // a picture drawn before the expiry is redrawn once more, after it
        assert!(redraw_at(&before, cutoff + Duration::from_millis(1)).is_some());
        assert!(redraw_at(&built(cutoff), cutoff).is_none());
        let late = cutoff + Duration::from_secs(1);
        assert!(redraw_at(&built(late), late).is_none());
    }
    let mut frame_time = now + Duration::from_secs(10);
    for _ in 0..3 {
        age_sparkline(&mut history, frame_time, 10.0);
        let canvas = SparklineCanvas::new(&history, frame_time, 10.0, bounds);
        assert_eq!(&*canvas.points, &[(0.0, 0.75), (1.0, 0.75)]);
        assert!(redraw_at(&canvas, frame_time).is_none());
        frame_time += Duration::from_secs(1);
    }
    history.push_back((frame_time, 0.5));
    let canvas = SparklineCanvas::new(&history, frame_time, 10.0, bounds);
    assert!(redraw_at(&canvas, frame_time).is_some());
}

#[test]
fn sparkline_redraw_scheduling_cost() {
    use std::hint::black_box;
    let now = Instant::now();
    let bounds = SparkBounds { min: 0.0, max: 1.0 };
    let history = [(now - Duration::from_secs(2), 0.25), (now, 0.75)].into();
    let mut counts = [0; 2];
    for (count, age) in counts.iter_mut().zip([0, 10]) {
        let time = now + Duration::from_secs(age);
        let canvases: LPooled<Vec<_>> = (0..10_000)
            .map(|_| SparklineCanvas::new(&history, time, 10.0, bounds))
            .collect();
        let start = Instant::now();
        for _ in 0..100 {
            for canvas in canvases.iter() {
                *count += black_box(redraw_at(black_box(canvas), black_box(time)))
                    .is_some() as usize;
            }
        }
        eprintln!(
            "10,000 sparklines, 100 updates each, sample age {age}s: {:?}, {count} redraw requests",
            start.elapsed()
        );
    }
    assert_eq!(counts, [1_000_000, 0]);
}

#[test]
fn quiet_sparklines_request_pixel_timed_redraws() {
    use iced_core::{Event as IcedEvent, Rectangle, mouse::Cursor, window};
    use std::time::Duration;
    use widget::canvas::Program;

    let now = Instant::now();
    let history = [(now - Duration::from_secs(2), 0.25), (now, 0.75)].into();
    let bounds = SparkBounds { min: 0.0, max: 1.0 };
    let canvas = SparklineCanvas::new(&history, now, 10.0, bounds);
    for (width, seconds, expected_ms) in
        [(100.0, 10.0, 100), (200.0, 10.0, 50), (100.0, 20.0, 200)]
    {
        let mut frame_time = now;
        for _ in 0..3 {
            let canvas = SparklineCanvas::new(&history, frame_time, seconds, bounds);
            let action =
                <SparklineCanvas as Program<(), GraphixTheme, Renderer>>::update(
                    &canvas,
                    &mut (),
                    &IcedEvent::Window(window::Event::RedrawRequested(frame_time)),
                    Rectangle::with_size(iced_core::Size::new(width, 20.0)),
                    Cursor::Unavailable,
                )
                .expect("nonempty history must keep requesting frames on an idle table");
            let (message, redraw, status) = action.into_inner();
            assert!(message.is_none());
            assert_eq!(status, iced_core::event::Status::Ignored);
            let window::RedrawRequest::At(next) = redraw else { panic!("{redraw:?}") };
            assert_eq!(next - frame_time, Duration::from_millis(expected_ms));
            let next_canvas = SparklineCanvas::new(&history, next, seconds, bounds);
            let dx = (canvas.points[1].0 - next_canvas.points[1].0) * width as f64;
            assert!((dx - 1.0).abs() < 1e-10);
            assert_eq!(next_canvas.points.last(), Some(&(1.0, 0.75)));
            frame_time = next;
        }
    }
    for (history, width) in [(VecDeque::new(), 100.0), (history, 0.0)] {
        let canvas = SparklineCanvas::new(&history, now, 10.0, bounds);
        assert!(
            <SparklineCanvas as Program<(), GraphixTheme, Renderer>>::update(
                &canvas,
                &mut (),
                &IcedEvent::Window(window::Event::RedrawRequested(now)),
                Rectangle::with_size(iced_core::Size::new(width, 20.0)),
                Cursor::Unavailable,
            )
            .is_none()
        );
    }
    assert!(
        <SparklineCanvas as Program<(), GraphixTheme, Renderer>>::update(
            &canvas,
            &mut (),
            &IcedEvent::Mouse(iced_core::mouse::Event::CursorLeft),
            Rectangle::with_size(iced_core::Size::new(100.0, 20.0)),
            Cursor::Unavailable,
        )
        .is_none()
    );
}

#[test]
fn sparkline_timestamps_share_a_window_and_extend_to_now() {
    use std::time::Duration;
    let now = Instant::now();
    let bounds = SparkBounds { min: 0.0, max: 1.0 };
    for ages in [[8, 6], [4, 2]] {
        let history =
            ages.into_iter().map(|age| (now - Duration::from_secs(age), 1.0)).collect();
        let canvas = SparklineCanvas::new(&history, now, 10.0, bounds);
        for (point, age) in canvas.points.iter().zip(ages) {
            assert!((point.0 - (10 - age) as f64 / 10.0).abs() < 1e-12);
        }
        assert_eq!(canvas.points.last(), Some(&(1.0, 1.0)));
    }
    let history = [(now - Duration::from_secs(20), 0.5)].into();
    let canvas = SparklineCanvas::new(&history, now, 10.0, bounds);
    assert_eq!(&*canvas.points, &[(0.0, 0.5), (1.0, 0.5)]);
}

#[test]
fn sparkline_path_uses_the_rolling_window() {
    let canvas = SparklineCanvas {
        still: true,
        history_seconds: 10.0,
        points: [(0.2, 0.0), (0.4, 1.0), (1.0, 1.0)].into_iter().collect(),
        bounds: SparkBounds { min: 0.0, max: 1.0 },
    };
    let path = canvas.path(iced_core::Size::new(100.0, 20.0));
    let lines: LPooled<Vec<_>> = path
        .raw()
        .iter()
        .filter_map(|e| match e {
            Event::Line { from, to } => Some(((from.x, from.y), (to.x, to.y))),
            _ => None,
        })
        .collect();
    assert_eq!(&*lines, &[((20.0, 20.0), (40.0, 0.0)), ((40.0, 0.0), (100.0, 0.0))]);
}

#[test]
fn sparkline_aging_keeps_the_value_at_the_window_start() {
    use std::{collections::VecDeque, time::Duration};
    let now = Instant::now();
    let mut history: VecDeque<_> = [(20, 1.0), (15, 2.0), (5, 3.0)]
        .map(|(age, v)| (now - Duration::from_secs(age), v))
        .into();
    age_sparkline(&mut history, now, 10.0);
    assert_eq!(history.len(), 2);
    assert_eq!(history[0].1, 2.0);
    age_sparkline(&mut history, now + Duration::from_secs(20), 10.0);
    assert_eq!(history.len(), 1);
    assert_eq!(history[0].1, 3.0);
}

#[test]
fn sparkline_paths_skip_nonfinite_samples() {
    let canvas = SparklineCanvas {
        still: true,
        history_seconds: 10.0,
        points: vec![
            (f64::NAN, 0.0),
            (0.0, 0.0),
            (1.0, 1.0),
            (2.0, f64::NAN),
            (3.0, 0.0),
            (4.0, 1.0),
            (5.0, f64::INFINITY),
        ]
        .into_iter()
        .collect(),
        bounds: SparkBounds { min: 0.0, max: 1.0 },
    };
    let path = canvas.path(iced_core::Size::new(100.0, 20.0));
    let mut lines = 0;
    for event in path.raw().iter() {
        match event {
            Event::Begin { at } => assert!(at.x.is_finite() && at.y.is_finite()),
            Event::Line { from, to } => {
                assert!(from.x.is_finite() && from.y.is_finite());
                assert!(to.x.is_finite() && to.y.is_finite());
                lines += 1;
            }
            Event::End { .. } => (),
            _ => panic!("unexpected sparkline segment"),
        }
    }
    assert_eq!(lines, 2);
}
