mod width_tests {
    use super::super::*;
    use compact_str::format_compact;

    #[test]
    fn width_cache_retains_more_than_one_generation() {
        let mut cache = WidthCache::default();
        let font = iced_core::Font::default();
        for i in 0..=MEASURED {
            let text = format_compact!("a long cell value over twenty-four bytes {i}");
            assert_eq!(cache.measure(WidthKey(&text, 16, font), || i as f32), i as f32);
        }
        for _ in 0..3 {
            for i in 0..=MEASURED {
                let text =
                    format_compact!("a long cell value over twenty-four bytes {i}");
                assert_eq!(
                    cache.measure(WidthKey(&text, 16, font), || panic!("reshaped {i}")),
                    i as f32
                );
            }
        }
        assert!(cache.current.len() <= MEASURED);
        assert!(cache.old.len() <= MEASURED);
        assert_eq!(
            cache.measure(
                WidthKey("a long cell value over twenty-four bytes 0", 17, font),
                || 42.0
            ),
            42.0
        );
    }
}

mod echo_tests {
    use super::super::*;

    #[test]
    fn an_unechoed_answer_is_judged_at_idle() {
        let answer = ExprId::new();
        let mut echoes = Echoes::new();
        echoes.0.extend([(answer, Some(1), false), (answer, Some(2), false)]);
        assert!(echoes.delivered(&1));
        assert!(!echoes.answered(answer));
        assert_eq!(echoes.shown(Some(&0)), Some(&2));
        // answered, not echoed: it shows until the runtime is idle
        assert!(echoes.answered(answer));
        assert_eq!(echoes.shown(Some(&0)), Some(&2));
        assert!(echoes.idle());
        assert_eq!(echoes.shown(Some(&0)), Some(&0));
        assert!(echoes.0.is_empty());
        // an echo after the answer and before idle is no rejection
        echoes.0.push_back((answer, Some(3), false));
        assert!(echoes.answered(answer));
        assert!(echoes.delivered(&3));
        assert!(!echoes.idle());
        assert!(echoes.0.is_empty());
        // a send not answered yet waits out the idle
        echoes.0.push_back((answer, Some(4), false));
        assert!(!echoes.idle());
        assert_eq!(echoes.shown(Some(&0)), Some(&4));
    }
}
