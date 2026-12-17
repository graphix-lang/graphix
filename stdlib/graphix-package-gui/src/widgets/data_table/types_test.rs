mod tests {
    use super::super::*;

    #[test]
    fn composite_cells_print_naked() {
        let v = Value::Array([Value::I64(1), Value::I64(2)].into_iter().collect());
        assert_eq!(&*format_value(&v), "[1, 2]");
    }

    #[test]
    fn column_names_and_cell_paths_are_canonical() {
        for name in ["", "/cpu", "cpu/", "cpu//load", "cpu/load", "/"] {
            assert!(parse_column_entry(Value::from(name)).is_none(), "{name:?}");
        }
        for name in ["cpu", "é", r"cpu\/load"] {
            let col = parse_column_entry(Value::from(name)).unwrap().name;
            for row in [Path::from("/"), Path::from("/host/r0"), Path::from("r0")] {
                let joined = cell_path(&row, &col);
                assert_eq!(&*joined, &*row.append(&col));
                assert!(is_cell_path(&joined, &row, &col));
            }
        }
    }

    #[test]
    fn zero_column_refs_differ_from_absent_refs() {
        use arcstr::literal;
        let bare = parse_column_entry(Value::from("k")).unwrap();
        let structured = parse_column_entry(Value::from([
            (literal!("name"), Value::from("k")),
            (literal!("typ"), Value::Null),
            (literal!("display_name"), Value::Null),
            (
                literal!("source"),
                graphix_compiler::reference::reference(BindId::new(), None),
            ),
            (
                literal!("width"),
                graphix_compiler::reference::reference(BindId::new(), None),
            ),
            (
                literal!("on_resize"),
                graphix_compiler::reference::reference(BindId::new(), None),
            ),
        ]))
        .unwrap();
        assert_ne!(bare.source_bid, structured.source_bid);
        assert_ne!(bare.width_bid, structured.width_bid);
        assert_ne!(bare.on_resize_bid, structured.on_resize_bid);
    }

    #[test]
    fn sparkline_history_rejects_nonfinite_samples() {
        let mut history = VecDeque::new();
        let now = Instant::now();
        for v in [1.0, f64::NAN, f64::INFINITY, f64::NEG_INFINITY, 2.0] {
            push_sparkline_point(&mut history, now, v, 60.0);
        }
        assert!(history.iter().map(|(_, v)| *v).eq([1.0, 2.0]));
    }

    #[test]
    fn sparkline_nonfinite_negative_and_zero_windows() {
        let base = Instant::now();
        for (seconds, expected) in [
            (-1.0, &[1.0, 2.0, 3.0][..]),
            (f64::NAN, &[1.0, 2.0, 3.0][..]),
            (0.0, &[3.0][..]),
        ] {
            let mut history: LPooled<VecDeque<(Instant, f64)>> = LPooled::take();
            for i in 1..=3 {
                push_sparkline_point(
                    &mut history,
                    base + Duration::from_secs(i),
                    i as f64,
                    seconds,
                );
            }
            assert!(
                history.iter().map(|(_, v)| *v).eq(expected.iter().copied()),
                "{seconds}"
            );
        }
    }

    #[test]
    fn sparkline_bursts_retain_a_bounded_history() {
        let mut history: LPooled<VecDeque<(Instant, f64)>> = LPooled::take();
        let base = Instant::now();
        for burst in [0..2000_u64, 2000..2500] {
            for i in burst {
                push_sparkline_point(
                    &mut history,
                    base + Duration::from_micros(i),
                    i as f64,
                    60.0,
                );
            }
            assert!(
                (MAX_SPARKLINE_POINTS / 2..=MAX_SPARKLINE_POINTS)
                    .contains(&history.len())
            );
        }
    }
}

mod selection_tests {
    use super::super::*;

    #[test]
    fn selection_indexes_exact_cells() {
        let mut rows: AHashMap<Path, usize> = [
            (Path::from("r1"), 1),
            (Path::from("r10"), 10),
            (Path::from("/"), 20),
            (Path::from("/nested/r"), 30),
        ]
        .into_iter()
        .collect();
        let columns: AIndexMap<ArcStr, ()> =
            [(ArcStr::from("c"), ()), (ArcStr::from(r"c\/d"), ())].into_iter().collect();
        let paths = [
            "r10/c",
            "r1/c",
            "r10/c",
            "/c",
            r"/nested/r/c\/d",
            "missing/c",
            "r1/no",
            "r1",
        ];
        let value = Value::Array(paths.into_iter().map(Value::from).collect());
        let mut selection = parse_selection(&value);
        selection.reindex(&rows, DisplayMode::Table, &columns);
        assert_eq!(
            selection.cells().map(|(r, _)| r).collect::<Vec<_>>(),
            [10, 1, 20, 30, 1]
        );
        assert!(selection.contains(&Path::from("r1"), &ROW_NAME_KEY));
        assert!(selection.contains(&Path::from("/nested/r"), &ArcStr::from(r"c\/d")));
        assert!(!selection.contains(&Path::from("r1"), &ArcStr::from("no")));
        rows.insert(Path::from("r10"), 0);
        selection.reindex(&rows, DisplayMode::Table, &columns);
        assert_eq!(selection.cells().next().unwrap().0, 0);
        selection.reindex(&rows, DisplayMode::Value, &columns);
        assert_eq!(selection.cells().collect::<Vec<_>>(), [(1, &VALUE_COL_KEY)]);
    }

    #[test]
    fn selection_keeps_program_order() {
        let paths: LPooled<Vec<ArcStr>> = (0..128)
            .rev()
            .map(|n| ArcStr::from(format_compact!("r{n}/c").as_str()))
            .collect();
        let value = Value::Array(paths.iter().cloned().map(Value::String).collect());
        let selection = parse_selection(&value);
        assert!(selection.iter().eq(paths.iter()));
    }
}
