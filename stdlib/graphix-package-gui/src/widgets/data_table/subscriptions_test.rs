mod sort_tests {
    use super::super::*;
    use std::time::Duration;

    #[test]
    fn raw_numeric_sort_keys_preserve_precision_and_units() {
        let less = |a, b| {
            assert_eq!(
                SortKey::of_value(&a).cmp(&SortKey::of_value(&b)),
                CmpOrdering::Less,
                "{a:?} < {b:?}"
            )
        };
        less(Value::U64((1 << 53) + 1), Value::U64((1 << 53) + 2));
        less(Value::U64(1 << 53), Value::U64((1 << 53) + 1));
        less(Value::I64(-((1 << 53) + 1)), Value::I64(-(1 << 53)));
        less(
            Value::from(Duration::from_millis(500)),
            Value::from(Duration::from_secs(2)),
        );
        less(Value::from(Duration::from_secs(2)), Value::from(Duration::from_secs(60)));
        less(Value::F64(f64::NAN), Value::F64(f64::NEG_INFINITY));
        less(Value::F64(f64::NEG_INFINITY), Value::I64(i64::MIN));
        less(Value::U64(u64::MAX), Value::F64(f64::INFINITY));
        less(Value::F64(-0.5), Value::I64(0));
        less(Value::I64(0), Value::F64(0.5));
        less(Value::from("Alice"), Value::from("Nan"));
        less(Value::from("Bob"), Value::from("inf"));
        less(Value::from("Bob"), Value::from("NaN"));
        less(Value::from("2"), Value::from("10"));
        let dec = |s: &str| Value::Decimal(triomphe::Arc::new(s.parse().unwrap()));
        less(dec("2.0"), dec("9.5"));
        less(dec("9.5"), dec("10.25"));
        less(dec("10.25"), Value::I64(11));
        less(Value::I64(10), dec("10.25"));
        less(dec("79228162514264337593543950334"), dec("79228162514264337593543950335"));
        less(dec("10.25"), Value::from("Alice"));
        less(dec("0.1"), dec("0.10000000000000000001"));
        less(Value::from("0.1"), Value::from("0.10000000000000000001"));
        less(dec("0.1000000000000000055511151231"), Value::F64(0.1));
        less(Value::F64(0.1), dec("0.1000000000000000055511151232"));
    }

    #[test]
    fn numeric_words_stay_text() {
        for word in
            ["Nan", "nan", "NaN", "inf", "Inf", "Infinity", "+inf", "-inf", "1e999"]
        {
            assert_eq!(numeric_key(word), None, "{word}");
        }
        assert_eq!(numeric_key("1.25"), Some(1.25));
    }
}

mod order_tests {
    use super::super::*;

    #[test]
    fn mixed_sort_keys_are_a_total_order() {
        let values = [
            Value::F64(f64::NAN),
            Value::F64(f64::NEG_INFINITY),
            Value::F64(-1e100),
            Value::I64(i64::MIN),
            Value::F64(-0.5),
            Value::F64(-0.0),
            Value::I64(0),
            Value::F64(0.0),
            Value::F64(0.5),
            Value::U64(1 << 53),
            Value::F64((1_u64 << 53) as f64),
            Value::U64((1 << 53) + 1),
            Value::I64(i64::MAX),
            Value::U64(u64::MAX),
            Value::F64(u64::MAX as f64),
            Value::F64(1e100),
            Value::F64(f64::INFINITY),
            Value::from("Nan"),
            Value::from("inf"),
            Value::Decimal(triomphe::Arc::new("0.5".parse().unwrap())),
            Value::Decimal(triomphe::Arc::new("0.1".parse().unwrap())),
            Value::F64(0.1),
            Value::Decimal(triomphe::Arc::new(
                "0.1000000000000000055511151231".parse().unwrap(),
            )),
            Value::from("0.10000000000000000001"),
            Value::Decimal(triomphe::Arc::new("-3".parse().unwrap())),
            Value::Decimal(triomphe::Arc::new(
                "79228162514264337593543950335".parse().unwrap(),
            )),
        ];
        let keys: LPooled<Vec<_>> = values.iter().map(SortKey::of_value).collect();
        for a in &*keys {
            for b in &*keys {
                assert_eq!(a.cmp(b), b.cmp(a).reverse());
                for c in &*keys {
                    if a.cmp(b).is_le() && b.cmp(c).is_le() {
                        assert!(a.cmp(c).is_le());
                    }
                }
            }
        }
    }
}

mod role_tests {
    use super::super::*;
    use arcstr::literal;

    #[test]
    fn grid_roles_include_the_history_window() {
        let row = Path::from("/r0");
        for history in [None, Some(60.0), Some(120.0)] {
            let role = SubRole::Grid {
                row_path: row.clone(),
                col_name: literal!("load"),
                sparkline_history_secs: history,
            };
            for desired in [None, Some(60.0), Some(120.0)] {
                assert_eq!(role.is_grid(&row, "load", desired), history == desired);
            }
        }
    }
}

mod window_tests {
    use super::super::*;

    #[test]
    fn remove_grid_keeps_sort_values_and_other_cells() {
        let mut inner = SharedCellsInner::new();
        let row = Path::from("/r");
        let col = ArcStr::from("c");
        let other = ArcStr::from("other");
        let id = SubId::new();
        let other_id = SubId::new();
        let grid = SubRole::Grid {
            row_path: row.clone(),
            col_name: col.clone(),
            sparkline_history_secs: None,
        };
        let sort = SubRole::SortMarker { row_path: row.clone(), col_name: col.clone() };
        inner.routing.insert(id, SubRoles::from_iter([grid.clone(), sort.clone()]));
        inner.cells.insert((row.clone(), col.clone()), id);
        inner.values.insert(id, Value::I64(12));
        inner.formatted.insert(id, ArcStr::from("12"));
        inner.cells.insert((row.clone(), other.clone()), other_id);
        inner.routing.insert(
            other_id,
            SubRoles::from_iter([SubRole::Grid {
                row_path: row.clone(),
                col_name: other.clone(),
                sparkline_history_secs: None,
            }]),
        );
        inner.values.insert(other_id, Value::I64(42));
        assert_eq!(inner.remove_grid(&row, &col), None);
        assert_eq!(inner.live_value(&row, &col), Some(&Value::I64(12)));
        assert!(inner.routing[&id].as_slice() == [sort]);
        assert_eq!(inner.formatted_for(id).as_deref(), Some("12"));
        assert_eq!(inner.live_value(&row, &other), Some(&Value::I64(42)));
        inner.routing.insert(id, SubRoles::from_iter([grid]));
        assert_eq!(inner.remove_grid(&row, &col), Some(id));
        assert_eq!(inner.values.get(&id), Some(&Value::I64(12)));
        inner.forget_unplayed(&[id]);
        assert!(!inner.cells.contains_key(&(row.clone(), col)));
        assert!(!inner.values.contains_key(&id));
        assert!(!inner.formatted.contains_key(&id));
        assert!(!inner.routing.contains_key(&id));
        assert_eq!(inner.live_value(&row, &other), Some(&Value::I64(42)));
    }
}

mod column_window_tests {
    use super::super::super::types::ColumnSpec;
    use super::super::*;
    use compact_str::format_compact;

    #[test]
    fn grid_columns_follow_the_horizontal_window() {
        let columns: AIndexMap<_, ColumnState> = (0..500)
            .map(|i| {
                let name: ArcStr = format_compact!("c{i}").as_str().into();
                let spec = ColumnSpec {
                    name: name.clone(),
                    typ: ColumnType::Text,
                    display_name: None,
                    source_bid: None,
                    width_bid: None,
                    on_resize_bid: None,
                    callback_value: None,
                };
                (name, ColumnState::new(spec))
            })
            .collect();
        for (visible, expected) in
            [((0, 3), 0..5), ((250, 253), 248..255), ((499, 500), 497..500)]
        {
            let names: LPooled<Vec<_>> =
                grid_columns(&columns, visible).map(|(name, _)| name.clone()).collect();
            let wanted: LPooled<Vec<ArcStr>> =
                expected.map(|i| format_compact!("c{i}").as_str().into()).collect();
            assert_eq!(names, wanted);
        }
    }
}

mod column_delta_tests {
    use super::super::*;
    use compact_str::format_compact;
    use std::time::Instant;

    fn install(inner: &mut SharedCellsInner, row: &Path, col: &ArcStr, role: SubRole) {
        let id =
            *inner.cells.entry((row.clone(), col.clone())).or_insert_with(SubId::new);
        inner.routing.entry(id).or_default().push(role);
        inner.values.entry(id).or_insert(Value::I64(42));
    }

    fn window(
        rows: std::ops::Range<usize>,
        cols: std::ops::Range<usize>,
    ) -> SubscriptionWindow {
        SubscriptionWindow {
            rows: rows
                .map(|i| Path::from(ArcStr::from(format_compact!("/r{i}").as_str())))
                .collect(),
            columns: cols
                .map(|i| (format_compact!("c{i}").as_str().into(), None))
                .collect(),
        }
    }

    #[test]
    fn column_delta_preserves_sort_roles_and_visits_only_new_cells() {
        for count in [20_000, 100_000] {
            let rows: AHashMap<_, _> = (0..count)
                .map(|i| (Path::from(ArcStr::from(format_compact!("/r{i}").as_str())), i))
                .collect();
            let sort_cols = AHashSet::from_iter([arcstr::literal!("c0")]);
            let a = window(0..140, 0..7);
            let b = window(0..140, 1..8);
            let mut inner = SharedCellsInner::new();
            inner.reconcile(
                &SubscriptionWindow::default(),
                &a,
                Some((&rows, &sort_cols)),
                install,
            );
            let sorted_id = inner.cells[&(Path::from("/r0"), arcstr::literal!("c0"))];
            inner.role_checks.set(0);
            inner.reconcile(&a, &b, None, install);
            assert_eq!(inner.role_checks.get(), 140);
            assert!(
                inner.routing[&sorted_id].as_slice()
                    == [SubRole::SortMarker {
                        row_path: Path::from("/r0"),
                        col_name: arcstr::literal!("c0")
                    }]
            );
            assert_eq!(
                inner.live_value(&Path::from("/r0"), &arcstr::literal!("c0")),
                Some(&Value::I64(42))
            );
            for row in &*b.rows {
                for col in b.columns.keys() {
                    assert!(inner.has_role(row, col, |r| r.is_grid(row, col, None)));
                }
            }
            for full in [true, false] {
                let start = Instant::now();
                for _ in 0..20 {
                    inner.reconcile(&b, &a, full.then_some((&rows, &sort_cols)), install);
                    inner.reconcile(&a, &b, full.then_some((&rows, &sort_cols)), install);
                }
                eprintln!(
                    "{count} rows, 7 subscribed columns, full={full}: {:?}/column step",
                    start.elapsed() / 40
                );
            }
            let c = window(3..143, 2..9);
            inner.role_checks.set(0);
            inner.reconcile(&b, &c, None, install);
            assert_eq!(inner.role_checks.get(), 137 + 3 * 7);
            for (id, roles) in &inner.routing {
                for role in roles {
                    match role {
                        SubRole::Grid { row_path, col_name, .. } => {
                            assert!(
                                c.rows.contains(row_path)
                                    && c.columns.contains_key(col_name)
                            );
                        }
                        SubRole::SortMarker { .. } => {
                            assert_eq!(inner.values.get(id), Some(&Value::I64(42)))
                        }
                    }
                }
            }
            assert_eq!(
                inner
                    .routing
                    .values()
                    .flatten()
                    .filter(|r| matches!(r, SubRole::SortMarker { .. }))
                    .count(),
                count
            );
        }
    }
}
