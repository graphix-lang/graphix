use super::*;

#[test]
fn slot_share_prototype_span_roundtrip_and_validation() {
    let mut state = crate::rt::GXRt::new_state().unwrap();
    let outer = ExprId::new();
    let inner = ExprId::new();
    let sibling = ExprId::new();
    let valid = SlotShare::with(
        Arc::new(OnceLock::from(vec![
            SharedAttempt::refused(outer, None),
            SharedAttempt::Prototype { root: Some(inner), end: 3 },
            SharedAttempt::refused(sibling, None),
            SharedAttempt::Prototype { root: Some(outer), end: 4 },
        ])),
        0,
    );
    let mut buf = ImageBuf::default();
    valid.image_encode(&mut buf).unwrap();
    let bytes = buf.freeze();
    let mut slice: &[u8] = &bytes;
    let decoded = SlotShare::image_decode(&mut state.view(), &mut slice).unwrap();
    assert!(slice.is_empty());
    let entries = decoded.table.get().unwrap();
    assert_eq!(entries.len(), 4);
    assert!(matches!(
        entries[1],
        SharedAttempt::Prototype { root: Some(r), end: 3 } if r == inner
    ));
    assert!(matches!(
        entries[3],
        SharedAttempt::Prototype { root: Some(r), end: 4 } if r == outer
    ));

    // Corrupt prototype spans (end <= idx, end > len) and base > len must fail decode.
    for bad in [
        SlotShare::with(
            Arc::new(OnceLock::from(vec![SharedAttempt::Prototype {
                root: Some(inner),
                end: 0,
            }])),
            0,
        ),
        SlotShare::with(
            Arc::new(OnceLock::from(vec![SharedAttempt::Prototype {
                root: Some(inner),
                end: 5,
            }])),
            0,
        ),
        SlotShare::with(Arc::new(OnceLock::from(vec![])), 1),
    ] {
        let mut buf = ImageBuf::default();
        bad.image_encode(&mut buf).unwrap();
        let bytes = buf.freeze();
        let mut slice: &[u8] = &bytes;
        assert!(matches!(
            SlotShare::image_decode(&mut state.view(), &mut slice),
            Err(PackError::InvalidFormat)
        ));
    }
}

#[test]
fn note_skipped_jumps_only_matching_prototype_span() {
    let mut state = crate::rt::GXRt::new_state().unwrap();
    let inner = ExprId::new();
    let outer = ExprId::new();
    let shared = ExprId::new();
    let table: Table = Arc::new(OnceLock::from(vec![
        SharedAttempt::Prototype { root: Some(inner), end: 2 },
        SharedAttempt::refused(shared, None),
        SharedAttempt::Prototype { root: Some(outer), end: 4 },
        SharedAttempt::refused(shared, None),
    ]));
    state.cx.fusion.share =
        Some(Share::Reuse { table: table.clone(), next: 0, current_node: Some(outer) });
    // Mismatched node id must not skip `inner`'s prototype span.
    note_skipped(&mut state.cx);
    assert!(matches!(state.cx.fusion.share, Some(Share::Reuse { next: 0, .. })));

    // Matching node id jumps directly past `inner`'s span (0 -> 2).
    let prev = enter_node(&mut state.cx, inner);
    note_skipped(&mut state.cx);
    leave_node(&mut state.cx, prev);
    assert!(matches!(state.cx.fusion.share, Some(Share::Reuse { next: 2, .. })));
}
