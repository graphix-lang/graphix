use super::*;

/// Writers write an abstract value as data, so bytes holding one are
/// forged or stale: only an image session reads them.
#[test]
fn abstract_value_decodes_only_under_an_image() {
    let v = boxed(1);
    let mut buf = Vec::new();
    v.encode(&mut buf).unwrap();
    assert!(matches!(GxAbstract::decode(&mut &buf[..]), Err(PackError::InvalidFormat)));
}

fn boxed(payload: i64) -> GxAbstract {
    GxAbstract::new(
        AbstractId::of(&crate::expr::ModPath::from(["m"]), "T"),
        arcstr::literal!("T"),
        TypSlice::from_iter([]),
        Value::I64(payload),
    )
}

fn hash_of(g: &GxAbstract) -> u64 {
    ahash::RandomState::with_seeds(1, 2, 3, 4).hash_one(g)
}

/// Where an `Eq` implementation decides equality, a value hashes by the
/// part its `hash` returns, so values of one type spread over buckets
/// (a dedup of them stays linear), and by its type alone without one.
#[test]
fn eq_hashes_by_its_part() {
    fn dispatch(hash: fn(*mut u8, &GxAbstract) -> Option<Value>) -> ValueHookDispatch {
        ValueHookDispatch {
            state: ptr::null_mut(),
            eq: |_, a, b| Some(a.payload == b.payload),
            eq_applies: |_, _| true,
            hash,
            cmp_applies: |_, _| false,
            cmp: |_, _, _| None,
            fmt: |_, _| None,
            to_value: |_, _| None,
            from_value: |_, _, _| None,
            read_as_rep: |_, _| true,
        }
    }
    let part = dispatch(|_, a| Some(a.payload.clone()));
    with_value_hooks(&part, || {
        assert_ne!(hash_of(&boxed(1)), hash_of(&boxed(2)));
        assert_eq!(hash_of(&boxed(1)), hash_of(&boxed(1)));
    });
    let none = dispatch(|_, _| None);
    with_value_hooks(&none, || assert_eq!(hash_of(&boxed(1)), hash_of(&boxed(2))));
}

#[test]
fn load_private_abstracts_order_by_base_id_across_loads() {
    let scope = crate::expr::ModPath::from(["foo"]);
    let bases: Vec<(&str, AbstractId)> = ["C", "D", "E", "F"]
        .into_iter()
        .map(|n| (n, AbstractId::of(&scope, n)))
        .collect();
    let order_for = |key: &str| {
        let mut ids = Vec::new();
        let mut vals = Vec::new();
        for &(name, base) in &bases {
            let id = base.in_load(key);
            id.named_by_load(name, Some(base));
            ids.push(id);
            vals.push(GxAbstract::new(
                id,
                ArcStr::from(name),
                TypSlice::from_iter([]),
                Value::I64(1),
            ));
        }
        vals.sort();
        let names: Vec<ArcStr> = vals.iter().map(|g| g.name.clone()).collect();
        for id in ids {
            id.load_gone();
        }
        (names, vals)
    };
    let (first, vals1) = order_for("load#1");
    for k in ["load#2", "load#3", "load#4", "load#5"] {
        let (names, _) = order_for(k);
        assert_eq!(names, first, "order changed for {k}");
    }
    // Distinct loads of the same base type never compare Equal.
    let (_, vals2) = order_for("load#2");
    for (a, b) in vals1.iter().zip(vals2.iter()) {
        assert_eq!(a.base_id, b.base_id);
        assert_ne!(a.id, b.id);
        assert_ne!(a.cmp(b), Ordering::Equal);
    }
}

#[test]
fn depth_guards_restore_on_caught_panic() {
    struct PanicBufMut;
    unsafe impl BufMut for PanicBufMut {
        fn remaining_mut(&self) -> usize {
            usize::MAX
        }
        unsafe fn advance_mut(&mut self, _: usize) {
            panic!("encode panic");
        }
        fn chunk_mut(&mut self) -> &mut bytes::buf::UninitSlice {
            panic!("encode panic");
        }
    }

    let v = boxed(42);
    for _ in 0..=MAX_DEPTH {
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = v.encode(&mut PanicBufMut);
        }));
        assert!(res.is_err());
    }
    assert_eq!(ENCODE_DEPTH.with(Cell::get), 0);
    let mut out = Vec::new();
    v.encode(&mut out).expect("encode after caught panics");

    for _ in 0..=MAX_DEPTH {
        let res = std::panic::catch_unwind(|| {
            let _ = nested::<()>(&DECODE_DEPTH, || panic!("decode panic"));
        });
        assert!(res.is_err());
    }
    assert_eq!(DECODE_DEPTH.with(Cell::get), 0);
    nested(&DECODE_DEPTH, || Ok(())).expect("decode depth after caught panics");
}
