use super::*;
use std::ptr::from_ref;

#[test]
fn map_helpers_refuse_reference_keys() {
    let reference = crate::reference::reference(crate::BindId::new(), None);
    for check in [0, 1] {
        for key in [reference.clone(), rep::tuple([Value::I64(1), reference.clone()])] {
            unsafe {
                let mut out = MaybeUninit::<TagValue>::uninit();
                let buf = graphix_value_buf_new(2);
                (*buf).extend([key.clone(), Value::I64(2)]);
                graphix_map_finalize(buf, check, out.as_mut_ptr());
                assert_eq!(out.assume_init().is_bottom(), check != 0);

                let pairs = ValArray::from_iter_exact(
                    [rep::tuple([key.clone(), Value::I64(2)])].into_iter(),
                );
                let mut out = MaybeUninit::<TagValue>::uninit();
                graphix_valarray_into_cmap(va_bits(pairs), check, out.as_mut_ptr());
                assert_eq!(out.assume_init().is_bottom(), check != 0);

                let map = TagValue::fired(Value::Map(netidx_value::Map::new()));
                let key = TagValue::fired(key);
                let mut out = MaybeUninit::<TagValue>::uninit();
                graphix_map_ref(
                    from_ref(&map).cast(),
                    from_ref(&key).cast(),
                    check,
                    out.as_mut_ptr(),
                );
                assert_eq!(out.assume_init().is_bottom(), check != 0);
            }
        }
    }
}

#[test]
fn value_arithmetic_borrows_operands() {
    let site = arcstr::literal!("test:1:1");
    let input = TagValue::fired("decimal:1.5".parse().unwrap());
    let result = value_arith(ArithOp::Add, false, &input, &input, Some(&site));
    assert_eq!(result.value_cloned(), "decimal:3.0".parse::<Value>().unwrap());
    assert_eq!(input.value_cloned(), "decimal:1.5".parse::<Value>().unwrap());
    // Failed varint/decimal division bottoms unchecked and returns ArithError checked.
    let v7 = TagValue::fired(Value::V64(7));
    let v0 = TagValue::fired(Value::V64(0));
    assert!(value_arith(ArithOp::Div, false, &v7, &v0, Some(&site)).is_bottom());
    assert!(matches!(
        value_arith(ArithOp::Div, true, &v7, &v0, None).value_cloned(),
        Value::Error(_)
    ));
    let d7 = TagValue::fired("decimal:7.0".parse().unwrap());
    let d0 = TagValue::fired("decimal:0.0".parse().unwrap());
    assert!(value_arith(ArithOp::Div, false, &d7, &d0, Some(&site)).is_bottom());
}

/// A builder dropped with a large capacity leaves none of it behind
/// for the next builder.
#[test]
fn a_builder_keeps_no_outsized_capacity() {
    unsafe {
        let large = graphix_value_buf_new(1_000_000);
        graphix_value_buf_drop(large);
        let small = graphix_value_buf_new(1);
        assert!((*small).capacity() < 1_000_000);
        graphix_value_buf_drop(small);
        let large = graphix_string_buf_new();
        (*large).reserve(1_000_000);
        graphix_string_buf_drop(large);
        let small = graphix_string_buf_new();
        assert!((*small).capacity() < 1_000_000);
        graphix_string_buf_drop(small);
    }
}

/// `graphix_fastcall`'s tag rules: the arg masks decide the tag,
/// a tainted arg bottoms without calling, `None` is a bottom.
#[test]
fn fastcall_tags_follow_the_arg_discs() {
    fn len(args: &[Value]) -> Option<Value> {
        match args {
            [Value::Array(a)] => Some(Value::I64(a.len() as i64)),
            _ => None,
        }
    }
    fn never(args: &[Value]) -> Option<Value> {
        panic!("a tainted arg must not reach the fn ({} args)", args.len())
    }
    fn none(_: &[Value]) -> Option<Value> {
        None
    }
    let arr = Value::Array(ValArray::from_iter_exact(
        [Value::I64(1), Value::I64(2), Value::I64(3)].into_iter(),
    ));
    let args = vec![arr];
    let (ap, n) = (args.as_ptr() as u64, args.len() as u64);
    let fp = len as *const () as u64;
    let fastcall = |f: u64, taint: u64, stale: u64| {
        let mut out = std::mem::MaybeUninit::<TagValue>::uninit();
        unsafe {
            graphix_fastcall(f, ap, n, taint, stale, out.as_mut_ptr());
            out.assume_init()
        }
    };
    let tv = fastcall(fp, 0, 0);
    assert_eq!(tv.tag(), Tag::FIRED);
    assert_eq!(tv.value_cloned(), Value::I64(3));
    let tv = fastcall(fp, 0, 0b1);
    assert_eq!(tv.tag(), Tag::STALE);
    assert_eq!(tv.value_cloned(), Value::I64(3));
    let never_p = never as *const () as u64;
    let tv = fastcall(never_p, 0b1, 0);
    assert_eq!(tv.tag(), Tag::FRESH_BOTTOM);
    let tv = fastcall(never_p, 0b1, 0b1);
    assert_eq!(tv.tag(), Tag::STALE_BOTTOM);
    let tv = fastcall(none as *const () as u64, 0, 0);
    assert_eq!(tv.tag(), Tag::FRESH_BOTTOM);
    assert_eq!(args.len(), 1);
}

#[test]
fn walk_keyed_and_cursor_guard_panicking_hooks() {
    use graphix_types::{
        TypSlice,
        abstract_value::{self, GxAbstract, ValueHookDispatch, with_value_hooks},
        typ::AbstractId,
    };
    use std::{
        cmp::Ordering,
        sync::atomic::{AtomicUsize, Ordering as AtomicOrd},
    };

    struct HookState {
        eq_mode: AtomicUsize,      // 0 = normal, 1 = always false, 2 = panic
        cmp_panic_at: AtomicUsize, // 0 = never, n = panic on nth cmp
        cmp_calls: AtomicUsize,
    }

    fn hook_eq(s: *mut u8, a: &GxAbstract, b: &GxAbstract) -> Option<bool> {
        let st = unsafe { &*(s as *const HookState) };
        match st.eq_mode.load(AtomicOrd::SeqCst) {
            0 => Some(a.payload == b.payload),
            1 => Some(false),
            _ => panic!("test eq hook panic"),
        }
    }
    fn hook_eq_applies(_: *mut u8, _: &GxAbstract) -> bool {
        true
    }
    fn hook_hash(_: *mut u8, a: &GxAbstract) -> Option<Value> {
        Some(a.payload.clone())
    }
    fn hook_cmp(s: *mut u8, a: &GxAbstract, b: &GxAbstract) -> Option<Ordering> {
        let st = unsafe { &*(s as *const HookState) };
        let call = st.cmp_calls.fetch_add(1, AtomicOrd::SeqCst) + 1;
        let panic_at = st.cmp_panic_at.load(AtomicOrd::SeqCst);
        if panic_at > 0 && call >= panic_at {
            panic!("test cmp hook panic");
        }
        Some(a.payload.cmp(&b.payload))
    }
    fn hook_cmp_applies(_: *mut u8, _: &GxAbstract) -> bool {
        true
    }
    fn hook_fmt(_: *mut u8, _: &GxAbstract) -> Option<arcstr::ArcStr> {
        None
    }
    fn hook_to_value(_: *mut u8, _: &GxAbstract) -> Option<abstract_value::CastHook> {
        None
    }
    fn hook_from_value(
        _: *mut u8,
        _: &Type,
        _: &Value,
    ) -> Option<abstract_value::CastHook> {
        None
    }

    let id = AbstractId::of(&crate::expr::ModPath::root(), "TestKey");
    let mk_key = |n: i64| {
        abstract_value::wrap(
            id,
            arcstr::literal!("TestKey"),
            TypSlice::from_iter([]),
            Value::I64(n),
        )
    };
    let mut state = HookState {
        eq_mode: AtomicUsize::new(0),
        cmp_panic_at: AtomicUsize::new(0),
        cmp_calls: AtomicUsize::new(0),
    };
    let hooks = ValueHookDispatch {
        state: (&mut state as *mut HookState).cast(),
        eq: hook_eq,
        eq_applies: hook_eq_applies,
        hash: hook_hash,
        cmp: hook_cmp,
        cmp_applies: hook_cmp_applies,
        fmt: hook_fmt,
        to_value: hook_to_value,
        from_value: hook_from_value,
        read_as_rep: |_, _| true,
    };

    // 1. Mid-merge panic inside `graphix_walk_keyed` is caught via `guard_panic`,
    //    leaves `seen`/`keys`/`order` consistent with no `KEY_SPENT` rows in
    //    `order`, and allows subsequent calls to proceed without UB.
    let mut m1 = netidx_value::Map::new();
    m1.insert_cow(mk_key(1), Value::I64(10));
    m1.insert_cow(mk_key(2), Value::I64(20));
    let mut m2 = netidx_value::Map::new();
    m2.insert_cow(mk_key(2), Value::I64(200));
    m2.insert_cow(mk_key(3), Value::I64(300));

    let mut s_word = 0u64;
    let mut k_word = 0u64;
    let mut o_word = 0u64;
    let leaf = SiteLeaf::keys();

    unsafe {
        with_value_hooks(&hooks, || {
            // Run 1: populate initial `seen` with m1.
            let locals = RunLocals::enter();
            let tv1 = TagValue::fired(Value::Map(m1.clone()));
            let w1 = graphix_walk(std::ptr::from_ref(&tv1).cast());
            std::mem::forget(tv1);
            let cap1 = graphix_walk_keyed(w1, &mut s_word, &mut k_word, &mut o_word, 1);
            assert_eq!(cap1, 2);
            assert!(locals.report().panic.is_none());
            graphix_walk_drop(w1);

            // Run 2: force reseat, let 1st cmp (`K(1) < K(2)`) pass and panic on 2nd cmp (`K(2) == K(2)`).
            state.eq_mode.store(1, AtomicOrd::SeqCst);
            state.cmp_calls.store(0, AtomicOrd::SeqCst);
            state.cmp_panic_at.store(2, AtomicOrd::SeqCst);
            let locals = RunLocals::enter();
            let tv2 = TagValue::fired(Value::Map(m2.clone()));
            let w2 = graphix_walk(std::ptr::from_ref(&tv2).cast());
            std::mem::forget(tv2);
            let cap2 = graphix_walk_keyed(w2, &mut s_word, &mut k_word, &mut o_word, 1);
            let report = locals.report();
            assert!(report.panic.is_some(), "expected cmp panic to be recorded");
            assert!(cap2 >= 1);
            assert_eq!((&(*w2).rows).len(), 2);
            assert!((&(*w2).rows).iter().all(|&r| (r & !ROW_NEW) < cap2));
            // Verify every row referenced by `order` is still `KEY_LIVE`.
            let keys = &*(k_word as *const Vec<u64>);
            let order = &*(o_word as *const Vec<u64>);
            assert_eq!(order.len(), 2);
            for &row in order {
                assert_eq!(keys[row as usize * KEY_STRIDE as usize], KEY_LIVE);
            }
            graphix_walk_drop(w2);

            // Run 3: disarm panic and run with m2; must merge cleanly with no UB.
            state.eq_mode.store(0, AtomicOrd::SeqCst);
            state.cmp_panic_at.store(0, AtomicOrd::SeqCst);
            let locals = RunLocals::enter();
            let tv3 = TagValue::fired(Value::Map(m2.clone()));
            let w3 = graphix_walk(std::ptr::from_ref(&tv3).cast());
            std::mem::forget(tv3);
            let cap3 = graphix_walk_keyed(w3, &mut s_word, &mut k_word, &mut o_word, 1);
            assert!(locals.report().panic.is_none());
            assert_eq!(cap3, 3);
            assert_eq!((&(*w3).rows).as_slice(), &[1, 2 | ROW_NEW]);
            graphix_walk_drop(w3);

            // 2. Panic inside `graphix_walk_cursor` (`held.range` past `SPLIT`)
            //    is caught via `guard_panic` and returns a valid droppable cursor.
            let mut big = netidx_value::Map::new();
            for i in 0..(SPLIT + 8) as i64 {
                big.insert_cow(mk_key(i), Value::I64(i));
            }
            state.cmp_calls.store(0, AtomicOrd::SeqCst);
            state.cmp_panic_at.store(1, AtomicOrd::SeqCst);
            let locals = RunLocals::enter();
            let tv_big = TagValue::fired(Value::Map(big));
            let w_big = graphix_walk(std::ptr::from_ref(&tv_big).cast());
            std::mem::forget(tv_big);
            let cur = graphix_walk_cursor(w_big, SPLIT + 1);
            assert!(!cur.is_null(), "panicked cursor must stay non-null for drop");
            assert!(locals.report().panic.is_some(), "expected range panic recorded");
            graphix_cursor_next(cur);
            graphix_cursor_drop(cur);
            graphix_walk_drop(w_big);
        });
        free_slot_chain(s_word, 0, Some(&leaf));
        free_slot_chain(k_word, 0, Some(&leaf));
        free_slot_chain(o_word, 0, None);
    }
}

#[test]
fn walked_list_cursor_handles_all_split_boundaries() {
    for len in [
        0usize,
        1,
        SPLIT - 1,
        SPLIT,
        SPLIT + 1,
        2 * SPLIT - 1,
        2 * SPLIT,
        2 * SPLIT + 1,
        200,
    ] {
        let list_val = list::from_iter((0..len as i64).map(Value::I64));
        let walked = Walked::new(list_val);
        assert_eq!(walked.len, len);
        let test_los: Vec<usize> = [
            0,
            1,
            len.saturating_sub(1),
            len,
            len + 5,
            SPLIT.saturating_sub(1),
            SPLIT,
            SPLIT + 1,
            2 * SPLIT - 1,
            2 * SPLIT,
            2 * SPLIT + 1,
        ]
        .into_iter()
        .collect();
        for lo in test_los {
            let mut cur = walked.cursor(lo);
            let mut got = Vec::new();
            loop {
                cur.step();
                if cur.parts[0].is_null() {
                    break;
                }
                let v = unsafe { &*cur.parts[0] };
                got.push(match v {
                    Value::I64(n) => *n,
                    other => panic!("unexpected list elem {other:?}"),
                });
            }
            let expected: Vec<i64> =
                if lo < len { (lo as i64..len as i64).collect() } else { Vec::new() };
            assert_eq!(got, expected, "len={len} lo={lo}");
        }
    }
}
