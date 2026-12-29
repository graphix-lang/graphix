use super::*;
use netidx_value::ValArray;

#[test]
fn key_type_check_does_not_change_place_identity() {
    assert_eq!(Step::Key(Value::I64(1), false), Step::Key(Value::I64(1), true));
}

#[test]
fn map_paths_refuse_reference_keys() {
    let key = crate::reference::reference(BindId::new(), None);
    let root = Value::Map(netidx_value::Map::new());
    let path = [Step::Key(key, true)];
    assert!(
        read_path(&root, &path)
            .unwrap_err()
            .to_string()
            .contains("references have no order")
    );
    assert!(
        write_path(&root, &path, Value::I64(1))
            .unwrap_err()
            .to_string()
            .contains("references have no order")
    );
}

#[cfg(target_os = "linux")]
#[test]
fn retained_path_prefixes_use_linear_memory() {
    const CHILD: &str = "GRAPHIX_PATH_MEMORY_CHILD";
    if std::env::var_os(CHILD).is_none() {
        let out = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "node::place::test::retained_path_prefixes_use_linear_memory",
                "--nocapture",
            ])
            .env(CHILD, "1")
            .output()
            .unwrap();
        assert!(
            out.status.success(),
            "{}\n{}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        return;
    }
    let rss = || {
        let status = std::fs::read_to_string("/proc/self/status").unwrap();
        status
            .lines()
            .find_map(|l| l.strip_prefix("VmRSS:"))
            .unwrap()
            .split_whitespace()
            .next()
            .unwrap()
            .parse::<usize>()
            .unwrap()
    };
    let before = rss();
    let mut paths: LPooled<Vec<Path>> = LPooled::take();
    let mut path = Path::new();
    for _ in 0..3_000 {
        path.push(Step::Index(0));
        paths.push(path.clone());
    }
    let used = rss().saturating_sub(before);
    assert!(used < 32 * 1024, "3000 retained prefixes used {used} KiB");
    assert_eq!(paths.last().unwrap().len(), 3_000);
}

#[test]
fn unchanged_path_reuses_its_link_and_pack_order() {
    let mut prefix = Path::new();
    prefix.push(Step::Index(2));
    let suffix = [Step::Field(arcstr::literal!("a")), Step::Index(-1)];
    let mut path = Path::new();
    path.set(&prefix, &suffix);
    let previous = path.clone();
    path.set(&prefix, &suffix);
    assert!(path.same_link(&previous));
    let flat: Path =
        [Step::Index(2), Step::Field(arcstr::literal!("a")), Step::Index(-1)]
            .as_slice()
            .into();
    assert_eq!(path, flat);
    let mut encoded = bytes::BytesMut::new();
    path.encode(&mut encoded).unwrap();
    assert_eq!(encoded.len(), path.encoded_len());
    let mut expected = bytes::BytesMut::new();
    flat.encode(&mut expected).unwrap();
    assert_eq!(encoded, expected);
    assert_eq!(Path::decode(&mut encoded.freeze()).unwrap(), path);
}

#[test]
fn deep_shared_path_drops_on_a_small_stack() {
    std::thread::Builder::new()
        .stack_size(512 * 1024)
        .spawn(|| {
            let mut path = Path::new();
            for _ in 0..50_000 {
                path.push(Step::Index(0));
            }
            assert_eq!(path.iter().count(), 50_000);
            drop(path);
        })
        .unwrap()
        .join()
        .unwrap();
}

/// A path is as long as a chain of place references, so a write
/// along it must not take a frame per step.
#[test]
fn deep_write_keeps_a_flat_stack() {
    const DEPTH: usize = 50_000;
    std::thread::Builder::new()
        .stack_size(512 * 1024)
        .spawn(|| {
            let mut root = Value::Array(ValArray::from_iter_exact(std::iter::empty()));
            for _ in 0..DEPTH {
                root = Value::Array(ValArray::from_iter_exact(std::iter::once(root)));
            }
            let path: Path = vec![Step::Index(0); DEPTH].as_slice().into();
            let written = write_path(&root, &path, Value::I64(7)).unwrap();
            assert_eq!(read_path(&written, &path).unwrap(), Value::I64(7));
        })
        .expect("spawn")
        .join()
        .expect("the write panicked");
}

#[test]
fn chainless_mut_never_resets_cell_to_bottom_on_birth_and_step() -> Result<()> {
    crate::typ::bounds::scoped(|| {
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let e = crate::expr::parser::parse_one("&mut never()")?;
        let mut node = crate::node::compiler::compile(
            &mut state.cx,
            BitFlags::empty(),
            e,
            &scope,
            ExprId::new(),
        )?;
        let cell = match node.view() {
            NodeView::ByRef(br) => br.id,
            _ => panic!("expected ByRef"),
        };
        let mut ctx = state.view();
        ctx.apply_deferred();

        // Run 1: birth stands bottom, then a write through `*r <- 88` stores 88.
        ctx.under(crate::View::Birth, |ctx| {
            let _ = node.update(ctx);
        });
        ctx.deliver(cell, TagValue::fired(Value::I64(88)), Notify::Walk);
        assert_eq!(
            ctx.rt
                .store_get(&cell)
                .map(|(tv, _)| (tv.tag().is_bottom(), tv.value_cloned())),
            Some((false, Value::I64(88)))
        );

        // Wake (non-birth) keeps the written value.
        ctx.under(crate::View::Wake, |ctx| {
            let _ = node.update(ctx);
        });
        assert_eq!(
            ctx.rt
                .store_get(&cell)
                .map(|(tv, _)| (tv.tag().is_bottom(), tv.value_cloned())),
            Some((false, Value::I64(88)))
        );

        // Rebirth (`View::Birth` and `View::Step`) resets chainless `&mut never()` to bottom.
        for view in [crate::View::Birth, crate::View::Step] {
            ctx.deliver(cell, TagValue::fired(Value::I64(88)), Notify::Walk);
            ctx.under(view, |ctx| {
                let _ = node.update(ctx);
            });
            let (tv, _) = ctx.rt.store_get(&cell).expect("cell stored");
            assert!(
                tv.tag().is_bottom(),
                "chainless &mut never() leaked {:?} across {view:?}",
                tv.value_cloned()
            );
        }
        Ok(())
    })
}

#[test]
fn image_decode_records_on_clock_readers_for_rollback() -> Result<()> {
    use crate::{
        Apply, LambdaId, LambdaInstanceId,
        image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
        node::{Nop, lambda::GXLambda},
    };
    let count_readers = |state: &crate::ExecState, id: BindId| -> usize {
        let mut n = 0;
        let var = state.rt.var_of(id);
        state.rt.readers(var, &mut |_| n += 1);
        n
    };
    // 1. Deref::image_decode with an OnClock
    let clock_id = BindId::new();
    let spec = Arc::new(crate::expr::parser::parse_one("*r")?);
    let deref = Deref::with(
        spec,
        Type::Bottom,
        Nop::new(Type::Bottom),
        ExprId::new(),
        None,
        ReadStamp::default(),
        Some(OnClock::Event(clock_id)),
    );
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || deref.image_encode(&mut buf)).unwrap();
    let body_len = buf.len();
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let shared = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap().share();
    let mut state = crate::rt::GXRt::new_state()?;
    let decoded_ids: Vec<BindId> = {
        let mut dec = shared.lock();
        let mut ctx = state.view();
        let node = DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            crate::image::nodes::decode_node(&mut ctx, &mut slice).unwrap()
        });
        ctx.drop_deferred();
        let mut refs = crate::Refs::default();
        node.refs(&mut refs);
        let mut found = Vec::new();
        refs.with_refs(|id| found.push(id));
        found
    };
    assert_eq!(decoded_ids.len(), 1);
    for id in decoded_ids {
        assert_eq!(
            count_readers(&state, id),
            0,
            "Deref::image_decode leaked reader after drop_deferred"
        );
    }
    let decoded_ids2: Vec<BindId> = {
        let mut dec = shared.lock();
        let mut ctx = state.view();
        let node = DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            crate::image::nodes::decode_node(&mut ctx, &mut slice).unwrap()
        });
        ctx.apply_deferred();
        let mut refs = crate::Refs::default();
        node.refs(&mut refs);
        let mut found = Vec::new();
        refs.with_refs(|id| found.push(id));
        found
    };
    assert_eq!(decoded_ids2.len(), 1);
    for id in decoded_ids2 {
        assert_eq!(count_readers(&state, id), 1);
    }

    // 2. GXLambda::image_decode with outer_on_call and quiet_captures
    let outer_id = BindId::new();
    let on_call_id = BindId::new();
    let quiet_id = BindId::new();
    let ftype = TypArc::new(crate::typ::FnType::default());
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || -> Result<(), PackError> {
        LambdaId::new().encode(&mut buf)?;
        LambdaInstanceId::new().encode(&mut buf)?;
        crate::image::slice_encode::<crate::node::pattern::StructPatternNode>(
            &[],
            &mut buf,
        )?;
        ftype.encode(&mut buf)?;
        Nop::new(Type::Bottom).image_encode(&mut buf)?;
        Option::<crate::node::lambda::SelfCall>::None.encode(&mut buf)?;
        crate::image::lexical_encode(&crate::env::Lexical::default(), &mut buf)?;
        Some(on_call_id).encode(&mut buf)?;
        Some((outer_id, ExprId::new())).encode(&mut buf)?;
        crate::image::slice_encode::<BindId>(&[quiet_id], &mut buf)
    })
    .unwrap();
    let body_len = buf.len();
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let shared = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap().share();
    let mut state = crate::rt::GXRt::new_state()?;
    let first_ref = |refs: &crate::Refs| -> BindId {
        let mut found = None;
        refs.with_refs(|id| found = Some(id));
        found.expect("decoded reader ref")
    };
    let decoded_outer_id = {
        let mut dec = shared.lock();
        let mut ctx = state.view();
        let gxl = DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            GXLambda::image_decode(&mut ctx, &mut slice).unwrap()
        });
        assert!(gxl.has_quiet_captures());
        ctx.drop_deferred();
        let mut refs = crate::Refs::default();
        gxl.refs(&mut refs);
        first_ref(&refs)
    };
    assert_eq!(
        count_readers(&state, decoded_outer_id),
        0,
        "GXLambda::image_decode leaked reader after drop_deferred"
    );
    let decoded_outer_id2 = {
        let mut dec = shared.lock();
        let mut ctx = state.view();
        let mut gxl = DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            GXLambda::image_decode(&mut ctx, &mut slice).unwrap()
        });
        assert!(gxl.has_quiet_captures());
        let mut refs = crate::Refs::default();
        gxl.refs(&mut refs);
        let id = first_ref(&refs);
        ctx.apply_deferred();
        gxl.delete(&mut ctx);
        id
    };
    assert_eq!(count_readers(&state, decoded_outer_id2), 0);

    // 3. ClockedDefault::image_decode with outer reader rollback & active flag
    let cd_clock = BindId::new();
    let cd_outer = BindId::new();
    let cd_quiet = BindId::new();
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || -> Result<(), PackError> {
        Some(cd_clock).encode(&mut buf)?;
        Some((cd_outer, ExprId::new())).encode(&mut buf)?;
        crate::image::slice_encode::<BindId>(&[cd_quiet], &mut buf)?;
        Nop::new(Type::Bottom).image_encode(&mut buf)
    })
    .unwrap();
    let body_len = buf.len();
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let shared = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap().share();
    let mut state = crate::rt::GXRt::new_state()?;
    let decoded_cd_outer = {
        let mut dec = shared.lock();
        let mut ctx = state.view();
        let node = DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            crate::node::callsite::ClockedDefault::image_decode(&mut ctx, &mut slice)
                .unwrap()
        });
        assert!(
            node.downcast_ref::<crate::node::callsite::ClockedDefault>()
                .is_some_and(crate::node::callsite::ClockedDefault::is_active)
        );
        ctx.drop_deferred();
        let mut refs = crate::Refs::default();
        node.refs(&mut refs);
        first_ref(&refs)
    };
    assert_eq!(
        count_readers(&state, decoded_cd_outer),
        0,
        "ClockedDefault::image_decode leaked reader after drop_deferred"
    );
    let decoded_cd_outer2 = {
        let mut dec = shared.lock();
        let mut ctx = state.view();
        let mut node = DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            crate::node::callsite::ClockedDefault::image_decode(&mut ctx, &mut slice)
                .unwrap()
        });
        let mut refs = crate::Refs::default();
        node.refs(&mut refs);
        let id = first_ref(&refs);
        ctx.apply_deferred();
        node.delete(&mut ctx);
        id
    };
    assert_eq!(count_readers(&state, decoded_cd_outer2), 0);
    Ok(())
}
