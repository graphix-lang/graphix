use super::{test_rig::emit_test_fn, *};

#[test]
fn pending_abort_drops_in_flight_bufs_and_owned_inputs_lifo() -> Result<()> {
    let emitted = emit_test_fn(
        &[types::I64, types::I64, types::I64, types::I64],
        &[],
        |cx, params| {
            open_buf(cx, BufKind::Walked, params[0]);
            open_buf(cx, BufKind::Cursor, params[1]);
            let arr_disc = cx.b.ins().iconst(types::I64, value_disc::ARRAY);
            let str_disc = cx.b.ins().iconst(types::I64, value_disc::STRING);
            cx.hold(LocalKind::Composite, CompiledExpr::new(arr_disc, params[2]));
            cx.hold(LocalKind::String, CompiledExpr::new(str_disc, params[3]));
            emit_pending_abort(cx.b, cx.env, cx.ctx)?;
            Ok(None)
        },
    )?;
    let calls = emitted.helper_calls();
    let cursor_pos = calls
        .iter()
        .position(|&c| c == "graphix_cursor_drop")
        .expect("cursor drop emitted");
    let walk_pos =
        calls.iter().position(|&c| c == "graphix_walk_drop").expect("walk drop emitted");
    assert!(
        cursor_pos < walk_pos,
        "cursor must drop before Walked (LIFO), got calls: {calls:?}"
    );
    let str_pos = calls
        .iter()
        .position(|&c| c == "graphix_arcstr_drop")
        .expect("arcstr drop emitted");
    let arr_pos = calls
        .iter()
        .position(|&c| c == "graphix_valarray_drop")
        .expect("valarray drop emitted");
    assert!(
        str_pos < arr_pos,
        "owned_input_stack must drop in LIFO order, got calls: {calls:?}"
    );
    Ok(())
}
