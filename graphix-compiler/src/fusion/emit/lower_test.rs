use super::*;
use cranelift_frontend::FunctionBuilderContext;

#[test]
fn helper_argument_mismatches_are_compiler_errors() {
    for count in [0, 5] {
        let result = std::panic::catch_unwind(|| {
            let mut names = Names::default();
            let ids =
                HelperFuncIds::new(CallConv::SystemV, |_, sig| Ok(names.local(sig)))
                    .unwrap();
            let names = RefCell::new(&mut names);
            let refs = HelperRefs::new(&ids, &names);
            let mut func = Function::new();
            let mut context = FunctionBuilderContext::new();
            let mut b = FunctionBuilder::new(&mut func, &mut context);
            let entry = b.create_block();
            b.switch_to_block(entry);
            b.seal_block(entry);
            let word = b.ins().iconst(types::I64, 1);
            let _ = refs.call(&mut b, "graphix_value_checked_add", &[word; 5][..count]);
        });
        assert!(result.is_err(), "accepted {count} argument words");
    }
}

#[test]
fn a_frame_past_the_bound_is_refused() {
    let mut func = Function::new();
    for size in [MAX_FRAME as u32 / 2, MAX_FRAME as u32 / 2, 8] {
        assert!(check_frame(&func, "k").is_ok());
        func.create_sized_stack_slot(StackSlotData::new(
            StackSlotKind::ExplicitSlot,
            size,
            3,
        ));
    }
    let e = check_frame(&func, "k").unwrap_err();
    assert!(e.to_string().contains("de-fuse"), "{e}");
}

#[test]
fn helper_spill_space_is_bounded_by_one_call() -> Result<()> {
    let mut names = Names::default();
    let ids = HelperFuncIds::new(CallConv::SystemV, |_, sig| Ok(names.local(sig)))?;
    let names = RefCell::new(&mut names);
    let refs = HelperRefs::new(&ids, &names);
    let mut func = Function::new();
    let mut context = FunctionBuilderContext::new();
    let mut b = FunctionBuilder::new(&mut func, &mut context);
    let entry = b.create_block();
    b.switch_to_block(entry);
    b.seal_block(entry);
    let disc = b.ins().iconst(types::I64, netidx_value::Typ::I64 as i64);
    let payload = b.ins().iconst(types::I64, 1);
    for _ in 0..1000 {
        refs.call(&mut b, "graphix_value_checked_add", &[disc, payload, disc, payload])?;
    }
    b.ins().return_(&[]);
    b.finalize(super::super::jit::host_isa()?.frontend_config());
    let bytes: u32 = func.sized_stack_slots.values().map(|s| s.size).sum();
    assert!(bytes <= 48, "helper spill frame grew to {bytes} bytes");
    Ok(())
}
