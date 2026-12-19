use super::{
    BuiltInLambda, DefTable, GXLambda, InstanceTypes, SelfCall, Tables, table::Known,
};
use crate::{
    Apply, CompileCtx, ExecCtx, LambdaId, LambdaInstanceId, Node, Scope, TagValue,
    TypArc, TypSlice,
    env::Env,
    expr::ExprId,
    ide::Ide,
    image::{self, ImageBuf},
    node::{compiler::compile, pattern::StructPatternNode},
    typ::{FnArgKind, FnArgType, FnType, Type},
};
use anyhow::Result;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Typ;
use parking_lot::Mutex;
use std::sync::Arc as SArc;
use triomphe::Arc;

fn instance_of(id: ExprId, row: Type) -> InstanceTypes {
    let mut table = DefTable::default();
    table.types.insert(id, row);
    InstanceTypes {
        tables: Tables { table: SArc::new(table), outer: None },
        known: Known::default(),
        ground: None,
    }
}

#[test]
fn a_closed_born_type_disjoint_from_a_closed_row_is_refused() {
    let (env, id) = (Env::default(), ExprId::new());
    let mut types = instance_of(id, Type::Primitive(Typ::I64.into()));
    let mut string = Type::Primitive(Typ::String.into());
    let err =
        types.settle_in(&env, id, &mut string).expect_err("string where the row is i64");
    assert!(
        err.to_string().contains("is string where its definition's check settled i64")
    );
}

#[test]
fn a_closed_born_type_beside_a_row_that_holds_it_or_is_held_by_it_stands() {
    let (env, id) = (Env::default(), ExprId::new());
    let mut wide = Type::Set(TypSlice::from_iter([
        Type::Primitive(Typ::I64.into()),
        Type::Primitive(Typ::String.into()),
    ]));
    let mut string = Type::Primitive(Typ::String.into());
    let mut types = instance_of(id, wide.clone());
    assert!(types.settle_in(&env, id, &mut string).unwrap());
    let mut types = instance_of(id, string);
    assert!(types.settle_in(&env, id, &mut wide).unwrap());
}

#[test]
fn lsp_records_trait_in_param_and_bound_positions() -> Result<()> {
    let mut state = crate::rt::GXRt::new_state()?;
    let ide = Arc::new(Mutex::new(Ide::default()));
    state.cx.env.ide = crate::ide::IdeMode::Lsp(Some(ide.clone()));
    let src = arcstr::literal!(
        "{ trait Show { val show: fn(self) -> i64 }; \
           let f = |x: Show| Show::show(x); \
           let g = 'a: Show |x: 'a| Show::show(x); \
           (f, g) }"
    );
    let spec = crate::expr::parser::parse_one(&src)?;
    let _node = crate::typ::bounds::scoped(|| {
        compile(&mut state.cx, BitFlags::empty(), spec, &Scope::root(), ExprId::new())
    })?;
    let ide = ide.lock();
    let sites: Vec<_> =
        ide.module_references.iter().filter(|m| m.canonical.ends_with("/Show")).collect();
    assert!(
        sites.len() >= 2,
        "expected ModuleRefSites for |x: Show| and 'a: Show, got {sites:?}"
    );
    assert_ne!(sites[0].pos, sites[1].pos);
    Ok(())
}

#[test]
fn builtin_and_lambda_decode_reject_mismatched_arity() {
    use crate::{
        BuiltIn,
        arg::{Built, Kind},
        image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
        node::Nop,
        rt::GXRt,
    };
    use arcstr::literal;

    #[derive(Debug)]
    struct TwoArg;
    impl BuiltIn for TwoArg {
        const NAME: &str = "test::two_arg_arity_check";
        const BUILT: Option<Built> =
            Some(Built { params: &[Kind::ANY, Kind::ANY], vargs: None, ret: Kind::ANY });

        fn init<'a, 'b, 'c, 'd>(
            _: &'a mut CompileCtx,
            _: &'a FnType,
            _: Option<&'d FnType>,
            _: &'b Scope,
            _: &'c [Node],
            _: ExprId,
        ) -> Result<Box<dyn Apply>> {
            Ok(Box::new(Self))
        }

        fn image_decode(
            _: &mut ExecCtx<'_>,
            _: &[Node],
            _: &mut &[u8],
        ) -> Result<Box<dyn Apply>, PackError> {
            Ok(Box::new(Self))
        }
    }
    impl Apply for TwoArg {
        fn image_encode(&self, _: &mut ImageBuf) -> Result<(), PackError> {
            Ok(())
        }
        fn update(&mut self, _: &mut ExecCtx<'_>, _: &mut [Node]) -> &TagValue {
            TagValue::phantom_ref()
        }
        fn sleep(&mut self, _: &mut ExecCtx<'_>) {}
    }

    let decode_builtin = |typ: &FnType,
                          from_len: usize|
     -> Result<BuiltInLambda, PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            typ.encode(&mut buf)?;
            literal!("test::two_arg_arity_check").encode(&mut buf)
        })
        .expect("encode");
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared =
            ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
        let mut state = GXRt::new_state().expect("state");
        state.register_builtin::<TwoArg>().expect("register");
        let from: Vec<Node> = (0..from_len).map(|_| Nop::new(Type::Bottom)).collect();
        let mut dec = shared.lock();
        DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            BuiltInLambda::image_decode(&mut state.view(), &from, &mut slice)
        })
    };

    let two_arg_fn = FnType {
        args: TypSlice::from_iter([
            FnArgType { kind: FnArgKind::Positional { name: None }, typ: Type::Bottom },
            FnArgType { kind: FnArgKind::Positional { name: None }, typ: Type::Bottom },
        ]),
        ..FnType::default()
    };
    let zero_arg_fn = FnType::default();

    assert!(decode_builtin(&two_arg_fn, 2).is_ok());
    assert!(matches!(decode_builtin(&two_arg_fn, 1), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_builtin(&two_arg_fn, 3), Err(PackError::InvalidFormat)));
    // Corrupt FnType claiming 0 args while Built requires 2 args must also fail.
    assert!(matches!(decode_builtin(&zero_arg_fn, 0), Err(PackError::InvalidFormat)));

    // Non-BUILT builtins with explicit ARITY and package signature arity also validate.
    #[derive(Debug)]
    struct ManualFixed;
    impl BuiltIn for ManualFixed {
        const NAME: &str = "test::manual_fixed_arity";
        const ARITY: Option<crate::arg::Arity> = Some(crate::arg::Arity::fixed(2));
        fn init<'a, 'b, 'c, 'd>(
            _: &'a mut CompileCtx,
            _: &'a FnType,
            _: Option<&'d FnType>,
            _: &'b Scope,
            _: &'c [Node],
            _: ExprId,
        ) -> Result<Box<dyn Apply>> {
            Ok(Box::new(Self))
        }
        fn image_decode(
            _: &mut ExecCtx<'_>,
            _: &[Node],
            _: &mut &[u8],
        ) -> Result<Box<dyn Apply>, PackError> {
            Ok(Box::new(Self))
        }
    }
    impl Apply for ManualFixed {
        fn image_encode(&self, _: &mut ImageBuf) -> Result<(), PackError> {
            Ok(())
        }
        fn update(&mut self, _: &mut ExecCtx<'_>, _: &mut [Node]) -> &TagValue {
            TagValue::phantom_ref()
        }
        fn sleep(&mut self, _: &mut ExecCtx<'_>) {}
    }
    let decode_manual = |typ: &FnType, from_len: usize| {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            typ.encode(&mut buf)?;
            literal!("test::manual_fixed_arity").encode(&mut buf)
        })
        .expect("encode");
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared =
            ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
        let mut state = GXRt::new_state().expect("state");
        state.register_builtin::<ManualFixed>().expect("register");
        let from: Vec<Node> = (0..from_len).map(|_| Nop::new(Type::Bottom)).collect();
        let mut dec = shared.lock();
        DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            BuiltInLambda::image_decode(&mut state.view(), &from, &mut slice)
        })
    };
    assert!(decode_manual(&two_arg_fn, 2).is_ok());
    assert!(matches!(decode_manual(&zero_arg_fn, 0), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_manual(&two_arg_fn, 1), Err(PackError::InvalidFormat)));
    // register_package_builtin rejects mismatched ARITY vs signature arity.
    let mut state = GXRt::new_state().expect("state");
    assert!(
        state
            .view()
            .register_package_builtin::<ManualFixed>(Some(crate::arg::Arity::fixed(1)))
            .is_err()
    );

    // GXLambda with args.len() != typ.args.len() must fail.
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    let body = Nop::new(Type::Bottom);
    EncodeImage::with(&mut enc, || -> Result<(), PackError> {
        LambdaId::new().encode(&mut buf)?;
        LambdaInstanceId::new().encode(&mut buf)?;
        image::slice_encode(&[StructPatternNode::Ignore], &mut buf)?;
        TypArc::new(two_arg_fn.clone()).encode(&mut buf)?;
        body.image_encode(&mut buf)?;
        Option::<SelfCall>::None.encode(&mut buf)?;
        image::lexical_encode(&crate::env::Lexical::default(), &mut buf)
    })
    .expect("encode gxl");
    let body_len = buf.len();
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let shared =
        ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
    let mut state = GXRt::new_state().expect("state");
    let mut dec = shared.lock();
    let gxl = DecodeImage::with(&mut dec, || {
        let mut slice = &bytes[..body_len];
        GXLambda::image_decode(&mut state.view(), &mut slice)
    });
    assert!(matches!(gxl, Err(PackError::InvalidFormat)));
}
