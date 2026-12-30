mod tests {
    use super::super::*;
    use crate::{
        expr::{Expr, ExprKind},
        typ::Type,
    };
    use arcstr::literal;
    use netidx_value::Value;

    /// Counts no image writes are refused at decode, before a reader
    /// reserves anything or lifts a counter.
    #[test]
    fn id_counts_out_of_their_regions_are_refused() {
        use crate::ids::{IdSpan, IdSpans, MINT_BASE};
        let empty = IdSpans::default();
        let good = IdSpans {
            reserved: IdSpan { floor: 0, extent: 10 },
            minted: IdSpan { floor: MINT_BASE, extent: MINT_BASE + 10 },
        };
        let bad = [
            IdSpans { reserved: IdSpan { floor: 0, extent: MINT_BASE + 1 }, ..empty },
            IdSpans { reserved: IdSpan { floor: 5, extent: 2 }, ..empty },
            IdSpans { minted: IdSpan { floor: 0, extent: u64::MAX - 1 }, ..empty },
            IdSpans {
                minted: IdSpan { floor: MINT_BASE, extent: 3 * MINT_BASE },
                ..empty
            },
        ];
        let round = |s: IdSpans| {
            let counts = IdCounts::from_each([s, empty, empty, empty]);
            let mut buf = BytesMut::new();
            counts.encode(&mut buf).unwrap();
            IdCounts::decode(&mut buf.freeze())
        };
        assert!(round(empty).is_ok() && round(good).is_ok());
        for b in bad {
            assert!(round(b).is_err(), "{b:?}");
        }
    }

    fn expr_start(dec: &ImageDecoder) -> u64 {
        match dec.relocations.expr {
            Some(IdRelocation::Decode { start, .. }) => start,
            r => panic!("{r:?}"),
        }
    }

    /// Measure `items`, then write each, asserting it is as long as it
    /// measured.
    fn pack_all<T: Pack>(items: &[T], enc: &mut ImageEncoder) -> Packed {
        let measure = |enc: &mut ImageEncoder| -> Vec<usize> {
            EncodeImage::with(enc, || items.iter().map(|i| i.encoded_len()).collect())
        };
        let bounds = measure(enc);
        let buf = EncodeImage::with(enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            for (i, bound) in items.iter().zip(bounds) {
                let before = buf.len();
                i.encode(&mut buf).unwrap();
                assert_eq!(buf.len() - before, bound);
            }
            buf
        });
        Packed::new(enc, buf)
    }

    /// A derived `Pack` frame measures every field before writing any,
    /// and its header is what the fields then write, whatever else was
    /// measured first: another measurement of the frame, or of its
    /// fields out of order.
    #[test]
    fn a_frame_measures_what_it_writes() {
        use crate::{expr::parser::parse_type, typ::Type};
        #[derive(Debug, netidx_derive::Pack)]
        struct Pair {
            a: Type,
            b: Type,
        }
        let pair =
            Pair { a: parse_type("Array<i64>").unwrap(), b: parse_type("i64").unwrap() };
        let mut enc = ImageEncoder::new();
        let measured = EncodeImage::with(&mut enc, || pair.encoded_len());
        let buf = EncodeImage::with(&mut enc, || {
            assert_eq!(pair.encoded_len(), measured);
            let _ = (pair.b.encoded_len(), pair.a.encoded_len());
            let mut buf = ImageBuf::with_capacity(measured);
            pair.encode(&mut buf).unwrap();
            assert_eq!(buf.len(), measured);
            assert_eq!(pair.encoded_len(), measured);
            12345_u64.encode(&mut buf).unwrap();
            buf
        });
        let packed = Packed::new(&mut enc, buf);
        let mut dec = packed.decoder(&enc);
        DecodeImage::with(&mut dec, || {
            let mut input = packed.body();
            let decoded = Pair::decode(&mut input).unwrap();
            assert_eq!(decoded.a, pair.a);
            assert_eq!(decoded.b, pair.b);
            assert_eq!(u64::decode(&mut input).unwrap(), 12345);
            assert!(input.is_empty());
        });
    }

    /// An object measured before the image's definitions were appended
    /// and first written after has no definition to name: its write is
    /// refused, as a first sight after them is.
    #[test]
    fn a_definition_after_finish_is_refused() {
        use crate::expr::parser::parse_type;
        let (measured, unseen) =
            (parse_type("i64").unwrap(), parse_type("string").unwrap());
        let mut enc = ImageEncoder::new();
        EncodeImage::with(&mut enc, || measured.encoded_len());
        let _ = Packed::new(&mut enc, ImageBuf::with_capacity(0));
        EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            assert!(measured.encode(&mut buf).is_err());
            assert!(unseen.encode(&mut buf).is_err());
        });
    }

    /// A type measured and written on the fly, then dropped, leaves no
    /// key behind for the next type built at its address.
    #[test]
    fn a_dropped_type_frees_no_key() {
        use crate::expr::parser::parse_type;
        let texts: Vec<String> =
            (0..64).map(|i| format!("fn(x: Array<i64>) -> [`T{i}, null]")).collect();
        let mut enc = ImageEncoder::new();
        let buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            for text in &texts {
                let t = parse_type(text).unwrap();
                let len = t.encoded_len();
                let before = buf.len();
                t.encode(&mut buf).unwrap();
                assert_eq!(buf.len() - before, len);
            }
            buf
        });
        let packed = Packed::new(&mut enc, buf);
        let mut dec = packed.decoder(&enc);
        DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            for text in &texts {
                assert_eq!(Type::decode(&mut b).unwrap(), parse_type(text).unwrap());
            }
            assert!(b.is_empty());
        });
    }

    /// A corrupt image decodes to an answer, never an unbounded
    /// recursion: every byte of a type's image rewritten to every small
    /// value, some of which make a definition reach back into its own
    /// decode.
    #[test]
    fn a_corrupt_image_fails_the_read() {
        use crate::expr::parser::parse_type;
        let t = parse_type(
            "Array<(Array<string>, Foo<(Array<u8>, Bar<Array<bool>>, Array<i32>)>, Array<i64>)>",
        )
        .unwrap();
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[t.clone()], &mut enc);
        let ords = packed.offsets.len() as u8;
        let mut refused = 0;
        for at in 0..packed.image.len() {
            for v in 0..ords + 4 {
                let mut image = packed.image.to_vec();
                image[at] = v;
                let bad = Packed {
                    image: Bytes::from(image),
                    body: packed.body,
                    offsets: packed.offsets.clone(),
                };
                let mut dec = bad.decoder(&enc);
                let r = DecodeImage::with(&mut dec, || Type::decode(&mut bad.body()));
                refused += r.is_err() as usize;
            }
        }
        assert!(refused > 0, "no rewrite was refused");
    }

    /// An input address reused for a different expression within a
    /// session names the new expression, not the old one.
    #[test]
    fn reused_address_is_not_an_alias() {
        use crate::expr::parser::parse_one;
        let mut slot = Box::new(parse_one("1").unwrap());
        let expected = parse_one("2").unwrap();
        let mut enc = ImageEncoder::new();
        let buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            slot.encode(&mut buf).unwrap();
            *slot = expected.clone();
            slot.encode(&mut buf).unwrap();
            buf
        });
        let packed = Packed::new(&mut enc, buf);
        let mut dec = packed.decoder(&enc);
        let actual = DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            Expr::decode(&mut b).unwrap();
            Expr::decode(&mut b).unwrap()
        });
        assert_eq!(actual, expected);
    }

    #[test]
    fn ids_relocate_into_a_reserved_block() {
        let a = ExprId::new();
        let b = ExprId::new();
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[a, b, a], &mut enc);
        // minted; the span runs from the smallest to one past the largest
        let span = IdSpan {
            floor: a.inner().min(b.inner()),
            extent: a.inner().max(b.inner()) + 1,
        };
        let spans = IdSpans { minted: span, ..IdSpans::default() };
        assert_eq!(enc.counts(), IdCounts { expr: spans, ..IdCounts::default() });
        // each written as its offset from the first minted id
        let mut raw = ImageBuf::with_capacity(0);
        for id in [a, b, a] {
            encode_varint(((id.inner() - crate::ids::MINT_BASE) << 1) | 1, &mut raw);
        }
        assert_eq!(&packed.image[..], &raw.freeze()[..]);
        let mut dec = packed.decoder(&enc);
        let start = expr_start(&dec);
        let after = ExprId::new();
        let a_first = a.inner() < b.inner();
        DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            let (x, y, z) = (
                ExprId::decode(&mut b).unwrap(),
                ExprId::decode(&mut b).unwrap(),
                ExprId::decode(&mut b).unwrap(),
            );
            assert_eq!(x, z);
            assert_ne!(x, y);
            assert_ne!(x, a);
            assert!(x.inner() < after.inner() && y.inner() < after.inner());
            // the block holds the span, floor first, in order
            assert_eq!(x.inner().min(y.inner()), start);
            assert_eq!(x.inner() < y.inner(), a_first);
            // in the reserved region, so a scope component minted from a
            // relocated id never spells one the image's text holds
            assert!(x.inner().max(y.inner()) < crate::ids::MINT_BASE);
            // a second decoder of the same image gets its own block
            let dec2 = ImageDecoder::new(enc.counts(), Bytes::new(), Vec::new()).unwrap();
            assert!(expr_start(&dec2) >= start + spans.len());
        });
    }

    /// A runtime restored from an image mints after other runtimes
    /// restored theirs, and writes an image of its own: the span it
    /// records holds its own ids, never the blocks the others reserved,
    /// so a chain of such images stays small and reservable.
    #[test]
    fn a_chain_of_restores_keeps_its_span() {
        let mut carried = ExprId::new();
        for round in 0..100 {
            let fresh = ExprId::new();
            let mut enc = ImageEncoder::new();
            let packed = pack_all(&[carried, fresh], &mut enc);
            let len = enc.counts().expr.len();
            assert!(len < 1 << 20, "round {round}: the image spans {len} ids");
            let mut dec = packed.decoder(&enc);
            let _concurrent = ImageDecoder::new(enc.counts(), Bytes::new(), Vec::new())
                .expect("a reservable span");
            carried = DecodeImage::with(&mut dec, || {
                ExprId::decode(&mut packed.body()).unwrap()
            });
        }
    }

    /// An id outside the span the image recorded fails the read rather
    /// than relocating onto an id this process minted.
    #[test]
    fn an_id_outside_the_span_is_refused() {
        let a = ExprId::new();
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[a], &mut enc);
        let mut dec = packed.decoder(&enc);
        let mut bad = ImageBuf::with_capacity(0);
        encode_varint(crate::ids::to_wire(a.inner() + 1), &mut bad);
        let bad = bad.freeze();
        DecodeImage::with(&mut dec, || {
            assert!(ExprId::decode(&mut packed.body()).is_ok());
            assert!(ExprId::decode(&mut &bad[..]).is_err());
        });
    }

    /// A span no block can hold is refused before anything reserves.
    #[test]
    fn an_unreservable_span_is_refused() {
        let huge = IdSpans {
            reserved: IdSpan { floor: 0, extent: crate::ids::MINT_BASE },
            ..IdSpans::default()
        };
        assert!(
            ImageDecoder::new(
                IdCounts { bind: huge, ..IdCounts::default() },
                Bytes::new(),
                Vec::new()
            )
            .is_err()
        );
    }

    /// Instance ids are a relocated domain like the others.
    #[test]
    fn instance_ids_relocate() {
        let a = LambdaInstanceId::new();
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[a], &mut enc);
        assert_eq!(enc.counts().instance.len(), 1);
        let mut dec = packed.decoder(&enc);
        let decoded = DecodeImage::with(&mut dec, || {
            LambdaInstanceId::decode(&mut packed.body()).unwrap()
        });
        let after = LambdaInstanceId::new();
        assert_ne!(decoded, a);
        assert!(decoded.inner() < after.inner());
    }

    /// A definition that references its own ordinal fails the read
    /// instead of recursing until the stack runs out.
    #[test]
    fn a_self_referencing_definition_is_refused() {
        // ordinal 0 is defined at offset 0 as a reference to ordinal 0
        let image = Bytes::from_static(&[REF, 0]);
        let mut dec =
            ImageDecoder::new(IdCounts::default(), image.clone(), vec![(0, 2)]).unwrap();
        DecodeImage::with(&mut dec, || {
            assert!(Expr::decode(&mut &image[..]).is_err());
        });
    }

    /// Decoding an expression nested far deeper than a small stack holds
    /// grows the stack as the compile that built it did.
    #[test]
    fn a_deep_expression_decodes_on_a_small_stack() {
        use crate::expr::parser::parse_one;
        let text = vec!["1"; 900].join(" + ");
        let e = parse_one(&text).unwrap();
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[e.clone()], &mut enc);
        let mut dec = packed.decoder(&enc);
        let ok = std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(move || {
                DecodeImage::with(&mut dec, || Expr::decode(&mut packed.body()).is_ok())
            })
            .unwrap()
            .join()
            .unwrap();
        assert!(ok);
    }

    /// A recursive typedef's cells decode onto the definition the decoded
    /// typedef owns, the one being built included, and nothing else
    /// keeps it: dropping the decoded defs and the session frees it.
    #[test]
    fn typedef_cells_decode_onto_their_definition() {
        use crate::env::{Env, TypeDef};
        let mut env = Env::default();
        let scope = ModPath::root();
        for src in [
            "type L = [`Nil, `Cons(i64, L)]",
            "type A = [`End, `A(B)]",
            "type B = [`End, `B(A)]",
        ] {
            let expr = crate::expr::parser::parse_one(src).unwrap();
            let ExprKind::TypeDef(td) = &expr.kind else { unreachable!() };
            env.deftype(
                &scope,
                &td.name,
                td.params.clone(),
                &td.body,
                true,
                None,
                expr.pos,
                expr.pos,
                expr.ori.clone(),
            )
            .unwrap();
        }
        env.seed_typedef_refs();
        let defs = env.lexical.typedefs.get(&scope).unwrap();
        let tds: Vec<TypeDef> =
            ["L", "A", "B"].iter().map(|n| defs.get(*n).unwrap().clone()).collect();
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&tds, &mut enc);
        fn target(t: &Type, name: &str) -> Option<Resolved> {
            let mut found = match t {
                Type::Ref(tr) if tr.name.ends_with(name) => tr.resolved(),
                _ => None,
            };
            t.for_each_child(&mut |c| found = found.take().or_else(|| target(c, name)));
            found
        }
        let mut dec = packed.decoder(&enc);
        drop(enc);
        let decoded: Vec<TypeDef> = DecodeImage::with(&mut dec, || {
            let mut body = packed.body();
            tds.iter().map(|_| TypeDef::decode(&mut body).unwrap()).collect()
        });
        let (l, a, b) = (&decoded[0], &decoded[1], &decoded[2]);
        for (from, name, to) in [(l, "L", l), (a, "B", b), (b, "A", a)] {
            let r = target(from.typ(), name).expect("a live cell");
            assert!(sync::Arc::ptr_eq(&r, &to.def), "{name} decoded twice");
            assert!(!sync::Arc::ptr_eq(&r, &tds[0].def), "decoded onto the original");
        }
        let held: Vec<Weak<ResolvedRef>> =
            decoded.iter().map(|td| sync::Arc::downgrade(&td.def)).collect();
        drop(decoded);
        drop(dec);
        assert!(
            held.iter().all(|w| w.upgrade().is_none()),
            "a decoded definition leaked"
        );
    }

    #[test]
    fn types_share_by_content() {
        use crate::typ::{SchemeGraph, TVar};
        use netidx_value::Typ;
        let a =
            SchemeGraph::seal_declared(&Type::TVar(TVar::empty_generic(literal!("a"))));
        let b =
            SchemeGraph::seal_declared(&Type::TVar(TVar::empty_generic(literal!("a"))));
        let tuple = |var: &Type| {
            Type::Tuple(TypSlice::from_iter([
                Type::Primitive(Typ::I64.into()),
                var.clone(),
            ]))
        };
        let (t1, t2) = (tuple(&a), tuple(&a));
        let other = tuple(&b);
        assert!(!TypSlice::ptr_eq(
            match &t1 {
                Type::Tuple(x) => x,
                _ => unreachable!(),
            },
            match &t2 {
                Type::Tuple(x) => x,
                _ => unreachable!(),
            }
        ));
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[t1, t2, other], &mut enc);
        // the two tuples, the other tuple, the primitive and two scheme refs
        assert_eq!(enc.types.len(), 5);
        let mut dec = packed.decoder(&enc);
        DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            let d1 = Type::decode(&mut b).unwrap();
            let d2 = Type::decode(&mut b).unwrap();
            let d3 = Type::decode(&mut b).unwrap();
            assert!(!b.has_remaining());
            assert_eq!(d1, d2);
            let (Type::Tuple(x1), Type::Tuple(x2), Type::Tuple(x3)) = (&d1, &d2, &d3)
            else {
                panic!("{d1:?} {d2:?} {d3:?}")
            };
            assert!(TypSlice::ptr_eq(x1, x2), "equal types decode to one value");
            assert!(!TypSlice::ptr_eq(x1, x3));
            let (Type::Scheme(s1), Type::Scheme(s3)) = (&x1[1], &x3[1]) else { panic!() };
            assert!(!s1.same_scheme(s3), "a different scheme graph is a different type");
        });
    }

    /// A program's origin carries its text once: the source is written
    /// without it and decodes holding the origin's.
    #[test]
    fn a_program_origin_writes_its_text_once() {
        let text = literal!("let x = 1; x + 1 // a program long enough to see twice");
        let ori = Arc::new(Origin::new(None, Source::Program, text.clone()));
        let expr = Expr {
            id: ExprId::new(),
            ori,
            pos: Default::default(),
            kind: ExprKind::Constant(Value::I64(1)),
            dec: None,
            str_form: Default::default(),
            radix: Default::default(),
            end: Default::default(),
        };
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[expr], &mut enc);
        let seen =
            packed.image.windows(text.len()).filter(|w| *w == text.as_bytes()).count();
        assert_eq!(seen, 1, "the program text is written {seen} times");
        let mut dec = packed.decoder(&enc);
        DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            let d = Expr::decode(&mut b).unwrap();
            assert_eq!(d.ori.source, Source::Program);
            assert_eq!(d.ori.text, text);
        });
    }

    #[test]
    fn expression_clones_share_one_definition() {
        let ori = Arc::new(Origin::new(
            None,
            Source::Vfs(literal!("/test")),
            literal!("1 + 2"),
        ));
        let child = Expr {
            id: ExprId::new(),
            ori: ori.clone(),
            pos: Default::default(),
            kind: ExprKind::Constant(Value::I64(1)),
            dec: None,
            str_form: Default::default(),
            radix: Default::default(),
            end: Default::default(),
        };
        let parent = Expr {
            id: ExprId::new(),
            ori: ori.clone(),
            pos: Default::default(),
            kind: ExprKind::Array { args: Arc::from_iter([child]) },
            dec: None,
            str_form: Default::default(),
            radix: Default::default(),
            end: Default::default(),
        };
        let clone = parent.clone();
        let ExprKind::Array { args } = &parent.kind else { unreachable!() };
        let child_clone = args[0].clone();
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[parent.clone(), clone, child_clone], &mut enc);
        // the parent and its child are the only definitions
        assert_eq!(enc.exprs.len(), 2);
        let mut dec = packed.decoder(&enc);
        DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            let d1 = Expr::decode(&mut b).unwrap();
            let d2 = Expr::decode(&mut b).unwrap();
            let d3 = Expr::decode(&mut b).unwrap();
            assert!(!b.has_remaining());
            assert_eq!(d1.id, d2.id);
            assert_eq!(d1, d2);
            let ExprKind::Array { args } = &d1.kind else { panic!("{d1:?}") };
            assert_eq!(args[0].id, d3.id);
            assert_eq!(args[0], d3);
        });
    }

    #[test]
    fn expressions_keep_ids_and_share_origins() {
        let ori =
            Arc::new(Origin::new(None, Source::Vfs(literal!("/test")), literal!("1; 2")));
        let mk = |v: i64| Expr {
            id: ExprId::new(),
            ori: ori.clone(),
            pos: Default::default(),
            kind: ExprKind::Constant(Value::I64(v)),
            dec: None,
            str_form: Default::default(),
            radix: Default::default(),
            end: Default::default(),
        };
        let (e1, e2) = (mk(1), mk(2));
        let mut enc = ImageEncoder::new();
        let packed = pack_all(&[e1.clone(), e2.clone()], &mut enc);
        assert_eq!(
            enc.counts().expr.minted,
            IdSpan { floor: e1.id.inner(), extent: e2.id.inner() + 1 }
        );
        let mut dec = packed.decoder(&enc);
        let start = expr_start(&dec);
        DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            let d1 = Expr::decode(&mut b).unwrap();
            let d2 = Expr::decode(&mut b).unwrap();
            assert!(b.is_empty());
            assert!(Arc::ptr_eq(&d1.ori, &d2.ori), "one origin, two expressions");
            assert!(!Arc::ptr_eq(&d1.ori, &ori));
            assert_eq!(d1.ori.text, ori.text);
            assert_ne!(d1.id, d2.id);
            assert_eq!(d1.id.inner() - start, 0);
            assert_eq!(d2.id.inner() - start, e2.id.inner() - e1.id.inner());
            assert_eq!(d1.kind, ExprKind::Constant(Value::I64(1)));
        });
    }
}

mod decode_tests {
    use super::super::*;
    use crate::typ::{TVar, Type};
    use arcstr::literal;
    use netidx_value::Typ;

    /// Sealed `X = [i64, ('a, 'b)]` with each variable constrained by `X`, and
    /// its body's length.
    fn sealed_graph() -> (Bytes, Vec<(u64, u64)>, IdCounts, usize) {
        use crate::typ::SchemeGraph;
        let a = TVar::empty_generic(literal!("a"));
        let b = TVar::empty_generic(literal!("b"));
        let tup = Type::Tuple(TypSlice::from_iter([
            Type::TVar(a.clone()),
            Type::TVar(b.clone()),
        ]));
        let raw = Type::Set(TypSlice::from_iter([Type::Primitive(Typ::I64.into()), tup]));
        a.add_cell_constraint(raw.clone());
        b.add_cell_constraint(raw.clone());
        let t = SchemeGraph::seal_declared(&raw);
        let mut enc = ImageEncoder::new();
        let lens = EncodeImage::with(&mut enc, || t.encoded_len());
        let mut buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            t.encode(&mut buf).unwrap();
            buf
        });
        assert_eq!(buf.len(), lens);
        let offsets = enc.finish(&mut buf);
        (buf.freeze(), offsets, enc.counts(), lens)
    }

    fn read(
        dec: &mut ImageDecoder,
        image: &Bytes,
        body: usize,
    ) -> Result<Type, PackError> {
        DecodeImage::with(dec, || Type::decode(&mut &image[..body]))
    }

    /// A read that failed fails again on the same decoder: it left none
    /// of the objects it entered behind for the retry to take as built.
    #[test]
    fn a_failed_read_leaves_nothing_built() {
        let (image, offsets, counts, body) = sealed_graph();
        for at in offsets.iter().map(|(at, _)| *at as usize) {
            let mut bad = image.to_vec();
            bad[at] = 0xff;
            let bad = Bytes::from(bad);
            let mut dec =
                ImageDecoder::new(counts, bad.clone(), offsets.clone()).unwrap();
            if read(&mut dec, &bad, body).is_ok() {
                continue;
            }
            assert!(
                read(&mut dec, &bad, body).is_err(),
                "a retry took a half-built object"
            );
        }
    }

    /// `Env::encoded_len` matches `Env::encode` byte-for-byte even when
    /// `package_roots` is non-empty and ordinals sit right on a varint width
    /// boundary (127 -> 128).
    #[test]
    fn env_encoded_len_is_exact_across_varint_boundary() {
        let mut env = crate::env::Env::default();
        env.package_roots.insert(literal!("pkg"));
        env.poly_binds.insert(crate::BindId::new());
        env.static_fns.insert(crate::BindId::new());
        let mut enc = ImageEncoder::new();
        // burn ordinals 0..127 so the next new ordinal crosses 127 -> 128
        EncodeImage::with(&mut enc, || {
            let mut sink = ImageBuf::with_capacity(0);
            for i in 0..127u32 {
                let p = crate::expr::ModPath::from([format!("pad{i}").as_str()]);
                p.encode(&mut sink).unwrap();
            }
        });
        let measured = EncodeImage::with(&mut enc, || env.encoded_len());
        let mut buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            env.encode(&mut buf).unwrap();
            buf
        });
        assert_eq!(buf.len(), measured);
        let offsets = enc.finish(&mut buf);
        let image = buf.freeze();
        let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
        let back = DecodeImage::with(&mut dec, || {
            crate::env::Env::decode(&mut &image[..measured])
        })
        .unwrap();
        assert!(back.package_roots.contains("pkg"));
        assert_eq!(back.poly_binds.len(), 1);
        assert_eq!(back.static_fns.len(), 1);
    }

    /// `decode_at` bounds each definition's slice to its own byte extent, so
    /// a corrupt count inside an earlier definition cannot claim bytes from
    /// later definitions.
    #[test]
    fn decode_at_bounds_definition_extent() {
        let mut image = BytesMut::new();
        // def 0: 2 bytes `[DEF, 0x7f]`, def 1: 200 zero bytes
        let at0 = image.len() as u64;
        image.put_u8(DEF);
        encode_varint(50, &mut image); // claims 50 items inside a 2-byte def
        let len0 = image.len() as u64 - at0;
        let at1 = image.len() as u64;
        image.put_bytes(0, 200);
        let len1 = image.len() as u64 - at1;
        let image = image.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), image, vec![(at0, len0), (at1, len1)])
                .unwrap();
        let res = DecodeImage::with(&mut dec, || {
            decode_at(0, |sub| {
                let _tag = u8::decode(sub)?;
                count_decode(sub)
            })
        });
        assert!(matches!(res, Err(PackError::TooBig)), "{res:?}");
    }

    #[test]
    fn errchain_survives_env_decode() {
        use crate::{
            SourcePosition,
            env::Env,
            expr::{ModPath, Origin, TypeDefBody, WrittenAt},
            typ::bounds,
        };
        let mut env = Env::default();
        let core = ModPath::from(["core"]);
        env.lexical.modules.insert_cow(core.clone());
        let param = literal!("a");
        let body = Type::Struct(TypSlice::from_iter([
            (
                literal!("cause"),
                Type::Set(TypSlice::from_iter([
                    Type::err_chain(Type::Param(param.clone())),
                    Type::Primitive(netidx_value::Typ::Null.into()),
                ])),
                WrittenAt::default(),
            ),
            (literal!("error"), Type::Param(param.clone()), WrittenAt::default()),
        ]));
        env.deftype(
            &core,
            "ErrChain",
            Arc::from_iter([(param, None)]),
            &TypeDefBody::Alias(body),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
        )
        .unwrap();
        let chain_a = Type::err_chain(Type::Variant(
            literal!("A"),
            TypSlice::from_iter([]),
            WrittenAt::default(),
        ));
        let _ = chain_a.lookup_ref(&env).unwrap();
        let mut enc = ImageEncoder::new();
        let mut buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            env.encode(&mut buf).unwrap();
            chain_a.encode(&mut buf).unwrap();
            buf
        });
        let body_len = buf.len();
        let offsets = enc.finish(&mut buf);
        let image = buf.freeze();
        let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
        let (back_env, back_a) = DecodeImage::with(&mut dec, || {
            let mut slice = &image[..body_len];
            let env = Env::decode(&mut slice).unwrap();
            let a = Type::decode(&mut slice).unwrap();
            (env, a)
        });
        let b_var = TVar::empty_named(literal!("_b"));
        let chain_b = Type::err_chain(Type::TVar(b_var.clone()));
        let _check = bounds::Check::begin();
        let res = (|| -> anyhow::Result<()> {
            bounds::with(|s| {
                s.constrain(&back_env, &chain_b, &back_a)?;
                s.constrain(
                    &back_env,
                    &Type::Variant(
                        literal!("B"),
                        TypSlice::from_iter([]),
                        WrittenAt::default(),
                    ),
                    &Type::TVar(b_var),
                )
            })
            .unwrap()?;
            bounds::end(&back_env)
        })();
        let err = res.unwrap_err().to_string();
        assert!(err.contains("`A does not contain `B"), "got: {err}");
    }

    #[test]
    fn decode_count_and_capped_capacity_bound_preallocation() {
        assert_eq!(capped_capacity(10, 100, 2).unwrap(), 10);
        assert_eq!(capped_capacity(5000, 10_000, 2).unwrap(), PREALLOC_CAP);
        assert!(matches!(
            capped_capacity(5001, 10_000, 2),
            Err(PackError::InvalidFormat)
        ));
        assert!(matches!(
            capped_capacity(usize::MAX, 1024, 1),
            Err(PackError::InvalidFormat)
        ));

        let mut buf = BytesMut::new();
        encode_varint(5, &mut buf);
        buf.put_bytes(0, 10);
        let mut slice = &buf[..];
        assert_eq!(decode_count(&mut slice, 2).unwrap(), 5);

        let mut bomb = BytesMut::new();
        encode_varint(u64::MAX, &mut bomb);
        bomb.put_bytes(0, 16);
        let mut slice = &bomb[..];
        assert!(matches!(decode_count(&mut slice, 1), Err(PackError::InvalidFormat)));

        let mut tight = BytesMut::new();
        encode_varint(6, &mut tight);
        tight.put_bytes(0, 10);
        let mut slice = &tight[..];
        assert!(matches!(decode_count(&mut slice, 2), Err(PackError::InvalidFormat)));
    }

    #[test]
    fn inline_def_chains_and_nested_defs_are_rejected() {
        // Top-level inline DEF chain (outside any `decode_at`) must be
        // rejected immediately without recursing.
        let mut inline_chain = BytesMut::with_capacity(40_000);
        for _ in 0..20_000 {
            inline_chain.put_u8(DEF);
            inline_chain.put_u8(1);
        }
        let inline_chain = inline_chain.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), inline_chain.clone(), Vec::new())
                .unwrap();
        DecodeImage::with(&mut dec, || {
            let mut b = &inline_chain[..];
            assert!(matches!(origin_decode(&mut b), Err(PackError::InvalidFormat)));
            let mut b = &inline_chain[..];
            assert!(matches!(Expr::decode(&mut b), Err(PackError::InvalidFormat)));
            let mut b = &inline_chain[..];
            assert!(matches!(path_decode(&mut b), Err(PackError::InvalidFormat)));
        });

        // Nested inline DEF inside a valid `decode_at` frame must be rejected
        // rather than recursing or overwriting the enclosing `defining` slot.
        let mut nested = BytesMut::new();
        // ord 0: DEF, has_parent=1, inline DEF, has_parent=0, Source::Unspecified(3),
        // empty text (varint 0), load 0
        nested.put_u8(DEF);
        nested.put_u8(1);
        nested.put_u8(DEF);
        nested.put_u8(0);
        nested.put_u8(3);
        encode_varint(0, &mut nested);
        0u32.encode(&mut nested).unwrap();
        let def_len = nested.len() as u64;
        let body_at = nested.len();
        nested.put_u8(REF);
        encode_varint(0, &mut nested);
        let nested = nested.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), nested.clone(), vec![(0, def_len)])
                .unwrap();
        DecodeImage::with(&mut dec, || {
            let mut b = &nested[body_at..];
            assert!(matches!(origin_decode(&mut b), Err(PackError::InvalidFormat)));
        });
        assert!(dec.objects[0].is_none(), "failed nested DEF must not populate slot 0");
    }

    #[test]
    fn deep_origin_ref_chain_is_rejected() {
        let depth = MAX_ORIGIN_DEPTH + 10;
        let mut img = BytesMut::new();
        let mut offsets = Vec::with_capacity(depth + 1);
        for i in 0..depth {
            let at = img.len() as u64;
            img.put_u8(DEF);
            img.put_u8(1);
            img.put_u8(REF);
            encode_varint((i + 1) as u64, &mut img);
            img.put_u8(3); // Source::Unspecified
            encode_varint(0, &mut img);
            0u32.encode(&mut img).unwrap();
            offsets.push((at, img.len() as u64 - at));
        }
        let at = img.len() as u64;
        img.put_u8(DEF);
        img.put_u8(0);
        img.put_u8(3);
        encode_varint(0, &mut img);
        0u32.encode(&mut img).unwrap();
        offsets.push((at, img.len() as u64 - at));

        let body_at = img.len();
        img.put_u8(REF);
        encode_varint(0, &mut img);
        let img = img.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), img.clone(), offsets).unwrap();
        DecodeImage::with(&mut dec, || {
            let mut b = &img[body_at..];
            assert!(matches!(origin_decode(&mut b), Err(PackError::InvalidFormat)));
        });
    }

    #[test]
    fn corrupt_id_counts_do_not_poison_global_counters() {
        use crate::ids::{IdSpan, IdSpans, MINT_BASE};
        use std::sync::atomic::Ordering::Relaxed;

        let good = IdSpans {
            reserved: IdSpan { floor: 0, extent: 4 },
            minted: IdSpan { floor: MINT_BASE, extent: MINT_BASE + 4 },
        };
        let bad_cases = [
            IdSpans {
                minted: IdSpan { floor: (1 << 63) - 1, extent: 1 << 63 },
                ..IdSpans::default()
            },
            IdSpans {
                reserved: IdSpan { floor: MINT_BASE - 2, extent: MINT_BASE - 1 },
                ..IdSpans::default()
            },
            IdSpans {
                reserved: IdSpan { floor: 0, extent: 1 << 30 },
                ..IdSpans::default()
            },
        ];

        for bad in bad_cases {
            let counts = IdCounts { bind: good, lambda: good, instance: good, expr: bad };
            assert!(matches!(
                ImageDecoder::new(counts, Bytes::from_static(&[0; 16]), Vec::new()),
                Err(PackError::InvalidFormat)
            ));
        }

        // Global counters across all 4 domains remain well below the ceiling
        // and subsequent valid decoders / mints keep working.
        for (reserved, minted) in [
            BindId::counters(),
            LambdaId::counters(),
            LambdaInstanceId::counters(),
            ExprId::counters(),
        ] {
            assert!(reserved.load(Relaxed) < (1 << 30));
            assert!(minted.load(Relaxed) < MINT_BASE + (1 << 30));
        }
        let ok = IdCounts { bind: good, ..IdCounts::default() };
        assert!(ImageDecoder::new(ok, Bytes::from_static(&[0; 16]), Vec::new()).is_ok());
    }

    #[test]
    fn decode_at_rejects_cycles_trailing_bytes_and_depth_overflow() {
        // Cyclic object table entry (ord 0 references ord 0 via REF).
        let mut cyc = BytesMut::new();
        cyc.put_u8(DEF);
        cyc.put_u8(1); // has_parent
        cyc.put_u8(REF);
        encode_varint(0, &mut cyc);
        cyc.put_u8(3); // Source::Unspecified
        encode_varint(0, &mut cyc);
        0u32.encode(&mut cyc).unwrap();
        let def_len = cyc.len() as u64;
        let body_at = cyc.len();
        cyc.put_u8(REF);
        encode_varint(0, &mut cyc);
        let cyc = cyc.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), cyc.clone(), vec![(0, def_len)])
                .unwrap();
        DecodeImage::with(&mut dec, || {
            let mut b = &cyc[body_at..];
            assert!(matches!(origin_decode(&mut b), Err(PackError::InvalidFormat)));
        });

        // Object slice with trailing garbage bytes must be rejected.
        let mut trailing = BytesMut::new();
        trailing.put_u8(DEF);
        trailing.put_u8(0);
        trailing.put_u8(3);
        encode_varint(0, &mut trailing);
        0u32.encode(&mut trailing).unwrap();
        trailing.put_u8(0xAA); // trailing byte
        let def_len = trailing.len() as u64;
        let body_at = trailing.len();
        trailing.put_u8(REF);
        encode_varint(0, &mut trailing);
        let trailing = trailing.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), trailing.clone(), vec![(0, def_len)])
                .unwrap();
        DecodeImage::with(&mut dec, || {
            let mut b = &trailing[body_at..];
            assert!(matches!(origin_decode(&mut b), Err(PackError::InvalidFormat)));
        });

        // Depth limit rejects deeply nested `with_decode_depth` calls.
        let mut dec =
            ImageDecoder::new(IdCounts::default(), Bytes::new(), Vec::new()).unwrap();
        fn recurse(left: u32) -> Result<(), PackError> {
            crate::stack::ensure_sufficient(|| {
                with_decode_depth(|| if left == 0 { Ok(()) } else { recurse(left - 1) })
            })
        }
        DecodeImage::with(&mut dec, || {
            assert!(matches!(
                recurse(MAX_DECODE_DEPTH + 1),
                Err(PackError::InvalidFormat)
            ));
        });
    }

    #[test]
    fn out_of_range_object_ordinal_is_rejected() {
        let mut buf = BytesMut::new();
        buf.put_u8(REF);
        encode_varint(999, &mut buf);
        let img = buf.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), img.clone(), Vec::new()).unwrap();
        DecodeImage::with(&mut dec, || {
            let mut b = &img[..];
            assert!(matches!(origin_decode(&mut b), Err(PackError::InvalidFormat)));
            let mut b = &img[..];
            assert!(matches!(Expr::decode(&mut b), Err(PackError::InvalidFormat)));
        });
    }

    #[test]
    fn sealed_scheme_round_trip_preserves_sharing_and_constraints() {
        use crate::typ::SchemeGraph;

        let a = TVar::empty_generic(literal!("a"));
        let b = TVar::empty_generic(literal!("b"));
        b.add_cell_constraint(Type::Array(TypArc::new(Type::TVar(a.clone()))));
        a.generalize();
        b.generalize();
        let a2 = a.renamed(literal!("a2"));
        let orig = SchemeGraph::seal_declared(&Type::Tuple(TypSlice::from_iter([
            Type::TVar(a),
            Type::TVar(a2),
            Type::TVar(b),
        ])));
        let Type::Tuple(orig_parts) = &orig else { unreachable!() };
        let (Type::Scheme(oa), Type::Scheme(oa2), Type::Scheme(ob)) =
            (&orig_parts[0], &orig_parts[1], &orig_parts[2])
        else {
            unreachable!()
        };
        assert!(oa.same_scheme(oa2));
        assert_eq!(oa2.name().as_str(), "a2");
        assert!(!oa.same_scheme(ob));

        let mut enc = ImageEncoder::new();
        let buf = EncodeImage::with(&mut enc, || {
            let mut buf = ImageBuf::with_capacity(0);
            orig.encode(&mut buf).unwrap();
            buf
        });
        let packed = Packed::new(&mut enc, buf);
        let mut dec = packed.decoder(&enc);
        let back = DecodeImage::with(&mut dec, || {
            let mut b = packed.body();
            Type::decode(&mut b).unwrap()
        });
        let Type::Tuple(parts) = &back else { unreachable!() };
        let (Type::Scheme(ba), Type::Scheme(ba2), Type::Scheme(bb)) =
            (&parts[0], &parts[1], &parts[2])
        else {
            unreachable!()
        };
        assert!(ba.same_scheme(ba2), "shared scheme slot must stay shared after decode");
        assert_eq!(ba2.name().as_str(), "a2");
        assert!(!ba.same_scheme(oa), "decoded scheme graph must get a fresh graph id");
        let cons = bb.declared();
        assert_eq!(cons.len(), 1);
        let Type::Array(elem) = &cons[0] else { unreachable!() };
        let Type::Scheme(ca) = &**elem else { unreachable!() };
        assert!(ca.same_scheme(ba));
    }

    #[test]
    fn malformed_scheme_local_and_method_at_rejected_on_decode() {
        use netidx_core::pack::encode_varint;

        // 1. Raw Type::Local outside SchemeGraph::image_decode must fail.
        let mut raw = ImageBuf::with_capacity(0);
        32u8.encode(&mut raw).unwrap(); // tag::LOCAL
        encode_varint(0, &mut raw);
        let packed = Packed::new(&mut ImageEncoder::new(), raw);
        let mut dec = packed.decoder(&ImageEncoder::new());
        let res = DecodeImage::with(&mut dec, || Type::decode(&mut packed.body()));
        assert!(res.is_err(), "raw Type::Local outside SchemeGraph must fail decode");

        // 2. SchemeGraph containing out-of-range Type::Local(99) in slot bounds must fail.
        let mut raw = ImageBuf::with_capacity(0);
        encode_varint(1, &mut raw); // n_slots = 1
        literal!("a").encode(&mut raw).unwrap();
        encode_varint(1, &mut raw); // bounds len = 1
        32u8.encode(&mut raw).unwrap(); // tag::LOCAL
        encode_varint(99, &mut raw); // OOB local index
        encode_varint(0, &mut raw); // declared_len = 0
        encode_varint(0, &mut raw); // lower len
        encode_varint(0, &mut raw); // feeders len
        encode_varint(0, &mut raw); // sinks len
        encode_varint(0, &mut raw); // from len
        encode_varint(0, &mut raw); // uses len
        encode_varint(0, &mut raw); // left idx len
        0u8.encode(&mut raw).unwrap(); // flags (no frozen_value)
        encode_varint(0, &mut raw); // n_left = 0
        let mut enc = ImageEncoder::new();
        let packed = Packed::new(&mut enc, raw);
        let mut dec = packed.decoder(&enc);
        let res = DecodeImage::with(&mut dec, || {
            crate::typ::SchemeGraph::image_decode(&mut packed.body())
        });
        assert!(res.is_err(), "OOB Type::Local in SchemeGraph slot bounds must fail");

        // 3. SchemeGraph with RIGID_LOCAL_BIT set on wire must fail.
        let mut raw = ImageBuf::with_capacity(0);
        encode_varint(1, &mut raw); // n_slots = 1
        literal!("a").encode(&mut raw).unwrap();
        encode_varint(1, &mut raw); // bounds len = 1
        32u8.encode(&mut raw).unwrap(); // tag::LOCAL
        encode_varint((1u32 << 31) as u64, &mut raw); // RIGID_LOCAL_BIT
        encode_varint(0, &mut raw); // declared_len
        encode_varint(0, &mut raw); // lower
        encode_varint(0, &mut raw); // feeders
        encode_varint(0, &mut raw); // sinks
        encode_varint(0, &mut raw); // from
        encode_varint(0, &mut raw); // uses
        encode_varint(0, &mut raw); // left
        0u8.encode(&mut raw).unwrap(); // flags
        encode_varint(0, &mut raw); // n_left
        let mut enc = ImageEncoder::new();
        let packed = Packed::new(&mut enc, raw);
        let mut dec = packed.decoder(&enc);
        let res = DecodeImage::with(&mut dec, || {
            crate::typ::SchemeGraph::image_decode(&mut packed.body())
        });
        assert!(res.is_err(), "RIGID_LOCAL_BIT on wire must fail SchemeGraph decode");

        // 4. SchemeGraph with Type::Local in frozen_value must fail.
        let mut raw = ImageBuf::with_capacity(0);
        encode_varint(1, &mut raw); // n_slots = 1
        literal!("a").encode(&mut raw).unwrap();
        encode_varint(0, &mut raw); // bounds
        encode_varint(0, &mut raw); // declared_len
        encode_varint(0, &mut raw); // lower
        encode_varint(0, &mut raw); // feeders
        encode_varint(0, &mut raw); // sinks
        encode_varint(0, &mut raw); // from
        encode_varint(0, &mut raw); // uses
        encode_varint(0, &mut raw); // left
        (1u8 << 7).encode(&mut raw).unwrap(); // has frozen_value
        32u8.encode(&mut raw).unwrap(); // tag::LOCAL
        encode_varint(0, &mut raw); // local 0
        encode_varint(0, &mut raw); // n_left
        let mut enc = ImageEncoder::new();
        let packed = Packed::new(&mut enc, raw);
        let mut dec = packed.decoder(&enc);
        let res = DecodeImage::with(&mut dec, || {
            crate::typ::SchemeGraph::image_decode(&mut packed.body())
        });
        assert!(res.is_err(), "Type::Local in frozen_value must fail SchemeGraph decode");

        // 5. SchemeUse::Method with `at >= args.len()` must fail.
        let mut raw = ImageBuf::with_capacity(0);
        encode_varint(1, &mut raw); // n_slots = 1
        literal!("a").encode(&mut raw).unwrap();
        encode_varint(0, &mut raw); // bounds
        encode_varint(0, &mut raw); // declared_len
        encode_varint(0, &mut raw); // lower
        encode_varint(0, &mut raw); // feeders
        encode_varint(0, &mut raw); // sinks
        encode_varint(0, &mut raw); // from
        encode_varint(1, &mut raw); // 1 use
        7u8.encode(&mut raw).unwrap(); // SchemeUse::Method tag
        literal!("m").encode(&mut raw).unwrap();
        encode_varint(0, &mut raw); // typings len = 0
        encode_varint(0, &mut raw); // receiver = 0
        encode_varint(3, &mut raw); // at = 3 (OOB for 0 args)
        encode_varint(0, &mut raw); // args len = 0
        Type::Bottom.encode(&mut raw).unwrap(); // out
        Type::Bottom.encode(&mut raw).unwrap(); // throws
        false.encode(&mut raw).unwrap(); // met
        encode_varint(0, &mut raw); // left
        0u8.encode(&mut raw).unwrap(); // flags
        encode_varint(0, &mut raw); // n_left
        let mut enc = ImageEncoder::new();
        let packed = Packed::new(&mut enc, raw);
        let mut dec = packed.decoder(&enc);
        let res = DecodeImage::with(&mut dec, || {
            crate::typ::SchemeGraph::image_decode(&mut packed.body())
        });
        assert!(res.is_err(), "SchemeUse::Method with at >= args.len() must fail");
    }

    #[test]
    fn settled_with_shared_id_distinct_contents_does_not_alias_in_image() {
        use crate::typ::{Settled, SettledId, TypeFlags};
        let id = SettledId::new();
        let s_i64 = Type::Settled(Settled::with_parts(
            id,
            literal!("a"),
            Type::Primitive(netidx_value::Typ::I64.into()),
            Box::new([]),
            true,
            true,
        ));
        let s_str = Type::Settled(Settled::with_parts(
            id,
            literal!("a"),
            Type::Primitive(netidx_value::Typ::String.into()),
            Box::new([]),
            true,
            true,
        ));
        let pair = Type::Tuple(crate::TypSlice::from_iter([s_i64, s_str]));
        let mut enc = ImageEncoder::new();
        let raw = EncodeImage::with(&mut enc, || {
            let mut raw = ImageBuf::with_capacity(0);
            pair.encode(&mut raw).unwrap();
            raw
        });
        let packed = Packed::new(&mut enc, raw);
        let mut dec = packed.decoder(&enc);
        let got =
            DecodeImage::with(&mut dec, || Type::decode(&mut packed.body())).unwrap();
        let Type::Tuple(ref parts) = got else { panic!("expected tuple, got {got:?}") };
        let Type::Settled(ref a) = parts[0] else { panic!("expected settled") };
        let Type::Settled(ref b) = parts[1] else { panic!("expected settled") };
        assert_eq!(a.typ, Type::Primitive(netidx_value::Typ::I64.into()));
        assert_eq!(b.typ, Type::Primitive(netidx_value::Typ::String.into()));
        assert!(!got.type_flags().contains(TypeFlags::LOCAL));
    }
}
