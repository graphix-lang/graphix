//! A decoded snapshot that shares its typedef nodes with an earlier one says that
//! every typedef is seeded, whatever they hold.
//!
//! append this file, without these lines, to graphix-types/src/image/env_test.rs and run
//!   cargo test -p graphix-types --lib probe_second_snapshot -- --nocapture
//!
//! expected: both snapshots say `all seeded=false`
//! observed (aa50b1ce1): the first says false, the second says true

#[test]
fn probe_second_snapshot_keeps_unseeded() {
    let mut env = Env::default();
    let pos = SourcePosition::default();
    env.deftype(
        &ModPath::root(),
        "U",
        Arc::from_iter([]),
        &crate::expr::TypeDefBody::Alias(crate::expr::parser::parse_type("i64").unwrap()),
        true,
        None,
        pos,
        pos,
        Arc::new(Origin::default()),
    )
    .unwrap();
    let (a, b) = (env.lexical.clone(), env.lexical.clone());
    let mut enc = ImageEncoder::new();
    let measured = EncodeImage::with(&mut enc, || lexical_len(&a) + lexical_len(&b));
    let mut buf = EncodeImage::with(&mut enc, || {
        let mut buf = ImageBuf::with_capacity(measured + 1024);
        lexical_encode(&a, &mut buf).unwrap();
        lexical_encode(&b, &mut buf).unwrap();
        buf
    });
    let n = buf.len();
    let offsets = enc.finish(&mut buf);
    let image = buf.freeze();
    let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
    let (x, y) = DecodeImage::with(&mut dec, || {
        let mut s = &image[..n];
        (lexical_decode(&mut s).unwrap(), lexical_decode(&mut s).unwrap())
    });
    for (name, l) in [("first", &x), ("second", &y)] {
        let td = l.typedefs.get(&ModPath::root()).unwrap().get("U").unwrap();
        println!(
            "{name}: typedef seeded={} snapshot says all seeded={}",
            td.seeded.load(Ordering::Relaxed),
            l.typedefs_seeded.load(Ordering::Relaxed)
        );
    }
}
