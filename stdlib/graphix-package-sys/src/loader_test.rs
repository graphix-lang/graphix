use super::*;

/// A module netidx does not serve still records that netidx was
/// asked: a later file resolver's answer is no file's alone to vouch
/// for, since netidx may serve the module later.
#[tokio::test(flavor = "multi_thread")]
async fn a_miss_records_its_probe() {
    let env = netidx::InternalOnly::new().await.unwrap();
    let resolver = NetidxResolver::new(
        env.subscriber().clone(),
        Path::from("/mods"),
        Some(Duration::from_secs(1)),
    );
    let parent = Arc::new(Origin::new(None, Source::Unspecified, ArcStr::from("")));
    let probes = Probes::default();
    let mut errors = vec![];
    let name = Path::from("foo");
    let r = resolver
        .resolve(&ModPath::root(), &parent, &name, &mut errors, Some(&probes))
        .await;
    assert!(matches!(r, Resolution::TryNextMethod));
    assert!(matches!(&probes.take()[..], [Probe::Netidx(_)]));
}

#[tokio::test(flavor = "multi_thread")]
async fn root_file_load_netidx_fetches_sibling_gxi_over_netidx() {
    use graphix_compiler::expr::{Resolvers, RootFile};

    let env = netidx::InternalOnly::new().await.unwrap();
    let _p_main = env
        .publisher()
        .publish(
            Path::from("/apps/main.gx"),
            Value::String(ArcStr::from("#!/usr/bin/env graphix\nlet x = 1;\nx\n")),
        )
        .unwrap();
    let _p_gxi = env
        .publisher()
        .publish(
            Path::from("/apps/main.gxi"),
            Value::String(ArcStr::from("val x: i64\n")),
        )
        .unwrap();
    let _p_nosig = env
        .publisher()
        .publish(
            Path::from("/apps/nosig.gx"),
            Value::String(ArcStr::from("let y = 2;\ny\n")),
        )
        .unwrap();
    let _p_bad = env
        .publisher()
        .publish(
            Path::from("/apps/bad.gx"),
            Value::String(ArcStr::from("let z = 3;\nz\n")),
        )
        .unwrap();
    let _p_bad_gxi =
        env.publisher().publish(Path::from("/apps/bad.gxi"), Value::I64(99)).unwrap();
    env.publisher().flushed().await;

    let resolver = NetidxResolver::new(
        env.subscriber().clone(),
        Path::from("/apps"),
        Some(Duration::from_secs(2)),
    );
    let resolvers: Resolvers = std::sync::Arc::from([resolver]);

    let probes = Probes::default();
    let loaded =
        RootFile::load_netidx(&Path::from("/apps/main.gx"), &resolvers, Some(&probes), 0)
            .await
            .unwrap();
    assert!(loaded.sig.is_some(), "netidx root must load sibling .gxi");
    assert_eq!(probes.take().len(), 2);

    let nosig = RootFile::load_netidx(&Path::from("/apps/nosig.gx"), &resolvers, None, 0)
        .await
        .unwrap();
    assert!(nosig.sig.is_none());

    let err = RootFile::load_netidx(&Path::from("/apps/bad.gx"), &resolvers, None, 0)
        .await
        .err()
        .expect("non-string sibling .gxi must fail");
    assert!(format!("{err:#}").contains("expected a string"), "{err:#}");
}
