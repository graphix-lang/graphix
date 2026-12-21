graphix_package_core::run!(
    map_union_non_total_ord_does_not_panic,
    r#"{
        type Bad = Abstract<i64>;
        impl Eq for Bad {
            let eq = |a, b| a.0 == b.0
        };
        impl Ord for Bad {
            let cmp = |a, b| select ((a.0 * 2654435761 + b.0 * 40503 + a.0 * b.0 * 977) / 13) % 3 {
                0 => `Less,
                1 => `Greater,
                -1 => `Greater,
                _ => `Equal
            }
        };
        let i = range(0, 200)$;
        let mut m = { Bad(100000) => 0 };
        let mut n = { Bad(100000) => 0 };
        m <- i ~ map::insert(m, Bad(i), i);
        n <- i ~ map::insert(n, Bad(i * 31 + 7), i);
        let done = select i { 199 => true, _ => never() };
        let u = map::union(done ~ m, done ~ n);
        map::len(u) > 0
    }"#,
    graphix_package_core::testing::prints("true")
);

graphix_package_core::run!(
    iter_queues_back_to_back_collections_and_clears_on_sleep,
    r#"{
        let mut m: Map<i64, i64> = { 1 => 10, 2 => 20 };
        m <- once(m) ~ { 3 => 30, 4 => 40, 5 => 50 };
        let mut active = true;
        let e = select active {
            k@ true => map::iter(any(m, once(k) ~ m)),
            false => never()
        };
        let mut sum = 0;
        let mut seen = 0;
        sum <- e ~ sum + e.1;
        seen <- e ~ seen + 1;
        active <- select e { (3, _) => false, _ => never() };
        let resumed = select active { false => true, _ => never() };
        active <- resumed ~ true;
        let mut tick = resumed ~ 1;
        tick <- select tick { n if n < 4 => n + 1, _ => never() };
        select tick { 4 => (seen, sum), _ => never() }
    }"#,
    graphix_package_core::testing::prints("[i64:3, i64:60]")
);
