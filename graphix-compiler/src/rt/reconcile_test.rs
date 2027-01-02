use super::*;

#[tokio::test(flavor = "current_thread")]
async fn reconciliation_preserves_old_entries_until_success() -> Result<()> {
    let mut old = vec![(Value::I64(1), "first"), (Value::I64(2), "second")];
    let items = || [2, 3, 1].map(Value::I64).into_iter().collect();
    assert!(
        reconcile(&mut old, items(), |_| async { anyhow::bail!("bad item") })
            .await
            .is_err()
    );
    assert_eq!(old, [(Value::I64(1), "first"), (Value::I64(2), "second")]);
    reconcile(&mut old, items(), |v| async move {
        assert_eq!(v, Value::I64(3), "retained entries must not compile again");
        Ok("fresh")
    })
    .await?;
    assert_eq!(
        old,
        [(Value::I64(2), "second"), (Value::I64(3), "fresh"), (Value::I64(1), "first")]
    );
    Ok(())
}

#[test]
fn reconcile_sync_preserves_old_entries_until_success() -> Result<()> {
    let mut old = vec![(Value::I64(1), "first"), (Value::I64(2), "second")];
    let items = || [2, 3, 4, 1].map(Value::I64).into_iter().collect();
    // Fail on the second fresh item (4) after compiling the first (3): old must stay intact.
    assert!(
        reconcile_sync(&mut old, items(), |v| {
            if v == Value::I64(4) {
                anyhow::bail!("bad item")
            }
            Ok("fresh")
        })
        .is_err()
    );
    assert_eq!(old, [(Value::I64(1), "first"), (Value::I64(2), "second")]);

    let mut compiled = Vec::new();
    reconcile_sync(&mut old, items(), |v| {
        compiled.push(v.clone());
        Ok("fresh")
    })?;
    assert_eq!(compiled, [Value::I64(3), Value::I64(4)]);
    assert_eq!(
        old,
        [
            (Value::I64(2), "second"),
            (Value::I64(3), "fresh"),
            (Value::I64(4), "fresh"),
            (Value::I64(1), "first"),
        ]
    );
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn reconciliation_compiles_fresh_entries_concurrently() -> Result<()> {
    use std::time::Duration;
    use tokio::sync::Barrier;
    use triomphe::Arc;

    let barrier = Arc::new(Barrier::new(3));
    let mut old = Vec::new();
    let items = [1, 2, 3].map(Value::I64).into_iter().collect();
    tokio::time::timeout(
        Duration::from_secs(5),
        reconcile(&mut old, items, |v| {
            let barrier = barrier.clone();
            async move {
                barrier.wait().await;
                Ok(v)
            }
        }),
    )
    .await??;
    assert_eq!(old.len(), 3);
    Ok(())
}

#[test]
fn reordered_children_match_in_linear_comparisons() {
    use std::{
        cell::Cell,
        hash::{Hash, Hasher},
    };
    struct Key<'a>(usize, &'a Cell<usize>);
    impl PartialEq for Key<'_> {
        fn eq(&self, other: &Self) -> bool {
            self.1.set(self.1.get() + 1);
            self.0 == other.0
        }
    }
    impl Eq for Key<'_> {}
    impl Hash for Key<'_> {
        fn hash<H: Hasher>(&self, state: &mut H) {
            self.0.hash(state)
        }
    }
    let comparisons = Cell::new(0);
    let n = 1000;
    let new: poolshark::local::LPooled<Vec<_>> =
        (0..n).rev().map(|i| Key(i, &comparisons)).collect();
    let kept = keep_equal((0..n).map(|i| (Key(i, &comparisons), i)), &new);
    assert!(kept.iter().copied().eq((0..n).rev().map(Some)));
    assert!(comparisons.get() < 8 * n, "{} comparisons", comparisons.get());
    let kept = keep_equal([(1, 'a'), (1, 'b'), (2, 'c')], &[1, 2, 1, 1]);
    assert_eq!(&**kept, &[Some('a'), Some('c'), Some('b'), None]);
    let kept = keep_equal([(1, 'a'), (1, 'b'), (2, 'c')], &[2, 1, 1]);
    assert_eq!(&**kept, &[Some('c'), Some('b'), Some('a')]);
}

#[test]
fn reconcile_plan_apply_reorders_duplicates_and_shrinks() {
    let mut old = vec![(Value::I64(1), "a"), (Value::I64(1), "b"), (Value::I64(2), "c")];
    let items: LPooled<Vec<Value>> =
        [2, 3, 1, 1, 1].map(Value::I64).into_iter().collect();
    let plan = ReconcilePlan::new(&old, items);
    assert_eq!(plan.kept(), &[Some(2), None, Some(0), Some(1), None]);
    assert_eq!(plan.fresh_count(), 2);
    assert!(!plan.is_fresh_empty());
    let fresh_ref: Vec<_> = plan.fresh().cloned().collect();
    assert_eq!(fresh_ref, [Value::I64(3), Value::I64(1)]);
    let pooled = plan.fresh_pooled().expect("fresh items present");
    assert_eq!(&**pooled, &[Value::I64(3), Value::I64(1)]);

    plan.apply(&mut old, ["fresh-3", "fresh-1"]);
    assert_eq!(
        old,
        [
            (Value::I64(2), "c"),
            (Value::I64(3), "fresh-3"),
            (Value::I64(1), "a"),
            (Value::I64(1), "b"),
            (Value::I64(1), "fresh-1"),
        ]
    );

    let shrink: LPooled<Vec<Value>> = [1, 2].map(Value::I64).into_iter().collect();
    let plan = ReconcilePlan::new(&old, shrink);
    assert!(plan.is_fresh_empty());
    assert_eq!(plan.fresh_count(), 0);
    assert!(plan.fresh_pooled().is_none());
    plan.apply(&mut old, []);
    assert_eq!(old, [(Value::I64(1), "a"), (Value::I64(2), "c")]);

    let plan = ReconcilePlan::new(&old, LPooled::take());
    assert!(plan.is_fresh_empty());
    plan.apply(&mut old, []);
    assert!(old.is_empty());
}

#[tokio::test(flavor = "current_thread")]
async fn reconcile_empty_fresh_fast_path_skips_compile() -> Result<()> {
    let mut old = vec![(Value::I64(1), "first"), (Value::I64(2), "second")];
    let reordered = || [2, 1].map(Value::I64).into_iter().collect();

    reconcile_sync(&mut old, reordered(), |_| -> Result<&'static str> {
        panic!("reconcile_sync must not compile when every item is kept")
    })?;
    assert_eq!(old, [(Value::I64(2), "second"), (Value::I64(1), "first")]);

    reconcile(&mut old, [1, 2].map(Value::I64).into_iter().collect(), |_| async {
        panic!("reconcile must not compile when every item is kept")
    })
    .await?;
    assert_eq!(old, [(Value::I64(1), "first"), (Value::I64(2), "second")]);
    Ok(())
}

#[test]
fn reconcile_plan_preserves_old_on_drop_and_mismatch() {
    let mut old = vec![(Value::I64(1), "first"), (Value::I64(2), "second")];
    let items: LPooled<Vec<Value>> = [2, 3, 4].map(Value::I64).into_iter().collect();
    let plan = ReconcilePlan::new(&old, items);
    assert_eq!(plan.fresh_count(), 2);
    drop(plan);
    assert_eq!(old, [(Value::I64(1), "first"), (Value::I64(2), "second")]);

    let items: LPooled<Vec<Value>> = [2, 3, 4].map(Value::I64).into_iter().collect();
    let plan = ReconcilePlan::new(&old, items);
    let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        plan.apply(&mut old, ["only-one"]);
    }));
    assert!(res.is_err(), "wrong fresh count must panic");
    assert_eq!(
        old,
        [(Value::I64(1), "first"), (Value::I64(2), "second")],
        "old must remain untouched when apply rejects a count mismatch"
    );
}
