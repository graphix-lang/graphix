use super::*;

#[test]
fn var_aliases_name_their_variables_only() {
    let ids: Vec<BindId> = (0..FILTER_WORDS * 64 + 8).map(|_| BindId::new()).collect();
    let outer = ids[0];
    // ids[2] and ids[FILTER_WORDS * 64 + 2] share a filter bit
    let inner = [ids[2], ids[6], ids[FILTER_WORDS * 64 + 5]];
    let aliases = VarAliases::new(inner.iter().map(|id| (*id, outer)).collect(), 0);
    for id in inner {
        assert_eq!(aliases.var(id), outer)
    }
    for id in
        [ids[0], ids[1], ids[3], ids[FILTER_WORDS * 64 + 2], ids[FILTER_WORDS * 64 + 7]]
    {
        assert_eq!(aliases.var(id), id)
    }
    let none = VarAliases::default();
    for id in inner.iter().chain([&outer]) {
        assert_eq!(none.var(*id), *id)
    }
}

#[test]
fn sibling_merges_keep_every_join() {
    let (a, b, x, y) = (BindId::new(), BindId::new(), BindId::new(), BindId::new());
    let mut parent = Layered::<u32>::default();
    let mut first = unsafe { parent.fork() };
    let mut second = unsafe { parent.fork() };
    first.aliases = VarAliases::new([(a, x)].into_iter().collect(), 0);
    second.aliases = VarAliases::new([(b, y)].into_iter().collect(), 0);
    parent.merge(first);
    parent.merge(second);
    assert_eq!(parent.aliases.var(a), x);
    assert_eq!(parent.aliases.var(b), y);
}

#[test]
fn a_table_absorbed_out_of_order_keeps_the_later_reading() {
    let (a, b, x, y) = (BindId::new(), BindId::new(), BindId::new(), BindId::new());
    let mut parent = VarAliases::default();
    parent.absorb(&VarAliases::new([(a, x), (b, y)].into_iter().collect(), 5));
    parent.absorb(&VarAliases::new([(a, x)].into_iter().collect(), 3));
    assert_eq!((parent.var(a), parent.var(b), parent.read_at()), (x, y, 5));
    parent.absorb(&VarAliases::new(IntMap::default(), 7));
    assert_eq!((parent.var(a), parent.var(b), parent.read_at()), (x, y, 7));
    let mut empty = VarAliases::default();
    empty.absorb(&VarAliases::new(IntMap::default(), 2));
    assert_eq!(empty.read_at(), 2);
}

/// `n` bindings, each another's variable, joined one at a time.
fn grown(n: usize) -> (VarAliases, Vec<(BindId, BindId)>) {
    let pairs: Vec<_> = (0..n).map(|_| (BindId::new(), BindId::new())).collect();
    let mut table = VarAliases::default();
    for (i, (inner, outer)) in pairs.iter().enumerate() {
        table = table.updated([(*inner, Some(*outer))], i as u64 + 1)
    }
    (table, pairs)
}

/// How many pairs of `of` a comparison with `with` names.
fn visited(of: &VarAliases, with: &VarAliases) -> usize {
    let mut n = 0;
    of.maybe_lacked(with, |_, _| n += 1);
    n
}

/// The most pairs a comparison of two tables that share subtrees names
/// for one changed binding: at most those of the leaf and the inner
/// nodes on its path.
const PER_CHANGE: usize = 64;

#[test]
fn a_table_made_from_another_is_compared_by_what_changed() {
    for n in [64, 4096] {
        let (old, pairs) = grown(n);
        let (gone, outer) = pairs[n / 2];
        let (joined, to) = (BindId::new(), BindId::new());
        let later = old.updated([(gone, None), (joined, Some(to))], n as u64 + 1);
        assert_eq!(visited(&old, &later), 1);
        assert!(visited(&later, &old) <= 2 * PER_CHANGE);
        let mut left = vec![];
        old.each_left(&later, |inner, outer| left.push((inner, outer)));
        assert_eq!(left, [(gone, outer)]);
        let kept = later.with_kept(&old);
        assert_eq!((kept.var(gone), kept.var(joined), kept.len()), (outer, to, n + 1));
        let rebuilt = VarAliases::new(pairs.iter().copied().collect(), 0);
        left.clear();
        rebuilt.each_left(&later, |inner, outer| left.push((inner, outer)));
        assert_eq!(left, [(gone, outer)]);
    }
}

#[test]
fn sibling_tables_are_compared_by_what_changed() {
    let n = 4096;
    let (base, pairs) = grown(n);
    let (gone, outer) = pairs[n / 2];
    let [a, x, b, y, c, z] = [(); 6].map(|_| BindId::new());
    let first = base.updated([(a, Some(x)), (gone, None)], n as u64 + 1);
    let second = base.updated([(b, Some(y))], n as u64 + 2);
    let third = second.updated([(c, Some(z))], n as u64 + 3);
    for (of, with, changes) in [
        (&first, &second, 3),
        (&second, &first, 3),
        (&base, &third, 2),
        (&third, &first, 4),
    ] {
        assert!(visited(of, with) <= changes * PER_CHANGE);
    }
    let mut left = vec![];
    first.each_left(&third, |inner, outer| left.push((inner, outer)));
    assert_eq!(left, [(a, x)]);
    left.clear();
    third.each_left(&first, |inner, outer| left.push((inner, outer)));
    left.sort_unstable();
    let mut want = [(gone, outer), (b, y), (c, z)];
    want.sort_unstable();
    assert_eq!(left, want);
    for (top, under) in [(&first, &third), (&third, &first)] {
        let kept = top.with_kept(under);
        assert_eq!(
            (kept.var(a), kept.var(b), kept.var(c), kept.var(gone), kept.len()),
            (x, y, z, outer, n + 3)
        );
        assert!(visited(&kept, top) <= 4 * PER_CHANGE);
    }
}

#[test]
fn a_table_that_lacks_pairs_of_the_kept_one_is_built_on_it() {
    for n in [64, 4096] {
        let (kept, pairs) = grown(n);
        let few: IntMap<BindId, BindId> = pairs[..4].iter().copied().collect();
        let fewer = VarAliases::new(few.clone(), n as u64 + 1);
        assert!(fewer.with_kept(&kept).same(&kept));
        let (joined, to) = (BindId::new(), BindId::new());
        let more = VarAliases::new(
            few.into_iter().chain([(joined, to)]).collect(),
            n as u64 + 2,
        );
        let taken = more.with_kept(&kept);
        assert_eq!(visited(&kept, &taken), 0);
        let (inner, outer) = pairs[n - 1];
        assert_eq!(
            (taken.var(joined), taken.var(inner), taken.len(), taken.read_at()),
            (to, outer, n + 1, n as u64 + 2)
        );
    }
}

/// How many pairs of `of` a comparison with the whole of `with` names.
fn visited_against(of: &VarAliases, with: &VarAliases) -> usize {
    let mut n = 0;
    of.each_unshared(with, |_, _| n += 1);
    n
}

#[test]
fn a_table_of_a_lineage_the_kept_one_took_in_is_compared_by_its_steps() {
    let n = 4096;
    let (mut child, pairs) = grown(n);
    let mut parent = child.clone();
    let (mut most, mut whole) = (0, 0);
    for step in 0..16u64 {
        let retired: Vec<_> = pairs
            .iter()
            .skip(step as usize)
            .step_by(32)
            .map(|(id, _)| (*id, None))
            .collect();
        child = child.updated(retired, n as u64 + 2 * step);
        let (to, outer) = (BindId::new(), BindId::new());
        child = child.updated([(to, Some(outer))], n as u64 + 2 * step + 1);
        let (taken, visited) = child.with_kept_counting(&parent);
        assert_eq!((taken.var(to), taken.len()), (outer, n + step as usize + 1));
        if step > 0 {
            most = most.max(visited);
            whole = visited_against(&child, &parent)
        }
        parent = taken;
    }
    assert!(most <= 2 * PER_CHANGE, "{most}");
    assert!(whole > 4 * PER_CHANGE, "{whole}");
}

#[test]
fn absorbing_a_lineage_keeps_the_union_of_its_readings() {
    let ids: Vec<BindId> = (0..300).map(|_| BindId::new()).collect();
    let outers: Vec<BindId> = (0..8).map(|_| BindId::new()).collect();
    let mut seed = 0x9e37_79b9_7f4a_7c15u64;
    let mut below = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    let mut child = VarAliases::default();
    let mut parent = VarAliases::default();
    for step in 1..800u64 {
        let changes: Vec<_> = (0..=below(5))
            .map(|_| {
                let id = ids[below(ids.len())];
                (id, (below(3) != 0).then(|| outers[below(outers.len())]))
            })
            .collect();
        child = child.updated(changes, step);
        if below(7) == 0 {
            let gone: Vec<_> = (0..4).map(|_| ids[below(ids.len())]).collect();
            parent = parent.without(&gone)
        }
        let before = parent.clone();
        parent.absorb(&child);
        for id in ids.iter() {
            let want = child.listed(*id).or(before.listed(*id));
            assert_eq!(parent.listed(*id), want, "step {step}");
        }
        assert_eq!(parent.read_at(), step.max(before.read_at()));
    }
}

#[test]
fn a_table_changed_in_steps_names_what_its_model_does() {
    let ids: Vec<BindId> = (0..300).map(|_| BindId::new()).collect();
    let outers: Vec<BindId> = (0..8).map(|_| BindId::new()).collect();
    let mut seed = 0x2545_f491_4f6c_dd1du64;
    let mut below = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    let mut model: IntMap<BindId, BindId> = IntMap::default();
    let mut table = VarAliases::default();
    let mut rebuilt = 0;
    for step in 1..600u64 {
        let mut changes: IntMap<BindId, Option<BindId>> = IntMap::default();
        for _ in 0..=below(6) {
            let id = ids[below(ids.len())];
            let removal = below(3) == 0 || (step > 300 && below(2) == 0);
            changes.insert(id, (!removal).then(|| outers[below(outers.len())]));
        }
        let later = table.updated(changes.iter().map(|(id, to)| (*id, *to)), step);
        let mut want: Vec<(BindId, BindId)> = changes
            .iter()
            .filter_map(|(id, to)| match (model.get(id), to) {
                (Some(outer), None) => Some((*id, *outer)),
                _ => None,
            })
            .collect();
        for (id, to) in changes.iter() {
            match to {
                Some(outer) => model.insert(*id, *outer),
                None => model.remove(id),
            };
        }
        let mut left = vec![];
        table.each_left(&later, |inner, outer| left.push((inner, outer)));
        left.sort_unstable();
        want.sort_unstable();
        assert_eq!(left, want);
        for id in ids.iter().chain(outers.iter()) {
            assert_eq!(later.var(*id), model.get(id).copied().unwrap_or(*id));
        }
        assert_eq!(later.len(), model.len());
        let fresh = VarAliases::new(model.clone(), step);
        for (top, under) in [(&later, &table), (&table, &later), (&fresh, &table)] {
            let kept = top.with_kept(under);
            let mut len = 0;
            for id in ids.iter().chain(outers.iter()) {
                let want = top.listed(*id).or(under.listed(*id));
                len += want.is_some() as usize;
                assert_eq!(kept.var(*id), want.unwrap_or(*id));
            }
            assert_eq!(kept.len(), len);
        }
        if !left.is_empty() && later.aliases.as_ref().is_some_and(|a| a.stale == 0) {
            rebuilt += 1
        }
        table = later
    }
    assert!(rebuilt > 0, "no filter was built again");
}

#[test]
#[should_panic(expected = "right sibling published")]
fn audit_in_order_catches_earlier_branch_reading_later_siblings_publication() {
    let mut state = crate::rt::GXRt::new_state().expect("new_state");
    let ctx = state.view();
    let x = BindId::new();
    // SAFETY: `ctx` outlives both branches and is not mutated while they exist.
    let mut left = unsafe { Branch::new(&ctx) };
    let mut right = unsafe { Branch::new(&ctx) };
    left.rt.reads = Some(Mutex::new(IntSet::from_iter([x])));
    right.rt.reads = Some(Mutex::new(IntSet::default()));
    right.rt.store.insert(x, Some((TagValue::fired(Value::I64(1)), Stamp::at(0))));
    audit_in_order(&[&left, &right]);
}

#[test]
fn queued_writes_tracks_branch_writes_patches_and_merges() {
    let mut state = crate::rt::GXRt::new_state().expect("new_state");
    let x = BindId::new();
    let y = BindId::new();
    let mut ctx = state.view();
    // SAFETY: `ctx` is only read while `parent` exists and merged after.
    let mut parent = unsafe { Branch::new(&ctx) };
    let shared = Shared::of(&ctx);
    {
        let mut pctx = shared.ctx(&mut parent);
        pctx.rt.set_var(x, Value::I64(1));
        pctx.rt.patch_var(x, Path::default(), Value::I64(2), None);
        assert_eq!(pctx.rt.waiting_writes(&x), 2);
        // SAFETY: `pctx` is only read while `child` exists.
        let mut child = unsafe { Branch::new(&pctx) };
        let cshared = Shared::of(&pctx);
        {
            let mut cctx = cshared.ctx(&mut child);
            assert_eq!(cctx.rt.waiting_writes(&x), 2);
            cctx.rt.set_level(x, Value::I64(3));
            cctx.rt.patch_level(y, Path::default(), Value::I64(4));
            assert_eq!(cctx.rt.waiting_writes(&x), 3);
            assert_eq!(cctx.rt.waiting_writes(&y), 1);
        }
        pctx.rt.merge(child.rt, false);
        assert_eq!(pctx.rt.waiting_writes(&x), 3);
        assert_eq!(pctx.rt.waiting_writes(&y), 1);
        pctx.rt.forget_writes(y);
        assert_eq!(pctx.rt.waiting_writes(&y), 0);
    }
    ctx.rt.merge(parent.rt, false);
    assert_eq!(ctx.rt.waiting_writes(&x), 3);
    assert_eq!(ctx.rt.waiting_writes(&y), 0);
}

#[test]
fn as_part_clears_kernel_env_and_par_loan() {
    let state = crate::rt::GXRt::new_state().expect("new_state");
    let control = state.control.clone();
    let live = Live::start(&control, 1);
    let env_ptr = &state.env as *const crate::env::Env;
    let total = std::sync::atomic::AtomicU64::new(0);
    let total_ptr = &total as *const std::sync::atomic::AtomicU64;
    let _env = crate::Restore::replace(&crate::fusion::emit_helpers::KERNEL_ENV, env_ptr);
    let _total =
        crate::Restore::replace(&crate::fusion::emit_helpers::DEFERRED_TOTAL, total_ptr);
    assert!(!crate::fusion::emit_helpers::KERNEL_ENV.with(|c| c.get()).is_null());
    assert!(!crate::fusion::emit_helpers::DEFERRED_TOTAL.with(|c| c.get()).is_null());
    as_part(&control, None, &live, || {
        assert!(crate::fusion::emit_helpers::KERNEL_ENV.with(|c| c.get()).is_null());
        assert!(crate::fusion::emit_helpers::DEFERRED_TOTAL.with(|c| c.get()).is_null());
    });
    assert_eq!(crate::fusion::emit_helpers::KERNEL_ENV.with(|c| c.get()), env_ptr);
    assert_eq!(crate::fusion::emit_helpers::DEFERRED_TOTAL.with(|c| c.get()), total_ptr);
}

#[test]
fn alone_audited_captures_pre_branch_store_and_paths() {
    let mut state = crate::rt::GXRt::new_state().expect("new_state");
    let x = BindId::new();
    let y = BindId::new();
    let z = BindId::new();
    let same_cell = BindId::new();
    let new_cell = BindId::new();
    let mut ctx = state.view();
    ctx.rt.store_insert(x, TagValue::stale(Value::I64(1)));
    ctx.rt.set_ref_path(same_cell, RefPath::At(x, Path::default()));

    let (ret, audit) = alone_audited(&mut ctx, |ctx| {
        ctx.rt.store_insert(x, TagValue::stale(Value::I64(2)));
        ctx.event.variables.insert(x, TagValue::stale(Value::I64(2)));
        ctx.rt.store_insert(y, TagValue::stale(Value::I64(10)));
        ctx.rt.set_ref_path(same_cell, RefPath::At(x, Path::default()));
        ctx.rt.set_ref_path(new_cell, RefPath::At(y, Path::default()));
        ctx.rt.set_var(z, Value::I64(99));
        42
    });

    assert_eq!(ret, 42);
    assert_eq!(audit.effects.as_slice(), &["set_var"]);
    assert_eq!(audit.own.len(), 1);
    assert_eq!(audit.own[0].0, x);
    assert_eq!(audit.own[0].1.clone().value(), Value::I64(2));
    assert_eq!(audit.own[0].2.as_ref().map(|t| t.clone().value()), Some(Value::I64(1)));
    let dx = audit.store_deltas.iter().find(|(id, _, _)| *id == x).expect("x delta");
    assert_eq!(dx.1.as_ref().map(|(t, _)| t.clone().value()), Some(Value::I64(1)));
    assert_eq!(dx.2.as_ref().map(|(t, _)| t.clone().value()), Some(Value::I64(2)));
    let dy = audit.store_deltas.iter().find(|(id, _, _)| *id == y).expect("y delta");
    assert!(dy.1.is_none());
    assert_eq!(dy.2.as_ref().map(|(t, _)| t.clone().value()), Some(Value::I64(10)));
    assert_eq!(audit.paths_changed.as_slice(), &[new_cell]);
    assert_eq!(ctx.rt.store_value(&x), Some(Value::I64(2)));
    assert_eq!(ctx.rt.store_value(&y), Some(Value::I64(10)));
    assert_eq!(ctx.rt.ref_path(&new_cell), Some(&RefPath::At(y, Path::default())));
}

#[test]
fn on_pool_and_as_part_preserve_cycle_control_state() {
    let state = crate::rt::GXRt::new_state().expect("new_state");
    let control = state.control.clone();
    assert!(with_current_control(|c| c.is_none()));

    let live = Live::start(&control, 1);
    as_part(&control, None, &live, || {
        assert!(with_current_control(|c| c.is_none()));
    });
    if control.eval_pool().is_some() {
        let seen_pool = on_pool(&control, |pool| {
            let live = Live::start(&control, 2);
            let mut items = [0u8, 1];
            let mut parts = Vec::new();
            pool.map(&mut items, &mut parts, |_| {
                as_part(&control, None, &live, || with_current_control(|c| c.is_some()))
            });
            (with_current_control(|c| c.is_some()), parts)
        });
        assert_eq!(seen_pool, (false, vec![false, false]));
    }

    with_control(&control, || {
        let live = Live::start(&control, 1);
        as_part(&control, None, &live, || {
            assert!(with_current_control(|c| c.is_some()));
        });
        if control.eval_pool().is_some() {
            let seen_pool = on_pool(&control, |pool| {
                let live = Live::start(&control, 2);
                let mut items = [0u8, 1];
                let mut parts = Vec::new();
                pool.map(&mut items, &mut parts, |_| {
                    as_part(&control, None, &live, || {
                        with_current_control(|c| c.is_some())
                    })
                });
                (with_current_control(|c| c.is_some()), parts)
            });
            assert_eq!(seen_pool, (true, vec![true, true]));
        }
    });
}

#[test]
fn var_aliases_by_value_drop_and_filter_sharing() {
    let [a, b, x, y] = [(); 4].map(|_| BindId::new());
    let mut rt = crate::rt::GXRt::new();
    rt.set_var_aliases(VarAliases::new([(a, x)].into_iter().collect(), 2));
    // Uniquely-owned VarAliases passed by value and dropped on early return.
    rt.set_var_aliases(VarAliases::new([(b, y)].into_iter().collect(), 1));
    assert_eq!(rt.var_of(a).id(), x);
    assert_eq!(rt.var_of(b).id(), b);

    let mut layered = Layered::<i64>::default();
    layered.set_aliases(VarAliases::new([(a, x)].into_iter().collect(), 1));
    layered.set_aliases(VarAliases::new([(b, y)].into_iter().collect(), 2));
    assert_eq!(layered.aliases().var(b), y);

    let base = VarAliases::new([(a, x)].into_iter().collect(), 1);
    let same_bit = base.updated([(a, Some(y))], 2);
    assert!(Arc::ptr_eq(
        base.filter.as_ref().unwrap(),
        same_bit.filter.as_ref().unwrap()
    ));
    assert_eq!(base.var(a), x);
    assert_eq!(same_bit.var(a), y);

    let new_bit = same_bit.updated([(b, Some(x))], 3);
    assert_eq!(new_bit.var(a), y);
    assert_eq!(new_bit.var(b), x);
    assert_eq!(same_bit.var(b), b);
}

#[test]
fn fork_rt_unref_masks_parent_readers() {
    let [x, y] = [(); 2].map(|_| BindId::new());
    let mk = || Reader { root: ExprId::new(), boundary: None, late: true, read: None };
    let (r1, r2) = (mk(), mk());
    let mut state = crate::rt::GXRt::new_state().expect("new_state");
    state.rt.ref_var(x, r1.clone());
    state.rt.ref_var(y, r1.clone());
    state.rt.ref_var(y, r1.clone());

    let ctx = state.view();
    let mut fork_rt = unsafe { ForkRt::new(&ctx.rt, false) };
    let mut fork = RtView::Fork(&mut fork_rt);
    fork.unref_var(x, r1.clone());
    fork.ref_var(x, r2.clone());
    fork.unref_var(y, r1.clone());

    let mut xs = Vec::new();
    fork.each_reader(Var(x), &mut |r: &Reader| xs.push(r.clone()));
    assert_eq!(xs, vec![r2]);

    let mut ys = Vec::new();
    fork.each_reader(Var(y), &mut |r: &Reader| ys.push(r.clone()));
    assert_eq!(ys, vec![r1]);
}

#[test]
fn fork_rt_set_var_aliases_migrates_left_alias_and_rewrites_late() {
    let [inner, outer] = [(); 2].map(|_| BindId::new());
    let r1 = Reader { root: ExprId::new(), boundary: None, late: true, read: None };
    let mut state = crate::rt::GXRt::new_state().expect("new_state");
    state.rt.set_var_aliases(VarAliases::new([(inner, outer)].into_iter().collect(), 1));
    state.rt.ref_var(inner, r1.clone());

    let ctx = state.view();
    let mut fork_rt = unsafe { ForkRt::new(&ctx.rt, false) };
    let mut fork = RtView::Fork(&mut fork_rt);
    fork.late_var(Var(outer), TagValue::fired(Value::I64(7)), r1.clone());
    fork.set_var_aliases(VarAliases::new(IntMap::default(), 2));

    let mut outer_readers = Vec::new();
    fork.each_reader(Var(outer), &mut |r: &Reader| outer_readers.push(r.clone()));
    assert!(outer_readers.is_empty());

    let mut inner_readers = Vec::new();
    fork.each_reader(Var(inner), &mut |r: &Reader| inner_readers.push(r.clone()));
    assert_eq!(inner_readers, vec![r1.clone()]);

    assert!(matches!(
        fork_rt.log.first(),
        Some(RtOp::Late(id, _, reader)) if id.id() == inner && *reader == r1
    ));
}

#[test]
fn fork_rt_interrupted_merge_drops_side_effects_keeps_structural_ops() {
    let [x, y] = [(); 2].map(|_| BindId::new());
    let r1 = Reader { root: ExprId::new(), boundary: None, late: true, read: None };
    let mut state = crate::rt::GXRt::new_state().expect("new_state");
    let mut ctx = state.view();
    let mut fork_rt = unsafe { ForkRt::new(&ctx.rt, false) };
    {
        let mut fork = RtView::Fork(&mut fork_rt);
        fork.ref_var(x, r1.clone());
        fork.set_var(y, Value::I64(42));
        fork.set_timer(y, std::time::Duration::from_millis(10));
        assert!(fork.waiting_writes(&y) > 0);
    }

    ctx.rt.merge(fork_rt, true);
    let mut xs = Vec::new();
    ctx.rt.each_reader(Var(x), &mut |r: &Reader| xs.push(r.clone()));
    assert_eq!(xs, vec![r1]);
    assert_eq!(ctx.rt.waiting_writes(&y), 0);
}
