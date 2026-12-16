use super::*;

#[test]
fn captures_release_orphans_after_the_last_owner() {
    let lives = Arc::new(Lives::default());
    let id = BindId::new();
    let first = Lives::capture(&lives, [id].into_iter());
    let last = Lives::capture(&lives, [id].into_iter());
    assert!(lives.orphan_if_pinned(id));
    drop(first);
    lives.released(|_| panic!("a capture still owns the binding"));
    drop(last);
    let mut released = 0;
    lives.released(|got| {
        assert_eq!(got, id);
        released += 1;
    });
    assert_eq!(released, 1);
}

#[test]
fn a_holder_pins_what_it_holds_until_it_goes() {
    let lives = Arc::new(Lives::default());
    let (holder, held) = (BindId::new(), BindId::new());
    let named = Lives::capture(&lives, [holder].into_iter());
    lives.hold(holder, [held].into_iter());
    assert!(lives.orphan_if_pinned(holder));
    assert!(lives.orphan_if_pinned(held));
    lives.collect(|_, _| (), |_| None);
    lives.released(|_| panic!("a function still names the holder"));
    drop(named);
    let mut released = Vec::new();
    lives.released(|id| released.push(id));
    assert_eq!(released, [holder, held]);
    assert!(!lives.pinned(held));
}

#[test]
fn orphans_that_hold_each_other_are_collected() {
    let lives = Arc::new(Lives::default());
    let (holder, held, other) = (BindId::new(), BindId::new(), BindId::new());
    // `held` holds `holder` back, as a default that calls its own
    // trait's dispatcher does
    lives.hold(holder, [held, other].into_iter());
    lives.hold(held, [holder].into_iter());
    assert!(lives.orphan_if_pinned(holder));
    assert!(lives.orphan_if_pinned(held));
    lives.collect(|_, _| (), |_| None);
    let mut released = Vec::new();
    lives.released(|id| released.push(id));
    released.sort();
    let mut want = [holder, held];
    want.sort();
    assert_eq!(released, want);
    assert!(!lives.pinned(other));
}

#[test]
fn a_holder_deleted_with_nothing_naming_it_holds_nothing() {
    let lives = Arc::new(Lives::default());
    let (holder, held) = (BindId::new(), BindId::new());
    let named = Lives::capture(&lives, [holder].into_iter());
    lives.hold(holder, [held].into_iter());
    drop(named);
    assert!(!lives.orphan_if_pinned(holder));
    assert!(!lives.pinned(held));
}

#[test]
fn reference_decodes_only_under_an_image() {
    let mut buf = Vec::new();
    Reference::new(BindId::new(), None).encode(&mut buf).unwrap();
    assert!(matches!(Reference::decode(&mut &buf[..]), Err(PackError::InvalidFormat)));
}

#[test]
fn a_retargeted_keep_pins_its_new_binding_alone() {
    let lives = Arc::new(Lives::default());
    let (cell, a, b) = (BindId::new(), BindId::new(), BindId::new());
    let keep = Lives::keep(&lives, cell, Some(a));
    keep.retarget(b);
    let mut released = Vec::new();
    assert!(!lives.orphan_if_pinned(a));
    assert!(lives.orphan_if_pinned(b));
    lives.released(|id| released.push(id));
    assert!(released.is_empty());
    drop(keep);
    lives.released(|id| released.push(id));
    assert_eq!(released, [cell, b]);
}

#[test]
fn dirty_collect_skips_unrelated_standing_orphan_and_follows_cycles() {
    let lives = Arc::new(Lives::default());
    // standing orphan `s` kept alive by an external keep
    let (s_cell, s_bind) = (BindId::new(), BindId::new());
    let s_ext = Lives::keep(&lives, s_cell, Some(s_bind));
    assert!(lives.orphan_if_pinned(s_bind));
    let mut walked = Vec::new();
    lives.collect(|id, _| walked.push(id), |_| None);
    assert_eq!(walked, [s_bind]);
    // now make an unrelated self-referencing dead orphan `a`: collect must
    // walk `a` (and its cell) without touching `s_bind`
    let (a_cell, a_bind) = (BindId::new(), BindId::new());
    let a_ref = reference(a_cell, Some(Lives::keep(&lives, a_cell, Some(a_bind))));
    assert!(lives.orphan_if_pinned(a_bind));
    walked.clear();
    lives.collect(
        |id, f| {
            walked.push(id);
            if id == a_bind {
                f(&a_ref);
            }
        },
        |_| None,
    );
    assert!(!walked.contains(&s_bind), "unrelated standing orphan walked: {walked:?}");
    assert!(walked.contains(&a_bind));
    let mut released = Vec::new();
    lives.released(|id| released.push(id));
    assert!(released.contains(&a_bind));
    assert!(!released.contains(&s_bind));
    // a dirty orphan `b` pointing into standing orphan `c` (cycle b <-> c)
    // follows the pin into `c` and collects both
    let (b_cell, b_bind, c_cell, c_bind) =
        (BindId::new(), BindId::new(), BindId::new(), BindId::new());
    let b_to_c = reference(c_cell, Some(Lives::keep(&lives, c_cell, Some(c_bind))));
    let c_to_b = reference(b_cell, Some(Lives::keep(&lives, b_cell, Some(b_bind))));
    let ext_b = Lives::keep(&lives, BindId::new(), Some(b_bind));
    assert!(lives.orphan_if_pinned(c_bind));
    assert!(lives.orphan_if_pinned(b_bind));
    lives.collect(
        |id, f| {
            if id == b_bind {
                f(&b_to_c);
            } else if id == c_bind {
                f(&c_to_b);
            }
        },
        |_| None,
    );
    // both kept while ext_b lives; dropping ext_b marks only b_bind dirty
    drop(ext_b);
    walked.clear();
    lives.collect(
        |id, f| {
            walked.push(id);
            if id == b_bind {
                f(&b_to_c);
            } else if id == c_bind {
                f(&c_to_b);
            }
        },
        |_| None,
    );
    assert!(!walked.contains(&s_bind), "standing orphan walked: {walked:?}");
    released.clear();
    lives.released(|id| released.push(id));
    assert!(released.contains(&b_bind) && released.contains(&c_bind));
    drop(s_ext);
}

#[test]
fn steady_dirty_orphans_do_not_starve_full_sweep() {
    let lives = Arc::new(Lives::default());
    // Standing orphan so wait backs off above 1.
    let (s_cell, s_bind) = (BindId::new(), BindId::new());
    let s_ext = Lives::keep(&lives, s_cell, Some(s_bind));
    assert!(lives.orphan_if_pinned(s_bind));
    for _ in 0..8 {
        lives.collect(|_, _| (), |_| None);
    }
    // Self-referencing orphan cycle whose external Arc<Keep> will drop
    // (strong count 2 -> 1) without running Keep::drop / unpin.
    let (c_cell, c_bind) = (BindId::new(), BindId::new());
    let c_keep = Lives::keep(&lives, c_cell, Some(c_bind));
    let c_ref = reference(c_cell, Some(c_keep.clone()));
    assert!(lives.orphan_if_pinned(c_bind));
    lives.collect(
        |id, f| {
            if id == c_bind {
                f(&c_ref);
            }
        },
        |_| None,
    );
    // Drop external keep: c_bind is now dead but not marked dirty.
    drop(c_keep);
    let mut collected = false;
    for _ in 0..2048 {
        // Steady unrelated live dirty orphan every cycle.
        let (t_cell, t_bind) = (BindId::new(), BindId::new());
        let t_ext = Lives::keep(&lives, t_cell, Some(t_bind));
        assert!(lives.orphan_if_pinned(t_bind));
        lives.collect(
            |id, f| {
                if id == c_bind {
                    f(&c_ref);
                }
            },
            |_| None,
        );
        drop(t_ext);
        lives.released(|id| {
            if id == c_bind {
                collected = true;
            }
        });
        if collected {
            break;
        }
    }
    assert!(collected, "dead orphan cycle was starved by steady dirty orphans");
    drop(s_ext);
}

#[test]
fn keep_drop_orphans_cell_while_derived_subplace_pins_it() {
    let lives = Arc::new(Lives::default());
    let (root_cell, sub_cell) = (BindId::new(), BindId::new());
    let root_keep = Lives::keep(&lives, root_cell, None);
    let sub_keep = Lives::keep(&lives, sub_cell, Some(root_cell));
    drop(root_keep);
    assert!(lives.pinned(root_cell));
    assert!(lives.is_deleted(root_cell));
    let mut released = Vec::new();
    lives.released(|id| released.push(id));
    assert!(
        released.is_empty(),
        "root_cell released while sub_cell pinned it: {released:?}"
    );
    drop(sub_keep);
    lives.released(|id| released.push(id));
    assert!(released.contains(&sub_cell));
    assert!(released.contains(&root_cell));
}

#[test]
fn deleted_chainless_cell_self_cycle_is_collected() {
    let lives = Arc::new(Lives::default());
    let cell = BindId::new();
    let keep = Lives::keep(&lives, cell, None);
    let stored = reference(cell, Some(keep));
    assert!(lives.orphan_if_pinned(cell));
    lives.collect(
        |id, f| {
            if id == cell {
                f(&stored);
            }
        },
        |_| None,
    );
    let mut released = Vec::new();
    lives.released(|id| released.push(id));
    assert_eq!(released, [cell]);
    drop(stored);
}

#[test]
fn deleted_mirror_cell_self_cycle_over_live_target_is_collected() {
    let lives = Arc::new(Lives::default());
    let (cell, target) = (BindId::new(), BindId::new());
    let keep = Lives::keep(&lives, cell, Some(target));
    let stored = reference(cell, Some(keep));
    assert!(lives.orphan_if_pinned(cell));
    lives.collect(
        |id, f| {
            if id == cell {
                f(&stored);
            }
        },
        |_| None,
    );
    let mut released = Vec::new();
    lives.released(|id| released.push(id));
    assert_eq!(released, [cell]);
    assert!(!released.contains(&target));
    drop(stored);
    assert!(!lives.pinned(target));
}

mod order_check_test {
    use super::super::*;
    use crate::{env::Env, typ::Type};

    #[test]
    fn typed_map_cast_skips_reference_walk() {
        let env = Env::default();
        let target = Type::map(
            Type::Primitive(netidx_value::Typ::I64.into()),
            Type::Primitive(netidx_value::Typ::I64.into()),
        );
        let value = Value::Map([(Value::I64(1), Value::I64(2))].into_iter().collect());
        ORDER_CHECKS.set(0);
        assert_eq!(target.cast_value(&env, value.clone()), value);
        assert_eq!(ORDER_CHECKS.get(), 0);
    }
}
