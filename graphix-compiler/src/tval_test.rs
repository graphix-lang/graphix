use super::*;

#[test]
fn tag_join_follows_kernel_propagation() {
    use Tag as T;
    assert_eq!(T::FIRED.join(T::STALE), T::FIRED);
    assert_eq!(T::STALE.join(T::STALE), T::STALE);
    assert_eq!(T::FIRED.join(T::STALE_BOTTOM), T::FRESH_BOTTOM);
    assert_eq!(T::STALE.join(T::STALE_BOTTOM), T::STALE_BOTTOM);
    assert!(T::STALE_BOTTOM.is_bottom() && !T::STALE_BOTTOM.is_fired());
}

#[test]
fn moved_rides_quiet_joins_alone() {
    use Tag as T;
    assert_eq!(T::MOVED.join(T::STALE), T::MOVED);
    assert_eq!(T::STALE.join(T::MOVED), T::MOVED);
    assert_eq!(T::MOVED.join(T::FIRED), T::FIRED);
    assert_eq!(T::MOVED.join(T::STALE_BOTTOM), T::STALE_BOTTOM.moved_if(true));
    assert_eq!(T::MOVED.join(T::FRESH_BOTTOM), T::FRESH_BOTTOM);
    assert_eq!(T::MOVED.quiet(), T::STALE);
    assert_eq!(T::MOVED.fresh(), T::FIRED);
    assert_eq!(T::FIRED.moved_if(true), T::FIRED);
    assert!(T::MOVED.moved() && !T::MOVED.triggers() && !T::STALE.moved());
    let mut tv = TagValue::tagged(Value::from(1i64), T::MOVED);
    assert!(matches!(tv.view(), TagView::Stale(_)));
    assert_eq!(tv.ride().tag(), T::STALE);
}

#[test]
fn tags_ride_clone_and_mask_on_value() {
    let tv = TagValue::tagged(Value::from("boo"), Tag::STALE_BOTTOM);
    let dup = tv.clone();
    assert!(dup.is_bottom());
    assert_eq!(dup.value(), Value::from("boo"));
    assert_eq!(tv.value_cloned(), Value::from("boo"));
}

#[test]
fn view_maps_the_observable_states() {
    let fired = TagValue::fired(Value::from(1i64));
    assert!(
        matches!(fired.view(), TagView::Fired(tv) if tv.value_cloned() == Value::from(1i64))
    );
    let stale = TagValue::stale(Value::from(2i64));
    assert!(
        matches!(stale.view(), TagView::Stale(tv) if tv.value_cloned() == Value::from(2i64))
    );
    let bottom = TagValue::phantom();
    assert!(matches!(bottom.view(), TagView::StaleBottom));
}

#[test]
fn fresh_bottom_is_observable() {
    let tv = TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM);
    assert_eq!(tv.tag(), Tag::FRESH_BOTTOM);
    assert!(matches!(tv.view(), TagView::FreshBottom));
    assert!(tv.tag().triggers() && tv.tag().is_bottom());
}

/// Every tag, by what its predicates say of it.
fn all_tags() -> impl Iterator<Item = Tag> {
    [Tag::FIRED, Tag::CAUGHT_UP, Tag::BORN, Tag::MOVED, Tag::STALE]
        .into_iter()
        .flat_map(|t| [t, t.bottom()])
}

#[test]
fn only_the_tags_have_bits() {
    let tags: Vec<Tag> = (0..=u8::MAX).filter_map(Tag::from_bits).collect();
    assert_eq!(tags.len(), 10);
    for t in all_tags() {
        assert!(tags.contains(&t));
        assert_eq!(Tag::from_bits(t.bits()), Some(t));
        let states = [t.triggers() && !t.is_caught_up(), t.is_caught_up(), t.moved()];
        assert!(states.iter().filter(|s| **s).count() <= 1, "{t:?}");
        for u in [
            t.quiet(),
            t.fresh(),
            t.firing(),
            t.bottom(),
            t.moved_if(true),
            t.caught_up_if(true),
        ] {
            assert!(tags.contains(&u), "{t:?} led to {u:?}");
        }
    }
}

/// A join says of its result what each input's predicates say of it.
#[test]
fn join_is_the_strongest_firing() {
    for a in all_tags() {
        for b in all_tags() {
            let j = a.join(b);
            assert!(Tag::from_bits(j.bits()).is_some(), "{a:?} {b:?}");
            let fires = a.triggers() || b.triggers();
            assert_eq!(j.is_bottom(), a.is_bottom() || b.is_bottom(), "{a:?} {b:?}");
            assert_eq!(j.triggers(), fires, "{a:?} {b:?}");
            let is = |t: Tag| a.firing() == t || b.firing() == t;
            let genuine = j.firing() == Tag::FIRED;
            assert_eq!(genuine, is(Tag::FIRED), "{a:?} {b:?}");
            let born = a.firing() == Tag::BORN && b.firing() == Tag::BORN;
            assert_eq!(j.firing() == Tag::BORN, born, "{a:?} {b:?}");
            assert_eq!(j.is_caught_up(), fires && !genuine && !born, "{a:?} {b:?}");
            assert_eq!(j.moved(), !fires && (a.moved() || b.moved()), "{a:?} {b:?}");
        }
        assert_eq!(a.join(Tag::IDENTITY), a);
        assert_eq!(a.uncounted().join(Tag::BORN).is_caught_up(), a.firing() != Tag::BORN);
    }
}

#[test]
fn caught_up_rides_triggering_joins_until_genuine_fire() {
    use Tag as T;
    assert!(T::CAUGHT_UP.is_fired());
    assert!(T::CAUGHT_UP.triggers());
    assert!(T::CAUGHT_UP.is_caught_up());
    assert!(!T::FIRED.is_caught_up());
    assert!(!T::STALE.is_caught_up());
    assert!(!T::MOVED.is_caught_up());
    assert_eq!(T::CAUGHT_UP.join(T::STALE), T::CAUGHT_UP);
    assert_eq!(T::STALE.join(T::CAUGHT_UP), T::CAUGHT_UP);
    assert_eq!(T::CAUGHT_UP.join(T::MOVED), T::CAUGHT_UP);
    assert_eq!(T::CAUGHT_UP.join(T::CAUGHT_UP), T::CAUGHT_UP);
    assert_eq!(T::CAUGHT_UP.join(T::FIRED), T::FIRED);
    assert_eq!(T::FIRED.join(T::CAUGHT_UP), T::FIRED);
    assert_eq!(T::CAUGHT_UP.join(T::STALE_BOTTOM), T::FRESH_BOTTOM.caught_up_if(true));
    assert_eq!(T::CAUGHT_UP.join(T::FRESH_BOTTOM), T::FRESH_BOTTOM);
    assert_eq!(T::CAUGHT_UP.quiet(), T::STALE);
    assert_eq!(T::STALE.caught_up_if(true), T::STALE);
    assert!(T::BORN.is_fired() && !T::BORN.is_caught_up());
    assert_eq!(T::BORN.join(T::CAUGHT_UP), T::CAUGHT_UP);
    assert_eq!(T::BORN.join(T::FIRED), T::FIRED);
    assert_eq!(T::BORN.join(T::STALE), T::CAUGHT_UP);
    assert_eq!(T::BORN.quiet(), T::STALE);
    let mut tv = TagValue::caught_up(Value::from(7i64));
    assert!(matches!(tv.view(), TagView::Fired(x) if x.tag().is_caught_up()));
    assert_eq!(tv.ride().tag(), T::STALE);
}
