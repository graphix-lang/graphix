use super::*;

#[test]
fn tag_join_follows_kernel_propagation() {
    use Tag as T;
    assert_eq!(T::FIRED.join(T::STALE), T::FIRED);
    assert_eq!(T::STALE.join(T::STALE), T::STALE);
    assert_eq!(T::FIRED.join(T::STALE_BOTTOM), T::FRESH_BOTTOM);
    assert_eq!(T::STALE.join(T::STALE_BOTTOM), T::STALE_BOTTOM);
    assert!(T::STALE_BOTTOM.is_bottom() && !T::STALE_BOTTOM.is_fired());
    assert_eq!(T::from_raw(T::TAINT_BIT), T::FRESH_BOTTOM);
    assert_eq!(T::from_raw(0x01), T::FIRED);
}

#[test]
fn moved_rides_quiet_joins_alone() {
    use Tag as T;
    assert_eq!(T::MOVED.join(T::STALE), T::MOVED);
    assert_eq!(T::STALE.join(T::MOVED), T::MOVED);
    assert_eq!(T::MOVED.join(T::FIRED), T::FIRED);
    assert_eq!(T::MOVED.join(T::STALE_BOTTOM), T::STALE_BOTTOM.moved_if(true));
    assert_eq!(T::MOVED.join(T::FRESH_BOTTOM), T::FRESH_BOTTOM);
    assert!(!T::from_raw(T::MOVED_BIT).moved() && T::from_raw(T::MOVED_BIT).is_fired());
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

#[test]
fn from_raw_canonicalizes_moved() {
    assert_eq!(Tag::from_raw(Tag::MOVED_BIT), Tag::FIRED);
    assert_eq!(Tag::from_raw(Tag::TAINT_BIT | Tag::MOVED_BIT), Tag::FRESH_BOTTOM);
    assert_eq!(Tag::from_raw(Tag::STALE_BIT | Tag::MOVED_BIT), Tag::MOVED);
    assert_eq!(
        Tag::from_raw(Tag::STALE_BIT | Tag::TAINT_BIT | Tag::MOVED_BIT),
        Tag::STALE_BOTTOM.moved_if(true)
    );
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
    assert_eq!(T::from_raw(T::STALE_BIT | T::CAUGHT_UP_BIT), T::STALE);
    assert_eq!(
        T::from_raw(T::STALE_BIT | T::TAINT_BIT | T::CAUGHT_UP_BIT),
        T::STALE_BOTTOM
    );
    assert_eq!(T::from_raw(T::CAUGHT_UP_BIT | T::MOVED_BIT), T::CAUGHT_UP);
    let mut tv = TagValue::caught_up(Value::from(7i64));
    assert!(matches!(tv.view(), TagView::Fired(x) if x.tag().is_caught_up()));
    assert_eq!(tv.ride().tag(), T::STALE);
}
