use super::coerce_date;
use time::{Date, Month};

fn date(y: i32, m: Month, d: u8) -> Date {
    Date::from_calendar_date(y, m, d).unwrap()
}

#[test]
fn valid_dates_pass_through() {
    assert_eq!(coerce_date(2024, 2, 29), (date(2024, Month::February, 29), false));
}

#[test]
fn days_and_months_clamp() {
    assert_eq!(coerce_date(2023, 2, 30), (date(2023, Month::February, 28), true));
    assert_eq!(coerce_date(2023, 13, 0), (date(2023, Month::December, 1), true));
}

#[test]
fn years_stay_a_step_inside_the_range() {
    assert_eq!(coerce_date(20000, 6, 15), (date(9998, Month::June, 15), true));
    assert_eq!(coerce_date(9999, 12, 31), (date(9998, Month::December, 31), true));
    assert_eq!(coerce_date(-20000, 1, 1), (date(-9998, Month::January, 1), true));
}

#[tokio::test]
async fn unchanged_events_delivery_skips_rebuild() -> anyhow::Result<()> {
    use super::*;
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;
    let (f, value) = Fixture::new(
        r#"use tui::{calendar::calendar, style};
let d = { year: 2024, month: 2, day: 15 };
let evs = [{ date: d, style: style(#fg: `Red) }];
let result = calendar(#events: &evs, &d)"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;
    let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
        unreachable!()
    };
    let p = Props::compile(&f.gx, inner).await?;
    let events_ref = f.gx.compile_field(inner, "events").await?;
    let mut w = CalendarW {
        p,
        events_ref,
        events: CalendarEventStore::default(),
        short: Buffer::default(),
    };
    let same = w.events_ref.last.clone().unwrap();
    w.set_events(&same)?;
    assert_eq!(w.events.0.len(), 1);
    w.events = CalendarEventStore::default();
    let id = w.events_ref.id;
    w.handle_update(id, &same)?;
    assert!(w.events.0.is_empty());
    w.handle_update(id, &Value::Null)?;
    w.handle_update(id, &same)?;
    assert_eq!(w.events.0.len(), 1);
    Ok(())
}
