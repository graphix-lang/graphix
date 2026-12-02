use super::{StyleV, TuiW, TuiWidget};
use anyhow::{Context, Result, bail};
use async_trait::async_trait;
use graphix_compiler::expr::ExprId;
use graphix_compiler::rt::{GXHandle, Ref};
use netidx::publisher::{FromValue, Value};
use netidx_derive::FromValue;
use ratatui::{
    Frame,
    buffer::Buffer,
    layout::Rect,
    widgets::{
        Widget,
        calendar::{CalendarEventStore, Monthly},
    },
};
use std::mem;
use time::{Date, Month};

/// The [`Date`] nearest `(year, month, day)`, and whether it differs.
/// The year stays a step inside `Date`'s range, since a month view
/// steps past the date it shows.
fn coerce_date(year: i64, month: i64, day: i64) -> (Date, bool) {
    let y = year.clamp(Date::MIN.year() as i64 + 1, Date::MAX.year() as i64 - 1);
    let m = month.clamp(1, 12);
    let month_v = Month::try_from(m as u8).expect("a month in 1..=12");
    let d = day.clamp(1, month_v.length(y as i32) as i64);
    let date = Date::from_calendar_date(y as i32, month_v, d as u8)
        .expect("a clamped date is valid");
    (date, (y, m, d) != (year, month, day))
}

#[derive(Clone, Copy)]
struct DateV(Date);

impl FromValue for DateV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            day: i64,
            month: i64,
            year: i64,
        }
        let Fields { day, month, year } = v.cast_to()?;
        let (date, clamped) = coerce_date(year, month, day);
        if clamped {
            log::warn!("calendar date ({year}, {month}, {day}) coerced to {date}");
        }
        Ok(Self(date))
    }
}

#[derive(FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct EventV {
    date: DateV,
    style: StyleV,
}

graphix_compiler::rt::props! {
    struct Props {
        default_style: Option<StyleV>,
        display_date: DateV,
        show_month: Option<StyleV>,
        show_surrounding: Option<StyleV>,
        show_weekday: Option<StyleV>,
    }
}

pub(super) struct CalendarW {
    p: Props,
    events_ref: Ref,
    events: CalendarEventStore,
    short: Buffer,
}

impl CalendarW {
    pub(super) async fn compile(gx: GXHandle, v: Value) -> Result<TuiW> {
        let p = Props::compile(&gx, &v).await.context("calendar")?;
        let events_ref = gx.compile_field(&v, "events").await?;
        let mut t = Self {
            p,
            events_ref,
            events: CalendarEventStore::default(),
            short: Buffer::default(),
        };
        if let Some(v) = t.events_ref.last.clone() {
            t.set_events(&v)?;
        }
        Ok(TuiW::new(t))
    }

    fn set_events(&mut self, v: &Value) -> Result<()> {
        let mut events = CalendarEventStore::default();
        match v {
            Value::Null => (),
            Value::Array(a) => {
                for ev in a {
                    let EventV { date, style } = ev.clone().cast_to::<EventV>()?;
                    events.add(date.0, style.0);
                }
            }
            v => bail!("invalid calendar events {}", graphix_compiler::typ::Naked(&v)),
        }
        self.events = events;
        Ok(())
    }
}

#[async_trait]
impl TuiWidget for CalendarW {
    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("calendar")?;
        if self.events_ref.id == id && self.events_ref.last.as_ref() != Some(v) {
            self.set_events(v)?;
            self.events_ref.last = Some(v.clone());
        }
        Ok(None)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let Some(date) = p.display_date.t else { return Ok(()) };
        let mut cal = Monthly::new(date.0, &self.events);
        if let Some(Some(s)) = &p.show_surrounding.t {
            cal = cal.show_surrounding(s.0);
        }
        if let Some(Some(s)) = &p.show_weekday.t {
            cal = cal.show_weekdays_header(s.0);
        }
        if let Some(Some(s)) = &p.show_month.t {
            cal = cal.show_month_header(s.0);
        }
        if let Some(Some(s)) = &p.default_style.t {
            cal = cal.default_style(s.0);
        }
        if rect.height >= cal.height() {
            frame.render_widget(cal, rect);
        } else {
            // ratatui draws every week while `buf.area.height > y`, comparing
            // an absolute row with the buffer's height, so anchor the private
            // buffer at row 0 while swapping only `rect`.
            let rect = rect.intersection(frame.area());
            if rect.is_empty() {
                return Ok(());
            }
            let buf = frame.buffer_mut();
            self.short.resize(Rect { y: 0, height: rect.bottom(), ..rect });
            for pos in rect.positions() {
                mem::swap(&mut self.short[pos], &mut buf[pos]);
            }
            cal.render(rect, &mut self.short);
            for pos in rect.positions() {
                mem::swap(&mut self.short[pos], &mut buf[pos]);
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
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
}
