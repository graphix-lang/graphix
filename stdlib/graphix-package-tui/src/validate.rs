//! Numbers a widget takes clamped into the range ratatui accepts. Each
//! type's `FromValue` clamps a delivered value once and warns, so a
//! widget holds only valid values and draws without checking them.

use anyhow::Result;
use netidx::publisher::{FromValue, Value};

/// Upper bound for per-element visual sizes (bar widths, gaps, margins):
/// well below `u16::MAX` so ratatui's internal sums cannot overflow u16,
/// yet larger than any terminal dimension.
pub(crate) const VISUAL_DIMENSION_CAP: i64 = 1024;

/// `raw` clamped into `lo..=hi`, warning when it was outside.
fn clamped(what: &str, raw: i64, lo: i64, hi: i64) -> i64 {
    let c = raw.clamp(lo, hi);
    if c != raw {
        log::warn!("{what} {raw} outside [{lo}, {hi}]; clamping to {c}");
    }
    c
}

/// A visual size (a bar width, a gap, a margin, a spacing):
/// `0..=VISUAL_DIMENSION_CAP`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Dim(pub u16);

impl FromValue for Dim {
    fn from_value(v: Value) -> Result<Self> {
        Ok(Self(clamped("size", v.cast_to::<i64>()?, 0, VISUAL_DIMENSION_CAP) as u16))
    }
}

/// A content offset (lines or chars to scroll past): `0..=u16::MAX`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Offset(pub u16);

impl FromValue for Offset {
    fn from_value(v: Value) -> Result<Self> {
        Ok(Self(clamped("offset", v.cast_to::<i64>()?, 0, u16::MAX as i64) as u16))
    }
}

/// An index or a count: not negative.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Index(pub usize);

impl FromValue for Index {
    fn from_value(v: Value) -> Result<Self> {
        Ok(Self(clamped("index", v.cast_to::<i64>()?, 0, i64::MAX) as usize))
    }
}

/// Counts whose product with a u16 track, plus half the sum of two
/// counts for rounding, fits in usize.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct ScrollCount(pub usize);

impl FromValue for ScrollCount {
    fn from_value(v: Value) -> Result<Self> {
        let cap = (u32::MAX as usize).min(usize::MAX / (u16::MAX as usize + 1));
        Ok(Self(clamped("scroll count", v.cast_to::<i64>()?, 0, cap as i64) as usize))
    }
}

/// A percentage: `0..=100`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Percent(pub u16);

impl FromValue for Percent {
    fn from_value(v: Value) -> Result<Self> {
        Ok(Self(clamped("percentage", v.cast_to::<i64>()?, 0, 100) as u16))
    }
}

/// A color channel or palette index: `0..=255`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Byte(pub u8);

impl FromValue for Byte {
    fn from_value(v: Value) -> Result<Self> {
        Ok(Self(clamped("color component", v.cast_to::<i64>()?, 0, 255) as u8))
    }
}

/// A fraction: `0.0..=1.0`, NaN read as 0.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Ratio(pub f64);

impl FromValue for Ratio {
    fn from_value(v: Value) -> Result<Self> {
        let raw = v.cast_to::<f64>()?;
        let c = if raw.is_nan() { 0.0 } else { raw.clamp(0.0, 1.0) };
        if c != raw {
            log::warn!("ratio {raw} outside [0, 1]; clamping to {c}");
        }
        Ok(Self(c))
    }
}

#[cfg(test)]
#[path = "validate_test.rs"]
mod tests;
