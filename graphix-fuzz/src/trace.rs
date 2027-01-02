//! The per-cycle trace outcome the oracle compares: for each epoch
//! (one injection burst; epoch 0 is the compile), the `(cycle offset,
//! value)` sequence the watched expr produced, plus whether the trace
//! budget was hit.
//!
//! Offsets are relative to each epoch's anchor, the first event of its
//! [`TraceSegment`], because absolute cycle numbers are not comparable
//! across runs. Node-walk is canonical: `first_difference(interp, jit)`
//! classifies what the JIT did wrong and is part of the bug bucket.

use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use graphix_compiler::rt::{TraceEvent, TraceSegment};
use graphix_compiler::{
    BindId, abstract_value, expr::ExprId, node::lambda::LambdaDef, reference, rep,
};
use netidx_value::{ValArray, Value};
use std::fmt;

/// Default trace budgets (see [`graphix_compiler::rt::GXHandle::trace_start`]):
/// recorded events per segment, and active cycles per segment. A
/// schedule header overrides them per program.
pub const MAX_EVENTS: usize = 512;
pub const MAX_CYCLES: u64 = 64;

/// The observable history of one epoch: every value the watched expr
/// emitted, at its cycle offset from the epoch anchor.
#[derive(Debug, Clone, PartialEq)]
pub struct Epoch {
    pub events: Vec<(u32, Value)>,
    /// The trace budget was hit during (or before) this epoch. Sticky
    /// runtime-side: every later epoch of a capped trace is empty.
    pub capped: bool,
}

/// What a trace has seen of the values whose equality is their run's
/// identity, numbered by first sight across the trace.
#[derive(Default)]
pub(crate) struct RunIds {
    refs: Vec<BindId>,
    handles: Vec<Value>,
    names: Vec<CompactString>,
}

/// A Rust-backed abstract (a file, a socket, a process, a db handle):
/// equal only to itself, so no two runs share one.
fn is_handle(v: &Value) -> bool {
    matches!(v, Value::Abstract(_))
        && rep::marker_kind(v).is_none()
        && v.downcast_ref::<LambdaDef>().is_none()
}

/// Fn values normalize to the lambda's printed source (`LambdaDef::src`)
/// so traces of two compiles of one program compare equal; a
/// `LambdaDef`'s own equality is its minted id. A reference normalizes to
/// `&refN` and a handle ([`is_handle`]) to `&handleN`, N its index in
/// `ids` (first sight across the trace): which values alias is a
/// program's, their identity a run's. An abstract value's payload
/// normalizes too.
///
/// A map with a handle in a key holds its entries in the handles' order, a
/// run's too: they are numbered in the order of their [`Naming::Blank`]
/// forms, and entries alike in that form in the map's.
fn normalize(v: &Value, ids: &mut RunIds) -> Value {
    rewrite(v, ids, Naming::Number)
}

/// What [`rewrite`] calls a reference or a handle `ids` does not hold.
#[derive(Clone, Copy, PartialEq)]
enum Naming {
    /// The next number, held in `ids`.
    Number,
    /// The next number, not held, so all of them share it and `ids` is only
    /// read. A map with a handle in a key is the sorted array of its
    /// entries: the form holds nothing of the handles' order.
    Blank,
}

/// Iterative because value nesting depth is program-controlled.
fn rewrite(v: &Value, ids: &mut RunIds, naming: Naming) -> Value {
    if !holds(v, run_id) {
        return v.clone();
    }
    enum Task<'a> {
        Visit(&'a Value),
        BuildArray(usize),
        BuildError,
        BuildMap(usize),
        BuildEntries(usize),
        BuildAbstract(&'a abstract_value::GxAbstract),
    }
    let keep = naming == Naming::Number;
    let mut work: Vec<Task> = vec![Task::Visit(v)];
    let mut out: Vec<Value> = Vec::new();
    while let Some(t) = work.pop() {
        match t {
            Task::Visit(Value::Array(a)) => {
                work.push(Task::BuildArray(a.len()));
                for e in a.iter().rev() {
                    work.push(Task::Visit(e));
                }
            }
            Task::Visit(Value::Error(e)) => {
                work.push(Task::BuildError);
                work.push(Task::Visit(e));
            }
            Task::Visit(v) if let Some(a) = abstract_value::get(v) => {
                work.push(Task::BuildAbstract(a));
                work.push(Task::Visit(&a.payload));
            }
            Task::Visit(Value::Map(m)) => {
                let mut pairs: Vec<(&Value, &Value)> = m.into_iter().collect();
                let by_handle = pairs.iter().any(|(k, _)| holds(k, is_handle));
                if by_handle && keep {
                    pairs.sort_by_cached_key(|(k, v)| {
                        (rewrite(k, ids, Naming::Blank), rewrite(v, ids, Naming::Blank))
                    });
                }
                work.push(if by_handle && !keep {
                    Task::BuildEntries(m.len())
                } else {
                    Task::BuildMap(m.len())
                });
                for (k, v) in pairs.into_iter().rev() {
                    work.push(Task::Visit(v));
                    work.push(Task::Visit(k));
                }
            }
            Task::Visit(v) if let Some(c) = reference::cell(v) => {
                let i = sight(&mut ids.refs, c, keep);
                out.push(Value::String(ArcStr::from(format_compact!("&ref{i}").as_str())))
            }
            Task::Visit(Value::String(t))
                if let Some(n) = rewrite_run_names(t, &mut ids.names, keep) =>
            {
                out.push(Value::String(ArcStr::from(n)))
            }
            Task::Visit(v) if is_handle(v) => {
                let i = sight(&mut ids.handles, v.clone(), keep);
                out.push(Value::String(ArcStr::from(
                    format_compact!("&handle{i}").as_str(),
                )))
            }
            Task::Visit(v) => out.push(match v.downcast_ref::<LambdaDef>() {
                Some(def) => match def.origin.spec() {
                    Some(spec) => {
                        let s = spec.to_string();
                        let s = rewrite_run_names(&s, &mut ids.names, keep).unwrap_or(s);
                        Value::String(ArcStr::from(s))
                    }
                    None => Value::String(literal!("<runtime>")),
                },
                None => v.clone(),
            }),
            Task::BuildArray(n) => {
                let arr: Value = Value::Array(out.drain(out.len() - n..).collect());
                out.push(arr);
            }
            Task::BuildError => {
                let e = out.pop().expect("normalize: error payload missing");
                out.push(Value::Error(e.into()));
            }
            Task::BuildAbstract(a) => {
                let p = out.pop().expect("normalize: abstract payload missing");
                out.push(abstract_value::wrap(a.id, a.name.clone(), a.params.clone(), p));
            }
            Task::BuildMap(n) => {
                let mut pairs: Vec<(Value, Value)> = Vec::with_capacity(n);
                let mut it = out.drain(out.len() - n * 2..);
                while let (Some(k), Some(v)) = (it.next(), it.next()) {
                    pairs.push((k, v));
                }
                drop(it);
                out.push(Value::Map(pairs.into_iter().collect()));
            }
            Task::BuildEntries(n) => {
                let mut entries: Vec<Value> = Vec::with_capacity(n);
                let mut it = out.drain(out.len() - n * 2..);
                while let (Some(k), Some(v)) = (it.next(), it.next()) {
                    entries.push(Value::Array([k, v].into_iter().collect()));
                }
                drop(it);
                entries.sort();
                out.push(Value::Array(entries.into_iter().collect()));
            }
        }
    }
    out.pop().expect("normalize: empty result stack")
}

/// `text` with each compiler-minted run-id name numbered by first sight in
/// `seen` instead, or `None` where it names none. When `keep` is false,
/// unseen names share the next number without mutating `seen`
/// ([`Naming::Blank`]).
fn rewrite_run_names(
    text: &str,
    seen: &mut Vec<CompactString>,
    keep: bool,
) -> Option<String> {
    scan_run_ids(text, false).next()?;
    let (mut out, mut last) = (String::with_capacity(text.len()), 0);
    for (i, head, end) in scan_run_ids(text, false) {
        let n = sight(seen, CompactString::new(&text[i..end]), keep);
        out.push_str(&text[last..i]);
        out.push_str(&text[i..head]);
        out.push_str(&format_compact!(
            "{}{n}",
            if text.as_bytes()[i] == b'\'' { "cell" } else { "" }
        ));
        last = end;
    }
    out.push_str(&text[last..]);
    Some(out)
}

/// `text` with each compiler-minted run-id name numbered by first sight in
/// `ids`, or `None` when none appear.
pub(crate) fn normalize_text(text: &str, ids: &mut RunIds) -> Option<String> {
    rewrite_run_names(text, &mut ids.names, true)
}

/// `text` with each compiler-minted run-id name numbered by first sight in
/// the text instead, or `None` where it names none: a fresh cell (`'_` and
/// digits, as a type error prints an unbound cell) and a compiler-minted
/// `#` name (a lowering's `#seq*`/`#seam`/`#proto` name, a long minted id,
/// `<abstract#N>`, or a place-named block scope).
pub fn fresh_cells(text: &str) -> Option<String> {
    rewrite_run_names(text, &mut Vec::new(), true)
}

/// Lowering and scope prefixes the compiler mints under `#`.
const LOWERING_PREFIXES: &[&str] = &["seq", "seam", "proto"];
const SCOPE_PREFIXES: &[&str] = &["do", "fn", "sel", "ca", "impl", "trait"];

/// Minimum digit count for an arbitrary `#<lowercase><digits>` token in a
/// trace string to count as a minted id (`ExprId` starts at `1 << 62`,
/// 19 digits; short tokens like hex colors `#ff0000` are untouched).
const MINTED_ID_MIN_DIGITS: usize = 10;

/// Where `s` names a compiler-minted id: `(start, digits_start, end)`.
///
/// With `diag == true` (compiler diagnostics only), matches any `'_<digits>`,
/// `#<lowercase>*<digits>` (including `<abstract#12>`, `#do123`, `#fn45`,
/// `#seqpc12`) and place-named scopes (`#do3.5.1~9fa2`).
///
/// With `diag == false` (runtime trace strings and captured stdout), matches
/// only compiler-minted forms so user text (`"item #1"`, `"#ff0000"`,
/// `{"#1" => 10}`) is preserved untouched.
pub(crate) fn scan_run_ids(
    s: &str,
    diag: bool,
) -> impl Iterator<Item = (usize, usize, usize)> + '_ {
    let b = s.as_bytes();
    let mut at = 0;
    std::iter::from_fn(move || {
        loop {
            let i = at + b[at..].iter().position(|c| matches!(c, b'\'' | b'#'))?;
            at = i + 1;
            if b[i] == b'\'' {
                if b.get(i + 1) != Some(&b'_') {
                    continue;
                }
                let head = i + 2;
                let digits = b[head..].iter().take_while(|c| c.is_ascii_digit()).count();
                if digits > 0 {
                    at = head + digits;
                    return Some((i, head, at));
                }
                continue;
            }
            let prefix_len =
                b[i + 1..].iter().take_while(|c| c.is_ascii_lowercase()).count();
            let head = i + 1 + prefix_len;
            let digits = b[head..].iter().take_while(|c| c.is_ascii_digit()).count();
            if digits == 0 {
                continue;
            }
            let mut end = head + digits;
            let mut has_place = false;
            while b.get(end) == Some(&b'.')
                && b.get(end + 1).is_some_and(u8::is_ascii_digit)
            {
                has_place = true;
                end += 2;
                while b.get(end).is_some_and(u8::is_ascii_digit) {
                    end += 1;
                }
            }
            let mut has_tag = false;
            if b.get(end) == Some(&b'~')
                && b.get(end + 1).is_some_and(u8::is_ascii_hexdigit)
            {
                has_tag = true;
                end += 2;
                while b.get(end).is_some_and(u8::is_ascii_hexdigit) {
                    end += 1;
                }
            }
            if diag {
                at = end;
                return Some((i, head, at));
            }
            let prefix = &s[i + 1..head];
            let is_abstract = prefix.is_empty()
                && !has_place
                && !has_tag
                && s[..i].ends_with("<abstract")
                && b.get(end) == Some(&b'>');
            let is_lowering = !prefix.is_empty()
                && !has_place
                && !has_tag
                && (digits >= MINTED_ID_MIN_DIGITS
                    || LOWERING_PREFIXES.iter().any(|p| prefix.starts_with(p)));
            let is_place_scope = has_place && has_tag && SCOPE_PREFIXES.contains(&prefix);
            if is_abstract || is_lowering || is_place_scope {
                at = end;
                return Some((i, head, at));
            }
        }
    })
}

/// The index of `x` in `seen`; one it does not hold takes the next, and is
/// held there where `keep`.
fn sight<T: PartialEq>(seen: &mut Vec<T>, x: T, keep: bool) -> usize {
    let i = seen.iter().position(|s| *s == x).unwrap_or(seen.len());
    if keep && i == seen.len() {
        seen.push(x)
    }
    i
}

/// What [`rewrite`] rewrites: a lambda, a reference, a handle or a string
/// naming a compiler-minted run id.
fn run_id(v: &Value) -> bool {
    match v {
        Value::String(t) => scan_run_ids(t, false).next().is_some(),
        v => {
            reference::cell(v).is_some()
                || matches!(v, Value::Abstract(_)) && rep::marker_kind(v).is_none()
        }
    }
}

/// Whether `leaf` holds of a value anywhere in `v`.
fn holds(v: &Value, leaf: impl Fn(&Value) -> bool) -> bool {
    let mut work: Vec<&Value> = vec![v];
    while let Some(v) = work.pop() {
        match v {
            Value::Array(a) => work.extend(a.iter()),
            Value::Error(e) => work.push(e),
            Value::Map(m) => m.into_iter().for_each(|(k, v)| work.extend([k, v])),
            v if let Some(a) = abstract_value::get(v) => work.push(&a.payload),
            v => {
                if leaf(v) {
                    return true;
                }
            }
        }
    }
    false
}

/// Equality as a program can observe it: `Value`'s own, except that a
/// float compares by its bits (NaN canonical), so `-0.0` is not `0.0`,
/// and a decimal by mantissa and scale. Iterative: value nesting depth is
/// program-controlled.
pub fn same(a: &Value, b: &Value) -> bool {
    let mut work = vec![(a, b)];
    while let Some((a, b)) = work.pop() {
        let equal = match (a, b) {
            (Value::F64(x), Value::F64(y)) => {
                x.is_nan() && y.is_nan() || x.to_bits() == y.to_bits()
            }
            (Value::F32(x), Value::F32(y)) => {
                x.is_nan() && y.is_nan() || x.to_bits() == y.to_bits()
            }
            (Value::Decimal(x), Value::Decimal(y)) => {
                x.mantissa() == y.mantissa() && x.scale() == y.scale()
            }
            (Value::Array(x), Value::Array(y)) => {
                work.extend(x.iter().zip(y.iter()));
                x.len() == y.len()
            }
            (Value::Map(x), Value::Map(y)) => {
                for ((xk, xv), (yk, yv)) in x.into_iter().zip(y.into_iter()) {
                    work.push((xk, yk));
                    work.push((xv, yv));
                }
                x.len() == y.len()
            }
            (Value::Error(x), Value::Error(y)) => {
                work.push((&**x, &**y));
                true
            }
            (a, b)
                if let (Some(x), Some(y)) =
                    (abstract_value::get(a), abstract_value::get(b)) =>
            {
                work.push((&x.payload, &y.payload));
                x.id == y.id
            }
            (a, b) => a == b,
        };
        if !equal {
            return false;
        }
    }
    true
}

impl Epoch {
    /// The cycle a segment's offsets count from: its first event's.
    pub fn anchor(seg: &TraceSegment) -> Option<u64> {
        match seg.events.first()? {
            TraceEvent::Compiled { cycle, .. } | TraceEvent::Updated { cycle, .. } => {
                Some(*cycle)
            }
        }
    }

    /// Project a runtime segment onto the watched expr: anchor at the
    /// segment's first event, keep `Updated(eid)` values, normalized
    /// ([`normalize`], numbering run identities in `ids`).
    fn from_segment(seg: &TraceSegment, eid: ExprId, ids: &mut RunIds) -> Self {
        let anchor = Self::anchor(seg).unwrap_or(0);
        let events = seg
            .events
            .iter()
            .filter_map(|e| match e {
                TraceEvent::Updated { cycle, id, value } if *id == eid => {
                    Some(((*cycle - anchor) as u32, normalize(value, ids)))
                }
                TraceEvent::Updated { .. } | TraceEvent::Compiled { .. } => None,
            })
            .collect();
        Epoch { events, capped: seg.capped_cycles || seg.capped_events }
    }
}

/// A captured print-family call: its epoch, its cycle's offset from the
/// epoch's anchor (the first event, or in an epoch without one its
/// first printing cycle) and the text it wrote.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Printed {
    pub epoch: u32,
    pub offset: i64,
    pub text: String,
}

impl fmt::Display for Printed {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}+{}:{}", self.epoch, self.offset, self.text.escape_debug())
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Trace {
    pub epochs: Vec<Epoch>,
    /// The run's captured print-family calls (every tier except `Excluded`),
    /// sorted: within one cycle the order is the evaluation's (forked branches
    /// print as they run), so a cycle's calls are a multiset.
    pub stdout: Vec<Printed>,
    /// The code the program asked `sys::exit` to end with.
    pub exit: Option<i32>,
}

impl Trace {
    pub fn from_segments(segs: &[TraceSegment], eid: ExprId) -> Self {
        Self::from_segments_with_ids(segs, eid, &mut RunIds::default())
    }

    pub(crate) fn from_segments_with_ids(
        segs: &[TraceSegment],
        eid: ExprId,
        ids: &mut RunIds,
    ) -> Self {
        Trace {
            epochs: segs.iter().map(|s| Epoch::from_segment(s, eid, ids)).collect(),
            stdout: Vec::new(),
            exit: None,
        }
    }

    /// Project recycle-route segments onto `eid`, every mounted callable's
    /// public `ExprId`, and captured answered-call replies, normalizing run
    /// identities through `ids`.
    pub(crate) fn from_recycle_segments(
        segs: &[TraceSegment],
        eid: ExprId,
        cb_exprs: &[ExprId],
        answers: &[Vec<(usize, Value)>],
        ids: &mut RunIds,
    ) -> Self {
        let epochs = segs
            .iter()
            .enumerate()
            .map(|(idx, seg)| {
                let anchor = Epoch::anchor(seg).unwrap_or(0);
                let mut events = Vec::new();
                for e in seg.events.iter() {
                    let TraceEvent::Updated { cycle, id, value } = e else {
                        continue;
                    };
                    if *id == eid {
                        events.push(((*cycle - anchor) as u32, normalize(value, ids)));
                    } else if let Some(k) = cb_exprs.iter().position(|x| x == id) {
                        let tagged = Value::Array(ValArray::from_iter_exact(
                            [
                                Value::String(literal!("cb")),
                                Value::I64(k as i64),
                                normalize(value, ids),
                            ]
                            .into_iter(),
                        ));
                        events.push(((*cycle - anchor) as u32, tagged));
                    }
                }
                if let Some(ans) = answers.get(idx) {
                    for (k, v) in ans {
                        let tagged = Value::Array(ValArray::from_iter_exact(
                            [
                                Value::String(literal!("ans")),
                                Value::I64(*k as i64),
                                normalize(v, ids),
                            ]
                            .into_iter(),
                        ));
                        events.push((u32::MAX, tagged));
                    }
                }
                Epoch { events, capped: seg.capped_cycles || seg.capped_events }
            })
            .collect();
        Trace { epochs, stdout: Vec::new(), exit: None }
    }

    /// Equality as a program could tell: every epoch's cap, offsets and
    /// values ([`same`]), and the output.
    pub fn agrees_with(&self, other: &Trace) -> bool {
        self.epochs.len() == other.epochs.len()
            && self.epochs.iter().zip(&other.epochs).all(|(a, b)| {
                a.capped == b.capped
                    && a.events.len() == b.events.len()
                    && a.events
                        .iter()
                        .zip(&b.events)
                        .all(|((ao, av), (bo, bv))| ao == bo && same(av, bv))
            })
            && self.stdout == other.stdout
            && self.exit == other.exit
    }

    /// Per-epoch FINAL value: the last event's value, `None` for a
    /// quiet epoch.
    pub fn final_values(&self) -> Vec<Option<&Value>> {
        self.epochs.iter().map(|e| e.events.last().map(|(_, v)| v)).collect()
    }

    /// Agreement for value-deterministic async programs
    /// (`OracleTier::FinalValues`): per-epoch settled values must agree;
    /// intra-epoch pacing may differ. Any cap on either side falls back
    /// to exact agreement, since a capped epoch never settled.
    pub fn agrees_final(&self, other: &Trace) -> bool {
        if self.epochs.iter().chain(other.epochs.iter()).any(|e| e.capped) {
            return self.agrees_with(other);
        }
        self.epochs.len() == other.epochs.len()
            && self.final_values().iter().zip(other.final_values()).all(|(a, b)| {
                match (a, b) {
                    (Some(a), Some(b)) => same(a, b),
                    (a, b) => a.is_none() && b.is_none(),
                }
            })
            && self.exit == other.exit
            && self.prints() == other.prints()
    }

    /// Each epoch's printed texts, as a set: where values compare final,
    /// neither a print's offset nor how often it fired is contractual (a
    /// print over a collection of async replies fires once per cycle
    /// the replies land in).
    fn prints(&self) -> Vec<(u32, &str)> {
        let mut p: Vec<(u32, &str)> =
            self.stdout.iter().map(|l| (l.epoch, l.text.as_str())).collect();
        p.sort();
        p.dedup();
        p
    }

    /// [`Self::first_difference`] at final strength: the bucket key for
    /// final-tier divergences is the epoch index of the first final
    /// mismatch, since the exact `TraceDiff` is pacing-sensitive.
    pub fn first_final_difference(&self, other: &Trace) -> Option<TraceDiff> {
        if self.epochs.iter().chain(other.epochs.iter()).any(|e| e.capped) {
            return self.first_difference(other);
        }
        if self.epochs.len() != other.epochs.len() {
            return Some(TraceDiff::EpochCount);
        }
        self.final_values()
            .iter()
            .zip(other.final_values().iter())
            .position(|(a, b)| match (a, b) {
                (Some(a), Some(b)) => !same(a, b),
                (a, b) => a.is_some() || b.is_some(),
            })
            .map(TraceDiff::FinalValue)
            .or((self.prints() != other.prints()).then_some(TraceDiff::Stdout))
            .or((self.exit != other.exit).then_some(TraceDiff::Exit))
    }

    /// Classify the first difference, `self` = the node-walk reference,
    /// `other` = the JIT under test. `None` when the traces agree.
    pub fn first_difference(&self, other: &Trace) -> Option<TraceDiff> {
        for (a, b) in self.epochs.iter().zip(other.epochs.iter()) {
            if a.capped != b.capped {
                return Some(TraceDiff::CapMismatch);
            }
            for ((ao, av), (bo, bv)) in a.events.iter().zip(b.events.iter()) {
                if !same(av, bv) {
                    return Some(TraceDiff::ValueMismatch);
                }
                if ao != bo {
                    return Some(TraceDiff::Pacing);
                }
            }
            if a.events.len() > b.events.len() {
                return Some(TraceDiff::MissingFire);
            }
            if a.events.len() < b.events.len() {
                return Some(TraceDiff::ExtraFire);
            }
        }
        if self.epochs.len() != other.epochs.len() {
            return Some(TraceDiff::EpochCount);
        }
        if self.stdout != other.stdout {
            return Some(TraceDiff::Stdout);
        }
        if self.exit != other.exit {
            return Some(TraceDiff::Exit);
        }
        None
    }
}

/// What the JIT did wrong, relative to the canonical node-walk. Part
/// of the divergence bucket key.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TraceDiff {
    /// Different number of epochs — a driver-level failure (an
    /// injection wait died in one mode), not a program semantics one.
    EpochCount,
    /// Same position in the history, different value.
    ValueMismatch,
    /// The JIT never produced a fire the node-walk did.
    MissingFire,
    /// The JIT produced a fire the node-walk never did.
    ExtraFire,
    /// Same values in the same order, at different cycle offsets.
    Pacing,
    /// One mode hit the trace budget where the other quiesced — a
    /// deterministic budget makes this a real firing divergence.
    CapMismatch,
    /// Final-tier only: the epoch whose SETTLED value differs (see
    /// [`Trace::first_final_difference`]).
    FinalValue(usize),
    /// Values and pacing agree but the captured print-family output
    /// differs.
    Stdout,
    /// Everything else agrees but the `sys::exit` codes differ.
    Exit,
}

#[cfg(test)]
#[path = "trace_test.rs"]
mod tests;
