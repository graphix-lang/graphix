#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use arcstr::ArcStr;
use bytes::Bytes;
use calamine::{Data, Reader, Sheets, open_workbook_auto_from_rs};
use chrono::{DateTime, NaiveDate, NaiveDateTime, NaiveTime, Utc};
use compact_str::format_compact;
use graphix_derive::builtin;
use netidx_derive::IntoValue;
use netidx_value::{ValArray, Value};
use poolshark::local::LPooled;
use quick_xml::events::{BytesStart, Event};
use std::{
    fmt,
    io::{BufReader, Cursor, Read, Seek},
    time::Duration,
};
use tokio::task;
use triomphe::Arc as TArc;
use zip::ZipArchive;

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum XlsError {
    XlsError(ArcStr),
}

impl XlsError {
    fn new(msg: impl fmt::Display) -> Self {
        Self::XlsError(format_compact!("{msg}").as_str().into())
    }
}

impl From<calamine::Error> for XlsError {
    fn from(e: calamine::Error) -> Self {
        Self::new(e)
    }
}

impl From<task::JoinError> for XlsError {
    fn from(e: task::JoinError) -> Self {
        Self::new(e)
    }
}

fn data_to_value(cell: &Data) -> Value {
    match cell {
        Data::Int(i) => Value::I64(*i),
        Data::Float(f) => Value::F64(*f),
        Data::String(s) => Value::String(ArcStr::from(s.as_str())),
        Data::Bool(b) => Value::Bool(*b),
        Data::DateTime(edt) if edt.is_duration() => duration_value(edt.as_f64() * 86400.),
        Data::DateTime(edt) => match edt.as_datetime() {
            Some(ndt) => Value::DateTime(TArc::new(ndt.and_utc())),
            None => Value::F64(edt.as_f64()),
        },
        Data::DateTimeIso(s) => match iso_datetime(s) {
            Some(dt) => Value::DateTime(TArc::new(dt)),
            None => Value::String(ArcStr::from(s.as_str())),
        },
        Data::DurationIso(s) => match iso_duration_secs(s) {
            Some(secs) => duration_value(secs),
            None => Value::String(ArcStr::from(s.as_str())),
        },
        Data::Empty => Value::Null,
        Data::Error(e) => Value::String(ArcStr::from(format!("{e:?}").as_str())),
    }
}

/// An ISO 8601 date-time cell as an instant: with an offset, else local
/// time read as UTC (fractional seconds optional), else a date alone at
/// midnight UTC.
fn iso_datetime(s: &str) -> Option<DateTime<Utc>> {
    DateTime::parse_from_rfc3339(s)
        .map(|dt| dt.with_timezone(&Utc))
        .or_else(|_| {
            NaiveDateTime::parse_from_str(s, "%Y-%m-%dT%H:%M:%S%.f").map(|t| t.and_utc())
        })
        .or_else(|_| {
            NaiveDate::parse_from_str(s, "%Y-%m-%d")
                .map(|d| d.and_time(NaiveTime::MIN).and_utc())
        })
        .ok()
}

/// `secs` seconds as a duration, or as an f64 where no duration holds
/// them (a negative or non-finite count).
fn duration_value(secs: f64) -> Value {
    match Duration::try_from_secs_f64(secs) {
        Ok(d) => Value::Duration(TArc::new(d)),
        Err(_) => Value::F64(secs),
    }
}

/// The seconds an ISO 8601 duration of days, hours, minutes and seconds
/// names (`PT36H00M00S`, `-P1DT2H`), as ods writes a time value; `None`
/// for any other form.
fn iso_duration_secs(s: &str) -> Option<f64> {
    let (sign, s) = match s.strip_prefix('-') {
        Some(s) => (-1., s),
        None => (1., s),
    };
    let s = s.strip_prefix('P')?;
    let (date, time) = s.split_once('T').unwrap_or((s, ""));
    let mut secs = 0.;
    for (part, units) in
        [(date, &[('D', 86400.)][..]), (time, &[('H', 3600.), ('M', 60.), ('S', 1.)][..])]
    {
        let mut rest = part;
        for (unit, scale) in units {
            if let Some((n, r)) = rest.split_once(*unit) {
                secs += n.parse::<f64>().ok()? * scale;
                rest = r;
            }
        }
        if !rest.is_empty() {
            return None;
        }
    }
    Some(sign * secs)
}

/// The columns and rows calamine expands an ods table to at most.
const ODS_MAX_COLUMNS: u64 = 16_384;
const ODS_MAX_ROWS: u64 = 1_048_576;

/// What calamine builds of one ods table: every row element out to its
/// last value, then the area the values span with repeats expanded.
#[derive(Default)]
struct OdsTable {
    row: u64,
    pushed: u64,
    first_row: Option<u64>,
    row_end: u64,
    col_min: u64,
    col_end: u64,
}

/// One row element's values: the first column holding one and the column
/// after the last.
struct OdsRow {
    repeats: u64,
    col: u64,
    first: Option<u64>,
    end: u64,
}

/// The attributes calamine reads a self-closing cell's value or formula
/// from: a cell carrying any of them holds a value (a value type alone
/// makes an empty string).
const ODS_VALUE_ATTRIBUTES: [&[u8]; 7] = [
    b"office:value",
    b"office:string-value",
    b"office:date-value",
    b"office:time-value",
    b"office:boolean-value",
    b"office:value-type",
    b"table:formula",
];

fn ods_count(e: &BytesStart, name: &[u8]) -> Result<u64, String> {
    match e.try_get_attribute(name).map_err(|e| e.to_string())? {
        None => Ok(1),
        Some(a) => std::str::from_utf8(&a.value)
            .ok()
            .and_then(|s| s.parse().ok())
            .ok_or_else(|| "malformed repeat count in an ods table".into()),
    }
}

/// calamine reads every table of an ods file densely when the workbook
/// opens, so a few kilobytes of repeat counts can ask it for any amount of
/// memory. Refuse a file whose tables together expand past `MAX_CELLS`
/// before calamine builds them; a zip that is no ods passes.
fn check_ods<RS: Read + Seek>(zip: &mut ZipArchive<RS>) -> Result<(), String> {
    let Ok(content) = zip.by_name("content.xml") else { return Ok(()) };
    let mut reader = quick_xml::Reader::from_reader(BufReader::new(content));
    let (mut buf, mut skip): (LPooled<Vec<u8>>, LPooled<Vec<u8>>) =
        (LPooled::take(), LPooled::take());
    let mut table: Option<OdsTable> = None;
    let mut row: Option<OdsRow> = None;
    let mut done: u64 = 0;
    loop {
        let event = reader.read_event_into(&mut buf).map_err(|e| e.to_string())?;
        let (e, empty) = match &event {
            Event::Eof => return Ok(()),
            Event::Start(e) => (e, false),
            Event::Empty(e) => (e, true),
            Event::End(e) if e.name().as_ref() == b"table:table-row" => {
                if let Some(t) = &mut table {
                    t.end_row(row.take());
                    if done.saturating_add(t.cells()) > MAX_CELLS as u64 {
                        return Err(format!(
                            "the ods tables span over {MAX_CELLS} cells"
                        ));
                    }
                }
                buf.clear();
                continue;
            }
            Event::End(e) if e.name().as_ref() == b"table:table" => {
                if let Some(t) = table.take() {
                    done = done.saturating_add(t.cells());
                }
                buf.clear();
                continue;
            }
            _ => {
                buf.clear();
                continue;
            }
        };
        match e.name().as_ref() {
            b"table:table" if !empty && table.is_none() => {
                table = Some(OdsTable::default())
            }
            b"table:table-row" if let Some(t) = &mut table => {
                let r = OdsRow {
                    repeats: ods_count(e, b"table:number-rows-repeated")?,
                    col: 0,
                    first: None,
                    end: 0,
                };
                if empty {
                    t.end_row(Some(r));
                } else {
                    row = Some(r);
                }
            }
            b"table:table-cell" | b"table:covered-table-cell" => {
                if let Some(r) = &mut row {
                    let repeats = ods_count(e, b"table:number-columns-repeated")?;
                    let valued = !empty
                        || ODS_VALUE_ATTRIBUTES.iter().any(|name| {
                            e.try_get_attribute(name).ok().flatten().is_some()
                        });
                    if valued {
                        r.first.get_or_insert(r.col);
                        r.end = r.col.saturating_add(repeats).min(ODS_MAX_COLUMNS);
                    }
                    r.col = r.col.saturating_add(repeats);
                }
                if !empty {
                    reader
                        .read_to_end_into(e.name(), &mut skip)
                        .map_err(|e| e.to_string())?;
                    skip.clear();
                }
            }
            _ => (),
        }
        buf.clear();
    }
}

impl OdsTable {
    fn end_row(&mut self, row: Option<OdsRow>) {
        let Some(r) = row else { return };
        let repeats = r.repeats.min(ODS_MAX_ROWS.saturating_sub(self.row));
        if let Some(first) = r.first {
            self.pushed = self.pushed.saturating_add(r.end);
            if self.first_row.is_none() {
                self.first_row = Some(self.row);
                self.col_min = first;
            }
            self.col_min = self.col_min.min(first);
            self.col_end = self.col_end.max(r.end);
            self.row_end = self.row + repeats;
        }
        self.row += repeats;
    }

    /// The cells calamine holds for the table at most: its rows as pushed,
    /// or the range built from them.
    fn cells(&self) -> u64 {
        let rows = self.first_row.map_or(0, |f| self.row_end - f);
        let area = rows.saturating_mul(self.col_end.saturating_sub(self.col_min));
        self.pushed.max(area)
    }
}

/// Whether a zip entry is the one calamine reads as `path`, which it looks
/// up ignoring ascii case and the separator.
fn is_zip_path(name: &str, path: &str) -> bool {
    name.len() == path.len()
        && name
            .bytes()
            .zip(path.bytes())
            .all(|(n, p)| n.eq_ignore_ascii_case(&p) || (n == b'\\' && p == b'/'))
}

/// The `uniqueCount` calamine reads off an `sst` element: the first
/// attribute so named, written as digits, and none past a malformed one.
fn sst_unique_count(e: &BytesStart) -> Option<u64> {
    for a in e.attributes() {
        let a = a.ok()?;
        if a.key.as_ref() == b"uniqueCount" {
            return std::str::from_utf8(&a.value).ok()?.parse().ok();
        }
    }
    None
}

/// calamine's xlsx open reserves room for as many shared strings as the
/// `sst` element declares, and builds a string for each `si` element it
/// meets, before any cell bound applies; an allocation that cannot be met
/// aborts the process. It meets them nested in a string or another element
/// and past an end of the sst element inside a string, so every `si`
/// element after the sst element's start counts, up to where the reader
/// fails: refuse more of them than `MAX_CELLS`, and a count past them. A
/// zip without the part passes.
fn check_shared_strings<RS: Read + Seek>(zip: &mut ZipArchive<RS>) -> Result<(), String> {
    'parts: for i in 0..zip.len() {
        let Ok(part) = zip.by_index(i) else { continue };
        if !is_zip_path(part.name(), "xl/sharedStrings.xml") {
            continue;
        }
        let mut reader = quick_xml::Reader::from_reader(BufReader::new(part));
        let config = reader.config_mut();
        config.check_end_names = false;
        config.expand_empty_elements = true;
        let mut buf: LPooled<Vec<u8>> = LPooled::take();
        let declared = loop {
            match reader.read_event_into(&mut buf) {
                Ok(Event::Start(e)) if e.local_name().as_ref() == b"sst" => {
                    break sst_unique_count(&e);
                }
                Ok(Event::Eof) | Err(_) => continue 'parts,
                Ok(_) => buf.clear(),
            }
        };
        let mut held: u64 = 0;
        loop {
            buf.clear();
            match reader.read_event_into(&mut buf) {
                Ok(Event::Start(e)) if e.local_name().as_ref() == b"si" => {
                    held += 1;
                    if held > MAX_CELLS as u64 {
                        return Err(format!(
                            "the shared strings part holds over {MAX_CELLS} strings"
                        ));
                    }
                }
                Ok(Event::Eof) | Err(_) => break,
                Ok(_) => (),
            }
        }
        if let Some(declared) = declared
            && declared > held
        {
            return Err(format!(
                "the shared strings part declares {declared} strings and holds {held}"
            ));
        }
    }
    Ok(())
}

fn open<RS: Read + Seek + Clone>(rs: RS) -> Result<Sheets<RS>, XlsError> {
    if let Ok(mut zip) = ZipArchive::new(rs.clone())
        && let Err(e) = check_ods(&mut zip).and_then(|()| check_shared_strings(&mut zip))
    {
        return Err(XlsError::XlsError(e.into()));
    }
    Ok(open_workbook_auto_from_rs(rs)?)
}

fn parse_sheets<RS: Read + Seek + Clone>(rs: RS) -> Result<ValArray, XlsError> {
    let wb = open(rs)?;
    let names = wb.sheet_names();
    let mut vals: LPooled<Vec<Value>> =
        names.iter().map(|n| Value::String(ArcStr::from(n.as_str()))).collect();
    Ok(ValArray::from_iter_exact(vals.drain(..)))
}

/// The most cells a sheet reads as: its grid, padded out to A1. A cell
/// can sit anywhere whatever the file's size, so the grid is held to this.
const MAX_CELLS: usize = 1 << 24;

/// A sheet's cells by position, sparse.
type Cells = LPooled<Vec<(u32, u32, Value)>>;

fn parse_sheet<RS: Read + Seek + Clone>(
    rs: RS,
    sheet: &str,
) -> Result<ValArray, XlsError> {
    let mut wb = open(rs)?;
    let mut cells: Cells = LPooled::take();
    macro_rules! sparse {
        ($wb:expr) => {{
            let mut reader = $wb.worksheet_cells_reader(sheet).map_err(XlsError::new)?;
            loop {
                match reader.next_cell() {
                    Err(e) => return Err(XlsError::new(e)),
                    Ok(None) => break,
                    Ok(Some(_)) if cells.len() >= MAX_CELLS => {
                        return Err(XlsError::new(format_args!(
                            "the sheet has over {MAX_CELLS} cells"
                        )));
                    }
                    Ok(Some(c)) => {
                        let (row, col) = c.get_position();
                        let v = data_to_value(&Data::from(c.get_value().clone()));
                        cells.push((row, col, v));
                    }
                }
            }
        }};
    }
    match &mut wb {
        Sheets::Xlsx(wb) => sparse!(wb),
        Sheets::Xlsb(wb) => sparse!(wb),
        // xls and ods read their sheets whole when the workbook opens
        wb => {
            let range = wb.worksheet_range(sheet)?;
            let (r0, c0) = range.start().unwrap_or((0, 0));
            for (r, c, d) in range.cells() {
                cells.push((r0 + r as u32, c0 + c as u32, data_to_value(d)));
            }
        }
    }
    grid(cells)
}

/// `cells` as rows of values from A1, a cell not given null.
fn grid(mut cells: Cells) -> Result<ValArray, XlsError> {
    let rows = cells.iter().map(|(r, _, _)| *r as usize + 1).max().unwrap_or(0);
    let cols = cells.iter().map(|(_, c, _)| *c as usize + 1).max().unwrap_or(0);
    if rows.saturating_mul(cols) > MAX_CELLS {
        return Err(XlsError::new(format_args!(
            "the sheet spans {rows} rows by {cols} columns, over {MAX_CELLS} cells"
        )));
    }
    cells.sort_unstable_by_key(|(r, c, _)| (*r, *c));
    let mut cells = cells.drain(..).peekable();
    let mut out: LPooled<Vec<Value>> = LPooled::take();
    for r in 0..rows as u32 {
        let mut row: LPooled<Vec<Value>> = LPooled::take();
        row.resize(cols, Value::Null);
        while let Some((_, c, v)) = cells.next_if(|(cr, _, _)| *cr == r) {
            row[c as usize] = v;
        }
        out.push(Value::Array(ValArray::from_iter_exact(row.drain(..))));
    }
    Ok(ValArray::from_iter_exact(out.drain(..)))
}

#[builtin(cancel_safe = false)]
async fn xls_sheets(input: Bytes) -> Result<ValArray, XlsError> {
    task::spawn_blocking(move || parse_sheets(Cursor::new(input))).await?
}

#[builtin(cancel_safe = false)]
async fn xls_read(input: Bytes, sheet: ArcStr) -> Result<ValArray, XlsError> {
    // a parse holds its thread for its whole length: not a runtime worker's
    task::spawn_blocking(move || parse_sheet(Cursor::new(input), &sheet)).await?
}

graphix_derive::defpackage! {
    builtins => [
        xls_sheets,
        xls_read,
    ],
}

#[cfg(test)]
mod test;
