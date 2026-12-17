use super::*;
use std::io::Write;
use zip::{CompressionMethod, ZipWriter, write::SimpleFileOptions};

#[test]
fn xls_sparse_cells_span_the_full_bounding_box() {
    let bytes = Bytes::from_static(include_bytes!("../tests/data/sparse.xls"));
    assert_eq!(bytes.len(), 5632);
    let mut workbook = open(Cursor::new(bytes)).unwrap();
    assert_eq!(workbook.sheet_names(), &["S0"]);
    let range = workbook.worksheet_range("S0").unwrap();
    assert_eq!(range.get_size(), (256, 256));
    assert_eq!(range.cells().count(), 65536);
    assert_eq!(range.used_cells().count(), 2);
    assert_eq!(range.get_value((0, 0)), Some(&Data::Float(1.0)));
    assert_eq!(range.get_value((255, 255)), Some(&Data::Float(2.0)));
}

/// A zip of `files`, each a name and its contents, stored.
fn zip_of(files: &[(&str, &str)]) -> Bytes {
    let mut zip = ZipWriter::new(Cursor::new(Vec::new()));
    let opts = SimpleFileOptions::default().compression_method(CompressionMethod::Stored);
    for (name, contents) in files {
        zip.start_file(*name, opts).unwrap();
        zip.write_all(contents.as_bytes()).unwrap();
    }
    Bytes::from(zip.finish().unwrap().into_inner())
}

/// An ods workbook whose spreadsheet holds `tables`.
fn ods_of(tables: &str) -> Bytes {
    let content = format!(
        r#"<?xml version="1.0" encoding="UTF-8"?>
<office:document-content xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0" xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0"><office:body><office:spreadsheet>{tables}</office:spreadsheet></office:body></office:document-content>"#
    );
    zip_of(&[
        ("mimetype", "application/vnd.oasis.opendocument.spreadsheet"),
        (
            "META-INF/manifest.xml",
            r#"<?xml version="1.0" encoding="UTF-8"?>
<manifest:manifest xmlns:manifest="urn:oasis:names:tc:opendocument:xmlns:manifest:1.0"/>"#,
        ),
        ("content.xml", &content),
    ])
}

/// An ods workbook of one sheet `S` whose table holds `rows`.
fn ods(rows: &str) -> Bytes {
    ods_of(&format!(r#"<table:table table:name="S">{rows}</table:table>"#))
}

/// An xlsx workbook of one sheet `S` whose A1 is the shared string
/// `hi`, at `path` in a table that declares `unique` strings.
fn xlsx(path: &str, unique: &str) -> Bytes {
    xlsx_padded(path, Some(unique), "")
}

/// [`xlsx`] whose table declares `unique` strings, or no count, and
/// holds `inside` after its one string.
fn xlsx_padded(path: &str, unique: Option<&str>, inside: &str) -> Bytes {
    let unique = unique.map_or(String::new(), |u| format!(r#" uniqueCount="{u}""#));
    let sst = format!(
        r#"<?xml version="1.0" encoding="UTF-8"?><sst xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" count="1"{unique}><si><t>hi</t></si>{inside}</sst>"#
    );
    zip_of(&[
        (
            "[Content_Types].xml",
            r#"<?xml version="1.0" encoding="UTF-8"?><Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/><Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/><Override PartName="/xl/sharedStrings.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sharedStrings+xml"/></Types>"#,
        ),
        (
            "_rels/.rels",
            r#"<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>"#,
        ),
        (
            "xl/workbook.xml",
            r#"<?xml version="1.0" encoding="UTF-8"?><workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets><sheet name="S" sheetId="1" r:id="rId1"/></sheets></workbook>"#,
        ),
        (
            "xl/_rels/workbook.xml.rels",
            r#"<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/><Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/sharedStrings" Target="sharedStrings.xml"/></Relationships>"#,
        ),
        (path, &sst),
        (
            "xl/worksheets/sheet1.xml",
            r#"<?xml version="1.0" encoding="UTF-8"?><worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData><row r="1"><c r="A1" t="s"><v>0</v></c></row></sheetData></worksheet>"#,
        ),
    ])
}

/// An ods date cell reads as a datetime whether it holds a date
/// alone, a date-time, or fractional seconds.
#[test]
fn ods_date_cells_read_as_datetimes() {
    let cells: String = ["2020-01-01", "2020-01-01T10:00:00", "2020-01-01T10:00:00.5"]
        .iter()
        .map(|d| {
            format!(
                r#"<table:table-cell office:value-type="date" office:date-value="{d}"><text:p>x</text:p></table:table-cell>"#
            )
        })
        .collect();
    let v = parse_sheet(
        Cursor::new(ods(&format!("<table:table-row>{cells}</table:table-row>"))),
        "S",
    )
    .unwrap();
    let at = |h, ms| {
        let d = NaiveDate::from_ymd_opt(2020, 1, 1).unwrap();
        Value::DateTime(TArc::new(d.and_hms_milli_opt(h, 0, 0, ms).unwrap().and_utc()))
    };
    let row = ValArray::from([at(0, 0), at(10, 0), at(10, 500)]);
    assert_eq!(v, ValArray::from([Value::Array(row)]));
}

#[test]
fn xlsx_reads_shared_strings() {
    let v = parse_sheet(Cursor::new(xlsx("xl/sharedStrings.xml", "1")), "S").unwrap();
    let hi = Value::String(arcstr::literal!("hi"));
    assert_eq!(v, ValArray::from([Value::Array(ValArray::from([hi]))]));
}

/// A shared strings table declaring more strings than its bytes could
/// hold, under every name calamine finds it by: calamine would reserve
/// room for them all and abort.
#[test]
fn xlsx_refuses_an_overstated_string_count() {
    for path in ["xl/sharedStrings.xml", "XL/SHAREDSTRINGS.XML", "xl\\sharedStrings.xml"]
    {
        let bytes = xlsx(path, "100000000000");
        for v in [
            parse_sheets(Cursor::new(bytes.clone())),
            parse_sheet(Cursor::new(bytes.clone()), "S"),
        ] {
            let Err(XlsError::XlsError(e)) = v else {
                panic!("{path}: expected XlsError, got {v:?}")
            };
            assert!(e.contains("declares 100000000000 strings"), "{e}");
        }
    }
}

/// A count past the table's strings is refused however many bytes pad
/// the table: whitespace inflates the bytes, not the strings.
#[test]
fn xlsx_refuses_a_count_its_padding_would_cover() {
    let v = parse_sheet(
        Cursor::new(xlsx_padded("xl/sharedStrings.xml", Some("1000"), &" ".repeat(4096))),
        "S",
    );
    let Err(XlsError::XlsError(e)) = v else { panic!("expected XlsError, got {v:?}") };
    assert!(e.contains("declares 1000 strings and holds 1"), "{e}");
}

/// More strings than `MAX_CELLS` are refused whether the table declares
/// a count or not, and wherever they sit: calamine builds one for each
/// string element it meets, nested in a string or another element, and
/// past an end of the sst element inside a string.
#[test]
fn xlsx_refuses_more_strings_than_the_cell_bound() {
    let many = "<si/>".repeat(MAX_CELLS);
    for (unique, inside) in [
        (None, many.clone()),
        (Some("many"), many.clone()),
        (Some("1"), format!("<si>{many}</si>")),
        (Some("1"), format!("<x>{many}</x>")),
        (Some("1"), format!("<si></sst></si>{many}")),
    ] {
        let case = format!("{unique:?} {}..", &inside[..15]);
        let bytes = xlsx_padded("xl/sharedStrings.xml", unique, &inside);
        let v = parse_sheets(Cursor::new(bytes));
        let Err(XlsError::XlsError(e)) = v else {
            panic!("{case}: expected XlsError, got {v:?}")
        };
        assert!(e.contains(&format!("holds over {MAX_CELLS} strings")), "{case}: {e}");
    }
}

/// Two tables each under the bound whose sum is over it: calamine
/// holds every table of the workbook at once.
#[test]
fn ods_bounds_the_tables_together() {
    let table = |name: &str| {
        format!(
            r#"<table:table table:name="{name}"><table:table-row>{ONE}</table:table-row><table:table-row table:number-rows-repeated="2999"><table:table-cell table:number-columns-repeated="2999"/>{ONE}</table:table-row></table:table>"#
        )
    };
    let one = ods_of(&table("A"));
    let Ok(names) = parse_sheets(Cursor::new(one)) else {
        panic!("one table is under the bound")
    };
    assert_eq!(&names[..], &[Value::String(arcstr::literal!("A"))]);
    let two = ods_of(&format!("{}{}", table("A"), table("B")));
    let v = parse_sheets(Cursor::new(two));
    let Err(XlsError::XlsError(e)) = v else { panic!("expected XlsError, got {v:?}") };
    assert!(e.contains("ods tables span"), "{e}");
}

const ONE: &str = r#"<table:table-cell office:value-type="float" office:value="1"><text:p>1</text:p></table:table-cell>"#;

#[test]
fn ods_reads_padded_to_a1() {
    let row = format!(
        r#"<table:table-row><table:table-cell table:number-columns-repeated="2"/>{ONE}</table:table-row>"#
    );
    let v = parse_sheet(Cursor::new(ods(&row)), "S").unwrap();
    let null = || Value::Null;
    let want =
        ValArray::from([Value::Array(ValArray::from([null(), null(), Value::F64(1.)]))]);
    assert_eq!(v, want);
}

/// Row elements that each reach the last column: calamine would hold
/// every one out to it before any range is built.
#[test]
fn ods_refuses_many_far_rows() {
    let row = format!(
        r#"<table:table-row><table:table-cell table:number-columns-repeated="16383"/>{ONE}</table:table-row>"#
    );
    let bytes = ods(&row.repeat(2000));
    for v in
        [parse_sheets(Cursor::new(bytes.clone())), parse_sheet(Cursor::new(bytes), "S")]
    {
        let Err(XlsError::XlsError(e)) = v else {
            panic!("expected XlsError, got {v:?}")
        };
        assert!(e.contains("ods tables span"), "{e}");
    }
}

/// The far rows again, each ending in a self-closing cell that holds a
/// value by one attribute calamine reads, without a value type.
#[test]
fn ods_refuses_far_rows_valued_by_any_attribute() {
    for value in [
        r#"office:value="1""#,
        r#"office:string-value="a""#,
        r#"office:date-value="2020-01-01""#,
        r#"office:time-value="PT1H""#,
        r#"office:boolean-value="true""#,
        r#"table:formula="of:=1""#,
    ] {
        let row = format!(
            r#"<table:table-row><table:table-cell table:number-columns-repeated="16383"/><table:table-cell {value}/></table:table-row>"#
        );
        let v = parse_sheets(Cursor::new(ods(&row.repeat(2000))));
        let Err(XlsError::XlsError(e)) = v else {
            panic!("{value}: expected XlsError, got {v:?}")
        };
        assert!(e.contains("ods tables span"), "{value}: {e}");
    }
}

/// A value at A1 and one far below and right: calamine would build the
/// whole area between them, repeats expanded.
#[test]
fn ods_refuses_a_far_corner() {
    let rows = format!(
        r#"<table:table-row>{ONE}</table:table-row><table:table-row table:number-rows-repeated="5000"><table:table-cell table:number-columns-repeated="16383"/>{ONE}</table:table-row>"#
    );
    let v = parse_sheets(Cursor::new(ods(&rows)));
    let Err(XlsError::XlsError(e)) = v else { panic!("expected XlsError, got {v:?}") };
    assert!(e.contains("ods tables span"), "{e}");
}

/// A table or row inside a cell, which calamine skips, counts for
/// nothing: the far rows around it are still refused (small-pkgs-01).
#[test]
fn ods_counts_no_table_inside_a_cell() {
    let nested = r#"<table:table-cell office:value-type="string"><table:table/><table:table-row></table:table-row><text:p>x</text:p></table:table-cell>"#;
    let row = format!(
        r#"<table:table-row>{nested}<table:table-cell table:number-columns-repeated="16382"/>{ONE}</table:table-row>"#
    );
    let v = parse_sheets(Cursor::new(ods(&row.repeat(2000))));
    let Err(XlsError::XlsError(e)) = v else { panic!("expected XlsError, got {v:?}") };
    assert!(e.contains("ods tables span"), "{e}");
}

/// A duration-formatted cell is a duration, an ods time value too; a
/// date cell stays a datetime (small-pkgs-04).
#[test]
fn duration_cells_read_as_durations() {
    use calamine::{ExcelDateTime, ExcelDateTimeType};
    let hours = |h: u64| Value::Duration(TArc::new(Duration::from_secs(h * 3600)));
    let dur = ExcelDateTime::new(1.5, ExcelDateTimeType::TimeDelta, false);
    assert_eq!(data_to_value(&Data::DateTime(dur)), hours(36));
    let iso = Data::DurationIso("PT36H00M00S".into());
    assert_eq!(data_to_value(&iso), hours(36));
    let neg = Data::DurationIso("-P1DT2H".into());
    assert_eq!(data_to_value(&neg), Value::F64(-26. * 3600.));
    let date = ExcelDateTime::new(45943.5, ExcelDateTimeType::DateTime, false);
    let Value::DateTime(dt) = data_to_value(&Data::DateTime(date)) else {
        panic!("a date cell is a datetime")
    };
    assert_eq!(dt.to_rfc3339(), "2025-10-13T12:00:00+00:00");
}
