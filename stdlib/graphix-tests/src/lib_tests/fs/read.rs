use anyhow::Result;
use graphix_package_core::run_with_tempdir;
use netidx::subscriber::Value;
use tokio::fs;

run_with_tempdir! {
    name: test_read_all_basic,
    code: r#"sys::fs::read_all("{}")"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test.txt");
        let content = "Hello, World!";
        fs::write(&test_file, content).await?;
        test_file
    },
    expect: |v: Value| -> Result<()> {
        if let Value::String(s) = v {
            assert_eq!(&*s, "Hello, World!");
            Ok(())
        } else {
            panic!("expected String value, got: {v:?}")
        }
    }
}

run_with_tempdir! {
    name: test_read_all_nonexistent,
    code: r#"sys::fs::read_all("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("nonexistent.txt")
    },
    expect_error
}

run_with_tempdir! {
    name: test_read_all_utf8,
    code: r#"sys::fs::read_all("{}")"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("utf8.txt");
        let content = "Hello, 世界! 🦀";
        fs::write(&test_file, content).await?;
        test_file
    },
    expect: |v: Value| -> Result<()> {
        if let Value::String(s) = v {
            assert_eq!(&*s, "Hello, 世界! 🦀");
            Ok(())
        } else {
            panic!("expected String value, got: {v:?}")
        }
    }
}

run_with_tempdir! {
    name: test_read_all_bin_basic,
    code: r#"sys::fs::read_all_bin("{}")"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test.bin");
        let content = b"Binary data \x00\x01\x02\xff";
        fs::write(&test_file, content).await?;
        test_file
    },
    expect: |v: Value| -> Result<()> {
        if let Value::Bytes(b) = v {
            assert_eq!(b.as_ref(), b"Binary data \x00\x01\x02\xff");
            Ok(())
        } else {
            panic!("expected Bytes value, got: {v:?}")
        }
    }
}

run_with_tempdir! {
    name: test_read_all_bin_nonexistent,
    code: r#"sys::fs::read_all_bin("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("nonexistent.bin")
    },
    expect_error
}

// A mapped file's bytes are the file's contents.
run_with_tempdir! {
    name: test_mmap_basic,
    code: r#"sys::fs::mmap("{}")"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test.bin");
        fs::write(&test_file, b"Mapped data \x00\x01\x02\xff").await?;
        test_file
    },
    expect: |v: Value| -> Result<()> {
        if let Value::Bytes(b) = v {
            assert_eq!(b.as_ref(), b"Mapped data \x00\x01\x02\xff");
            Ok(())
        } else {
            panic!("expected Bytes value, got: {v:?}")
        }
    }
}

// A file of no bytes maps to no bytes, where the OS refuses to map none.
run_with_tempdir! {
    name: test_mmap_empty,
    code: r#"sys::fs::mmap("{}")"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("empty.bin");
        fs::write(&test_file, b"").await?;
        test_file
    },
    expect: |v: Value| -> Result<()> {
        if let Value::Bytes(b) = v {
            assert!(b.is_empty());
            Ok(())
        } else {
            panic!("expected Bytes value, got: {v:?}")
        }
    }
}

run_with_tempdir! {
    name: test_mmap_nonexistent,
    code: r#"sys::fs::mmap("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("nonexistent.bin")
    },
    expect_error
}

// Only a regular file maps.
run_with_tempdir! {
    name: test_mmap_directory,
    code: r#"sys::fs::mmap("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().to_path_buf()
    },
    expect_error
}

// Mapped bytes are bytes like any other: a cursor reads them as a
// stream, and a typed reader reads the stream.
run_with_tempdir! {
    name: test_mmap_reads_as_a_stream,
    code: r#"{{
        let c = sys::io::cursor(sys::fs::mmap("{}")$);
        let r: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(#batch: `All, c);
        select r {{ error as e => e, `Eof => never(), vs => vs }}
    }}"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("values.json");
        fs::write(&test_file, b"1 2 3\n").await?;
        test_file
    },
    expect: |v: Value| -> Result<()> {
        if let Value::Array(a) = &v
            && a.iter().eq([Value::I64(1), Value::I64(2), Value::I64(3)].iter())
        {
            Ok(())
        } else {
            panic!("expected [1, 2, 3], got: {v:?}")
        }
    }
}
