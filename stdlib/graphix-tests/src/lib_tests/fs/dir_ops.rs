use graphix_package_core::run_with_tempdir;
use tokio::fs;

run_with_tempdir! {
    name: test_create_dir_basic,
    code: r#"sys::fs::create_dir("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("newdir")
    },
    verify: |temp_dir| {
        let test_dir = temp_dir.path().join("newdir");
        assert!(test_dir.exists());
        assert!(test_dir.is_dir());
    }
}

run_with_tempdir! {
    name: test_create_dir_already_exists,
    code: r#"sys::fs::create_dir("{}")"#,
    setup: |temp_dir| {
        let test_dir = temp_dir.path().join("existing");
        fs::create_dir(&test_dir).await?;
        test_dir
    },
    expect_error
}

run_with_tempdir! {
    name: test_create_dir_all_basic,
    code: r#"sys::fs::create_dir(#all: true, "{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("parent").join("child").join("grandchild")
    },
    verify: |temp_dir| {
        let test_dir = temp_dir.path().join("parent").join("child").join("grandchild");
        assert!(test_dir.exists());
        assert!(test_dir.is_dir());
    }
}

run_with_tempdir! {
    name: test_create_dir_all_idempotent,
    code: r#"sys::fs::create_dir(#all: true, "{}")"#,
    setup: |temp_dir| {
        let test_dir = temp_dir.path().join("existing");
        fs::create_dir(&test_dir).await?;
        test_dir
    },
    verify: |temp_dir| {
        let test_dir = temp_dir.path().join("existing");
        assert!(test_dir.exists());
        assert!(test_dir.is_dir());
    }
}

run_with_tempdir! {
    name: test_create_dir_missing_parent,
    code: r#"sys::fs::create_dir("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("nonexistent").join("newdir")
    },
    expect_error
}

// ============================================================================
// fs::remove_dir tests
// ============================================================================

run_with_tempdir! {
    name: test_remove_dir_empty,
    code: r#"sys::fs::remove_dir("{}")"#,
    setup: |temp_dir| {
        let test_dir = temp_dir.path().join("empty");
        fs::create_dir(&test_dir).await?;
        test_dir
    },
    verify: |temp_dir| {
        let test_dir = temp_dir.path().join("empty");
        assert!(!test_dir.exists());
    }
}

run_with_tempdir! {
    name: test_remove_dir_not_empty,
    code: r#"sys::fs::remove_dir("{}")"#,
    setup: |temp_dir| {
        let test_dir = temp_dir.path().join("notempty");
        fs::create_dir(&test_dir).await?;
        fs::write(test_dir.join("file.txt"), "content").await?;
        test_dir
    },
    expect_error
}

run_with_tempdir! {
    name: test_remove_dir_nonexistent,
    code: r#"sys::fs::remove_dir("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("nonexistent")
    },
    expect_error
}

run_with_tempdir! {
    name: test_remove_dir_all_with_contents,
    code: r#"sys::fs::remove_dir(#all: true, "{}")"#,
    setup: |temp_dir| {
        let test_dir = temp_dir.path().join("parent");
        fs::create_dir_all(test_dir.join("child")).await?;
        fs::write(test_dir.join("file1.txt"), "content1").await?;
        fs::write(test_dir.join("child").join("file2.txt"), "content2").await?;
        test_dir
    },
    verify: |temp_dir| {
        let test_dir = temp_dir.path().join("parent");
        assert!(!test_dir.exists());
    }
}

run_with_tempdir! {
    name: test_remove_dir_all_deeply_nested,
    code: r#"sys::fs::remove_dir(#all: true, "{}")"#,
    setup: |temp_dir| {
        let test_dir = temp_dir.path().join("a");
        fs::create_dir_all(test_dir.join("b").join("c").join("d")).await?;
        fs::write(test_dir.join("b").join("c").join("d").join("file.txt"), "deep").await?;
        test_dir
    },
    verify: |temp_dir| {
        let test_dir = temp_dir.path().join("a");
        assert!(!test_dir.exists());
    }
}

run_with_tempdir! {
    name: test_remove_dir_all_nonexistent,
    code: r#"sys::fs::remove_dir(#all: true, "{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("nonexistent")
    },
    expect_error
}

run_with_tempdir! {
    name: test_remove_file_basic,
    code: r#"sys::fs::remove_file("{}")"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("test.txt");
        fs::write(&test_file, "content").await?;
        test_file
    },
    verify: |temp_dir| {
        let test_file = temp_dir.path().join("test.txt");
        assert!(!test_file.exists());
    }
}

run_with_tempdir! {
    name: test_remove_file_nonexistent,
    code: r#"sys::fs::remove_file("{}")"#,
    setup: |temp_dir| {
        temp_dir.path().join("nonexistent.txt")
    },
    expect_error
}

run_with_tempdir! {
    name: test_remove_file_is_directory,
    code: r#"sys::fs::remove_file("{}")"#,
    setup: |temp_dir| {
        let test_dir = temp_dir.path().join("dir");
        fs::create_dir(&test_dir).await?;
        test_dir
    },
    expect_error
}

run_with_tempdir! {
    name: test_remove_file_utf8_name,
    code: r#"sys::fs::remove_file("{}")"#,
    setup: |temp_dir| {
        let test_file = temp_dir.path().join("テスト_🦀.txt");
        fs::write(&test_file, "content").await?;
        test_file
    },
    verify: |temp_dir| {
        let test_file = temp_dir.path().join("テスト_🦀.txt");
        assert!(!test_file.exists());
    }
}

run_with_tempdir! {
    name: test_create_and_remove_dir_sequence,
    code: r#"{{
        let dir = "{}";
        let created = sys::fs::create_dir(dir)?;
        sys::fs::remove_dir(created ~ dir)
    }}"#,
    setup: |temp_dir| {
        temp_dir.path().join("seq_test")
    },
    verify: |temp_dir| {
        let test_dir = temp_dir.path().join("seq_test");
        assert!(!test_dir.exists());
    }
}

run_with_tempdir! {
    name: test_create_write_remove_file_sequence,
    code: r#"{{
        let dir = "{}";
        let created = sys::fs::create_dir(dir)?;
        let file = sys::join_path(created ~ dir, "data.txt");
        let written = sys::fs::write_all(#path: file, "test data")?;
        sys::fs::remove_file(written ~ file)
    }}"#,
    setup: |temp_dir| {
        temp_dir.path().join("fileseq")
    },
    verify: |temp_dir| {
        let test_file = temp_dir.path().join("fileseq").join("data.txt");
        assert!(!test_file.exists());
        let test_dir = temp_dir.path().join("fileseq");
        assert!(test_dir.exists());
    }
}

run_with_tempdir! {
    name: test_append_copy_rename_sequence,
    code: r#"{{
        let dir = "{}";
        let a = sys::join_path(dir, "a.txt");
        let b = sys::join_path(dir, "b.txt");
        let c = sys::join_path(dir, "c.txt");
        seq {{
            sys::fs::append(#path: a, "one\n")$;
            sys::fs::append(#path: a, "two\n")$;
            sys::fs::append_bin(#path: a, buffer::from_string("three\n"))$;
            sys::fs::copy(#to: b, a)$;
            sys::fs::rename(#to: c, b)
        }}
    }}"#,
    setup: |temp_dir| {
        temp_dir.path().to_path_buf()
    },
    verify: |temp_dir| {
        let read = |name: &str| std::fs::read_to_string(temp_dir.path().join(name));
        assert_eq!(read("a.txt")?, "one\ntwo\nthree\n");
        assert_eq!(read("c.txt")?, "one\ntwo\nthree\n");
        assert!(!temp_dir.path().join("b.txt").exists());
    }
}

run_with_tempdir! {
    name: test_copy_missing_source,
    code: r#"sys::fs::copy(#to: "{}", "/nonexistent/graphix/source.txt")"#,
    setup: |temp_dir| {
        temp_dir.path().join("out.txt")
    },
    expect_error
}

run_with_tempdir! {
    name: test_rename_missing_source,
    code: r#"{{ let from = "{}"; sys::fs::rename(#to: "[from].moved", from) }}"#,
    setup: |temp_dir| {
        temp_dir.path().join("missing.txt")
    },
    expect_error
}
