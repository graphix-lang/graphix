use super::CompletionContext::{self, *};

fn ctx(s: &str) -> String {
    match CompletionContext::from_str(s) {
        None => "none".into(),
        Some(Bind(span, b)) => format!("bind {b:?} at {}", span.start),
        Some(ArgLbl { span, function, arg }) => {
            format!("label {arg:?} of {function:?} at {}", span.start)
        }
    }
}

#[test]
fn the_name_at_the_cursor() {
    assert_eq!(ctx("str::jo"), r#"bind "str::jo" at 0"#);
    assert_eq!(ctx("let x = "), r#"bind "" at 8"#);
    assert_eq!(ctx("f(a"), r#"bind "a" at 2"#);
    assert_eq!(ctx("str::join(#se"), r#"label "se" of "str::join" at 11"#);
    assert_eq!(ctx("f(g(1), #"), r#"label "" of "f" at 9"#);
    assert_eq!(ctx("f(g(#a"), r#"label "a" of "g" at 5"#);
    // a label outside a call's parentheses, or in a nested bracket,
    // names nothing; `?#` is a fn type's
    assert_eq!(ctx("#a"), "none");
    assert_eq!(ctx("f([a, #"), "none");
    assert_eq!(ctx("let t: fn(?#"), r#"bind "" at 12"#);
}

/// A completion describes a binding, or a label, as a hover does: a
/// variable a call decided as its type, one instance decided at its
/// bound with no header.
#[tokio::test(flavor = "multi_thread")]
async fn a_completion_describes_a_binding_as_a_hover_does() -> anyhow::Result<()> {
    use super::BComplete;
    use graphix_compiler::rt::{GXConfig, GXRt};
    use reedline::Completer;
    use tokio::sync::mpsc;
    let mut ctx = GXRt::new_state()?;
    let packages = crate::stdlib_packages();
    let (vfs, root) =
        graphix_package::register_packages(&mut ctx, packages.iter().map(|p| &**p))?;
    let (tx, mut rx) = mpsc::channel(100);
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let gx = GXConfig::builder(ctx, tx)
        .root(root)
        .resolvers(vec![vfs])
        .build()?
        .start()
        .await?;
    let src = "let h = 'a: Number |x: 'a| -> 'a x;\n\
               let decided = |q: i64| h(q);\n\
               let mk = |z: i64| 'a: Number |x: 'a| -> 'a x;\n\
               let one = mk(0);\n\
               let labeled = |#w, v: i64| h(v) + w";
    let env = gx.compile(src.into()).await?.env;
    let mut c = BComplete(env);
    let mut described = |line: &str, name: &str| {
        let found = c.complete(line, line.len());
        found
            .suggestions()
            .iter()
            .find(|s| s.value == name)
            .and_then(|s| s.description.clone())
            .unwrap_or_else(|| panic!("no completion of {name} after {line}"))
    };
    assert_eq!(described("decided", "decided"), "fn(q: i64) -> i64 ");
    assert_eq!(described("one", "one"), "fn(x: _) -> _ ");
    assert_eq!(described("labeled", "labeled"), "fn(#w: i64, v: i64) -> i64 ");
    assert_eq!(described("labeled(#", "w"), "i64");
    Ok(())
}
