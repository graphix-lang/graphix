use crate::oracle::{BatchVerdict, check_classified, run_batch};
use std::time::Duration;

/// Two subjects with the same module name and incompatible contents
/// both agree in one batch: files do not alias across a child's
/// subjects. The differential oracle cannot see aliasing (both
/// engines inherit the same wrong module), so the verdict is the
/// observable.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn batched_files_do_not_alias() {
    let a = "m0::k0\n// file-v1: m0.gx\nlet k0 = i64:1\n";
    let b = "str::len(m0::k0)\n// file-v1: m0.gx\nlet k0 = \"xy\"\n";
    for progs in [vec![a.to_string(), b.to_string()], vec![b.to_string(), a.to_string()]]
    {
        let mut verdicts: Vec<(usize, BatchVerdict)> = Vec::new();
        run_batch(&progs, Duration::from_secs(10), |i, v| {
            verdicts.push((i, v));
        })
        .await;
        assert_eq!(verdicts.len(), 2, "both subjects must report");
        for (i, v) in verdicts {
            assert_eq!(
                v,
                BatchVerdict::Ran,
                "subject {i} verdict was {v:?}, not Ran — files aliased across the batch"
            );
        }
    }
}

/// A batched subject reaches the same verdict as the individual
/// path, including `ran`: a CompileErr agrees with a CompileErr, so
/// a batch child that never compiled the subject would still report
/// agreement. Not covered: that the batch child drives both callable
/// routes (a contract-satisfying program agrees across routes by
/// construction; the fuzzer covers it).
#[tokio::test]
async fn batch_verdict_matches_individual() {
    let cases: [(&str, &str, bool); 4] = [
        ("plain", "i64:1 + i64:2", true),
        (
            "injected inputs",
            "// schedule-v1: cap=8 events=64; in0=i64:5; in0=i64:7\n                 { let mut acc = i64:0; acc <- in0; acc }",
            true,
        ),
        (
            "aux module",
            "m0::bump(i64:1)\n// file-v1: m0.gx\nlet bump = |x: i64| -> i64 x + i64:41",
            true,
        ),
        (
            "callable dispatch",
            "// callable-v1: handler=m0::handler; cx0=i64:7; cx0=i64:9\n\
                 { let o = m0::observe; o }\n\
                 // file-v1: m0.gx\n\
                 let mut state = { v: 0 };\n\
                 let put = |st: &mut { v: i64 }, x: i64| -> null { *st <- x ~ { v: x }; null };\n\
                 let handler = |x: i64| -> null put(&mut state, x);\n\
                 let observe = state",
            false,
        ),
    ];
    let timeout = Duration::from_secs(20);
    for (name, prog, want_ran) in cases {
        let (diverged, ran) = check_classified(prog, timeout).await;
        assert!(diverged.is_none(), "{name}: individual path diverged");
        // absolute, not just pairwise: both paths share one derivation
        assert_eq!(want_ran, ran, "{name}: individual path `ran`");
        let want = if want_ran { BatchVerdict::Ran } else { BatchVerdict::Agree };
        let mut got = None;
        run_batch(&[prog.to_string()], timeout, |_, v| got = Some(v)).await;
        assert_eq!(
            Some(want),
            got,
            "{name}: batch verdict differs from the individual path \
                 (a `ran: false` agreement means the batch child never \
                 compiled the subject)"
        );
    }
}
