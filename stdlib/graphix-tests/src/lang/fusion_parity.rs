//! Fusion must never change what the typechecker sees: a program compiled
//! statement by statement, as the REPL does (fusion runs after each
//! statement, before the next is checked), is refused with the same
//! diagnostic and leaves its bindings with the same types node-walked and
//! fused (modulo tvar numbering).

use anyhow::{Context, Result};
use arcstr::ArcStr;
use graphix_compiler::{
    PrintFlag,
    expr::{ModPath, Origin, Source, parser},
    format_with_flags,
};
use graphix_package_core::testing::{Mode, fixture_runtime, renumbered};

/// A fuzz finding, by its path under `graphix-fuzz/findings`, and its text.
macro_rules! witness {
    ($path:literal) => {
        ($path, include_str!(concat!("../../../../graphix-fuzz/findings/", $path)))
    };
}

/// Witnesses, each a program one of whose statements must be refused.
const WITNESSES: &[(&str, &str)] = &[
    witness!("fusion-mutates-tvars-aug2026/00_check_diagnostic_type_differs.gx"),
    // `v` is the union of two equal tuples, which the check leaves as it
    // is; the fused read of `v.0` must not collapse it in `v`'s cell.
    (
        "tuple_union_binding",
        "let pick = |a, b| select 1 { 1 => a, _ => b };
let v = pick((1, 2), pick((3, 4), (5, 6)));
let u = v.0 + 1;
let w: string = v;
w",
    ),
    // A fusing statement over `List` runs before the refused call so fusion
    // runs in the fused mode before the next statement checks the typedef.
    (
        "typedef_stdlib_alias_partial_bind",
        "let w = #[native] list::fold([<1, 2>], 0, |a, x| a + x);\n\
         list::drop(`Cons(true, true), i64:0)",
    ),
    (
        "typedef_labeled_args_sort",
        "let w = #[native] list::fold([<1, 2>], 0, |a, x| a + x);\n\
         list::sort(#dir: `Descending, #numeric: true, `Cons(true, \"-c\"))",
    ),
    (
        "typedef_fold_seeded_acc",
        "let w = #[native] list::fold([<1, 2>], 0, |a, x| a + x);\n\
         { let seed: [i64, null] = null; list::fold(`Cons(true, true), seed, true) }",
    ),
];

/// What compiling `text`'s statements one at a time, the earlier ones
/// kept, ends with: the first refusal, and the type of every root binding
/// the program made, one a line, printed as the checker left it.
async fn first_refusal(name: &str, text: &str, mode: Mode) -> Result<(String, String)> {
    let text = ArcStr::from(text);
    let ori = Origin::new(None, Source::Unspecified, text);
    let stmts = parser::parse(ori)?;
    let (ctx, _rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
    let root = ModPath::root();
    let registered = ctx.rt.get_env().await?;
    let registered = registered.lexical.binds.get(&root);
    let mut held = Vec::new();
    for stmt in stmts.iter() {
        match ctx.rt.compile(ArcStr::from(stmt.to_string())).await {
            Ok(res) => held.push(res),
            Err(e) => {
                let env = ctx.rt.get_env().await?;
                let mut types: Vec<String> = env
                    .lexical
                    .binds
                    .get(&root)
                    .into_iter()
                    .flatten()
                    .filter(|(n, id)| registered.and_then(|r| r.get(*n)) != Some(*id))
                    .filter_map(|(n, id)| {
                        let typ = &env.by_id.get(id)?.typ;
                        Some(format_with_flags(PrintFlag::DerefTVars, || {
                            format!("{n}: {typ}")
                        }))
                    })
                    .collect();
                types.sort();
                ctx.shutdown().await;
                return Ok((format!("{e:#}"), types.join("\n")));
            }
        }
    }
    anyhow::bail!("{name} compiled")
}

#[tokio::test(flavor = "current_thread")]
async fn refusals_and_types_identical_across_fusion() -> Result<()> {
    for (w, text) in WITNESSES {
        let (fused, fused_types) = first_refusal(w, text, Mode::Jit).await.context(*w)?;
        let (walked, walked_types) =
            first_refusal(w, text, Mode::Interp).await.context(*w)?;
        assert_eq!(
            renumbered(&fused),
            renumbered(&walked),
            "{w}: the refusal differs between fusion modes:\nfused: {fused}\nnode-walked: {walked}"
        );
        assert_eq!(
            renumbered(&fused_types),
            renumbered(&walked_types),
            "{w}: a binding's type differs between fusion modes"
        );
    }
    Ok(())
}
