// Language feature tests organized by category

mod arrays;
mod async_restart;
mod attributes;
mod basics;
mod block_types;
mod byref;
mod cast_trait;
mod collection;
pub mod cr_bounds_fix;
pub mod cr_compiler_fusion;
pub mod cr_compiler_node;
pub mod cr_compiler_rt;
pub mod cr_select_cast;
pub mod cr_types;
pub mod cr_w2a;
pub mod cr_w2b;
pub mod cr_w2c;
pub mod cr_w2d;
pub mod cr_w2e;
mod datetime;
mod delivery;
mod dense_deltas;
mod errors;
mod functions;
mod fusion;
mod fusion_parity;
mod fusion_review;
mod helper_layers;
mod image;
mod inference;

mod fresh_blocks;
mod interfaces;
mod lists;
mod maps;
mod modules;
mod mutability;
mod on_blocks;
mod organic_deltas;
mod orphans;
mod par_attrs;
mod par_loops;
mod printing;
mod prune;
mod quantified;
mod repl_inputs;
mod select;
mod select_undecided;
mod seq;
mod seq_abort;
mod seq_await;
mod seq_calls;
mod seq_errors;
mod seq_let;
mod seq_lowering;
mod seq_shadow;
mod seq_snapshot;
mod seq_steps;
mod seq_try;
mod seqq;
mod test_builtins;
mod traits;
mod tuples_structs;
mod types;
mod variants;
mod wake_outside;

/// `src` is refused with `needle` in its message, in every mode and by
/// the check alone.
async fn refused_everywhere(src: &str, needle: &str) -> anyhow::Result<()> {
    use graphix_package_core::testing::{
        Mode, check_fixture, compile_result, fixture_runtime, result_source,
        verdicts_agree,
    };
    for mode in Mode::ALL {
        let (ctx, _rx) = fixture_runtime(
            [("/test.gx", result_source(src))],
            crate::TEST_REGISTER,
            mode,
            |_| {},
        )
        .await?;
        let checked = match mode {
            Mode::Interp => Some(check_fixture(&ctx).await),
            _ => None,
        };
        let built = compile_result(&ctx).await;
        let check_refusal = match checked {
            Some(checked) => verdicts_agree(checked, built.as_ref().map(|_| ()))?,
            None => None,
        };
        ctx.shutdown().await;
        if let Some(c) = check_refusal {
            let msg = format!("{c:#}");
            assert!(msg.contains(needle), "wrong check refusal for {src}: {msg}");
        }
        match built {
            Err(e) => {
                let msg = format!("{e:#}");
                assert!(msg.contains(needle), "wrong {mode:?} refusal for {src}: {msg}");
            }
            Ok(_) => panic!("must be refused in {mode:?}: {src}"),
        }
    }
    Ok(())
}

/// A [`run!`] predicate for an array of `i64` values equal to `expected`.
fn i64s(
    expected: &'static [i64],
) -> impl Fn(anyhow::Result<&netidx::publisher::Value>) -> bool {
    use graphix_package_core::testing::as_i64s;
    use netidx::publisher::Value;
    move |v| matches!(v, Ok(Value::Array(a)) if as_i64s(a) == expected)
}
