//! A shared type over one undecided variable is walked once an occurrence.
//!
//! append this file, without these lines, to graphix-types/src/typ/zonk.rs and run
//!   cargo test -p graphix-types --lib probe_shared_type -- --nocapture
//!
//! expected (a55678702, and this branch with callable-fixes.patch): under 0.03 ms at
//!   every depth
//! observed (aa50b1ce1, quick profile): depth 16 2.1 ms, 20 33 ms, 24 599 ms

#[cfg(test)]
mod probe {
    use super::*;
    #[test]
    fn probe_shared_type_over_an_unbound_variable() {
        for n in [8usize, 16, 20, 24] {
            let mut t = Type::Array(crate::typ::TypArc::new(Type::TVar(
                crate::typ::TVar::empty_named(arcstr::literal!("a")),
            )));
            for _ in 0..n {
                t = Type::Tuple(crate::TypSlice::from_iter([t.clone(), t]));
            }
            let st = std::time::Instant::now();
            let mut memo = ZonkMemo::input_end();
            let r = memo.zonk_type(&t);
            println!(
                "depth {n:>2}: {:>10.3} ms, changed={}",
                st.elapsed().as_secs_f64() * 1e3,
                r.is_some()
            );
        }
    }
}
