# fuzz/crashes

Crash findings from `graphix-fuzz` campaigns land here (under the corpus
directory chosen by `corpus_dir` in `graphix-fuzz/src/main.rs`:
`$GRAPHIX_FUZZ_CORPUS`, or `<launch-dir>/fuzz/crashes` when unset; a
`soak.sh` campaign sets `GRAPHIX_FUZZ_CORPUS` inside its campaign
directory).

Crashes are parked here rather than promoted directly to `findings/`
because `regress` runs pins in-process: a subject that aborts or traps
takes the whole gate run down instead of reporting a failure.

## Triaging a crash finding

1. Re-run it with `graphix-fuzz check-isolated <file>` to confirm it
   still reproduces on the current tree.
2. Reduce it with `graphix-fuzz minimize <file>`.
3. Fix the root cause (a crash is the worst failure mode). Once the
   subject no longer crashes, promote it to `graphix-fuzz/findings/` and
   bless the manifests (`fusecheck --bless` and `regress --bless`), or
   delete the parked file if it no longer reproduces.
