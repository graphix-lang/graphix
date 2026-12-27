# Testing

Status: current principle.
Pins: `graphix-package-core/src/testing.rs`.

How `run!` fixtures run, where a test goes, and what a landing owes.

- `run!` (`graphix-package-core/src/testing.rs`) runs a fixture in
  each `testing::Mode`: `interp` and `jit` (serial unless `GRAPHIX_PAR`
  is set), and each again with every fork point forked (`par`,
  `jit_par`), asserting its predicate in each (and, in debug builds, that
  `interp` and `par` ran no fused code); `; jit_only` runs a fixture
  only in the fused modes (`jit`, `jit_par`, used by `tail_loop_deep`).
  Unless `GRAPHIX_PRUNE` is set, `run!` prunes for real in `jit` and
  `par` and audits every skip in `interp` and `jit_par`
  (`Mode::fixture_prune`, beside the `Unpruned` reference mode;
  `walk_pruning.md` "Verifying it"). Nothing compares the
  modes, so a predicate pins the value exactly and a refusal names its
  message (`testing::refused`). The value must be of its static type in
  every form it carries, and the predicate sees it as data
  (`testing::observed`: markers stripped). `interp` also checks the program alone
  and fails unless the check refuses exactly when the build does
  (`; build_only` exempts a refusal only a build makes: `#[native]`,
  `#[parallel]`, the definition assertions). `FuseExpect::{Jit, None}` asserts
  WHETHER the build fuses anything, bidirectionally (`CompRes::fused`,
  taken before a cycle runs: a run-time bind fuses later; checked under
  `cfg(debug_assertions)` only, so a release-profile gate does not check
  it); `#[native]` asserts that an expression does. Every mode, `testing::init`, the `eval*` helpers,
  `compile_error` and `Fixture` restore the package root from the image
  the process compiled once per root, as a warm shell start does, and
  fail where it does not restore; a start through `testing::config`
  compiles it, and `GRAPHIX_TEST_ROOT=compile` compiles every one. A
  `run!` fixture is a `testing::RunFixture` value its four tests hand to
  `testing::run_fixture`, compiled once, never a driver per fixture.
  Every wait for a value goes through `testing::next_update` (or
  `next_update_raw`, the value as delivered), which `run!`,
  `run_with_tempdir!`, the `eval*` helpers, `Fixture` and
  `Collect::First` share: it fails when the runtime settles without the
  value (nothing outstanding can bring it), and wall time bounds only a
  hang (`testing::HANG_GUARD`), so a program's work takes what the box's
  load makes it take. `Collect::Settled` takes every value until the
  settle, under the same guard. A test takes no deadline of its own for
  a value that must come; a wall window is only for what must not come.
  The GUI and TUI harnesses (`GuiTestHarness::wait_until`/`deliver_batch`,
  `TuiTestHarness::await_update`/`wait_for`) wait the same way, with no
  duration argument: a settle with the wait unmet fails at once, and a
  widget's own spawned task (the data table's dispatch task) keeps the
  runtime from settling, leaving `HANG_GUARD` its only limit.
  `TuiTestHarness::next_update(timeout)` stays for a wait that something
  outside the runtime ends (a file, a peer process): the settle does not
  count it.
  `Collect::Quiet` also ends a collection at the first gap of its window
  after a value, for a program with a standing source that never
  settles; a program that ends by itself collects `Settled`. The window
  counts only while the runtime is idle (it starts at a
  `GXHandle::wait_idle` answer and reopens if a batch came while that
  was asked again), so a long cycle is never a quiet one.
  `GRAPHIX_FUSE_AUDIT=1 cargo test -- jit --nocapture` prints the audit,
  and in the forced modes a `PARAUDIT-NOFORK` line for each fixture that
  forked nothing (a finding where the fixture has fork points).

- A semantics change is not landed until it has soaked; gates are not
  the fuzzer.

## Where a test goes

**Integration tests share a binary.** graphix-shell's, graphix-compiler's
and graphix-tests' are one target each (`tests/shell/main.rs`,
`tests/rt/main.rs`, `tests/shared/main.rs`, a module a file), so they run
side by side. A new test file goes into the shared one unless it needs a
process of its own: it sets process-wide state (an env var, a panic hook,
the global thread pool), re-executes its binary, reads a child's peak RSS
(which counts the parent's at the fork), or times itself against the wall
clock. Those are `tests/*.rs` targets beside the shared one.

**slow-tests.** A test that is slow AND covers something that rarely moves
(a package build, a stack-depth guard, a network download) is
`#[cfg_attr(not(feature = "slow-tests"), ignore = "slow-tests")]`. A plain
`cargo xtest` shows it as ignored; the release gate, `cargo xtest
--features slow-tests`, runs it. A test of the language's semantics is
never gated so. A test that re-executes its own binary passes
`--include-ignored` to the child.

**The skill and the book.** `examples_compile.rs` checks every `graphix`
fence in `ide/skills/graphix-lang/` as it does the book's
(`book/src/examples/README.md`). A claim about what the check does goes in
a `,cases` fence, so that the text is the test. What fails silently goes in
`SKILL.md`; what the check refuses and names goes in the topic file.
