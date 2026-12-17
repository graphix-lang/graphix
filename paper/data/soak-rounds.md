# Soak rounds of the check by bounds: nov24a to dec15c

Extracted 2026-12-17 from local sources only, read-only. Nothing here is measured
again: every number is copied from a commit message, a pin's header comment or the
working notes, and each cell says which.

## How to read this

- **Sources.** `C:<hash>` is a commit message in `~/proj/graphix` (most are in
  `~/tmp/bounds-paper/soak-commits.txt`). `S:<n>` is a line of
  `~/ptmp/bounds-study/STATE.md`. `pin` is the header comment of a file the fix
  commit added under `graphix-fuzz/findings/`. "(subject only)" means the commit has
  no body and the number is in its subject line.
- **TC** = type checker: the bounds solver or other code under
  `graphix-types/src/typ`, or a node's typecheck or instance-typing code.
  **Rest** = the rest of the compiler, the runtime, the JIT, images and lowering.
  **Fuzzer** = a wrong expectation, a bad transform or a harness fault in
  `graphix-fuzz`.
- **Counted by the source** means the source gives the number. Where a December
  commit gives no number, the split is my count of its bullets and pins, and the cell
  says so. A blank (—) means the sources do not say.
- **The merge.** `1f549af79` is dated 2026-11-24 15:45. nov24a, nov24b and nov24c ran
  on the `bounds-spike` branch that morning, and their fix commits are ancestors of
  the merge, so they are in neither `soak-commits.txt` nor `1f549af79..7eb0c1084`.
  nov24d ran from the branch head and was fixed in the first commits after the merge.
  nov24e is "the first soak of the merged checker" (C:a15722f19). The three pre-merge
  rounds are marked † and totalled apart.
- **Findings** are finding files the fuzzer wrote, not bugs. Typemorph flips repeat
  one cause many times.

## A. One row per round

| Round | Fix committed | Ran | Findings | Distinct problems, as the source counts them | TC | Rest | Fuzzer | Unclear | Source |
|---|---|---|---|---|---|---|---|---|---|
| nov24a† | 11-24 · 257c44e11, a8ed3fc9a | 45 min, 1 box (ryouko) | 29 | 3 checker bugs; fuzzer expectations not counted (18 of 28 flips) | 3 | 0 | not counted (5 bullets) | — | S:2989-3002; C:257c44e11; C:a8ed3fc9a |
| nov24b† | 11-24 · 633d61abd, 6566dafd5 | 71 min, 1 box (ryouko) | 46 (41 flips, 3 crashes, 2 divergences) | 8 checker bugs; fuzzer expectations not counted (17 flips, and 3 right refusals placed early) | 8 | 0 | not counted (5 bullets) | — | C:633d61abd; C:6566dafd5; S:3028-3055 |
| nov24c† | 11-24 · 2ad48998f, 6b60f95a3 | ~95 min ryouko, 16 min washu-chan; 2 boxes | 6 | 6 = 3 checker + "a fourth found pinning them" + 2 fuzzer family sites | 4 | 0 | 2 | — | C:2ad48998f; C:6b60f95a3 (subject); S:3089-3118, 3151 |
| nov24d | 11-24 · 843865626, ea5eff61c | ~30 min ryouko + washu-chan, aieka on to ~16:50; 3 boxes | 5 at triage, 6 final | 5 = 3 checker + 2 fuzzer | 3 | 0 | 2 | — | C:843865626; C:ea5eff61c (subject); S:3160-3191, 3246 |
| nov24e | 11-24 · a15722f19, 179d714f2; 11-25 · 3b1ddc455 | 3 h, 4 boxes | 16 at triage, 17 final | 9 = 4 checker + 4 fuzzer expectations + 1 checker fixed the next day | 5 | 0 | 4 (subject) | 1 image divergence that "replay[s] clean", no fix named; not in the 9 | C:a15722f19; C:179d714f2; C:3b1ddc455; S:3253-3267, 3319, 3334 |
| nov24f | 11-25 · 20cc1b796, 33499ab27, 69dfde23f, 7b05e0a5c, 9bd427e76 | overnight, 4 boxes (hours not stated) | 44, + 7 pulled late = 51 | 12 = 7 (20cc1b796's subject: three named and "four smaller fixes") + 1 + 1 + 2 holes + 1 fuzzer harness fault; fuzzer expectations not counted | 9 | 1 | 1 + not counted | 1 (the fourth "smaller fix" is not named) | C:20cc1b796; C:33499ab27; C:69dfde23f; C:7b05e0a5c; C:9bd427e76; S:3331, 3382, 3608, 3655 |
| nov25a | 11-25 · 323d92139 | 8 h, 4 boxes | 8, + 1 late = 9 | 6 | 6 | 0 | 0 | — | C:323d92139; S:3664-3694 |
| nov25b | 11-26 · 7c8486069 | ~10 h, 4 boxes | 11 | 10 = 9 "checker and compiler" + 1 fuzzer | 8 | 1 | 1 | — | C:7c8486069; S:3700; the 8/1 split is mine, from the body |
| nov26a | 11-26 · ab6b0bd25 | ~6 h, 3 boxes | 6 | 5 = 2 checker + 3 fuzzer | 2 | 0 | 3 | — | C:ab6b0bd25; S:3720 |
| nov26b | 11-27 · f39d0989f | ~13 h, 4 boxes, ~9.5 M runs | 10 | 6, "all the checker's" | 6 | 0 | 0 | — | C:f39d0989f; S:3744 |
| nov27a | 11-28 · 5677c7372, aaafc81c8, f16a5123a, 0cc41b9ae, b635e8b7d | ~10 h, 2 boxes | 22 | 7 classes; the five commits name 6 fixes | 2 | 2 | 2 | 1 | S:3956-3987; the five commits |
| nov28a | 11-29 · 357505688, 806f8ec0c, a4e2ca057 | ~23 h, 2 boxes | 5 (all typemorph flips) | 4 classes | 2 | 0 | 2 | — | S:4001-4013; the three commits |
| nov30a | 11-30 · 12fab725b, d6e84713d; 12-03 · b53be08b2 | "overnight", 2 boxes | 10 | 5 causes | 3 | 2 | 0 | — | C:12fab725b; C:d6e84713d and its pin 04; C:b53be08b2 |
| dec01a | 12-01 · f728522d9 | — | 1 | 1 | 0 | 0 | 1 | — | C:f728522d9 |
| dec03a | 12-03 · 341088f52 | — (findings on ryouko) | — | not stated; my count 10 (5 bullets, 12 pins) | 7 | 1 | 2 | — | C:341088f52, pins |
| dec03b | 12-03 · 16e090991 | — | — | not stated; my count 8 (7 bullets, 12 pins) | 7 | 1 | 0 | 2 pins match no bullet | C:16e090991, pins |
| dec04a | 12-04 · 4bcf03882; pins 8c68e11e2 | — (ryouko, washu-chan) | — ("16 representative" pins) | not stated; my count 12 (9 bullets) | 7 | 4 | 1 | 3 pins match no bullet | C:4bcf03882; C:8c68e11e2, pins |
| dec04b | 12-04 · 97d5c8fae; pins 8c68e11e2 | — (washu-chan, ryouko) | — ("all 7" pins) | not stated; my count 7 | 4 | 2 | 1 | — | C:97d5c8fae; C:8c68e11e2, pins |
| dec04d | 12-05 · c240f06bc | "overnight" (washu-chan, katana, ryouko) | 36 | 18 root causes | 7 bullets (11 clauses) | 6 | 2 | 3 if bullets are causes | C:c240f06bc |
| dec05a | 12-05 · c6d1cc3a3 | — (ryouko, washu-chan, katana) | 8 | 4 root causes | 3 | 1 | 0 | — | C:c6d1cc3a3 |
| dec05b | 12-06 · 7b1478b6c | — (katana, ryouko, washu-chan) | 13 (subject only; the pins name 13 files) | not stated; my count 8 (11 pins) | 6 | 2 | 0 | — | C:7b1478b6c (subject only), pins |
| dec06a | 12-06 · f69078efa | — | 5 (subject) | not stated; my count 5 (5 pins) | 4 | 1 | 0 | — | C:f69078efa, pins |
| dec06c | 12-07 · d42e7535a | — | 5 (subject only) | not stated; my count 5 (5 pins) | 4 | 1 | 0 | — | C:d42e7535a (subject only), pins |
| dec07a | 12-08 · c60024b84 | — | 7 (subject only) | not stated; my count 7 (7 pins) | 5 | 2 | 0 | — | C:c60024b84 (subject only), pins |
| dec09b | 12-09 · 603bdab23 | — (ryouko, hz0, katana) | — | 3 bullets, one per box | 2 | 1 | part of the third | — | C:603bdab23 |
| dec09c | 12-10 · 99f14000d | — | — | not stated; my count 4 (2 bullets, 4 pins) | 3 | 0 | 1 | — | C:99f14000d, pins |
| dec10b | 12-10 · e5adc324d, 54ca2cec2 | — (hz0, ryouko) | — (3 files named) | not stated; my count 3 | 2 | 0 | 0 | 1 | C:e5adc324d; C:54ca2cec2, pins |
| dec10c | 12-10 · 08e369a38 | — (washu-chan, ryouko, hz0) | 7 | 1 ("7 identical on_twin findings") | 0 | 1 | 0 | — | C:08e369a38 |
| dec10d | 12-11 · f7791aecf | — (ryouko, hz0) | 7 (subject); the body names 10 files | 7 bullets | 3 | 2 | 2 | — | C:f7791aecf |
| dec11a | 12-11 · 62d1f1ddf | — (katana, hz0) | 3 (subject only) | 3 (subject only) | 1 | 1 | 1 | — | C:62d1f1ddf (subject only), pins |
| dec11b | 12-12 · f5812bc51 | — (hz0, ryouko) | 3 (3 pins, one file each) | 3 bullets | 1 | 2 | 0 | — | C:f5812bc51, pins |
| dec12a | 12-14 · 3071cb486 | — (hz0) | 1 (subject only) | 1 | 1 | 0 | 0 | — | C:3071cb486 (subject only), pin |
| dec14a | 12-15 · cbd6bdd55 | — | — | 10 ("all 10 … soak bugs") | 7 | 3 | 0 | — | C:cbd6bdd55 |
| dec15b | 12-15 · 5419f60dc | — | 3 (crashes) | 1 | 1 | 0 | 0 | — | C:5419f60dc |
| dec15c | 12-16 · e5d369882 | — | — | 2 (the subject names two) | 2 | 0 | 0 | — | C:e5d369882 |

All dates are 2026. Box names in brackets in "Ran" are the hosts named in finding
ids or pin headers: a lower bound on the fleet, not its size.

### Notes to the table: what is in Rest, Fuzzer and Unclear

- **nov24b.** The first checker bug also had a JIT half: "the emitter clones a
  borrowed result out (emit_owned_node, shared with the block tail)", the cause of
  the three crashes.
- **nov24e.** Four typeflips the commit calls clean were not: the replay "ran no
  probes" (C:33499ab27, S:3334). They closed with 20cc1b796, 7b05e0a5c and
  3b1ddc455. Only 3b1ddc455 says "Found by soak nov24e", so it alone is counted
  here; the other two are counted under nov24f.
- **nov24f.** Rest: "The node-walk's struct literal takes a field a wake recomputed
  … three engine divergences, which reproduce on the pre-merge main". Fuzzer: "a
  replay that ran no probes", plus family expectations in prose (not counted). At
  the hold the notes count findings, not bugs: "checker-fixed 24,
  fuzzer-expectation 13, open 13" of 50 (44 + 6 carried from nov24e, S:3382); the
  13 open were later all the checker's (S:3447-3643).
- **nov25b.** Rest: "A second `?` or `$` over an operand that is always an error
  passed the inner bottom through shapeless and the JIT failed to link"
  (emit_qop_node). Fuzzer: "typemorph's let-inline keeps a dynamic module out of a
  seq body".
- **nov26a.** Fuzzer: let-extract's guard (transform), the function-bound family
  (expectation), the oracle's rerun outside the Exact tier (harness).
- **nov27a.** Rest: 5677c7372 (kernel ABI freeze, "six crashes, one class") and
  aaafc81c8 (the node-walk's `delivered_view`, "six divergences, one class").
  Fuzzer: 0cc41b9ae, "Two typemorph models". Unclear: the seventh class. One
  reading is that f16a5123a closes two (the false "infinite type", and the
  uncalled function of no finite parameter); the sources do not say.
- **nov28a.** Fuzzer: a4e2ca057, "Two model gaps".
- **nov30a.** Rest: the kernel's `?` site type (JIT, `KernelType`), and the `on`
  twin's six findings (d6e84713d: a ruling on `on` lowering, D79).
- **dec03a.** Rest: fusion `emit_guard_eff`. Fuzzer: two clauses of the last bullet.
- **dec03b.** Rest: fusion `emit_arith_node`. Pins 02 and 06 match no bullet.
- **dec04a.** Rest: queuefn `WrapperApply`; `env.names` on a dynamic module reload;
  failed run-time binds and union sources in collection intrinsics;
  `release_references`. Fuzzer: `IsolatedRun::Contained`. Pins 07, 09 and 15 match
  no bullet.
- **dec04b.** Rest: store `Stamp`, core-trait hook sites on rollback. Fuzzer:
  `Family::Retype` takes a Discernible refusal. The eighth bullet (embedder write
  against delete) is not a soak finding by the subject's wording and is left out.
- **dec04d.** Rest: one fusion bullet and five compiler and runtime bullets. Fuzzer:
  one bullet, two clauses. The body has 14 bullets for 18 root causes; section B
  splits the sixth checker bullet into its five clauses, which gives 19.
- **dec05a.** Rest: PureRunner over a `var_written` callback local.
- **dec05b.** Rest: pin 02 (a `Name`'s position across an image), pin 11 (seq
  catch-up, `wake.rs`).
- **dec06a.** Rest: pin 03, a written formal in a nested lambda
  (`node/{writes,lambda,callsite}.rs`, compile-time binding).
- **dec06c.** Rest: pin 05, `infer_effects`.
- **dec07a.** Rest: pin 03 (standing bottoms at a birth), pin 06 (`on` hoists a
  constant naming a nested typedef).
- **dec09b.** Rest: the JIT arena's out-of-memory on a warm restore; the same bullet
  changes the fuzzer's retry.
- **dec09c.** Fuzzer: "cap child stderr retention in run_child".
- **dec10b.** Unclear: `dec10b/ryouko/divergence_000000.gx`, fixed by
  `GxAbstract::params_key` and by "comparing params_key() in graphix-fuzz
  trace::same": a runtime value and the fuzzer's comparison at once.
- **dec10c.** Rest: `expr::seq::on::hoistable`.
- **dec10d.** Rest: SeqGuard's drain; `par_loop`'s activation budget. Fuzzer:
  must-reject Retype placement; the REPL lane's startup settle. The destructuring
  bullet also changes a fuzzer transform.
- **dec11a.** Rest: the fused fold's bottom tag. Fuzzer: "typemorph dynamic sig use".
- **dec11b.** Rest: `checked_default`'s builtin-binding flags (a check against build
  gap with no type in it); `#[pure]`.
- **dec14a.** Rest: builtin arity in `Lambda::compile`; the order of omitted
  defaults at a call site; the cap on static instantiations.

## B. Type-checker bugs, one line each

142 lines. `[round-n] class N [also]` then the source and a quotation from it. The
class is the one the fix was made in; `[..]` holds the other classes the bug fits.
`[7]` in brackets means the quotation names a build that refused what the check
accepted, or a run-time decision from an unfixed type. `[arena]` marks a bug in the
lifetime of type cells (an epoch's arena, an earlier compile task's cells), which
the fixed list has no class for.

Classes: 1 instance/copy · 2 valueless · 3 fix order · 4 generalize/levels ·
5 select · 6 unions/held choice · 7 read too early · 8 relation/other.

Two conventions I applied, so they can be undone:
- A judgment a definition leaves to its instances that was then judged by no one
  (a comparison, an order, one numeric type) is class 1 `[8]`, not 8.
- A judgment made wrongly while deriving an instance's types (`deriving`,
  `signature`, `typecheck0_instance`) is class 1, with the cell's kind in brackets.

### November, before the merge (15)

- [nov24a-1] class 8 · S:2993 · “a refused comparison/ordering had NO position”
- [nov24a-2] class 8 · S:2995 · “same for a held `?`/`$` (Solving::strips carries the place”
- [nov24a-3] class 7 [2] · S:2996 · “check accepted what the build refused: struct field read/update of a value nothing decides” — fixed in the build (`data.rs::field_place`).
- [nov24b-1] class 8 · C:633d61abd · “`?` and `$` over a value with no error and no null checked, where main refuses”
- [nov24b-2] class 8 · C:633d61abd · “`$` over Any took the null off and let errors through”
- [nov24b-3] class 8 [7] · C:633d61abd · “A variadic builtin stood where a function type lists its arguments: the check let it and an instance's build refused it.”
- [nov24b-4] class 8 · C:633d61abd · “That watch carries what the callee raises: a call with a labeled argument through a field lost it, and the catch never heard the error.”
- [nov24b-5] class 1 [7] · C:633d61abd · “A type name written in a function body was unresolved in the function's instances unless fusion's seed pass ran”
- [nov24b-6] class 4 · C:633d61abd · “The look-ahead that decides whether a let's block defines a generic value judged the block's lets by their text and did not know one was written.” — the commit's "Unsound".
- [nov24b-7] class 5 · C:633d61abd · “"BUG: a pattern over a literal lost its parts", for a part that is a block.”
- [nov24b-8] class 3 [5] · C:633d61abd · “A select fixed a cell a pending `$` still owed its type, and the `$` was then refused against bottom.”
- [nov24c-1] class 4 [1] · C:2ad48998f · “the function was generalized before the held `$` ran, its result a variable of the function's own, and each call took a copy nothing constrained” — "which is unsound"; the fix is `given_late` and `copy_in`.
- [nov24c-2] class 8 · C:2ad48998f · “A cast of a binding written a collection that holds it ran the check out of memory”
- [nov24c-3] class 1 [8] · C:2ad48998f · “the order of a type holding a scheme's variable is left to the instances, and there were none”
- [nov24c-4] class 8 · C:2ad48998f · “A refusal found when a chain's error read is applied had no position” — the "fourth found pinning them".

### November, after the merge (46)

- [nov24d-1] class 4 · C:843865626 · “A function written in a statement that a function-giving block runs once got its cells at the wrong level”
- [nov24d-2] class 1 [7] · C:843865626 · “The build refused an instance the check accepted, for a function whose result holds a generic builtin” — “A derivation leaves the marks to the check”.
- [nov24d-3] class 8 [1, 7] · C:843865626 · “The build said "undefined type Sh" for a value whose named type is bounded by a trait of its own block, passed to a function of another scope”
- [nov24e-1] class 3 [5, 7] · C:a15722f19 · “the forced round did, which routed the waiting select, which first bounded the arm's type cell, and no round followed”
- [nov24e-2] class 1 [7] · C:a15722f19 · “A call that omits a labeled default compiled the default under a new BodyShare, so a seq in it was lowered again with new expression ids, its nodes found no row of the definition's check”
- [nov24e-3] class 4 [7] · C:a15722f19 · “`f`'s scheme took the copy, the deep cell was fixed at bottom at the input's end, and `g`'s row held it”
- [nov24e-4] class 2 [1, 7] · C:a15722f19 · “The instance's parameter, which no value reaches, was fixed at what its use demands”
- [nov24e-5] class 4 · C:3b1ddc455 · “The judge of a `Concrete` variable nothing made a value of asks whether anything is asked of its type, and counted the twin, a cell above it, as something asked.”
- [nov24f-1] class 4 · C:20cc1b796 · “A part of generic data that is computed once was typed as part of the scheme.” — the same paragraph holds the `fix_cell` change.
- [nov24f-2] class 2 [3] · C:20cc1b796 · “A cell nothing flows into took the meet of the types its holders were fixed to, refused where they disagreed, and the answer depended on which was fixed first”
- [nov24f-3] class 1 [8] · C:20cc1b796 · “A comparison no instance can satisfy is refused where its definition closes”
- [nov24f-4] class 1 [2] · C:20cc1b796 · “An argument that is no value says nothing of its parameter: the instance keeps the definition's own type”
- [nov24f-5] class 8 · C:20cc1b796 · “A union with a member named for Any is Any in the order judgement (cast.rs).”
- [nov24f-6] class 4 · C:69dfde23f · “a closing definition picked its scheme's variables first and resolved the `$` after”
- [nov24f-7] class 4 [1] · C:7b05e0a5c · “the name kept the cell the read of `f` was compiled as: one level deep, with the read's instance as a lower bound, where the check closed the instance itself as the scheme”
- [nov24f-8] class 3 [5] · C:9bd427e76 · “The search from a result never finds a deeper cell that takes its values from an outer one, since the deeper cell holds that link.”
- [nov24f-9] class 3 [5] · C:9bd427e76 · “Uses that reach each other by some path (here through a binding both flow beside) were paid in no order, and a select went before the `$` whose result it looks into, fixing it at bottom” — the notes call 8 and 9 "ONE CAUSE" (S:3608).
- [nov25a-1] class 4 [7] · C:323d92139 · “What it leaves was made a variable of the scheme whenever it reached one by any path” — "a regression from 69dfde23f".
- [nov25a-2] class 4 [7] · C:323d92139 · “The payload flowed into the scheme's raised variable from a cell that was no variable of the scheme.”
- [nov25a-3] class 2 · C:323d92139 · “A parameter no value reaches was given a type that holds itself”
- [nov25a-4] class 1 [4] · C:323d92139 · “`g`'s close gave it to `g`'s instances, none of whose variables it reaches, so `f`'s close never saw it” — "SOUNDNESS" in S:3676.
- [nov25a-5] class 3 [6] · C:323d92139 · “a cell that reached a scheme's variable waited for it even at the input's end”
- [nov25a-6] class 2 · C:323d92139 · “A `?` over an operand no value reaches raised a `NullError`”
- [nov25b-1] class 4 [7] · C:7c8486069 · “only a header's variables were made its scheme's when its check closed, so the call shared the lambda's own cell and the scheme of the function around never took it” — a wrong value in the JIT.
- [nov25b-2] class 4 [1] · C:7c8486069 · “What a `$` paid after its function closed leaves never reached a call through a dereference, a field, an index or a call” — "soundness hole" in S:3704.
- [nov25b-3] class 1 [2, 7] · C:7c8486069 · “the handler's binder takes its type from its use, which need hold no error, and the seq's rethrow was judged as a `?` over it (Qop::typecheck0_instance)”
- [nov25b-4] class 8 [7] · C:7c8486069 · “A constructor trait's call over a union of one constructor's applications would not build”
- [nov25b-5] class 8 · C:7c8486069 · “An impl in a labeled argument's default was accepted and then registered by every call that leaves the label out”
- [nov25b-6] class 2 [5] · C:7c8486069 · “A type no value has (a variant of a part nothing reaches) fits anywhere, as bottom does, so a select over one checks bound first as it does in place” — a rule added here and withdrawn in nov26b.
- [nov25b-7] class 2 [6] · C:7c8486069 · “The types demanded of a cell nothing flows into are met through their names (Solving::meet).”
- [nov25b-8] class 1 [8] · C:7c8486069 · “A comparison one of whose operands is a cell of the definition that waits on its scheme's variable is each instance's to judge”
- [nov26a-1] class 2 [7] · C:ab6b0bd25 · “The build refused an argument no value has, which the check passed”
- [nov26a-2] class 2 · C:ab6b0bd25 · “A binding nothing flows into that a function computes with beside its parameter was fixed at every number.”
- [nov26b-1] class 8 · C:f39d0989f · “A writable place rooted at a dereference related only the cell `*r` reads into, never `r`'s referent” — "The check before bounds had the rule and the port dropped it."
- [nov26b-2] class 3 [2, 7] · C:f39d0989f · “its trigger filter's variable took the type asked of the filter's result, and the callback's parameter, fixed after it, read only cells still open and stayed bottom”
- [nov26b-3] class 1 [7] · C:f39d0989f · “the lambda's call closed before the function's result had a type, and the cell it left holds that result as a bound it was given nothing through since”
- [nov26b-4] class 3 · C:f39d0989f · “the function's result, which holds only the select's, was fixed at bottom inside the select's result's own fixing, and that cell then took a type”
- [nov26b-5] class 3 [2] · C:f39d0989f · “A definition was refused or checked by the order of two statements” — the order of statements, not of fixing: the nearest class.
- [nov26b-6] class 2 [5, 7] · C:f39d0989f · “It made one select flip agree and produced four findings in a night, each a place that reads a type's shape without asking the relation” — the withdrawal of [nov25b-6].
- [nov27a-1] class 3 · C:f16a5123a · “A cell nothing had decided was fixed at no type while a cell that flows into it was still being fixed around it”
- [nov27a-2] class 1 [7] · C:b635e8b7d · “The instance typed the parameter's binding by the site. Where the body writes the parameter a value the site never passes, the binding then held a value of another type than its own”
- [nov28a-1] class 2 [6, 3] · C:357505688 · “A union written for it that holds a variable nothing decided (a callback's `Option<'b>` where nothing else reaches `'b`) read as its other members alone, since the variable was fixed at no type first”
- [nov28a-2] class 1 [4] · C:806f8ec0c · “The test for the literal did not look through grouping parentheses, so `let s = (f, f)` held one copy of `f` and `let s = ((f, f))` two”
- [nov30a-1] class 7 [1] · C:12fab725b · “An impl's untyped method held the callback's own type, so a callback that defaults labels of its own was refused by the build through Collection::map where array::map took it.” — fixed on the build's side (`node/collection.rs`).
- [nov30a-2] class 3 [4, 7] · C:12fab725b · “It waited for a select over the parameter, which each instance decides, so it was paid at the input's end, after a use had copied the scheme without the payload's relation, and the build refused the instance.”
- [nov30a-3] class 3 [2] · C:b53be08b2 · “a non-constraining join cell holding an undecided feeder at the current level waits until the feeder is decided by its own uses” — closes CR soak-nov30a-01, "a typeflip where a binding never holds a value".

### December (81)

The December commits list fixes, seldom symptoms, so each line here is my reading
of a bullet, a clause or a pin header as one bug. The sources count bugs only for
dec04d, dec05a, dec10d, dec11a, dec12a, dec14a, dec15b and dec15c.

- [dec03a-1] class 4 [5] · pin 02 · “A deferred `select` inside a lambda waiting on an outer cell (`r`) was missed by `Solving::given_late`, so `quantify` quantified its result before the `string` arm arrived” — pins 02, 03.
- [dec03a-2] class 3 [4] · pin 04 · “`fix_round` propagates `waiting` across `shallow_to_deep` so a deeper cell waiting on a pending `select` is not fixed to `_` early” — pins 04, 05.
- [dec03a-3] class 1 · pin 06 · “Specializing or freezing a nested scheme preserves already-decided feeders from enclosing scopes” — pins 06, 07.
- [dec03a-4] class 4 [2] · pin 08 · “An undecided local (`a = never()`) whose upper bounds flow into a closing scheme's quantified variable (`Option<'b>`) is quantified for the scheme's instances”
- [dec03a-5] class 8 · C:341088f52 · “omitted default-to-site bounds in fn_below” — no pin of its own.
- [dec03a-6] class 1 · C:341088f52 · “compose enclosing InstanceTypes maps and specialize imaged DefTables through bounds::specialize” — pins 09-11, all warm images.
- [dec03a-7] class 8 [7] · C:341088f52 · “refuse trait and module-signature trait/impl declarations inside labeled defaults” — pin 12.
- [dec03b-1] class 4 · C:16e090991 · “scope quantify_fed to cells of the closing scheme” — pin 03.
- [dec03b-2] class 1 [2, 7] · C:16e090991 · “skip bottom type-directed refusal while deriving body instances (InstanceTypes::new)” — pins 04, 05.
- [dec03b-3] class 4 · C:16e090991 · “separate true subtyping shallow_flow (with attempt rollback) from Use-extraction shallow_to_deep” — pins 07, 08.
- [dec03b-4] class 4 [8] · C:16e090991 · “propagate Singleton transitively through lower cells” — pin 10; filed by the commit under "bounds/cross-depth".
- [dec03b-5] class 1 · C:16e090991 · “wire un-copied outer feeders in copy_in” — pin 12.
- [dec03b-6] class 3 [8] · C:16e090991 · “unwrap ErrChain even when its inner payload cell is still open to avoid statement-order-sensitive double-wrapping” — pin 11.
- [dec03b-7] class 1 [2] · C:16e090991 · “forward Held::Scheme Ref bindings without instantiating a throwaway copy” — pin 09.
- [dec04a-1] class 1 [arena] · C:4bcf03882 · “clear stale DefTable::copies on add_rows so freed epoch cells cannot ABA-collide”
- [dec04a-2] class 8 [arena] · C:4bcf03882 · “Check arena liveness via TVar::peek_if_alive in collect_candidate_abstracts so sweep_names safely skips orphaned bindings from dropped epoch arenas” — pin 12.
- [dec04a-3] class 8 [arena] · C:4bcf03882 · “Skip earlier-task open cells in bounds::fixes and guard Solving::finish against stalled iterations to eliminate Typecheck1 hangs” — pin 16.
- [dec04a-4] class 6 [7] · C:4bcf03882 · “Support Error distribution in Holds::distributed_by” — pin 11.
- [dec04a-5] class 2 [7] · C:4bcf03882 · “demanded-bottom fallback in checked_default” — pin 14.
- [dec04a-6] class 1 [8] · C:4bcf03882 · “stripping unused defaults in instance_above” — pin 10, with "explicit Bottom demand in Collection::fold".
- [dec04a-7] class 4 [7] · C:4bcf03882 · “feeder lowering in TVar::claim” — pin 02.
- [dec04b-1] class 8 · C:97d5c8fae · “Hold writable .0 places on Abstract and Error invariant (Use::Index via Solving::part).” — pin 01.
- [dec04b-2] class 1 [arena] · C:97d5c8fae · “Keep standalone bounds solvers (instantiate_through, instance_above, fits, meet_types) from mutating cells of earlier tasks/arenas” — pin 02, a run-time bind.
- [dec04b-3] class 1 [4] · C:97d5c8fae · “so local schemes with deeper cells are not instantiated at an outer holder's level” — pin 05.
- [dec04b-4] class 6 [7] · C:97d5c8fae · “Flatten nested Type::Set and Type::Ref members (with Type::Any fast-path) in Solving::below_union.” — pin 06.
- [dec04d-1] class 8 [arena] · C:c240f06bc · “Keep typedef reset cells outside input arenas (InArena::outside).” — pin 02.
- [dec04d-2] class 8 [4] · C:c240f06bc · “Guard TVar::claim against lowering rigid cells; check fixes(v, 0) in Solving::outlived.” — pins 07, 08: a declared variable's escape.
- [dec04d-3] class 8 · C:c240f06bc · “Break coinductive cycles in Holds (cell_pairs, open_through, through)” — pins 05, 06, 13.
- [dec04d-4] class 1 [4, 5] · C:c240f06bc · “Scope reaches_variable to scheme_vars extended over scheme-driven waiting selects.” — pins 03, 04.
- [dec04d-5] class 4 [1, 7] · C:c240f06bc · “Track outer-fed cells through given_late, shallow_to_deep, shallow_flow, and detach/reattach bare late -> kept edges in quantify_in so outer writes replay on copied schemes without lowering scheme variables.” — pins 14-16, 25-27.
- [dec04d-6] class 3 · C:c240f06bc · “Recheck open_below after upper-bound fixing” — pin 17.
- [dec04d-7] class 3 [4] · C:c240f06bc · “scope held_below to fixing_min (skipping generic/written parents)” — pin 18.
- [dec04d-8] class 1 · C:c240f06bc · “track copied_formal separately from copied join cells” — pin 19.
- [dec04d-9] class 2 [6, 7] · C:c240f06bc · “handle Type::App in alike” — pin 20: "an un-fed higher-kinded union cell".
- [dec04d-10] class 2 [8, 7] · C:c240f06bc · “trait filtering in within” — pin 21: "on un-fed copied cells".
- [dec04d-11] class 8 · C:c240f06bc · “Settle all bindings in settle_input while restricting check_settled_fn_returns to bindings surviving the input.” — pin 23.
- [dec05a-1] class 2 [3] · C:c6d1cc3a3 · “stop Solving::fixed from bypassing already-bound join cells (!c.is_bound()) when walking upper bounds” — 4 findings.
- [dec05a-2] class 4 [1] · C:c6d1cc3a3 · “detach bare late -> deeper edges across all bounds (declared and upper) in quantify_in so claiming a late cell does not drag kept scheme cells out of their scheme” — 2 findings, and the variants "found during audit".
- [dec05a-3] class 5 [8] · C:c6d1cc3a3 · “guard Solving::bound_of with Walks::bounds_of and filter self-cell bounds to prevent infinite recursion when an upper-bound cell is fixed back to its rigid variable” — 1 finding.
- [dec05b-1] class 4 · pin 01 · “Claiming a late cell that also depends on an enclosing scope's binding clamps to the deepest enclosing level”
- [dec05b-2] class 4 · pin 03 · “`quantify_in` only quantifies cells reachable without crossing cells at or above `depth`, so a call use behind an outer cell is never orphaned” — pins 03-06, 5 findings.
- [dec05b-3] class 1 · pin 07 · “`copy_in` queues the already-copied feeder type (not the raw bound feeder TVar still holding uncopied `Generic Q` cells) into `pending_replay`”
- [dec05b-4] class 6 [4] · pin 08 · “`TVar::add_lower` and `join_flows` deduplicate by `strictly_identical` rather than `union_identical`, keeping distinct function types whose return cells belong to an enclosing scheme”
- [dec05b-5] class 4 [2] · pin 09 · “A negative extruded twin (`n <= orig`) follows `orig` in `Solving::fixed` so `n` fixes to bottom whenever `orig` is unread/bottom rather than fixing wider than `orig`”
- [dec05b-6] class 1 [7] · pin 10 · “`instantiate_into` preserves `Left::Compared` during `deriving` so `constrains_by_siblings` treats comparison join cells identically to the check”
- [dec06a-1] class 3 [2] · C:f69078efa · “stop upward demand propagation past undecided unread cells (including non-singleton cells currently in Solving::fixing) without poisoning independent demands” — pin 01: "so fixing order cannot widen an unread fold element".
- [dec06a-2] class 6 [3] · C:f69078efa · “defer fixing said cells reachable from undecided cells/selects in place_held” — pin 02, with "deduplicate identical flattened members in below_union".
- [dec06a-3] class 3 [2, 5] · C:f69078efa · “skip fixing deferred_flowing join cells inside Solving::settled” — pin 04.
- [dec06a-4] class 5 [6] · C:f69078efa · “unfold filled Type::App in expand and intersect Type::App against Type::App and decomposable constructors in both_in” — pin 05.
- [dec06c-1] class 4 [1] · pin 01 · “a deferred strip on a closing scheme cell keeps that cell's effective depth at `fixing_min` instead of instantiating a disconnected copy”
- [dec06c-2] class 1 [7] · pin 02 · “`Solving::relate` handles `(Type::Primitive(p), Type::Primitive(q))` directly under `signature: true` (`instance_above`), so `i64 <= Number` succeeds during elaboration just as it does during check”
- [dec06c-3] class 1 [7] · pin 03 · “`Type::take_row_inner` decomposes `Type::App` against concrete types such as `Array<i64>` so elaborating a `Collection`-annotated lambda takes its row”
- [dec06c-4] class 1 [8, 3] · pin 04 · “A scheme comparison holding an unquantified outer cell defers its kind check until the outer cell fixes”
- [dec07a-1] class 1 [arena] · pin 01 · “An escaped closure created by a runtime bind inside an array::map slot outlives the deleted slot's arena via Arena::depend_on.”
- [dec07a-2] class 8 [arena] · pin 02 · “A failed dynamic module load inside a lambda default must not mutate an earlier compile task's open cell before dropping its own arena.”
- [dec07a-3] class 2 [5] · pin 04 · “An empty unmade sub-cell looked into by a waiting select stays bottom instead of taking a wildcard `Any` demand from `admitted(&arms)`.”
- [dec07a-4] class 1 [8, 4] · pin 05 · “A quantified Singleton cell meeting an outer open cell and a concrete lower bound preserves an enclosing-scope Singleton witness even if uncalled.”
- [dec07a-5] class 8 · pin 07 · “A deferred Use::Call refusal (unknown label on a function cell written later) places its error at the call site rather than the write site.”
- [dec09b-1] class 2 [1, 7] · C:603bdab23 · “collect transitive Bound/trait predicates while walking above_work in fixed(), and narrow demanded unions for unmade cells in within()” — the pin: "failing elaboration".
- [dec09b-2] class 8 [7] · C:603bdab23 · “so traits used as types above their declaration are refused consistently in --check and build”
- [dec09c-1] class 2 [1] · C:99f14000d · “ignore Bottom lower bounds and bottom-bound feeders in decided()” — pin bottom-feeder-decided 01.
- [dec09c-2] class 3 · C:99f14000d · “return demanded bindings from Solving::settled() so cell fixing order cannot drop them”
- [dec09c-3] class 2 [5] · C:99f14000d · “exclude demands propagated from unread downstream cells in Solving::fixed() without poisoning independent upstream demands” — pins unread-select-above 01-03.
- [dec10b-1] class 4 [1, 5] · pin 01 · “must preserve shallow_flow on Neg extrusion and keep generalized pattern bindings routed in left_selects”
- [dec10b-2] class 4 · pin 02 · “must extrude DefaultType::Param invariantly so the argument's concrete type flows back into `'z`”
- [dec10d-1] class 4 [1, 7] · C:f7791aecf · “keep bare quantified lower bounds in Solving::settled, decided, standing_head, and Singleton checks so closed declared variables are not dropped to Bottom in DefTable signatures” — 4 finding files.
- [dec10d-2] class 2 [4] · C:f7791aecf · “route non-scheme parts of destructuring literals through destructure_let so uninhabited siblings leave them Bottom” — low confidence in the class.
- [dec10d-3] class 4 [arena] · C:f7791aecf · “avoid mutating c.level on earlier-task bound cells in TVar::claim and bound cells in FnType::generalize” — a later REPL input.
- [dec11a-1] class 3 [4, 5, 7] · pin 01 · “`fix_round` must not treat it as pending and block `?`'s strip from firing before the enclosing definition generalizes”
- [dec11b-1] class 1 [5, 7] · C:f5812bc51 · “replay bound outer cells in orig_lower into copies with uses or upper bounds (matching fed) so defaults over outer cells widened after the definition check propagate into select pattern predicates” — the pin: "a runtime coverage hole".
- [dec12a-1] class 4 · pin 01 · “`Solving::extrude` did not track unconstrained negative-polarity twins, leaving them unbound at `tm_g`'s `fix_scope` and causing a spurious `Discernible` union collision.”
- [dec14a-1] class 1 · C:cbd6bdd55 · “only keep bound outer cells whose bindings reach no mapped/deeper scheme cell (is_bound_outer_cell)” — pins 00-02, two of them cold against warm.
- [dec14a-2] class 8 [2] · C:cbd6bdd55 · “stop non-Concrete bounds implying Concrete, refuse casting to Bottom, require Concrete on Collection/array/list/map sum/product”
- [dec14a-3] class 2 [4, 7] · C:cbd6bdd55 · “track non-generic open cells on identity/Bottom/Any relations; keep settled_bottom cells across DefTable renames/copies” — "Undecided owned cells".
- [dec14a-4] class 6 · C:cbd6bdd55 · “refuse incompatible abstract values in below_union once the union has no free cells”
- [dec14a-5] class 8 [6] · C:cbd6bdd55 · “unwrap filled Type::App at step entry and handle unions before unfilled (App, App)”
- [dec14a-6] class 5 [1] · C:cbd6bdd55 · “track all Use output positions in produced_outs, drop stale inert-select skips, and register copied Use::Routed scrutinees”
- [dec14a-7] class 1 [4] · C:cbd6bdd55 · “restrict collapse_untouched grouping and deferral to copies reachable from the closing type”
- [dec15b-1] class 2 [4, 7] · C:5419f60dc · “so open non-generic cells nested inside composite types are tracked and fixed when their scope closes” — "genn::apply_slot undecided_owned panic on empty array element cells".
- [dec15c-1] class 1 [2, 7] · C:e5d369882 · “Skip check_unmade_empty and demanded_one on unmade empty cells when self.deriving is true”
- [dec15c-2] class 4 [1] · C:e5d369882 · “Collect every cell newly transitioned to Level::GENERIC when closing an unnamed polymorphic lambda (generalize_collecting + declared vars) and forward all of them in Solving::stand_as”

## C. Totals

**Rounds.** 35 rounds have a fix commit: 13 named for November (3 before the merge,
10 after) and 22 named for December.

**Findings, where stated.** 26 of the 35 rounds give a count.

| | Rounds stating a count | Findings at triage | With late pulls |
|---|---|---|---|
| November, before the merge (nov24a-c) | 3 of 3 | 81 | 81 |
| November, after the merge | 10 of 10 | 137 | 147 |
| December | 13 of 22 | 99 | 99 |
| All | 26 of 35 | 317 | 327 |

The nine December rounds with no count are dec03a, dec03b, dec04a, dec04b, dec09b,
dec09c, dec10b, dec14a and dec15c. dec10d's 7 is its subject's; its body names 10
finding files, which would make December 102.

**Distinct problems.**

| | Problems | Counted by the source | My count of bullets and pins | TC | Rest | Fuzzer | Unclear |
|---|---|---|---|---|---|---|---|
| November, before the merge | 17 | 17 | 0 | 15 | 0 | 2 | 0 |
| November, after the merge | 69 | 69 | 0 | 46 | 6 | 15 | 2 |
| December | 123 | 54 | 69 | 81 | 31 | 11 | 1 |
| All | 209 | 140 | 69 | 142 | 37 | 28 | 3 |

- December's row sums to 124: dec04d's lines come to 19 against the 18 root causes
  its commit states.
- December's 54 are 41 stated as a number or named in a subject (dec01a, dec04d,
  dec05a, dec10c, dec11a, dec12a, dec14a, dec15b, dec15c) and 13 counted as one a
  bullet (dec09b, dec10d, dec11b).
- The fuzzer column leaves out the family-expectation changes of nov24a, nov24b and
  nov24f, which the sources do not count as bugs (5, 5 and about 7 items of prose).
- Type-checker share: 142 of 209 (68%) over all rounds, 127 of 192 (66%) after the
  merge.

**Type-checker bugs by class** (the 142 lines of B).

| Class | Nov, before the merge | Nov, after the merge | December | All | After the merge |
|---|---|---|---|---|---|
| 1 instance/copy | 2 | 10 | 22 | 34 | 32 |
| 2 valueless | 0 | 10 | 11 | 21 | 21 |
| 3 fix order | 1 | 10 | 8 | 19 | 18 |
| 4 generalize/levels | 2 | 10 | 18 | 30 | 28 |
| 5 select | 1 | 0 | 3 | 4 | 3 |
| 6 unions/held choice | 0 | 0 | 5 | 5 | 5 |
| 7 read too early | 1 | 1 | 0 | 2 | 1 |
| 8 relation/other | 8 | 5 | 14 | 27 | 19 |
| Total | 15 | 46 | 81 | 142 | 127 |

- Class 7 is small only because of the rule "pick the class the fix was made in".
  As a symptom it is the commonest: 41 of the 142 lines name a build that refused
  what the check accepted, or a run-time decision from an unfixed type (2 as the
  class, 39 as `[7]`): 21 of November's 61, 20 of December's 81.
- 8 December lines are `[arena]` (cell lifetime, not typing): 3 in class 1, 1 in
  class 4, 4 in class 8. Without them December is 73 and the total 134.
- Classes 5 and 6 are small as primary classes. As secondaries, `[5]` appears on 14
  lines and `[6]` on 6.

## D. Limits

**Rounds with no usable detail of their own.**
- dec05b, dec06c, dec07a, dec11a: empty commit bodies. The finding counts are from
  the subjects; the bugs are read off pin headers.
- dec12a: a subject and two pins. It is not in `soak-commits.txt` (no "soak" in the
  message).
- dec10b: no commit of its own. Two pins arrived in the merge commit e5adc324d and a
  third finding is named in 54ca2cec2.
- dec03a, dec03b, dec04a, dec04b, dec09c, dec14a, dec15c: bodies that list fixes with
  no finding count, and (except dec14a and dec15c) no bug count.
- For every December round, hours and fleet size are not stated. dec04d's subject
  says "overnight". Commits 9c2a4444c (12-09, hz0 added) and 3b47aafe1 (12-15,
  "Remove laptops") change the fleet without saying its size.

**Numbers from a subject line alone.** Findings: dec05b 13, dec06a 5, dec06c 5,
dec07a 7, dec10d 7, dec11a 3, dec12a 1. Problems: dec11a 3, dec12a 1, dec15c 2, and
nov24e's 4 fuzzer expectations (its body has three paragraphs over four families).
The fuzzer counts of nov24c (2) and nov24d (2) are in the subjects and their bodies
agree.

**Round names.**
- No round named in STATE.md lacks a commit. nov24a, nov24b and nov24c have fix
  commits on the branch, before the merge (257c44e11 and a8ed3fc9a, 633d61abd and
  6566dafd5, 2ad48998f and 6b60f95a3). nov27a and nov28a are named in commit bodies
  ("Found by the nov27a soak", "in soak nov28a"), not subjects.
- STATE.md ends at 11-29 (line 4022). nov30a and every December round rest on
  commits and pins alone.
- Names that appear nowhere: nov29a, dec02a, dec04c, dec06b, dec08, dec09a, dec10a,
  dec13, dec14b, dec15a. The sources do not say whether those ran. 8dff89e86
  (11-29 23:38) says "the fleet is soaking" and names no round.
- dec16a: 13 finding files (ryouko 11, aieka 2) sit untracked in
  `fuzz/pending-triage/dec16a` with no fix commit up to 7eb0c1084. Not counted.
- `soak-commits.txt` also holds commits that fix no round (docs, fleet and harness
  changes): e9e2a3b60, e79d1e346, 14a9d1e62, e94fb8ac4, 3f9d82ba0, 63fb32c04,
  1d5260f6f, 9c2a4444c, 3b47aafe1, 8dff89e86, 9b2b3950c. It lacks d6e84713d, which
  fixed nov30a's six `on` twin findings.

**Things that look inconsistent in the sources.**
- nov24a: 29 findings (S:2989) and "28 typemorph flips" (C:a8ed3fc9a), but "31
  [flips] in its first 1,024" subjects (S:3015).
- nov24c: the counters at the stop read "7 flips / 1 crash" and "2 divergences"
  (S:3098), yet 6 findings were pulled (S:3099).
- nov24d: 5 findings at triage (S:3175), 6 at the end (S:3246). "All four below"
  introduces five items, A to E (S:3179).
- nov24e: 16 (commit) against 17 (S:3319). The commit's "four flips found with them
  replay clean now" was false: the replay ran no probes (S:3334).
- nov24f: the subject says "four smaller fixes", the body names three. 9bd427e76
  says "Two holes", the notes "ONE CAUSE" (S:3608). 44 findings at triage, 51 with
  the late pull (S:3655).
- nov25a: 8 findings (commit), "its 9 findings" (S:3694).
- nov27a: the per-commit counts are 6 crashes, 6 divergences, 3 typeflips and 1
  check-against-build finding: 16. 0cc41b9ae says "The six typeflips of that
  campaign", which gives 22 only if those six are besides the solver's three. 7
  classes (S:3969) against 6 fixes named.
- dec04d: 18 root causes, 14 bullets.
- dec10d: "7 … soak findings" in the subject, 10 finding files in 7 bullets.
- dec04a: "16 representative" pins, so more findings than pins, number unknown.

**Judgment calls in the split and the classes.**
- TC includes instance typing done in node code (`InstanceTypes`, `DefTable`,
  `checked_default`, `Callback::of_args`) and the cell-lifetime bugs in
  `typ/tvar.rs`. Moving those out would lower TC by up to 8 `[arena]` lines and a
  handful of class 1 lines.
- The 81 December lines are bullets, clauses and pins, not bugs the source counted.
  One fix can close several clauses, and one clause can stand for several
  findings.
- A rule added in one round and withdrawn in the next ([nov25b-6], [nov26a-1],
  [nov26b-6]) is counted three times, as the sources do.
- Low-confidence classes: [nov26b-5], [dec03b-4], [dec04d-9], [dec10d-2],
  [dec14a-3] and [dec15b-1] (2 or 4), and every line where class 1 stands with
  `[8]` or `[2]`.
